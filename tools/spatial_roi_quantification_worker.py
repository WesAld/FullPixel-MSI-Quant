"""Regional aggregation of validated pixel arrays, never spectral extraction.

CLI: python tools/spatial_roi_quantification_worker.py --job job.json --output NEW_DIR
All file inputs must have frozen SHA-256 digests in the job. Assignment replay is
performed upstream by the unchanged R assignment service. This worker independently
checks complete original spectrum/coordinate identity before any aggregation.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import math
import os
from pathlib import Path
import platform
import sys
import uuid

import numpy as np
import pandas as pd

# Also works when the worker is loaded directly by regression-test importlib.
sys.path.insert(0,str(Path(__file__).resolve().parent))
from spatial_roi_feature_selection import select_features

VERSION = "0.2.0-dev"


def sha256(path):
    h = hashlib.sha256()
    with Path(path).open("rb") as f:
        for block in iter(lambda: f.read(8 * 1024 * 1024), b""):
            h.update(block)
    return h.hexdigest()


def checked_file(record):
    p = Path(record["path"]).resolve(strict=True)
    if sha256(p) != record["sha256"].lower():
        raise ValueError(f"Input SHA-256 mismatch: {p}")
    return p


def log2_ratio(numerator, reference):
    """Ratio of arithmetic means; no pseudocounts, no false finite estimates."""
    a, b = float(numerator), float(reference)
    if not math.isfinite(a) or not math.isfinite(b):
        return math.nan, "no_valid_regional_mean"
    if a < 0 or b < 0:
        raise ValueError("Negative regional mean")
    if a == 0 and b == 0:
        return math.nan, "both_means_zero"
    if b == 0:
        return math.inf, "numerator_only_positive_mean"
    if a == 0:
        return -math.inf, "reference_only_positive_mean"
    return math.log2(a) - math.log2(b), "finite"


def summarize(matrix, valid, mask, window_count):
    """Pool all valid member pixels, including zeros; never average clusters."""
    a = np.asarray(matrix, dtype=np.float64)
    valid, mask = np.asarray(valid, bool), np.asarray(mask, bool)
    take = valid & mask
    v = a[take]
    if np.any(~np.isfinite(v)) or np.any(v < 0):
        raise ValueError("Nonfinite or negative values in declared-valid pixel intensities")
    n = len(v)
    features = a.shape[1]
    positive = (v > 0).sum(axis=0)
    if n:
        # Numerical rescaling for arithmetic aggregation only, not a new
        # scientific normalization. Avoid overflow of finite-intensity totals.
        maximum = v.max(axis=0)
        scaled = np.divide(v, maximum, out=np.zeros_like(v), where=maximum > 0)
        # Per-feature compensated summation is independent of selected-column count/order.
        scaled_sum = np.array([math.fsum(map(float,scaled[:,j])) for j in range(features)])
        mean = np.minimum(scaled_sum / n, 1.0) * maximum
        positive_mean = np.minimum(scaled_sum / np.maximum(positive, 1), 1.0) * maximum
        positive_mean[positive == 0] = np.nan
        frequency = positive / n
        windows = (window_count[take] > 0).sum(axis=0)
    else:
        mean = positive_mean = frequency = np.full(features, np.nan)
        windows = np.zeros(features, dtype=np.int64)
    # Additive export records only. Existing mean/frequency/FC arithmetic is unchanged.
    def exact_sum(column):
        try: return math.fsum(map(float, column))
        except OverflowError: return math.inf
    intensity_sum = np.array([exact_sum(v[:, j]) for j in range(features)])
    if not n:
        maximum = scaled_sum = np.zeros(features)
    return dict(intensity_sum=intensity_sum, intensity_scale=maximum, scaled_intensity_sum=scaled_sum,
                regional_pixels=int(mask.sum()), valid_pixels=n,
                invalid_pixels=int((mask & ~valid).sum()), mean=mean,
                positive_mean=positive_mean, positive=positive, zero=n-positive,
                frequency=frequency, windows=windows)


def validate_arrays(z):
    required = {"raw", "normalized", "window_count", "tic", "status",
                "coordinates", "spectrum_id", "feature_id", "target_mz"}
    if not required.issubset(z):
        raise ValueError("Incomplete validated pixel-array bundle")
    a = {k: z[k] for k in required}
    n, f = a["raw"].shape
    if any(a[k].shape != (n, f) for k in ["normalized", "window_count"]):
        raise ValueError("Intensity/window array shape mismatch")
    if a["coordinates"].shape != (n, 3) or any(a[k].shape != (n,) for k in ["spectrum_id", "tic", "status"]):
        raise ValueError("Spectrum identity/geometry shape mismatch")
    if a["feature_id"].shape != (f,) or a["target_mz"].shape != (f,):
        raise ValueError("Feature identity shape mismatch")
    if len(set(map(str, a["spectrum_id"]))) != n or len(set(map(str, a["feature_id"]))) != f:
        raise ValueError("Duplicate original spectrum or feature identifiers")
    co = a["coordinates"]
    if not np.isfinite(co).all() or np.any(co != np.floor(co)) or len(set(map(tuple, co))) != n:
        raise ValueError("Invalid or duplicated original coordinates")
    if not np.isfinite(a["target_mz"]).all() or np.any(a["target_mz"] <= 0):
        raise ValueError("Invalid target masses")
    valid = a["status"].astype(str) == "valid"
    if not valid.any():
        raise ValueError("No valid original spectra")
    if np.any(~np.isfinite(a["tic"][valid])) or np.any(a["tic"][valid] <= 0):
        raise ValueError("Declared-valid spectra require finite positive original TIC")
    for start in range(0,f,32):
        for k in ["raw", "normalized"]:
            v=a[k][:,start:start+32][valid]
            if not np.isfinite(v).all() or np.any(v < 0):
                raise ValueError(f"Nonfinite or negative {k} in declared-valid spectra")
        wc = a["window_count"][:,start:start+32][valid]
        if not np.isfinite(wc).all() or np.any(wc < 0) or np.any(wc != np.floor(wc)):
            raise ValueError("Invalid target-window centroid counts")
        if np.any((a["raw"][:,start:start+32][valid] > 0) & (wc == 0)):
            raise ValueError("Positive target signal without a recorded target-window centroid")
    return a, valid


def summarize_bounded(matrix,valid,mask,window_count,chunk=32):
    """Same per-feature arithmetic, bounded working set for complete lists."""
    parts=[summarize(matrix[:,i:i+chunk],valid,mask,window_count[:,i:i+chunk])
           for i in range(0,matrix.shape[1],chunk)]
    return {k:(np.concatenate([p[k] for p in parts]) if isinstance(parts[0][k],np.ndarray)
               else parts[0][k]) for k in parts[0]}


def align_assignments(frame, arrays, acquisition_id):
    required = {"acquisition_id", "spectrum_index_0based", "spectrum_id", "x", "y", "z",
                "experimental_region", "assignment_status"}
    if not required.issubset(frame):
        raise ValueError("Incomplete assignment schema")
    n = len(arrays["spectrum_id"])
    if len(frame) != n or set(frame.acquisition_id.astype(str)) != {acquisition_id}:
        raise ValueError("Acquisition identity or complete coverage mismatch")
    indexes = pd.to_numeric(frame.spectrum_index_0based, errors="raise").to_numpy(float)
    if not np.isfinite(indexes).all() or np.any(indexes != np.floor(indexes)) or not np.array_equal(np.sort(indexes), np.arange(n)):
        raise ValueError("Duplicate, missing or invalid original spectrum indexes")
    d = frame.assign(spectrum_index_0based=indexes).sort_values("spectrum_index_0based").reset_index(drop=True)
    if not np.array_equal(d.spectrum_id.astype(str).to_numpy(), arrays["spectrum_id"].astype(str)):
        raise ValueError("Original spectrum ID mismatch")
    co = d[["x", "y", "z"]].apply(pd.to_numeric, errors="raise").to_numpy()
    if not np.array_equal(co, arrays["coordinates"]):
        raise ValueError("Original coordinate mismatch")
    if (d.assignment_status == "ambiguous").any():
        raise ValueError("Resolve conflicting assignments before regional quantification")
    if ((d.assignment_status == "assigned") & d.experimental_region.eq("")).any():
        raise ValueError("Assigned pixels without a specimen identity")
    return d


def region_masks(d):
    regions = []
    for key in sorted(set(d.experimental_region) - {""}):
        assigned = d.experimental_region.eq(key) & d.assignment_status.eq("assigned")
        qc = d.experimental_region.eq(key) & d.assignment_status.eq("retained_qc")
        if assigned.any() and qc.any():
            raise ValueError("Specimen and QC share one assignment key")
        use = assigned if assigned.any() else qc
        if not use.any():
            continue
        def one(column, default):
            if column not in d or not assigned.any():
                return default
            vals = set(d.loc[use, column].astype(str))
            if len(vals) != 1 or "" in vals:
                raise ValueError(f"Inconsistent {column} for specimen {key}")
            return vals.pop()
        rid = one("region_id", key) if assigned.any() else "qc:"+key
        name = one("specimen_name", key)
        regions.append(dict(key=key, id=rid, name=name,
                            role="specimen" if assigned.any() else "retained_qc", mask=use.to_numpy()))
    if len(set(x["id"] for x in regions)) != len(regions):
        raise ValueError("Duplicate stable regional identifiers")
    return regions


def run(job_path, output):
    output = Path(output).resolve()
    if output.exists():
        raise FileExistsError("Refusing to overwrite an existing regional-results directory")
    job = json.loads(Path(job_path).read_text(encoding="utf-8-sig"))
    if job.get("schema_version") != "1.0.0" or job.get("array_index_contract") != "original_spectrum_ordinal_zero_based":
        raise ValueError("Unsupported job/index contract")
    source = checked_file(job["pixel_arrays"])
    targets = pd.read_csv(checked_file(job["targets"]), keep_default_na=False, dtype=str)
    with np.load(source, allow_pickle=False) as z:
        if job.get("disk_arrays"):
            data={k:z[k] for k in z.files if k not in ["raw","normalized","window_count"]}
            for key in ["raw","normalized","window_count"]:
                data[key]=np.load(checked_file(job["disk_arrays"][key]),mmap_mode="r",allow_pickle=False)
            a,valid=validate_arrays(data)
        else:
            a, valid = validate_arrays(z)
    array_ids = list(map(str, a["feature_id"]))
    targets, selection = select_features(targets, job.get("feature_selection", "all_imported"),
        job.get("ion_mode", job.get("acquisition_id", "UNASSIGNED")))
    if len(targets) != job["expected_feature_count"] or not len(targets):
        raise ValueError("Selected registered feature count does not match the frozen job")
    ids = targets.feature_id.tolist()
    lookup = {fid:i for i,fid in enumerate(array_ids)}
    missing = [fid for fid in ids if fid not in lookup]
    if missing:
        raise ValueError(f"Validated arrays are missing {len(missing)} selected registered targets; extract them first")
    indexes = np.array([lookup[fid] for fid in ids])
    for key in ["raw", "normalized", "window_count"]:
        if not np.array_equal(indexes,np.arange(len(array_ids))):
            a[key] = a[key][:,indexes]
    a["feature_id"] = a["feature_id"][indexes]
    a["target_mz"] = a["target_mz"][indexes]
    if not np.allclose(targets.target_mz.to_numpy(float), a["target_mz"], rtol=0, atol=1e-9):
        raise ValueError("Target mass mismatch")
    selection["validated_array_features_available"] = len(array_ids)
    records, effects, audits = [], [], []
    for variant in job["assignments"]:
        file, sidecar = checked_file(variant["csv"]), checked_file(variant["sidecar"])
        meta = json.loads(sidecar.read_text(encoding="utf8"))
        manifest = {r["key"]: r["value"] for r in meta["manifest"]}
        if manifest["schema_version"] != "1.0.0" or manifest["assignment_sha256"] != variant["canonical_assignment_sha256"]:
            raise ValueError("Assignment manifest/configuration identity mismatch")
        approved = manifest["approval"] == "approved"
        if not approved and not job.get("allow_unapproved_sensitivity", False):
            raise ValueError("Unapproved assignments require explicit sensitivity authorization")
        d = pd.read_csv(file, dtype={"acquisition_id": str, "spectrum_id": str,
                                   "experimental_region": str}, keep_default_na=False)
        d = align_assignments(d, a, job["acquisition_id"])
        regions = region_masks(d)
        cached = {}
        for norm, matrix in [("RAW", a["raw"]), ("TIC", a["normalized"])]:
            for region in regions:
                stats = summarize_bounded(matrix, valid, region["mask"], a["window_count"])
                cached[norm, region["id"]] = stats
                for j, fid in enumerate(ids):
                    records.append(dict(variant=variant["id"], assignment_approved=approved,
                        feature_id=fid, target_mz=float(a["target_mz"][j]),
                        annotation_name=targets.annotation_name.iloc[j], annotation_adduct=targets.annotation_adduct.iloc[j],
                        original_feature_id=targets.original_feature_id.iloc[j], ion_mode=targets.ion_mode.iloc[j],
                        annotation_status=targets.annotation_status.iloc[j],display_label=targets.display_label.iloc[j],
                        normalization=norm, region_id=region["id"], assignment_key=region["key"],
                        specimen_name=region["name"], region_role=region["role"],
                        regional_pixels=stats["regional_pixels"], valid_pixels=stats["valid_pixels"],
                        invalid_pixels=stats["invalid_pixels"], positive_pixels=int(stats["positive"][j]),
                        zero_pixels=int(stats["zero"][j]), positive_percent=float(100*stats["frequency"][j]),
                        window_centroid_pixels=int(stats["windows"][j]),
                        window_centroid_percent=100*int(stats["windows"][j])/stats["valid_pixels"] if stats["valid_pixels"] else math.nan,
                        intensity_sum=float(stats["intensity_sum"][j]),intensity_scale=float(stats["intensity_scale"][j]),scaled_intensity_sum=float(stats["scaled_intensity_sum"][j]),
                        arithmetic_mean=float(stats["mean"][j]), positive_pixel_mean=float(stats["positive_mean"][j])))
            lookup = {r["id"]: r for r in regions if r["role"] == "specimen"}
            for comp in job["comparisons"]:
                numerator, reference = comp["numerator_region_id"], comp["reference_region_id"]
                if numerator == reference or numerator not in lookup or reference not in lookup:
                    raise ValueError("Comparison requires distinct, known biological-specimen regions")
                up, down = cached[norm, numerator], cached[norm, reference]
                for j, fid in enumerate(ids):
                    fc, status = log2_ratio(up["mean"][j], down["mean"][j])
                    effects.append(dict(variant=variant["id"], assignment_approved=approved,
                        comparison_id=comp["id"], feature_id=fid, target_mz=float(a["target_mz"][j]),
                        annotation_name=targets.annotation_name.iloc[j], annotation_adduct=targets.annotation_adduct.iloc[j],
                        original_feature_id=targets.original_feature_id.iloc[j], ion_mode=targets.ion_mode.iloc[j],
                        annotation_status=targets.annotation_status.iloc[j],display_label=targets.display_label.iloc[j],
                        normalization=norm, numerator_region_id=numerator, reference_region_id=reference,
                        numerator_name=lookup[numerator]["name"], reference_name=lookup[reference]["name"],
                        numerator_mean=float(up["mean"][j]), reference_mean=float(down["mean"][j]),
                        numerator_valid_pixels=up["valid_pixels"], reference_valid_pixels=down["valid_pixels"],
                        numerator_positive_percent=float(100*up["frequency"][j]),
                        reference_positive_percent=float(100*down["frequency"][j]),
                        log2FC=fc, estimability=status))
        audits.append(dict(variant=variant["id"], assignment_approved=approved,
                           original_coordinates=len(d), assigned_pixels=int(d.assignment_status.eq("assigned").sum()),
                           retained_not_specimen_pixels=int(d.assignment_status.ne("assigned").sum()),
                           canonical_assignment_sha256=manifest["assignment_sha256"],
                           assignment_status_counts=d.assignment_status.value_counts().to_dict()))
    output.parent.mkdir(parents=True, exist_ok=True)
    stage = output.with_name(output.name+".partial-"+uuid.uuid4().hex)
    stage.mkdir()
    pd.DataFrame(records).to_csv(stage/"Regional_Molecular_Intensities.csv", index=False)
    pd.DataFrame(effects).to_csv(stage/"Regional_Fold_Changes.csv", index=False)
    targets.to_csv(stage/"Selected_Feature_Metadata.csv",index=False)
    run_manifest = dict(feature_selection=selection,feature_selection_implementation_sha256=sha256(Path(__file__).with_name("spatial_roi_feature_selection.py")),worker_version=VERSION, worker_sha256=sha256(__file__), job_sha256=sha256(job_path),
        job=job, Python=platform.python_version(), numpy=np.__version__, pandas=pd.__version__,
        input_validity_counts=pd.Series(a["status"].astype(str)).value_counts().to_dict(),
        features=len(ids), original_pixels=len(valid), regional_rows=len(records), effect_rows=len(effects),
        variants=audits, extraction_performed=False, normalization_performed=False,
        estimator="log2 arithmetic numerator mean minus log2 arithmetic reference mean; valid zeros retained",
        detection_definition="strictly positive stored target intensity / valid regional pixels; not MZmine detection or identity confirmation",
        biological_inference="descriptive spatial acquisition only; no pixel pseudoreplication or significance testing",
        output_sha256={f.name: sha256(f) for f in stage.iterdir()})
    (stage/"Run_Manifest.json").write_text(json.dumps(run_manifest, indent=2, ensure_ascii=False), encoding="utf8")
    os.rename(stage, output)
    return run_manifest


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--job", required=True)
    parser.add_argument("--output", required=True)
    args = parser.parse_args()
    try:
        result = run(args.job, args.output)
        print(json.dumps({k: result[k] for k in ["worker_version", "features", "original_pixels", "regional_rows", "effect_rows"]}))
    except Exception as e:
        print(f"Regional quantification failed: {e}", file=sys.stderr)
        sys.exit(1)
