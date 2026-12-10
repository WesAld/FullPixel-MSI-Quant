"""Exactly two registered-target selections shared by extraction and aggregation."""
import numpy as np
import pandas as pd

OPTIONS = ("annotated", "all_imported")


def select_features(catalog, option, ion_mode="UNASSIGNED"):
    if option not in OPTIONS:
        raise ValueError("Only annotated and all_imported feature selection are supported")
    d = catalog.copy()
    if not {"feature_id", "target_mz"}.issubset(d) or not len(d):
        raise ValueError("A complete registered feature catalog is required")
    d["feature_id"] = d.feature_id.astype(str)
    if d.feature_id.duplicated().any() or d.feature_id.str.strip().eq("").any():
        raise ValueError("Duplicate or empty registered feature identities")
    mass = pd.to_numeric(d.target_mz, errors="raise").to_numpy(float)
    if not np.isfinite(mass).all() or np.any(mass <= 0):
        raise ValueError("Registered target m/z must be finite and positive")
    d["target_mz"] = mass
    for column in ["annotation_name", "annotation_adduct", "annotation_formula"]:
        if column not in d:
            d[column] = ""
        d[column] = d[column].fillna("").astype(str)
    if "is_annotated" in d:
        values = d.is_annotated.astype(str).str.strip().str.lower()
    elif "annotation_status" in d:
        values = d.annotation_status.astype(str).str.strip().str.lower()
    else:
        values = d.annotation_name.str.strip().ne("").astype(str).str.lower()
    yes = values.isin(["true", "1", "yes", "annotated", "putatively annotated"])
    no = values.isin(["false", "0", "no", "unannotated", "not annotated", ""])
    if not (yes | no).all():
        raise ValueError("Unrecognized annotation status")
    d["is_annotated"] = yes
    d["annotation_status"] = np.where(yes, "Annotated", "Unannotated")
    if "original_feature_id" not in d:
        d["original_feature_id"] = d.get("mzmine_row_id", d.feature_id)
    if "ion_mode" not in d:
        d["ion_mode"] = ion_mode
    d["display_label"] = [name if name.strip() else f"{fid} — m/z {mz:.15g}"
                          for name, fid, mz in zip(d.annotation_name, d.feature_id, mass)]
    selected = d.loc[yes].copy() if option == "annotated" else d.copy()
    return selected.reset_index(drop=True), dict(option=option, available_registered=len(d),
        annotated_available=int(yes.sum()), selected=len(selected),
        target_origin="Previously imported/registered MZmine features; no new feature detection")
