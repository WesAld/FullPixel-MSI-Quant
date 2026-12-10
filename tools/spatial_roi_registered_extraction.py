"""Extract registered MZmine targets with the unchanged validated centroid engine.
No feature detection, target-dependent TIC, name requirement or custom-list mode.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import sys
import uuid
import time
import math
import xml.etree.ElementTree as ET

import numpy as np
import pandas as pd

sys.path.insert(0,str(Path(__file__).resolve().parent))
import spatial_roi_centroid_engine as engine
from spatial_roi_feature_selection import select_features

ENGINE_SHA256 = "f600e3713067ff1d5b52d5c8ba9c5151152bd323f204621a94f00ba258907af6"


def measure_registered(mz,intensity,targets,ppm=10):
    """Equivalent execution optimization: batch sorted window-bound searches only.

    The unchanged reference handles all invalid/unsorted/empty inputs. Nonempty
    windows retain the reference math.fsum in original centroid order, and TIC
    retains its original all-centroid math.fsum and single division.
    """
    if (mz is None or intensity is None or len(mz)!=len(intensity) or not len(mz)
        or not np.isfinite(mz).all() or not np.isfinite(intensity).all()
        or (np.asarray(intensity)<0).any() or not np.all(mz[1:]>=mz[:-1])):
        return engine.measure(mz,intensity,targets,ppm)
    try:tic=math.fsum(float(x) for x in intensity)
    except OverflowError:return engine.measure(mz,intensity,targets,ppm)
    if not math.isfinite(tic) or tic<=0:return engine.measure(mz,intensity,targets,ppm)
    half=targets*ppm*1e-6
    left=np.searchsorted(mz,targets-half,side="left");right=np.searchsorted(mz,targets+half,side="right")
    count=(right-left).astype(np.int32);raw=np.zeros(len(targets),dtype=np.float64)
    values=np.asarray(intensity,dtype=np.float64)
    for j in np.flatnonzero(count):raw[j]=math.fsum(float(x) for x in values[left[j]:right[j]])
    return raw,raw/tic,count,tic,"valid"


def sha(path):
    h=hashlib.sha256()
    with Path(path).open("rb") as f:
        for b in iter(lambda:f.read(8*1024*1024),b""):h.update(b)
    return h.hexdigest()


def check(record):
    p=Path(record["path"]).resolve(strict=True)
    if sha(p)!=record["sha256"].lower():raise ValueError("Registered source checksum mismatch: "+str(p))
    return p


def run(job_path,output,progress=None):
    output=Path(output).resolve()
    if output.exists():raise FileExistsError("Extraction output already exists")
    job=json.loads(Path(job_path).read_text(encoding="utf-8-sig"))
    if job.get("schema_version")!="1.0.0" or job.get("source_kind")!="original_stored_centroids":raise ValueError("Original centroid provenance required")
    if sha(engine.__file__)!=ENGINE_SHA256:raise ValueError("Validated centroid engine changed")
    if job.get("tolerance_ppm",10)!=10:raise ValueError("This adapter uses the validated fixed 10 ppm methodology")
    if progress:progress(0,"Verifying original spectra and registered source checksums")
    imzml,ibd,catalog=check(job["imzml"]),check(job["ibd"]),check(job["registered_catalog"])
    targets,selection=select_features(pd.read_csv(catalog,keep_default_na=False,dtype=str),job["feature_selection"],job["ion_mode"])
    if not len(targets):raise ValueError("No registered features selected")
    count=None;uid=None
    for event,node in ET.iterparse(imzml,events=("start",)):
        if node.tag.endswith("cvParam") and node.get("accession")=="IMS:1000080":uid=uuid.UUID(node.get("value").strip("{}"))
        if node.tag.endswith("spectrumList"):
            count=int(node.get("count"));break
    with ibd.open("rb") as f:actual=f.read(16)
    if uid is None or uid.bytes!=actual:raise ValueError("Original imzML/IBD UUID mismatch")
    if count is None or count<=0:raise ValueError("Original acquisition spectrum count missing")
    output.parent.mkdir(parents=True,exist_ok=True);stage=output.with_name(output.name+".partial-"+uuid.uuid4().hex);stage.mkdir()
    n,f=count,len(targets)
    raw=np.lib.format.open_memmap(stage/"raw.npy",mode="w+",dtype="float64",shape=(n,f))
    normalized=np.lib.format.open_memmap(stage/"normalized.npy",mode="w+",dtype="float64",shape=(n,f))
    windows=np.lib.format.open_memmap(stage/"window_count.npy",mode="w+",dtype="int32",shape=(n,f))
    tic=np.full(n,np.nan);coords=np.zeros((n,3),dtype=np.int64);ids=[];status=[];masses=targets.target_mz.to_numpy(float)
    for i,(sid,co,mz,values) in enumerate(engine.spectra(imzml,ibd)):
        if i>=n:raise ValueError("More spectra than original declared count")
        r,t,c,den,st=measure_registered(mz,values,masses,10)
        raw[i],normalized[i],windows[i]=r,t,c;tic[i]=den;coords[i]=co;ids.append(sid);status.append(st)
        if progress and ((i+1)%128==0 or i+1==n):progress((i+1)/n,f"Extracted {i+1:,} / {n:,} original spectra")
    if len(ids)!=n or len(set(ids))!=n or len(set(map(tuple,coords)))!=n:raise ValueError("Original coordinate/spectrum coverage mismatch")
    for a in [raw,normalized,windows]:a.flush()
    if progress:progress(1,"Saving complete acquisition arrays and checksums")
    np.savez_compressed(stage/"Pixel_Arrays.npz",raw=raw,normalized=normalized,window_count=windows,tic=tic,
        coordinates=coords,spectrum_id=np.array(ids),status=np.array(status),feature_id=targets.feature_id.to_numpy(str),target_mz=masses)
    targets.to_csv(stage/"Selected_Feature_Metadata.csv",index=False)
    manifest=dict(schema_version="1.0.0",job=job,feature_selection=selection,spectra=n,
        engine_sha256=ENGINE_SHA256,adapter_sha256=sha(__file__),arrays_sha256=sha(stage/"Pixel_Arrays.npz"),
        methodology="Sum original centroids within ±10 ppm, divide once by original full-spectrum TIC; retain all coordinates",
        new_feature_detection=False,normalization_target_dependent=False,
        execution_optimization="Batched sorted window-bound searches; unchanged reference math.fsum, target windows, centroid order and TIC division. Reference fallback for invalid/unsorted spectra.",
        disk_array_sha256={k:sha(stage/k) for k in ["raw.npy","normalized.npy","window_count.npy"]})
    (stage/"Run_Manifest.json").write_text(json.dumps(manifest,indent=2,ensure_ascii=False),encoding="utf8")
    # Disk-backed numerical work files are intentionally retained for audit/resume;
    # no destructive cleanup is required to complete the read-only source analysis.
    del raw,normalized,windows,a
    os.rename(stage,output);return manifest


if __name__=="__main__":
    p=argparse.ArgumentParser(description=__doc__);p.add_argument("--job",required=True);p.add_argument("--output",required=True);a=p.parse_args()
    try:print(json.dumps(run(a.job,a.output)["feature_selection"]))
    except Exception as e:print("Registered-target extraction failed: "+str(e),file=sys.stderr);sys.exit(1)
