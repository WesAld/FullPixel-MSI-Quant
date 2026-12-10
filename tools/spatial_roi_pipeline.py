"""Immutable GUI job coordinator. No scientific algorithms live in this layer."""
import argparse
import json
import os
from pathlib import Path
import platform
import sys
import time
import traceback

import spatial_roi_registered_extraction as extraction
import spatial_roi_quantification_worker as regional


def write_progress(path,record):
    """Windows readers can briefly deny rename; never abort on one shared read."""
    path=Path(path);tmp=path.with_name(path.name+".tmp")
    tmp.write_text(json.dumps(record,indent=2),encoding="utf8")
    for attempt in range(50):
        try:os.replace(tmp,path);return
        except PermissionError:
            if attempt==49:raise
            time.sleep(min(.01*(attempt+1),.1))


def run(job_path,output):
    root=Path(output).resolve()
    job=json.loads(Path(job_path).read_text(encoding="utf-8-sig"))
    if root.exists():raise FileExistsError("Run directory exists; choose a new run")
    root.mkdir(parents=True)
    started=time.time()
    def progress(stage,fraction,message,status="running"):
        record=dict(status=status,stage=stage,fraction=float(fraction),message=message,
                    elapsed_seconds=time.time()-started,updated_unix=time.time())
        write_progress(root/"Progress.json",record)
        print(message,flush=True)
    try:
        progress("verification",0,"Verifying immutable job and original acquisition")
        ej=job["extraction"]
        ep=root/"Extraction_Job.json";ep.write_text(json.dumps(ej,indent=2),encoding="utf8")
        manifest=extraction.run(ep,root/"Extraction",lambda f,m:progress("extraction",0.02+0.78*f,m))
        progress("aggregation",0.82,"Computing regional means, detection frequencies and comparisons")
        qj=job["regional"]
        def rec(p):return dict(path=str(p),sha256=regional.sha256(p))
        qj["pixel_arrays"]=rec(root/"Extraction/Pixel_Arrays.npz")
        qj["disk_arrays"]={k:dict(path=str(root/"Extraction"/(k+".npy")),sha256=manifest["disk_array_sha256"][k+".npy"])
                           for k in ["raw","normalized","window_count"]}
        qp=root/"Regional_Job.json";qp.write_text(json.dumps(qj,indent=2),encoding="utf8")
        result=regional.run(qp,root/"Results")
        record=dict(schema_version="1.0.0",job=job,source_job_sha256=regional.sha256(job_path),
                    pipeline_sha256=regional.sha256(__file__),python=platform.python_version(),
                    completed_unix=time.time(),elapsed_seconds=time.time()-started,
                    extraction=manifest,regional=result,automatic_manuscript_promotion=False)
        (root/"Run_Manifest.json").write_text(json.dumps(record,indent=2),encoding="utf8")
        progress("complete",1,"Regional quantification completed and checksummed","complete")
    except Exception as e:
        (root/"Failure.txt").write_text(traceback.format_exc(),encoding="utf8")
        progress("failed",0,str(e),"failed")
        raise


if __name__=="__main__":
    p=argparse.ArgumentParser(description=__doc__);p.add_argument("--job",required=True);p.add_argument("--output",required=True);a=p.parse_args()
    try:run(a.job,a.output)
    except Exception as e:print(str(e),file=sys.stderr,flush=True);sys.exit(1)
