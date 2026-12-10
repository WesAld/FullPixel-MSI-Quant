"""Run the synthetic regional demonstration and compare independent expectations."""
from pathlib import Path
import argparse, json, subprocess, sys
import numpy as np
import pandas as pd
sys.path.insert(0,str(Path(__file__).resolve().parent))
import spatial_roi_pipeline as pipeline
from spatial_roi_quantification_worker import sha256

def run(folder):
    out=Path(folder).resolve();expected=pd.read_csv(out/'Expected_Regional_Results.csv');reports=[]
    rec=lambda p:dict(path=str(p),sha256=sha256(p))
    for mode in ['POS','NEG']:
        d=out/mode;csv=d/'Approved_Assignment.csv';side=Path(str(csv)+'.roi.json');meta=json.loads(side.read_text(encoding='utf-8-sig'))
        canonical=next(r['value'] for r in meta['manifest'] if r['key']=='assignment_sha256')
        ids=pd.read_csv(csv).query('assignment_status == "assigned"').groupby('specimen_name').region_id.first().to_dict()
        for selection in ['annotated','all_imported']:
            job=dict(extraction=dict(schema_version='1.0.0',source_kind='original_stored_centroids',ion_mode=mode,feature_selection=selection,tolerance_ppm=10,imzml=rec(d/(mode+'_Spatial.imzML')),ibd=rec(d/(mode+'_Spatial.ibd')),registered_catalog=rec(d/'Registered_Catalog.csv')),regional=dict(schema_version='1.0.0',array_index_contract='original_spectrum_ordinal_zero_based',acquisition_id=mode,ion_mode=mode,feature_selection=selection,expected_feature_count=5 if selection=='annotated' else 6,targets=rec(d/'Registered_Catalog.csv'),assignments=[dict(id='Synthetic_Regions',label='Synthetic geometric specimens',csv=rec(csv),sidecar=rec(side),canonical_assignment_sha256=canonical)],comparisons=[dict(id='Exposed_vs_Control',numerator_region_id=ids['Exposed'],reference_region_id=ids['Control'])]),ui_settings=dict(normalization='TIC'))
            jp=d/(selection+'_job.json');jp.write_text(json.dumps(job,indent=2),encoding='utf-8');dest=d/(selection+'_run');pipeline.run(jp,dest)
            effects=pd.read_csv(dest/'Results/Regional_Fold_Changes.csv');means=pd.read_csv(dest/'Results/Regional_Molecular_Intensities.csv')
            for row in effects.itertuples():
                e=expected[(expected.ion_mode==mode)&(expected.feature_id==row.feature_id)&(expected.normalization==row.normalization)].iloc[0]
                np.testing.assert_allclose(row.log2FC,e.log2FC,rtol=0,atol=1e-12)
                for name in ['Control','Exposed']:
                    actual=means[(means.feature_id==row.feature_id)&(means.normalization==row.normalization)&(means.specimen_name==name)].arithmetic_mean.iloc[0]
                    np.testing.assert_allclose(actual,e[name+'_mean'],rtol=1e-12)
            reports.append(dict(mode=mode,selection=selection,expected_effects_verified=len(effects)))
        for name in ['Regional_Fold_Changes.csv','Regional_Molecular_Intensities.csv']:
            a=pd.read_csv(d/'annotated_run/Results'/name);b=pd.read_csv(d/'all_imported_run/Results'/name);b=b[b.feature_id.isin(a.feature_id)].reset_index(drop=True);pd.testing.assert_frame_equal(a,b,check_exact=True)
    (out/'Demonstration_Verification.json').write_text(json.dumps(dict(expected_tolerance=1e-12,shared_target_equivalence='exact',runs=reports),indent=2),encoding='utf-8')
    print('All synthetic regional expectations and shared-target equivalence passed')
if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--inputs',required=True);run(p.parse_args().inputs)
