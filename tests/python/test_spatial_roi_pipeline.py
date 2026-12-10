import json
from pathlib import Path
import sys
import tempfile
import unittest
from unittest import mock
import numpy as np
import pandas as pd

sys.path.insert(0,str(Path(__file__).resolve().parents[2]/"tools"))
import spatial_roi_pipeline as pipeline
import spatial_roi_quantification_worker as worker
import test_spatial_roi_feature_selection as fixture


class IntegratedPipelineTests(unittest.TestCase):
    def test_windows_progress_reader_lock_is_retried(self):
        with tempfile.TemporaryDirectory() as t:
            path=Path(t)/'Progress.json';real=pipeline.os.replace;attempts=[]
            def replace(a,b):
                attempts.append(1)
                if len(attempts)<3:raise PermissionError('Reader briefly holds the progress file')
                return real(a,b)
            with mock.patch.object(pipeline.os,'replace',side_effect=replace):pipeline.write_progress(path,dict(status='running'))
            self.assertEqual(len(attempts),3);self.assertEqual(json.loads(path.read_text())['status'],'running')

    def test_bounded_aggregation_is_exact_and_handles_partial_last_chunk(self):
        rng=np.random.default_rng(42);a=rng.random((55,71));a[a<.2]=0
        valid=np.arange(55)%7!=0;mask=np.arange(55)%3!=0;wc=(a>0).astype(int)
        old=worker.summarize(a,valid,mask,wc);new=worker.summarize_bounded(a,valid,mask,wc)
        for key in old:np.testing.assert_equal(old[key],new[key])

    def test_complete_pipeline_has_progress_and_frozen_disk_arrays(self):
        with tempfile.TemporaryDirectory() as t:
            root=Path(t);ej,catalog=fixture.FeatureSelectionTests().inputs(root);ej['feature_selection']='all_imported'
            d=pd.DataFrame(dict(acquisition_id=['A']*4,spectrum_index_0based=range(4),spectrum_id=[f's{i}' for i in range(4)],x=[1,2,4,5],y=[1]*4,z=[1]*4,experimental_region=['CTRL']*2+['PVL']*2,assignment_status=['assigned']*4))
            csv=root/'regions.csv';side=root/'regions.csv.roi.json';d.to_csv(csv,index=False)
            side.write_text(json.dumps(dict(manifest=[dict(key='schema_version',value='1.0.0'),dict(key='approval',value='approved'),dict(key='assignment_sha256',value='canonical')])),encoding='utf8')
            rec=lambda p:dict(path=str(p),sha256=worker.sha256(p))
            job=dict(extraction=ej,regional=dict(schema_version='1.0.0',array_index_contract='original_spectrum_ordinal_zero_based',acquisition_id='A',ion_mode='NEG',feature_selection='all_imported',expected_feature_count=3,targets=rec(catalog),assignments=[dict(id='active',csv=rec(csv),sidecar=rec(side),canonical_assignment_sha256='canonical')],comparisons=[dict(id='PVL_CTRL',numerator_region_id='PVL',reference_region_id='CTRL')]))
            jp=root/'job.json';jp.write_text(json.dumps(job),encoding='utf8');dest=root/'run';pipeline.run(jp,dest)
            self.assertEqual(json.loads((dest/'Progress.json').read_text())['status'],'complete')
            manifest=json.loads((dest/'Run_Manifest.json').read_text());self.assertEqual(manifest['regional']['features'],3)
            self.assertEqual(len(manifest['extraction']['disk_array_sha256']),3)
            self.assertFalse(manifest['automatic_manuscript_promotion'])
            # Disk-backed arrays are verified, not trusted as an unchecked cache.
            qp=dest/'Regional_Job.json';qj=json.loads(qp.read_text());qj['disk_arrays']['raw']['sha256']='0'*64
            altered=root/'altered.json';altered.write_text(json.dumps(qj))
            with self.assertRaisesRegex(ValueError,'SHA-256'):worker.run(altered,root/'bad')
            with self.assertRaises(FileExistsError):pipeline.run(jp,dest)

    def test_failed_pipeline_publishes_no_completed_run(self):
        with tempfile.TemporaryDirectory() as t:
            root=Path(t);ej,_=fixture.FeatureSelectionTests().inputs(root);ej['feature_selection']='custom'
            jp=root/'bad.json';jp.write_text(json.dumps(dict(extraction=ej)),encoding='utf8');dest=root/'failed'
            with self.assertRaises(ValueError):pipeline.run(jp,dest)
            self.assertEqual(json.loads((dest/'Progress.json').read_text())['status'],'failed')
            self.assertFalse((dest/'Run_Manifest.json').exists())

if __name__=='__main__':unittest.main()
