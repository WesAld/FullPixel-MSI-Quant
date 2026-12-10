import importlib.util
import json
from pathlib import Path
import struct
import sys
import tempfile
import unittest
import uuid

import numpy as np
import pandas as pd

TOOLS=Path(__file__).resolve().parents[2]/"tools"
sys.path.insert(0,str(TOOLS))
from spatial_roi_feature_selection import select_features
import spatial_roi_registered_extraction as extraction
import spatial_roi_quantification_worker as worker


class FeatureSelectionTests(unittest.TestCase):
    def test_exactly_two_modes_and_unnamed_targets(self):
        d=pd.DataFrame(dict(feature_id=["a","b","c"],target_mz=[100,150,150],
            original_feature_id=["007","x","9"],ion_mode=["NEG"]*3,
            annotation_name=["Candidate","",""],is_annotated=[True,False,True]))
        ann,stats=select_features(d,"annotated");all,allstats=select_features(d,"all_imported")
        self.assertEqual(ann.feature_id.tolist(),["a","c"])
        self.assertEqual(all.original_feature_id.tolist(),["007","x","9"])
        self.assertEqual(allstats["selected"],3);self.assertEqual(stats["selected"],2)
        self.assertIn("b",all.display_label.iloc[1]);self.assertEqual(ann.annotation_name.iloc[1],"")
        with self.assertRaises(ValueError):select_features(d,"custom")

    def inputs(self,root):
        uid=uuid.uuid4();ibd=root/"a.ibd";data=bytearray(uid.bytes);spectra=[]
        for i in range(4):
            mz=[100.,150.,200.];values=[float(i+1),1000.*(i+1),float((i+1)**2)]
            binaries=[]
            for name,array in [("m/z array",mz),("intensity array",values)]:
                off=len(data);data.extend(struct.pack('<'+'d'*len(array),*array))
                binaries.append('<binaryDataArray>'+''.join(f'<cvParam name="{k}" value="{v}"/>' for k,v in [(name,''),('64-bit float',''),('no compression',''),('external array length',len(array)),('external offset',off)])+'</binaryDataArray>')
            spectra.append(f'<spectrum id="s{i}" index="{i}"><scan><cvParam name="position x" value="{[1,2,4,5][i]}"/><cvParam name="position y" value="1"/></scan><binaryDataArrayList>'+''.join(binaries)+'</binaryDataArrayList></spectrum>')
        ibd.write_bytes(data);imz=root/"a.imzML";imz.write_text('<mzML xmlns="http://psi.hupo.org/ms/mzml"><fileDescription><fileContent><cvParam name="centroid spectrum" accession="MS:1000127"/><cvParam name="universally unique identifier" accession="IMS:1000080" value="{'+str(uid)+'}"/></fileContent></fileDescription><run><spectrumList count="4">'+''.join(spectra)+'</spectrumList></run></mzML>',encoding='utf8')
        catalog=root/"catalog.csv";pd.DataFrame(dict(feature_id=["NEG|MZ_000001","NEG|MZ_000002","NEG|MZ_000003"],original_feature_id=["001","002","003"],ion_mode=["NEG"]*3,target_mz=[100.,150.,200.],is_annotated=[True,False,True],annotation_name=["A","",""])).to_csv(catalog,index=False)
        rec=lambda p:dict(path=str(p),sha256=worker.sha256(p))
        return dict(schema_version="1.0.0",source_kind="original_stored_centroids",ion_mode="NEG",tolerance_ppm=10,imzml=rec(imz),ibd=rec(ibd),registered_catalog=rec(catalog)),catalog

    def test_shared_extraction_normalization_and_regional_results_are_identical(self):
        with tempfile.TemporaryDirectory() as t:
            root=Path(t);job,catalog=self.inputs(root);outputs={}
            d=pd.DataFrame(dict(acquisition_id=["A"]*4,spectrum_index_0based=range(4),spectrum_id=[f"s{i}" for i in range(4)],x=[1,2,4,5],y=[1]*4,z=[1]*4,experimental_region=["CTRL"]*2+["TRT"]*2,assignment_status=["assigned"]*4))
            d.to_csv(root/"roi.csv",index=False);(root/"roi.csv.roi.json").write_text(json.dumps(dict(manifest=[dict(key="schema_version",value="1.0.0"),dict(key="assignment_sha256",value="test"),dict(key="approval",value="approved")])),encoding='utf8')
            rec=lambda p:dict(path=str(p),sha256=worker.sha256(p))
            for selection,count in [("annotated",2),("all_imported",3)]:
                current={**job,"feature_selection":selection};jp=root/(selection+'.json');jp.write_text(json.dumps(current),encoding='utf8');extraction.run(jp,root/selection)
                arrays=root/selection/"Pixel_Arrays.npz"
                qjob=dict(schema_version="1.0.0",array_index_contract="original_spectrum_ordinal_zero_based",acquisition_id="A",ion_mode="NEG",feature_selection=selection,expected_feature_count=count,pixel_arrays=rec(arrays),targets=rec(catalog),assignments=[dict(id="same_roi",csv=rec(root/"roi.csv"),sidecar=rec(root/"roi.csv.roi.json"),canonical_assignment_sha256="test")],comparisons=[dict(id="TRT_CTRL",numerator_region_id="TRT",reference_region_id="CTRL")])
                qp=root/(selection+'_quant.json');qp.write_text(json.dumps(qjob),encoding='utf8');worker.run(qp,root/(selection+'_results'));outputs[selection]=arrays
            with np.load(outputs['annotated']) as a,np.load(outputs['all_imported']) as b:
                for key in ['raw','normalized','window_count']:np.testing.assert_array_equal(a[key],b[key][:,[0,2]])
                np.testing.assert_array_equal(a['tic'],b['tic'])
                self.assertEqual(a['tic'][0],1002.)  # Includes the unannotated channel.
            for filename in ['Regional_Molecular_Intensities.csv','Regional_Fold_Changes.csv']:
                a=pd.read_csv(root/'annotated_results'/filename,keep_default_na=False,float_precision='round_trip')
                b=pd.read_csv(root/'all_imported_results'/filename,keep_default_na=False,float_precision='round_trip');b=b[b.feature_id.isin(a.feature_id)].reset_index(drop=True)
                pd.testing.assert_frame_equal(a,b,check_exact=True)
            full=pd.read_csv(root/'all_imported_results/Selected_Feature_Metadata.csv',keep_default_na=False,dtype={'original_feature_id':str});self.assertEqual(full.original_feature_id.iloc[1],'002');self.assertEqual(full.annotation_name.iloc[1],'')


if __name__=='__main__':unittest.main()
