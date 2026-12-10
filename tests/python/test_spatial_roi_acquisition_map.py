import importlib.util, pathlib, tempfile, unittest, uuid, csv, json
ROOT=pathlib.Path(__file__).resolve().parents[2]
spec=importlib.util.spec_from_file_location('roi_map',ROOT/'tools/spatial_roi_acquisition_map.py')
module=importlib.util.module_from_spec(spec);spec.loader.exec_module(module)
class AcquisitionMapTests(unittest.TestCase):
    def fixture(self,root,coords=((1,1),(3,1)),wrong=False):
        uid=uuid.uuid4();ibd=root/'a.ibd';ibd.write_bytes((uuid.uuid4() if wrong else uid).bytes+b'not read as intensities')
        xml='<mzML xmlns="http://psi.hupo.org/ms/mzml"><fileDescription><fileContent><cvParam accession="IMS:1000080" value="{'+str(uid)+'}"/></fileContent></fileDescription><scanSettings><cvParam accession="IMS:1000046" value="12" unitName="micrometer"/><cvParam accession="IMS:1000047" value="12" unitName="micrometer"/></scanSettings><run><spectrumList>'
        for i,(x,y) in enumerate(coords):xml+=f'<spectrum id="scan{i}" index="{i}"><scan><cvParam accession="IMS:1000050" value="{x}"/><cvParam accession="IMS:1000051" value="{y}"/></scan></spectrum>'
        f=root/'a.imzML';f.write_text(xml+'</spectrumList></run></mzML>');return f,ibd
    def test_identity_gaps_and_physical_metadata(self):
        with tempfile.TemporaryDirectory() as t:
            root=pathlib.Path(t);a,b=self.fixture(root);out=root/'map.csv';module.export_map(a,b,'A',out)
            with out.open() as f:rows=list(csv.DictReader(f))
            self.assertEqual([r['x'] for r in rows],['1','3']);self.assertEqual(rows[1]['spectrum_index_0based'],'1')
            meta=json.loads(pathlib.Path(str(out)+'.source.json').read_text());self.assertEqual(meta['pixel_step_x_um'],12)
            with self.assertRaises(ValueError):module.export_map(a,b,'A',out)
    def test_wrong_ibd_rejected(self):
        with tempfile.TemporaryDirectory() as t:
            root=pathlib.Path(t);a,b=self.fixture(root,wrong=True)
            with self.assertRaisesRegex(ValueError,'UUID'):module.export_map(a,b,'A',root/'map.csv')
    def test_duplicate_coordinate_rejected(self):
        with tempfile.TemporaryDirectory() as t:
            root=pathlib.Path(t);a,b=self.fixture(root,coords=((1,1),(1,1)))
            with self.assertRaisesRegex(ValueError,'Duplicate'):module.export_map(a,b,'A',root/'map.csv')
if __name__=='__main__':unittest.main()
