import importlib.util
import json
import math
from pathlib import Path
import tempfile
import unittest

import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parents[2]
spec = importlib.util.spec_from_file_location("roi_quant", ROOT / "tools/spatial_roi_quantification_worker.py")
worker = importlib.util.module_from_spec(spec)
spec.loader.exec_module(worker)


class RegionalQuantificationTests(unittest.TestCase):
    def test_pooled_mean_includes_zeros_not_equal_cluster_means(self):
        a = np.array([[0., 0.], [2., 4.], [4., 8.], [100., 100.]])
        s = worker.summarize(a, np.ones(4, bool), np.array([1, 1, 1, 0], bool), np.ones_like(a))
        np.testing.assert_allclose(s["mean"], [2., 4.])
        np.testing.assert_array_equal(s["positive"], [2, 2])
        np.testing.assert_allclose(s["frequency"], [2/3, 2/3])
        self.assertNotEqual(s["mean"][0], (0+3)/2)  # two unequal-size cluster strata

    def test_invalid_spectra_excluded_and_counted_not_imputed(self):
        a = np.array([[0.], [2.], [np.nan]])
        s = worker.summarize(a, np.array([1, 1, 0], bool), np.ones(3, bool), np.ones_like(a))
        self.assertEqual(s["valid_pixels"], 2)
        self.assertEqual(s["invalid_pixels"], 1)
        self.assertEqual(s["mean"][0], 1)
        with self.assertRaisesRegex(ValueError, "Nonfinite"):
            worker.summarize(a, np.ones(3, bool), np.ones(3, bool), np.ones_like(a))

    def test_empty_region_and_all_zero_region_remain_distinct(self):
        a = np.zeros((2, 1))
        empty = worker.summarize(a, np.ones(2, bool), np.zeros(2, bool), np.ones_like(a))
        zero = worker.summarize(a, np.ones(2, bool), np.ones(2, bool), np.ones_like(a))
        self.assertTrue(math.isnan(empty["mean"][0]))
        self.assertEqual(zero["mean"][0], 0)
        self.assertTrue(math.isnan(zero["positive_mean"][0]))
        self.assertEqual(zero["zero"][0], 2)

    def test_nonfinite_and_zero_effects_are_explicit(self):
        for a, b, status in [(0, 0, "both_means_zero"), (2, 0, "numerator_only_positive_mean"),
                             (0, 2, "reference_only_positive_mean"), (np.nan, 2, "no_valid_regional_mean")]:
            value, actual = worker.log2_ratio(a, b)
            self.assertEqual(status, actual)
            self.assertFalse(math.isfinite(value))
        self.assertEqual(worker.log2_ratio(8, 2), (2, "finite"))
        self.assertEqual(worker.log2_ratio(2, 8), (-2, "finite"))
        self.assertTrue(math.isfinite(worker.log2_ratio(1e308, 1e-308)[0]))
        with self.assertRaises(ValueError):
            worker.log2_ratio(-1, 2)

    def test_finite_large_inputs_do_not_overflow_the_mean(self):
        a = np.full((3, 1), np.finfo(float).max)
        s = worker.summarize(a, np.ones(3, bool), np.ones(3, bool), np.ones_like(a))
        self.assertEqual(s["mean"][0], np.finfo(float).max)
        self.assertEqual(s["positive_mean"][0], np.finfo(float).max)

    def fixture(self, root):
        raw = np.array([[0., 2.], [2., 4.], [4., 2.], [8., 4.]])
        np.savez(root/"arrays.npz", raw=raw, normalized=raw/10, window_count=np.ones_like(raw, dtype=int),
                 tic=np.full(4, 10.), status=np.array(["valid"]*4), coordinates=np.array([[1, 1, 1], [2, 1, 1], [4, 1, 1], [5, 1, 1]]),
                 spectrum_id=np.array(["s0", "s1", "s2", "s3"]), feature_id=np.array(["f1", "f2"]), target_mz=np.array([100., 200.]))
        pd.DataFrame(dict(feature_id=["f1", "f2"], target_mz=[100., 200.], annotation_name=["Candidate Ω", "B"], annotation_adduct=["[M-H]-"]*2)).to_csv(root/"targets.csv", index=False)
        d = pd.DataFrame(dict(acquisition_id=["A"]*4, spectrum_index_0based=range(4), spectrum_id=["s0", "s1", "s2", "s3"],
                             x=[1, 2, 4, 5], y=[1]*4, z=[1]*4, experimental_region=["key1"]*2+["key2"]*2,
                             assignment_status=["assigned"]*4, region_id=["id1"]*2+["id2"]*2,
                             specimen_name=["Control & Ω"]*2+["Recovery"]*2))
        d.iloc[::-1].to_csv(root/"assignment.csv", index=False)  # Original identity, never row position.
        (root/"assignment.csv.roi.json").write_text(json.dumps({"manifest": [dict(key="schema_version", value="1.0.0"),
            dict(key="assignment_sha256", value="frozen"), dict(key="approval", value="draft")]}), encoding="utf8")
        rec = lambda p: dict(path=str(p), sha256=worker.sha256(p))
        job = dict(schema_version="1.0.0", array_index_contract="original_spectrum_ordinal_zero_based", acquisition_id="A",
                   pixel_arrays=rec(root/"arrays.npz"), targets=rec(root/"targets.csv"), expected_feature_count=2,
                   allow_unapproved_sensitivity=True, assignments=[dict(id="sensitivity", csv=rec(root/"assignment.csv"),
                    sidecar=rec(root/"assignment.csv.roi.json"), canonical_assignment_sha256="frozen")],
                   comparisons=[dict(id="recovery_vs_control", numerator_region_id="id2", reference_region_id="id1")])
        path=root/"job.json";path.write_text(json.dumps(job), encoding="utf8")
        return job, path, d

    def test_complete_run_dynamic_names_direction_and_no_overwrite(self):
        with tempfile.TemporaryDirectory() as t:
            root=Path(t);job,path,d=self.fixture(root)
            result=worker.run(path, root/"result")
            self.assertFalse(result["extraction_performed"])
            self.assertFalse(result["normalization_performed"])
            f=pd.read_csv(root/"result/Regional_Fold_Changes.csv")
            self.assertTrue(f.reference_name.eq("Control & Ω").all())
            self.assertTrue(f.numerator_name.eq("Recovery").all())
            self.assertAlmostEqual(f.loc[f.feature_id.eq("f1") & f.normalization.eq("TIC"), "log2FC"].iloc[0], math.log2(6))
            self.assertFalse(f.assignment_approved.any())
            with self.assertRaises(FileExistsError):worker.run(path, root/"result")

    def test_identity_conflict_checksum_and_approval_fail_closed(self):
        with tempfile.TemporaryDirectory() as t:
            root=Path(t);job,path,d=self.fixture(root)
            with np.load(root/"arrays.npz", allow_pickle=False) as z:a,valid=worker.validate_arrays(z)
            for col, value in [("spectrum_id", "wrong"), ("x", 999), ("spectrum_index_0based", 1), ("assignment_status", "ambiguous")]:
                changed=d.copy();changed.loc[0,col]=value
                with self.assertRaises(ValueError):worker.align_assignments(changed,a,"A")
            with self.assertRaises(ValueError):worker.align_assignments(d.iloc[:3],a,"A")
            job["allow_unapproved_sensitivity"]=False;path.write_text(json.dumps(job),encoding="utf8")
            with self.assertRaisesRegex(ValueError,"Unapproved"):worker.run(path,root/"result")
            (root/"targets.csv").write_text("changed",encoding="utf8")
            with self.assertRaisesRegex(ValueError,"SHA-256"):worker.run(path,root/"result")


if __name__ == "__main__":
    unittest.main()
