import math
import unittest
import numpy as np
import sys
from pathlib import Path
sys.path.insert(0,str(Path(__file__).resolve().parents[2]/'tools'))
from spatial_roi_quantification_worker import summarize
class ExportSumsTests(unittest.TestCase):
 def test_actual_sums_include_zeros_and_are_independent_of_rounded_means(self):
  x=np.array([[0.,1e16],[2.,1.],[4.,1.]])
  r=summarize(x,np.ones(3,bool),np.ones(3,bool),np.ones_like(x))
  np.testing.assert_equal(r['intensity_sum'],[6.,math.fsum([1e16,1.,1.])])
  self.assertEqual(r['valid_pixels'],3);self.assertEqual(r['zero'][0],1)
 def test_sum_overflow_is_recorded_without_changing_finite_mean(self):
  x=np.array([[1.7e308],[1.7e308]])
  r=summarize(x,np.ones(2,bool),np.ones(2,bool),np.ones_like(x))
  self.assertTrue(math.isinf(r['intensity_sum'][0]));self.assertEqual(r['mean'][0],1.7e308)
  self.assertEqual(r['scaled_intensity_sum'][0],2);self.assertEqual(r['intensity_scale'][0],1.7e308)
if __name__=='__main__':unittest.main()
