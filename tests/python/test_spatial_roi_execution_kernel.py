from pathlib import Path
import sys
import unittest
import numpy as np
sys.path.insert(0,str(Path(__file__).resolve().parents[2]/"tools"))
import spatial_roi_registered_extraction as adapter

class ExecutionKernelTests(unittest.TestCase):
    def equal(self,mz,intensity,targets):
        a=adapter.engine.measure(mz,intensity,targets,10);b=adapter.measure_registered(mz,intensity,targets,10)
        for x,y in zip(a,b):np.testing.assert_equal(x,y)

    def test_exact_random_spectra_duplicate_masses_and_window_edges(self):
        rng=np.random.default_rng(20261209)
        for dtype in [np.float32,np.float64]:
            for n in [1,100,1000]:
                mz=np.sort(rng.uniform(200,800,n)).astype(dtype);intensity=rng.uniform(0,1e8,n).astype(dtype)
                targets=np.r_[mz.astype(float),rng.uniform(200,800,400),mz[0],mz[0]]
                self.equal(mz,intensity,targets)
        t=np.array([100.,200.,200.]);half=t*10*1e-6
        mz=np.sort(np.r_[t-half,t+half,np.nextafter(t-half,-np.inf),np.nextafter(t+half,np.inf)])
        self.equal(mz,np.arange(len(mz),dtype=float),t)

    def test_invalid_zero_unsorted_and_nonfinite_reference_paths(self):
        t=np.array([100.,150.])
        for mz,v in [(None,None),(np.array([]),np.array([])),(np.array([100.,150.]),np.array([0.,0.])),(np.array([150.,100.]),np.array([1.,2.])),(np.array([100.,np.nan]),np.array([1.,2.])),(np.array([100.,150.]),np.array([1.,np.inf])),(np.array([100.,150.]),np.array([1.,-1.])),(np.array([100.]),np.array([1.,2.])),(np.array([100.,150.]),np.array([1.7e308,1.7e308]))]:
            self.equal(mz,v,t)

if __name__=='__main__':unittest.main()
