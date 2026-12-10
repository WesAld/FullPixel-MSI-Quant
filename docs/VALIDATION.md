# Validation and reproducibility

## Version-specific evidence

The published **v2.1.0**, commit `74fb52111f2775415615031ff947857d802d60cc`, completed the following release checks on 10 December 2026. These are historical release results, not live test counters.

| Validation component | v2.1.0 release result |
|---|---|
| Python regression tests | 59 passed |
| Cross-locale encoding cases | 63 passed |
| Hosted CI jobs across four release-related workflow runs | 8/8 passed |
| Complete R scientific suite | Passed without failures or skips |

See the [public Actions history](https://github.com/WesAld/FullPixel-MSI-Quant/actions/workflows/release-integrity.yml) and [merged v2.1.0 pull request](https://github.com/WesAld/FullPixel-MSI-Quant/pull/2). Each CI workflow has Python/repository-integrity and Windows R-scientific jobs. The eight-job total covers four workflow runs; it is not eight distinct job definitions.

Release workflow records: [integration push](https://github.com/WesAld/FullPixel-MSI-Quant/actions/runs/48555720762), [pull request](https://github.com/WesAld/FullPixel-MSI-Quant/actions/runs/48555850797), [main branch](https://github.com/WesAld/FullPixel-MSI-Quant/actions/runs/48556730695), [tag](https://github.com/WesAld/FullPixel-MSI-Quant/actions/runs/48557703938).

## What the checks cover

- Original centroid extraction, target-window boundaries, invalid spectra and full-spectrum TIC preservation.
- Full-pixel normalization routing, regional aggregation including valid zeros, explicit non-estimable effects and matched-pair jackknife calculations.
- Exact molecular feature identity, retention of unnamed targets and annotated/all-imported shared-target equivalence.
- Coordinate membership, connected components, assignment conflicts, checksum integrity and exact configuration replay.
- UTF-8 specimen metadata and strict rejection of invalid encoding across Windows character locales.
- Excel table formulas, numerical caches, numerical-range safeguards and source-result reconciliation.
- Frozen scientific-core hashes, repository contracts and distribution hygiene.

These regression checks establish tested software behavior. Dataset-specific numerical checks apply only to their tested acquisitions and configurations. Neither demonstrates biological validity, molecular identity, clinical suitability or equivalence between independently acquired experiments.

## Reproduce the checks

From the source root, install the documented dependencies and make Python and Rscript available on PATH:

```powershell
$env:PYTHONDONTWRITEBYTECODE = '1'
python -B tools/verify_release.py
python -B tools/validate_contracts.py
python -B tools/validate_generalization.py
python -B -m unittest discover -s tests/python -p 'test_*.py' -v
Rscript tools/verify_scientific_core.R
$env:FULLPIXEL_MSI_QUANT_ROOT = (Get-Location).Path
Rscript -e 'pkgload::load_all(".", quiet=TRUE); testthat::test_dir("tests/testthat", reporter="summary", stop_on_failure=TRUE)'
```

Cross-locale serialization/replay cases are included in `tests/testthat/test-spatial-roi-encoding.R`; the complete R suite runs them. Existing tests must not be weakened to accommodate documentation or examples. Python bytecode should remain outside the distributable source tree.

## Reproducible demonstration

The [demonstration](DEMONSTRATION.md) creates synthetic original spectra outside the repository. Its expected values are computed from the generating model, then checked against the unchanged extraction and aggregation services. It is an executable example, not independent biological validation or an external cross-software oracle.

## Scientific integrity and environment

The four files in `validated-source/` remain byte-identical to their registered SHA-256 values in `config/scientific_core_manifest.yml`. The Spatial ROI reference engine also has a separately enforced registered identity. Historical analyses retain their recorded implementation and environment; the stable v2.1.0 citation must not replace a historical execution citation.

The principal release environment used Windows 11 x64, R 4.6.0 UCRT, Cardinal 3.14.0, data.table 1.18.4, stringr 1.6.0, matrixStats 1.5.0, openxlsx 4.2.8.1 and Shiny 1.14.0. Dependency ranges and current package availability can affect fresh installations; this is not a fully locked historical environment. Linux Python CI does not establish support for the complete application outside Windows.

Full-pixel nearest-centroid extraction and Spatial ROI centroid summation are different methods. Their TIC scaling also differs. Sensitivity, correspondence and directional stability are descriptive; pixels are not biological replicates. No clinical or diagnostic validation is claimed.

## Checksum scope

`RELEASE_SHA256SUMS.txt` remains the immutable v2.1.0 release record. It describes the tagged release tree, not later documentation changes. Review snapshots use separately named local checksum inventories; no release manifest is regenerated or presented as a checksum of the evolving branch.
