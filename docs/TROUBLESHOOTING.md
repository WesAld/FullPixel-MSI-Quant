# Troubleshooting

- **Rscript is unavailable:** install R separately, restart PowerShell and use the provided dependency installer/launcher, which discovers standard Windows R installations.
- **Python packages are missing:** run the installer with the intended Python interpreter available on PATH. The optional demonstration additionally requires `pyimzML==1.5.5`.
- **Target table rejected:** inspect and confirm feature-ID and m/z mappings. The synthetic example supplies the canonical annotation fields required by the legacy full-pixel merge; blank fields remain blank.
- **Assignment integrity failure:** retain the CSV and matching `.roi.json` together. Register the same original acquisition and segmentation. Do not edit checksums or bypass a failed replay.
- **Empty or conflicting specimen:** review cluster selection, connected components, anchors and explicit separators. The application does not automatically fill holes.
- **Non-estimable fold change:** inspect valid-pixel counts and zero group/region means. Do not add a pseudocount to force a finite value.
- **Existing output directory:** choose a new run/export name. Reproducibility records are not overwritten.
- **Slow acquisitions:** allow original-file verification and extraction to finish; inspect the recorded progress and failure logs. A restored run is not fresh extraction.

Report reproducible software issues in the [issue tracker](https://github.com/WesAld/FullPixel-MSI-Quant/issues). Use synthetic or shareable inputs and remove confidential paths from reports.
