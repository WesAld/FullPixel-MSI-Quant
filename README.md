<div align="center">

# MALDIPixelQuant

<img src="docs/images/MALDIPixelQuant_Logo.png" width="280" alt="MALDIPixelQuant logo">

*Quantitative analysis of MALDI mass spectrometry imaging data*

[![Latest stable release](https://img.shields.io/github/v/release/WesAld/FullPixel-MSI-Quant)](https://github.com/WesAld/FullPixel-MSI-Quant/releases/latest)
[![CI](https://github.com/WesAld/FullPixel-MSI-Quant/actions/workflows/release-integrity.yml/badge.svg)](https://github.com/WesAld/FullPixel-MSI-Quant/actions/workflows/release-integrity.yml)
[![MIT License](https://img.shields.io/github/license/WesAld/FullPixel-MSI-Quant)](LICENSE)
[![Platform: Windows](https://img.shields.io/badge/Platform-Windows-0078D4)](#quick-start)

</div>

## Overview

MALDIPixelQuant is a locally executed R Shiny application for reproducible full-pixel and spatial region-of-interest quantification of MALDI-MSI data.

- **Full-pixel quantification:** direct extraction from original centroided spectra.
- **Spatial ROI quantification:** SSC-guided specimen delineation and regional quantification.
- **Jackknife robustness:** matched biological replicate sensitivity analysis.
- **Reproducible exports:** transparent quantitative workbooks and reproducible analytical records.

## Scientific workflow

<p align="center"><img src="docs/images/MALDIPixelQuant_Workflow_Web.svg" width="640" alt="Original MSI spectra and MZmine targets enter MALDIPixelQuant. Full-pixel analysis uses nearest-centroid extraction, Raw/TIC/RMS/Median, biological replicate summaries and optional jackknife. Spatial ROI analysis uses SSC-guided regions, target-window centroid sums, Raw/full-spectrum TIC and regional means and log2 fold changes. Both produce reproducible quantitative exports."></p>

## Quick start

**Requirements:** Windows 10/11 (Windows 11 x64 is the primary tested platform), R 4.6.0 recommended, Python 3.10 or newer, and internet access to install dependencies. R and Python must be installed separately. Other operating systems are outside the current validation claim.

1. [Download the stable v2.1.0 ZIP](https://github.com/WesAld/FullPixel-MSI-Quant/releases/download/v2.1.0/FullPixel-MSI-Quant-v2.1.0.zip), extract it, and open PowerShell in its root folder. Verify the archive using the checksum files on the [release page](https://github.com/WesAld/FullPixel-MSI-Quant/releases/tag/v2.1.0).
2. Install dependencies:

   ```powershell
   powershell.exe -ExecutionPolicy Bypass -File .\Install-Dependencies.ps1
   ```

3. Launch the application:

   ```powershell
   powershell.exe -ExecutionPolicy Bypass -File .\Launch-FullPixel-MSI-Quant.ps1
   ```

4. Create a project and register your data, or follow the [synthetic demonstration](docs/DEMONSTRATION.md).

The stable release is **v2.1.0**. Changes on the default branch after that tag are development/documentation changes, not replacement release assets. Scientific inputs and outputs stay in your chosen local folders.

## Application preview

All examples below use **synthetic demonstration data**, not biological measurements.

| Full-pixel workflow | Spatial ROI assignment |
|---|---|
| ![Synthetic full-pixel quantification workflow](docs/images/02_Full_Pixel_Quantification.png) | ![Synthetic SSC-guided specimen assignment](docs/images/03_Spatial_ROI_Assignment.png) |

See the [complete screenshot gallery](docs/APPLICATION_GALLERY.md).

## Analytical functionality

| Workflow | Extraction and summary |
|---|---|
| Full-pixel | Select the nearest centroid within the configured mass tolerance. Summarize pixels within each sample, then biological replicates. Optional leave-one-matched-pair-out jackknife assesses effect-direction sensitivity. |
| Spatial ROI | Sum original centroids within the fixed Â±10 ppm target window. Use SSC clusters, anchors and four-neighbour connected components to define specimens. Compute regional means and logâ‚‚FC for explicit numerator/reference comparisons. |

Full-pixel processing supports Raw, TIC/spectrum-sum, RMS and median normalization; normalized values are scaled by 1,000,000. Spatial ROI supports Raw and unscaled full-spectrum TIC, dividing once by the original full-spectrum sum. These extraction and scaling conventions are deliberately distinct.

Regional means include valid zero-intensity pixels. Invalid observations remain distinguishable from zeros. No pseudocounts or imputation are used. MSI pixels are not independent biological replicates. All-feature ROI selection extracts registered MZmine targets; it does not detect new features, and molecular names are not required.

Optional independent quantitative correspondence is descriptive, not statistical significance or proof of quantitative equivalence. Putative annotations are not confirmed identities. Excel exports retain calculations, feature identities and provenance; assignment CSV/JSON pairs support checksummed membership replay.

## Documentation

- [Installation and full-pixel user guide](docs/USER_GUIDE.md)
- [Spatial ROI quantification](docs/SPATIAL_ROI.md)
- [Scientific methodology](docs/SCIENTIFIC_METHOD.md)
- [Synthetic demonstration and tutorial](docs/DEMONSTRATION.md)
- [Output interpretation](docs/OUTPUTS.md)
- [Validation and reproducibility](docs/VALIDATION.md)
- [Troubleshooting](docs/TROUBLESHOOTING.md)
- [Application gallery](docs/APPLICATION_GALLERY.md)

## Citation

> Alderden, W. (2026). *MALDIPixelQuant: full-pixel and spatial ROI quantification* (Version 2.1.0) [Computer software]. GitHub. https://github.com/WesAld/FullPixel-MSI-Quant/releases/tag/v2.1.0

Machine-readable metadata are in [CITATION.cff](CITATION.cff). No software DOI or article DOI is asserted.

## Version history

- **2.1.0:** integrated Spatial ROI Quantification, SSC-guided assignment, annotated/all-imported feature selection, regional results, optional quantitative correspondence, reproducible Excel exports and assignment replay.
- **2.0.2:** dependency discovery and portable validation improvements for the full-pixel workflow.
- **2.0.0â€“2.0.1:** selectable normalization, optional matched jackknife and redesigned application workflows.
- **1.x:** original public full-pixel release series.

See [Changelog](CHANGELOG.md) and [v2.1.0 details](docs/RELEASE_2.1.0.md). Historical analyses retain their actual execution version; they are not retrospectively attributed to v2.1.0.

## License

[MIT License](LICENSE). Copyright Â© 2026 Wessel Alderden. See [Contributing](CONTRIBUTING.md) and [Security](SECURITY.md) for support and reporting.

## Acknowledgements

FullPixel-MSI-Quant was developed by Wessel Alderden with assistance from OpenAI Codex during software implementation, testing, and documentation.
