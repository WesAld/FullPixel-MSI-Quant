# Changelog

All notable changes to MALDIPixelQuant are documented here.

## [Unreleased]

- Improve repository navigation, scientific workflow artwork, citation metadata and reproducible synthetic demonstrations.

## [2.1.0] - 2026-12-10

- Add the integrated four-stage Spatial ROI Quantification workflow with SSC-guided
  connected specimen regions, user-defined specimens and comparisons.
- Support annotated or all registered MZmine targets, RAW/TIC regional summaries,
  optional independent quantitative correspondence and separate sensitivity regions.
- Export transparent Excel tables with live formulas and portable pixel assignments.
- Preserve Unicode assignment metadata across Windows character locales using
  explicit UTF-8 CSV serialization and parsing; reject malformed UTF-8.
- Isolate optional import state so sensitivity/reference files do not invalidate
  unchanged primary assignments; preserve the registered engine bytes on checkout.
- Retain the existing full-pixel scientific core and all prior release history.

## [2.0.2] - 2026-11-19

### Fixed

- Added automatic discovery of installed R versions for the Windows dependency
  installer when `Rscript.exe` is not on `PATH`.
- Declared PyYAML as a required Python dependency for release verification.
- Made result-export provenance and its regression tests portable to GitHub
  source archives that do not contain Git metadata.

### Scientific compatibility

- No analytical implementation, scientific calculation, or validated-source
  file changed relative to V2.0.1.

## [2.0.1] - 2026-11-19

### Changed

- Updated public version metadata and documentation.
- Removed obsolete public-facing classification wording and an unused local
  build-ignore entry.
- Refreshed release checksum information.

### Scientific compatibility

- No scientific calculation, normalization, aggregation, fold-change,
  jackknife, QC, or validated-source code changed relative to V2.0.0.

## [2.0.0] - 2026-11-19

### Added

- Selectable Raw, TIC/spectrum-sum, RMS, and Median primary intensity
  strategies with method-aware provenance and workbook sheet contracts.
- Optional matched biological-replicate-pair jackknife robustness analysis for
  eligible two-group projects, including the `Jackknife_Log2FC` worksheet.
- Redesigned MALDIPixelQuant interface for project creation, dataset
  configuration, validation, workflow monitoring, results, and provenance.
- Researcher-facing **Freeze / Export Result** for validated completed runs,
  with normalization-aware filenames, hash verification, overwrite protection,
  and provenance linkage.

### Changed

- Hardened input validation, normalization selection persistence, workflow
  state recovery, method-aware all-features export, and Windows subprocess
  handling for deep application and project paths.
- Optional unused dependency warnings remain available in technical details but
  no longer make an otherwise compatible selected workflow appear unready in
  Standard Mode.
- Public application, package, documentation, and citation identity is now
  MALDIPixelQuant V2 / 2.0.0.

### Compatibility

- Legacy spectrum-sum calculations and TIC-named workbook contracts remain
  backward-compatible.
- The frozen scientific source under `validated-source/` is unchanged.
- V1 tags, releases, and Git history remain available.

### Validation

- Raw, TIC/spectrum-sum, RMS, and Median GUI selection, persistence, execution,
  final workbook generation, and export were validated end to end with external
  Positive- and Negative-mode MALDI-MSI data.
- The V2 spectrum-sum end-to-end regression was backward-compatible with V1
  within the established numerical tolerance.
- The automated R and Python suites and frozen scientific-core integrity checks
  pass for the release candidate.
- RMS and Median are not claimed to be scientifically superior to
  spectrum-sum.

## [1.1.1] - 2026-08-01

### Fixed

- Windows launcher now locates `Rscript.exe` automatically through `PATH` and
  common system and user R installation directories.
- Launching from PowerShell now opens the Shiny application in the default
  browser automatically.
- The R launch script now accepts an explicit browser-launch argument.

## [1.1.0] - 2026-08-01

### Added

- GUI control for selecting either the validated v1.0.0 tolerance or a custom
  strict combined ppm/Da tolerance.
- Custom strict mode accepts both a ppm value and an absolute Da half-window and
  uses whichever produces the narrower window for each target m/z.
- Configuration validation, execution-request propagation, provenance display,
  and focused automated tests for combined mass tolerances.

### Fixed

- Interactive mass-tolerance settings are saved from the GUI and persist in the
  project configuration.
- Windows workflow requests resolve and record the concrete `Rscript.exe` path
  before adapter execution.

### Validation

- End-to-end custom strict workflows completed with external positive- and
  negative-mode data using 5 ppm and an absolute half-window of 0.0015 Da.
- Request metadata and executed extraction copies confirmed the strict
  `pmin()` extraction rule.
- Custom strict combined settings remain classified as Technical Validation
  Candidate overrides. The four frozen scientific scripts remain unchanged.

## [1.0.0] - 2026-08-01

### Added

- Local R Shiny application for full-pixel MALDI-MSI quantification.
- Registration of centroided imzML/IBD sample pairs.
- Registration and column mapping of aligned and annotated MZmine tables.
- Positive, negative, or combined ion-mode workflows.
- Quantify Samples Only mode with individual sample outputs.
- Generic two-group comparison mode with equal replicate counts.
- Multi-group mode with one reference, multiple treatments, and unequal
  replicate counts.
- Per-pixel spectrum-sum normalization at a scale of 1,000,000.
- Full-pixel, strong-pixel intensity, and detection-fraction readouts.
- Putative annotation integration with quantitative-preservation checks.
- All-features comparison export retaining annotated and unannotated features.
- Six-sheet comparison workbooks and five-sheet quantify-only workbooks.
- Artifact hashing, run records, validation records, logs, and provenance.
- Retry-safe workflow execution and result-download validation.
- Frozen scientific source verification using registered SHA-256 hashes.

### Validation

- End-to-end quantify-only workflow tested with external Positive-mode data.
- End-to-end generic two-group workflow tested with external Positive and
  Negative data.
- End-to-end multi-group workflow tested with external Positive-mode data.
- Workbook structure, feature retention, sample columns, comparison columns,
  MZmine scores, QC records, and Excel formula integrity reviewed.
- Release remains classified as a Technical Validation Candidate because an
  independent scientific reference oracle has not been established.

[Unreleased]: https://github.com/WesAld/FullPixel-MSI-Quant/compare/v2.1.0...HEAD
[2.0.2]: https://github.com/WesAld/FullPixel-MSI-Quant/compare/v2.0.1...v2.0.2
[2.0.1]: https://github.com/WesAld/FullPixel-MSI-Quant/compare/v2.0.0...v2.0.1
[2.0.0]: https://github.com/WesAld/FullPixel-MSI-Quant/compare/v1.1.1...v2.0.0
[1.1.1]: https://github.com/WesAld/FullPixel-MSI-Quant/compare/v1.1.0...v1.1.1
[1.1.0]: https://github.com/WesAld/FullPixel-MSI-Quant/compare/v1.0.0...v1.1.0
[1.0.0]: https://github.com/WesAld/FullPixel-MSI-Quant/releases/tag/v1.0.0

[2.1.0]: https://github.com/WesAld/FullPixel-MSI-Quant/compare/v2.0.2...v2.1.0
