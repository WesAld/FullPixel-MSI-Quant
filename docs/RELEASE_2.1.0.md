# FullPixel-MSI-Quant v2.1.0 — Spatial ROI Quantification Update

Adds integrated Spatial ROI Quantification alongside the preserved full-pixel
workflow. Includes SSC import and connected-region assignment, dynamic MZmine
feature selection, original-spectrum RAW/TIC extraction, regional effects,
optional quantitative correspondence and live-formula Excel exports.

Assignment interchange uses explicit UTF-8 with strict integrity checks.
Existing ASCII exports remain compatible. Non-UTF-8 text with unverified encoding
is rejected rather than guessed. Correct previously corrupted exports from their
original source/configuration; the software cannot infer lost characters.

The original full-pixel workflow retains its registered nearest-centroid logic.
Regional extraction sums centroids; the methods must not be described as identical.
Tests generate synthetic fixtures. Cardinal is needed for saved
SSC model imports; compatible coordinate CSV/XLSX imports do not require it.

Earlier scientific analyses retain their recorded execution version and commit;
v2.1.0 must not be retrospectively cited as their implementation.

Imported regional definitions require dataset-specific scientific review.
Successful software execution does not establish specimen identity or biological validity.
