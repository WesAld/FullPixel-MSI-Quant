# Spatial ROI Quantification

## Inputs and import

1. Open or create an application project. In **MZmine Feature List**, select the
   aligned CSV for each ion mode and confirm its feature ID and experimental m/z
   mappings. Optional annotation columns identify the annotated subset; names are
   not required for all-feature extraction.
2. In **Spatial ROI â†’ Import data**, register the original centroided imzML file
   and its matching IBD. Their UUID, checksums and original coordinates are verified.
   Select the Python executable under Advanced settings if discovery is unsuitable.
3. Import a saved Cardinal/MSI.EAGLE SpatialShrunkenCentroids RDS object (including
   compatible MSI.EAGLE caches saved with saveRDS), or complete SSC assignments.
   A single model is selected automatically; explicitly choose among multiple models.
   A screenshot or rendered segmentation image is not a segmentation model. CSV
   assignments must cover every original coordinate; filtered tables are rejected.
4. Optionally import an independent quantitative workbook or CSV. A native
   All_Features normalization sheet supplies its stored full-data log2FC, not a
   jackknife omission or an average of per-pair effects. For external tables map
   unique feature IDs, measured masses, normalization and numerator/reference.

## Assign regions

Select specimen-associated clusters, add specimens and place anchors. Shared
clusters are allowed. The module uses four-neighbour connected components on
original coordinates. Explicit boundaries can separate treatments; competing
anchors cause a conflict that blocks approval. Review both synchronized viewers,
pixel counts, all unassigned coordinates and the integrity status. No automatic
hole filling, smoothing, background removal or target-ion-based region selection
is performed. Approve only the intended membership. Edits invalidate approval.

Saved assignment CSVs require their matching .roi.json sidecar. Replay verifies
original-map identity, canonical pixel membership, configuration and specimen
metadata. UTF-8 CSV text preserves Unicode names across locales. Invalid encoding,
metadata corruption, membership changes and mismatched sources are rejected.

## Quantification

Choose **All annotated molecular features** or **All imported MZmine features,
including unannotated features**; available/selected counts come from the imported
catalog. Configure explicit numerator/reference specimens and an output parent.
The fixed regional extraction sums original centroids in Â±10 ppm and divides by
the retained full-spectrum TIC exactly once. RAW and TIC are both stored. Invalid
spectra are distinguished from valid zero signals. Arithmetic regional means
include valid zeros. No pseudocount, imputation or new feature detection is used.

Additional saved region definitions can be retained as separate sensitivity
analyses. Unapproved sensitivity definitions require explicit execution permission;
this is not scientific approval or automatic replacement of a primary definition.
Confirm reference direction and matching normalization before correspondence export.
Execute quantification and monitor its progress. Existing runs are never overwritten.

## Results and export

Select an Excel filename and absolute export folder, then **Export Excel workbook**.
The four worksheets are Regional Quantification, Calculation Data, Pixel Assignments
and Analysis Settings; a confirmed independent reference adds Correspondence.
Two-specimen/one-comparison Calculation Data has 23 visible columns. Larger designs
expand dynamically. Named Excel tables and identity-based live formulas remain
correct after sorting and filtering. Formula caches permit inspection before native
Excel recalculation. Finite subnormal values outside Excel's numerical range cause
an explicit export error rather than silent conversion to zero.

The adjacent Replay_Inputs folder contains portable assignment CSV/JSON pairs.
Keep both together. Source checksums, parameters and definitions are recorded.
The workbook does not bundle original spectra. A restored run is labelled as such
and must not be described as fresh extraction.

Correspondence retains disagreements, weak effects and non-estimable matches.
Directional agreement is descriptive; zero effects are not an inferred biological
response. The descriptive threshold is log2(1.2). Regional observations describe
this acquisition and are not independent biological replication.

The public launcher establishes a UTF-8 process character locale for Shiny text
rendering. It does not change Windows settings. Assignment CSV encoding is handled
explicitly and independently, and cross-locale replay is tested under C, CP1252
and UTF-8; a UTF-8 startup locale is not used as a substitute for portable files.
