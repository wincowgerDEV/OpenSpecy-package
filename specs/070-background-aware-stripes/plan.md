# Background-aware FTIR stripe correction

## Scope

Package/scientific change. Export `correct_ftir_stripes()` and expose it in
`automate_particle_analysis()` via `stripe_correction = TRUE`. Preserve
existing defaults. Verify that `metric = "SNiff"` works through the usual
in-memory and file-backed particle-analysis paths and document its threshold
scale.

## Decisions

- Fit the reproducible 16-column phase pattern on the native rectangular
  absorbance grid. Keep the original strong-pattern gate and use the latest
  background-aware weak-pattern screen with a six-pixel buffer around strong
  detections. Use the fixed screening windows and unit Gaussian from the
  benchmark. Subtract the shared spectral shape only when widespread
  background persists and the two halves agree.
- Return native corrected spectra with their metadata, coordinate order and
  attributes. Require enough independent fit support to make a correction.
  Compute scores in bounded Gaussian slabs with a three-row halo.
- Run the opt-in correction before optional particle-workflow smoothing.
  FileSpecs use the existing in-memory region path when correction is selected.
  The usual streaming and in-memory SNiff paths retain their thresholds.
- The shared R source change triggers the hosted static gate.

## Verification

- [x] Synthetic raster phase contrast fell from 0.947 to 0. Focused tests
  passed all 428 assertions, including object invariants, a no-op control, and
  in-memory and file-backed particle analysis with SNiff.
- [x] On Blue spheres (B), the native raster's candidate background pixels
  above SNiff 50 fell from 11,756 to 253 and phase contrast fell from 0.697 to
  0.010. The combined detection rule (Signal Times Noise > 0.01 or
  SNiff > 50) matched the prototype's 58,483 selected pixels and 89
  connected components with at least two pixels.
- [x] Generated package help and exports with roxygen2 8.0.0 through
  `devtools::document()` and inspected the diff. Hosted static checks passed
  all 391 assertions.
- [x] The broad local suite reported 5,456 passes, 3 skips and 18 failures.
  The failures came from Shiny onboarding and file reads in existing
  reference-library, model reporting, and SpecyPro export tests. The nine
  reference-library and model reporting file-read errors reproduced on the
  clean starting commit.
