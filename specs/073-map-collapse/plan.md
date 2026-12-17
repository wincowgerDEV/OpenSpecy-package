# Map display and connected particle thresholds

Package performance and bundled app behavior. Preserve exact raw grid order,
metadata, file IDs and Total Signal, including non-finite values. Avoid
unnecessary copies for single-region H5 reads and bound signal, spectral
and spatial smoothing workspaces. Use the existing Spatial Smooth node
once after crop on ordinary maps, correcting accidental double filtering.
Check single-pass equivalence within 1e-12 including block boundaries, measure
the original file, and run focused and full package tests.
Hosted impact includes the shared Shiny signal calculation and map exports.
Map compact scores back to source IDs for every metric. Compare all 208 Test
Map pixels with the expanded spectra and verify the local and hosted CSVs.
Omit match percentages when there are no scores and verify recovery after
enabling the threshold required for particle grouping.
Keep the Run gate as owner. No file means no analysis. A staged upload or
relevant change marks Run dirty. Run commits settings and publishes the
canonical result or a diagnostic that allows correction and retry.
Display changes must leave the result current.

- Use direct intensity sums for app Total Signal, including legacy settings. Keep the explicit R log metric unchanged. Show H5 controls only for embedded registered images.
- Share one live signal mask between the map and Good Signal summary.
- Offer three connected strategies directly in Particle ID Strategy.
- Gate library and preprocessing work, cache registered image geometry and
  update selection and opacity without serializing another grid.
- Update Connected Threshold Regions in the pipeline diagram. Choose pixel
  eligibility separately from final particle confidence in memory and on disk.
- Verify the supplied H5, threshold combinations, plot behavior, browser
  interaction and hosted static checks. No package API or release changes.

## Performance checks

- In full-memory mode, reuse the active local H5 until its path, size or
  timestamps change. Re-selecting a file discards the materialized source.
  No separate copy is kept. Raw signal depends on the spatial source,
  intensity correction and range, independently of spectral smoothing.
- With the supplied CSV, elapsed time from Run to heatmap was 52 s before
  and 44–51 s after. Peak R working set dropped from 12.9 to 8.7 GiB.
  A repeat Run enabling spectral smoothing took 77 s. Full-file timings
  are measurements on the development machine, not acceptance limits.
- With spatial smoothing enabled, the single-pass implementation using
  mmand took 231 s and the complete-grid convolution took 121 s end to end.
  Non-finite and incomplete grids retain the mmand implementation.
- Run benchmarks/large_map_memory.R from the repository root for repeated
  comparisons against the original kernels. Tests cover cube layout,
  file ID, non-finite signal, signed derivatives and Gaussian seams.

