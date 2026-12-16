# Particle summary plots

Bundled Shiny behavior. Extend the Material Class Plot diagram node and
thresholded particle figure archive. Shared hosted code requires static gates.
No new processing stage, controls, dependencies or package API.

Keep particle size at 1 pixel unless explicitly calibrated. Separate the
upload node's stage coordinates from particle measurements. Ignore inactive
calibration on settings import. Give all summary charts a common size based
on the longest wrapped material label and the number of classes. Test crowded
plots, manual calibration, default units, exports and coordinate registration.

- Sum calibrated particle area by displayed class, including unknown, with
  an aggregate matching the count panel. Do not infer area from counts.
- Hold the final Run particles fixed. Count winning library matches labeled
  plastic and strictly above 0 through 1 by tenths. Report their percentage
  of all particles and of all passing scores. Repeat both ratios weighted by
  particle area in the interactive and downloaded threshold plots. Omit undefined percentages.
  Draw the enabled Run cutoff. No model probabilities or pixel proxies.
- Verify calibration, types, ties, missing data and archive output with
  focused tests, local browser smoke and hosted static checks.
