# UI helpers ----
app_static_asset_url <- function(path) {
  candidates <- c(
    file.path("www", path),
    system.file("shiny", "www", path, package = "OpenSpecy")
  )
  source <- candidates[file.exists(candidates)][1L]
  version <- if(length(source) && !is.na(source)) {
    unname(tools::md5sum(source))
  } else {
    "bundled"
  }
  paste0(path, "?v=", version)
}

app_control_box <- function(input_id, label, value = FALSE, ...,
                            note = character(), topic = NULL) {
  if(!is.null(topic)) note <- app_guidance_text(topic)
  bs4Dash::box(
    width = 12,
    collapsed = TRUE,
    title = prettySwitch(
      inputId = input_id,
      label = label,
      inline = TRUE,
      value = value,
      status = "success",
      fill = TRUE
    ),
    footer = if(length(note)) {
      do.call(footnote, c(list("What this changes"), as.list(note)))
    },
    ...
  )
}

preprocessing_controls <- tagList(
  app_control_box(
    "make_rel_decision", "Min-Max Normalize", TRUE,
    topic = "min_max_normalize"
  ),
  app_control_box(
    "smooth_decision", "Smoothing / Derivative", TRUE,
    sliderInput("smoother", "Polynomial", min = 0, max = 5, value = 3),
    sliderInput("derivative_order", "Derivative Order",
                min = 0, max = 3, value = 1),
    sliderInput("smoother_window", "Wavenumber Window",
                min = 50, max = 200, value = 90, step = 5),
    prettySwitch("derivative_abs", "Absolute Value", inline = TRUE,
                 value = TRUE, status = "success", fill = TRUE),
    topic = "smoothing_derivative"
  ),
  app_control_box(
    "conform_decision", "Conform Wavenumbers", TRUE,
    selectInput(
      "conform_selection", "Conformation Technique",
      choices = c(
        "Mean Up" = "mean_up",
        "Linear Interpolation" = "interp",
        "Nearest" = "roll"
      ),
      selected = "mean_up"
    ),
    sliderInput("conform_res", "Wavenumber Resolution",
                min = 4, max = 16, value = 6),
    note = c(
      "Creates a regular shared wavenumber axis at the selected resolution.",
      "Mean Up only resamples the uploaded spectra up to the selected resolution when that resolution is finer than what was actually uploaded. Otherwise it leaves the canonical uploaded axis untouched. For spectral-library identification, temporary query and typed-partition reference copies are cropped to their shared support envelope before the reference is conformed, missing values inside that envelope are mean-filled, and Pearson correlation is calculated; groups with fewer than three shared points are skipped.",
      "Linear Interpolation and Nearest always resample the uploaded spectra to the selected resolution."
    )
  ),
  app_control_box(
    "intensity_decision", "Intensity Adjustment", FALSE,
    radioButtons(
      "intensity_corr", "Intensity Units",
      c("Absorbance" = "none", "Transmittance" = "transmittance",
        "Reflectance" = "reflectance")
    ),
    note = "Convert transmittance or reflectance input to absorbance-like values."
  ),
  app_control_box(
    "baseline_decision", "Baseline Correction", FALSE,
    selectInput(
      "baseline_method", "Baseline Method",
      choices = c(
        "Modified Polynomial (iModPolyFit+)" = "polynomial",
        "Fill Peaks (4S)" = "fill_peaks"
      )
    ),
    conditionalPanel(
      condition = "input.baseline_method == 'polynomial'",
      sliderInput("baseline", "Baseline Correction Polynomial",
                  min = 1, max = 20, value = 8),
      prettySwitch("refit", "Refit Polynomial", inline = TRUE,
                   value = FALSE, status = "success", fill = TRUE)
    ),
    conditionalPanel(
      condition = "input.baseline_method == 'fill_peaks'",
      sliderInput("baseline_lambda", "Primary Smoothing Penalty",
                  min = 0, max = 12, value = 4, step = 1),
      numericInput("baseline_hwi", "Local Half-Window (buckets)",
                   value = 50, min = 1, step = 1)
    ),
    sliderInput("iterations", "Iterations", min = 1, max = 100, value = 10),
    topic = "baseline_correction"
  ),
  app_control_box(
    "range_decision", "Range Selection", FALSE,
    prettySwitch("range_automate", "Automatic High-Tail Correction",
                 inline = TRUE, value = TRUE, status = "success", fill = TRUE),
    conditionalPanel(
      condition = "input.range_automate",
      numericInput(
        "range_artifact_ratio", "Artifact Ratio Threshold",
        value = 2, min = 1.1, step = 0.1
      )
    ),
    div(
      id = "manual_range_bounds",
      class = "openspecy-manual-range openspecy-inputs-disabled",
      shinyjs::disabled(
        numericInput("MinRange", "Manual Minimum Wavenumber", value = 300)
      ),
      shinyjs::disabled(
        numericInput("MaxRange", "Manual Maximum Wavenumber", value = 2000)
      ),
      div(
        class = "openspecy-quant-builder-actions",
        actionButton(
          "range_add", "Add Restriction",
          icon = icon("plus"), class = "openspecy-add-range-button"
        )
      ),
      div(
        class = "openspecy-saved-ranges",
        tags$h5("Saved Retained Ranges"),
        uiOutput("range_saved_definitions")
      )
    ),
    note = c(
      "Automatic mode scans the full processed wavenumber axis and crops a shared high tail only when its artifact ratio exceeds the threshold and the batch improves.",
      "Manual bounds are ignored and locked while automatic mode is on; turn it off to set the range yourself. The numeric minimum and maximum define one retained range. Choose Add Restriction to save it, enter another pair, and add again. Once at least one range is saved, only the saved list is active; for example, 800--2200 and 2420--3200 cm^-1 omit 2200--2420 cm^-1.",
      "When Raw / Spatially Smoothed Signal/Noise is selected, this range is also applied before the signal metric is calculated. Automatic high-tail selection for a file-backed map requires Load Entire File into Memory."
    )
  ),
  app_control_box(
    "co2_decision", "Flatten Region", FALSE,
    prettySwitch("co2_automate", "Automatic CO2 Correction",
                 inline = TRUE, value = TRUE, status = "success", fill = TRUE),
    conditionalPanel(
      condition = "input.co2_automate",
      numericInput(
        "co2_artifact_ratio", "Artifact Ratio Threshold",
        value = 2, min = 1.1, step = 0.1
      )
    ),
    numericInput("MinFlat", "Minimum Wavenumber", value = 2200,
                 min = 1, max = 6000, step = 1),
    numericInput("MaxFlat", "Maximum Wavenumber", value = 2420,
                 min = 1, max = 6000, step = 1),
    note = c(
      "Minimum and Maximum Wavenumber define the CO2 or artifact region tested by automatic mode and flattened when correction is retained.",
      "Automatic mode corrects that region only when its artifact ratio exceeds the threshold and the batch improves; manual mode uses the same bounds directly."
    )
  ),
  app_control_box(
    "spike_decision", "Remove Isolated Spikes", FALSE,
    selectInput(
      "spike_method", "Detection Method",
      choices = c(
        "Automatic MAD prominence and width" = "mad_prominence_width",
        "Legacy robust local residual" = "residual"
      ),
      selected = "mad_prominence_width"
    ),
    selectInput(
      "spike_direction", "Spike Direction",
      choices = c("Positive and negative" = "both",
                  "Positive only" = "positive",
                  "Negative only" = "negative"),
      selected = "both"
    ),
    conditionalPanel(
      condition = "input.spike_method == 'mad_prominence_width'",
      numericInput(
        "spike_width_threshold", "Maximum Spike Width (points)",
        value = 2, min = 1, step = 1
      ),
      numericInput(
        "spike_noise_multiplier", "Noise Multiplier",
        value = 10, min = 0.1, step = 0.5
      ),
      numericInput(
        "spike_interpolation_window", "Interpolation Window (points)",
        value = 5, min = 1, step = 1
      )
    ),
    conditionalPanel(
      condition = "input.spike_method == 'residual'",
      numericInput(
        "spike_residual_threshold", "Robust Residual Threshold",
        value = 8, min = 3, step = 0.5
      ),
      numericInput(
        "spike_residual_window", "Neighbor Points per Side",
        value = 5, min = 2, step = 1
      )
    ),
    note = c(
      "Detection Method defaults to Nicolas Coca Lopez's automatic two-sided method. It estimates noise as the raw median absolute deviation of first differences, accepts peaks no wider than Maximum Spike Width, and requires prominence above Noise Multiplier times that noise. Higher multipliers and lower widths are more conservative.",
      "Maximum Spike Width and Interpolation Window are measured in points. The window is the number of points searched on either side of each marked point. Detected points are excluded; a boundary uses the nearest clean value rather than a wrapped or sloped extrapolation.",
      "Legacy robust local residual compares each point with a wavenumber-aware neighbor prediction. Higher Robust Residual Threshold values are more conservative; Neighbor Points per Side controls the prediction context.",
      "Spike Direction limits detection to upward impulses, downward impulses, or both. The correction is a no-op while Remove Isolated Spikes is off, regardless of child values. Inspect Automatic Corrections Made because narrow real bands can resemble acquisition spikes."
    )
  ),
  app_control_box(
    "saturation_decision", "Remove Saturated Ranges", FALSE,
    selectInput(
      "saturation_mode", "Saturation Detection",
      choices = c("Automatic hard plateaus" = "auto",
                  "Detector ceiling" = "threshold"),
      selected = "auto"
    ),
    conditionalPanel(
      condition = "input.saturation_mode == 'threshold'",
      numericInput(
        "saturation_ceiling", "Detector Ceiling", value = 65535,
        min = 0, step = 1
      )
    ),
    sliderInput(
      "saturation_max_loss", "Maximum Shared-Axis Loss",
      min = 0, max = 0.7, value = 0.7, step = 0.05
    ),
    note = c(
      "Saturation Detection chooses either automatic hard-plateau detection (at least two adjacent, effectively constant values at a spectrum maximum) or a known detector ceiling.",
      "Detector Ceiling is expressed in the uploaded intensity units; threshold mode flags values at or above it, such as 65535 for appropriate 16-bit detector data.",
      "Maximum Shared-Axis Loss is the permitted fraction of wavenumber coverage removed from every spectrum (0.10 means 10%); lower values reject more proposals and the maximum is 0.70.",
      "Accepted intervals receive a one-sample guard and are removed identically across the batch. A proposal is a no-op when it exceeds the loss limit or leaves too few shared points, because reconstructing clipped peaks would be scientifically unsafe."
    )
  )
)

identification_controls <- tagList(
  bs4Dash::box(
    width = 12,
    title = div(
      class = "openspecy-box-title-with-switch",
      span("Identification Strategy"),
      prettySwitch(
        inputId = "identification_active", label = NULL, inline = TRUE,
        value = TRUE, status = "success", fill = TRUE
      )
    ),
    footer = do.call(
      footnote,
      c(list("Identification options"),
        as.list(app_guidance_text("identification_strategy")),
        list(paste(
          "Real-library matching evaluates applicable FTIR, Raman, and NIR",
          "support envelopes independently. Temporary query and reference",
          "copies are cropped to shared support before reference conformation,",
          "missing-value mean filling, and Pearson correlation; groups with",
          "fewer than three shared points are skipped. The selected match crops",
          "all visible spectrum traces to that same correlation interval. The",
          "committed processed data and downloads remain unchanged by this",
          "identification and display cropping."
        )))
    ),
    pickerInput(
      "id_spec_type", "Spectrum Type",
      choices = c(
        "All" = "all", "FTIR" = "ftir", "Raman" = "raman", "NIR" = "nir"
      ),
      selected = "all"
    ),
    pickerInput(
      "id_strategy", "Library Transformation",
      choices = c("Derivative" = "deriv", "No Baseline" = "nobaseline")
    ),
    pickerInput(
      "lib_type", "Library Type",
      choices = app_library_type_choices(), selected = "medoid"
    ),
    numericInput(
      "top_n_input", "Top N matches retained",
      value = 1, min = 1, max = 1000, step = 1
    ),
    conditionalPanel(
      condition = "input.lib_type != 'model'",
      prettySwitch(
        "top_n_per_organization", "Top N per Library Name",
        inline = TRUE, value = FALSE, status = "success", fill = TRUE
      ),
      tags$p(
        class = "text-muted",
        paste(
          "When enabled, this many matches are retained for each selected",
          "Library Name. When off, Top N applies across the full",
          "reference library. The best score overall remains the identity."
        )
      )
    )
  ),
  conditionalPanel(
    condition = "input.lib_type != 'model'",
    app_control_box(
      "filter_lib", "Filter Library", FALSE,
      pickerInput(
        "lib_org", "Library Name", choices = NULL,
        multiple = TRUE, options = list(`actions-box` = TRUE)
      ),
      note = "Limit matching to one or more named reference libraries."
    )
  )
)

advanced_controls <- tagList(
  app_control_box(
    "cor_threshold_decision", "Threshold Correlation", TRUE,
    numericInput("MinCor", "Minimum Value", value = 0.7,
                 min = 0, max = 1, step = 0.1),
    div(class = "openspecy-mini-plot", uiOutput("cor_plot_ui")),
    note = c(
      "Set the minimum match score used for a confident identification.",
      "Scores at or above the minimum pass. With signal/noise-only grouping, lower scores label the particle unknown. When grouping by correlation, low scores exclude pixels.",
      "For file-backed connected Mean maps, spectra are preprocessed and correlated in bounded chunks and only each pixel's winning score and identity are retained. Spatial smoothing, saturation correction, and automatic CO2/range decisions need the complete-file context; turn those steps off or enable Load Entire File into Memory."
    )
  ),
  app_control_box(
    "threshold_decision", "Threshold Signal / Noise", FALSE,
    selectInput(
      "signal_basis", "Signal/Noise Basis",
      choices = c(
        "Raw / Spatially Smoothed" = "raw_smoothed",
        "Fully Processed" = "fully_processed"
      ),
      selected = "raw_smoothed"
    ),
    fluidRow(
      column(6, numericInput("MinSNR", "Minimum Value", value = 4, step = 1)),
      column(6, numericInput("MaxSNR", "Maximum Value", value = 1e12, step = 1))
    ),
    selectInput(
      "signal_selection", "Signal Thresholding Technique",
      choices = c(
        "Signal Over Noise" = "run_sig_over_noise",
        "SNiff" = "SNiff",
        "Signal Times Noise" = "sig_times_noise",
        "Total Signal" = "tot_sig"
      )
    ),
    div(
      class = "openspecy-snr-preview-header",
      actionButton(
        "recalculate_snr", "Recalculate Preview", icon = icon("rotate"),
        class = "btn-sm openspecy-run-button openspecy-recalculate-button",
        title = paste(
          "Recompute the Signal/Noise Basis and preview histogram for the",
          "current settings without running the full analysis. Green means",
          "there are unpreviewed changes; dark means the preview is current."
        )
      )
    ),
    div(id = "snr_preview_container", class = "openspecy-mini-plot",
        uiOutput("snr_plot_ui")),
    note = c(
      "Signal/Noise Basis chooses what collapsing uses to decide which pixels are eligible: Raw / Spatially Smoothed uses the uploaded spectra, the selected Intensity Adjustment, optional Spatial Smooth, and active Range Selection, and it never Min-Max normalizes. Fully Processed applies the complete enabled preprocessing recipe, including Min-Max Normalize when that switch is on; file-backed maps do this in bounded chunks.",
      "Minimum and Maximum Value define a strict accepted interval on the selected metric scale: values must be greater than the minimum and less than the maximum. The histogram draws both current thresholds.",
      "Signal Over Noise is a local peak-to-noise ratio, Signal Times Noise emphasizes absolute response, and Total Signal adds the intensities across the selected wavenumbers for each spectrum. The heatmap and Good Signal percentage follow the current bounds. Recalculate Preview after changing the metric or basis.",
      "SNiff estimates amplitude SNR on the wavenumbers of the selected basis. It uses signal differences near 24 cm⁻¹ and adjacent third differences for noise, with a calibration fitted at 2, 4, 8, and 16 cm⁻¹. Select Raw / Spatially Smoothed when preprocessing takes spectral derivatives. Strong structured baselines can still affect the estimate.",
      "Pixels outside either bound are background only when Threshold Signal / Noise is on. Turning it off disables that black map mask but does not disable calculation of the selected metric.",
      "The preview histogram and Signal map update on Run or Recalculate Preview. A new upload resets the preview until the first calculation."
    )
  ),
  app_control_box(
    "collapse_decision", "Collapse Particle Spectra", FALSE,
    pickerInput(
      "collapse_type", "Collapse Function",
      choices = c("Mean", "Median", "Geometric Mean"), selected = "Mean"
    ),
    pickerInput(
      "particle_id_strategy", "Particle ID Strategy",
      choices = c(
        "Signal/Noise" = "signal",
        "Correlation" = "correlation",
        "Signal/Noise and Correlation" = "signal_correlation",
        "Cluster Buster 1000" = "cluster_buster_1000",
        "Spatial material-connected clusters" = "partial_collapse",
        "Non-spatial spectral clusters" = "nonspatial_collapse"
      ),
      selected = "signal"
    ),
    conditionalPanel(
      condition = paste0(
        "input.particle_id_strategy == 'partial_collapse' || ",
        "input.particle_id_strategy == 'nonspatial_collapse'"
      ),
      fluidRow(
        column(
          6,
          numericInput(
            "particle_pca_components", "PCA Components",
            value = 10, min = 1, step = 1
          )
        ),
        column(
          6,
          numericInput(
            "particle_cluster_k", "K-means Clusters",
            value = 10, min = 1, step = 1
          )
        )
      )
    ),
    uiOutput("particle_partition_status"),
    numericInput(
      "particle_area_threshold", "Minimum Particle Area (pixels)",
      value = 1, min = 0, step = 1
    ),
    tags$hr(),
    tags$h5("Hyperspectral Pixel Calibration"),
    fluidRow(
      column(
        6,
        numericInput(
          "pixel_size", "Pixel edge length", value = 1,
          min = .Machine$double.eps, step = 0.1
        )
      ),
      column(6, textInput("pixel_unit", "Pixel length unit", value = "pixel"))
    ),
    note = c(
      "Choose one Particle ID Strategy. The first three form connected regions. Enable the threshold switches named in your choice. The cluster strategies below have their own grouping rules.",
      "Signal/Noise joins touching pixels inside the signal bounds. Identification runs only on the resulting particles. With Threshold Correlation enabled, particles scoring below the minimum remain visible as unknown.",
      "Correlation ignores signal bounds and joins touching pixels of the same material at or above the minimum correlation (0 to 1). Signal/Noise and Correlation also requires each pixel to pass the signal bounds. These two strategies require medoid or full-library Identification.",
      "Cluster Buster 1000 requires Threshold Signal / Noise plus medoid or full-library Identification. It processes S/N-retained pixels, compares bounded blocks of at most 1,000 against the selected library plus their processed mean as a temporary background, rejects background winners and optional low correlations, joins the remaining touching pixels, then re-identifies final particles without the temporary background. File-backed maps require Mean collapse.",
      "Both cluster modes fit source-scoped PCA then K-means to spatial-only spectra and collapse those groups before other processing. Non-spatial mode keeps the identified clusters as particles. Spatial mode projects their material identities to pixels, joins touching equal-material clusters, collapses the spatial-only data again, and reprocesses without a second identification.",
      "PCA Components and K-means Clusters are requested maxima. The effective values are clamped to each source and reported above. Higher values cost more memory and can make smaller groups.",
      "Minimum Particle Area is inclusive: groups with fewer pixels than this value are rejected after grouping. Geometric Mean requires every collapsed intensity to be positive.",
      "Particle size defaults to 1 pixel per edge. Enter a pixel edge length and unit to scale lengths, area and volume. Registered map coordinates retain their source units. Saved settings restore size calibration when collapse was on."
    )
  ),
  app_control_box(
    "spatial_decision", "Spatial Smooth", FALSE,
    numericInput("sigma", "Spatial Standard Deviation", value = 1,
                 min = 0.01, max = 3, step = 0.01),
    note = "Apply Gaussian smoothing to the uploaded hyperspectral map before thresholding or particle grouping."
  ),
  app_control_box(
    "simple_metadata", "Simple Metadata", TRUE,
    note = paste(
      "Uses short, human-readable columns for Selection Metadata, Uploaded",
      "Metadata, Selectable Matches, Top Matches downloads, and particle",
      "details. Column ID is always included; X and Y are included when",
      "available. Turn this off to inspect detailed metadata fields."
    )
  ),
  app_control_box(
    "show_peak_positions", "Show Peak Positions", TRUE,
    sliderInput(
      "peak_count", "Number of top peaks", min = 1, max = 20,
      value = 7, step = 1
    ),
    note = paste(
      "Marks the highest derivative-zero maxima on the final displayed active",
      "trace, after any identification-range crop and display normalization.",
      "Rank, wavenumber, and intensity remain available on hover; changing",
      "the count is live and does not require Run."
    )
  ),
  app_control_box(
    "load_entire_map", "Load Entire File into Memory", FALSE,
    numericInput(
      "identify_batch_size", "Identification Batch Size",
      value = 1000, min = 1, max = 100000, step = 100
    ),
    note = c(
      "Off keeps supported hyperspectral files file-backed and streams bounded chunks for signal/noise, per-pixel correlation thresholding, connected Mean collapse, and active-spectrum inspection.",
      "On deliberately reads every spectrum into R memory before analysis. A file-backed float dataset commonly needs more than twice its on-disk size as an R double matrix, plus processing copies.",
      "H5 particle acquisitions always import as one mean spectrum per region in either mode, even when Collapse Particle Spectra is off. Their stage centroids appear over a registered mosaic overview when the file contains imagery. Pixel smoothing, grid conform, and pixel collapse apply only to pixel maps.",
      "Identification Batch Size is the maximum number of in-memory query spectra correlated at once. Lower values reduce peak memory but add overhead; higher values are faster when memory allows. Matching results do not change."
    )
  ),
  app_control_box(
    "xy_grid", "XY Grid Conform", FALSE,
    note = "Replace discontinuous uploaded map coordinates with a continuous XY grid."
  ),
  app_control_box(
    "xy_crop_decision", "Crop XY Range", FALSE,
    fluidRow(
      column(6, numericInput("xy_crop_x_min", "X minimum", value = NA_real_)),
      column(6, numericInput("xy_crop_x_max", "X maximum", value = NA_real_))
    ),
    fluidRow(
      column(6, numericInput("xy_crop_y_min", "Y minimum", value = NA_real_)),
      column(6, numericInput("xy_crop_y_max", "Y maximum", value = NA_real_))
    ),
    shinyjs::disabled(actionButton(
      "xy_crop_from_upload", "Use Uploaded Range",
      icon = icon("arrows-alt"), class = "btn-block btn-outline-primary"
    )),
    note = c(
      "Enter limits before upload if they are already known. Otherwise, after the data are read, these fields default to the full displayed X/Y range.",
      "Use Uploaded Range works before Run and whether cropping is on or off. It reads the staged source only when needed and fills the four limits from the current displayed-axis extent; Run is still required to apply an enabled crop.",
      "Box Select is the heatmap's persistent drag tool. Each box selection replaces these four values whether Crop XY Range is on or off; drag direction is normalized automatically.",
      "The limits use the displayed heatmap axis unit. Spectrum centroids on either boundary are included; a zero-width, zero-height, incomplete, or empty region is rejected.",
      "Crop XY Range only controls whether the next Run applies the displayed bounds. When on, only spectra inside this region continue through signal/noise, preprocessing, particle analysis, identification, quantification, summaries, plots, and downloads. Turn it off to analyze the full uploaded source."
    )
  ),
  bs4Dash::box(
    width = 12,
    title = "Load Settings",
    selectInput(
      "settings_preset", "Standard Settings",
      choices = c(
        "Select standard settings..." = "",
        app_standard_settings_choices
      ),
      selected = ""
    ),
    uiOutput("settings_import_status"),
    fileInput(
      "settings_csv", "User Metadata CSV", accept = c(".csv", "text/csv")
    ),
    footer = footnote(
      "Restore app controls",
      "Choose Default to reset every recognized control, saved retained range, and saved quantification definition, or choose MIPPR - Thermo Fisher iN10 MX for the standard FTIR-map workflow. You may instead upload the one-row User Metadata CSV downloaded from this app. Presets and CSV files leave the current spectra loaded and require Run before results update."
    )
  )
)

quantification_controls <- tagList(
  bs4Dash::box(
    width = 12,
    title = "Custom Ratios",
    textInput(
      "quant_ratio_name", "Ratio Name",
      placeholder = "For example: Carbonyl index"
    ),
    radioButtons(
      "quant_ratio_type", "Ratio Type",
      choices = c("Area ratio" = "area", "Peak ratio" = "peak"),
      selected = "area",
      inline = TRUE
    ),
    conditionalPanel(
      condition = "input.quant_ratio_type == 'area'",
      fluidRow(
        column(
          6,
          numericInput(
            "quant_numerator_area_min", "Numerator minimum (cm^-1)",
            value = 1650, step = 1
          )
        ),
        column(
          6,
          numericInput(
            "quant_numerator_area_max", "Numerator maximum (cm^-1)",
            value = 1850, step = 1
          )
        )
      ),
      fluidRow(
        column(
          6,
          numericInput(
            "quant_denominator_area_min", "Denominator minimum (cm^-1)",
            value = 1420, step = 1
          )
        ),
        column(
          6,
          numericInput(
            "quant_denominator_area_max", "Denominator maximum (cm^-1)",
            value = 1500, step = 1
          )
        )
      )
    ),
    conditionalPanel(
      condition = "input.quant_ratio_type == 'peak'",
      fluidRow(
        column(
          6,
          numericInput(
            "quant_numerator_peak", "Numerator point (cm^-1)",
            value = 1715, step = 1
          )
        ),
        column(
          6,
          numericInput(
            "quant_denominator_peak", "Denominator point (cm^-1)",
            value = 1460, step = 1
          )
        )
      )
    ),
    div(
      class = "openspecy-quant-builder-actions",
      actionButton(
        "quant_ratio_add", "Add Ratio",
        icon = icon("plus"),
        class = "openspecy-add-ratio-button"
      )
    ),
    div(
      class = "openspecy-saved-ratios",
      tags$h5("Saved Ratios"),
      uiOutput("quant_saved_ratios")
    ),
    # Every ratio uses exactly the final processed uploaded spectrum visible
    # in the app; the shared guidance registry supplies the rendered details.
    footer = do.call(
      footnote,
      c(list("How ratios are calculated"),
        as.list(app_guidance_text("custom_ratios")))
    )
  ),
  bs4Dash::box(
    width = 12,
    title = "Single Measurements",
    textInput(
        "quant_measurement_name", "Measurement Name",
        placeholder = "For example: Carbonyl area"
      ),
      radioButtons(
        "quant_measurement_type", "Measurement Type",
        choices = c(
          "Area under a region" = "area",
          "Single-wavenumber intensity" = "intensity"
        ),
        selected = "area",
        inline = TRUE
      ),
      conditionalPanel(
        condition = "input.quant_measurement_type == 'area'",
        fluidRow(
          column(
            6,
            numericInput(
              "quant_measurement_area_min", "Region minimum (cm^-1)",
              value = 1650, step = 1
            )
          ),
          column(
            6,
            numericInput(
              "quant_measurement_area_max", "Region maximum (cm^-1)",
              value = 1850, step = 1
            )
          )
        )
      ),
      conditionalPanel(
        condition = "input.quant_measurement_type == 'intensity'",
        numericInput(
          "quant_measurement_wavenumber", "Wavenumber (cm^-1)",
          value = 1715, step = 1
        )
      ),
      div(
        class = "openspecy-quant-builder-actions",
        actionButton(
          "quant_measurement_add", "Add Measurement",
          icon = icon("plus"),
          class = "openspecy-add-measurement-button"
        ),
        actionButton(
          "quant_measurement_clear", "Clear All",
          icon = icon("eraser"),
          class = "btn-outline-warning"
        )
      ),
      div(
        class = "openspecy-saved-measurements",
        tags$h5("Saved Measurements"),
        uiOutput("quant_measurement_definitions"),
        selectInput(
          "quant_measurement_remove_id", "Saved measurements",
          choices = character()
        ),
        actionButton(
          "quant_measurement_remove", "Remove Selected",
          icon = icon("trash"),
          class = "btn-outline-danger"
        )
      ),
    footer = footnote(
      "How single measurements are calculated",
      "Area measurements integrate one selected wavenumber region; intensity measurements use the nearest available value to one requested wavenumber.",
      "Saved ratios and saved single measurements can be calculated together from the same final processed spectra."
    )
  )
)

# UI ----
app_dt_core_dependency <- Filter(
  function(dependency) identical(dependency$name, "dt-core"),
  DT::datatable(data.frame(.openspecy = character()),
                options = list(dom = "t"))$dependencies
)

dashboardPage(
  dark = NULL,
  help = NULL,
  fullscreen = TRUE,
  header = dashboardHeader(
    title = tags$a(
      href = "https://www.openanalysis.org",
      target = "_blank",
      tags$img(
        src = "logo.png",
        alt = "Open Analysis",
        style = paste(
          "display:block;width:100%;height:50px;",
          "object-fit:contain;padding:4px 8px;"
        )
      )
    ),
    rightUi = tagList(
      tags$li(
        class = "dropdown nav-item openspecy-version-item",
        tags$a(
          app_version_display$text,
          class = "nav-link openspecy-version-link",
          href = app_version_display$href,
          target = "_blank",
          title = app_version_display$title
        )
      ),
      tags$li(
        class = "dropdown nav-item openspecy-support-item",
        actionButton(
          "support_openspecy",
          "Support Open Source Software",
          icon = icon("donate"),
          class = "openspecy-support-button",
          title = "Open donation options for Open Specy"
        )
      )
    )
  ),
  sidebar = dashboardSidebar(disable = TRUE),
  body = dashboardBody(
    shinyjs::useShinyjs(),
    # Shinylive resolves htmlwidget dependencies asynchronously. Load the DT
    # core once with the page so simultaneous first renders cannot race ahead
    # of $.fn.DataTable becoming available.
    htmltools::attachDependencies(
      tags$span(class = "openspecy-dt-dependency", hidden = "hidden"),
      app_dt_core_dependency
    ),
    tags$head(
      tags$meta(
        name = "openspecy-wasm-mode",
        content = if(app_wasm_mode()) "true" else "false"
      ),
      tags$script(src = app_static_asset_url("parent-frame.js")),
      tags$link(rel = "icon", type = "image/png", href = "favicon.png"),
      tags$style(HTML(paste0(
        app_theme_css(),
        "
        html,
        body,
        .wrapper,
        .content-wrapper { background: var(--openspecy-canvas) !important; }
        body,
        .content-wrapper,
        .content-wrapper a:not(.btn) { color: var(--openspecy-text); }
        .main-header.navbar,
        .main-header .navbar,
        .main-footer {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel) !important;
          border-color: var(--openspecy-border) !important;
          box-shadow: 0 3px 18px rgba(0, 0, 0, .34);
        }
        .main-header.navbar { border-bottom: 1px solid var(--openspecy-border) !important; }
        .main-footer { border-top: 1px solid var(--openspecy-border) !important; }
        .main-header a,
        .main-footer a { color: var(--openspecy-accent) !important; }
        .content { padding-top: 18px; }
        .openspecy-app-main { max-width: 1800px; margin: 0 auto; }
        .card {
          border: 1px solid var(--openspecy-border);
          background: var(--openspecy-panel) !important;
          color: var(--openspecy-text);
          box-shadow: 0 12px 28px rgba(0, 0, 0, .32);
        }
        .card-header,
        .card-footer {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel-2) !important;
          border-color: var(--openspecy-grid) !important;
        }
        .card-body { background: var(--openspecy-panel) !important; }
        .card-title,
        .card-title a { color: var(--openspecy-text) !important; }
        .card .btn-tool { color: var(--openspecy-accent) !important; }
        .card .btn-tool:hover,
        .card .btn-tool:focus {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel) !important;
        }
        #analysis_settings_box,
        #download_panel_box {
          width: 100%;
          margin-bottom: 18px;
        }
        #analysis_settings_box > .card-header,
        #download_panel_box > .card-header {
          min-height: 52px;
        }
        #analysis_settings_box .nav-tabs {
          border-bottom: 1px solid var(--openspecy-grid);
          flex-wrap: nowrap;
          overflow-x: auto;
          overflow-y: hidden;
        }
        #analysis_settings_box .nav-link {
          color: var(--openspecy-muted);
          border: 1px solid transparent;
          border-radius: 6px;
          white-space: nowrap;
        }
        #analysis_settings_box .nav-link:hover,
        #analysis_settings_box .nav-link:focus {
          color: var(--openspecy-text);
          border-color: var(--openspecy-grid);
          background: var(--openspecy-panel);
        }
        #analysis_settings_box .nav-link.active {
          color: var(--openspecy-text);
          background: var(--openspecy-panel-2);
          border-color: var(--openspecy-accent);
        }
        #analysis_settings_box .nav-link.openspecy-tab-has-active,
        #analysis_settings_box .nav-link.openspecy-tab-has-active.active {
          color: var(--openspecy-canvas) !important;
          background: var(--openspecy-success) !important;
          border-color: var(--openspecy-success) !important;
        }
        #analysis_settings_box .nav-link.openspecy-tab-has-active:hover,
        #analysis_settings_box .nav-link.openspecy-tab-has-active:focus {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel) !important;
          border-color: var(--openspecy-accent) !important;
          box-shadow: 0 0 0 .16rem rgba(56, 189, 248, .2);
        }
        .openspecy-tab-scroll {
          max-height: 50vh;
          overflow-y: auto;
          padding: 10px 6px 0;
        }
        .openspecy-section-switch {
          display: flex;
          align-items: center;
          justify-content: space-between;
          gap: 12px;
          padding: 10px 12px;
          margin-bottom: 10px;
          border: 1px solid var(--openspecy-border);
          border-radius: 8px;
          background: var(--openspecy-panel-2);
        }
        .openspecy-section-note { align-items: baseline; color: var(--openspecy-text); }
        .openspecy-section-note span { color: var(--openspecy-muted); }
        .openspecy-section-description {
          flex: 1 1 auto;
          max-width: 72%;
          color: var(--openspecy-muted);
          font-size: .92rem;
          line-height: 1.35;
          text-align: right;
        }
        .openspecy-automation-status {
          display: block;
          padding: 9px 11px;
          margin: 10px 0 4px;
          color: var(--openspecy-muted);
          background: var(--openspecy-canvas);
          border: 1px solid var(--openspecy-grid);
          border-left: 3px solid var(--openspecy-accent);
          border-radius: 6px;
        }
        .openspecy-automation-status:empty { display: none; }
        .openspecy-quality-controls {
          display: grid;
          grid-template-columns: repeat(3, minmax(0, 1fr));
          gap: 10px;
          margin: 10px 0 8px;
        }
        .btn.openspecy-quality-button {
          display: inline-flex;
          align-items: center;
          justify-content: center;
          gap: .45rem;
          min-height: 44px;
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel-2) !important;
          border: 1px solid var(--openspecy-grid) !important;
          font-weight: 700;
        }
        .btn.openspecy-quality-button:hover,
        .btn.openspecy-quality-button:focus {
          background: var(--openspecy-panel) !important;
          border-color: var(--openspecy-accent) !important;
          box-shadow: 0 0 0 .16rem rgba(56, 189, 248, .2);
        }
        .btn.openspecy-quality-automatic {
          background: linear-gradient(
            90deg, #FB7185, #E69F00, #F0E442, #009E73, #56B4E9, #CC79A7
          ) !important;
          border-color: transparent !important;
          color: var(--openspecy-text) !important;
        }
        .btn.openspecy-quality-warning {
          background: #FACC15 !important;
          border-color: #FACC15 !important;
          color: var(--openspecy-canvas) !important;
        }
        .btn.openspecy-quality-success {
          background: var(--openspecy-success) !important;
          border-color: var(--openspecy-success) !important;
          color: var(--openspecy-canvas) !important;
        }
        .openspecy-quality-icon-automatic { color: var(--openspecy-text) !important; }
        .openspecy-quality-icon-warning { color: var(--openspecy-canvas) !important; }
        .openspecy-quality-icon-success {
          color: var(--openspecy-canvas) !important;
        }
        /* The button is rainbow-filled at all times (its brand identity);
           the applied state additionally gets a glow ring so it's still
           clear something actually happened, not just that the check ran. */
        .openspecy-quality-automatic.openspecy-automatic-applied {
          box-shadow: 0 0 0 .18rem rgba(255, 255, 255, .4) !important;
        }
        .openspecy-quality-count { min-width: 1ch; }
        .openspecy-quality-finding {
          padding: 12px 14px;
          margin-bottom: 12px;
          border: 1px solid var(--openspecy-grid);
          border-radius: 8px;
          background: var(--openspecy-panel-2);
        }
        .openspecy-quality-finding-warning { border-color: #FACC15; }
        .openspecy-quality-finding-success,
        .openspecy-quality-finding-pass {
          border-color: var(--openspecy-success);
        }
        .openspecy-quality-finding-automatic.openspecy-automatic-applied {
          border: 2px solid transparent;
          background:
            linear-gradient(var(--openspecy-panel-2), var(--openspecy-panel-2)) padding-box,
            linear-gradient(90deg, #FB7185, #E69F00, #F0E442, #009E73, #56B4E9, #CC79A7) border-box;
        }
        .openspecy-quality-finding h4 {
          color: var(--openspecy-text);
          text-transform: capitalize;
        }
        .openspecy-quality-finding p:last-child { margin-bottom: 0; }
        .openspecy-download-details {
          display: block;
          padding: 12px;
          margin-bottom: 12px;
          border: 1px solid var(--openspecy-border);
          border-radius: 8px;
          background: var(--openspecy-panel);
        }
        .btn.openspecy-download-button {
          display: inline-flex;
          align-items: center;
          gap: .65rem;
          width: 100% !important;
          max-width: 100% !important;
          margin: 0;
          color: var(--openspecy-canvas) !important;
          background: var(--openspecy-accent) !important;
          border-color: var(--openspecy-accent) !important;
          font-weight: 700;
          text-align: center;
          justify-content: center;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
          box-sizing: border-box;
        }
        #download_panel_box .card-title {
          width: calc(100% - 44px);
          max-width: calc(100% - 44px);
          flex: 0 0 calc(100% - 44px);
          margin: 0;
        }
        #download_panel_box .card-body { padding-top: 14px; }
        .openspecy-download-details summary {
          cursor: pointer;
          color: var(--openspecy-text);
          font-weight: 600;
        }
        .openspecy-info-details {
          margin-top: 4px;
          color: var(--openspecy-muted);
        }
        .openspecy-info-details summary {
          cursor: pointer;
          color: var(--openspecy-text);
          font-weight: 600;
        }
        .openspecy-info-details-body { padding-top: 8px; }
        .openspecy-info-details-body p { margin: 0 0 7px; }
        .openspecy-info-details-body p:last-child { margin-bottom: 0; }
        .openspecy-support-item {
          display: flex;
          align-items: center;
          margin-right: 10px;
        }
        .openspecy-version-item { display: flex; align-items: center; }
        .openspecy-version-link {
          font-size: 19px;
          text-decoration: none;
          white-space: nowrap;
        }
        .openspecy-box-title-with-switch {
          display: flex;
          align-items: center;
          justify-content: space-between;
          width: 100%;
          gap: .5rem;
        }
        .openspecy-tab-all-toggle { margin-bottom: 10px; }
        .btn.openspecy-support-button {
          color: var(--openspecy-canvas) !important;
          background: var(--openspecy-accent) !important;
          border-color: var(--openspecy-accent) !important;
          font-weight: 700;
          white-space: nowrap;
        }
        .btn.openspecy-run-button {
          display: inline-flex;
          align-items: center;
          justify-content: center;
          gap: .5rem;
          width: 100%;
          min-height: 46px;
          margin-top: 10px;
          padding: .65rem 1rem;
          color: var(--openspecy-text) !important;
          background: var(--openspecy-canvas) !important;
          border: 2px solid var(--openspecy-border) !important;
          border-radius: .45rem;
          font-size: 1.03rem;
          font-weight: 700;
          cursor: pointer;
          transition: background-color .15s ease, border-color .15s ease,
                      box-shadow .15s ease, transform .15s ease;
        }
        #run_analysis.openspecy-run-button { display: none; }
        #run_analysis.openspecy-run-button.openspecy-run-dirty:not(.openspecy-run-running) {
          display: inline-flex;
        }
        .btn.openspecy-run-button.openspecy-run-dirty:not(:disabled):not(.disabled) {
          color: var(--openspecy-canvas) !important;
          background: var(--openspecy-success) !important;
          border-color: var(--openspecy-success) !important;
          animation: openspecy-run-invite 1.8s ease-in-out infinite;
        }
        .btn.openspecy-run-button:not(:disabled):not(.disabled):hover,
        .btn.openspecy-run-button:not(:disabled):not(.disabled):focus,
        .btn.openspecy-run-button.openspecy-run-dirty:not(:disabled):not(.disabled):hover,
        .btn.openspecy-run-button.openspecy-run-dirty:not(:disabled):not(.disabled):focus {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel) !important;
          border-color: var(--openspecy-accent) !important;
          box-shadow: 0 0 0 .16rem rgba(56, 189, 248, .2);
          transform: translateY(-1px);
          animation: none;
        }
        .btn.openspecy-run-button:disabled,
        .btn.openspecy-run-button.disabled {
          cursor: not-allowed;
          transform: none;
        }
        .openspecy-run-label {
          display: inline-flex;
          align-items: center;
          gap: .5rem;
        }
        #spectra_box { margin-top: 16px; }
        .openspecy-quant-builder-actions {
          display: flex;
          justify-content: flex-end;
          gap: .5rem;
          margin: 4px 0 14px;
        }
        .btn.openspecy-add-ratio-button,
        .btn.openspecy-add-measurement-button {
          display: inline-flex;
          align-items: center;
          gap: .5rem;
          color: var(--openspecy-canvas) !important;
          background: var(--openspecy-accent) !important;
          border-color: var(--openspecy-accent) !important;
          font-weight: 700;
        }
        .openspecy-saved-ratios,
        .openspecy-saved-measurements {
          padding-top: 12px;
          border-top: 1px solid var(--openspecy-grid);
        }
        .openspecy-saved-ratios h5,
        .openspecy-saved-measurements h5 { color: var(--openspecy-text); }
        .modal-content {
          color: var(--openspecy-text);
          background: var(--openspecy-panel);
          border: 1px solid var(--openspecy-border);
        }
        .modal-header,
        .modal-footer { border-color: var(--openspecy-grid); }
        .modal-header .close { color: var(--openspecy-text); text-shadow: none; }
        .openspecy-donation-options {
          display: flex;
          flex-wrap: wrap;
          gap: 10px;
          margin-top: 12px;
        }
        .btn.openspecy-donation-link {
          min-width: 96px;
          color: var(--openspecy-canvas) !important;
          background: var(--openspecy-accent) !important;
          border-color: var(--openspecy-accent) !important;
          font-weight: 700;
        }
        label,
        .control-label,
        .radio label,
        .checkbox label { color: var(--openspecy-text) !important; }
        .form-control,
        .custom-select,
        .custom-file-label,
        .input-group-text,
        .selectize-input,
        .selectize-dropdown,
        .bootstrap-select > .dropdown-toggle,
        .bootstrap-select .dropdown-menu,
        .dropdown-menu {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel-2) !important;
          border-color: var(--openspecy-grid) !important;
        }
        .selectize-control.dropdown-active { z-index: 1100; }
        .selectize-dropdown { z-index: 1101 !important; }
        #choice_names { position: relative; z-index: 20; }
        .custom-file-label::after,
        .input-group-text {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel) !important;
          border-color: var(--openspecy-grid) !important;
        }
        .btn-default,
        .btn-secondary,
        .btn-file {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel-2) !important;
          border-color: var(--openspecy-grid) !important;
        }
        .btn-default:hover,
        .btn-default:focus,
        .btn-secondary:hover,
        .btn-secondary:focus,
        .btn-file:hover,
        .btn-file:focus {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel) !important;
          border-color: var(--openspecy-accent) !important;
        }
        .selectize-input input,
        .selectize-dropdown .option,
        .dropdown-item,
        .bootstrap-select .dropdown-item { color: var(--openspecy-text) !important; }
        .selectize-dropdown .active,
        .selectize-dropdown .selected,
        .dropdown-item:hover,
        .dropdown-item:focus,
        .bootstrap-select .dropdown-item.active {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel) !important;
        }
        .form-control:focus,
        .custom-select:focus,
        .selectize-input.focus,
        .bootstrap-select > .dropdown-toggle:focus {
          border-color: var(--openspecy-accent) !important;
          box-shadow: 0 0 0 .16rem rgba(56, 189, 248, .2) !important;
        }
        .dataTables_wrapper td[data-type='number'] > div:last-child,
        .dataTables_wrapper td[data-type='integer'] > div:last-child,
        .dataTables_wrapper td[data-type='number'] > div:last-child > span,
        .dataTables_wrapper td[data-type='integer'] > div:last-child > span,
        .dataTables_wrapper .noUi-target,
        .dataTables_wrapper .noUi-base,
        .dataTables_wrapper .noUi-background,
        .dataTables_wrapper .noUi-origin,
        .dataTables_wrapper .noUi-connects,
        .dataTables_wrapper input[type='range'] {
          color: #FFFFFF !important;
          background: var(--openspecy-panel-2) !important;
          border-color: var(--openspecy-grid) !important;
        }
        .dataTables_wrapper .noUi-connect {
          background: var(--openspecy-accent) !important;
        }
        .dataTables_wrapper .noUi-handle {
          background: var(--openspecy-panel) !important;
          border: 2px solid var(--openspecy-accent) !important;
          box-shadow: 0 0 0 .12rem rgba(56, 189, 248, .18) !important;
        }
        .dataTables_wrapper .noUi-handle:hover,
        .dataTables_wrapper .noUi-handle:focus {
          background: var(--openspecy-panel-2) !important;
          box-shadow: 0 0 0 .2rem rgba(56, 189, 248, .3) !important;
        }
        .dataTables_wrapper .noUi-tooltip,
        .dataTables_wrapper .noUi-value,
        .dataTables_wrapper .noUi-marker,
        .dataTables_wrapper .range-filter,
        .dataTables_wrapper .range-filter label {
          color: #FFFFFF !important;
          background: var(--openspecy-panel-2) !important;
          border-color: var(--openspecy-grid) !important;
        }
        .dataTables_wrapper .noUi-state-disabled,
        .dataTables_wrapper [disabled] + .noUi-target {
          opacity: .55;
        }
        .openspecy-manual-range.openspecy-inputs-disabled {
          opacity: .54;
        }
        .openspecy-manual-range.openspecy-inputs-disabled label {
          color: var(--openspecy-muted) !important;
        }
        .openspecy-manual-range.openspecy-inputs-disabled .form-control:disabled {
          color: var(--openspecy-muted) !important;
          background: var(--openspecy-panel) !important;
          cursor: not-allowed;
        }
        .irs--shiny .irs-bar,
        .irs--shiny .irs-single,
        .irs--shiny .irs-from,
        .irs--shiny .irs-to { background: var(--openspecy-accent) !important; }
        .irs--shiny .irs-line {
          background: var(--openspecy-panel-2) !important;
          border-color: var(--openspecy-grid) !important;
        }
        .irs--shiny .irs-min,
        .irs--shiny .irs-max {
          color: var(--openspecy-muted) !important;
          background: var(--openspecy-panel-2) !important;
        }
        .irs--shiny .irs-grid-text { color: var(--openspecy-muted) !important; }
        .irs--shiny .irs-handle { border-color: var(--openspecy-accent) !important; }
        .pretty.p-switch .state:before { background: var(--openspecy-panel-2) !important; }
        .pretty.p-switch input:checked ~ .state:before {
          background: var(--openspecy-success) !important;
          border-color: var(--openspecy-success) !important;
        }
        .pretty input:checked ~ .state.p-success label::after,
        .pretty.p-switch input:checked ~ .state.p-success label::after {
          background: #FFFFFF !important;
        }
        #spectra_box .direct-chat-contacts {
          z-index: 40;
          overflow-y: auto;
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel) !important;
          border-left: 1px solid var(--openspecy-border);
          box-shadow: -12px 0 28px rgba(0, 0, 0, .38);
        }
        #spectra_box .direct-chat-contacts .contacts-list,
        #spectra_box .direct-chat-contacts .contacts-list > li,
        #spectra_box .direct-chat-contacts .tabbable,
        #spectra_box .direct-chat-contacts .tab-content,
        #spectra_box .direct-chat-contacts .tab-pane {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel) !important;
        }
        #spectra_box .direct-chat-contacts .contacts-list {
          padding: 0;
          margin: 0;
        }
        #spectra_box .direct-chat-contacts .contacts-list > li {
          padding: 0 !important;
          border-bottom: 0 !important;
        }
        #sidebar_tables {
          padding: 10px 10px 0;
          margin: 0;
          background: var(--openspecy-panel-2) !important;
          border-bottom: 1px solid var(--openspecy-grid) !important;
        }
        #sidebar_tables > li > a {
          display: block;
          padding: .6rem .85rem;
          color: var(--openspecy-muted) !important;
          background: var(--openspecy-panel) !important;
          border: 1px solid transparent !important;
          border-radius: 6px 6px 0 0;
        }
        #sidebar_tables > li > a:hover,
        #sidebar_tables > li > a:focus {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel-2) !important;
          border-color: var(--openspecy-grid) !important;
        }
        #sidebar_tables > li.active > a,
        #sidebar_tables > li > a.active {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel-2) !important;
          border-color: var(--openspecy-accent) !important;
          border-bottom-color: var(--openspecy-panel-2) !important;
        }
        #spectra_box .direct-chat-contacts .tab-content {
          min-height: 100%;
          padding: 10px;
        }
        #spectra_box #mycardsidebar {
          color: var(--openspecy-accent) !important;
          background: var(--openspecy-panel) !important;
          border: 1px solid var(--openspecy-grid) !important;
          border-radius: 6px;
        }
        #spectra_box #mycardsidebar:hover,
        #spectra_box #mycardsidebar:focus,
        #spectra_box.direct-chat-contacts-open #mycardsidebar {
          color: var(--openspecy-canvas) !important;
          background: var(--openspecy-accent) !important;
          border-color: var(--openspecy-accent) !important;
          box-shadow: 0 0 0 .16rem rgba(56, 189, 248, .2);
        }
        #spectra_box.direct-chat-contacts-open > .card-header {
          border-bottom-color: var(--openspecy-accent) !important;
        }
        #spectra_box.direct-chat-contacts-open #choice_names {
          z-index: 0;
          pointer-events: none;
        }
        #spectra_box .direct-chat-contacts .close,
        #spectra_box .direct-chat-contacts [data-dismiss] {
          color: var(--openspecy-accent) !important;
          background: var(--openspecy-panel-2) !important;
          border-color: var(--openspecy-grid) !important;
        }
        .dataTables_wrapper,
        .dataTables_wrapper label,
        .dataTables_wrapper .dataTables_info,
        table.dataTable,
        table.dataTable caption,
        .table { color: var(--openspecy-text) !important; }
        table.dataTable,
        .table {
          width: 100% !important;
          background: var(--openspecy-panel) !important;
          border-color: var(--openspecy-grid) !important;
        }
        table.dataTable thead th,
        table.dataTable thead td,
        .table thead th {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel-2) !important;
          border-color: var(--openspecy-border) !important;
        }
        table.dataTable tbody tr,
        table.dataTable tbody td,
        .table tbody tr,
        .table tbody td {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel) !important;
          border-color: var(--openspecy-grid) !important;
        }
        table.dataTable tbody tr:hover td,
        table.dataTable tbody tr.selected td,
        .table-hover tbody tr:hover td { background: var(--openspecy-panel-2) !important; }
        .dataTables_wrapper .dataTables_filter input,
        .dataTables_wrapper .dataTables_length select {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel-2) !important;
          border: 1px solid var(--openspecy-grid) !important;
        }
        .dataTables_wrapper .paginate_button,
        .pagination .page-link {
          color: var(--openspecy-accent) !important;
          background: var(--openspecy-panel-2) !important;
          border-color: var(--openspecy-grid) !important;
        }
        .dataTables_wrapper .paginate_button.current,
        .dataTables_wrapper .paginate_button:hover,
        .pagination .page-item.active .page-link {
          color: var(--openspecy-text) !important;
          background: var(--openspecy-panel) !important;
          border-color: var(--openspecy-accent) !important;
        }
        #spectra_box,
        #analysis_summary_box { width: 100%; }
        #progress_bars > .col-sm-12 {
          padding-right: 0;
          padding-left: 0;
        }
        #analysis_summary_box .progress {
          background: var(--openspecy-canvas) !important;
          border: 1px solid var(--openspecy-grid);
        }
        #analysis_summary_box .progress-bar {
          color: var(--openspecy-canvas) !important;
          background: var(--openspecy-accent) !important;
        }
        .openspecy-summary-grid {
          display: flex;
          flex-wrap: wrap;
          align-items: stretch;
          gap: 14px;
          margin: 0;
        }
        .openspecy-summary-grid > .openspecy-summary-panel {
          flex: 1 1 240px;
          width: auto;
          max-width: none;
          min-width: 0;
          padding: 0;
        }
        .openspecy-summary-plots > .openspecy-summary-grid {
          display: grid;
          grid-template-columns: repeat(2, minmax(0, 1fr));
        }
        .openspecy-summary-plots .openspecy-summary-panel:only-child {
          grid-column: 1 / -1;
        }
        @media (max-width: 850px) {
          .openspecy-summary-plots > .openspecy-summary-grid {
            grid-template-columns: minmax(0, 1fr);
          }
        }
        .openspecy-summary-panel {
          padding: 12px !important;
          border: 1px solid var(--openspecy-grid);
          border-radius: 8px;
          background: var(--openspecy-panel-2);
        }
        .openspecy-plot-frame,
        .openspecy-mini-plot {
          overflow: hidden;
          border: 1px solid var(--openspecy-border);
          border-radius: 10px;
          background: var(--openspecy-panel);
          box-shadow: inset 0 0 0 1px rgba(56, 189, 248, .06),
                      0 8px 24px rgba(0, 0, 0, .28);
        }
        .openspecy-plot-frame { padding: 8px; margin: 8px 0 16px; }
        #heatmap_frame.openspecy-heatmap-pending {
          visibility: hidden;
        }
        .openspecy-mini-plot { margin-top: 8px; }
        .openspecy-snr-preview-header {
          display: flex;
          justify-content: flex-end;
          margin-top: 8px;
        }
        .btn.openspecy-recalculate-button { margin-top: 0; }
        .openspecy-preview-stale { opacity: .35; }
        .openspecy-upload-status {
          display: block;
          min-height: 1.4em;
          margin: 4px 0 0;
          color: #FACC15;
          line-height: 1.35;
        }
        .shiny-output-error-validation {
          color: var(--openspecy-accent);
          font-size: 130%;
        }
        #openspecy_busy_overlay {
          display: none;
          position: fixed;
          inset: 60px 0 0 0;
          background: rgba(7, 16, 29, .78);
          z-index: 1030;
          pointer-events: all;
          align-items: center;
          justify-content: center;
        }
        html.openspecy-busy-visible #openspecy_busy_overlay { display: flex; }
        .openspecy-busy-card {
          width: min(620px, calc(100vw - 40px));
          padding: 24px 28px;
          border: 1px solid var(--openspecy-border);
          border-radius: 10px;
          background: rgba(11, 18, 32, .98);
          color: var(--openspecy-text);
          text-align: center;
          box-shadow: 0 18px 50px rgba(0, 0, 0, .5);
        }
        .openspecy-busy-spinner {
          width: 42px;
          height: 42px;
          margin: 0 auto 16px;
          border: 4px solid rgba(125, 211, 252, .24);
          border-top-color: var(--openspecy-accent);
          border-radius: 50%;
          animation: openspecy-spin 1s linear infinite;
        }
        #openspecy_busy_message { margin: 0 0 8px; }
        #openspecy_busy_detail { margin: 0 0 12px; color: var(--openspecy-muted); }
        #openspecy_busy_elapsed {
          margin: 4px 0 10px;
          color: var(--openspecy-text);
        }
        .openspecy-progress-track {
          height: 10px;
          overflow: hidden;
          border: 1px solid var(--openspecy-border);
          border-radius: 999px;
          background: var(--openspecy-canvas);
        }
        #openspecy_busy_progress_fill {
          width: 4%;
          height: 100%;
          border-radius: inherit;
          background: linear-gradient(
            90deg,
            var(--openspecy-accent),
            var(--openspecy-axis)
          );
          transition: width .35s ease;
        }
        @keyframes openspecy-spin { to { transform: rotate(360deg); } }
        @keyframes openspecy-run-invite {
          0%, 100% {
            box-shadow: 0 0 0 .06rem rgba(255, 255, 255, .22),
                        0 0 8px rgba(255, 255, 255, .16);
          }
          50% {
            box-shadow: 0 0 0 .16rem rgba(255, 255, 255, .38),
                        0 0 14px rgba(255, 255, 255, .26);
          }
        }
        .openspecy-local-picker {
          display: grid;
          gap: 6px;
        }
        .openspecy-local-picker .btn { width: 100%; }
        .openspecy-workerfs-upload {
          display: grid;
          gap: 6px;
        }
        .openspecy-workerfs-file-input {
          position: absolute;
          width: 1px;
          height: 1px;
          padding: 0;
          margin: -1px;
          overflow: hidden;
          clip: rect(0, 0, 0, 0);
          white-space: nowrap;
          border: 0;
        }
        .openspecy-workerfs-file-button {
          width: 100%;
          margin: 0;
          cursor: pointer;
        }
        .openspecy-workerfs-file-input:disabled +
          .openspecy-workerfs-file-button {
          cursor: not-allowed;
          opacity: .65;
        }
        .openspecy-file-count {
          min-height: 1.25rem;
          margin: 0;
          color: var(--openspecy-muted);
          font-size: .82rem;
          line-height: 1.25;
        }
        .openspecy-filesystem-fallback {
          font-size: .82rem;
          opacity: .92;
        }
        .openspecy-local-picker-help {
          margin: 5px 0 7px;
          font-size: .78rem;
          line-height: 1.25;
        }
        @media (prefers-reduced-motion: reduce) {
          .openspecy-busy-spinner { animation: none; }
          .btn.openspecy-run-button { animation: none !important; }
          #openspecy_busy_progress_fill { transition: none; }
        }
        @media (max-width: 991px) {
          .openspecy-tab-scroll { max-height: none; }
          .openspecy-section-note,
          .openspecy-section-switch-with-note {
            align-items: flex-start;
            flex-direction: column;
          }
          .openspecy-section-description {
            max-width: none;
            text-align: left;
          }
          .openspecy-upload-column { margin-bottom: 8px; }
          .openspecy-support-button { max-width: 260px; overflow: hidden; text-overflow: ellipsis; }
        }
        @media (max-width: 575px) {
          .openspecy-summary-grid > .openspecy-summary-panel { flex-basis: 100%; }
          .openspecy-quality-controls { grid-template-columns: 1fr; }
          .main-footer { text-align: left; }
          .openspecy-support-button { max-width: 52px; }
        }
      ")))
    ),
    tags$div(
      id = "openspecy_busy_overlay",
      role = "status",
      `aria-live` = "polite",
      `aria-atomic` = "true",
      `aria-hidden` = "true",
      tags$div(
        class = "openspecy-busy-card",
        tags$div(class = "openspecy-busy-spinner", `aria-hidden` = "true"),
        tags$h3(id = "openspecy_busy_message", "Preparing analysis..."),
        tags$p(id = "openspecy_busy_detail",
               "Open Specy is preparing the next result."),
        tags$p(id = "openspecy_busy_elapsed", "Elapsed: 0 seconds"),
        tags$div(
          id = "openspecy_busy_progress",
          class = "openspecy-progress-track",
          role = "progressbar",
          `aria-label` = "Expected analysis progress",
          `aria-valuemin` = "0",
          `aria-valuemax` = "100",
          `aria-valuenow` = "4",
          tags$div(id = "openspecy_busy_progress_fill", `aria-hidden` = "true")
        )
      )
    ),
    div(
      class = "openspecy-app-main",
      fluidRow(
        column(
          2,
          class = "openspecy-upload-column",
          if(app_wasm_mode()) {
            tags$div(
              id = "openspecy_workerfs_upload",
              class = "openspecy-workerfs-upload",
              tags$input(
                id = "openspecy_workerfs_files", type = "file", multiple = NA,
                disabled = NA,
                class = "openspecy-workerfs-file-input",
                `aria-describedby` = "openspecy_workerfs_file_count",
                accept = paste(c(
                  ".csv", ".asp", ".tsv", ".spc", ".jdx", ".dx", ".RData",
                  ".spa", ".0", ".zip", ".img", ".h5", ".hdf5", ".txt", ".json",
                  ".rds", ".hdr", ".dat", ".jpg", ".jpeg", ".png"
                ), collapse = ",")
              ),
              tags$label(
                `for` = "openspecy_workerfs_files",
                class = paste(
                  "btn btn-default action-button",
                  "openspecy-workerfs-file-button"
                ),
                icon("folder-open"), "Choose files"
              ),
              tags$span(
                id = "openspecy_workerfs_file_count",
                class = "openspecy-file-count",
                role = "status", `aria-live` = "polite",
                "No files uploaded"
              )
            )
          } else {
            tagList(
              tags$div(
                class = "openspecy-local-picker",
                if(app_native_dialog_available()) {
                  actionButton(
                    "local_native_files", "Choose spectra...",
                    icon = icon("folder-open"),
                    class = "openspecy-local-files",
                    title = paste(
                      "Open the operating system file dialog and use the",
                      "selected files directly without copying them."
                    )
                  )
                } else {
                  app_shiny_files("shinyFilesButton")(
                    "local_files", "Choose spectra...",
                    paste(
                      "Browse local filesystem paths directly without copying",
                      "large files into Shiny upload storage."
                    ),
                    multiple = TRUE,
                    class = paste(
                      "btn btn-default action-button openspecy-local-files"
                    )
                  )
                }
              ),
              tags$span(
                id = "openspecy_local_file_count",
                class = "shiny-text-output openspecy-file-count",
                role = "status", `aria-live` = "polite",
                "No files uploaded"
              )
            )
          },
          shinyjs::disabled(
            actionButton(
              "run_analysis",
              tagList(
                tags$span(
                  class = "openspecy-run-label",
                  tags$i(
                    class = "fas fa-play", role = "presentation",
                    `aria-hidden` = "true"
                  ),
                  "Run"
                )
              ),
              class = "openspecy-run-button",
              title = paste(
                "Run the current preprocessing, threshold, cluster,",
                "identification, and quantification settings."
              )
            )
          )
        ),
        column(
          5,
          bs4Dash::tabBox(
            id = "analysis_settings",
            selected = "preprocessing",
            width = 12,
            title = NULL,
            collapsible = TRUE,
            collapsed = TRUE,
            tabPanel(
              "Preprocessing",
              value = "preprocessing",
              div(
                class = "openspecy-tab-scroll",
                uiOutput("preprocessing_all_toggle_ui"),
                preprocessing_controls
              )
            ),
            tabPanel(
              "Identification",
              value = "identification",
              div(
                class = "openspecy-tab-scroll",
                uiOutput("identification_all_toggle_ui"),
                identification_controls
              )
            ),
            tabPanel(
              "Advanced",
              value = "advanced",
              div(
                class = "openspecy-tab-scroll",
                uiOutput("advanced_all_toggle_ui"),
                advanced_controls
              )
            ),
            tabPanel(
              "Quantification",
              value = "quantification",
              div(
                class = "openspecy-tab-scroll",
                uiOutput("quantification_all_toggle_ui"),
                quantification_controls
              )
            )
          )
        ),
        column(
          5,
          bs4Dash::box(
            id = "download_panel_box",
            width = 12,
            collapsible = TRUE,
            collapsed = TRUE,
            title = shiny::downloadButton(
              "download_data",
              tags$span(
                class = "openspecy-download-label",
                "Download Test Data"
              ),
              class = "openspecy-download-button",
              title = "Download the selected test data or current analysis result"
            ),
            div(
              class = "openspecy-download-body",
              selectInput(
                "download_selection", "Download type",
                choices = app_download_choices(FALSE, FALSE)
              ),
              uiOutput("specypro_download_guidance"),
              uiOutput("particle_download_contents")
            )
          )
        )
      ),
      fluidRow(
        bs4Dash::box(
          id = "spectra_box",
          title = "Spectra",
          maximizable = TRUE,
          width = 12,
          uiOutput("choice_names"),
          fluidRow(
            column(
              11,
              div(
                id = "heatmap_frame",
                class = "openspecy-plot-frame openspecy-heatmap-pending",
                `aria-busy` = "true",
                style = "display:none; position: relative;",
                plotly::plotlyOutput("heatmapA", height = "48vh")
              )
            ),
            column(1, uiOutput("nav_buttons"))
          ),
          div(
            class = "openspecy-quality-controls",
            role = "group",
            `aria-label` = "Automatic corrections and spectral quality checks",
            actionButton(
              "quality_automatic_details",
              tagList(
                icon(
                  "magic",
                  class = paste(
                    "openspecy-quality-icon",
                    "openspecy-quality-icon-automatic"
                  ),
                  `aria-hidden` = "true"
                ),
                textOutput("quality_automatic_count", inline = TRUE),
                tags$span("Automatic Corrections Made")
              ),
              class = paste(
                "openspecy-quality-button openspecy-quality-automatic"
              ),
              title = "Open automatic correction details"
            ),
            actionButton(
              "quality_warning_details",
              tagList(
                icon(
                  "exclamation-triangle",
                  class = paste(
                    "openspecy-quality-icon",
                    "openspecy-quality-icon-warning"
                  ),
                  `aria-hidden` = "true"
                ),
                textOutput("quality_warning_count", inline = TRUE),
                tags$span("Warnings")
              ),
              class = paste(
                "openspecy-quality-button openspecy-quality-warning"
              ),
              title = "Open warning findings for the active spectrum"
            ),
            actionButton(
              "quality_success_details",
              tagList(
                icon(
                  "check-circle",
                  class = paste(
                    "openspecy-quality-icon",
                    "openspecy-quality-icon-success"
                  ),
                  `aria-hidden` = "true"
                ),
                textOutput("quality_success_count", inline = TRUE),
                tags$span("Successes")
              ),
              class = "openspecy-quality-button openspecy-quality-success",
              title = "Open successful checks for the active spectrum"
            )
          ),
          div(
            class = "openspecy-plot-frame openspecy-spectrum-frame",
            plotlyOutput("MyPlotC", height = "45vh")
          ),
          div(
            style = "overflow-x:auto",
            DT::DTOutput("eventmetadata")
          ),
          sidebar = boxSidebar(
            id = "mycardsidebar",
            tabsetPanel(
              id = "sidebar_tables",
              tabPanel(
                "Library Matches",
                tags$p(
                  class = "text-muted openspecy-library-matches-help",
                  paste(
                    "If you want to change the number of top matches then",
                    "choose in Identification > Top N matches retained"
                  )
                ),
                fluidRow(
                  style = "padding:1rem;overflow-x:auto",
                  DT::DTOutput("event")
                )
              ),
              tabPanel(
                "Uploaded Metadata",
                fluidRow(
                  style = "padding:1rem;overflow-x:auto",
                  DT::DTOutput("sidebar_metadata")
                )
              )
            )
          )
        )
      ),
      fluidRow(
        column(
          12,
          class = "openspecy-summary-column",
          uiOutput("progress_bars")
        )
      )
    )
  ),
  footer = dashboardFooter(
    left = p(citation),
    right = tagList(
      a(href = "TOS.txt", "Terms and Conditions", class = "lead"),
      br(),
      a(href = "privacy_policy.txt", "Privacy Policy", class = "lead")
    )
  )
)
