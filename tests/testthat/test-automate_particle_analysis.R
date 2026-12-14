test_that("automate_particle_analysis() returns details and summaries", {
  wn <- seq(750, 1800, length.out = 40)
  pe <- sin(wn / 120) + 1
  mineral <- cos(wn / 130) + 1
  lib <- as_OpenSpecy(
    wn,
    spectra = cbind(pe = pe, mineral = mineral),
    metadata = data.frame(
      x = 0:1,
      y = 0,
      sample_name = c("pe", "mineral"),
      material_class = c("poly(ethylene)", "mineral")
    )
  )
  map <- as_OpenSpecy(
    wn,
    spectra = cbind(pe + 0.01, pe + 0.02, mineral + 0.01, rep(0, length(wn))),
    metadata = data.frame(x = c(0, 1, 0, 1), y = c(0, 0, 1, 1))
  )

  res <- automate_particle_analysis(
    map,
    lib,
    sn_threshold_min = 0.001,
    area_threshold = 0,
    outputs = c("details", "summary", "processed"),
    process_args = list(smooth_intens = FALSE, make_rel = TRUE)
  )

  expect_type(res, "list")
  expect_s3_class(res, "OpenSpecyParticleAnalysis")
  expect_s3_class(res$particle_details_all_csv, "data.table")
  expect_s3_class(res$particle_summary_all_csv, "data.table")
  expect_gt(nrow(res$particle_details_all_csv), 0)
  expect_contains(
    names(res$particle_summary_all_csv),
    c("count", "map_area_um2", "total_area_um2", "mean_area_um2",
      "median_area_um2", "total_particle_count", "percentage",
      "confidence_level", "percentage_uncertainty",
      "percentage_ci_lower", "percentage_ci_upper",
      "total_concentration_rsd")
  )
  expected_area <- res$particle_details_all_csv[, .(
    count = .N,
    total_area_um2 = sum(area_um2),
    mean_area_um2 = mean(area_um2),
    median_area_um2 = stats::median(area_um2)
  ), by = material_class]
  actual_area <- res$particle_summary_all_csv[, .(
    count, total_area_um2, mean_area_um2, median_area_um2
  ), by = material_class]
  data.table::setorder(expected_area, material_class)
  data.table::setorder(actual_area, material_class)
  expect_equal(actual_area, expected_area)
  expect_true(all(res$particle_summary_all_csv$map_area_um2 == 4 * 25^2))
  expect_equal(sum(res$particle_summary_all_csv$percentage), 100)
  expect_true(all(res$particle_summary_all_csv$total_particle_count ==
                    sum(res$particle_summary_all_csv$count)))
  expect_true(all(res$particle_summary_all_csv$total_concentration_rsd ==
                    sum(res$particle_summary_all_csv$count)^(-1 / 2)))
  expect_true(all(res$particle_summary_all_csv$percentage_ci_lower >= 0))
  expect_true(all(res$particle_summary_all_csv$percentage_ci_upper <= 100))
  expect_named(
    res$samples[[1]],
    c("sample_id", "particle_details_csv", "particle_summary_csv",
      "particles_raw_rds", "particles_rds", "particle_image",
      "particle_heatmap", "particle_heatmap_thresholded",
      "cor_heatmap", "sn_histogram", "cor_histogram",
      "time_rds")
  )
  expect_identical(
    attr(res$samples[[1]]$particles_rds, "openspecy_object_type"),
    "particle_centroids"
  )
})

test_that(".normalize_particle_samples() expands a file-path vector", {
  normalized <- OpenSpecy:::.normalize_particle_samples(c("a.h5", "b.h5"))
  expect_type(normalized, "list")
  expect_length(normalized, 2L)
  expect_identical(normalized[[1]], "a.h5")
  expect_identical(normalized[[2]], "b.h5")
  expect_identical(names(normalized), c("a", "b"))

  single <- OpenSpecy:::.normalize_particle_samples("a.h5")
  expect_length(single, 1L)
  expect_identical(single[[1]], "a.h5")

  object <- as_OpenSpecy(1:2, spectra = data.frame(a = 1:2))
  wrapped <- OpenSpecy:::.normalize_particle_samples(object)
  expect_length(wrapped, 1L)
  expect_identical(wrapped[[1]], object)
})

test_that("particle analysis discovers one basename-matched ENVI image", {
  skip_if_not_installed("png")
  directory <- tempfile("particle-companion-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  dat <- file.path(directory, "sample.dat")
  jpg <- file.path(directory, "sample.JPG")
  png <- file.path(directory, "other.png")
  file.create(dat, jpg, png)

  expect_identical(
    OpenSpecy:::.particle_companion_image(dat),
    normalizePath(jpg, winslash = "/")
  )
  duplicate <- file.path(directory, "sample.png")
  file.create(duplicate)
  expect_warning(
    expect_null(OpenSpecy:::.particle_companion_image(dat)),
    "Multiple same-basename"
  )

  unlink(c(jpg, duplicate))
  image_path <- file.path(directory, "sample.png")
  image <- array(0, dim = c(8, 8, 3))
  image[c(2, 7), 2:7, 1L] <- 1
  image[2:7, c(2, 7), 1L] <- 1
  png::writePNG(image, image_path)
  map <- as_OpenSpecy(
    1:2, spectra = matrix(1:8, nrow = 2),
    metadata = data.frame(x = c(0, 1, 0, 1), y = c(0, 0, 1, 1))
  )
  attached <- OpenSpecy:::.attach_particle_image(
    map, images = NULL, bottom_left = NULL, top_right = NULL, i = 1L,
    source = dat
  )
  expect_identical(visual_image(attached)$source,
                   normalizePath(image_path, winslash = "/"))
  expect_identical(visual_image(attached)$detection_method,
                   "red_box")
})

test_that("automate_particle_analysis() reads a vector of file paths one at a time", {
  wn <- seq(750, 1800, length.out = 40)
  pe <- sin(wn / 120) + 1
  mineral <- cos(wn / 130) + 1
  lib <- as_OpenSpecy(
    wn,
    spectra = cbind(pe = pe, mineral = mineral),
    metadata = data.frame(
      x = 0:1,
      y = 0,
      sample_name = c("pe", "mineral"),
      material_class = c("poly(ethylene)", "mineral")
    )
  )
  map <- as_OpenSpecy(
    wn,
    spectra = cbind(pe + 0.01, pe + 0.02, mineral + 0.01, rep(0, length(wn))),
    metadata = data.frame(x = c(0, 1, 0, 1), y = c(0, 0, 1, 1))
  )

  paths <- c(
    tempfile("particle-sample-a-", fileext = ".rds"),
    tempfile("particle-sample-b-", fileext = ".rds")
  )
  on.exit(unlink(paths), add = TRUE)
  write_spec(map, paths[[1L]])
  write_spec(map, paths[[2L]])

  res <- automate_particle_analysis(
    paths,
    lib,
    sn_threshold_min = 0.001,
    area_threshold = 0,
    outputs = c("details", "summary"),
    process_args = list(smooth_intens = FALSE, make_rel = TRUE)
  )

  expect_s3_class(res, "OpenSpecyParticleAnalysis")
  expect_length(res$samples, 2L)
  expect_identical(
    names(res$samples),
    tools::file_path_sans_ext(basename(paths))
  )
  expect_gt(nrow(res$particle_details_all_csv), 0)
  expect_setequal(
    unique(res$particle_details_all_csv$sample_id), names(res$samples)
  )
})

test_that("H5 paths route through bounded FileSpecs analysis", {
  opened <- character()
  routed_modes <- character()
  fake_specs <- structure(list(), class = c("FileSpecs", "Specs", "list"))
  empty <- data.table::data.table()
  sample <- list(
    sample_id = "large", particle_details_csv = empty,
    particle_summary_csv = empty, particles_raw_rds = fake_specs,
    particles_rds = NULL, particle_image = NULL, particle_heatmap = NULL,
    particle_heatmap_thresholded = NULL, cor_heatmap = NULL,
    sn_histogram = NULL, cor_histogram = NULL, time_rds = NULL
  )
  local_mocked_bindings(
    open_specs = function(path, ...) {
      opened <<- c(opened, path)
      fake_specs
    },
    automate_particle_analysis.FileSpecs = function(...) {
      args <- list(...)
      routed_modes <<- c(routed_modes, args$file_processing)
      structure(
        list(samples = list(Region1 = sample),
             particle_details_all_csv = empty,
             particle_summary_all_csv = empty),
        class = c("OpenSpecyParticleAnalysis", "list")
      )
    },
    .read_particle_sample = function(...) {
      stop("H5 path was read eagerly")
    },
    .package = "OpenSpecy"
  )

  result <- automate_particle_analysis(
    "large.h5", library = list(), collapse_function = mean
  )
  memory_result <- automate_particle_analysis(
    "large.h5", library = list(), collapse_function = mean,
    file_processing = "memory"
  )

  expect_identical(opened, rep("large.h5", 2L))
  expect_identical(routed_modes, c("stream", "memory"))
  expect_named(result$samples, "large")
  expect_identical(result$samples$large$sample_id, "large")
  expect_named(memory_result$samples, "large")
})

test_that("particle model matching preserves rank-1 gated route audits", {
  query <- as_OpenSpecy(
    1:3,
    spectra = matrix(
      seq_len(9), nrow = 3L,
      dimnames = list(NULL, c("a", "b", "c"))
    ),
    metadata = data.table::data.table(
      x = 1:3, y = 0, feature_id = c("a", "b", "c")
    )
  )
  model <- list(hierarchy_cols = c("material_type", "material_group"))
  prediction <- data.table::data.table(
    x = 1:3, y = 1:3, z = 0.1, value = c(0.8, 0.7, 0.6), rank = 1L,
    name = c("polyethylene", "polyvinyl alcohol", "organic matter"),
    routed_material_type = c("plastic", "plastic", "not plastic"),
    material_type_probability = c(0.9, 0.85, 0.95),
    routed_material_group = c("olefinic", "vinyl alcohol", "non-polymer"),
    material_group_probability = c(0.8, 0.75, 1),
    terminal_node = c("olefin", "vinyl", "nonpolymer")
  )
  local_mocked_bindings(
    match_spec = function(...) prediction,
    .package = "OpenSpecy"
  )

  matched <- OpenSpecy:::.append_particle_matches(
    query, model, material_col = "material_class",
    library_id_col = "sample_name"
  )

  expect_identical(matched$metadata$material_class, prediction$name)
  expect_equal(matched$metadata$max_cor_val, prediction$value)
  expect_identical(matched$metadata$routed_material_type,
                   prediction$routed_material_type)
  expect_equal(matched$metadata$material_group_probability,
               prediction$material_group_probability)
  expect_identical(matched$metadata$terminal_node, prediction$terminal_node)

  details <- OpenSpecy:::.particle_details_table(
    matched, "sample", "material_class", cor_threshold = 0.5,
    pixel_length = 1, origin = c(0, 0)
  )
  expect_true(all(c(
    "routed_material_type", "material_type_probability",
    "routed_material_group", "material_group_probability", "terminal_node"
  ) %in% names(details)))

  route_cols <- OpenSpecy:::.particle_route_audit_columns(matched$metadata)
  without_route <- matched
  without_route$metadata[, (route_cols) := NULL]
  expect_equal(
    OpenSpecy:::.particle_summary_table(
      matched, "sample", "material_class", pixel_length = 1, map = query
    ),
    OpenSpecy:::.particle_summary_table(
      without_route, "sample", "material_class", pixel_length = 1,
      map = query
    )
  )
  unrelated <- data.table::data.table(
    routed_level = "x", level_probability = 0.9,
    calibration_probability = 0.2, terminal_node = "node"
  )
  expect_setequal(
    OpenSpecy:::.particle_route_audit_columns(unrelated),
    c("routed_level", "level_probability", "terminal_node")
  )
})

test_that("file-backed model matching retains gated route audits", {
  index <- data.table::data.table(
    col_id = c("pixel_a", "pixel_b"), source_id = 1:2,
    row = 1L, col = 1:2
  )
  file_specs <- structure(list(), class = c("FileSpecs", "Specs", "list"))
  model <- list(hierarchy_cols = c("material_type", "material_group"))
  local_mocked_bindings(
    .filespec_index = function(x) index,
    .filespec_axis = function(x) 1:3,
    .filespec_read_values = function(x, index, ...) {
      ids <- c("pixel_a", "pixel_b")[index]
      list(
        wavenumber = 1:3,
        spectra = matrix(
          seq_len(3L * length(index)), nrow = 3L,
          dimnames = list(NULL, ids)
        ),
        index = data.table::data.table(col_id = ids)
      )
    },
    .filespec_values_to_OpenSpecy = function(x, values) {
      as_OpenSpecy(
        values$wavenumber, spectra = values$spectra,
        metadata = data.table::data.table(
          col_id = colnames(values$spectra)
        )
      )
    },
    .process_for_particle_match = function(x, ...) x,
    match_spec = function(x, library, ...) {
      n <- ncol(x$spectra)
      data.table::data.table(
        x = seq_len(n), y = seq_len(n), z = 0.1,
        value = seq(0.9, 0.8, length.out = n), rank = 1L,
        name = c("polyethylene", "organic matter")[seq_len(n)],
        routed_material_type = c("plastic", "not plastic")[seq_len(n)],
        material_type_probability = c(0.95, 0.9)[seq_len(n)],
        routed_material_group = c("olefinic", "non-polymer")[seq_len(n)],
        material_group_probability = c(0.85, 1)[seq_len(n)],
        terminal_node = c("olefin", "nonpolymer")[seq_len(n)]
      )
    },
    .package = "OpenSpecy"
  )

  matches <- OpenSpecy:::.filespec_particle_matches(
    file_specs, eligible = c(TRUE, TRUE), library = model,
    process_args = list(), material_col = "material_class",
    library_id_col = "sample_name", spectral_smooth = FALSE,
    sigma1 = c(1, 1, 1), chunk_size = 10L
  )

  expect_identical(matches$object_id, c("pixel_a", "pixel_b"))
  expect_identical(matches$routed_material_type,
                   c("plastic", "not plastic"))
  expect_equal(matches$material_group_probability, c(0.85, 1))
  expect_identical(matches$terminal_node, c("olefin", "nonpolymer"))

  flat_empty <- OpenSpecy:::.filespec_particle_matches(
    file_specs, eligible = c(FALSE, FALSE), library = list(),
    process_args = list(), material_col = "material_class",
    library_id_col = "sample_name", spectral_smooth = FALSE,
    sigma1 = c(1, 1, 1), chunk_size = 10L
  )
  expect_false("terminal_node" %in% names(flat_empty))
})

test_that("automate_particle_analysis() rejects removed legacy arguments", {
  wn <- 1:5
  os <- as_OpenSpecy(wn, spectra = matrix(seq_len(10), nrow = 5))
  expect_error(
    automate_particle_analysis(os, os, adj_map_baseline = TRUE),
    "Removed automate_particle_analysis"
  )
  expect_error(
    automate_particle_analysis(os, os, spatial_smooth = TRUE),
    "spatial_smooth"
  )
  expect_error(
    automate_particle_analysis(os, os, top_n = 2L),
    "top_n"
  )
  expect_error(
    automate_particle_analysis(
      os, os, sn_threshold_min = 2, sn_threshold_max = 1
    ),
    "sn_threshold_min"
  )
})

test_that("particle S/N ranges are explicit, validated, and applied", {
  range <- list(min = c(800, 2420), max = c(2200, 3200))
  expect_identical(OpenSpecy:::.validate_particle_sn_range(range), range)
  expect_identical(
    OpenSpecy:::.particle_sn_bands(
      c(700, 800, 2200, 2300, 2420, 3200, 3300), range
    ),
    c(2L, 3L, 5L, 6L)
  )
  expect_error(
    OpenSpecy:::.validate_particle_sn_range(list(min = 800, max = c(700, 900))),
    "sn_range"
  )

  map <- as_OpenSpecy(
    c(800, 900, 1000, 1100),
    spectra = cbind(a = 1:4, b = 4:1),
    metadata = data.frame(x = 0:1, y = 0)
  )
  observed_axis <- NULL
  local_mocked_bindings(
    sig_noise = function(x, ...) {
      observed_axis <<- x$wavenumber
      rep(0, ncol(x$spectra))
    },
    .package = "OpenSpecy"
  )
  expect_message(
    automate_particle_analysis(
      map, map, sn_threshold_min = 0.01,
      sn_range = list(min = 900, max = 1000), outputs = "details"
    ),
    "removed every map pixel"
  )
  expect_identical(observed_axis, c(900, 1000))
})

test_that("automate_particle_analysis() smooths in-memory maps when requested", {
  coords <- expand.grid(x = 0:2, y = 0:2)
  spectra <- matrix(0, nrow = 5, ncol = nrow(coords),
                    dimnames = list(NULL, paste0("cell_", seq_len(nrow(coords)))))
  spectra[3, 5] <- 100
  map <- as_OpenSpecy(1:5, spectra = spectra, metadata = coords)

  raw <- .read_particle_sample(map, spectral_smooth = FALSE,
                               sigma = c(1, 1, 1))
  smoothed <- .read_particle_sample(map, spectral_smooth = TRUE,
                                    sigma = c(1, 1, 1))

  expect_equal(dim(smoothed$spectra), dim(raw$spectra))
  expect_false(isTRUE(all.equal(smoothed$spectra, raw$spectra)))
})

test_that("automate_particle_analysis() accepts both threshold extremes", {
  wn <- seq(750, 1800, length.out = 40)
  particle <- sin(wn / 120) + 1
  map <- as_OpenSpecy(
    wn,
    spectra = matrix(rep(particle, 4), ncol = 4),
    metadata = expand.grid(x = 0:1, y = 0:1)
  )
  library <- as_OpenSpecy(
    wn, spectra = matrix(particle, ncol = 1,
                         dimnames = list(NULL, "particle")),
    metadata = data.frame(sample_name = "particle",
                          material_class = "polymer")
  )

  retained <- NULL
  expect_message(
    retained <- automate_particle_analysis(
      map, library, sn_threshold_min = -Inf, sn_threshold_max = Inf,
      metric = "tot_sig", area_threshold = 0,
      outputs = c("details", "summary", "processed"),
      process_args = list(smooth_intens = FALSE, make_rel = TRUE)
    ),
    "retained every map pixel"
  )
  expect_s3_class(retained, "OpenSpecyParticleAnalysis")
  expect_equal(ncol(retained$samples[[1]]$particles_rds$spectra), 1L)
  expect_equal(retained$samples[[1]]$particles_rds$metadata$area, 4L)
  expect_equal(nrow(retained$particle_details_all_csv), 1L)

  strategy_calls <- 0L
  local_mocked_bindings(
    .particle_strategy_map = function(...) {
      strategy_calls <<- strategy_calls + 1L
      stop("particle strategy must not run")
    },
    .package = "OpenSpecy"
  )
  removed <- NULL
  expect_message(
    removed <- automate_particle_analysis(
      map, library, sn_threshold_min = 1e12, sn_threshold_max = Inf,
      metric = "tot_sig"
    ),
    "removed every map pixel"
  )
  expect_identical(strategy_calls, 0L)
  expect_null(removed$samples[[1]]$particles_rds)
  expect_equal(removed$particle_summary_all_csv$count, 0L)
  expect_equal(removed$particle_summary_all_csv$total_particle_count, 0L)
  expect_true(is.na(removed$particle_summary_all_csv$percentage_uncertainty))
  expect_true(is.na(removed$particle_summary_all_csv$total_concentration_rsd))
  expect_equal(removed$particle_summary_all_csv$map_area_um2, 4 * 25^2)
  expect_equal(removed$particle_summary_all_csv$total_area_um2, 0)
  expect_true(is.na(removed$particle_summary_all_csv$mean_area_um2))
  expect_true(is.na(removed$particle_summary_all_csv$median_area_um2))
})

test_that("particle preprocessing preserves an explicit target axis", {
  source <- as_OpenSpecy(
    seq(700, 1300, by = 10),
    spectra = matrix(seq_len(61), ncol = 1)
  )
  target <- c(721.2, 805.8, 934.6, 1102.1, 1277.7)
  library <- as_OpenSpecy(target, spectra = matrix(seq_along(target), ncol = 1))
  processed <- OpenSpecy:::.process_for_particle_match(
    source, library,
    list(
      conform_spec = TRUE,
      conform_spec_args = list(range = target, res = NULL, type = "roll"),
      restrict_range = FALSE, smooth_intens = FALSE, make_rel = FALSE
    )
  )
  expect_identical(processed$wavenumber, target)
})

test_that("cell matches preserve rows when metadata identifiers repeat", {
  axis <- seq(750, 780, by = 10)
  map <- as_OpenSpecy(
    axis,
    spectra = matrix(
      seq_len(length(axis) * 4L), nrow = length(axis),
      dimnames = list(NULL, paste0("pixel_", seq_len(4L)))
    ),
    metadata = data.frame(
      col_id = rep(c("cell_1", "cell_2"), 2L),
      x = rep(0:1, 2L), y = 0,
      region = rep(c("region-a", "region-b"), each = 2L)
    )
  )
  map$metadata$col_id <- rep(c("cell_1", "cell_2"), 2L)
  matched <- filter_spec(map, c(TRUE, FALSE, TRUE, TRUE))
  matched$metadata$material_class <- c("a", "b", "a")
  matched$metadata$max_cor_val <- c(0.91, 0.82, 0.73)

  joined <- OpenSpecy:::.join_particle_cell_matches(
    map, matched, "material_class"
  )

  expect_equal(nrow(joined$metadata), ncol(joined$spectra))
  expect_identical(
    joined$metadata$material_class,
    c("a", NA_character_, "b", "a")
  )
  expect_equal(joined$metadata$max_cor_val, c(0.91, NA, 0.82, 0.73))
  expect_identical(colnames(joined$spectra), colnames(map$spectra))

  malformed <- matched
  malformed$metadata <- malformed$metadata[-1L]
  expect_error(
    OpenSpecy:::.join_particle_cell_matches(
      map, malformed, "material_class"
    ),
    "processed particle metadata must have one row per spectrum",
    fixed = TRUE
  )
})

test_that("all-cell analysis supports unnamed libraries and repeated regions", {
  wn <- seq(750, 2200, length.out = 30)
  pe <- sin(wn / 100) + 1
  pp <- cos(wn / 90) + 1
  lib <- as_OpenSpecy(
    wn,
    spectra = cbind(pe = pe, pp = pp),
    metadata = data.frame(
      col_id = c("pe", "pp"),
      material_class = c("poly(ethylene)", "poly(propylene)")
    )
  )
  map <- as_OpenSpecy(
    wn,
    spectra = cbind(
      region_a_pe = pe, region_a_pp = pp,
      region_b_pp = pp, region_b_pe = pe
    ),
    metadata = data.frame(
      x = rep(0:1, 2L), y = 0,
      region = rep(c("region-a", "region-b"), each = 2L)
    )
  )
  map$metadata$col_id <- NULL

  result <- automate_particle_analysis(
    map, lib, particle_id_strategy = "all_cell_id",
    sn_threshold_min = -Inf, sn_threshold_max = Inf,
    area_threshold = 0,
    outputs = c("raw", "processed"),
    process_args = list(smooth_intens = FALSE, make_rel = TRUE)
  )

  raw <- result$samples[[1L]]$particles_raw_rds
  processed <- result$samples[[1L]]$particles_rds
  expect_equal(nrow(raw$metadata), ncol(raw$spectra))
  expect_identical(
    raw$metadata$material_class,
    c("poly(ethylene)", "poly(propylene)",
      "poly(propylene)", "poly(ethylene)")
  )
  expect_equal(nrow(processed$metadata), ncol(processed$spectra))
  expect_equal(data.table::uniqueN(raw$metadata$partition_source), 2L)
})

test_that("automate_particle_analysis() keeps all-cell coordinates and visual colors", {
  wn <- seq(750, 2200, length.out = 30)
  map_wn <- wn + 0.37
  pe <- sin(wn / 100) + 1
  pp <- cos(wn / 90) + 1
  map_pe <- sin(map_wn / 100) + 1
  map_pp <- cos(map_wn / 90) + 1
  lib <- as_OpenSpecy(
    wn,
    spectra = cbind(pe = pe, pp = pp),
    metadata = data.frame(
      x = 0:1,
      y = 0,
      sample_name = c("pe", "pp"),
      material_class = c("poly(ethylene)", "poly(propylene)")
    )
  )
  map <- as_OpenSpecy(
    map_wn,
    spectra = stats::setNames(
      data.frame(map_pe, map_pp, map_pe + 0.01, map_pp + 0.01),
      paste0("cell_", 1:4)
    ),
    metadata = data.frame(x = c(0, 1, 0, 1), y = c(0, 0, 1, 1))
  )
  img <- array(1, dim = c(4, 4, 3))
  img[, , 1] <- 0.2
  img[, , 2] <- 0.4
  img[, , 3] <- 0.6
  map <- add_visual_image(map, img, bottom_left = c(1, 4),
                          top_right = c(4, 1))

  res <- automate_particle_analysis(
    map,
    lib,
    material_col = "material_class",
    particle_id_strategy = "all_cell_id",
    sn_threshold_min = -Inf,
    sn_threshold_max = Inf,
    area_threshold = 0,
    outputs = c("details", "summary", "processed"),
    process_args = list(smooth_intens = FALSE, make_rel = TRUE)
  )

  expect_gt(nrow(res$particle_details_all_csv), 0)
  expect_contains(names(res$particle_details_all_csv), c("r", "g", "b"))
  expect_true(all(stats::complete.cases(res$particle_details_all_csv[, c("r", "g", "b")])))
  expect_false(any(grepl("\\.x$|\\.y$", names(res$samples[[1]]$particles_rds$metadata))))
  expect_true(all(c("x", "y") %in% names(res$samples[[1]]$particles_rds$metadata)))
  expect_true(all(res$samples[[1]]$particles_rds$wavenumber %in% lib$wavenumber))
})

test_that("automate_particle_analysis() returns and writes image outputs", {
  wn <- seq(750, 1800, length.out = 40)
  pe <- sin(wn / 120) + 1
  mineral <- cos(wn / 130) + 1
  lib <- as_OpenSpecy(
    wn,
    spectra = cbind(pe = pe, mineral = mineral),
    metadata = data.frame(
      sample_name = c("pe", "mineral"),
      material_class = c("poly(ethylene)", "mineral")
    )
  )
  map <- as_OpenSpecy(
    wn,
    spectra = cbind(pe + 0.01, pe + 0.02, mineral + 0.01, rep(0, length(wn))),
    metadata = data.frame(x = c(0, 1, 0, 1), y = c(0, 0, 1, 1))
  )
  out_dir <- tempfile("apa-images-")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  res <- automate_particle_analysis(
    list(small = map),
    lib,
    output_dir = out_dir,
    sn_threshold_min = 0.001,
    area_threshold = 0,
    outputs = c("details", "summary", "raw", "processed",
                "particle_image", "heatmap", "thresholded", "correlation",
                "sn_histogram", "cor_histogram"),
    process_args = list(smooth_intens = FALSE, make_rel = TRUE)
  )

  sample <- res$samples$small
  expect_identical(sample$particle_image$type, "heatmap_categorical")
  expect_identical(sample$particle_heatmap$type, "heatmap")
  expect_identical(sample$particle_heatmap_thresholded$type, "heatmap_binary")
  expect_identical(sample$cor_heatmap$type, "heatmap_categorical")
  expect_identical(sample$sn_histogram$type, "histogram")
  expect_identical(sample$cor_histogram$type, "histogram")
  expect_true(all(c("x", "y", "z") %in% names(sample$particle_heatmap)))
  expect_equal(sample$sn_histogram$thresholds, 0.001)
  expect_equal(sample$cor_histogram$thresholds, 0.7)
  expect_true(file.exists(file.path(out_dir, "particle_image_small.png")))
  expect_true(file.exists(file.path(out_dir, "particle_heatmap_small.png")))
  expect_true(file.exists(file.path(out_dir,
                                   "particle_heatmap_thresholded_small.jpg")))
  expect_true(file.exists(file.path(out_dir, "cor_heatmap_small.png")))
  expect_true(file.exists(file.path(out_dir, "sn_histogram_small.png")))
  expect_true(file.exists(file.path(out_dir, "cor_histogram_small.png")))
  saved_particles <- readRDS(file.path(out_dir, "particles_small.rds"))
  expect_identical(
    attr(saved_particles, "openspecy_object_type"), "particle_centroids"
  )

  replay <- tempfile(fileext = ".png")
  grDevices::png(replay, width = 600, height = 600)
  grDevices::dev.control(displaylist = "enable")
  expect_invisible(plot(res, sample = "small", which = "sn_histogram"))
  grDevices::dev.off()
  expect_gt(file.info(replay)$size, 0)
})

test_that("file-backed output names retain the complete source basename", {
  descriptor <- list(source = list(
    backend = "h5",
    members = data.frame(path = file.path(
      "input", "Recovery_red_beads_75-90um_5um-screen_Region1.h5"
    )),
    layout = list(regions = list(Region1 = list()))
  ))
  expect_identical(
    OpenSpecy:::.particle_filespec_output_names(descriptor, "Region1"),
    "Recovery_red_beads_75-90um_5um-screen_Region1"
  )

  descriptor$source$members$path <- file.path("input", "complete-map.h5")
  descriptor$source$layout$regions$Region2 <- list()
  expect_identical(
    OpenSpecy:::.particle_filespec_output_names(
      descriptor, c("Region1", "Region2")
    ),
    c("complete-map_Region1", "complete-map_Region2")
  )
})

test_that("particle heatmap scale includes the finite endpoints", {
  scale <- .particle_continuous_scale(c(NA, -2.5, 0, 7.25, Inf))
  expect_equal(scale$range, c(-2.5, 7.25))
  expect_equal(range(scale$ticks), scale$range)
})
test_that("removed particle arguments are absent from the public methods", {
  for (fun in list(
    automate_particle_analysis,
    OpenSpecy:::automate_particle_analysis.default,
    OpenSpecy:::automate_particle_analysis.FileSpecs
  )) {
    argument_names <- names(formals(fun))
    expect_identical(tail(argument_names, 4L),
                     c("specs_centers", "file_processing", "stripe_correction", "..."))
    expect_false(any(c("spatial_smooth", "top_n") %in% argument_names))
  }
})

particle_partition_fixture <- function() {
  coords <- expand.grid(x = 0:4, y = 0:1)
  family_a <- c(1, 2, 5, 2, 1, 3)
  family_b <- c(5, 2, 1, 2, 5, 1)
  family <- rep(c("a", "b", "a", "a", "b"), 2)
  spectra <- vapply(family, function(value) {
    if (identical(value, "a")) family_a else family_b
  }, numeric(length(family_a)))
  colnames(spectra) <- paste0("pixel_", seq_len(nrow(coords)))
  map <- as_OpenSpecy(
    seq(800, 1300, length.out = nrow(spectra)), spectra = spectra,
    metadata = coords
  )
  attr(map, "partition_fixture") <- "preserve-me"
  list(
    map = map,
    eligible = coords$x != 2,
    family = family
  )
}

test_that("connected particle partitions return complete stable membership", {
  fixture <- particle_partition_fixture()
  result <- OpenSpecy:::.partition_particle_map(
    fixture$map,
    eligible = fixture$eligible,
    strategy = "collapse",
    collapse_function = "mean",
    area_threshold = 4
  )

  expect_s3_class(result$analysis_units, "OpenSpecy")
  expect_s3_class(result$pixel_to_unit, "data.table")
  expect_identical(result$pixel_to_unit$pixel_index, seq_len(10L))
  expect_identical(result$pixel_to_unit$pixel_id,
                   colnames(fixture$map$spectra))
  expect_identical(result$pixel_to_unit$eligible, fixture$eligible)
  expect_equal(data.table::uniqueN(na.omit(result$pixel_to_unit$region_id)), 2L)
  expect_equal(data.table::uniqueN(na.omit(result$pixel_to_unit$unit_id)), 2L)
  expect_true(all(result$pixel_to_unit$area[fixture$eligible] == 4L))
  expect_true(all(result$pixel_to_unit$kept[fixture$eligible]))
  expect_true(all(is.na(result$pixel_to_unit$unit_id[!fixture$eligible])))
  expect_true(all(result$pixel_to_unit$rejection_reason[!fixture$eligible] ==
                    "threshold"))
  expect_identical(colnames(result$analysis_units$spectra),
                   result$analysis_units$metadata$unit_id)
  expect_equal(ncol(result$analysis_units$spectra),
               nrow(result$analysis_units$metadata))
  expect_identical(attr(result$analysis_units, "partition_fixture"),
                   "preserve-me")
  expect_identical(colnames(result$analysis_units$spectra),
                   result$analysis_units$metadata$col_id)
  expect_identical(result$analysis_units$metadata$col_id,
                   result$analysis_units$metadata$unit_id)
})

test_that("particle partitions scope repeated coordinates to source maps", {
  wave <- seq(800, 1300, length.out = 6)
  family_a <- c(1, 2, 5, 2, 1, 3)
  family_b <- c(5, 2, 1, 2, 5, 1)
  spectra <- cbind(family_a, family_a, family_b, family_b)
  colnames(spectra) <- paste0("pixel_", seq_len(ncol(spectra)))
  map <- as_OpenSpecy(
    wave,
    spectra = spectra,
    metadata = data.frame(
      x = c(0, 1, 0, 1), y = c(0, 0, 0, 0),
      file_id = c("map-a", "map-a", "map-b", "map-b"),
      file_name = c("a.h5", "a.h5", "b.h5", "b.h5"),
      spectrum_identity = paste0("pixel-identity-", seq_len(4)),
      snr = c(1, 3, 2, 6), max_cor_val = c(0.2, 0.6, 0.3, 0.9),
      r = c(3, 4, 5, 12), g = c(0, 0, 6, 8), b = c(1, 1, 2, 2),
      mean_snr = 999, mean_cor = 999,
      mean_r = 999L, mean_g = 999L, mean_b = 999L,
      perimeter = rep(999, 4), rectangular_min = rep(999, 4),
      feret_max = rep(999, 4),
      convex_hull_area = rep(999, 4), first_x = rep(999, 4)
    )
  )
  attr(map, "source_fixture") <- "preserve-me"

  connected <- OpenSpecy:::.partition_particle_map(
    map, strategy = "collapse", collapse_function = "mean",
    area_threshold = 1
  )
  expect_equal(data.table::uniqueN(connected$pixel_to_unit$source_id), 2L)
  expect_equal(data.table::uniqueN(connected$pixel_to_unit$region_id), 2L)
  expect_equal(data.table::uniqueN(connected$pixel_to_unit$unit_id), 2L)
  expect_true(all(connected$pixel_to_unit$area == 2L))
  expect_true(all(
    connected$pixel_to_unit[kept == TRUE,
      data.table::uniqueN(source_id), by = unit_id]$V1 == 1L
  ))
  expect_identical(colnames(connected$analysis_units$spectra),
                   connected$analysis_units$metadata$col_id)
  expect_identical(connected$analysis_units$metadata$col_id,
                   connected$analysis_units$metadata$unit_id)
  expect_setequal(connected$analysis_units$metadata$file_id,
                  c("map-a", "map-b"))
  expect_setequal(connected$analysis_units$metadata$file_name,
                  c("a.h5", "b.h5"))
  expect_true(all(is.na(connected$analysis_units$metadata$spectrum_identity)))
  expect_equal(connected$analysis_units$metadata$x, c(0.5, 0.5))
  expect_equal(connected$analysis_units$metadata$y, c(0, 0))
  expect_equal(connected$analysis_units$metadata$perimeter, c(2, 2))
  expect_equal(connected$analysis_units$metadata$feret_max, c(2, 2))
  expect_equal(connected$analysis_units$metadata$feret_min, c(1, 1))
  expect_equal(connected$analysis_units$metadata$rectangular_min, c(1, 1))
  expect_equal(connected$analysis_units$metadata$convex_hull_area, c(0, 0))
  expect_equal(connected$analysis_units$metadata$first_x, c(0, 0))
  expect_equal(connected$analysis_units$metadata$mean_snr, c(2, 4))
  expect_equal(connected$analysis_units$metadata$mean_cor, c(0.4, 0.6))
  expect_equal(connected$analysis_units$metadata$mean_r, c(3, 9))
  expect_equal(connected$analysis_units$metadata$mean_g, c(0, 7))
  expect_equal(connected$analysis_units$metadata$mean_b, c(1, 2))
  expect_identical(attr(connected$analysis_units, "source_fixture"),
                   "preserve-me")

  nonspatial <- OpenSpecy:::.partition_particle_map(
    map, strategy = "nonspatial_collapse", pca_components = 3,
    centers = 10, collapse_function = "mean", area_threshold = 1
  )
  expect_equal(data.table::uniqueN(nonspatial$pixel_to_unit$unit_id), 2L)
  expect_true(all(
    nonspatial$pixel_to_unit[kept == TRUE,
      data.table::uniqueN(source_id), by = unit_id]$V1 == 1L
  ))
  expect_setequal(nonspatial$analysis_units$metadata$file_id,
                  c("map-a", "map-b"))
  expect_identical(colnames(nonspatial$analysis_units$spectra),
                   nonspatial$analysis_units$metadata$col_id)
  expect_equal(nonspatial$analysis_units$metadata$mean_snr, c(2, 4))
  expect_equal(nonspatial$analysis_units$metadata$mean_cor, c(0.4, 0.6))
  expect_equal(nonspatial$analysis_units$metadata$mean_r, c(3, 9))
  expect_equal(nonspatial$analysis_units$metadata$mean_g, c(0, 7))
  expect_equal(nonspatial$analysis_units$metadata$mean_b, c(1, 2))
  expect_false(any(c("perimeter", "rectangular_min", "feret_min", "feret_max",
                     "convex_hull_area", "first_x", "first_y") %in%
                   names(nonspatial$analysis_units$metadata)))
})

test_that("H5 regions scope repeated coordinates within one file", {
  spectra <- matrix(
    rep(seq_len(6), 4), nrow = 6,
    dimnames = list(NULL, paste0("region_pixel_", seq_len(4)))
  )
  map <- as_OpenSpecy(
    seq(800, 1300, length.out = 6),
    spectra = spectra,
    metadata = data.frame(
      x = c(0, 1, 0, 1), y = 0,
      file_id = "shared-file", file_name = "map.h5",
      region = c("region-a", "region-a", "region-b", "region-b")
    )
  )

  result <- OpenSpecy:::.partition_particle_map(
    map, strategy = "collapse", collapse_function = "mean",
    area_threshold = 1
  )
  expect_equal(data.table::uniqueN(result$pixel_to_unit$source_id), 2L)
  expect_equal(data.table::uniqueN(result$pixel_to_unit$unit_id), 2L)
  expect_setequal(result$analysis_units$metadata$region,
                  c("region-a", "region-b"))
  expect_true(all(
    result$pixel_to_unit[kept == TRUE,
      data.table::uniqueN(source_id), by = unit_id]$V1 == 1L
  ))
  expect_identical(colnames(result$analysis_units$spectra),
                   result$analysis_units$metadata$col_id)
})

test_that("mixed uploads encode missing source fields row by row", {
  spectra <- matrix(
    rep(seq_len(6), 6), nrow = 6,
    dimnames = list(NULL, paste0("mixed_pixel_", seq_len(6)))
  )
  map <- as_OpenSpecy(
    seq(800, 1300, length.out = 6),
    spectra = spectra,
    metadata = data.frame(
      x = rep(c(0, 1), 3), y = 0,
      file_id = c(rep("h5-file", 4), rep("csv-file", 2)),
      file_name = c(rep("map.h5", 4), rep("map.csv", 2)),
      region = c("region-a", "region-a", "region-b", "region-b", NA, NA)
    )
  )

  result <- OpenSpecy:::.partition_particle_map(
    map, strategy = "collapse", collapse_function = "mean",
    area_threshold = 1
  )
  expect_equal(data.table::uniqueN(result$pixel_to_unit$source_id), 3L)
  expect_equal(data.table::uniqueN(result$pixel_to_unit$unit_id), 3L)
  expect_true(all(
    result$pixel_to_unit[kept == TRUE,
      data.table::uniqueN(source_id), by = unit_id]$V1 == 1L
  ))
  expect_setequal(na.omit(result$analysis_units$metadata$region),
                  c("region-a", "region-b"))
  expect_equal(sum(is.na(result$analysis_units$metadata$region)), 1L)
  expect_identical(colnames(result$analysis_units$spectra),
                   result$analysis_units$metadata$col_id)
  expect_identical(result$analysis_units$metadata$col_id,
                   result$analysis_units$metadata$unit_id)
})

test_that("connected collapse recomputes geometry used by particle details", {
  spectra <- matrix(
    rep(seq_len(6), 4), nrow = 6,
    dimnames = list(NULL, paste0("square_pixel_", seq_len(4)))
  )
  map <- as_OpenSpecy(
    seq(800, 1300, length.out = 6),
    spectra = spectra,
    metadata = data.frame(
      x = c(0, 1, 0, 1), y = c(0, 0, 1, 1),
      perimeter = 999, rectangular_min = 999, feret_min = 999,
      feret_max = 999,
      convex_hull_area = 999, first_x = 999, first_y = 999
    )
  )

  result <- OpenSpecy:::.partition_particle_map(
    map, strategy = "collapse", collapse_function = "mean",
    area_threshold = 1
  )
  md <- result$analysis_units$metadata
  expected_max <- sqrt(2) + 1
  expect_equal(md$area, 4L)
  expect_equal(md$centroid_x, 0.5)
  expect_equal(md$centroid_y, 0.5)
  expect_equal(md$first_x, 0)
  expect_equal(md$first_y, 0)
  expect_equal(md$perimeter, 4)
  expect_equal(md$feret_max, expected_max)
  expect_equal(md$rectangular_min, 4 / expected_max)
  expect_equal(md$feret_min, expected_max)
  expect_equal(md$convex_hull_area, 1)

  details <- OpenSpecy:::.particle_details_table(
    result$analysis_units, "sample", "material_class",
    cor_threshold = 0.7, pixel_length = 2, origin = c(10, 20)
  )
  expect_equal(details$area_um2, 16)
  expect_equal(details$perimeter_um, 8)
  expect_equal(details$max_length_um, 2 * expected_max)
  expect_equal(details$min_length_um, 2 * expected_max)
  expect_equal(details$rectangular_min_um, 8 / expected_max)
  expect_equal(details$aspect_ratio, 1)
  expect_equal(details$circularity, 1 / pi)
  expect_equal(details$centroid_x, 11)
  expect_equal(details$centroid_y, 21)
  expect_equal(details$first_x, 10)
  expect_equal(details$first_y, 20)
})

test_that("many particle units share one stable membership index", {
  n_units <- 400L
  unit_id <- rep(sprintf("unit_%06d", seq_len(n_units)), each = 2L)
  n_pixels <- length(unit_id)
  spectra <- outer(seq_len(4L), seq_len(n_pixels), `+`)
  colnames(spectra) <- paste0("bulk_pixel_", seq_len(n_pixels))
  display <- as_OpenSpecy(
    seq(800, 1100, length.out = nrow(spectra)),
    spectra = spectra,
    metadata = data.frame(
      x = seq_len(n_pixels) - 1L, y = 0,
      unit_id = unit_id,
      constant_tag = unit_id,
      varying_tag = rep(c("left", "right"), n_units),
      snr = rep(seq_len(n_units), each = 2L) + rep(c(0, 1), n_units),
      max_cor_val = rep(seq_len(n_units) / n_units, each = 2L),
      r = rep(c(3, 4), n_units),
      g = rep(c(0, 0), n_units),
      b = rep(c(1, 1), n_units)
    )
  )
  mapping <- data.table::data.table(
    kept = TRUE, unit_id = unit_id, source_id = "bulk-map",
    x = seq_len(n_pixels) - 1L, y = 0,
    cluster_id = NA_character_
  )

  rows <- OpenSpecy:::.particle_membership_rows(unit_id, unique(unit_id))
  expect_length(rows, n_units)
  expect_identical(lengths(rows), rep(2L, n_units))
  expect_identical(unlist(rows, use.names = FALSE), seq_len(n_pixels))

  collapsed <- OpenSpecy:::.collapse_particle_units(
    display, mapping, base::mean, geometric = FALSE
  )
  expected_spectra <- vapply(seq_len(n_units), function(i) {
    rowMeans(spectra[, unit_id == sprintf("unit_%06d", i), drop = FALSE])
  }, numeric(nrow(spectra)))
  expect_equal(unname(collapsed$spectra), unname(expected_spectra))
  expect_identical(colnames(collapsed$spectra), unique(unit_id))
  expect_identical(collapsed$metadata$constant_tag, unique(unit_id))
  expect_true(all(is.na(collapsed$metadata$varying_tag)))
  expect_equal(collapsed$metadata$mean_snr, seq_len(n_units) + 0.5)
  expect_equal(collapsed$metadata$mean_cor, seq_len(n_units) / n_units)
  expect_equal(collapsed$metadata$mean_r, rep(3, n_units))
  expect_equal(collapsed$metadata$mean_g, rep(0, n_units))
  expect_equal(collapsed$metadata$mean_b, rep(1, n_units))
  expect_identical(collapsed$metadata$area, rep(2L, n_units))
  expect_equal(collapsed$metadata$perimeter, rep(2, n_units))
})

test_that("split-based spectral reducers match collapse_spec semantics", {
  spectra <- matrix(
    c(1, 3, 2, 4, 5, 7,
      2, 4, 3, 5, NA, 8,
      4, 8, 6, 10, 12, 14),
    nrow = 3L, byrow = TRUE,
    dimnames = list(NULL, paste0("reducer_pixel_", seq_len(6L)))
  )
  ids <- rep(c("unit_a", "unit_b", "unit_c"), each = 2L)
  map <- as_OpenSpecy(
    c(800, 900, 1000), spectra = spectra,
    metadata = data.frame(unit_id = ids)
  )
  rows <- OpenSpecy:::.particle_membership_rows(ids, unique(ids))
  reducers <- list(
    mean = base::mean,
    median = stats::median,
    sum = base::sum,
    custom = function(x) max(x) - min(x)
  )

  for (FUN in reducers) {
    expected <- collapse_spec(map, fun = FUN, column = "unit_id")$spectra
    actual <- OpenSpecy:::.particle_reduce_unit_spectra(
      map$spectra, rows, FUN
    )
    expect_equal(actual, unname(expected), ignore_attr = TRUE)
  }
})

test_that("visual RGB is registered once without feature relabeling", {
  spectra <- matrix(
    rep(seq_len(6), 4), nrow = 6,
    dimnames = list(NULL, paste0("visual_pixel_", seq_len(4)))
  )
  map <- as_OpenSpecy(
    seq(800, 1300, length.out = 6), spectra = spectra,
    metadata = data.frame(x = c(0, 1, 0, 1), y = c(0, 0, 1, 1))
  )
  image <- array(0, dim = c(4, 4, 3))
  image[, , 1] <- 0.2
  image[, , 2] <- 0.4
  image[, , 3] <- 0.6
  map <- add_visual_image(map, image, bottom_left = c(1, 4),
                          top_right = c(4, 1))
  feature_calls <- 0L
  local_mocked_bindings(
    def_features = function(...) {
      feature_calls <<- feature_calls + 1L
      stop("legacy feature relabeling should not run")
    },
    .package = "OpenSpecy"
  )

  result <- OpenSpecy:::.partition_particle_map(
    map, strategy = "collapse", collapse_function = "mean",
    area_threshold = 1
  )
  expect_identical(feature_calls, 0L)
  expect_equal(result$display$metadata$r, rep(51L, 4L))
  expect_equal(result$display$metadata$g, rep(102L, 4L))
  expect_equal(result$display$metadata$b, rep(153L, 4L))
  expect_equal(result$analysis_units$metadata$mean_r, 51)
  expect_equal(result$analysis_units$metadata$mean_g, 102)
  expect_equal(result$analysis_units$metadata$mean_b, 153)
})

test_that("many K-means groups retain first-seen order and row alignment", {
  groups <- sprintf("group_%03d", c(80:1))
  grouping <- rep(groups, each = 4L)
  scores <- cbind(
    rep(c(-2, -1.9, 2, 2.1), length(groups)),
    rep(c(0, 0.1, 0, 0.1), length(groups))
  )
  clustered <- OpenSpecy:::.particle_kmeans_groups(
    scores, pixel_index = seq_len(nrow(scores)), grouping = grouping,
    centers = 2L, seed = 17L
  )

  expect_identical(names(clustered$effective_centers), groups)
  expect_identical(unname(clustered$effective_centers),
                   rep(2L, length(groups)))
  expect_true(all(vapply(split(clustered$cluster_id, grouping), function(x) {
    identical(unique(x), c("cluster_000001", "cluster_000002"))
  }, logical(1))))
})

test_that("public clustering steps are explicit rather than silently ignored", {
  expect_invisible(OpenSpecy:::.validate_particle_specs_steps(
    c("pca", "kmeans")
  ))
  expect_error(
    OpenSpecy:::.validate_particle_specs_steps("kmeans"),
    "require c\\(\\\"pca\\\", \\\"kmeans\\\"\\)"
  )
  expect_error(
    OpenSpecy:::.validate_particle_specs_steps(c("kmeans", "pca")),
    "retained for compatibility"
  )
})

test_that("material identities define connected regions without matching", {
  fixture <- particle_partition_fixture()
  material <- ifelse(fixture$family == "a", "polymer-a", "polymer-b")
  material[[1L]] <- NA_character_
  result <- OpenSpecy:::.partition_particle_map(
    fixture$map,
    eligible = fixture$eligible,
    strategy = "collapse",
    material = material,
    collapse_function = stats::median,
    area_threshold = 1
  )

  expect_false(result$pixel_to_unit$eligible[[1L]])
  expect_identical(result$pixel_to_unit$rejection_reason[[1L]],
                   "missing material identity")
  kept <- result$pixel_to_unit[result$pixel_to_unit$kept]
  expect_true(all(vapply(split(kept$material, kept$unit_id), function(x) {
    length(unique(x)) == 1L
  }, logical(1))))
  expect_false(any(grepl("polymer", kept$unit_id, fixed = TRUE)))
})

test_that("spatial-cluster PCA/K-means is source-scoped and deterministic", {
  fixture <- particle_partition_fixture()
  set.seed(812)
  seed_before <- .Random.seed
  first <- OpenSpecy:::.partition_particle_map(
    fixture$map,
    eligible = fixture$eligible,
    strategy = "partial_collapse",
    pca_components = 100,
    centers = 100,
    collapse_function = "mean",
    area_threshold = 1,
    seed = 44
  )
  seed_after <- .Random.seed
  second <- OpenSpecy:::.partition_particle_map(
    fixture$map,
    eligible = fixture$eligible,
    strategy = "partial_collapse",
    pca_components = 100,
    centers = 100,
    collapse_function = "mean",
    area_threshold = 1,
    seed = 44
  )

  expect_identical(seed_after, seed_before)
  expect_identical(first$pixel_to_unit, second$pixel_to_unit)
  expect_equal(first$settings$pca_components, 6L)
  expect_equal(unname(first$settings$centers), 2L)
  expect_equal(data.table::uniqueN(na.omit(first$pixel_to_unit$region_id)), 0L)
  expect_equal(data.table::uniqueN(na.omit(first$pixel_to_unit$unit_id)), 2L)
  expect_equal(ncol(first$analysis_units$spectra), 2L)
  by_unit <- first$pixel_to_unit[first$pixel_to_unit$kept,
                                 .(families = data.table::uniqueN(
                                   fixture$family[pixel_index]
                                 )),
                                 by = unit_id]
  expect_true(all(by_unit$families == 1L))
})

test_that("nonspatial PCA/K-means clusters globally with stable mapping", {
  fixture <- particle_partition_fixture()
  first <- OpenSpecy:::.partition_particle_map(
    fixture$map,
    eligible = fixture$eligible,
    strategy = "nonspatial_collapse",
    pca_components = 3,
    centers = 10,
    collapse_function = "median",
    area_threshold = 1,
    seed = 9
  )
  second <- OpenSpecy:::.partition_particle_map(
    fixture$map,
    eligible = fixture$eligible,
    strategy = "nonspatial_collapse",
    pca_components = 3,
    centers = 10,
    collapse_function = "median",
    area_threshold = 1,
    seed = 9
  )

  expect_identical(first$pixel_to_unit$unit_id,
                   second$pixel_to_unit$unit_id)
  expect_true(all(is.na(first$pixel_to_unit$region_id)))
  expect_equal(first$settings$centers[["global"]], 2L)
  expect_equal(data.table::uniqueN(na.omit(first$pixel_to_unit$unit_id)), 2L)
  expect_equal(sort(first$analysis_units$metadata$area), c(4L, 4L))
  expect_equal(nrow(first$pixel_to_unit), ncol(fixture$map$spectra))
})

test_that("spatial cluster composition joins only connected equal materials", {
  wave <- 1:6
  spectra <- cbind(
    p1 = c(1, 2, 6, 2, 1, 1),
    p2 = c(1, 2, 6, 2, 1, 1),
    p3 = c(6, 2, 1, 2, 6, 1),
    p4 = c(6, 2, 1, 2, 6, 1)
  )
  map <- as_OpenSpecy(
    wave, spectra = spectra,
    metadata = data.frame(x = 0:3, y = 0)
  )
  clusters <- OpenSpecy:::.partition_particle_map(
    map, strategy = "nonspatial_collapse", pca_components = 2,
    centers = 2, collapse_function = "mean", area_threshold = 1,
    seed = 4
  )
  expect_equal(data.table::uniqueN(clusters$pixel_to_unit$unit_id), 2L)

  same_material <- rep("polymer", 4L)
  spatial_joined <- OpenSpecy:::.partition_particle_map(
    map, strategy = "collapse", material = same_material,
    collapse_function = "mean", area_threshold = 1
  )
  expect_equal(data.table::uniqueN(spatial_joined$pixel_to_unit$unit_id), 1L)

  different_material <- ifelse(
    clusters$pixel_to_unit$unit_index == 1L, "polymer-a", "polymer-b"
  )
  spatial_separate <- OpenSpecy:::.partition_particle_map(
    map, strategy = "collapse", material = different_material,
    collapse_function = "mean", area_threshold = 1
  )
  expect_equal(data.table::uniqueN(spatial_separate$pixel_to_unit$unit_id), 2L)
})

test_that("particle partition area and geometric-mean validation are explicit", {
  fixture <- particle_partition_fixture()
  dropped <- OpenSpecy:::.partition_particle_map(
    fixture$map,
    eligible = fixture$eligible,
    strategy = "collapse",
    collapse_function = "mean",
    area_threshold = 5
  )
  expect_null(dropped$analysis_units)
  expect_false(any(dropped$pixel_to_unit$kept))
  expect_true(all(dropped$pixel_to_unit$rejection_reason[fixture$eligible] ==
                    "area"))

  nonpositive <- fixture$map
  nonpositive$spectra[[1L, 1L]] <- 0
  expect_error(
    OpenSpecy:::.partition_particle_map(
      nonpositive,
      eligible = fixture$eligible,
      strategy = "collapse",
      collapse_function = "geometric mean",
      area_threshold = 1
    ),
    "strictly positive"
  )

  custom <- function(x) mean(x) + log(exp(1))
  expect_false(OpenSpecy:::.particle_collapse_function(custom)$geometric)
  expect_no_error({
    custom_result <- OpenSpecy:::.partition_particle_map(
      nonpositive,
      eligible = fixture$eligible,
      strategy = "collapse",
      collapse_function = custom,
      area_threshold = 1
    )
  })
  expect_s3_class(custom_result$analysis_units, "OpenSpecy")
  expect_identical(custom_result$settings$collapse, "custom")
})

test_that("partial and nonspatial public results retain pixel-to-unit joins", {
  wn <- seq(750, 1800, length.out = 40)
  pe <- sin(wn / 120) + 1
  mineral <- cos(wn / 130) + 1
  library <- as_OpenSpecy(
    wn,
    spectra = cbind(pe = pe, mineral = mineral),
    metadata = data.frame(
      sample_name = c("pe", "mineral"),
      material_class = c("poly(ethylene)", "mineral")
    )
  )
  map <- as_OpenSpecy(
    wn,
    spectra = cbind(pe + 0.01, pe + 0.02, mineral + 0.01,
                    rep(0, length(wn))),
    metadata = data.frame(x = c(0, 1, 0, 1), y = c(0, 0, 1, 1))
  )

  for (strategy in c("partial_collapse", "nonspatial_collapse")) {
    result <- automate_particle_analysis(
      map,
      library,
      particle_id_strategy = strategy,
      specs_centers = 2,
      sn_threshold_min = 0.001,
      area_threshold = 1,
      collapse_function = mean,
      outputs = c("details", "summary", "raw", "processed",
                  "particle_image", "correlation"),
      process_args = list(smooth_intens = FALSE, make_rel = TRUE)
    )
    sample <- result$samples[[1L]]
    expect_s3_class(result, "OpenSpecyParticleAnalysis")
    expect_s3_class(sample$particles_rds, "OpenSpecy")
    expect_true("unit_id" %in% names(sample$particles_raw_rds$metadata))
    expect_true("material_class" %in% names(sample$particles_raw_rds$metadata))
    expect_true(any(!is.na(sample$particles_raw_rds$metadata$unit_id)))
    expect_identical(sample$particle_image$type, "heatmap_categorical")
    expect_identical(sample$cor_heatmap$type, "heatmap_categorical")
  }
})
