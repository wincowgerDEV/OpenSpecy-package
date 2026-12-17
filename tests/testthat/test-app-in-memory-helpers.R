.source_in_memory_app_helpers <- function() {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  setwd(app_path)
  on.exit(setwd(old_wd), add = TRUE)
  sys.source(file.path(app_path, "global.R"), envir = env)
  env
}

test_that("the in-memory upload cap is exactly 10 GiB in total", {
  env <- .source_in_memory_app_helpers()
  limit <- 10 * 1024^3

  expect_identical(env$app_upload_limit_bytes(), limit)
  expect_true(env$app_validate_upload_size(data.frame(size = limit))$ok)
  expect_false(env$app_validate_upload_size(data.frame(size = limit + 1))$ok)
  expect_false(env$app_validate_upload_size(
    data.frame(size = c(limit - 1, 2))
  )$ok)
  expect_false(env$app_validate_upload_size(data.frame(size = NA_real_))$ok)
  expect_false(env$app_validate_upload_size(data.frame(size = Inf))$ok)
  expect_false(env$app_validate_upload_size(data.frame(size = -1))$ok)
  expect_false(env$app_validate_upload_size(data.frame(name = "map.h5"))$ok)
  expect_true(env$app_validate_upload_size(NULL)$ok)
})

test_that("compact map signal scores follow source pixels in Top Matches", {
  env <- .source_in_memory_app_helpers()
  map <- read_any(read_extdata("CA_tiny_map.zip"), representation = "Specs")
  basis <- decompress_spec(map, expand = FALSE)
  full <- decompress_spec(map, expand = TRUE)
  score <- function(x) {
    sig_noise(x, step = 10, metric = "run_sig_over_noise", abs = FALSE)
  }
  ids <- colnames(basis$spectra)
  values <- score(basis)
  actual <- env$app_source_signal_values(map, rev(values), rev(ids))
  expect_identical(names(actual), colnames(full$spectra))
  expect_equal(sum(is.finite(actual)), 208L)
  expect_equal(unname(actual), unname(score(full)))
  expect_identical(env$app_source_signal_values(basis, values, ids),
                   stats::setNames(values, ids))
})

test_that("compact Top Matches obeys requested and default Top N", {
  env <- .source_in_memory_app_helpers()
  library_ids <- paste0("lib", seq_len(12))
  object_ids <- c("query-1", "query-2")
  matches <- data.table::rbindlist(lapply(object_ids, function(object_id) {
    data.table::data.table(
      object_id = object_id,
      library_id = library_ids,
      match_val = seq(0.99, 0.44, length.out = length(library_ids))
    )
  }))
  library_metadata <- data.frame(
    sample_name = rev(library_ids),
    material_class = paste0("material-", rev(seq_along(library_ids))),
    spectrum_identity = paste0("identity-", rev(seq_along(library_ids))),
    organization = rep(c("A", "B"), each = 6L)
  )
  spectrum_metadata <- data.frame(
    col_id = rev(object_ids),
    file_name = c("second.csv", "first.csv"),
    x = c(2, 1),
    material_class = "stale-query-class",
    spectrum_identity = "stale-query-identity"
  )
  signal_to_noise <- c("query-1" = 11, "query-2" = 22)

  requested <- env$app_top_matches_export_compact(
    matches, library_metadata, spectrum_metadata, signal_to_noise,
    match_threshold = 0.5, top_n = 3, simple = FALSE
  )
  requested_counts <- requested[, .N, by = col_id]
  expect_true(all(requested_counts$N <= 3L))
  expect_identical(sort(requested_counts$N), c(3L, 3L))
  expect_true(all(requested[col_id == "query-1", file_name] == "first.csv"))
  expect_true(all(requested[col_id == "query-2", file_name] == "second.csv"))
  expect_true(all(requested[col_id == "query-1", signal_to_noise] == 11))
  expect_true(all(requested[col_id == "query-2", signal_to_noise] == 22))
  expect_identical(
    requested[col_id == "query-1" & sample_name == "lib1", material_class],
    "material-1"
  )
  expect_identical(
    requested[col_id == "query-1" & sample_name == "lib1", spectrum_identity],
    "identity-1"
  )
  expect_false(any(grepl("\\.[xy]$", names(requested))))
  expect_false("x" %in% names(requested))

  grouped <- env$app_top_matches_export_compact(
    matches, library_metadata, spectrum_metadata, signal_to_noise,
    match_threshold = 0.5, top_n = 2, top_n_by = "organization",
    simple = FALSE
  )
  grouped_counts <- grouped[, .N, by = .(col_id, `Library Name`)]
  expect_true(all(grouped_counts$N == 2L))
  expect_true(all(grouped[, .N, by = col_id]$N == 4L))

  default <- env$app_top_matches_export_compact(
    matches, library_metadata, spectrum_metadata, signal_to_noise,
    match_threshold = 0.5, simple = FALSE
  )
  default_counts <- default[, .N, by = col_id]
  expect_true(all(default_counts$N <= 1L))
  expect_identical(sort(default_counts$N), c(1L, 1L))

  edge_matches <- data.table::data.table(
    object_id = rep("query-1", 2L),
    library_id = c("lib1", "lib2"),
    match_val = c(0.5, NA_real_)
  )
  edge <- env$app_top_matches_export_compact(
    edge_matches, library_metadata,
    spectrum_metadata[spectrum_metadata$col_id == "query-1", , drop = FALSE],
    signal_to_noise["query-1"], match_threshold = 0.5,
    top_n = 2, simple = FALSE
  )
  expect_true(edge[sample_name == "lib1", good_match_vals])
  expect_identical(edge[sample_name == "lib1", material_class], "material-1")
  expect_false(edge[sample_name == "lib2", good_match_vals])
  expect_identical(edge[sample_name == "lib2", material_class], "unknown")

  simple <- env$app_top_matches_export_compact(
    matches, library_metadata, spectrum_metadata, signal_to_noise,
    match_threshold = 0.5, top_n = 1, simple = TRUE
  )
  expect_identical(names(simple), c(
    "Material Class", "Correlation", "Spectrum Identity", "Library Name",
    "Signal to Noise", "File Name", "Column ID"
  ))
  expect_false(any(grepl(
    "^(X|Y|Area|Perimeter|Rectangular|Feret|Convex|Estimated Volume)",
    names(simple)
  )))
})

test_that("file-backed matching retains only one winner per eligible spectrum", {
  env <- .source_in_memory_app_helpers()
  directory <- tempfile("app-file-match-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE, force = TRUE), add = TRUE)
  utils::unzip(read_extdata("CA_tiny_map.zip"), exdir = directory)
  paths <- list.files(directory, full.names = TRUE)
  paths <- paths[grepl("\\.(dat|hdr)$", paths, ignore.case = TRUE)]
  source <- open_specs(paths, cache_dir = file.path(directory, "cache"))
  eligible <- rep(FALSE, specs_source_count(source))
  eligible[seq_len(11L)] <- TRUE
  library <- decompress_spec(source, index = c(1L, 6L, 11L))
  eager_query <- decompress_spec(source, index = which(eligible))
  prepared <- env$app_prepare_correlation_reference(
    library, eager_query, preserve_axis = TRUE
  )
  progress <- list()

  streamed <- env$app_stream_filespec_best_matches(
    source, eligible = eligible, chunk_size = 3L,
    process = identity,
    identify = function(query) {
      env$app_match_prepared_best(query, prepared, library_block_size = 2L)
    },
    progress = function(...) progress[[length(progress) + 1L]] <<- list(...)
  )
  eager <- OpenSpecy:::.match_spec_blockwise(
    eager_query, library, top_n = 1L, block_size = 20L,
    conform = FALSE, type = "roll"
  )

  expect_equal(streamed, eager, ignore_attr = TRUE, tolerance = 1e-12)
  expect_identical(nrow(streamed), sum(eligible))
  expect_identical(attr(streamed, "chunk_size"), 3L)
  expect_identical(length(progress), 4L)
  expect_identical(progress[[4L]]$completed_spectra, 11L)
  expect_identical(progress[[4L]]$total_spectra, 11L)

  index <- OpenSpecy:::.filespec_index(source)
  values <- OpenSpecy:::.filespec_smoothed_values(
    source, index, which(eligible), bands = NULL, sigma1 = c(1, 1, 1)
  )
  smooth_query <- OpenSpecy:::.filespec_values_to_OpenSpecy(source, values)
  smooth_library <- filter_spec(
    smooth_query, logic = seq_len(ncol(smooth_query$spectra)) %in% c(1L, 6L, 11L)
  )
  smooth_prepared <- env$app_prepare_correlation_reference(
    smooth_library, smooth_query, preserve_axis = TRUE
  )
  smooth_streamed <- env$app_stream_filespec_best_matches(
    source, eligible = eligible, chunk_size = 3L, process = identity,
    identify = function(query) env$app_match_prepared_best(
      query, smooth_prepared, library_block_size = 2L
    ),
    spatial_smooth = TRUE, sigma = c(1, 1, 1)
  )
  smooth_eager <- OpenSpecy:::.match_spec_blockwise(
    smooth_query, smooth_library, top_n = 1L, block_size = 20L,
    conform = FALSE, type = "roll"
  )
  expect_equal(smooth_streamed, smooth_eager, ignore_attr = TRUE,
               tolerance = 1e-12)
})

test_that("Cluster Buster builds processed backgrounds and bounded decisions", {
  env <- .source_in_memory_app_helpers()
  processed <- as_OpenSpecy(
    1000:1003,
    spectra = matrix(
      c(1, 3, 5, 7, 3, 5, 7, 9), nrow = 4,
      dimnames = list(NULL, c("pixel-1", "pixel-2"))
    ),
    metadata = data.frame(col_id = c("pixel-1", "pixel-2"))
  )
  attr(processed, "preserve_uploaded_axis") <- TRUE
  background <- env$app_cluster_buster_background(processed)

  expect_equal(background$spectra[, 1L], rowMeans(processed$spectra))
  expect_identical(colnames(background$spectra), "background")
  expect_identical(background$metadata$organization,
                   "Temporary map background")
  expect_true(attr(background, "preserve_uploaded_axis", exact = TRUE))

  reference <- filter_spec(processed, logic = c(TRUE, FALSE))
  prepared <- env$app_prepare_cluster_buster_reference(
    reference, background, processed, preserve_axis = TRUE
  )
  expect_length(prepared$groups, 2L)
  expect_identical(prepared$library_id, c("pixel-1", "background"))
  expect_error(
    env$app_prepare_cluster_buster_reference(
      background, background, processed, preserve_axis = TRUE
    ),
    "reserves"
  )

  bounded <- env$app_match_bounded_prepared_best(
    processed, prepared, block_size = 1L
  )
  combined <- as_OpenSpecy(
    processed$wavenumber,
    spectra = cbind(reference$spectra, background$spectra),
    metadata = data.frame(col_id = c("pixel-1", "background"))
  )
  eager <- OpenSpecy:::.match_spec_blockwise(
    processed, combined, top_n = 1L, block_size = 20L,
    conform = FALSE, type = "roll"
  )
  expect_equal(bounded, eager, ignore_attr = TRUE, tolerance = 1e-12)

  decisions <- env$app_cluster_buster_decisions(
    data.table::data.table(
      object_id = c("p1", "p2", "p3"),
      library_id = c("background", "library-a", "library-b"),
      match_val = c(0.99, 0.65, 0.95)
    ),
    pixel_ids = c("p1", "p2", "p3", "p4"),
    signal_keep = c(TRUE, TRUE, TRUE, FALSE),
    correlation_enabled = TRUE, minimum = 0.7
  )
  expect_identical(decisions$keep, c(FALSE, FALSE, TRUE, FALSE))
  expect_identical(
    decisions$rejection_reason,
    c("background", "correlation", NA_character_, "signal/noise")
  )
})

test_that("Cluster Buster streams the mean after processing", {
  env <- .source_in_memory_app_helpers()
  directory <- tempfile("app-cluster-background-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE, force = TRUE), add = TRUE)
  utils::unzip(read_extdata("CA_tiny_map.zip"), exdir = directory)
  paths <- list.files(directory, full.names = TRUE)
  paths <- paths[grepl("\\.(dat|hdr)$", paths, ignore.case = TRUE)]
  source <- open_specs(paths, cache_dir = file.path(directory, "cache"))
  eligible <- rep(FALSE, specs_source_count(source))
  eligible[seq_len(7L)] <- TRUE
  process <- function(x) {
    x$spectra <- x$spectra^2
    attr(x, "preserve_uploaded_axis") <- TRUE
    x
  }

  streamed <- env$app_stream_filespec_processed_mean(
    source, eligible, process = process, chunk_size = 3L
  )
  eager <- process(decompress_spec(source, index = which(eligible)))

  expect_equal(streamed$spectra[, 1L], rowMeans(eager$spectra),
               tolerance = 1e-12)
  expect_true(attr(streamed, "preserve_uploaded_axis", exact = TRUE))
})

test_that("file-backed streaming reports processing that needs full memory", {
  env <- .source_in_memory_app_helpers()
  expect_length(env$app_file_stream_processing_issues(list()), 0L)
  expect_identical(
    env$app_file_stream_processing_issues(
      list(
        saturation_decision = TRUE,
        co2_decision = TRUE, co2_automate = TRUE,
        range_decision = TRUE, range_automate = TRUE
      ),
      spatial_smooth = TRUE
    ),
    c("turn off Saturation Correction", "turn off automatic CO2 flattening",
      "turn off automatic range restriction")
  )
})

test_that("raw signal/noise basis applies only the selected intensity conversion", {
  env <- .source_in_memory_app_helpers()
  spectrum <- as_OpenSpecy(
    1000:1003,
    spectra = matrix(c(20, 35, 50, 70), ncol = 1,
                     dimnames = list(NULL, "pixel-1"))
  )
  settings <- list(
    intensity_decision = TRUE, intensity_corr = "transmittance",
    make_rel_decision = TRUE
  )
  adjusted <- env$app_intensity_snr_basis(spectrum, settings)
  expected <- adj_intens(spectrum, type = "transmittance", make_rel = FALSE)
  normalized <- make_rel(expected)

  expect_equal(adjusted$spectra, expected$spectra)
  expect_false(isTRUE(all.equal(adjusted$spectra, normalized$spectra)))
  expect_identical(attr(adjusted, "intensity_unit"), "absorbance")
  expect_true(settings$make_rel_decision)
  expect_false(env$app_snr_processing_settings(settings)$make_rel_decision)
  expect_identical(
    env$app_intensity_snr_basis(
      spectrum, list(intensity_decision = FALSE, intensity_corr = "reflectance")
    ),
    spectrum
  )
})

test_that("single-spectrum Top Matches selection uses exact object IDs", {
  env <- .source_in_memory_app_helpers()
  matches <- data.table::data.table(
    object_id = c("pixel-1", "pixel-2", "pixel-1"),
    library_id = c("a", "b", "c"), match_val = c(0.9, 0.8, 0.7)
  )

  selected <- env$app_matches_for_object(matches, "pixel-1")
  expect_identical(selected$library_id, c("a", "c"))
  expect_identical(selected$object_id, c("pixel-1", "pixel-1"))
  expect_error(env$app_matches_for_object(matches, c("pixel-1", "pixel-2")))
})

test_that("heatmap colors expose identification fields only when enabled", {
  env <- .source_in_memory_app_helpers()

  expect_identical(
    unname(env$app_map_color_choices(FALSE, FALSE, FALSE)),
    "Signal/Noise"
  )
  expect_identical(
    unname(env$app_map_color_choices(FALSE, FALSE, TRUE)),
    c("Signal/Noise", "Particle Unit")
  )
  expect_identical(
    unname(env$app_map_color_choices(TRUE, FALSE, FALSE)),
    c("Material Class", "Match ID", "Match Value", "Signal/Noise")
  )
  expect_identical(
    unname(env$app_map_color_choices(TRUE, TRUE, FALSE)),
    c("Material Class", "Match Value", "Signal/Noise")
  )
  labelled <- env$app_map_color_choices(
    FALSE, FALSE, FALSE, signal_label = "Signal Times Noise"
  )
  expect_identical(unname(labelled), "Signal/Noise")
  expect_identical(names(labelled), "Signal Times Noise")
})

test_that("collapsed units reuse real member-pixel correlations", {
  env <- .source_in_memory_app_helpers()
  matches <- data.table::data.table(
    object_id = rep(c("p1", "p2"), each = 3L),
    library_id = c("a", "b", "c", "a", "b", "c"),
    match_val = c(0.9, 0.8, 0.1, 0.7, 0.6, 0.85)
  )
  attr(matches, env$app_correlation_ranges_attribute) <- data.table::data.table(
    library_id = c("a", "b", "c"), minimum = 800, maximum = 3200
  )
  mapping <- data.table::data.table(
    pixel_id = c("p1", "p2"), unit_id = c("u1", "u1"),
    pixel_index = 1:2, kept = TRUE
  )

  projected <- env$app_aggregate_unit_matches(
    matches, mapping, unit_ids = "u1", library_ids = c("a", "b", "c"),
    top_n = 2L
  )

  expect_identical(projected$object_id, c("u1", "u1"))
  expect_identical(projected$library_id, c("a", "c"))
  expect_equal(projected$match_val, c(0.9, 0.85))
  expect_identical(projected$source_pixel_id, c("p1", "p2"))
  expect_false(any(projected$match_val == mean(c(0.9, 0.7))))
  expect_equal(env$app_match_correlation_range(projected, "a"), c(800, 3200))

  grouped <- env$app_aggregate_unit_matches(
    matches, mapping, unit_ids = "u1", library_ids = c("a", "b", "c"),
    top_n = 1L, library_groups = c("A", "A", "B")
  )
  expect_identical(grouped$library_id, c("a", "c"))

  split_membership <- data.table::data.table(
    pixel_id = c("p1", "p1"), unit_id = c("u1", "u2"),
    pixel_index = 1:2, kept = TRUE
  )
  split_projected <- env$app_aggregate_unit_matches(
    matches[object_id == "p1"], split_membership,
    unit_ids = c("u1", "u2"), library_ids = c("a", "b", "c"), top_n = 2L
  )
  expect_identical(unique(split_projected$object_id), c("u1", "u2"))
  expect_equal(nrow(split_projected), 4L)
})

test_that("shared-range matching crops extended tails and skips disjoint types", {
  env <- .source_in_memory_app_helpers()
  query_axis <- 0:10
  query_signal <- c(100, -80, 60, 1, 4, 2, 5, 3, -70, 90, -100)
  query <- as_OpenSpecy(
    query_axis,
    spectra = matrix(query_signal, ncol = 1L,
                     dimnames = list(NULL, "query")),
    metadata = data.frame(col_id = "query")
  )

  reference_axis <- 0:20
  reference_values <- matrix(
    NA_real_, nrow = length(reference_axis), ncol = 3L,
    dimnames = list(NULL, c("raman-perfect", "raman-other", "nir-only"))
  )
  reference_values[reference_axis %in% 3:7, "raman-perfect"] <-
    query_signal[query_axis %in% 3:7]
  reference_values[reference_axis %in% 3:7, "raman-other"] <-
    c(4, 1, 5, 2, 0)
  reference_values[reference_axis %in% 15:19, "nir-only"] <- 1:5
  reference <- as_OpenSpecy(
    reference_axis, spectra = reference_values,
    metadata = data.frame(
      col_id = colnames(reference_values),
      spectrum_type = c("raman", "raman", "nir"),
      organization = c("A", "A", "B")
    )
  )

  groups <- env$app_correlation_input_groups(
    reference, query, preserve_axis = TRUE
  )
  expect_length(groups, 1L)
  expect_identical(groups[[1L]]$query$wavenumber, 3:7)
  expect_identical(
    groups[[1L]]$query$wavenumber,
    groups[[1L]]$reference$wavenumber
  )
  expect_identical(
    colnames(groups[[1L]]$reference$spectra),
    c("raman-perfect", "raman-other")
  )
  expect_identical(query$wavenumber, query_axis)

  matches <- env$app_match_spec_shared_ranges(
    query, reference, top_n = 2L, batch_size = 1L,
    preserve_axis = TRUE
  )
  expect_identical(matches$library_id,
                   c("raman-perfect", "raman-other"))
  expect_equal(matches$match_val[[1L]], 1, tolerance = 1e-12)
  expect_false("nir-only" %in% matches$library_id)
})

test_that("shared-range matching mean-fills NAs inside a typed envelope", {
  env <- .source_in_memory_app_helpers()
  axis <- 0:10
  query_values <- c(100, -80, 60, 1, 4, 2, 5, 3, -70, 90, -100)
  query <- as_OpenSpecy(
    axis,
    spectra = matrix(query_values, ncol = 1L,
                     dimnames = list(NULL, "query"))
  )
  reference_values <- cbind(
    narrow = c(NA, NA, NA, 1, 4, 2, 5, 3, NA, NA, NA),
    wide = seq_along(axis)
  )
  reference <- as_OpenSpecy(
    axis, spectra = reference_values,
    metadata = data.frame(
      col_id = colnames(reference_values), spectrum_type = "raman",
      organization = c("A", "B")
    )
  )

  groups <- env$app_correlation_input_groups(reference, query)
  expect_length(groups, 1L)
  expect_identical(groups[[1L]]$reference$wavenumber, axis)
  expect_true(all(is.na(groups[[1L]]$reference$spectra[
    c(1:3, 9:11), "narrow"
  ])))

  all_matches <- env$app_match_spec_shared_ranges(
    query, reference, top_n = 2L, batch_size = 1L
  )
  expect_setequal(all_matches$library_id, c("narrow", "wide"))
  expect_lt(all_matches[library_id == "narrow", match_val], 1)

  dense <- env$app_match_spec_shared_ranges(
    query, reference, top_n = 1L, batch_size = 1L
  )
  prepared <- env$app_prepare_correlation_reference(reference, query)
  streamed <- env$app_match_prepared_best(
    query, prepared, library_block_size = 1L
  )
  expect_equal(streamed, dense, ignore_attr = TRUE, tolerance = 1e-12)

  # Legacy Full-library artifacts store spectra as data.table rather than a
  # matrix. The same typed grouping and result must work without NSE column
  # lookup or matrix-style subsetting errors.
  legacy <- reference
  legacy$spectra <- data.table::as.data.table(reference$spectra)
  legacy_groups <- env$app_correlation_input_groups(legacy, query)
  expect_length(legacy_groups, 1L)
  expect_identical(legacy_groups[[1L]]$reference$wavenumber, axis)
  expect_equal(
    env$app_match_spec_shared_ranges(
      query, legacy, top_n = 1L, batch_size = 1L
    ),
    dense, ignore_attr = TRUE, tolerance = 1e-12
  )
})

test_that("shared-range matching filters sparse sources before conformation", {
  env <- .source_in_memory_app_helpers()
  query <- as_OpenSpecy(
    seq(0, 4, by = 0.5),
    spectra = matrix(c(1, 2, 4, 3, 5, 2, 6, 4, 7), ncol = 1L,
                     dimnames = list(NULL, "query"))
  )
  reference_values <- cbind(
    sparse = c(1, NA, 3),
    valid = c(1, 4, 2)
  )
  reference <- as_OpenSpecy(
    c(0, 2, 4), spectra = reference_values,
    metadata = data.frame(
      col_id = colnames(reference_values), spectrum_type = "raman",
      organization = c("A", "B")
    )
  )

  for(preserve_axis in c(TRUE, FALSE)) {
    groups <- env$app_correlation_input_groups(
      reference, query, preserve_axis = preserve_axis
    )
    expect_length(groups, 1L)
    expect_identical(colnames(groups[[1L]]$reference$spectra), "valid")
    matches <- env$app_match_spec_shared_ranges(
      query, reference, top_n = 2L, batch_size = 1L,
      preserve_axis = preserve_axis
    )
    expect_identical(matches$library_id, "valid")
  }
})

test_that("shared-range matching crops reference tails before conformation", {
  env <- .source_in_memory_app_helpers()
  query <- as_OpenSpecy(
    2:4,
    spectra = matrix(c(1, 4, 2), ncol = 1L,
                     dimnames = list(NULL, "query"))
  )
  make_reference <- function(tails) {
    values <- c(tails[1:2], 1, 4, 2, tails[3:4])
    as_OpenSpecy(
      0:6,
      spectra = matrix(values, ncol = 1L,
                       dimnames = list(NULL, "reference")),
      metadata = data.frame(
        col_id = "reference", spectrum_type = "raman",
        organization = "A"
      )
    )
  }
  reference_a <- make_reference(c(1000, -900, 800, -700))
  reference_b <- make_reference(c(-10, 20, -30, 40))

  for(preserve_axis in c(TRUE, FALSE)) {
    aligned_a <- env$app_correlation_input_groups(
      reference_a, query, preserve_axis = preserve_axis
    )[[1L]]
    aligned_b <- env$app_correlation_input_groups(
      reference_b, query, preserve_axis = preserve_axis
    )[[1L]]
    expect_identical(aligned_a$reference$wavenumber, 2:4)
    expect_equal(aligned_a$reference$spectra,
                 aligned_b$reference$spectra, tolerance = 0)

    match_a <- env$app_match_spec_shared_ranges(
      query, reference_a, top_n = 1L, batch_size = 1L,
      preserve_axis = preserve_axis
    )
    match_b <- env$app_match_spec_shared_ranges(
      query, reference_b, top_n = 1L, batch_size = 1L,
      preserve_axis = preserve_axis
    )
    expect_equal(match_a$match_val, match_b$match_val, tolerance = 0)
    expect_equal(match_a$match_val, 1, tolerance = 1e-12)
  }
})

test_that("shared-range matching retains and mean-fills internal missing values", {
  env <- .source_in_memory_app_helpers()
  axis <- 0:8
  query_values <- c(90, -70, 1, 4, Inf, 2, 5, 80, -60)
  reference_values <- c(NA, NA, 1, 4, 5, Inf, 5, NA, NA)
  query <- as_OpenSpecy(
    axis, spectra = matrix(query_values, ncol = 1L,
                           dimnames = list(NULL, "query")),
    metadata = data.frame(col_id = "query")
  )
  reference <- as_OpenSpecy(
    axis, spectra = matrix(reference_values, ncol = 1L,
                           dimnames = list(NULL, "reference")),
    metadata = data.frame(
      col_id = "reference", spectrum_type = "raman",
      organization = "A"
    )
  )

  groups <- env$app_correlation_input_groups(
    reference, query, preserve_axis = TRUE
  )
  expect_length(groups, 1L)
  expect_identical(groups[[1L]]$reference$wavenumber, 2:6)
  expect_true(is.na(groups[[1L]]$query$spectra[3L, 1L]))
  expect_true(is.na(groups[[1L]]$reference$spectra[4L, 1L]))

  expected <- unname(cor_spec(
    groups[[1L]]$query, groups[[1L]]$reference
  )[[1L]])
  pairwise <- stats::cor(
    groups[[1L]]$query$spectra[, 1L],
    groups[[1L]]$reference$spectra[, 1L],
    use = "complete.obs"
  )
  matches <- env$app_match_spec_shared_ranges(
    query, reference, top_n = 1L, batch_size = 1L,
    preserve_axis = TRUE
  )

  expect_equal(matches$match_val[[1L]], expected, tolerance = 1e-12)
  expect_false(isTRUE(all.equal(matches$match_val[[1L]], pairwise,
                                tolerance = 1e-12)))
})

test_that("shared-range matching reranks groups and reports global progress", {
  env <- .source_in_memory_app_helpers()
  axis <- 1:12
  query <- as_OpenSpecy(
    axis,
    spectra = matrix(c(1:5, 0, 0, 6:10), ncol = 1L,
                     dimnames = list(NULL, "query")),
    metadata = data.frame(col_id = "query")
  )
  values <- matrix(
    NA_real_, nrow = length(axis), ncol = 3L,
    dimnames = list(NULL, c("early-a", "late-a", "late-b"))
  )
  values[1:5, "early-a"] <- c(1, 2, 3, 5, 4)
  values[8:12, "late-a"] <- c(10, 6, 9, 7, 8)
  values[8:12, "late-b"] <- 6:10
  reference <- as_OpenSpecy(
    axis, spectra = values,
    metadata = data.frame(
      col_id = colnames(values),
      spectrum_type = c("raman", "nir", "nir"),
      organization = c("A", "A", "B")
    )
  )

  global <- env$app_match_spec_shared_ranges(
    query, reference, top_n = 1L, batch_size = 1L
  )
  expect_identical(global$library_id, "late-b")
  expect_equal(global$match_val, 1, tolerance = 1e-12)

  progress <- list()
  grouped <- env$app_match_spec_shared_ranges(
    query, reference, top_n = 1L, top_n_by = "organization",
    batch_size = 1L,
    progress = function(...) progress[[length(progress) + 1L]] <<- list(...)
  )
  expect_identical(grouped$library_id, c("late-b", "early-a"))
  expect_identical(
    vapply(progress, `[[`, numeric(1), "completed_blocks"), c(1, 2, 3)
  )
  expect_true(all(
    vapply(progress, `[[`, numeric(1), "total_blocks") == 3
  ))
  expect_identical(
    vapply(progress, `[[`, character(1), "group"), c("A", "A", "B")
  )
  expect_identical(
    vapply(progress, `[[`, numeric(1), "completed_groups"), c(1, 2, 3)
  )
  expect_true(all(
    vapply(progress, `[[`, numeric(1), "total_groups") == 3
  ))
})

test_that("shared-range matching rejects references with insufficient overlap", {
  env <- .source_in_memory_app_helpers()
  query <- as_OpenSpecy(
    0:3, spectra = matrix(c(8, 1, 2, 9), ncol = 1L,
                          dimnames = list(NULL, "query"))
  )
  reference_values <- matrix(
    c(NA, 1, 2, NA, NA, NA, NA, 3), nrow = 4L,
    dimnames = list(NULL, c("two-points", "one-point"))
  )
  reference <- as_OpenSpecy(
    0:3, spectra = reference_values,
    metadata = data.frame(
      col_id = colnames(reference_values),
      spectrum_type = c("raman", "ftir"),
      organization = c("A", "B")
    )
  )

  expect_error(
    env$app_match_spec_shared_ranges(
      query, reference, top_n = 1L, batch_size = 1L,
      preserve_axis = TRUE
    ),
    "three|overlap"
  )
  expect_error(
    env$app_prepare_correlation_reference(
      reference, query, preserve_axis = TRUE
    ),
    "three|overlap"
  )
})

test_that("prepared shared-range matching accepts query supersets", {
  env <- .source_in_memory_app_helpers()
  query_axis <- 0:10
  query_values <- cbind(
    first = c(100, -80, 60, 1, 4, 2, 5, 3, -70, 90, -100),
    second = c(-100, 80, -60, 5, 2, 4, 1, 3, 70, -90, 100)
  )
  query_values[query_axis == 5, "first"] <- Inf
  query <- as_OpenSpecy(
    query_axis, spectra = query_values,
    metadata = data.frame(col_id = colnames(query_values))
  )

  reference_axis <- 0:20
  reference_values <- matrix(
    NA_real_, nrow = length(reference_axis), ncol = 3L,
    dimnames = list(NULL, c("first-ref", "second-ref", "nir-only"))
  )
  reference_values[reference_axis %in% 3:7, "first-ref"] <-
    c(1, 4, 2, 5, 3)
  reference_values[reference_axis %in% 3:7, "second-ref"] <-
    query_values[query_axis %in% 3:7, "second"]
  reference_values[reference_axis %in% 15:19, "nir-only"] <- 1:5
  reference <- as_OpenSpecy(
    reference_axis, spectra = reference_values,
    metadata = data.frame(
      col_id = colnames(reference_values),
      spectrum_type = c("raman", "raman", "nir"),
      organization = c("A", "A", "B")
    )
  )

  dense <- env$app_match_spec_shared_ranges(
    query, reference, top_n = 1L, batch_size = 1L,
    preserve_axis = TRUE
  )
  prepared <- env$app_prepare_correlation_reference(
    reference, query, preserve_axis = TRUE
  )
  streamed <- env$app_match_prepared_best(
    query, prepared, library_block_size = 1L
  )

  data.table::setorder(dense, object_id, library_id)
  data.table::setorder(streamed, object_id, library_id)
  expect_equal(streamed, dense, ignore_attr = TRUE, tolerance = 1e-12)
  expect_identical(dense$library_id, c("first-ref", "second-ref"))
  expect_true(all(is.finite(dense$match_val)))
  expect_lt(dense$match_val[[1L]], 1)
  expect_equal(dense$match_val[[2L]], 1, tolerance = 1e-12)
  expect_identical(query$wavenumber, query_axis)
})

test_that("Cluster Buster scores one full-range background beside cropped references", {
  env <- .source_in_memory_app_helpers()
  axis <- 0:10
  processed <- as_OpenSpecy(
    axis,
    spectra = cbind(
      pixel_1 = c(9, -8, 7, 1, 4, 2, 5, 3, -7, 8, -9),
      pixel_2 = c(-9, 8, -7, 5, 2, 4, 1, 3, 7, -8, 9)
    ),
    metadata = data.frame(col_id = c("pixel_1", "pixel_2"))
  )
  background <- env$app_cluster_buster_background(processed)
  reference_values <- matrix(
    NA_real_, nrow = 21L, ncol = 2L,
    dimnames = list(NULL, c("raman-ref", "nir-only"))
  )
  reference_values[4:8, "raman-ref"] <- c(1, 4, 2, 5, 3)
  reference_values[16:20, "nir-only"] <- 1:5
  reference <- as_OpenSpecy(
    0:20, spectra = reference_values,
    metadata = data.frame(
      col_id = colnames(reference_values),
      spectrum_type = c("raman", "nir"), organization = c("A", "B")
    )
  )
  prepared <- env$app_prepare_cluster_buster_reference(
    reference, background, processed, preserve_axis = FALSE
  )

  expect_length(prepared$groups, 2L)
  expect_setequal(
    lapply(prepared$groups, `[[`, "wavenumber"),
    list(3:7, axis)
  )
  expect_identical(
    sum(vapply(prepared$groups, function(group) {
      "background" %in% group$library_id
    }, logical(1))),
    1L
  )
  expect_false(any(vapply(prepared$groups, function(group) {
    "nir-only" %in% group$library_id
  }, logical(1))))

  typed_group <- prepared$groups[[which(vapply(
    prepared$groups, function(group) "raman-ref" %in% group$library_id,
    logical(1)
  ))]]
  cluster_typed <- env$app_match_prepared_group_best(
    processed, typed_group, library_block_size = 1L
  )
  ordinary_typed <- env$app_match_bounded_best(
    processed, reference, block_size = 1L
  )
  expect_equal(cluster_typed, ordinary_typed, ignore_attr = TRUE,
               tolerance = 1e-12)

  matches <- env$app_match_bounded_prepared_best(
    processed, prepared, block_size = 1L
  )
  expect_identical(matches$object_id, colnames(processed$spectra))
})

test_that("rejected-spectrum placeholders retain the uploaded axis", {
  env <- .source_in_memory_app_helpers()
  query <- as_OpenSpecy(
    c(2, 5, 8), spectra = cbind(query = c(2, 5, 8)),
    metadata = data.frame(label = "query")
  )

  rejected <- env$app_rejected_spectrum(query$wavenumber)
  expect_identical(rejected$wavenumber, query$wavenumber)
  expect_true(all(rejected$spectra == 0))
})

test_that("identification block progress reports counts and percentages", {
  env <- .source_in_memory_app_helpers()
  initial <- env$app_identification_block_progress(
    query_count = 2501L, library_count = 12345L, block_size = 1000L
  )
  middle <- env$app_identification_block_progress(
    query_count = 2501L, library_count = 12345L, block_size = 1000L,
    completed_blocks = 1L, total_blocks = 3L
  )
  final <- env$app_identification_block_progress(
    query_count = 2501L, library_count = 12345L, block_size = 1000L,
    completed_blocks = 3L, total_blocks = 3L
  )

  expect_identical(initial$block_percent, 0L)
  expect_match(initial$message, "0% of blocks complete", fixed = TRUE)
  expect_match(initial$detail, "Completed 0 of 3 blocks", fixed = TRUE)
  expect_match(initial$detail, "2,501 spectra", fixed = TRUE)
  expect_match(initial$detail, "12,345 references", fixed = TRUE)
  expect_identical(middle$block_percent, 33L)
  expect_equal(middle$progress, 80)
  expect_identical(final$block_percent, 100L)
  expect_equal(final$progress, 88)
  expect_true(initial$progress < middle$progress)
  expect_true(middle$progress < final$progress)
})

test_that("heatmaps omit inline legends and build bounded modal legends", {
  env <- .source_in_memory_app_helpers()
  layout <- env$app_heatmap_legend_layout("Material Class")
  model <- env$app_heatmap_legend_model(list(
    type = "heatmap_categorical", legend_title = "Material Class",
    levels = c("PE", "PP"), palette = c(PE = "#112233", PP = "#445566")
  ))

  expect_null(layout$colorbar)
  expect_lte(layout$margin$t, 20)
  expect_true(model$categorical)
  expect_false(model$too_many)
  expect_identical(model$levels, c("PE", "PP"))

  continuous <- env$app_heatmap_legend_model(list(
    type = "heatmap", legend_title = "Match Value",
    z = matrix(c(0.12345, 0.98765), nrow = 1L)
  ))
  expect_length(continuous$ticks, 5L)
  expect_equal(continuous$ticks[c(1L, 5L)], c(0.12345, 0.98765))
  legend_html <- as.character(env$app_heatmap_legend_content(continuous))
  expect_match(legend_html, "0.123", fixed = TRUE)
  expect_match(legend_html, "0.988", fixed = TRUE)

  crowded <- env$app_heatmap_legend_model(list(
    type = "heatmap_categorical", legend_title = "Particle Unit",
    levels = as.character(seq_len(31L))
  ))
  expect_true(crowded$too_many)
  expect_match(as.character(env$app_heatmap_legend_content(crowded)),
               "More than 30 categories", fixed = TRUE)
})

test_that("source coordinate projection prefers H5 and ENVI calibration", {
  env <- .source_in_memory_app_helpers()
  metadata <- data.frame(x = c(0, 1), y = c(0, 1),
                         stage_x_nm = c(100, 125), stage_y_nm = c(500, 450))
  projected <- env$app_project_source_coordinates(list(), metadata, 9, "um")
  expect_identical(projected$unit, "nm")
  expect_equal(projected$metadata$x, c(100, 125))
  expect_equal(projected$metadata$grid_x, c(0, 1))

  source <- list()
  attr(source, "spatial_calibration") <- list(
    x_origin = 10, y_origin = 20, x_step = 2, y_step = -3,
    unit = "um", source = "map info"
  )
  projected <- env$app_project_source_coordinates(
    source, data.frame(x = c(0, 1), y = c(0, 1)), 9, "pixel"
  )
  expect_equal(projected$metadata$x, c(10, 12))
  expect_equal(projected$metadata$y, c(20, 17))
  expect_identical(projected$unit, "um")
})

test_that("map coordinates do not change default particle size units", {
  env <- .source_in_memory_app_helpers()
  stage <- list(x_origin = 10, y_origin = 20, x_step = 25000,
                y_step = -25000, unit = "nm")
  md <- data.frame(x = 2, y = 1, first_x = 1, first_y = 0, area = 4, perimeter = 8)
  converted <- env$app_particle_metadata_units(md, coordinate_calibration = stage)
  expect_equal(converted$x_nm, 50010)
  expect_equal(converted$y_nm, -24980)
  expect_equal(converted$area_pixel2, 4)
  expect_equal(converted$perimeter_pixel, 8)
  expect_equal(converted$volume_pixel3, 8)
  simple <- env$app_selection_metadata_display(
    md, simple = TRUE, particle = TRUE, coordinate_calibration = stage
  )
  expect_equal(simple[["Area (pixel^2)"]], 4)
  expect_equal(simple[["First X (nm)"]], 25010)
  expect_equal(simple$X, 50010)
})

test_that("material axes include every label with space for wrapped names", {
  env <- .source_in_memory_app_helpers()
  classes <- paste("Polymer material with long name", seq_len(35))
  names <- c(classes, "All Materials")
  height <- env$app_summary_height(classes)
  expect_gt(height, length(names) * 30)
  expect_equal(env$app_summary_height(c("PE", "PP")), 320)
  area <- data.frame(material = names, area = seq_along(names))
  plots <- list(env$app_material_summary_plotly(classes),
                env$app_material_area_plotly(area, "pixel", NULL))
  for(plot in plots) {
    axis <- plotly::plotly_build(plot)$x$layout$yaxis
    expect_identical(axis$title$text, "Material Class")
    expect_identical(axis$tickmode, "array")
    expect_equal(as.numeric(axis$tickvals), 0:35)
    expect_setequal(gsub("<br>", " ", axis$ticktext), names)
  }
})

test_that("User Metadata settings restore atomically and reset omissions", {
  env <- .source_in_memory_app_helpers()
  defaults <- stats::setNames(
    lapply(env$app_user_metadata_input_ids, function(id) {
      if(id %in% env$app_logical_setting_ids) FALSE else
        if(id %in% env$app_numeric_setting_ids) 1 else "default"
    }), env$app_user_metadata_input_ids
  )
  defaults$lib_org <- character()
  defaults[c("xy_crop_x_min", "xy_crop_x_max",
             "xy_crop_y_min", "xy_crop_y_max")] <- rep(list(NA_real_), 4L)
  settings <- defaults
  settings$threshold_decision <- TRUE
  settings$MinSNR <- 4.567
  settings$lib_org <- c("polymer", "fiber")
  ratios <- data.frame(
    id = 1L, name = "Carbonyl", column = "ratio_carbonyl_area",
    type = "area", numerator_min = 1650, numerator_max = 1850,
    denominator_min = 1420, denominator_max = 1500
  )
  ranges <- data.frame(
    id = 1:2, minimum = c(800, 2420), maximum = c(2200, 3200)
  )
  snapshot <- env$app_user_metadata_snapshot(
    settings, ratios, "now", "1.0.0", "session", ranges = ranges
  )
  csv_row <- data.frame(snapshot, check.names = FALSE)
  csv_row$pixel_unit <- NULL
  csv_row$future_setting <- "ignored"
  old <- csv_row
  old$pixel_unit <- "nm"
  old$pixel_size <- 25000
  restored <- env$app_user_metadata_import(old, defaults)$settings
  expect_equal(restored$pixel_size, 1)
  expect_identical(restored$pixel_unit, defaults$pixel_unit)
  old$collapse_decision <- TRUE
  restored <- env$app_user_metadata_import(old, defaults)$settings
  expect_equal(restored$pixel_size, 25000)
  expect_identical(restored$pixel_unit, "nm")
  parsed <- env$app_user_metadata_import(csv_row, defaults)
  for (metric in c("log_tot_sig", "tot_sig")) {
    saved <- csv_row
    saved$signal_selection <- metric
    restored <- env$app_user_metadata_import(saved, defaults)$settings
    expect_identical(restored$signal_selection, "tot_sig")
    expect_equal(restored$MinSNR, 4.567)
    expect_identical(env$app_signal_metric_label(restored$signal_selection),
                     "Total Signal")
    values <- matrix(c(755, 4225, 1000, 933, 3440, 500), nrow = 3)
    x <- as_OpenSpecy(1:3, spectra = values)
    sums <- sig_noise(x, metric = restored$signal_selection, abs = FALSE)
    expect_equal(unname(sums), colSums(values))
    report <- env$app_threshold_quality_report(
      "pixel", snr_value = sums[[1]], snr_threshold = restored$MinSNR,
      signal_metric = restored$signal_selection
    )
    expect_identical(report$metric, "total_signal")
  }

  expect_true(parsed$settings$threshold_decision)
  expect_equal(parsed$settings$MinSNR, 4.567)
  expect_identical(parsed$settings$lib_org, c("polymer", "fiber"))
  expect_identical(parsed$settings$pixel_unit, defaults$pixel_unit)
  expect_true(all(is.na(unlist(parsed$settings[c(
    "xy_crop_x_min", "xy_crop_x_max", "xy_crop_y_min", "xy_crop_y_max"
  )]))))
  expect_equal(parsed$ratios$name, "Carbonyl")
  expect_equal(parsed$ranges[, c("minimum", "maximum")],
               ranges[, c("minimum", "maximum")])
  expect_identical(parsed$unknown, "future_setting")

  invalid <- csv_row
  invalid$MinSNR <- "not numeric"
  expect_error(env$app_user_metadata_import(invalid, defaults), "MinSNR")
})

test_that("H5 grids ignore red-frame companion images", {
  skip_if_not_installed("hdf5r")
  skip_if_not_installed("png")
  env <- .source_in_memory_app_helpers()
  file <- tempfile(fileext = ".h5")
  image <- sub("h5$", "png", file)
  on.exit(unlink(c(file, image)), add = TRUE)
  h5 <- hdf5r::H5File$new(file, mode = "w")
  info <- h5$create_group("FileInfo")
  info[["MetaData"]] <- as.integer(charToRaw(paste0(
    '<VAR TYPE="System.Double" NAME="m_StartFrequency">100</VAR>',
    '<VAR TYPE="System.Double" NAME="m_EndFrequency">300</VAR>'
  )))
  region <- h5$create_group("Regions")$create_group("Region1")
  region[["Dataset"]] <- array(as.numeric(seq_len(12)), c(3, 2, 2))
  region[["-StagePosXYZ"]] <- c(2, 2, 0, 18, 18, 0)
  h5$close_all()
  frame <- array(0, c(8, 8, 3))
  frame[c(2, 7), 2:7, 1] <- frame[2:7, c(2, 7), 1] <- 1
  png::writePNG(frame, image)
  map <- env$app_read_uploaded_members(c(file, image))
  expect_null(env$app_registered_visual(map))
  expect_null(visual_image(map))
})

test_that("particle plotly places the alpha image above the heatmap boundary", {
  env <- .source_in_memory_app_helpers()
  data <- list(
    type = "heatmap_categorical", x = 0:1, y = 0:1,
    z = matrix(c(1, 2, 2, 1), nrow = 2), levels = c("PE", "PP"),
    palette = c(PE = "#112233", PP = "#445566"),
    visual_image = array(0.5, dim = c(2, 2, 3)), overlay_opacity = 0.35
  )
  built <- suppressWarnings(plotly::plotly_build(env$app_particle_plotly(
    data, select = list(x = 1, y = 0)
  )))
  expect_identical(built$x$data[[1L]]$type, "heatmap")
  expect_true(is.null(built$x$data[[1L]]$opacity) ||
                identical(built$x$data[[1L]]$opacity, 1))
  expect_identical(built$x$data[[2L]]$name, "Rejected")
  expect_length(built$x$data, 3L)
  expect_identical(built$x$data[[3L]]$name, "XY crop box selector")
  expect_length(unlist(built$x$data[[3L]]$x), 4L)
  expect_identical(built$x$layout$dragmode, "select")
  overlay <- built$x$layout$images[[1L]]
  expect_match(overlay$source, "^data:image/png;base64,")
  expect_equal(overlay$opacity, 0.35)
  expect_equal(overlay$x, -0.5)
  expect_equal(overlay$y, 1.5)
  expect_equal(overlay$sizex, 2)
  expect_equal(overlay$sizey, 2)
  expect_identical(overlay$layer, "above")
  expect_length(built$x$layout$shapes, 3L)
  selection <- built$x$layout$shapes[[1L]]
  expect_identical(selection$type, "circle")
  expect_identical(selection$layer, "above")
  expect_identical(selection$fillcolor, "rgba(0,0,0,0)")
  expect_identical(selection$line$color, "#FF2D2D")
  expect_equal(c(selection$x0, selection$x1), c(0.6, 1.4))
  expect_equal(c(selection$y0, selection$y1), c(-0.4, 0.4))
  expect_identical(built$x$layout$shapes[[2L]]$type, "line")
  expect_identical(built$x$layout$shapes[[3L]]$type, "line")
  expect_identical(built$x$layout$shapes[[2L]]$line$color, "#FF2D2D")
})

test_that("threshold-rejected heatmap pixels are black and gaps stay empty", {
  env <- .source_in_memory_app_helpers()
  metadata <- data.frame(x = c(0, 1, 0), y = c(0, 0, 1))
  data <- env$app_ordinary_heatmap_data(
    metadata = metadata,
    values = c(0.2, 0.4, 0.6),
    categorical = FALSE,
    legend_title = "Match Value",
    rejected = c(FALSE, TRUE, FALSE),
    rejection_reason = c(NA, "below correlation threshold", NA)
  )

  expect_equal(sum(!is.na(data$z)), 3L)
  expect_equal(sum(!is.na(data$rejected)), 1L)

  widget <- env$app_particle_plotly(data)
  expect_contains(widget$x$shinyEvents, "plotly_click")
  expect_contains(widget$x$shinyEvents, "plotly_brushed")
  built <- suppressWarnings(plotly::plotly_build(widget))
  rejected_trace <- built$x$data[[2L]]
  expect_identical(rejected_trace$type, "heatmap")
  expect_identical(rejected_trace$name, "Rejected")
  expect_false(isTRUE(rejected_trace$showscale))
  expect_true(all(vapply(
    rejected_trace$colorscale, `[[`, character(1), 2L
  ) == "#000000"))
  expect_equal(sum(is.finite(unlist(rejected_trace$z))), 1L)
  expect_equal(sum(is.finite(unlist(built$x$data[[1L]]$z))), 3L)
  expect_false(isTRUE(built$x$data[[1L]]$showscale))
  expect_null(built$x$layout$title)
})

test_that("a fully rejected continuous heatmap builds without a domain error", {
  env <- .source_in_memory_app_helpers()
  metadata <- data.frame(x = c(0, 1, 0), y = c(0, 0, 1))
  data <- env$app_ordinary_heatmap_data(
    metadata = metadata,
    values = rep(NA_real_, 3),
    categorical = FALSE,
    legend_title = "Match Value",
    rejected = c(TRUE, TRUE, TRUE),
    rejection_reason = rep("below correlation threshold", 3)
  )
  expect_true(all(is.na(data$z)))

  widget <- env$app_particle_plotly(data)
  built <- expect_no_error(suppressWarnings(plotly::plotly_build(widget)))
  primary_trace <- built$x$data[[1L]]
  expect_true(is.finite(primary_trace$zmin))
  expect_true(is.finite(primary_trace$zmax))
  expect_lt(primary_trace$zmin, primary_trace$zmax)
})

test_that("mean_up conform preserves the uploaded axis only when appropriate", {
  env <- .source_in_memory_app_helpers()
  wavenumber <- seq(400, 4000, by = 2)
  spectra <- matrix(1, nrow = length(wavenumber), ncol = 1,
                    dimnames = list(NULL, "a"))
  uploaded <- as_OpenSpecy(wavenumber, spectra = spectra)

  # Not "mean_up": always resample regardless of the requested resolution.
  expect_false(env$app_conform_preserve_axis(uploaded, TRUE, "interp", 1))
  expect_false(env$app_conform_preserve_axis(uploaded, TRUE, "roll", 8))

  # Conform Wavenumbers turned off entirely: nothing touches the uploaded
  # axis either way, so mean_up always preserves it.
  expect_true(env$app_conform_preserve_axis(uploaded, FALSE, "mean_up", 1))

  # mean_up, conform on: a finer requested resolution (smaller cm^-1 step)
  # than the upload's native ~2 cm^-1 spacing resamples the upload up.
  expect_false(env$app_conform_preserve_axis(uploaded, TRUE, "mean_up", 1))

  # A coarser (or equal) requested resolution preserves the native axis and
  # defers to conforming the library instead.
  expect_true(env$app_conform_preserve_axis(uploaded, TRUE, "mean_up", 4))
  expect_true(env$app_conform_preserve_axis(uploaded, TRUE, "mean_up", 2))
})

test_that("threshold rejection masks are vector-safe at their boundaries", {
  env <- .source_in_memory_app_helpers()
  values <- c(NA_real_, 0.49, 0.5, 0.75, 1)

  expect_identical(
    env$app_threshold_rejection_mask(values, TRUE, minimum = 0.5),
    c(TRUE, TRUE, FALSE, FALSE, FALSE)
  )
  expect_identical(
    env$app_threshold_rejection_mask(values, TRUE, minimum = 0.5, maximum = 1),
    c(TRUE, TRUE, TRUE, FALSE, TRUE)
  )
  expect_identical(
    env$app_threshold_rejection_mask(values, FALSE, minimum = 0.5),
    rep(FALSE, length(values))
  )
})

test_that("histograms draw threshold lines only for finite values", {
  env <- .source_in_memory_app_helpers()
  histogram <- list(
    type = "histogram", values = c(1, 2, 3), xlab = "Signal/noise",
    thresholds = c(-Inf, 2, Inf, NA_real_)
  )

  built <- plotly::plotly_build(env$app_particle_plotly(histogram))
  expect_length(built$x$layout$shapes, 1L)
  expect_identical(built$x$layout$shapes[[1L]]$x0, 2)
  expect_identical(built$x$layout$shapes[[1L]]$x1, 2)
})

test_that("histogram axis stays at the data range and clamps out-of-range thresholds", {
  env <- .source_in_memory_app_helpers()
  histogram <- list(
    type = "histogram", values = c(1, 2, 3), xlab = "Signal/noise",
    thresholds = c(-5, 10)
  )

  built <- plotly::plotly_build(env$app_particle_plotly(histogram))
  expect_identical(built$x$layout$xaxis$range, c(1, 3))
  expect_length(built$x$layout$shapes, 2L)
  shape_x0 <- vapply(built$x$layout$shapes, `[[`, numeric(1), "x0")
  expect_setequal(shape_x0, c(1, 3))

  ggplot <- env$app_histogram_ggplot(c(1, 2, 3), thresholds = c(-5, 10),
                                      xlab = "Signal/noise")
  built_range <- ggplot2::ggplot_build(ggplot)$layout$panel_params[[1L]]$x.range
  expect_equal(built_range, c(1, 3))
  vline_x <- vapply(ggplot$layers, function(layer) {
    if (inherits(layer$geom, "GeomVline")) layer$data$xintercept else NA_real_
  }, numeric(1))
  vline_x <- vline_x[!is.na(vline_x)]
  expect_setequal(vline_x, c(1, 3))
})

test_that("app spectrum plot explains a selected logistic class", {
  env <- .source_in_memory_app_helpers()
  model <- list(
    model_type = "logistic_regression",
    coefficients = data.table::data.table(
      dimensions_used = 1:3, dimension_units = c(-1, 0, 2),
      variable = 1L, name = "raman_polyethylene",
      names = c(500, 1000, 1500)
    )
  )
  spectrum <- as_OpenSpecy(
    c(500, 1000, 1500), spectra = data.frame(sample = c(0, 1, 0))
  )
  plot <- env$app_spectrum_plot(
    spectrum, model = model, model_class = "raman_polyethylene"
  )
  built <- plotly::plotly_build(plot)
  types <- vapply(built$x$data, function(trace) trace$type, character(1))
  expect_true("heatmap" %in% types)
  heat <- built$x$data[[which(types == "heatmap")[[1L]]]]
  expect_equal(heat$zmin, -2)
  expect_equal(heat$zmax, 2)
  expect_identical(built$x$layout$legend$orientation, "h")
  expect_gt(built$x$layout$legend$y, 1)
  expect_gt(heat$colorbar$x, 1)
  expect_identical(heat$colorbar$xanchor, "left")
  expect_equal(heat$colorbar$y, 0.5)
  expect_gte(built$x$layout$margin$r, 100)
  expect_match(
    heat$hovertemplate, "<extra>polyethylene</extra>", fixed = TRUE
  )
  expect_false(grepl("raman_polyethylene", heat$hovertemplate, fixed = TRUE))
})

test_that("identification plot inputs use the selected correlation range", {
  env <- .source_in_memory_app_helpers()
  active <- as_OpenSpecy(
    0:10,
    spectra = matrix(
      c(9, -8, 7, 1, 4, 2, 5, 3, -7, 8, -9), ncol = 1L,
      dimnames = list(NULL, "query")
    )
  )
  raw <- as_OpenSpecy(
    0:10,
    spectra = matrix(seq_len(11), ncol = 1L,
                     dimnames = list(NULL, "query"))
  )
  values <- matrix(
    NA_real_, nrow = 21L, ncol = 3L,
    dimnames = list(NULL, c("selected", "raman-sibling", "nir-only"))
  )
  values[4:8, "selected"] <- c(1, 4, 2, 5, 3)
  values[3:9, "raman-sibling"] <- c(2, 3, 1, 5, 4, 7, 6)
  values[16:20, "nir-only"] <- 1:5
  library <- as_OpenSpecy(
    0:20, spectra = values,
    metadata = data.frame(
      col_id = colnames(values),
      spectrum_type = c("raman", "raman", "nir"),
      organization = c("A", "A", "B")
    )
  )
  selected <- filter_spec(
    library, logic = colnames(library$spectra) == "selected"
  )
  peaks <- data.frame(
    index = c(2L, 5L, 10L), wavenumber = c(1, 4, 9),
    intensity = c(1, 4, 8), rank = 1:3,
    label = c("1", "4", "9")
  )
  matches <- env$app_match_spec_shared_ranges(
    active, library, top_n = 1L, batch_size = 1L
  )
  recorded_interval <- env$app_match_correlation_interval(
    matches, "selected"
  )
  expect_equal(recorded_interval$range, c(2, 8))

  inputs <- env$app_identification_plot_inputs(
    active, raw, selected, library, peaks, preserve_axis = TRUE,
    correlation_range = recorded_interval
  )
  expect_equal(inputs$correlation_range, c(2, 8))
  expect_identical(inputs$active$wavenumber, 2:8)
  expect_identical(inputs$reference$wavenumber, 2:8)
  expect_identical(inputs$raw$wavenumber, 2:8)
  expect_identical(inputs$peaks$wavenumber, 4)
  expect_identical(active$wavenumber, 0:10)
  expect_identical(raw$wavenumber, 0:10)

  sparse_values <- matrix(
    NA_real_, nrow = 11L, ncol = 2L,
    dimnames = list(NULL, c("selected", "sparse-edge"))
  )
  sparse_values[4:8, "selected"] <- c(1, 4, 2, 5, 3)
  sparse_values[10:11, "sparse-edge"] <- c(8, 9)
  sparse_library <- as_OpenSpecy(
    0:10, spectra = sparse_values,
    metadata = data.frame(
      col_id = colnames(sparse_values), spectrum_type = "raman",
      organization = c("A", "B")
    )
  )
  sparse_selected <- filter_spec(
    sparse_library,
    logic = colnames(sparse_library$spectra) == "selected"
  )
  sparse_matches <- env$app_match_spec_shared_ranges(
    active, sparse_library, top_n = 1L, batch_size = 1L
  )
  sparse_interval <- env$app_match_correlation_interval(
    sparse_matches, "selected"
  )
  expect_equal(sparse_interval$range, c(3, 7))
  expect_equal(
    env$app_identification_plot_inputs(
      active, raw, sparse_selected, sparse_library,
      correlation_range = sparse_interval
    )$correlation_range,
    c(3, 7)
  )
  # The slower fallback must reconstruct the same scoring range rather than
  # use the sparse sibling's wider typed envelope.
  expect_equal(
    env$app_identification_plot_inputs(
      active, raw, sparse_selected, sparse_library
    )$correlation_range,
    c(3, 7)
  )

  unchanged <- env$app_identification_plot_inputs(
    active, raw, reference = NULL, peaks = peaks
  )
  expect_identical(unchanged$active$wavenumber, 0:10)
  expect_identical(unchanged$raw$wavenumber, 0:10)
  expect_null(unchanged$correlation_range)
})

test_that("recorded plot intervals replay differing-grid conformation", {
  env <- .source_in_memory_app_helpers()
  query_axis <- seq(0.2, 9.8, by = 0.8)
  reference_axis <- seq(0, 10, by = 0.3)
  query <- as_OpenSpecy(
    query_axis,
    spectra = matrix(
      sin(query_axis), ncol = 1L, dimnames = list(NULL, "query")
    )
  )
  values <- matrix(
    NA_real_, nrow = length(reference_axis), ncol = 2L,
    dimnames = list(NULL, c("selected", "sparse-edge"))
  )
  selected_rows <- reference_axis >= 2.4 & reference_axis <= 7.8
  values[selected_rows, "selected"] <- sin(reference_axis[selected_rows])
  values[c(1L, nrow(values)), "sparse-edge"] <- c(-1, 1)
  library <- as_OpenSpecy(
    reference_axis, spectra = values,
    metadata = data.frame(
      col_id = colnames(values), spectrum_type = "raman",
      organization = c("A", "B")
    )
  )
  selected <- filter_spec(
    library, logic = colnames(library$spectra) == "selected"
  )

  scoring_group <- env$app_correlation_input_groups(
    library, query, preserve_axis = TRUE
  )[[1L]]
  expected_reference <- filter_spec(
    scoring_group$reference,
    logic = colnames(scoring_group$reference$spectra) == "selected"
  )
  matches <- env$app_match_spec_shared_ranges(
    query, library, top_n = 1L, batch_size = 1L,
    preserve_axis = TRUE
  )
  interval <- env$app_match_correlation_interval(matches, "selected")
  plotted <- env$app_identification_plot_inputs(
    query, reference = selected, library = library,
    preserve_axis = TRUE, correlation_range = interval
  )

  expect_equal(interval$range, range(scoring_group$query$wavenumber))
  expect_identical(plotted$active$wavenumber,
                   scoring_group$query$wavenumber)
  expect_identical(plotted$reference$wavenumber,
                   expected_reference$wavenumber)
  expect_equal(plotted$reference$spectra,
               expected_reference$spectra, tolerance = 0)
})

test_that("plot peaks are ranked and scaled on the final displayed range", {
  env <- .source_in_memory_app_helpers()
  spectrum <- as_OpenSpecy(
    0:8,
    spectra = matrix(
      c(0, 10, 0, 0, 2, 0, 0, 5, 0), ncol = 1L,
      dimnames = list(NULL, "query")
    )
  )
  full_peak <- env$app_plot_peak_positions(
    spectrum, top_n = 1L, make_relative = TRUE
  )
  cropped <- env$app_subset_wavenumbers(spectrum, 4:6)
  cropped_peak <- env$app_plot_peak_positions(
    cropped, top_n = 1L, make_relative = TRUE
  )

  expect_equal(full_peak$wavenumber, 1)
  expect_equal(cropped_peak$wavenumber, 4)
  expect_equal(cropped_peak$intensity, 1)
  normalized <- make_rel(cropped, na.rm = TRUE)
  expect_equal(
    unname(cropped_peak$intensity),
    unname(normalized$spectra[cropped_peak$index, 1L])
  )
})

test_that("model explanations follow the selected spectrum and Top Matches row", {
  env <- .source_in_memory_app_helpers()
  model_for <- function(classes, weights, type = "logistic_regression") {
    list(
      model_type = type,
      coefficients = data.table::rbindlist(lapply(seq_along(classes), function(i) {
        data.table::data.table(
          dimensions_used = 1:3,
          dimension_units = weights[[i]],
          variable = i,
          name = classes[[i]],
          names = c(800, 900, 1000)
        )
      }))
    )
  }
  ftir <- model_for(
    c("ftir_first", "ftir_second"),
    list(c(-2, 0, 1), c(1, 0, -3))
  )
  raman <- model_for("raman_first", list(c(0.5, 1, -0.5)))
  models <- structure(
    list(ftir = ftir, raman = raman),
    class = c("openspecy_typed_models", "list")
  )
  predictions <- data.table::data.table(
    spectrum_index = c(1L, 2L, 1L),
    prediction_rank = c(1L, 1L, 2L),
    material_class = c("ftir_first", "raman_first", "ftir_second"),
    spectrum_type = c("ftir", "raman", "ftir")
  )

  first <- env$app_selected_model_explanation(predictions, models, 1L, 1L)
  second <- env$app_selected_model_explanation(predictions, models, 1L, 2L)
  other_spectrum <- env$app_selected_model_explanation(
    predictions, models, 2L, 1L
  )
  expect_identical(first$model, ftir)
  expect_identical(first$model_class, "ftir_first")
  expect_identical(second$model, ftir)
  expect_identical(second$model_class, "ftir_second")
  expect_identical(other_spectrum$model, raman)
  expect_identical(other_spectrum$model_class, "raman_first")

  spectrum <- as_OpenSpecy(
    c(800, 900, 1000), spectra = data.frame(sample = c(0, 1, 0))
  )
  heat_weights <- function(explanation) {
    built <- plotly::plotly_build(env$app_spectrum_plot(
      spectrum, model = explanation$model,
      model_class = explanation$model_class
    ))
    types <- vapply(built$x$data, function(trace) trace$type, character(1))
    sort(unique(as.numeric(unlist(
      built$x$data[[which(types == "heatmap")[[1L]]]]$z
    ))))
  }
  expect_equal(heat_weights(first), c(-2, 0, 1))
  expect_equal(heat_weights(second), c(-3, 0, 1))

  models$ftir$model_type <- "random_forest"
  unsupported <- env$app_selected_model_explanation(
    predictions, models, 1L, 1L
  )
  expect_null(unsupported$model)
  expect_null(unsupported$model_class)
})

test_that("spatial calibration preserves geometry and creates unit-bearing metadata", {
  env <- .source_in_memory_app_helpers()
  metadata <- data.frame(
    file_name = "particle.dat", material_class = "raman_polyethylene",
    match_val = 0.912345, signal_to_noise = 12.3456,
    x = 2, y = 3, first_x = 1, first_y = 2, area = 4,
    perimeter = 8.7654, rectangular_min = 1.23456,
    feret_min = 2.34567, feret_max = 5.67891,
    convex_hull_area = 6.78912
  )
  original <- metadata

  calibration <- env$app_pixel_calibration(2, "\u00b5m")
  expect_identical(calibration$unit, "\u00b5m")
  expect_identical(calibration$length_suffix, "um")
  expect_identical(
    env$app_pixel_calibration(2, "\u03bcm")$length_suffix, "um"
  )
  converted <- env$app_particle_metadata_units(metadata, 2, "\u00b5m")
  expect_true(all(c(
    "first_x_um", "first_y_um", "perimeter_um", "rectangular_min_um",
    "feret_min_um",
    "feret_max_um", "convex_hull_area_um2", "area_um2", "volume_um3"
  ) %in% names(converted)))
  expect_equal(converted$first_x_um, 2)
  expect_equal(converted$perimeter_um, signif(8.7654 * 2, 3))
  expect_equal(converted$rectangular_min_um, signif(1.23456 * 2, 3))
  expect_equal(converted$area_um2, 16)
  expect_equal(converted$convex_hull_area_um2, signif(6.78912 * 4, 3))
  expect_equal(converted$volume_um3, 64)
  expect_identical(metadata, original)
  expect_error(env$app_pixel_calibration(0, "um"), "positive finite")
})

test_that("particle coordinates use the uploaded origin and signed steps", {
  env <- .source_in_memory_app_helpers()
  metadata <- data.frame(
    x = 2, y = 3, centroid_x = 2.5, centroid_y = 2.5,
    first_x = 1, first_y = 2, area = 4, perimeter = 8
  )
  coordinate_calibration <- list(
    x_origin = 100, y_origin = 200, x_step = 2, y_step = -3,
    unit = "um", source = "map info"
  )

  converted <- env$app_particle_metadata_units(
    metadata, pixel_size = 2, pixel_unit = "um",
    coordinate_calibration = coordinate_calibration
  )

  expect_equal(converted$x_um, 104)
  expect_equal(converted$y_um, 191)
  expect_equal(converted$centroid_x_um, 105)
  expect_equal(converted$centroid_y_um, 192.5)
  expect_equal(converted$first_x_um, 102)
  expect_equal(converted$first_y_um, 194)
  expect_equal(converted$perimeter_um, 16)
  expect_equal(converted$area_um2, 16)
})

test_that("simple selection metadata is friendly, ordered, and model-neutral", {
  env <- .source_in_memory_app_helpers()
  metadata <- data.frame(
    file_name = "particle.dat", col_id = "particle-1",
    material_class = "ftir_polyethylene", match_val = 0.912345,
    organization = "Example reference library",
    signal_to_noise = 12.3456, first_x = 1, first_y = 2, area = 4,
    perimeter = 8.7654, rectangular_min = 1.23456,
    feret_min = 2.34567, feret_max = 5.67891,
    convex_hull_area = 6.78912
  )
  simple <- env$app_selection_metadata_display(
    metadata, simple = TRUE, particle = TRUE,
    pixel_size = 2, pixel_unit = "um",
    match_label = "Probability", signal_label = "Signal Times Noise"
  )
  expect_identical(names(simple), c(
    "Material Class", "Probability", "Signal Times Noise", "Area (um^2)",
    "Perimeter (um)", "Rectangular Minimum (um)", "Feret Minimum (um)",
    "Feret Maximum (um)",
    "Convex Hull Area (um^2)", "Estimated Volume (um^3)",
    "First X (um)", "First Y (um)", "File Name", "Column ID"
  ))
  expect_identical(simple[["Material Class"]], "polyethylene")
  expect_identical(simple[["Probability"]], signif(0.912345, 3))
  expect_identical(simple[["Signal Times Noise"]], signif(12.3456, 3))
  expect_identical(simple[["Perimeter (um)"]], signif(8.7654 * 2, 3))
  expect_identical(simple[["Rectangular Minimum (um)"]],
                   signif(1.23456 * 2, 3))
  expect_identical(env$app_standardize_material_class(
    c("FTIR_polyethylene", "raman-polystyrene", "nir_other", "unknown")
  ), c("polyethylene", "polystyrene", "other", "unknown"))
  expect_identical(env$app_match_value_label(FALSE), "Correlation")
  expect_identical(env$app_match_value_label(TRUE), "Probability")
  expect_identical(
    env$app_signal_metric_label("sig_times_noise"), "Signal Times Noise"
  )

  particles <- as_OpenSpecy(
    1:3, spectra = matrix(1:6, nrow = 3),
    metadata = data.frame(area = c(4, 9))
  )
  summary <- env$app_particle_summary_table(
    particles, material = c("ftir_polyethylene", "raman_polystyrene")
  )
  expect_identical(summary$material_class, c("polyethylene", "polystyrene"))
  expect_error(
    env$app_particle_summary_table(particles, material = "polyethylene"),
    "do not align"
  )

  detailed <- env$app_selection_metadata_display(
    metadata, simple = FALSE, particle = TRUE,
    pixel_size = 1, pixel_unit = "pixel"
  )
  expect_true(all(c("first_x_pixel", "first_y_pixel", "area_pixel2") %in%
                    names(detailed)))
  expect_identical(detailed[["Library Name"]], "Example reference library")
  expect_false("organization" %in% names(detailed))
  expect_false("Material Class" %in% names(detailed))
})

test_that("material summary bars place the greatest count on top", {
  env <- .source_in_memory_app_helpers()
  plot <- env$app_material_summary_plot(c("common", "rare", "common"))
  expect_identical(
    levels(plot$data$material_class), c("rare", "common", "All Materials")
  )
})

test_that("exported heatmaps separate bounded legends from fixed canvases", {
  env <- .source_in_memory_app_helpers()
  data <- env$app_ordinary_heatmap_data(
    data.frame(x = c(0, 1, 0, 1), y = c(0, 0, 1, 1)),
    c(0.1, 0.2, 0.3, 0.4), categorical = FALSE,
    legend_title = "Match Value"
  )
  components <- env$app_heatmap_export_components(data)
  expect_s3_class(components$heatmap, "ggplot")
  expect_s3_class(components$legend, "gtable")
  expect_identical(components$heatmap$theme$legend.position, "none")

  heatmap_path <- tempfile(fileext = ".png")
  legend_path <- tempfile(fileext = ".png")
  on.exit(unlink(c(heatmap_path, legend_path)), add = TRUE)
  env$app_write_ggplot_png(components$heatmap, heatmap_path, 8, 7)
  env$app_write_grob_png(components$legend, legend_path)
  expect_gt(file.info(heatmap_path)$size, 0)
  expect_gt(file.info(legend_path)$size, 0)
})

test_that("identity pixel mappings preserve compact Specs source IDs", {
  env <- .source_in_memory_app_helpers()
  object <- as_OpenSpecy(
    100:102,
    spectra = matrix(
      1:6, nrow = 3,
      dimnames = list(NULL, c("pixel-a", "pixel-b"))
    ),
    metadata = data.frame(
      file_name = c("map.dat", "map.dat"), x = c(4, 6), y = c(8, 8)
    )
  )
  compact <- as_Specs(object, steps = character())

  mapping <- env$app_identity_pixel_mapping(compact, c(TRUE, FALSE))

  expect_identical(mapping$pixel_id, c("pixel-a", "pixel-b"))
  expect_identical(mapping$pixel_index, 1:2)
  expect_equal(mapping$x, c(4, 6))
  expect_equal(mapping$y, c(8, 8))
  expect_identical(mapping$kept, c(TRUE, FALSE))
  expect_identical(mapping$unit_index, c(1L, NA_integer_))
  expect_error(
    env$app_identity_pixel_mapping(compact, TRUE),
    "eligibility must align"
  )
})

test_that("file-backed selection starts at the first retained pixel safely", {
  env <- .source_in_memory_app_helpers()
  mapping <- data.table::data.table(
    pixel_index = 1:4, kept = c(FALSE, FALSE, TRUE, TRUE)
  )
  expect_identical(env$app_first_retained_pixel(mapping), 3L)
  expect_true(is.na(env$app_first_retained_pixel(mapping[kept == FALSE])))
  expect_error(
    env$app_first_retained_pixel(mapping[, .(pixel_index)]),
    "missing retained-selection columns"
  )
})

test_that("heatmap calibration labels axes and peak overlays use markers only", {
  env <- .source_in_memory_app_helpers()
  metadata <- data.frame(x = c(0, 1), y = c(0, 0))
  calibrated <- env$app_calibrate_spatial_metadata(metadata, 2.5, "um")
  expect_equal(calibrated$x, c(0, 2.5))
  heatmap <- env$app_ordinary_heatmap_data(
    calibrated, c(1, 2), FALSE, "Signal/Noise", axis_unit = "um"
  )
  built_heatmap <- suppressWarnings(
    plotly::plotly_build(env$app_particle_plotly(heatmap))
  )
  x_title <- built_heatmap$x$layout$xaxis$title
  y_title <- built_heatmap$x$layout$yaxis$title
  if(is.list(x_title)) x_title <- x_title$text
  if(is.list(y_title)) y_title <- y_title$text
  expect_identical(x_title, "X (um)")
  expect_identical(y_title, "Y (um)")
  expect_match(
    env$app_heatmap_hover_text(heatmap, "Signal/Noise")[[1L]],
    "x (um):", fixed = TRUE
  )

  spectrum <- as_OpenSpecy(
    101:105, spectra = matrix(c(0, 1, 3, 1, 0), ncol = 1)
  )
  peaks <- env$app_peak_positions(spectrum, 1L)
  built_spectrum <- plotly::plotly_build(
    env$app_spectrum_plot(spectrum, peaks = peaks)
  )
  peak_trace <- built_spectrum$x$data[[2L]]
  expect_identical(peak_trace$mode, "markers")
  expect_identical(peak_trace$marker$color, "#3B82F6")
  expect_null(peak_trace$textposition)
  expect_match(peak_trace$hovertemplate, "Peak rank", fixed = TRUE)
})

test_that("processed particle RDS metadata restores heatmap coordinates", {
  env <- .source_in_memory_app_helpers()
  particles <- as_OpenSpecy(
    100:102,
    spectra = matrix(seq_len(9), nrow = 3,
                     dimnames = list(NULL, paste0("unit_", 1:3))),
    metadata = data.frame(
      col_id = paste0("unit_", 1:3),
      x_pixel = c(2, 5, 8), y_pixel = c(3, 4, 7),
      area_pixel2 = c(4, 9, 16)
    )
  )
  particles$metadata[, c("x", "y") := NULL]

  restored <- env$app_restore_spatial_coordinates(particles)

  expect_equal(restored$metadata$x, particles$metadata$x_pixel)
  expect_equal(restored$metadata$y, particles$metadata$y_pixel)
  expect_identical(attr(restored, "openspecy_spatial_unit"), "pixel")
  expect_true(all(c("x_pixel", "y_pixel", "area_pixel2") %in%
                    names(restored$metadata)))
  mapping <- env$app_identity_pixel_mapping(restored)
  expect_equal(mapping$x, c(2, 5, 8))
  expect_equal(mapping$y, c(3, 4, 7))
  restored <- OpenSpecy:::.mark_particle_centroid_object(restored)
  heatmap <- env$app_particle_point_data(
    restored, restored$metadata, c(1, 2, 3), FALSE, "Signal/Noise"
  )
  expect_identical(heatmap$type, "points")
  built <- suppressWarnings(plotly::plotly_build(env$app_particle_plotly(
    heatmap, select = list(x = 5, y = 4)
  )))
  expect_identical(built$x$data[[1L]]$type, "scattergl")
  expect_equal(as.numeric(unlist(built$x$data[[1L]]$x)), c(2, 5, 8))
  expect_identical(built$x$layout$dragmode, "select")
  widget <- env$app_particle_plotly(heatmap)
  expect_contains(widget$x$shinyEvents, "plotly_brushed")
})

test_that("XY crop helpers normalize box selections and crop displayed units", {
  env <- .source_in_memory_app_helpers()
  bounds <- env$app_xy_crop_bounds(TRUE, 8, 2, 6, 1)
  expect_equal(unname(bounds), c(2, 8, 1, 6))
  expect_null(env$app_xy_crop_bounds(FALSE, NA, NA, NA, NA))
  expect_null(env$app_xy_crop_bounds(
    TRUE, NA, NA, NA, NA, allow_incomplete = TRUE
  ))
  expect_error(env$app_xy_crop_bounds(TRUE, 1, 1, 0, 2), "positive width")
  expect_equal(
    unname(env$app_effective_xy_crop_bounds(
      TRUE, NA, NA, NA, NA, default_bounds = c(-2, 8, -3, 7)
    )),
    c(-2, 8, -3, 7)
  )
  expect_error(
    env$app_effective_xy_crop_bounds(
      TRUE, 1, NA, NA, NA, default_bounds = c(-2, 8, -3, 7)
    ),
    "requires finite"
  )

  selection <- list(x = c(9, 3), y = c(7, 2))
  expect_equal(
    unname(env$app_plotly_selection_bounds(selection)), c(3, 9, 2, 7)
  )
  expect_null(env$app_plotly_selection_bounds(list(x = 1, y = c(1, 2))))

  source <- as_OpenSpecy(
    1:2, spectra = matrix(1:8, nrow = 2),
    metadata = data.frame(x = c(0, 1, 2, 3), y = c(0, 0, 0, 0))
  )
  attr(source, "openspecy_spatial_unit") <- "um"
  expect_equal(
    unname(env$app_spatial_extent(source)), c(0, 3, 0, 0)
  )
  cropped <- env$app_crop_spatial_source(source, c(1, 2, -1, 1))
  expect_equal(ncol(cropped$spectra), 2L)
  expect_equal(cropped$metadata$x, c(1, 2))
  expect_identical(attr(cropped, "spatial_crop")$unit, "um")
})

test_that("particle area uses calibrated classes and totals", {
  env <- .source_in_memory_app_helpers()
  particles <- as_OpenSpecy(
    1:3, spectra = matrix(1:9, 3), metadata = data.frame(area = c(1, 2, 4))
  )
  cal <- env$app_pixel_calibration(2, "um")
  area <- env$app_material_area_data(particles, cal, c("ftir_PE", "PE", NA))
  expect_equal(area$material, c("PE", "unknown", "All Materials"))
  expect_equal(area$area, c(12, 16, 28))
  bar <- plotly::plotly_build(env$app_material_area_plotly(area, "um", NULL))
  expect_equal(as.numeric(bar$x$data[[1]]$x), area$area)
  expect_null(bar$x$data[[1]]$error_x$array)
  particles$metadata$area <- NULL
  expect_null(env$app_material_area_data(particles, cal))
})

test_that("plastic shares use unmasked winners, strict cutoffs and fixed particles", {
  env <- .source_in_memory_app_helpers()
  reference <- list(
    spectra = matrix(1:6, 2, dimnames = list(NULL, c("wood", "PE", "missing"))),
    metadata = data.frame(material_type = c("not plastic", "Plastic", NA))
  )
  scores <- c(PE = 0.7, PE = 1, wood = 0.8, missing = 0.9, PE = NA, wood = 0)
  sweep <- env$app_plastic_threshold_data(scores, reference)
  expect_equal(sweep$cutoff, (0:10) / 10)
  expect_equal(sweep$plastic[c(1, 8, 11)], c(2, 1, 0))
  expect_equal(sweep$above[c(1, 8, 11)], c(4, 3, 0))
  expect_equal(sweep$all_percent[c(1, 8, 11)], 100 * c(2, 1, 0) / 6)
  expect_equal(sweep$above_percent[c(1, 8, 11)], c(50, 100 / 3, NA))
  names(reference$metadata) <- "plastic_or_not"
  expect_identical(env$app_plastic_threshold_data(scores, reference), sweep)
  widget <- plotly::plotly_build(env$app_plastic_threshold_plotly(sweep, 0.73))
  expect_length(widget$x$data, 2L)
  expect_equal(widget$x$layout$shapes[[1]]$x0, 0.73)
  expect_equal(widget$x$layout$shapes[[1]]$x1, 0.73)
  areas <- c(5, 40, 10, 30, 10, 5)
  weighted <- env$app_plastic_threshold_data(scores, reference, areas)
  expect_equal(weighted[names(sweep)], sweep)
  expect_equal(weighted$all_area_percent[c(1, 8, 11)], c(45, 40, 0))
  expect_equal(weighted$above_area_percent[c(1, 8, 11)], c(100 * 45 / 85, 50, NA))
  expect_equal(env$app_plastic_threshold_data(scores, reference, areas * 25), weighted)
  expect_identical(env$app_plastic_threshold_data(scores, reference, areas * NA), sweep)
  expect_identical(env$app_plastic_threshold_data(scores, reference, areas * 0), sweep)
  zero <- env$app_plastic_threshold_data(scores, reference, c(1, 0, 0, 0, 0, 0))
  expect_true(is.na(zero$above_area_percent[8]))
  chart <- plotly::plotly_build(env$app_plastic_threshold_plotly(weighted, 0.73))
  expect_length(chart$x$data, 4L)
  expect_equal(as.numeric(chart$x$data[[3]]$y), weighted$all_area_percent)
  expect_equal(chart$x$layout$shapes[[1]]$x0, 0.73)
  png <- env$app_plastic_threshold_plot(weighted, 0.73)
  expect_equal(png$data$y, unlist(weighted[env$app_plastic_series(weighted)$field], use.names = FALSE))
  disabled <- plotly::plotly_build(env$app_plastic_threshold_plotly(sweep, -Inf))
  expect_length(disabled$x$layout$shapes, 0L)
  reference$metadata <- data.frame()
  expect_null(env$app_plastic_threshold_data(scores, reference))
})
