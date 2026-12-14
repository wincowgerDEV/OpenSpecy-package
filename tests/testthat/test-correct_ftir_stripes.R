.stripe_test_raster <- function() {
  set.seed(301)
  axis <- seq(800, 3200, by = 10)
  coords <- expand.grid(x = seq_len(96L), y = seq_len(64L))
  phase <- (coords$x - 1L) %% 16L
  values <- matrix(stats::rnorm(length(axis) * nrow(coords), -.2, .002),
                   nrow = length(axis))
  shape <- .12 * (exp(-((axis - 1460) / 35)^2) - exp(-((axis - 1860) / 45)^2))
  values <- values + outer(shape, phase >= 4 & phase <= 9)
  particles <- coords$x >= 23 & coords$x <= 46 & coords$y >= 20 & coords$y <= 39
  values[, particles] <- values[, particles] + .55 +
    .12 * exp(-((axis - 1740) / 23)^2)
  as_OpenSpecy(axis, spectra = values, metadata = coords)
}

test_that("the stripe correction lowers periodic background on the native grid", {
  map <- .stripe_test_raster()
  attr(map, "test_origin") <- "native raster"
  grid <- .ftir_stripe_grid(map)
  bands <- .particle_sn_bands(map$wavenumber, list(min = c(800, 2420), max = c(2200, 3200)))
  before <- .ftir_stripe_scores(map, grid, bands)
  corrected <- correct_ftir_stripes(map)
  after <- .ftir_stripe_scores(corrected, grid, bands)
  flagged <- function(scores) sum(scores$sniff > 30 & scores$legacy < 0)
  expect_gt(flagged(before), 0)
  expect_lt(flagged(after), .5 * flagged(before))
  expect_identical(map$metadata, corrected$metadata)
  expect_identical(map$wavenumber, corrected$wavenumber)
  expect_identical(colnames(map$spectra), colnames(corrected$spectra))
  expect_identical(attributes(map), attributes(corrected))

  tiny <- as_OpenSpecy(map$wavenumber, spectra = map$spectra[, 1:4])
  expect_identical(correct_ftir_stripes(tiny), tiny)
})

test_that("particle automation scores corrected maps with SNiff", {
  map <- .stripe_test_raster()
  range <- list(min = c(800, 2420), max = c(2200, 3200))
  corrected <- correct_ftir_stripes(map)
  expected <- sig_noise(restrict_range(spatial_smooth(corrected), min = range$min,
                                      max = range$max, make_rel = FALSE),
                        metric = "SNiff")
  result <- automate_particle_analysis(
    map, library = NULL, stripe_correction = TRUE, spectral_smooth = TRUE,
    metric = "SNiff", sn_range = range, sn_threshold_min = 1e6, outputs = "raw"
  )
  actual <- result$samples[[1L]]$particles_raw_rds
  expect_equal(unname(actual$metadata$snr), unname(expected))
  expect_false(any(actual$metadata$threshold))
  expect_error(automate_particle_analysis(map, NULL, stripe_correction = "yes"),
               "TRUE or FALSE")
})

test_that("file-backed automation can score and opt in to stripe correction", {
  axis <- seq(800, 1200, by = 10)
  # Use a small ENVI raster with finite SNiff estimates and no eligible stripes.
  set.seed(312)
  spectra <- matrix(stats::rnorm(length(axis) * 16L, 0, .015), ncol = 16L) +
    exp(-((axis - 990) / 45)^2)
  folder <- tempfile("stripe-filespec-")
  dir.create(folder)
  header <- file.path(folder, "synthetic.hdr")
  binary <- file.path(folder, "synthetic.dat")
  writeLines(c("ENVI", "samples = 4", "lines = 4", "bands = 41", "header offset = 0",
               "data type = 4", "interleave = bip", "byte order = 0",
               paste0("wavelength = {", paste(axis, collapse = ", "), "}")), header)
  writeBin(as.numeric(spectra), binary, size = 4L, endian = "little")
  specs <- open_specs(header, cache_dir = file.path(folder, "cache"))
  direct <- sig_noise(read_envi(binary), metric = "SNiff")
  expect_true(all(is.finite(direct)))
  run <- function(correction) {
    automate_particle_analysis(
      specs, library = NULL, stripe_correction = correction, collapse_function = mean,
      metric = "SNiff", sn_threshold_min = 1e6, outputs = c("raw", "sn_histogram")
    )$samples[[1L]]
  }
  expect_equal(sort(run(FALSE)$sn_histogram$values), sort(unname(direct)))
  expect_equal(sort(run(TRUE)$particles_raw_rds$metadata$snr), sort(unname(direct)))
})
