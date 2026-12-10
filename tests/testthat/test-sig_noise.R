data("raman_hdpe")

test_that("sig_noise() handles input errors corretly", {
  sig_noise(1:1000) |> expect_error()
  restrict_range(raman_hdpe, 300, 320) |> sig_noise() |>
    expect_warning()
})

test_that("sig_noise() can restrict the range correctly", {
  big_peak <- sig_noise(raman_hdpe, metric = "sig", sig_max = 3000,
                        sig_min = 2500)
  low_region <- sig_noise(raman_hdpe, metric = "sig", sig_max = 1000,
                          sig_min = 500)
  expect_true(big_peak > low_region)
  restric_peak <- restrict_range(raman_hdpe, min = 2500, max = 3000,
                                 make_rel = F) |>
    sig_noise(metric = "sig")
  expect_identical(big_peak, restric_peak)
})

test_that("sig_noise() returns correct values", {
  sig_noise(raman_hdpe, metric = "sig") |> round(2) |> unname() |>
    expect_equal(101.17)

  sig_noise(raman_hdpe, metric = "noise") |> round(2) |> unname() |>
    expect_equal(61.01)

  sig_noise(raman_hdpe, metric = "sig_times_noise") |> round(2) |> unname() |>
    expect_equal(6172.1)

  sig_noise(raman_hdpe, metric = "sig_over_noise") |> round(2) |> unname() |>
    expect_equal(1.66)

  sig_noise(raman_hdpe, metric = "tot_sig") |> round(2) |> unname() |>
    expect_equal(97527)
})

test_that("sig_noise() run signal-to-noise is matrix-equivalent with NA tails", {
  spectra <- cbind(
    complete = raman_hdpe$spectra[, 1],
    leading = raman_hdpe$spectra[, 1],
    trailing = raman_hdpe$spectra[, 1]
  )
  spectra[1:10, "leading"] <- NA
  spectra[(nrow(spectra) - 9):nrow(spectra), "trailing"] <- NA
  multi <- as_OpenSpecy(raman_hdpe$wavenumber, spectra)

  legacy <- vapply(seq_len(ncol(spectra)), function(i) {
    y <- spectra[, i]
    rolling_max <- data.table::frollapply(y[!is.na(y)], 10, max)
    rolling_max[(length(rolling_max) - 9):length(rolling_max)] <- NA
    max(rolling_max, na.rm = TRUE) /
      as.numeric(stats::quantile(rolling_max[rolling_max != 0],
                                 probs = 0.5, na.rm = TRUE, names = FALSE))
  }, FUN.VALUE = numeric(1))

  expect_equal(sig_noise(multi, step = 10), abs(legacy))
})

test_that("run signal-to-noise preserves results across bounded batches", {
  spectra <- matrix(seq_len(80 * 7), nrow = 80, ncol = 7)
  spectra[c(1, 80), c(2, 5)] <- NA_real_

  expected <- OpenSpecy:::.run_sig_over_noise_matrix(
    spectra, step = 10, batch_size = ncol(spectra)
  )
  actual <- OpenSpecy:::.run_sig_over_noise_matrix(
    spectra, step = 10, batch_size = 2L
  )

  expect_equal(actual, expected)
})

test_that("SNiff matches the amplitude calibration on the 6 cm^-1 grid", {
  i <- 0:79
  wn <- 6 * i
  noise <- ((i^2 * 17 + i * 19) %% 103 - 51) / 20
  peak <- exp(-((i - 40) / 8)^2)
  weak <- noise + 8 * peak
  spectra <- cbind(weak, shifted = 520 + 3.5 * weak,
                   drift = weak + 80 * sin(i / 15), strong = noise + 30 * peak)
  x <- as_OpenSpecy(wn, spectra)

  # Independent NumPy/SciPy amplitude calibration reference.
  expected <- c(0.846135341363348, 0.846135341363348,
                1.24375955969643, 1.02522325490843)
  expect_equal(unname(sig_noise(x, metric = "SNiff")), expected,
               tolerance = 1e-10)
  expect_identical(unname(sig_noise(x, metric = "SNiff", threshold = 1)),
                   expected >= 1)

  compact <- as_Specs(x, steps = "background", background_filter =
                        specs_background_filter(metric = "SNiff", minimum = 1))
  background <- attr(compact, "background")
  expect_identical(background$calibration_version, 4L)
  expect_equal(background$signal_to_noise, expected, tolerance = 1e-10)
  background$calibration_version <- NULL
  attr(compact, "background") <- background
  expect_true(check_Specs(compact))

  bounds <- as_OpenSpecy(wn[-80L],
                       cbind(rep_len(c(-1, 1), 79), (i^2 + noise / 1e4)[-80L]))
  expect_equal(unname(sig_noise(bounds, metric = "SNiff")),
               c(0.8461353413633483, 198.56105895165373), tolerance = 1e-10)
})

test_that("SNiff skips differences that cross missing or unmeasured bands", {
  i <- 0:79
  wn <- 6 * i
  noise <- ((i^2 * 17 + i * 19) %% 103 - 51) / 20
  y <- noise + 8 * exp(-((i - 40) / 8)^2)
  missing <- y
  missing[38] <- NA_real_
  x <- as_OpenSpecy(wn, cbind(y, missing, flat = 10))
  expect_equal(unname(sig_noise(x, metric = "SNiff")),
               c(0.846135341363348, 0.846135341363348, NA_real_),
               tolerance = 1e-10)
  expect_equal(unname(sig_noise(x, metric = "SNiff", na.rm = FALSE)),
               c(0.846135341363348, NA_real_, NA_real_), tolerance = 1e-10)

  sparse <- replace(rep(NA_real_, length(y)), 40L, 3)
  off_grid <- as_OpenSpecy(wn + 1, cbind(y, empty = NA_real_, sparse))
  off_grid_score <- sig_noise(off_grid, metric = "SNiff")
  expect_true(is.finite(off_grid_score[1L]))
  expect_true(all(is.na(off_grid_score[-1L])))

  retained <- !i %in% 36:43
  cropped <- as_OpenSpecy(wn[retained], cbind(y[retained]))
  expect_equal(unname(sig_noise(cropped, metric = "SNiff")),
               0.846135341363348, tolerance = 1e-10)
  expect_true(is.na(sig_noise(as_OpenSpecy(wn[1:5], cbind(y[1:5])), metric = "SNiff")))
})

test_that("SNiff applies the native lags and calibrated multipliers", {
  i <- 0:249
  noise <- ((i^2 * 17 + i * 19) %% 103 - 51) / 20
  peaks <- exp(-((i - 110) / 7)^2) + .65 * exp(-((i - 166) / 11)^2)
  weak <- noise + 10 * peaks
  spectra <- cbind(noise, weak, shifted = 520 + 3.5 * weak,
                   drift = weak + 40 * sin(i / 17), strong = noise + 80 * peaks)
  # Independent NumPy/SciPy reference with native lags 12, 6, 3 and 1.
  expected <- rbind(
    c(1.00555964519323, 1.17506539403721, 1.17506539403721, 2.60277234883719, 20.858626072177),
    c(0.846135341363348, 0.846135341363348, 0.846135341363348, 1.17799980155878, 4.5253062600796),
    c(0.897449293816977, 0.897972994885272, 0.89797299488527, 1.12665375928098, 1.52255546181834),
    c(1.86083063861247, 1.86297681734013, 1.86297681734012, 1.99597453094887, 2.08039112162786)
  )
  steps <- c(2, 4, 8, 16)
  for (j in seq_along(steps)) {
    step <- steps[j]
    x <- as_OpenSpecy(step * i + .25, spectra)
    expect_equal(unname(sig_noise(x, metric = "SNiff")), expected[j, ], tolerance = 1e-10)
  }

  retained <- !i %in% 98:104
  missing <- spectra
  missing[!retained, 2L] <- NA_real_
  for (step in c(2, 16)) {
    axis <- step * i
    with_missing <- sig_noise(as_OpenSpecy(axis, missing), metric = "SNiff")
    with_gap <- sig_noise(as_OpenSpecy(axis[retained], cbind(weak[retained])), metric = "SNiff")
    expect_equal(unname(with_gap), unname(with_missing[2L]), tolerance = 1e-10)
    strict <- sig_noise(as_OpenSpecy(axis, missing), metric = "SNiff", na.rm = FALSE)
    expect_true(is.na(strict[2L]))
    expect_equal(strict[-2L], with_missing[-2L])
  }
  x <- as_OpenSpecy(2 * i, missing)
  expect_equal(unname(sig_noise(x, metric = "SNiff")[2L]), 1.13975568636249,
               tolerance = 1e-10)
})

test_that("entropy results in accurate info", {
    sig_noise(raman_hdpe, 
              metric = "entropy",
              breaks = 10) |> 
        round(2) |>
        unname() |>
        expect_equal(1.17)
    
    noise <- raman_hdpe
    set.seed(10)
    noise$spectra[, 1] <- runif(n = nrow(noise$spectra))
    
    sig_noise(noise, metric = "entropy",
              breaks = 10) |> 
        round(2) |>
        unname() |>
        expect_equal(3.32)
    
    expect_true(sig_noise(raman_hdpe, 
                          metric = "entropy",
                          breaks = 10) |> 
                    unname() < 
                  sig_noise(noise, metric = "entropy",
                                       breaks = 10) |> unname())
})

test_that("breakpoint SNR uses exact sorted amplitudes", {
  axis <- seq_len(10)
  separated <- as_OpenSpecy(
    axis,
    data.frame(clear = c(rep(1, 8), 10, 10),
               flat = rep(3, 10),
               zero = rep(0, 10))
  )

  result <- sig_noise(separated, metric = "breakpoint_snr")
  expect_equal(unname(result[["clear"]]), 10)
  expect_equal(unname(result[["flat"]]), 1)
  expect_equal(unname(result[["zero"]]), 1)

  isolated_upper <- as_OpenSpecy(
    axis, data.frame(sample = c(rep(1, 9), 10))
  )
  expect_equal(
    unname(sig_noise(isolated_upper, metric = "breakpoint_snr")),
    10
  )

  separated$spectra[1, "clear"] <- NA_real_
  expect_true(is.finite(sig_noise(separated, metric = "breakpoint_snr",
                                  na.rm = TRUE)[["clear"]]))
  expect_true(is.na(sig_noise(separated, metric = "breakpoint_snr",
                              na.rm = FALSE)[["clear"]]))
})
