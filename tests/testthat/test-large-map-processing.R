test_that("spatial smoothing matches one full pass across block boundaries", {
  cells <- c(4, 1, 2, 6, 3, 2)
  x <- (cells - 1L) %% 3L + 1L
  y <- (cells - 1L) %/% 3L + 1L
  values <- matrix(sin(seq_len(114)), 19, 6)
  colnames(values) <- letters[1:6]
  cube <- array(NA_real_, c(3, 2, 19))
  for (i in seq_along(cells)) cube[x[i], y[i], ] <- values[, i]
  for (sigma in list(c(1, 1, 1), c(0.5, 1, 1.5), c(1, 1, 0))) {
    full <- mmand::gaussianSmooth(cube, sigma)
    expected <- vapply(seq_along(cells), function(i) full[x[i], y[i], ],
                       numeric(19))
    colnames(expected) <- colnames(values)
    blocked <- OpenSpecy:::.smooth_map_blocks(
      values, x, y, 3, 2, sigma, max_values = 24
    )
    expect_equal(blocked, expected, tolerance = 1e-12)
  }
})

test_that("complete grids preserve edge weights and unequal Gaussian widths", {
  y <- matrix(cos(seq_len(19 * 6)), 19, 6)
  sigma <- c(0.5, 1, 1.5)
  expected <- mmand::gaussianSmooth(array(t(y), c(3, 2, 19)), sigma)
  actual <- OpenSpecy:::.smooth_map_blocks(
    y, rep(1:3, 2), rep(1:2, each = 3), 3, 2, sigma, max_values = 24
  )
  expect_equal(unname(actual), t(matrix(expected, 6)), tolerance = 1e-12)
})

test_that("large log total signal preserves missing values and overflow", {
  y <- matrix(0, 1024, 4098)
  y[1, 1:6] <- c(Inf, 740, NaN, 750, -Inf, log(2))
  y[2, 4] <- NA_real_
  colnames(y) <- paste0("V", seq_len(ncol(y)))
  actual <- OpenSpecy:::.sig_noise_simple_matrix(list(spectra = y), "log_tot_sig",
                                                 FALSE, NULL, NULL, NULL, NULL)
  expect_identical(actual, colSums(exp(y)))
})

test_that("blocked smoothing retains derivative signs and column boundaries", {
  y <- matrix(sin(seq_len(1024 * 2049)), 1024)
  y[100, 2027] <- NA_real_
  os <- as_OpenSpecy(1:1024, spectra = y, compute_file_id = FALSE)
  for (positive in c(FALSE, TRUE)) {
    result <- smooth_intens(os, polynomial = 3, window = 11, derivative = 1,
                            abs = positive, make_rel = FALSE)
    cols <- c(1, 2026:2028, 2049)
    expected <- OpenSpecy:::.sgfilt_matrix(os$spectra[, cols], 3, 11, 1)
    expect_equal(result$spectra[, cols], if (positive) abs(expected) else expected,
                 tolerance = 1e-12)
  }
})
