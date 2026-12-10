# Repeated throughput benchmark for native SNiff versus the former grid calculation.
# Run from the package root. Set OPENSPECY_SNIFF_BENCH_SPECTRA=100000 for a full map.
# OPENSPECY_SNIFF_BENCH_REPETITIONS defaults to 3.
devtools::load_all(quiet = TRUE)

# Reference snapshot before the matrix and interpolation optimization.
former <- new.env(parent = asNamespace("OpenSpecy"))
evalq({
  .sniff_matrix <- function(spectra, wavenumber, na.rm = TRUE) {
    values <- rep(NA_real_, ncol(spectra))
    spacing <- diff(wavenumber)
    if (!length(spacing) || any(!is.finite(wavenumber)) || any(spacing <= 0)) {
      return(values)
    }
    step <- median(spacing)
    coarse <- step > 6 + sqrt(.Machine$double.eps)
    gap_limit <- max(6, 1.5 * step)
    if (coarse && length(wavenumber) < 5L) return(values)
    if (coarse) {
      gaps <- c(0L, cumsum(spacing > gap_limit))
      third_windows <- seq_len(length(wavenumber) - 3L)
      missing_thirds <- gaps[third_windows + 3L] > gaps[third_windows]
    }
    first <- ceiling(wavenumber[1L] / 6) * 6
    last <- floor(tail(wavenumber, 1L) / 6) * 6
    if (last - first < 30) return(values)
    grid <- seq(first, last, by = 6)
    native_rows <- match(grid, wavenumber)
    interpolate <- anyNA(native_rows)
    if (interpolate) {
      left <- findInterval(grid, wavenumber, rightmost.closed = TRUE)
      gap_rows <- is.na(native_rows) & spacing[left] > gap_limit
    }

    calibration <- .sniff_calibration(if (coarse) step else 6)
    signal_scale <- sqrt(2) * stats::qnorm(.975)
    noise_scale <- sqrt(20) * stats::qnorm(.75)
    batches <- split(seq_len(ncol(spectra)), ceiling(seq_len(ncol(spectra)) / 2000L))
    for (cols in batches) {
      y <- spectra[, cols, drop = FALSE]
      y[!is.finite(y)] <- NA_real_
      if (anyNA(y)) {
        observed <- colSums(!is.na(y))
        # Interpolation requires two finite intensities even if na.rm is TRUE.
        usable <- if (na.rm) observed >= 2L else observed == nrow(y)
        cols <- cols[usable]
        if (!length(cols)) next
        y <- y[, usable, drop = FALSE]
      }
      if (coarse) {
        third_diff <- diff(y, differences = 3L)
        third_diff[missing_thirds, ] <- NA_real_
      }
      if (interpolate) {
        y <- if (anyNA(y)) {
          .conform_intens_matrix(wavenumber, y, grid, na.rm = FALSE)
        } else {
          .conform_intens_matrix(wavenumber, y, grid)
        }
        y[gap_rows, ] <- NA_real_
      } else {
        y <- y[native_rows, , drop = FALSE]
      }

      first_diff <- diff(y, lag = 4L)
      if (!coarse) third_diff <- diff(y, differences = 3L)
      if (anyNA(y)) {
        # The endpoints of a 24 cm^-1 difference can straddle a missing band.
        rows <- seq_len(nrow(first_diff))
        for (offset in 1:3) {
          first_diff[is.na(y[rows + offset, , drop = FALSE])] <- NA_real_
        }
      }
      first_diff[!is.finite(first_diff)] <- NA_real_
      third_diff[!is.finite(third_diff)] <- NA_real_
      enough <- colSums(!is.na(first_diff)) >= 2L &
        colSums(!is.na(third_diff)) >= 2L
      if (!any(enough)) next
      first_diff <- first_diff[, enough, drop = FALSE]
      third_diff <- third_diff[, enough, drop = FALSE]
      residual <- .sniff_local_residual(first_diff)
      signal <- .sniff_signal_q95(first_diff) / signal_scale
      adjusted_signal <- .sniff_signal_q95(residual) / signal_scale
      centered_third <- sweep(third_diff, 2L,
                              matrixStats::colMedians(third_diff, na.rm = TRUE))
      noise <- matrixStats::colMedians(abs(centered_third), na.rm = TRUE) / noise_scale
      valid <- is.finite(signal) & is.finite(adjusted_signal) &
        is.finite(noise) & noise > 0
      if (!any(valid)) next
      effective_log_ratio <- .15 * log(signal[valid]) +
        .85 * log(adjusted_signal[valid]) - log(noise[valid])
      values[cols[enough][valid]] <- exp(stats::approx(
        calibration$log_ratio, calibration$log_snr, xout = effective_log_ratio,
        rule = 2, ties = "ordered"
      )$y)
    }
    values
  }

  .sniff_signal_q95 <- function(differences) {
    centered <- sweep(differences, 2L,
                      matrixStats::colMedians(differences, na.rm = TRUE))
    as.numeric(matrixStats::colQuantiles(
      abs(centered), probs = .95, na.rm = TRUE, drop = TRUE
    ))
  }

  .sniff_local_residual <- function(differences) {
    n <- nrow(differences)
    rows <- seq_len(n)
    lower <- pmax(0L, rows - 4L)
    upper <- pmin(n, rows + 3L)
    out <- differences
    complete <- colSums(is.na(differences)) == 0L
    if (any(complete)) {
      prefix <- rbind(0, matrixStats::colCumsums(differences[, complete, drop = FALSE]))
      out[, complete] <- differences[, complete, drop = FALSE] -
        (prefix[upper + 1L, , drop = FALSE] - prefix[lower + 1L, , drop = FALSE]) /
        (upper - lower)
    }
    for (column in which(!complete)) {
      values <- differences[, column]
      missing <- which(is.na(values))
      observed <- which(!is.na(values))
      # Each mean is confined to the observed run containing its center.
      boundaries <- c(0L, missing, n + 1L)
      run <- findInterval(observed, boundaries)
      lo <- pmax(lower[observed], boundaries[run])
      hi <- pmin(upper[observed], boundaries[run + 1L] - 1L)
      values[missing] <- 0
      prefix <- c(0, cumsum(values))
      out[observed, column] <- values[observed] - (prefix[hi + 1L] - prefix[lo + 1L]) / (hi - lo)
    }
    out
  }
}, envir = former)

fixture <- function(n, step, missing = "none") {
  set.seed(951)
  axis <- seq(396, 3996, by = step)
  base <- exp(-((axis - 780) / 54)^2) + .45 * exp(-((axis - 1850) / 103)^2)
  map <- matrix(rnorm(length(axis) * n, sd = .035), nrow = length(axis)) + base
  if (missing == "sparse") map[55L, seq_len(n) %% 2000L == 2L] <- NA_real_
  if (missing == "gap") {
    keep <- !(axis >= 1650 & axis <= 1800)
    map <- map[keep, , drop = FALSE]
    axis <- axis[keep]
  }
  x <- as_OpenSpecy(axis, spectra = map, compute_file_id = FALSE)
  x$metadata$file_id <- "benchmark"
  x
}

timed <- function(run) {
  gc(FALSE)
  elapsed <- system.time(score <- run())[["elapsed"]]
  list(score = score, elapsed = elapsed)
}

positive_integer <- function(variable, default) {
  value <- suppressWarnings(as.integer(Sys.getenv(variable, as.character(default))))
  if (is.na(value) || value < 1L) stop(variable, " must be a positive integer")
  value
}

spectra <- positive_integer("OPENSPECY_SNIFF_BENCH_SPECTRA", 14000L)
repeats <- positive_integer("OPENSPECY_SNIFF_BENCH_REPETITIONS", 3L)
configs <- list(c(6, "none"), c(16, "none"), c(16, "sparse"), c(16, "gap"))
for (config in configs) {
  step <- as.numeric(config[[1L]])
  pattern <- config[[2L]]
  x <- fixture(spectra, step, pattern)
  before <- function() former$.sniff_matrix(x$spectra, x$wavenumber)
  after <- function() sig_noise(x, metric = "SNiff")
  elapsed <- matrix(NA_real_, repeats, 2L)
  for (i in seq_len(repeats)) {
    if (i %% 2L) {
      prior <- timed(before)
      current <- timed(after)
    } else {
      current <- timed(after)
      prior <- timed(before)
    }
    positions <- unique(pmin(c(2L, 2002L, spectra), spectra))
    individual <- vapply(positions, function(column) {
      OpenSpecy:::.sniff_matrix(x$spectra[, column, drop = FALSE], x$wavenumber)
    }, numeric(1))
    stopifnot(all(is.finite(current$score)))
    stopifnot(isTRUE(all.equal(unname(current$score[positions]), individual,
                               tolerance = 1e-10)))
    elapsed[i, ] <- c(prior$elapsed, current$elapsed)
  }
  medians <- apply(elapsed, 2L, median)
  cat(sprintf("%d spectra, %d bands at %g cm^-1, %s: %.3f s -> %.3f s (%.2fx)\n",
              ncol(x$spectra), nrow(x$spectra), step, pattern,
              medians[1L], medians[2L], medians[1L] / medians[2L]))
  rm(x)
  stopifnot(medians[2L] <= medians[1L] * 1.1)
}
