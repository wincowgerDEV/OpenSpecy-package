#' @rdname sig_noise
#' @title Calculate signal and noise metrics for OpenSpecy objects
#'
#' @description
#' This function calculates common signal and noise metrics for \code{OpenSpecy}
#' objects.
#'
#' @param x an \code{OpenSpecy} object.
#' @param metric character; specifying the desired metric to calculate.
#' Options include \code{"sig"} (mean intensity), \code{"noise"} (standard
#' deviation of intensity), \code{"sig_times_noise"} (absolute value of
#' signal times noise), \code{"sig_over_noise"} (absolute value of signal /
#' noise), \code{"run_sig_over_noise"} (absolute value of signal /
#' noise where signal is estimated as the max intensity and noise is
#' estimated as the height of a low intensity region.),
#' \code{"SNiff"} (calibrated amplitude SNR from spectral differences),
#' \code{"breakpoint_snr"} (ratio between the upper and lower groups around
#' the exact least-squares breakpoint in sorted absolute amplitudes),
#' \code{"log_tot_sig"} (sum of the inverse log intensities, useful for spectra  in log units),
#' \code{"tot_sig"} (sum of intensities), or \code{"entropy"} (Shannon entropy of intensities)..
#' @param step numeric; the step size of the region to look for the run_sig_over_noise option.
#' @param prob numeric single value; the probability to retrieve for the quantile where
#' the noise will be interpreted with the run_sig_over_noise option.
#' @param breaks numeric; the number or positions of the breaks for entropy calculation.
#' Defaults to infer a decent value from the data.
#' @param sig_min numeric; the minimum wavenumber value for the signal region.
#' @param sig_max numeric; the maximum wavenumber value for the signal region.
#' @param noise_min numeric; the minimum wavenumber value for the noise region.
#' @param noise_max numeric; the maximum wavenumber value for the noise region.
#' @param abs logical; whether to return the absolute value of the result
#' @param spatial_smooth logical; whether to spatially smooth the sig/noise using the xy
#' coordinates and a gaussian smoother.
#' @param sigma numeric; two value vector describing standard deviation for smoother in
#' each dimension, y is specified first followed by x, should be the same for each in most cases.
#' @param threshold numeric; if NULL, no threshold is set, otherwise use a numeric value
#' to set the target threshold which true signal or noise should be above. The
#' function will return a logical value instead of numeric if a threshold is set.
#' @param na.rm logical; indicating whether missing values should be removed
#' when calculating signal and noise. Default is \code{TRUE}.
#' @param \ldots further arguments passed to subfunctions; currently not used.
#'
#' @return
#' A numeric vector containing the calculated metric for each spectrum in the
#' \code{OpenSpecy} object or logical value if threshold is set describing if
#' the numbers where above or equal to (TRUE) the threshold.
#'
#' @details
#' \code{SNiff} estimates amplitude signal-to-noise from spectral differences.
#' Signal uses intensity differences over the native lag nearest 24 cm^-1,
#' using the shorter lag for ties, and the same differences after subtracting
#' a centered moving mean with a half-width near 18 cm^-1. SNiff takes the 95th
#' percentile of the centered absolute values of each signal and combines them
#' in a weighted geometric mean (0.15 original, 0.85 locally adjusted). Noise
#' uses the median absolute deviation of adjacent third differences.
#' Both terms are scaled for Gaussian white noise. The ratio is multiplied
#' by a factor fitted at median band spacings of 2, 4, 8, and 16 cm^-1, then
#' mapped to SNR by log-log interpolation of the synthetic IR and Raman
#' calibration, clamped to its endpoints. Intermediate factors interpolate
#' on the log scale. Spacings outside 2--16 cm^-1 use the nearest fitted factor.
#'
#' SNiff works directly on the input wavenumbers and is invariant to a
#' constant offset and positive gain. Use amplitude spectra. Strong structured
#' baselines and wide band spacing can affect the estimate.
#' Differences skip gaps wider than 1.5 times the median spacing. With
#' \code{na.rm = TRUE}, they also skip missing or non-finite intensities and
#' the moving mean stays within each contiguous run. The result is \code{NA}
#' for a range shorter than 30 cm^-1, if fewer than two differences remain for
#' either term, if the noise scale is zero, or if \code{na.rm = FALSE} and
#' intensities are missing or non-finite.
#'
#' @seealso [restrict_range()]
#' @examples
#' data("raman_hdpe")
#'
#' sig_noise(raman_hdpe, metric = "sig")
#' sig_noise(raman_hdpe, metric = "noise")
#' sig_noise(raman_hdpe, metric = "sig_times_noise")
#'
#' @importFrom stats median IQR quantile
#' @importFrom data.table frollapply
#' @importFrom mmand gaussianSmooth
#'
#' @export
sig_noise <- function(x, ...) {
  UseMethod("sig_noise")
}

#' @rdname sig_noise
#'
#' @export
sig_noise.default <- function(x, ...) {
  stop("object 'x' needs to be of class 'OpenSpecy'", call. = F)
}

#' @rdname sig_noise
#'
#' @export
sig_noise.OpenSpecy <- function(x, metric = "run_sig_over_noise",
                                na.rm = TRUE, prob = 0.5, step = 20,
                                breaks = seq(min(unlist(x$spectra)),
                                             max(unlist(x$spectra)),
                                             length = ((nrow(x$spectra)^(1/3)) *
                                                         (max(unlist(x$spectra)) -
                                                            min(unlist(x$spectra)))) /
                                               (2*IQR(unlist(x$spectra)))),
                                sig_min = NULL, sig_max = NULL,
                                noise_min = NULL, noise_max = NULL, abs = T,
                                spatial_smooth = F, sigma = c(1,1), threshold = NULL, ...) {
  x <- as_OpenSpecy(x, compute_file_id = !isTRUE(metric == "SNiff"))

  values <- if (metric == "run_sig_over_noise") {
    .run_sig_over_noise_matrix(x$spectra, step = step, prob = prob,
                               na.rm = na.rm)
  } else if (metric == "SNiff") {
    .sniff_matrix(x$spectra, x$wavenumber, na.rm = na.rm)
  } else if (metric == "breakpoint_snr") {
    .breakpoint_snr_matrix(x$spectra, na.rm = na.rm)
  } else if (metric == "entropy") {
    .sig_noise_entropy(x, breaks = breaks)
  } else {
    .sig_noise_simple_matrix(
      x,
      metric = metric,
      na.rm = na.rm,
      sig_min = sig_min,
      sig_max = sig_max,
      noise_min = noise_min,
      noise_max = noise_max
    )
  }

  if(spatial_smooth){
    values <- matrix(values, ncol = max(x$metadata$x) + 1, byrow = T) |>
      gaussianSmooth(sigma = sigma) |>
      t() |>
      as.vector()
  }
  if(abs) {
    values <- abs(values)
  }

  if(!is.null(threshold)) {
    return(values >= threshold)
  }
  else {
    return(values)
  }
}

.sig_noise_calibration_version <- function(metric) {
  if (identical(metric, "SNiff")) 4L else NULL
}

.sniff_matrix <- function(spectra, wavenumber, na.rm = TRUE) {
  values <- rep(NA_real_, ncol(spectra))
  spacing <- diff(wavenumber)
  n <- length(wavenumber)
  if (n < 5L || any(!is.finite(wavenumber)) || any(spacing <= 0) ||
      wavenumber[n] - wavenumber[1L] < 30) return(values)

  step <- stats::median(spacing)
  # At 16 cm^-1, the equally close lags are 16 and 32 cm^-1. Use 16.
  lag <- max(1, ceiling(24 / step - .5 - sqrt(.Machine$double.eps)))
  if (lag > n - 2L) return(values)
  lag <- as.integer(lag)
  radius <- max(1, floor(18 / step + .5))
  gaps <- c(0L, cumsum(spacing > 1.5 * step))
  first <- seq_len(n - lag)
  third <- seq_len(n - 3L)
  first_gap <- gaps[first + lag] != gaps[first]
  third_gap <- gaps[third + 3L] != gaps[third]

  calibration <- .sniff_calibration(step)
  log_multiplier <- .sniff_log_multiplier(step)
  signal_scale <- sqrt(2) * stats::qnorm(.975)
  noise_scale <- sqrt(20) * stats::qnorm(.75)
  batch_size <- min(2000L, max(1, floor(2e6 / n)))
  batches <- split(seq_len(ncol(spectra)), ceiling(seq_len(ncol(spectra)) / batch_size))
  for (cols in batches) {
    y <- spectra[, cols, drop = FALSE]
    missing <- !is.finite(y)
    if (any(missing)) {
      observed <- n - colSums(missing)
      usable <- if (na.rm) observed >= 5L else observed == n
      cols <- cols[usable]
      if (!length(cols)) next
      y[missing] <- NA_real_
      if (!all(usable)) {
        y <- y[, usable, drop = FALSE]
        missing <- missing[, usable, drop = FALSE]
      }
    }

    first_diff <- matrixStats::colDiffs(y, lag = lag, useNames = FALSE)
    third_diff <- matrixStats::colDiffs(y, differences = 3L, useNames = FALSE)
    if (any(first_gap)) first_diff[first_gap, ] <- NA_real_
    if (any(third_gap)) third_diff[third_gap, ] <- NA_real_
    if (lag > 1L && any(missing)) {
      # Endpoints are handled by colDiffs. The prefix counts detect missing
      # interior bands without rescanning the matrix for each lag offset.
      absent <- matrixStats::colCumsums(missing * 1L, useNames = FALSE)
      first_diff[absent[first + lag - 1L, , drop = FALSE] >
                   absent[first, , drop = FALSE]] <- NA_real_
    }
    first_diff[!is.finite(first_diff)] <- NA_real_
    third_diff[!is.finite(third_diff)] <- NA_real_
    if (anyNA(first_diff) || anyNA(third_diff)) {
      enough <- (nrow(first_diff) - colSums(is.na(first_diff))) >= 2L &
        (nrow(third_diff) - colSums(is.na(third_diff))) >= 2L
      if (!any(enough)) next
      if (!all(enough)) {
        cols <- cols[enough]
        first_diff <- first_diff[, enough, drop = FALSE]
        third_diff <- third_diff[, enough, drop = FALSE]
      }
    }
    residual <- .sniff_local_residual(first_diff, radius)
    signal <- .sniff_signal_q95(first_diff) / signal_scale
    adjusted_signal <- .sniff_signal_q95(residual) / signal_scale
    noise <- matrixStats::colMads(third_diff, constant = 1, na.rm = TRUE,
                                 useNames = FALSE) / noise_scale
    valid <- is.finite(signal) & is.finite(adjusted_signal) &
      is.finite(noise) & noise > 0
    if (!any(valid)) next
    effective_log_ratio <- .15 * log(signal[valid]) +
      .85 * log(adjusted_signal[valid]) - log(noise[valid]) + log_multiplier
    values[cols[valid]] <- exp(stats::approx(
      calibration$log_ratio, calibration$log_snr, xout = effective_log_ratio,
      rule = 2, ties = "ordered"
    )$y)
  }
  values
}

.sniff_signal_q95 <- function(differences) {
  n <- nrow(differences)
  center <- matrixStats::colMedians(differences, na.rm = TRUE, useNames = FALSE)
  amplitude <- abs(differences - rep(center, each = n))
  cols <- seq_len(ncol(amplitude))
  sizes <- rep.int(n, length(cols))
  if (anyNA(amplitude)) {
    missing <- is.na(amplitude)
    sizes <- n - colSums(missing)
    # Move missing values beyond the observed order statistics.
    amplitude[missing] <- Inf
  }
  groups <- split(cols[sizes > 0L], sizes[sizes > 0L])
  out <- rep(NA_real_, length(cols))
  for (group in groups) {
    rank <- 1 + (sizes[group[1L]] - 1) * .95
    low <- floor(rank)
    a <- matrixStats::colOrderStats(amplitude, cols = group, which = low,
                                   useNames = FALSE)
    fraction <- rank - low
    if (fraction > 0) {
      b <- matrixStats::colOrderStats(amplitude, cols = group, which = low + 1L,
                                     useNames = FALSE)
      a <- (1 - fraction) * a + fraction * b
    }
    out[group] <- a
  }
  out
}

.sniff_local_residual <- function(differences, radius) {
  n <- nrow(differences)
  rows <- seq_len(n)
  lower <- pmax(0L, rows - radius - 1L)
  upper <- pmin(n, rows + radius)
  if (!anyNA(differences)) {
    prefix <- rbind(0, matrixStats::colCumsums(differences, useNames = FALSE))
    return(differences -
             (prefix[upper + 1L, , drop = FALSE] - prefix[lower + 1L, , drop = FALSE]) /
             (upper - lower))
  }

  out <- differences
  missing <- is.na(differences)
  common <- which(rowSums(missing) == ncol(differences))
  shared <- colSums(missing) == length(common)
  if (any(shared)) {
    values <- differences[, shared, drop = FALSE]
    values[common, ] <- 0
    observed <- setdiff(rows, common)
    window <- .sniff_residual_window(observed, common, lower, upper)
    prefix <- rbind(0, matrixStats::colCumsums(values, useNames = FALSE))
    out[observed, shared] <- values[observed, , drop = FALSE] -
      (prefix[window$hi + 1L, , drop = FALSE] - prefix[window$lo + 1L, , drop = FALSE]) /
      (window$hi - window$lo)
  }
  for (column in which(!shared)) {
    values <- differences[, column]
    absent <- which(missing[, column])
    observed <- which(!missing[, column])
    window <- .sniff_residual_window(observed, absent, lower, upper)
    values[absent] <- 0
    prefix <- c(0, cumsum(values))
    out[observed, column] <- values[observed] -
      (prefix[window$hi + 1L] - prefix[window$lo + 1L]) / (window$hi - window$lo)
  }
  out
}

.sniff_residual_window <- function(observed, absent, lower, upper) {
  # Each mean is confined to the measured run containing its center.
  boundaries <- c(0L, absent, length(lower) + 1L)
  run <- findInterval(observed, boundaries)
  list(lo = pmax(lower[observed], boundaries[run]),
       hi = pmin(upper[observed], boundaries[run + 1L] - 1L))
}

.breakpoint_snr_matrix <- function(spectra, na.rm = TRUE) {
  out <- vapply(seq_len(ncol(spectra)), function(i) {
    values <- spectra[, i]
    if (!isTRUE(na.rm) && any(!is.finite(values))) return(NA_real_)
    values <- abs(values[is.finite(values)])
    n <- length(values)
    if (n < 2L) return(NA_real_)

    values <- sort.int(values, method = "quick")
    if (values[[n]] == 0) return(1)
    if (values[[1L]] == values[[n]]) return(1)

    sums <- cumsum(values)
    sums_sq <- cumsum(values^2)
    candidates <- seq_len(n - 1L)
    left_n <- candidates
    right_n <- n - candidates
    left_sum <- sums[candidates]
    right_sum <- sums[[n]] - left_sum
    left_sse <- sums_sq[candidates] - left_sum^2 / left_n
    right_sse <- (sums_sq[[n]] - sums_sq[candidates]) -
      right_sum^2 / right_n
    split <- candidates[[which.min(left_sse + right_sse)]]

    noise <- stats::median(values[seq_len(split)])
    signal <- stats::median(values[seq.int(split + 1L, n)])
    if (!is.finite(noise) || !is.finite(signal)) return(NA_real_)
    if (noise == 0) return(if (signal > 0) Inf else 1)
    signal / noise
  }, FUN.VALUE = numeric(1))
  names(out) <- colnames(spectra)
  out
}

.sig_noise_simple_matrix <- function(x, metric, na.rm, sig_min, sig_max,
                                     noise_min, noise_max) {
  if(metric %in% c("tot_sig", "log_tot_sig")) {
    y <- x$spectra
    if (metric == "tot_sig") return(colSums(y, na.rm = FALSE))
    if (length(y) <= 2^22 || is.complex(y)) return(colSums(exp(y)))
    # A single infinite exponential guarantees an infinite sum unless
    # the column contains missing values. Keep NA/NaN handling in colSums.
    maxima <- matrixStats::colMaxs(y, na.rm = FALSE)
    pending <- which(!is.infinite(exp(maxima)))
    sums <- rep(Inf, ncol(y))
    names(sums) <- colnames(y)
    width <- max(1L, floor(2^22 / nrow(y)))
    if (!length(pending)) return(sums)
    for (start in seq.int(1L, length(pending), by = width)) {
      cols <- pending[start:min(start + width - 1L, length(pending))]
      sums[cols] <- colSums(exp(y[, cols, drop = FALSE]))
    }
    return(sums)
  }

  sig_intens <- if(!is.null(sig_min) & !is.null(sig_max)){
    x$spectra[x$wavenumber >= sig_min & x$wavenumber <= sig_max, ,
              drop = FALSE]
  } else {
    x$spectra
  }
  noise_intens <- if(!is.null(noise_min) & !is.null(noise_max)){
    x$spectra[x$wavenumber >= noise_min & x$wavenumber <= noise_max, ,
              drop = FALSE]
  } else {
    x$spectra
  }

  signal <- colMeans(sig_intens, na.rm = na.rm)
  noise <- .col_sd(noise_intens, na.rm = na.rm)

  if(metric == "sig") return(signal)
  if(metric == "noise") return(noise)
  if(metric == "sig_times_noise") return(signal * noise)
  if(metric == "sig_over_noise") return(signal/noise)
  stop("Unknown signal-to-noise metric: ", metric, call. = FALSE)
}

.sig_noise_entropy <- function(x, breaks) {
  vapply(seq_len(ncol(x$spectra)), function(i) {
    binarize <- cut(x$spectra[, i], breaks)
    freq <- table(binarize)/length(binarize)
    vec <- as.vector(freq)
    vec <- vec[vec > 0]
    -sum(vec * log2(vec))
  }, FUN.VALUE = numeric(1))
}

.run_sig_over_noise_matrix <- function(spectra, step = 20, prob = 0.5,
                                       na.rm = TRUE, batch_size = 2000L) {
  if (!is.numeric(step) || length(step) != 1L || is.na(step) || step < 1) {
    stop("'step' must be a positive number", call. = FALSE)
  }
  step <- as.integer(step)
  if (!is.numeric(batch_size) || length(batch_size) != 1L ||
      is.na(batch_size) || batch_size < 1) {
    stop("'batch_size' must be a positive number", call. = FALSE)
  }
  batch_size <- as.integer(batch_size)
  if (ncol(spectra) > batch_size) {
    values <- rep(NA_real_, ncol(spectra))
    batches <- split(
      seq_len(ncol(spectra)),
      ceiling(seq_len(ncol(spectra)) / batch_size)
    )
    warnings <- character()
    for (i in seq_along(batches)) {
      cols <- batches[[i]]
      values[cols] <- withCallingHandlers(
        .run_sig_over_noise_matrix(
          spectra[, cols, drop = FALSE], step = step, prob = prob,
          na.rm = na.rm, batch_size = length(cols)
        ),
        warning = function(condition) {
          warnings <<- unique(c(warnings, conditionMessage(condition)))
          invokeRestart("muffleWarning")
        }
      )
      if (i %% 5L == 0L || i == length(batches)) {
        gc(verbose = FALSE)
      }
    }
    if (length(warnings)) {
      warning(paste(warnings, collapse = "\n"), call. = FALSE)
    }
    return(values)
  }

  values <- rep(NA_real_, ncol(spectra))
  valid_n <- colSums(!is.na(spectra))
  short <- valid_n < step
  if (any(short)) {
    warning(paste0("Need at least ", step, " intensity values to calculate ",
                   "the signal or noise values accurately with ",
                   "run_sig_over_noise; returning NA"), call. = FALSE)
  }
  cols <- which(!short)
  if (length(cols) == 0L || !isTRUE(na.rm)) return(values)

  work <- spectra[, cols, drop = FALSE]
  if (!anyNA(work)) {
    values[cols] <- .run_sig_over_noise_complete_matrix(work, step, prob)
    return(values)
  }

  ignored <- is.na(work)
  ignored_info <- .spectra_ignore_info(work, lead_tail_only = TRUE, ig = NA)
  edge_only <- colSums(ignored != ignored_info$ignored) == 0L

  if (any(edge_only)) {
    edge_positions <- which(edge_only)
    groups <- split(
      edge_positions,
      paste(ignored_info$first[edge_positions],
            ignored_info$last[edge_positions],
            sep = ":")
    )
    for (group in groups) {
      rows <- seq.int(ignored_info$first[group[1L]],
                      ignored_info$last[group[1L]])
      values[cols[group]] <- .run_sig_over_noise_complete_matrix(
        work[rows, group, drop = FALSE],
        step,
        prob
      )
    }
  }

  fallback <- cols[!edge_only]
  if (length(fallback) > 0L) {
    values[fallback] <- vapply(fallback, function(i) {
      .run_sig_over_noise_vector(spectra[, i], step = step, prob = prob,
                                 na.rm = na.rm)
    }, FUN.VALUE = numeric(1))
  }

  values
}

.run_sig_over_noise_complete_matrix <- function(y, step, prob,
                                                batch_size = 5000L) {
  values <- rep(NA_real_, ncol(y))
  out_n <- nrow(y) - 2L * step + 1L
  if (out_n <= 0L) return(values)

  batches <- split(seq_len(ncol(y)),
                   ceiling(seq_len(ncol(y)) / batch_size))
  for (cols in batches) {
    roll <- y[seq_len(out_n), cols, drop = FALSE]
    if (step > 1L) {
      for (i in 2:step) {
        roll <- pmax(roll, y[i:(i + out_n - 1L), cols, drop = FALSE])
      }
    }
    signal <- matrixStats::colMaxs(roll)
    roll[roll == 0] <- NA_real_
    noise <- as.numeric(matrixStats::colQuantiles(
      roll, probs = prob, na.rm = TRUE, drop = TRUE
    ))
    values[cols] <- signal/noise
  }

  values
}

.run_sig_over_noise_vector <- function(y, step, prob, na.rm) {
  if(length(y[!is.na(y)]) < step) {
    warning(paste0("Need at least ", step, " intensity values to calculate ",
                   "the signal or noise values accurately with ",
                   "run_sig_over_noise; returning NA"), call. = FALSE)
    return(NA_real_)
  }
  rolling_max <- frollapply(y[!is.na(y)], step, max)
  rolling_max[(length(rolling_max) - (step-1)):length(rolling_max)] <- NA
  signal <- max(rolling_max, na.rm = na.rm)
  noise <- quantile(rolling_max[rolling_max != 0], probs = prob,
                    na.rm = na.rm)
  signal/noise
}

.col_sd <- function(y, na.rm = TRUE) {
  if (!isTRUE(na.rm) && anyNA(y)) {
    missing <- colSums(is.na(y)) > 0L
  } else {
    missing <- rep(FALSE, ncol(y))
  }
  n <- if (isTRUE(na.rm)) colSums(!is.na(y)) else rep(nrow(y), ncol(y))
  sums <- colSums(y, na.rm = na.rm)
  sums_sq <- colSums(y^2, na.rm = na.rm)
  out <- sqrt((sums_sq - (sums^2 / n)) / (n - 1L))
  out[n < 2L | missing] <- NA_real_
  out
}
