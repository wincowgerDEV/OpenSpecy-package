#' Correct detector stripes in an FTIR raster
#'
#' @description
#' Estimates and removes additive spectral patterns that repeat every 16
#' acquisition columns. For weaker stripes, the fit uses background candidates
#' outside a six-pixel buffer around strong detections.
#'
#' @param x An `OpenSpecy` raster in native acquisition coordinates and
#'   absorbance units. Supply spectra before smoothing or spatial resampling.
#'
#' @details
#' The detector screen uses Gaussian-smoothed spectra in 800–2200 and
#' 2420–3200 cm^-1. It looks for repeated column-phase differences among pixels
#' with high SNiff and negative Signal Times Noise. The background-aware
#' screen requires the pattern to agree in both halves of the raster. If a
#' widespread background spectrum remains after the phase fit, the correction
#' also removes its shared spectral shape when the two halves agree. The
#' shared subtraction leaves the mean intensity in the screening windows
#' unchanged after smoothing.
#'
#' The returned spectra are corrected at their original resolution, before
#' smoothing. Rasters with no qualifying pattern or insufficient fit support,
#' nonspatial spectra, and incomplete or irregular grids are returned
#' unchanged. The period is for acquisitions with a 16-column readout pattern.
#'
#' @return An `OpenSpecy` object with its original wavenumbers, spatial
#'   coordinates, and metadata.
#' @seealso [automate_particle_analysis()], [sig_noise()]
#' @export
correct_ftir_stripes <- function(x) {
  if (!is_OpenSpecy(x)) {
    stop("'x' must be an OpenSpecy object.", call. = FALSE)
  }
  x <- as_OpenSpecy(x, compute_file_id = FALSE)
  grid <- .ftir_stripe_grid(x)
  bands <- which((x$wavenumber >= 800 & x$wavenumber <= 2200) |
                   (x$wavenumber >= 2420 & x$wavenumber <= 3200))
  if (is.null(grid) || length(bands) < 5L) return(x)

  preview <- .ftir_stripe_scores(x, grid, bands)
  offset <- .ftir_stripe_fit(x, grid, bands, preview)
  if (is.null(offset)) return(x)

  corrected <- x$spectra
  phase <- (seq_len(nrow(grid)) - 1L) %% 16L + 1L
  for (i in seq_len(16L)) {
    columns <- as.vector(grid[phase == i, , drop = FALSE])
    corrected[, columns] <- sweep(corrected[, columns, drop = FALSE], 1L,
                                   offset[, i], "-")
  }
  x$spectra <- corrected
  x
}

.ftir_stripe_grid <- function(x) {
  md <- x$metadata
  if (!all(c("x", "y", "col_id") %in% names(md)) ||
      !is.numeric(md$x) || !is.numeric(md$y) ||
      is.null(colnames(x$spectra)) ||
      any(!is.finite(md$x)) || any(!is.finite(md$y))) return(NULL)
  index <- match(colnames(x$spectra), md$col_id)
  if (anyNA(index) || anyDuplicated(index)) return(NULL)
  xx <- md$x[index]
  yy <- md$y[index]
  axes <- lapply(list(xx, yy), function(a) sort(unique(a)))
  nx <- length(axes[[1L]])
  ny <- length(axes[[2L]])
  if (nx < 48L || ny < 32L || nx * ny != length(index) ||
      anyDuplicated(data.frame(xx, yy))) return(NULL)
  regular <- vapply(axes, function(a) {
    intervals <- diff(a)
    all(abs(intervals - intervals[1L]) <= 1e-6 * intervals[1L])
  }, logical(1))
  if (!all(regular)) return(NULL)
  matrix(order(yy, xx), nrow = nx, ncol = ny)
}

.ftir_stripe_scores <- function(x, grid, bands, offset = NULL) {
  nx <- nrow(grid)
  ny <- ncol(grid)
  n_bands <- nrow(x$spectra)
  sniff <- legacy <- matrix(NA_real_, nx, ny)
  block_size <- max(1L, floor(2e6 / (nx * n_bands)))
  halo <- .gaussian_kernel_half_width(1)
  phase <- (seq_len(nx) - 1L) %% 16L + 1L
  for (first in seq.int(1L, ny, by = block_size)) {
    last <- min(ny, first + block_size - 1L)
    low <- max(1L, first - halo)
    high <- min(ny, last + halo)
    columns <- as.vector(grid[, low:high, drop = FALSE])
    block <- x$spectra[, columns, drop = FALSE]
    if (!is.null(offset)) {
      block <- block - offset[, rep(phase, high - low + 1L), drop = FALSE]
    }
    dim(block) <- c(n_bands, nx, high - low + 1L)
    block <- mmand::gaussianSmooth(block, sigma = rep(1, 3))
    values <- matrix(block[bands, , (first:last) - low + 1L, drop = FALSE],
                     nrow = length(bands))
    sniff[, first:last] <- .sniff_matrix(values, x$wavenumber[bands])
    legacy[, first:last] <- colMeans(values, na.rm = TRUE) *
      matrixStats::colSds(values, na.rm = TRUE, useNames = FALSE)
  }
  list(sniff = sniff, legacy = legacy)
}

.ftir_stripe_rates <- function(scores, cutoff, control, rows) {
  phase <- (seq_len(nrow(control)) - 1L) %% 16L + 1L
  sniff <- scores$sniff[, rows, drop = FALSE]
  legacy <- scores$legacy[, rows, drop = FALSE]
  usable <- control[, rows, drop = FALSE] & is.finite(sniff) & is.finite(legacy)
  hit <- usable & sniff > cutoff & legacy < 0
  totals <- rowsum(cbind(rowSums(usable), rowSums(hit)), phase)
  list(rates = totals[, 2L] / pmax(totals[, 1L], 1), counts = totals[, 1L])
}

.ftir_stripe_spread <- function(rates) {
  diff(stats::quantile(rates, c(.1, .9), names = FALSE))
}

.ftir_stripe_background <- function(legacy) {
  strong <- is.finite(legacy) & legacy > .01
  clear <- !strong
  nx <- nrow(clear)
  ny <- ncol(clear)
  for (dy in -5:5) {
    rows <- seq.int(max(1L, 1L - dy), min(ny, ny - dy))
    radius <- floor(sqrt(35 - dy^2))
    for (dx in seq.int(-radius, radius)) {
      cols <- seq.int(max(1L, 1L - dx), min(nx, nx - dx))
      clear[cols, rows] <- clear[cols, rows] & !strong[cols + dx, rows + dy]
    }
  }
  clear
}

.ftir_stripe_tiles <- function(spectra, grid, use_rows, control = NULL) {
  nx <- nrow(grid)
  valid <- seq_len(nx - nx %% 16L)
  sample_size <- min(length(use_rows), if (is.null(control)) 64L else 72L)
  sample_rows <- use_rows[1L + floor((seq_len(sample_size) - 1L) *
                                      length(use_rows) / sample_size)]
  tiles <- matrix(grid[valid, sample_rows, drop = FALSE], nrow = 16L)
  if (!is.null(control)) {
    blank <- matrix(control[valid, sample_rows, drop = FALSE], nrow = 16L)
    tiles <- tiles[, colSums(blank) == 16L, drop = FALSE]
  }
  if (!ncol(tiles)) return(NULL)
  finite <- vapply(seq_len(ncol(tiles)), function(i) {
    all(is.finite(spectra[, tiles[, i], drop = FALSE]))
  }, logical(1))
  tiles <- tiles[, finite, drop = FALSE]
  if (ncol(tiles) < 32L) return(NULL)
  center <- vapply(seq_len(ncol(tiles)), function(i) {
    matrixStats::rowMedians(spectra[, tiles[, i], drop = FALSE], useNames = FALSE)
  }, numeric(nrow(spectra)))
  offset <- vapply(seq_len(16L), function(i) {
    matrixStats::rowMedians(spectra[, tiles[i, ], drop = FALSE] - center,
                            useNames = FALSE)
  }, numeric(nrow(spectra)))
  list(offset = offset - matrixStats::rowMedians(offset, useNames = FALSE),
       common = matrixStats::rowMedians(center, useNames = FALSE))
}

.ftir_stripe_shared_shape <- function(common) {
  # The 41-band quadratic fit uses polynomial extrapolation at the endpoints.
  if (length(common) < 41L) return(NULL)
  k <- -20:20
  design <- cbind(1, k, k^2)
  projector <- qr.solve(design, diag(length(k)))
  baseline <- as.numeric(stats::filter(common, projector[1L, ], sides = 2L))
  n <- length(common)
  baseline[1:20] <- (design %*% projector %*% common[1:41])[1:20]
  baseline[(n - 19L):n] <- (design %*% projector %*% common[(n - 40L):n])[22:41]
  common - baseline
}

.ftir_stripe_fit <- function(x, grid, bands, preview) {
  rows <- seq_len(ncol(grid))
  halves <- split(rows, rows > length(rows) %/% 2L)
  all_pixels <- matrix(TRUE, nrow(grid), ncol(grid))
  at30 <- .ftir_stripe_rates(preview, 30, all_pixels, rows)$rates
  if (max(at30) >= .5 && .ftir_stripe_spread(at30) >= .5) {
    return(.ftir_stripe_tiles(x$spectra, grid, rows)$offset)
  }

  control <- .ftir_stripe_background(preview$legacy)
  background_gate <- any(vapply(c(30, 40), function(cutoff) {
    pooled <- .ftir_stripe_rates(preview, cutoff, control, rows)$rates
    if (.ftir_stripe_spread(pooled) < .25) return(FALSE)
    a <- .ftir_stripe_rates(preview, cutoff, control, halves[[1L]])
    b <- .ftir_stripe_rates(preview, cutoff, control, halves[[2L]])
    min(a$counts, b$counts) >= 50 &&
      min(max(a$rates), max(b$rates)) >= .30 &&
      min(.ftir_stripe_spread(a$rates), .ftir_stripe_spread(b$rates)) >= .20 &&
      isTRUE(stats::cor(a$rates, b$rates) >= .85)
  }, logical(1)))
  if (!background_gate) {
    at40 <- .ftir_stripe_rates(preview, 40, all_pixels, rows)$rates
    if (max(at40) >= .5 && .ftir_stripe_spread(at40) >= .35) {
      return(.ftir_stripe_tiles(x$spectra, grid, rows)$offset)
    }
    return(NULL)
  }

  fit <- .ftir_stripe_tiles(x$spectra, grid, rows, control)
  if (is.null(fit)) return(NULL)
  broad <- function(scores) {
    all(vapply(halves, function(half) {
      stats::median(.ftir_stripe_rates(scores, 40, control, half)$rates) >= .50
    }, logical(1)))
  }
  if (!broad(preview) || !broad(.ftir_stripe_scores(x, grid, bands, fit$offset))) {
    return(fit$offset)
  }
  shared <- .ftir_stripe_shared_shape(fit$common)
  if (is.null(shared)) return(fit$offset)
  templates <- lapply(halves, function(half) {
    half_fit <- .ftir_stripe_tiles(x$spectra, grid, half, control)
    if (!is.null(half_fit)) .ftir_stripe_shared_shape(half_fit$common)
  })
  if (any(vapply(templates, is.null, logical(1))) ||
      min(vapply(templates, stats::sd, numeric(1))) <= 0 ||
      !isTRUE(stats::cor(templates[[1L]], templates[[2L]]) >= .90)) return(fit$offset)

  smoothed <- mmand::gaussianSmooth(array(shared), sigma = 1)
  fit$offset + shared - mean(smoothed[bands])
}
