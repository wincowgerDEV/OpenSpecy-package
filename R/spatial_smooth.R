#' @title Spatial Smoothing of OpenSpecy Objects
#'
#' @description
#' Applies spatial smoothing to an `OpenSpecy` object using a Gaussian filter.
#'
#' @param x an `OpenSpecy` object.
#' @param sigma a numeric vector specifying the standard deviations for the
#' Gaussian kernel in the x and y dimensions, respectively.
#' @param \dots further arguments passed to or from other methods.
#'
#' @details
#' This function performs spatial smoothing on the spectral data in an `OpenSpecy` object.
#' It assumes that the spatial coordinates are provided in the `metadata` element of the object,
#' specifically in the `x` and `y` columns, and that there is a `col_id` column in `metadata` that
#' matches the column names in the `spectra` matrix.
#'
#' @return
#' An `OpenSpecy` object with smoothed spectra.
#'
#' @author
#' Win Cowger
#'
#' @seealso
#' \code{\link{as_OpenSpecy}()}, \code{\link[mmand]{gaussianSmooth}()}
#'
#' @importFrom mmand gaussianSmooth
#' @export
spatial_smooth <- function(x, sigma = c(1, 1, 1), ...) {
    # Check that x is an OpenSpecy object
    if (!inherits(x, "OpenSpecy")) {
        stop("x must be an OpenSpecy object.", call. = FALSE)
    }
    x <- as_OpenSpecy(x)
    
    # Check that metadata contains 'x', 'y', and 'col_id'
    if (is.null(x$metadata) || !all(c("x", "y", "col_id") %in% names(x$metadata))) {
        stop("The OpenSpecy object must have 'x', 'y', and 'col_id' columns in its metadata.", call. = FALSE)
    }
    
    #Avoid data.table notes
    col_id <- y <- NULL
    
    # Extract wavenumbers and spectra
    wavenumbers <- x$wavenumber
    spectra <- x$spectra
    
    # Extract coordinates and ensure they are numeric
    coords <- x$metadata[, list(col_id = col_id, x = x, y = y)]
    #coords[, `:=`(x = as.numeric(x), y = as.numeric(y))]
    
    # Ensure that 'col_id's in metadata match column names in 'spectra'
    if (!all(coords$col_id %in% colnames(spectra))) {
        stop("Not all 'col_id's in metadata match column names in spectra.", call. = FALSE)
    }
    coords <- coords[match(colnames(spectra), coords$col_id)]
    
    # Get unique x, y, and wavenumber values
    x_vals <- sort(unique(coords$x))
    y_vals <- sort(unique(coords$y))
    z_vals <- wavenumbers  # wavenumbers are already sorted
    
    nx <- length(x_vals)
    ny <- length(y_vals)
    
    # Map x, y, and wavenumber to indices
    x_idx <- match(coords$x, x_vals)
    y_idx <- match(coords$y, y_vals)
    spectra_smoothed <- .smooth_map_blocks(spectra, x_idx, y_idx, nx, ny, sigma)

    # Create new OpenSpecy object with smoothed spectra
    x_smoothed <- as_OpenSpecy(
        x = z_vals,
        spectra = spectra_smoothed,
        metadata = x$metadata,
        session_id = TRUE
    )
    x_smoothed <- .copy_open_specy_attributes(x_smoothed, x)
    
    return(x_smoothed)
}

.smooth_map_blocks <- function(spectra, x_idx, y_idx, nx, ny, sigma,
                               max_values = 2^23) {
    nz <- nrow(spectra)
    # One index per pixel instead of three per intensity. Repeated cells
    # keep the last spectrum, as with the original array assignment.
    cells <- x_idx + (y_idx - 1) * nx
    plane <- as.double(nx) * ny
    width <- max(1L, floor(max_values / plane))
    halo <- if (length(sigma) == 3L) .gaussian_kernel_half_width(sigma[3L]) else 0L
    spectra_smoothed <- matrix(NA_real_, nrow = nz, ncol = ncol(spectra),
                               dimnames = list(NULL, colnames(spectra)))
    for (start in seq.int(1L, nz, by = width)) {
        end <- min(nz, start + width - 1L)
        # Include the full support of the spectral kernel at each seam.
        bands <- seq.int(max(1L, start - halo), min(nz, end + halo))
        arr <- matrix(NA_real_, nrow = plane, ncol = length(bands))
        arr[cells, ] <- t(spectra[bands, , drop = FALSE])
        dim(arr) <- c(nx, ny, length(bands))
        smoothed <- .smooth_dense_cube(arr, sigma)
        dim(smoothed) <- c(plane, length(bands))
        core <- (start:end) - bands[1L] + 1L
        spectra_smoothed[start:end, ] <- t(smoothed[cells, core, drop = FALSE])
    }

    spectra_smoothed
}

.smooth_dense_cube <- function(arr, sigma) {
    # For complete grids each gaussian axis is a normalized convolution.
    # Pad individual lines so neighboring rows never bleed into each other.
    if (length(sigma) != 3L || any(!is.finite(sigma) | sigma <= 0) ||
        !all(is.finite(arr))) return(mmand::gaussianSmooth(arr, sigma))
    for (sd in sigma) {
        dims <- dim(arr)
        n <- dims[1L]
        kernel <- as.numeric(mmand::gaussianKernel(sd, normalised = TRUE))
        pad <- (length(kernel) - 1L) %/% 2L
        rows <- pad + seq_len(n)
        lines <- matrix(0, n + 2L * pad, prod(dims[-1L]))
        lines[rows, ] <- arr
        out <- as.numeric(stats::filter(as.vector(lines), kernel, sides = 2L))
        dim(out) <- dim(lines)
        # At the outer edge mmand normalizes by the weights in bounds.
        weights <- stats::filter(c(rep(0, pad), rep(1, n), rep(0, pad)), kernel)
        arr <- out[rows, , drop = FALSE] / as.numeric(weights)[rows]
        dim(arr) <- dims
        arr <- aperm(arr, c(2L, 3L, 1L))
    }
    arr
}
