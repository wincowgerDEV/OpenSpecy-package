#' @rdname process_spec
#' @title Process Spectra
#'
#' @description
#' \code{process_spec()} is a monolithic wrapper function for all spectral
#' processing steps. Intensity operations automatically use
#' \code{\link{manage_na}()} when spectra contain missing values and run the
#' underlying functions directly otherwise. Processing attributes are updated
#' automatically.
#'
#' @param x an \code{OpenSpecy} object.
#' @param active logical; indicating whether to perform processing.
#' If \code{TRUE}, the processing steps will be applied.
#' If \code{FALSE}, the original data will be returned.
#' @param adj_intens logical; describing whether to adjust the intensity units.
#' @param adj_intens_args named list of arguments passed to
#' \code{\link{adj_intens}()}.
#' @param conform_spec logical; whether to conform the spectra to a new
#' wavenumber range and resolution.
#' @param conform_spec_args named list of arguments passed to
#' \code{\link{conform_spec}()}.
#' @param restrict_range logical; indicating whether to restrict the wavenumber
#' range of the spectra.
#' @param restrict_range_args named list of arguments passed to
#' \code{\link{restrict_range}()}.
#' @param flatten_range logical; indicating whether to flatten the range around
#' the carbon dioxide region.
#' @param flatten_range_args named list of arguments passed to
#' \code{\link{flatten_range}()}.
#' @param smooth_intens logical; indicating whether to apply a smoothing filter
#' to the spectra.
#' @param smooth_intens_args named list of arguments passed to
#' \code{\link{smooth_intens}()}.
#' @param subtr_baseline logical; indicating whether to subtract the baseline
#' from the spectra.
#' @param subtr_baseline_args named list of arguments passed to
#' \code{\link{subtr_baseline}()}.
#' @param make_rel logical; if \code{TRUE} spectra are automatically normalized
#' with \code{\link{make_rel}()}.
#' @param make_rel_args named list of arguments passed to
#' \code{\link{make_rel}()}.
#' @param correct_spike logical; whether to correct isolated impulse artifacts
#' before conforming, restricting, or otherwise processing spectra.
#' @param correct_spike_args named list of arguments passed to
#' \code{\link{correct_spike}()}.
#' @param \ldots further arguments passed to subfunctions.
#'
#' @return
#' \code{process_spec()} returns an \code{OpenSpecy} object with processed
#' spectra based on the specified parameters.
#'
#' @examples
#' data("raman_hdpe")
#' plot(raman_hdpe)
#'
#' # Process spectra with range restriction and baseline subtraction
#' process_spec(raman_hdpe,
#'              restrict_range = TRUE,
#'              restrict_range_args = list(min = 500, max = 3000),
#'              subtr_baseline = TRUE,
#'              subtr_baseline_args = list(type = "polynomial",
#'                                         polynomial = 8)) |>
#'   plot()
#'
#' # Process spectra with smoothing and derivative
#' process_spec(raman_hdpe,
#'              smooth_intens = TRUE,
#'              smooth_intens_args = list(
#'                polynomial = 3,
#'                window = 11,
#'                derivative = 1
#'                )
#'              ) |>
#'   plot()
#'
#' @export
process_spec <- function(x, ...) {
  UseMethod("process_spec")
}

#' @rdname process_spec
#'
#' @export
process_spec.default <- function(x, ...) {
  stop("object 'x' needs to be of class 'OpenSpecy'")
}

#' @rdname process_spec
#'
#' @export
process_spec.OpenSpecy <- function(x, active = TRUE,
                                   adj_intens = FALSE,
                                   adj_intens_args = list(
                                     type = "none"
                                     ),
                                   conform_spec = TRUE,
                                   conform_spec_args = list(
                                     range = NULL, res = 5, type = "interp"
                                     ),
                                   restrict_range = FALSE,
                                   restrict_range_args = list(
                                     min = 0, max = 6000
                                     ),
                                   flatten_range = FALSE,
                                   flatten_range_args = list(
                                     min = 2200, max = 2420
                                     ),
                                   subtr_baseline = FALSE,
                                   subtr_baseline_args = list(
                                     type = "polynomial", degree = 8,
                                     raw = FALSE, baseline = NULL),
                                   smooth_intens = TRUE,
                                   smooth_intens_args = list(
                                     polynomial = 3, window = 11,
                                     derivative = 1, abs = TRUE),
                                    make_rel = TRUE,
                                    make_rel_args = list(
                                        na.rm = TRUE),
                                    correct_spike = FALSE,
                                    correct_spike_args = list(),
                                    ...) {
  x <- as_OpenSpecy(x)
  na_plan <- NULL

  apply_intensity_step <- function(x, fun, args = list()) {
    if (is.null(na_plan) || !identical(na_plan$dim, dim(x$spectra))) {
      na_plan <<- .intensity_na_plan(x$spectra)
    }
    processed <- .process_intensity_step(x, fun, args, na_plan = na_plan)
    if (identical(fun, "smooth_intens")) {
      protected <- .protect_internal_sg_gaps(processed, na_plan, args)
      processed <- protected$x
      if (protected$changed) {
        na_plan <<- .intensity_na_plan(processed$spectra)
      }
    }
    processed
  }

  if(active) {
    if(correct_spike) {
      x <- do.call("correct_spike", c(list(x), correct_spike_args))
    }
    if(adj_intens) {
      args <- utils::modifyList(list(make_rel = FALSE), adj_intens_args)
      x <- apply_intensity_step(x, "adj_intens", args)
      intensity_type <- if (is.null(args$type)) "none" else args$type
      if (!identical(intensity_type, "none")) {
        attr(x, "intensity_unit") <- "absorbance"
      }
    }
    if(conform_spec) {
      x <- do.call("conform_spec", c(list(x), conform_spec_args))
      na_plan <- NULL
    }
    if(restrict_range) {
      x <- do.call("restrict_range",
                   c(list(x), utils::modifyList(list(make_rel = FALSE),
                                                restrict_range_args)))
      na_plan <- NULL
    }
    if(flatten_range) {
      args <- utils::modifyList(list(make_rel = FALSE), flatten_range_args)
      x <- apply_intensity_step(x, "flatten_range", args)
    }
    if(subtr_baseline) {
      args <- utils::modifyList(list(make_rel = FALSE), subtr_baseline_args)
      x <- apply_intensity_step(x, "subtr_baseline", args)
      attr(x, "baseline") <- "nobaseline"
    }
    if(smooth_intens) {
      args <- utils::modifyList(list(make_rel = FALSE), smooth_intens_args)
      x <- apply_intensity_step(x, "smooth_intens", args)
      derivative <- if (is.null(args$derivative)) 1 else args$derivative
      attr(x, "derivative_order") <- as.character(derivative)
    }
    if(make_rel) {
      x <- apply_intensity_step(x, "make_rel", make_rel_args)
    }
  }

  return(x)
}

.intensity_na_plan <- function(spectra) {
  # A complete map needs no full-size logical mask.
  if (anyNA(spectra)) {
    ignored <- is.na(spectra)
    na_cols <- colSums(ignored) > 0L
  } else {
    na_cols <- rep(FALSE, ncol(spectra))
  }
  missing_cols <- unname(which(na_cols))
  ignored_info <- NULL
  internal_ignored <- NULL
  lead_tail_only <- TRUE
  if (length(missing_cols)) {
    missing_mask <- ignored[, missing_cols, drop = FALSE]
    boundary_info <- .spectra_ignore_info_from_mask(
      missing_mask, lead_tail_only = TRUE
    )
    internal_ignored <- missing_mask & !boundary_info$ignored
    lead_tail_only <- !any(internal_ignored)
    ignored_info <- if (lead_tail_only) {
      boundary_info
    } else {
      .spectra_ignore_info_from_mask(
        missing_mask, lead_tail_only = FALSE
      )
    }
  }
  list(
    dim = dim(spectra),
    has_na = any(na_cols),
    complete_cols = unname(which(!na_cols)),
    missing_cols = missing_cols,
    ignored_info = ignored_info,
    internal_ignored = internal_ignored,
    lead_tail_only = lead_tail_only
  )
}

.protect_internal_sg_gaps <- function(x, na_plan, args) {
  internal <- na_plan$internal_ignored
  type <- if (is.null(args$type)) "sg" else args$type
  if (isTRUE(na_plan$lead_tail_only) || is.null(internal) ||
      !any(internal) || !identical(type, "sg")) {
    return(list(x = x, changed = FALSE))
  }

  window <- if (is.null(args$window)) 11L else as.integer(args$window)
  radius <- floor(window / 2L)
  protected <- internal
  if (radius > 0L && nrow(internal) > 1L) {
    for (offset in seq_len(min(radius, nrow(internal) - 1L))) {
      protected[(offset + 1L):nrow(internal), ] <-
        protected[(offset + 1L):nrow(internal), ] |
        internal[seq_len(nrow(internal) - offset), ]
      protected[seq_len(nrow(internal) - offset), ] <-
        protected[seq_len(nrow(internal) - offset), ] |
        internal[(offset + 1L):nrow(internal), ]
    }
  }

  columns <- na_plan$missing_cols
  block <- as.matrix(x$spectra[, columns, drop = FALSE])
  changed <- any(protected & !is.na(block))
  block[protected] <- NA_real_
  x$spectra[, columns] <- block
  list(x = x, changed = changed)
}

.process_intensity_step <- function(x, fun, args = list(), na_plan = NULL) {
  if (is.null(na_plan)) na_plan <- .intensity_na_plan(x$spectra)
  if (!identical(na_plan$dim, dim(x$spectra))) {
    stop("'na_plan' dimensions do not match the spectra matrix", call. = FALSE)
  }
  if (!isTRUE(na_plan$has_na)) {
    return(do.call(fun, c(list(x), args)))
  }

  step <- function(value) {
    do.call(fun, c(list(value), args))
  }
  if (length(na_plan$complete_cols) == 0L) {
    return(.manage_na_ignore(
      x, fun = step, ignored_info = na_plan$ignored_info,
      lead_tail_only = na_plan$lead_tail_only
    ))
  }

  out <- x
  complete_cols <- na_plan$complete_cols
  missing_cols <- na_plan$missing_cols

  complete <- .subset_open_specy_columns(x, complete_cols)
  complete <- do.call(fun, c(list(complete), args))
  .check_intensity_step_shape(complete, x, complete_cols)
  out$spectra[, complete_cols] <- complete$spectra
  out <- .copy_open_specy_attributes(out, complete)

  missing <- .subset_open_specy_columns(x, missing_cols)
  missing <- .manage_na_ignore(
    missing, fun = step, ignored_info = na_plan$ignored_info,
    lead_tail_only = na_plan$lead_tail_only
  )
  .check_intensity_step_shape(missing, x, missing_cols)
  out$spectra[, missing_cols] <- missing$spectra
  out <- .copy_open_specy_attributes(out, missing)

  out
}

.subset_open_specy_columns <- function(x, cols) {
  out <- x
  out$spectra <- if (inherits(x$spectra, "OpenSpecyStagedMatrix")) {
    .lib_read_staged_matrix_block(x$spectra, cols)
  } else {
    x$spectra[, cols, drop = FALSE]
  }
  out$metadata <- data.table::copy(x$metadata[cols, ])
  out
}

.check_intensity_step_shape <- function(processed, original, cols) {
  if (!identical(processed$wavenumber, original$wavenumber) ||
      !identical(dim(processed$spectra),
                 c(length(original$wavenumber), length(cols)))) {
    stop("Intensity processing steps must preserve the wavenumber axis and ",
         "spectra dimensions", call. = FALSE)
  }
  invisible(NULL)
}
