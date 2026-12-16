#' @rdname as_OpenSpecy
#'
#' @title Create \code{OpenSpecy} objects
#'
#' @description
#' Functions to check if an object is an OpenSpecy, or coerce it if
#' possible.
#'
#' @param x depending on the method, a list with all OpenSpecy parameters,
#' a vector with the wavenumbers for all spectra, or a data.frame with a full
#' spectrum in the classic Open Specy format.
#' @param spectra spectral intensities formatted as a matrix with one column
#' per spectrum.
#' @param metadata metadata for each spectrum with one row per spectrum,
#' see details.
#' @param attributes a list of attributes describing critical aspects for interpreting the spectra.
#' see details.
#' @param coords spatial coordinates for the spectra.
#' @param session_id logical. Whether to add a session ID to the metadata.
#' The session ID is based on current session info so metadata of the same
#' spectra will not return equal if session info changes. Sometimes that is
#' desirable.
#' @param compute_file_id logical. Whether to add a file ID hash to metadata
#' when one is not already present.
#' @param colnames names of the wavenumber column and spectra column, makes
#' assumptions based on column names or placement if \code{NULL}.
#' @param n number of spectra to generate the spatial coordinate grid with.
#' @param comma_decimal logical(1) whether commas may represent decimals. 
#' @param \ldots additional arguments passed to submethods.
#'
#' @details
#' \code{as_OpenSpecy()} converts spectral datasets to a three part list;
#' the first with a vector of the wavenumbers of the spectra,
#' the second with a matrix of all spectral intensities ordered as
#' columns,
#' the third item is another \code{data.table} with any metadata the user
#' provides or is harvested from the files themselves.
#'
#' The \code{metadata} argument may contain a named list with the following
#' details (\code{*} = minimum recommended).
#'
#' \describe{
#'   \item{`file_name*`}{The file name, defaults to
#'   \code{\link[base]{basename}()} if not specified}
#'   \item{`user_name*`}{User name, e.g. "Win Cowger"}
#'   \item{`contact_info`}{Contact information, e.g. "1-513-673-8956,
#'   wincowger@@gmail.com"}
#'   \item{`organization`}{Affiliation, e.g. "University of California,
#'   Riverside"}
#'   \item{`citation`}{Data citation, e.g. "Primpke, S., Wirth, M., Lorenz, C.,
#'   & Gerdts, G. (2018). Reference database design for the automated analysis
#'   of microplastic samples based on Fourier transform infrared (FTIR)
#'   spectroscopy. \emph{Analytical and Bioanalytical Chemistry}.
#'   \doi{10.1007/s00216-018-1156-x}"}
#'   \item{`spectrum_type*`}{Raman or FTIR}
#'   \item{`spectrum_identity*`}{Material/polymer analyzed, e.g.
#'   "Polystyrene"}
#'   \item{`material_form`}{Form of the material analyzed, e.g. textile fiber,
#'   rubber band, sphere, granule }
#'   \item{`common_use`}{Curated predominant global end-market: consumer,
#'   industrial, mixed, or missing. Review evidence may be quantitative mass
#'   shares or a cited qualitative application source }
#'   \item{`material_phase`}{Phase of the material analyzed (liquid, gas, solid) }
#'   \item{`material_producer`}{Producer of the material analyzed, e.g. Dow }
#'   \item{`material_purity`}{Purity of the material analyzed, e.g. 99.98%}
#'   \item{`material_quality`}{Quality of the material analyzed, e.g.
#'   consumer product, manufacturer material, analytical standard,
#'   environmental sample }
#'   \item{`material_color`}{Color of the material analyzed,
#'   e.g. blue, #0000ff, (0, 0, 255) }
#'   \item{material_other}{Other material description, e.g. 5 µm diameter
#'   fibers, 1 mm spherical particles }
#'   \item{`cas_number`}{CAS number, e.g. 9003-53-6 }
#'   \item{`instrument_used`}{Instrument used, e.g. Horiba LabRam }
#'   \item{instrument_accessories}{Instrument accessories, e.g.
#'   Focal Plane Array, CCD}
#'   \item{`instrument_mode`}{Instrument modes/settings, e.g.
#'   transmission, reflectance }
#'   \item{`intensity_units*`}{Units of the intensity values for the spectrum,
#'   e.g. transmittance, reflectance, absorbance,
#'   `W m^-2 sr^-1 (cm^-1)^-1` for calibrated spectral radiance, or
#'   emissivity }
#'   \item{`radiance_level`}{Radiometric measurement level when applicable,
#'   e.g. `surface_leaving` for calibrated thermal-emission spectra }
#'   \item{`radiometric_calibration`}{Description or identifier for the
#'   absolute radiometric calibration when applicable }
#'   \item{`spectral_resolution`}{Spectral resolution, e.g. 4/cm }
#'   \item{`laser_light_used`}{Wavelength of the laser/light used, e.g.
#'   785 nm }
#'   \item{`number_of_accumulations`}{Number of accumulations, e.g 5 }
#'   \item{`total_acquisition_time_s`}{Total acquisition time (s), e.g. 10 s}
#'   \item{`data_processing_procedure`}{Data processing procedure,
#'   e.g. spikefilter, baseline correction, none }
#'   \item{`level_of_confidence_in_identification`}{Level of confidence in
#'   identification, e.g. 99% }
#'   \item{`other_info`}{Other information }
#'   \item{`license`}{The license of the shared spectrum; defaults to
#'   \code{"CC BY-NC"} (see \url{https://creativecommons.org/licenses/by-nc/4.0/}
#'   for details). Any other creative commons license is allowed, for example,
#'   CC0 or CC BY}
#'   \item{`session_id`}{A unique user and session identifier; populated
#'   automatically with \code{paste(digest(Sys.info()), digest(sessionInfo()),
#'   sep = "/")}}
#'   \item{`file_id`}{A unique file identifier; populated automatically
#'   with \code{digest(object[c("wavenumber", "spectra")])}}
#' }
#'
#' The \code{attributes} argument may contain a named list with the following
#' details, when set, they will be used to automate transformations and warning messages:
#'
#' \describe{
#'   \item{`intensity_unit`}{supported options include `"absorbance"`,
#'   `"transmittance"`, `"reflectance"`,
#'   `"W m^-2 sr^-1 (cm^-1)^-1"`, or `"emissivity"`}
#'   \item{`derivative_order`}{supported options include `"0"`, `"1"`, or
#'   `"2"`}
#'   \item{`baseline`}{supported options include `"raw"` or `"nobaseline"`}
#'   \item{`spectra_type`}{supported options include `"ftir"` or `"raman"`}
#'   \item{`visual_image`}{optional visual-image metadata created by
#'   \code{\link{add_visual_image}()}}
#' }
#'
#'
#' @return
#' \code{as_OpenSpecy()} and \code{OpenSpecy()} returns three part lists
#' described in details.
#' \code{is_OpenSpecy()} returns \code{TRUE} if the object is an OpenSpecy and
#' \code{FALSE} if not.
#' \code{gen_grid()} returns a \code{data.table} with \code{x} and \code{y}
#' coordinates to use for generating a spatial grid for the spectra if one is
#' not specified in the data.
#'
#' @examples
#' data("raman_hdpe")
#'
#' # Inspect the spectra
#' raman_hdpe # see how OpenSpecy objects print.
#' raman_hdpe$wavenumber # look at just the wavenumbers of the spectra.
#' raman_hdpe$spectra # look at just the spectral intensities matrix.
#' raman_hdpe$metadata # look at just the metadata of the spectra.
#'
#' # Creating a list and transforming to OpenSpecy
#' as_OpenSpecy(list(wavenumber = raman_hdpe$wavenumber,
#'                   spectra = raman_hdpe$spectra,
#'                   metadata = raman_hdpe$metadata[,-c("x", "y")]))
#'
#' # If you try to produce an OpenSpecy using an OpenSpecy it will just return
#' # the same object.
#' as_OpenSpecy(raman_hdpe)
#'
#' # Creating an OpenSpecy from a data.frame
#' as_OpenSpecy(x = data.frame(wavenumber = raman_hdpe$wavenumber,
#'                             spectra = raman_hdpe$spectra[, "intensity"]))
#'
#' # Test that the spectrum is formatted as an OpenSpecy object.
#' is_OpenSpecy(raman_hdpe)
#' is_OpenSpecy(raman_hdpe$spectra)
#'
#' @author
#' Zacharias Steinmetz, Win Cowger
#'
#' @seealso
#' \code{\link{read_spec}()} for reading \code{OpenSpecy} objects.
#'
#' @importFrom data.table as.data.table is.data.table
#' @importFrom digest digest
#' @importFrom utils sessionInfo
#' @importFrom stats ave
#' @export
as_OpenSpecy <- function(x, ...) {
  UseMethod("as_OpenSpecy")
}

.spectra_colnames <- function(spectra) {
  nms <- colnames(spectra)
  if (is.null(nms)) nms <- names(spectra)
  if (is.null(nms)) nms <- paste0("V", seq_len(ncol(spectra)))
  nms
}

.as_spectra_matrix <- function(spectra, comma_decimal = FALSE,
                               message_conversion = FALSE) {
  from_data_table <- is.data.table(spectra)

  if (!inherits(spectra, c("data.frame", "matrix")))
    stop("'spectra' must inherit from data.frame or matrix", call. = F)

  if (is.null(dim(spectra)) || length(dim(spectra)) != 2L)
    stop("'spectra' must be a two-dimensional object", call. = F)

  nms <- .spectra_colnames(spectra)
  if (length(unique(nms)) != ncol(spectra))
    stop("column names in 'spectra' must be unique", call. = F)

  if (comma_decimal) {
    comma_number <- "^[0-9]+,[0-9]+$"
    if (is.matrix(spectra)) {
      vals <- as.vector(spectra)
      vals <- vals[!is.na(vals)]
      if (length(vals) > 0 && all(grepl(comma_number, vals))) {
        spectra <- matrix(as.numeric(gsub(",", ".", spectra)),
                          nrow = nrow(spectra),
                          ncol = ncol(spectra),
                          dimnames = dimnames(spectra))
      }
    } else if (all(vapply(spectra, function(x) {
      vals <- x[!is.na(x)]
      length(vals) > 0 && all(grepl(comma_number, vals))
    }, FUN.VALUE = logical(1)))) {
      spectra[] <- lapply(spectra, function(x) as.numeric(gsub(",", ".", x)))
    }
  }

  if (inherits(spectra, "data.frame")) {
    numeric_cols <- vapply(spectra, function(x) {
      is.numeric(x) || is.complex(x) || is.logical(x)
    }, FUN.VALUE = logical(1))

    if (!all(numeric_cols))
      stop("all columns of 'spectra' must be numeric, complex, or logical",
           call. = F)

    spectra <- as.matrix(spectra)
  } else if (!is.numeric(spectra) && !is.complex(spectra) &&
             !is.logical(spectra)) {
    stop("'spectra' matrix must be numeric, complex, or logical", call. = F)
  }

  # Even assigning existing dimnames can duplicate a shared map matrix.
  if (!is.complex(spectra) && !is.double(spectra)) storage.mode(spectra) <- "double"
  if (!identical(colnames(spectra), nms)) colnames(spectra) <- nms
  if (!is.null(rownames(spectra))) rownames(spectra) <- NULL

  if (from_data_table && message_conversion)
    message("The OpenSpecy 'spectra' item was stored as a data.table; ",
            "converting it to the current matrix format with spectra in columns.")

  spectra
}

.matrix_adj_neg <- function(x, na.rm = FALSE) {
  mins <- matrixStats::colMins(x, na.rm = na.rm)
  adjust <- mins < 1
  adjust[is.na(adjust)] <- FALSE
  if (!any(adjust)) return(x)

  out <- x
  out[, adjust] <- abs(sweep(out[, adjust, drop = FALSE],
                             2L, mins[adjust], "+")) + 1
  out
}

.matrix_mean_replace <- function(x, na.rm = TRUE) {
  loc <- is.na(x)
  if (!any(loc)) return(x)

  means <- colMeans(x, na.rm = na.rm)
  idx <- which(loc, arr.ind = TRUE)
  x[idx] <- means[idx[, "col"]]
  x
}

.apply_spectra <- function(spectra, FUN, ..., value_length = nrow(spectra)) {
  FUN <- match.fun(FUN)
  out <- vapply(seq_len(ncol(spectra)), function(i) {
    as.numeric(FUN(spectra[, i], ...))
  }, FUN.VALUE = numeric(value_length))
  colnames(out) <- colnames(spectra)
  out
}

#' @rdname as_OpenSpecy
#'
#' @export
as_OpenSpecy.OpenSpecy <- function(x, session_id = FALSE,
                                   compute_file_id = TRUE, ...) {
  if (!is.matrix(x$spectra)) {
    x$spectra <- .as_spectra_matrix(x$spectra, message_conversion = FALSE)
  }

  if(session_id)
    x$metadata$session_id <- paste(digest(Sys.info()),
                                   digest(sessionInfo()),
                                   sep = "/")
  if(isTRUE(compute_file_id) && !c("file_id") %in% names(x$metadata))
    x$metadata$file_id = digest(x[c("wavenumber", "spectra")])

  return(x)
}

#' @rdname as_OpenSpecy
#'
#' @export
as_OpenSpecy.list <- function(x, ...) {
  do.call("as_OpenSpecy", unname(x))
}

#' @rdname as_OpenSpecy
#'
#' @export
as_OpenSpecy.hyperSpec <- function(x, ...) {
  do.call("as_OpenSpecy", list(x = x@wavelength,
                               spectra = t(x$spc), ...))
}

#' @rdname as_OpenSpecy
#'
#' @export
as_OpenSpecy.data.frame <- function(x, colnames = list(wavenumber = NULL,
                                                       spectra = NULL), ...) {
  x <- as.data.table(x)

  # Try to find spectral data
  if (is.null(colnames$wavenumber)) {
    if (any(grepl("wav", ignore.case = T, names(x)))) {
      if (length(grep("wav", ignore.case = T, names(x))) > 1L)
        message("Ambiguous column names: taking 'wavenumber' data from the",
                " first column; use 'colnames' to supply user-defined columns",
                call. = F)
      wavenumber <- x[[grep("wav", ignore.case = T, names(x))[1L]]]
      wn <- names(x)[grep("wav", ignore.case = T, names(x))]
    } else {
      message("Ambiguous column names: taking 'wavenumber' data from the",
              " first column; use 'colnames' to supply user-defined columns",
              call. = F)
      wavenumber <- x[[1L]]
      wn <- names(x)[1L]
    }
  } else {
    wavenumber <- x[[colnames$wavenumber]]
    wn <- colnames$wavenumber
  }

  if (is.null(colnames$spectra)) {
    if (any(grep("(transmit.*)|(reflect.*)|(abs.*)|(intens.*)", ignore.case = T,
                 names(x)))) {
      spectra <- x[, grepl("(transmit.*)|(reflect.*)|(abs.*)|(intens.*)",
                           ignore.case = T, names(x)), with = F]
    } else {
      message("Ambiguous column names: taking 'spectra' data from all but the",
              " 'wavenumber' column; use 'colnames' to supply user-defined",
              " columns", call. = F)
      spectra <- x[, -wn, with = F]
    }
  } else {
    spectra <- x[, colnames$spectra, with = F]
  }

  do.call("as_OpenSpecy",
          list(x = wavenumber, spectra = spectra, ...))
}

#' @rdname as_OpenSpecy
#'
#' @export
as_OpenSpecy.default <- function(x, spectra,
                                 metadata = list(
                                   file_name = NULL,
                                   user_name = NULL,
                                   contact_info = NULL,
                                   organization = NULL,
                                   citation = NULL,
                                   spectrum_type = NULL,
                                   spectrum_identity = NULL,
                                   material_form = NULL,
                                   material_phase = NULL,
                                   material_producer = NULL,
                                   material_purity = NULL,
                                   material_quality = NULL,
                                   material_color = NULL,
                                   material_other = NULL,
                                   cas_number = NULL,
                                   instrument_used = NULL,
                                   instrument_accessories = NULL,
                                   instrument_mode = NULL,
                                   intensity_units = NULL,
                                   spectral_resolution = NULL,
                                   laser_light_used = NULL,
                                   number_of_accumulations = NULL,
                                   total_acquisition_time_s = NULL,
                                   data_processing_procedure = NULL,
                                   level_of_confidence_in_identification = NULL,
                                   other_info = NULL,
                                   license = "CC BY-NC"),
                                 attributes = list(
                                   intensity_unit = NULL,
                                   derivative_order = NULL,
                                   baseline = NULL,
                                   spectra_type = NULL,
                                   visual_image = NULL
                                 ),
                                 coords = "gen_grid",
                                 session_id = FALSE,
                                 compute_file_id = TRUE,
                                 comma_decimal = FALSE,
                                 ...) {
  if(comma_decimal){
    #Check wavenumbers for comma decimal format
    if(all(grepl("^[0-9]+,[0-9]+$", x))){
      x <- as.numeric(gsub(",",".", x))
    }
  }
  if (!is.numeric(x) || !is.vector(x))
    stop("'x' must be numeric vector", call. = F)
  spectra <- .as_spectra_matrix(spectra, comma_decimal = comma_decimal)
  if (length(x) != nrow(spectra))
    stop("'x' and 'spectra' must be of equal length", call. = F)

  obj <- structure(list(),
                   class = c("OpenSpecy", "list"),
                   intensity_unit = attributes$intensity_unit,
                   derivative_order = attributes$derivative_order,
                   baseline = attributes$baseline,
                   spectra_type = attributes$spectra_type
  )

  if (is.unsorted(x, strictly = FALSE)) {
    ord <- order(x)
    obj$wavenumber <- x[ord]
    obj$spectra <- spectra[ord, , drop = FALSE]
  } else {
    obj$wavenumber <- x
    obj$spectra <- spectra
  }
  attr(obj, "visual_image") <- attributes$visual_image

  if (inherits(coords, "character") && !any(is.element(c("x", "y"),
                                                       names(metadata)))) {
    obj$metadata <- do.call(coords, list(ncol(obj$spectra)))
  } else if(inherits(coords, c("data.frame", "list")) &&
             all(is.element(c("x", "y"), names(coords)))) {
    obj$metadata <- as.data.table(coords)
  } else {
    if(!all(is.element(c("x", "y"), names(metadata))))
      stop("inconsistent input for 'coords'", call. = F)
    obj$metadata <- data.table()
  }
  if (!is.null(metadata)) {
    if (inherits(metadata, c("data.frame", "list"))) {
      obj$metadata <- cbind(obj$metadata, as.data.table(metadata))
      obj$metadata$col_id <- colnames(obj$spectra)
      if(session_id)
        obj$metadata$session_id <- paste(digest(Sys.info()),
                                         digest(sessionInfo()),
                                         sep = "/")
      if(isTRUE(compute_file_id) && !c("file_id") %in% names(obj$metadata))
        obj$metadata$file_id <- digest(obj[c("wavenumber", "spectra")])
    } else {
      stop("inconsistent input for 'metadata'", call. = F)
    }
  }
  
  if(any(duplicated(names(obj$metadata)))){
      message("Duplicate column names found, adding a unique numeric ID to the end.")
      nms <- names(obj$metadata)
      # Identify all names that are duplicated
      dups <- duplicated(nms) | duplicated(nms, fromLast = TRUE)
      # Initialize a vector to hold the counts
      counts <- rep(NA, length(nms))
      # For duplicated names, generate sequence numbers starting from 0
      counts[dups] <- ave(seq_along(nms)[dups], nms[dups], FUN = function(x) seq_along(x) - 0)
      # Create new names by appending counts to duplicated names
      new_nms <- nms
      new_nms[dups] <- paste0(nms[dups], "_", counts[dups] - 1)
      # Update the names in os$metadata
      names(obj$metadata) <- new_nms
  }
  return(obj)
}

#' @rdname as_OpenSpecy
#'
#' @export
is_OpenSpecy <- function(x) {
  inherits(x, "OpenSpecy")
}

#' @rdname as_OpenSpecy
#'
#' @export
check_OpenSpecy <- function(x) {
  if(!(cos <- is_OpenSpecy(x)))
    warning("Object 'x' is not of class 'OpenSpecy'", call. = F)
  if(!(cln <- identical(names(x), c("wavenumber", "spectra", "metadata"))))
    warning("Names of the object components are incorrect", call. = F)
  if(!(cw <- is.vector(x$wavenumber)))
    warning("Wavenumber is not a vector", call. = F)
  if(!(cwn <- cw && !any(is.na(x$wavenumber))))
    warning("Wavenumber values have NA", call. = F)
  if(!(cs <- is.matrix(x$spectra) && length(dim(x$spectra)) == 2L))
    warning("Spectra are not a matrix", call. = F)
  if(!(csn <- cs && .spectra_have_valid_values(x$spectra, minimum = 2L)))
    warning("Some of the spectra have one or fewer non NA values", call. = F)
  if(!(cm <- is.data.table(x$metadata)))
    warning("Metadata are not a 'data.table'", call. = F)
  spectra_ncol <- if (cs) ncol(x$spectra) else NA_integer_
  spectra_nrow <- if (cs) nrow(x$spectra) else NA_integer_
  metadata_nrow <- if (cm) nrow(x$metadata) else NA_integer_
  metadata_ncol <- if (cm) ncol(x$metadata) else NA_integer_
  if(!(cr <- isTRUE(spectra_ncol == metadata_nrow)))
    warning("Number of columns in spectra is not equal to number of rows ",
            "in metadata", call. = F)
  if(!(csz <- isTRUE(spectra_nrow != 0)))
    warning("There are no spectral intensities in your spectra", call. = F)
  if(!(cl <- isTRUE(length(x$wavenumber) == spectra_nrow)))
    warning("Length of wavenumber is not equal to number of rows in spectra",
            call. = F)
  if(!(cu <- cs && !is.null(colnames(x$spectra)) &&
       length(unique(colnames(x$spectra))) == spectra_ncol))
    warning("Column names in spectra are not unique", call. = F)
  if(!(cv <- cm && length(unique(names(x$metadata))) == metadata_ncol))
    warning("Column names in metadata are not unique", call. = F)
  if(!(co <- cw && (identical(order(x$wavenumber), 1:length(x$wavenumber)) |
       identical(order(x$wavenumber), length(x$wavenumber):1))))
    warning("Wavenumbers should be a continuous sequence for all OpenSpecy ",
            "functions to run smoothly", call. = F)
  if(!(du <- cw && !any(duplicated(x$wavenumber))))
        warning("Wavenumbers need to be unqiue values.", call. = F)

  chk <- all(cw, cs, cm, cr, cl, cu, cv, co, csz, csn, cwn, cln, cos, du)

  return(chk)
}

.spectra_have_valid_values <- function(spectra, minimum = 2L) {
  if(!is.matrix(spectra) || ncol(spectra) == 0L ||
     nrow(spectra) < minimum) return(FALSE)
  counts <- integer(ncol(spectra))
  pending <- seq_len(ncol(spectra))
  for(row in seq_len(nrow(spectra))) {
    counts[pending] <- counts[pending] +
      as.integer(!is.na(spectra[row, pending]))
    pending <- pending[counts[pending] < minimum]
    if(!length(pending)) return(TRUE)
  }
  FALSE
}

#' @rdname as_OpenSpecy
#'
#' @export
OpenSpecy <- function(x, ...) {
  if (is_OpenSpecy(x)) {
    return(as_OpenSpecy(x, ...))
  } else {
    do.call("as_OpenSpecy", list(x, ...))
  }
}

#' @rdname as_OpenSpecy
#'
#' @export
gen_grid <- function(n) {
  base <- sqrt(n)

  expand.grid(x = 1:ceiling(base),
              y = 1:ceiling(base))[1:n,] |>
    as.data.table()
}
