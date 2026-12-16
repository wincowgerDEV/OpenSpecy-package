#' @rdname read_ext
#'
#' @title Read spectral data
#'
#' @description
#' Functions for reading spectral data from external file types.
#' Currently supported reading formats are .csv and other text files, .asp,
#' .spa, .spc, .xyz, and .jdx.
#' Additionally, .0 (OPUS) and .dat (ENVI) files are supported via
#' \code{\link{read_opus}()} and \code{\link{read_envi}()}, respectively.
#' \code{\link{read_zip}()} takes any of the files listed above.
#' Note that proprietary file formats like .0, .asp, and .spa are poorly
#' supported but will likely still work in most cases.
#'
#' @param file file to be read from or written to.
#' @param colnames character vector of \code{length = 2} indicating the column
#' names for the wavenumber and intensity; if \code{NULL} columns are guessed.
#' @param comma_decimal logical(1) whether commas may represent decimals. 
#' @param method submethod to be used for reading text files; defaults to
#' \code{\link[data.table]{fread}()} but \code{\link[utils]{read.csv}()} works
#' as well.
#' @param metadata a named list of the metadata; see
#' @param collapse for H5 files, \code{NULL} (default) uses acquisition
#' metadata to distinguish particle regions from ordinary map tiles.
#' \code{FALSE} returns individual region pixels. \code{TRUE} selects the
#' legacy collapse by \code{particle_id}.
#' @param spectral_smooth logical; whether H5 cubes should be smoothed before
#' matrix conversion.
#' @param sigma numeric vector passed to \code{\link[mmand]{gaussianSmooth}()}.
#' @param representation for H5 maps, return an ordinary dense
#' \code{"OpenSpecy"} (the default) or a compact in-memory \code{"Specs"}.
#' @param background_filter optional H5 map policy returned by
#' \code{\link{specs_background_filter}()}; rejected/non-finite source pixels
#' receive mapping 0 and foreground spectra retain their read values.
#' @param read_visual logical; whether H5 mosaic images should be attached as
#' visual-image attributes when present. H5 region stage coordinates are kept
#' in nanometres and all mosaic tiles intersecting each region are registered
#' for overlays and feature color extraction in ordinary maps. Detected
#' particle maps attach one overview registered to the mosaic's stage bounds.
#' \code{\link{as_OpenSpecy}()} for details.
#' @param \ldots further arguments passed to the submethods.
#'
#' @details
#' \code{read_spc()} and \code{read_jdx()} are wrappers around the
#' functions provided by the \link[hyperSpec:hyperSpec-package]{hyperSpec}.
#' SPC layout handling, including explicitly stored X values, is delegated to
#' \code{\link[hyperSpec]{read.spc}()} before conversion to an
#' \code{OpenSpecy} object.
#' Other functions have been adapted various online sources.
#' Metadata is harvested if possible.
#' There are many unique iterations of spectral file formats so there may be
#' bugs in the file conversion. Please contact us if you identify any.
#'
#' H5 particle acquisitions are identified by the vendor's particle collection
#' mode or particle label image datasets. Import averages all measurements in
#' each region at each original wavenumber, with missing values propagating
#' through the mean. The recorded region stage center supplies its x/y centroid
#' in nanometres. The reader keeps one cube at a time and avoids expanding
#' repeated metadata. When imagery is enabled, readable optical tiles are
#' sampled onto one stage-registered image capped at 2,048 pixels per side.
#' Use `read_visual = FALSE` to skip image I/O and `collapse = FALSE` to
#' read the individual measurements. Pixel smoothing and pixel background
#' filtering apply to the ordinary map path.
#'
#' @return
#' Text and single-spectrum readers return their established objects.
#' \code{read_h5()} returns an \code{OpenSpecy} object by default or a compact
#' \code{Specs} object when requested for an ordinary map. Detected particle
#' acquisitions return an \code{OpenSpecy} object with one spectrum per region
#' and the attributes `openspecy_object_type = "particle_centroids"` and
#' `openspecy_spatial_unit = "nm"`.
#'
#' @examples
#' read_extdata("raman_hdpe.csv") |> read_text()
#' read_extdata("raman_atacamit.spc") |> read_spc()
#' read_extdata("ftir_ldpe_soil.asp") |> read_asp()
#' read_extdata("testdata_zipped.zip") |> read_zip()
#'
#' @author
#' Zacharias Steinmetz, Win Cowger
#'
#' @seealso
#' \code{\link{read_spec}()} for reading .json, .rds, or .csv (OpenSpecy)
#' files;
#' \code{\link{read_opus}()} for reading .0 (OPUS) files;
#' \code{\link{read_envi}()} for reading .dat (ENVI) files;
#' \code{\link{read_zip}()} and \code{\link{read_any}()} for wrapper functions;
#' \code{\link[hyperSpec]{read.jdx}()}; \code{\link[hyperSpec]{read.spc}()}
#'
#' @importFrom data.table data.table as.data.table fread transpose
#' @export
read_text <- function(file, colnames = NULL, method = "fread",
                      comma_decimal = TRUE,
                      metadata = list(
                        file_name = basename(file),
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
                        spectral_resolution = NULL,
                        laser_light_used = NULL,
                        number_of_accumulations = NULL,
                        total_acquisition_time_s = NULL,
                        data_processing_procedure = NULL,
                        level_of_confidence_in_identification = NULL,
                        other_info = NULL,
                        license = "CC BY-NC"),
                      ...) {
  dt <- do.call(method, list(file, ...)) |> as.data.table()

  if (all(grepl("^X[0-9]*", names(dt))))
    stop("missing header: use 'header = FALSE' or an alternative read method",
         call. = F)
  #This is for the siMPle csv format. 
  if(sum(c("WaveNumber", "Raw spectrum", "1st derivative", "2nd derivative") %in% names(dt)) > 2){
      dt <- as.data.table(lapply(dt, as.numeric))
      wavenumbers <- as.numeric(dt[["WaveNumber"]])
      spectra <- dt[,-"WaveNumber"]
  }
  else if(grepl("\\.xyz$", basename(file), ignore.case = TRUE)){
      wavenumbers <- as.numeric(unlist(dt[1, -c(1:2), with = FALSE],
                                       use.names = FALSE))
      metadata <- as.data.table(dt[-1, 1:2, with = FALSE])
      data.table::setnames(metadata, c("x", "y"))
      metadata$file_name <- basename(file)
      spectra <- transpose(dt[-1, -c(1:2), with = FALSE])
      spectra <- as.data.table(lapply(spectra, as.numeric))
      colnames(spectra) <- paste(metadata$x, metadata$y, sep = "_")
  }
  else if(sum(grepl("^[0-9]{1,}$",colnames(dt))) > 4) {
    wavenumbers <- colnames(dt)[grepl("^[0-9]{1,}$",colnames(dt))]
    spectra <- transpose(dt[,wavenumbers, with = FALSE])
    wavenumbers <- as.numeric(wavenumbers)
    metadata_names <- colnames(dt)[!grepl("^[0-9]{1,}$",colnames(dt))]

    metadata <- dt[, metadata_names, with = FALSE]
  } 
  else {
    os <- as_OpenSpecy(dt, colnames = colnames, metadata = metadata, comma_decimal = comma_decimal,
                       session_id = T)
    return(os)
  }
  
  os <- as_OpenSpecy(x = wavenumbers, spectra = spectra,
                     metadata = metadata, comma_decimal = comma_decimal)

  return(os)
}

#' @rdname read_ext
#'
#' @export
read_asp <- function(file,
                     metadata = list(
                       file_name = basename(file),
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
                       spectral_resolution = NULL,
                       laser_light_used = NULL,
                       number_of_accumulations = NULL,
                       total_acquisition_time_s = NULL,
                       data_processing_procedure = NULL,
                       level_of_confidence_in_identification = NULL,
                       other_info = NULL,
                       license = "CC BY-NC"),
                     ...) {
  if (!grepl("\\.asp$", ignore.case = T, file))
    stop("file type should be 'asp'", call. = F)

  tr <- file.path(file) |> file(...)
  lns <- tr |> readLines() |> as.numeric()
  close(tr)

  y <- lns[-c(1:6)]
  x <- seq(lns[2], lns[3], length.out = lns[1])

  os <- as_OpenSpecy(x, data.table(intensity = y), metadata = metadata,
                     session_id = T)

  return(os)
}

#' @rdname read_ext
#'
#' @importFrom utils read.table
#' @export
read_spa <- function(file, 
                     metadata = list(
                       file_name = basename(file),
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
                       spectral_resolution = NULL,
                       laser_light_used = NULL,
                       number_of_accumulations = NULL,
                       total_acquisition_time_s = NULL,
                       data_processing_procedure = NULL,
                       level_of_confidence_in_identification = NULL,
                       other_info = NULL,
                       license = "CC BY-NC"),
                     ...) {
  if (!grepl("\\.spa$", ignore.case = T, file))
    stop("file type should be 'spa'", call. = F)

    # Read a *.spa file
    # Returns:
    #   A list containing Spectra, Wavelengths (nm), and Titles
    # Converted to r from https://github.com/lerkoah/spa-on-python/blob/master/LoadSpectrum.py
    con <- file(file, "rb", ...) # Open the file in binary mode
    on.exit(close(con)) # Ensure the file is closed
    
    seek(con, where = 564, rw = "r")
    Spectrum_Pts <- readBin(con, integer(), size = 4, n = 1, endian = "little")
    
    seek(con, where = 30, rw = "r")
    SpectraTitlesRaw <- readBin(con, raw(), n = 255)
    SpectraTitles <- rawToChar(SpectraTitlesRaw[SpectraTitlesRaw != as.raw(0)])
    
    seek(con, where = 576, rw = "r")
    Max_Wavenum <- readBin(con, numeric(), size = 4, n = 1, endian = "little")
    Min_Wavenum <- readBin(con, numeric(), size = 4, n = 1, endian = "little")
    
    # Generate wavenumbers
    Wavenumbers <- rev(seq(Min_Wavenum, Max_Wavenum, length.out = Spectrum_Pts))
    
    seek(con, where = 288, rw = "r")
    
    Flag <- 0
    while (Flag != 3) {
        Flag <- readBin(con, integer(), size = 2, n = 1, endian = "little")
    }
    
    DataPosition <- readBin(con, integer(), size = 2, n = 1, endian = "little")
    seek(con, where = DataPosition, rw = "r")
    
    Spectra <- readBin(con, numeric(), size = 4, n = Spectrum_Pts, endian = "little")
    
    # Return the results
    metadata$title <- SpectraTitles
    
    os <- as_OpenSpecy(Wavenumbers, data.table(intensity = Spectra), metadata,
                     session_id = T)

  return(os)
}


#' @rdname read_ext
#'
#' @importFrom hyperSpec read.spc
#' @export
read_spc <- function(file,
                     metadata = list(
                       file_name = basename(file),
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
                       spectral_resolution = NULL,
                       laser_light_used = NULL,
                       number_of_accumulations = NULL,
                       total_acquisition_time_s = NULL,
                       data_processing_procedure = NULL,
                       level_of_confidence_in_identification = NULL,
                       other_info = NULL,
                       license = "CC BY-NC"),
                     ...) {
  spc <- read.spc(file)

  x <- spc@wavelength
  y <- as.numeric(unname(spc@data$spc[1, ]))

  os <- as_OpenSpecy(x, data.table(intensity = y), metadata = metadata,
                     session_id = T)

  return(os)
}

#' @rdname read_ext
#'
#' @importFrom hyperSpec read.jdx
#' @export
read_jdx <- function(file, 
                     metadata = list(
                       file_name = basename(file),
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
                       spectral_resolution = NULL,
                       laser_light_used = NULL,
                       number_of_accumulations = NULL,
                       total_acquisition_time_s = NULL,
                       data_processing_procedure = NULL,
                       level_of_confidence_in_identification = NULL,
                       other_info = NULL,
                       license = "CC BY-NC"),
                     ...) {
  read_arguments <- list(...)
  attempt <- function(arguments) {
    tryCatch(
      list(value = do.call(read.jdx, c(list(filename = file), arguments))),
      error = function(error) list(error = error)
    )
  }
  result <- attempt(read_arguments)
  requested_encoding <- read_arguments$encoding
  file_size <- file.info(file)$size
  if (!is.null(result$error) && !is.null(requested_encoding) &&
      length(requested_encoding) && nzchar(requested_encoding[[1L]]) &&
      length(file_size) && is.finite(file_size)) {
    header_bytes <- readBin(
      file, what = "raw", n = min(file_size, 1024^2)
    )
    header <- rawToChar(header_bytes)
    native_has_data <- any(vapply(
      c("##XYDATA=", "##DATA TABLE=", "##PEAK TABLE="),
      grepl, logical(1L), x = header, fixed = TRUE, useBytes = TRUE
    ))
    if (native_has_data) {
      fallback_encodings <- setdiff(
        c("", "UTF-8", "latin1"), as.character(requested_encoding[[1L]])
      )
      for (fallback_encoding in fallback_encodings) {
        fallback_arguments <- read_arguments
        fallback_arguments$encoding <- fallback_encoding
        result <- attempt(fallback_arguments)
        if (is.null(result$error)) break
      }
    }
  }
  if (!is.null(result$error)) stop(result$error)
  jdx <- result$value

  x <- jdx@wavelength
  y <- as.numeric(unname(jdx@data$spc[1,]))

  lns <- readLines(file)
  test <- lns[grepl("##", lns)|grepl("[:alpha:]", lns)]
  vals <- ifelse(grepl("##",test), gsub("##.{1,}=", "", test),
                   gsub(".{1,}:", "", test))
  names <- ifelse(grepl("##",test), gsub("##", "", gsub("=.{1,}", "", test)),
                  gsub(":.{1,}", "", test))
  df_metadata <- as.data.table(t(vals))
  colnames(df_metadata) <- names

  os <- as_OpenSpecy(x, data.table(intensity = y), metadata = df_metadata,
                     session_id = T)


  return(os)
}

#' @rdname read_ext
#'
#' @export
read_extdata <- function(file = NULL) {
  if (is.null(file)) {
    dir(system.file("extdata", package = "OpenSpecy"))
  }
  else {
    system.file("extdata", file, package = "OpenSpecy", mustWork = TRUE)
  }
}

#' @rdname read_ext
#' @import hdf5r 
#' @export
read_h5 <- function(file, collapse = NULL, spectral_smooth = FALSE,
                    sigma = c(1, 1, 1), read_visual = TRUE,
                    representation = c("OpenSpecy", "Specs"),
                    background_filter = NULL, ...) {

    representation <- match.arg(representation)
    background_filter <- .validate_specs_background_filter(background_filter)

    h5 <- H5File$new(file, mode = "r")
    on.exit({
        try(h5$close_all(), silent = TRUE)
    }, add = TRUE)

    if (!h5$exists("/Regions")) {
        message("X No /Regions group found: ", file)
        return(invisible(NULL))
    }

    regions <- names(h5[["/Regions"]])
    if (length(regions) == 0) {
        message("X No Region_* groups found under /Regions: ", file)
        return(invisible(NULL))
    }

    xml <- .read_h5_metadata_xml(h5)
    if (is.null(collapse) && .h5_is_particle_map(h5, xml)) {
        return(.read_h5_particles(h5, file, regions, xml, read_visual))
    }
    file_meta <- .read_h5_file_metadata(h5, xml)
    layouts <- lapply(regions, function(reg) {
        dims <- .h5_dataset_dims(
            h5[[paste0("/Regions/", reg, "/Dataset")]]
        )
        if (length(dims) != 3L)
            stop("Expected 3D dataset. Got dims: ",
                 paste(dims, collapse = "x"), call. = FALSE)
        spec_dim <- .h5_spectral_dim(dims, file_meta)
        spatial_dims <- dims[setdiff(seq_along(dims), spec_dim)]
        list(dims = dims, spec_dim = spec_dim, n = dims[spec_dim],
             ny = spatial_dims[1L], nx = spatial_dims[2L])
    })
    n_wavenumber <- layouts[[1L]]$n
    if (any(vapply(layouts, `[[`, integer(1), "n") != n_wavenumber)) {
        stop("H5 regions must use the same number of spectral bands",
             call. = FALSE)
    }
    wavenumbers <- .h5_wavenumbers(file_meta, n_wavenumber)

    metas <- vector("list", length(regions))
    region_extents <- vector("list", length(regions))
    region_columns <- vapply(layouts, function(layout) {
        layout$ny * layout$nx
    }, FUN.VALUE = integer(1))
    column_ends <- cumsum(region_columns)
    column_starts <- column_ends - region_columns + 1L
    compact <- identical(representation, "Specs")
    single_dense <- !compact && length(regions) == 1L
    if (!compact && !single_dense) {
        spectra <- matrix(NA_real_, nrow = n_wavenumber,
                          ncol = sum(region_columns))
        spectrum_ids <- character(ncol(spectra))
    } else if (compact) {
        value_chunks <- list()
        source_mapping <- integer(sum(region_columns))
        source_snr <- rep(NA_real_, sum(region_columns))
        retained <- 0L
    }

    for (i in seq_along(regions)) {
        reg <- regions[i]
        dset <- h5[[paste0("/Regions/", reg, "/Dataset")]]
        layout <- layouts[[i]]
        raw_cube <- dset$read()
        if (layout$spec_dim != 1L) {
            raw_cube <- aperm(raw_cube, c(
                layout$spec_dim, setdiff(seq_along(layout$dims), layout$spec_dim)
            ))
        }

        columns <- seq.int(column_starts[i], column_ends[i])
        id_digits <- gsub("\\D", "", reg)
        particle_lab <- if (nzchar(id_digits)) paste0("Region", id_digits) else reg
        grid <- expand.grid(row = seq_len(layout$ny),
                            col = seq_len(layout$nx))
        ids <- paste0(reg, "_r", grid$row, "c", grid$col)
        # Only the compact background filter needs a separate raw cube.
        if (!compact || is.null(background_filter)) {
            if (isTRUE(spectral_smooth)) {
                raw_cube <- mmand::gaussianSmooth(raw_cube, sigma = sigma)
            }
            dim(raw_cube) <- c(n_wavenumber, length(columns))
        }
        if (single_dense) {
            # No destination buffer or second copy for assembly.
            dimnames(raw_cube) <- list(NULL, ids)
            spectra <- raw_cube
        } else if (!compact) {
            spectra[, columns] <- raw_cube
            spectrum_ids[columns] <- ids
        } else if (is.null(background_filter)) {
            region_values <- raw_cube
            value_chunks[[length(value_chunks) + 1L]] <- region_values
            source_mapping[columns] <- retained + seq_along(columns)
            retained <- retained + length(columns)
        } else {
            cube <- if (isTRUE(spectral_smooth))
                mmand::gaussianSmooth(raw_cube, sigma = sigma) else raw_cube
            region_values <- matrix(cube, nrow = n_wavenumber,
                                    ncol = length(columns))
            basis_cube <- if (is.null(background_filter$sigma)) {
                raw_cube
            } else if (isTRUE(spectral_smooth) &&
                       identical(sigma, background_filter$sigma)) {
                cube
            } else mmand::gaussianSmooth(raw_cube, sigma = background_filter$sigma)
            basis <- matrix(basis_cube, nrow = n_wavenumber,
                            ncol = length(columns))
            metric_object <- as_OpenSpecy(
                wavenumbers, spectra = basis,
                metadata = data.frame(
                    x = rep(seq_len(layout$nx) - 1L, times = layout$ny),
                    y = rep(seq_len(layout$ny) - 1L, each = layout$nx)
                )
            )
            metric_object <- .specs_background_intensity(
                metric_object, background_filter
            )
            region_snr <- sig_noise(
                metric_object, metric = background_filter$metric,
                step = background_filter$step,
                spatial_smooth = FALSE, abs = FALSE
            )
            source_snr[columns] <- region_snr
            keep <- is.finite(region_snr) &
                region_snr > background_filter$minimum &
                region_snr < background_filter$maximum
            if (any(keep)) {
                value_chunks[[length(value_chunks) + 1L]] <-
                    region_values[, keep, drop = FALSE]
                source_mapping[columns[keep]] <- retained + seq_len(sum(keep))
                retained <- retained + sum(keep)
            }
        }

        stage <- .h5_region_stage(
            h5, reg, ny = layout$ny, nx = layout$nx
        )
        if (is.null(stage)) {
            stage <- .h5_region_stage_from_metadata(
                file_meta, region_index = i, ny = layout$ny, nx = layout$nx,
                region = reg
            )
        }
        region_extents[[i]] <- stage

        metas[[i]] <- data.table(
            id = ids,
            file_name = basename(file),
            region = reg,
            particle_id = particle_lab,
            subpixel = seq_len(nrow(grid)),
            row = grid$row,
            col = grid$col,
            x = grid$col - 1L,
            y = grid$row - 1L
        )
        if (!is.null(stage)) {
            metas[[i]]$stage_x_nm <- stage$stage_x[grid$col]
            metas[[i]]$stage_y_nm <- stage$stage_y[grid$row]
            metas[[i]]$stage_z_nm <- stage$stage_z
            metas[[i]]$stage_units <- "nm"
        }
        metas[[i]] <- cbind(metas[[i]], .h5_region_metadata(h5, reg))
    }

    metadata <- data.table::rbindlist(metas, fill = TRUE)
    if (length(file_meta)) {
        scalar_meta <- as.data.table(file_meta)
        scalar_meta <- scalar_meta[rep(1L, nrow(metadata))]
        metadata <- cbind(metadata, scalar_meta)
    }
    if (!compact) {
        if (!single_dense) colnames(spectra) <- spectrum_ids
        coords <- metadata[, c("x", "y"), with = FALSE]
        metadata_no_coords <- metadata[, setdiff(names(metadata), c("x", "y")),
                                       with = FALSE]
        os <- as_OpenSpecy(wavenumbers, spectra = spectra,
                           metadata = metadata_no_coords, coords = coords,
                           session_id = TRUE)
    } else {
        values <- if (length(value_chunks)) do.call(cbind, value_chunks) else
            matrix(numeric(), nrow = n_wavenumber, ncol = 0L)
        value_ids <- paste0("V", seq_len(ncol(values)))
        colnames(values) <- value_ids
        compact_regions <- data.table::rbindlist(lapply(seq_along(regions), function(i) {
            data.table::data.table(
                name = regions[[i]], n = as.integer(region_columns[[i]]),
                nx = as.integer(layouts[[i]]$nx),
                ny = as.integer(layouts[[i]]$ny),
                x_origin = 0, y_origin = 0, x_step = 1, y_step = 1,
                id_prefix = paste0(regions[[i]], "_")
            )
        }))
        coords <- .compact_specs_coords(
            compact_regions, source_mapping, source_id = metadata$id
        )
        background <- if (is.null(background_filter)) NULL else {
            reason <- integer(length(source_snr))
            reason[!is.finite(source_snr)] <- 3L
            reason[is.finite(source_snr) &
                   source_snr <= background_filter$minimum] <- 1L
            reason[is.finite(source_snr) &
                   source_snr >= background_filter$maximum] <- 2L
            list(
                mask = source_mapping == 0L,
                signal_to_noise = source_snr, reason = reason,
                reason_levels = c("foreground", "below_minimum",
                                  "above_maximum", "nonfinite"),
                policy = background_filter
            )
        }
        os <- Specs(
            wavenumbers, values, coords = coords,
            metadata = data.table::data.table(value_id = value_ids),
            attributes = list(
                source_metadata = .encode_specs_metadata(metadata),
                background = background
            )
        )
        if (!is.null(background)) {
            os <- .append_specs_transformation(os, list(
                method = "background", retained = ncol(values),
                suppressed = sum(source_mapping == 0L),
                metric = background_filter$metric,
                minimum = background_filter$minimum,
                maximum = background_filter$maximum,
                sigma = background_filter$sigma, lossy = TRUE
            ))
        }
    }

    os <- .set_spatial_calibration(os, .h5_spatial_calibrations(region_extents))

    if (isTRUE(read_visual)) {
        vi <- .read_h5_visual_image(h5, region_extents)
        if (!is.null(vi$image) || length(vi$regions)) {
            attr(os, "visual_image") <- vi
        }
    }

    if (isTRUE(collapse)) {
        warning("read_h5(collapse = TRUE) is retained for compatibility; ",
                "prefer explicit ",
                "collapse_spec() after reading.", call. = FALSE)
        os <- collapse_spec(os, fun = mean, column = "particle_id", ...)
    }
    os
}

.h5_is_particle_map <- function(h5, xml) {
    mode <- .h5_xml_first_var(xml, "AutoRegionCollectType")
    if (identical(mode, "ParticleAnalysisCollection")) return(TRUE)
    if (!h5$exists("/ParticleImages")) return(FALSE)
    images <- h5[["/ParticleImages"]]
    on.exit(images$close(), add = TRUE)
    any(grepl("^ParticleImage[0-9]+$", names(images)))
}

.read_h5_particles <- function(h5, file, regions, xml, read_visual) {
    info <- h5[["/FileInfo"]]
    axis_metadata <- .read_h5_axis_metadata(info, xml)
    info_fields <- hdf5r::h5attr_names(info)
    scale_nm <- 1
    if ("SpatialUnitOfMeter" %in% info_fields) {
        scale_nm <- hdf5r::h5attr(info, "SpatialUnitOfMeter") / 1e-9
        if (length(scale_nm) != 1L || !is.finite(scale_nm) || scale_nm <= 0) {
            stop("H5 particle import requires a valid spatial unit.",
                 call. = FALSE)
        }
    }
    spectra_type <- NULL
    if ("SpectralType" %in% info_fields) {
        type_label <- hdf5r::h5attr(info, "SpectralType")
        if (!is.character(type_label)) type_label <- .h5_metadata_text(type_label)
        type_label <- tolower(trimws(type_label))
        if (length(type_label) == 1L && startsWith(type_label, "raman")) {
            spectra_type <- "raman"
        } else if (identical(type_label, "ftir")) {
            spectra_type <- "ftir"
        }
    }
    metadata <- data.table::data.table(
        file_name = basename(file), region = regions, particle_id = regions,
        stage_x_nm = NA_real_, stage_y_nm = NA_real_, stage_z_nm = NA_real_,
        stage_units = "nm", source_spectrum_count = 0,
        collapse_method = "mean"
    )
    wavenumber <- NULL
    for (i in seq_along(regions)) {
        region <- regions[[i]]
        dataset <- h5[[paste0("/Regions/", region, "/Dataset")]]
        dims <- .h5_dataset_dims(dataset)
        if (length(dims) != 3L || any(dims < 1L)) {
            stop("H5 particle region must contain a nonempty 3D cube: ",
                 region, call. = FALSE)
        }
        spectral_dim <- .h5_spectral_dim(dims, axis_metadata)
        n <- dims[[spectral_dim]]
        if (is.null(wavenumber)) {
            wavenumber <- .h5_wavenumbers(axis_metadata, n, required = TRUE)
            spectra <- matrix(NA_real_, nrow = n, ncol = length(regions),
                              dimnames = list(NULL, regions))
        } else if (n != length(wavenumber)) {
            stop("H5 particle regions must share a single spectral axis: ",
                 region, call. = FALSE)
        }
        spatial_dims <- setdiff(seq_along(dims), spectral_dim)
        stage <- .h5_region_stage(
            h5, region, ny = dims[spatial_dims[1L]], nx = dims[spatial_dims[2L]]
        )
        if (is.null(stage)) {
            stop("H5 particle region is missing valid stage bounds: ", region,
                 ". Use collapse = FALSE to read the region on its local grid.",
                 call. = FALSE)
        }
        values <- aperm(dataset$read(), c(spectral_dim, spatial_dims))
        spectra[, i] <- rowMeans(matrix(values, nrow = n))
        dataset$close()
        data.table::set(metadata, i, "stage_x_nm", stage$x_center * scale_nm)
        data.table::set(metadata, i, "stage_y_nm", stage$y_center * scale_nm)
        data.table::set(metadata, i, "stage_z_nm", stage$stage_z * scale_nm)
        data.table::set(metadata, i, "source_spectrum_count",
                        prod(dims[spatial_dims]))
    }

    metadata$centroid_x <- metadata$stage_x_nm
    metadata$centroid_y <- metadata$stage_y_nm
    out <- as_OpenSpecy(
        wavenumber, spectra = spectra, metadata = metadata,
        coords = data.table::data.table(x = metadata$stage_x_nm,
                                        y = metadata$stage_y_nm),
        attributes = list(spectra_type = spectra_type)
    )
    attr(out, "openspecy_spatial_unit") <- "nm"
    if (isTRUE(read_visual)) {
        attr(out, "visual_image") <- .read_h5_particle_mosaic(h5, scale_nm)
    }
    .mark_particle_centroid_object(out)
}

.h5_axis_metadata_keys <- list(
    n = c("SpectrumPoints", "m_SpectrumPoints", "m_NumberOfPoints", "NPT"),
    start = c("SpectralRangeStart", "m_StartFrequency", "m_StartFreq",
              "m_StartFrequency.1"),
    end = c("SpectralRangeEnd", "m_EndFrequency", "m_EndFreq",
            "m_EndFrequency.1")
)

.read_h5_axis_metadata <- function(info, xml) {
    keys <- unlist(.h5_axis_metadata_keys, use.names = FALSE)
    info_fields <- hdf5r::h5attr_names(info)
    out <- list()
    for (key in keys) {
        value <- if (key %in% info_fields) hdf5r::h5attr(info, key)
        if (length(value) != 1L) value <- .h5_xml_first_var(xml, key)
        if (length(value)) out[[key]] <- value
    }
    out
}

.h5_xml_first_var <- function(xml, key) {
    if (is.null(xml)) return(NULL)
    literal_key <- gsub(".", "[.]", key, fixed = TRUE)
    pattern <- paste0('<VAR[^>]*NAME="', literal_key,
                      '"[^>]*>([^<]{0,120})</VAR>')
    match <- regmatches(xml, regexec(pattern, xml, perl = TRUE,
                                    useBytes = TRUE))[[1L]]
    if (length(match)) .h5_scalar_value(match[[2L]])
}

.read_h5_metadata_xml <- function(h5) {
    path <- "/FileInfo/MetaData"
    if (h5$exists(path)) .h5_metadata_text(h5[[path]]$read())
}

.h5_dataset_dims <- function(dset) {
    dims <- tryCatch(dset$dims, error = function(e) NULL)
    if (is.null(dims)) dims <- dim(dset$read())
    as.integer(dims)
}

.read_h5_file_metadata <- function(h5, xml = .read_h5_metadata_xml(h5)) {
    out <- list()
    if (h5$exists("/FileInfo")) {
        fi <- h5[["/FileInfo"]]
        attrs <- tryCatch(fi$attr_names, error = function(e) character())
        for (a in attrs) {
            val <- tryCatch(fi$attr_open(a)$read(), error = function(e) NULL)
            if (!is.null(val) && length(val) == 1L) out[[a]] <- val
        }
    }
    if (!is.null(xml)) out <- utils::modifyList(out, .h5_xml_scalar_vars(xml))
    out
}

.h5_metadata_text <- function(x) {
    raw <- as.raw(x)
    raw <- raw[raw != as.raw(0)]
    rawToChar(raw, multiple = FALSE)
}

.h5_xml_scalar_vars <- function(txt) {
    if (is.null(txt) || !nzchar(txt)) return(list())
    pattern <- "<VAR[^>]*NAME=\"([^\"]+)\"[^>]*>([^<]*)</VAR>"
    hits <- regmatches(txt, gregexpr(pattern, txt, perl = TRUE))[[1]]
    if (!length(hits)) return(list())
    names <- sub(pattern, "\\1", hits, perl = TRUE)
    values <- sub(pattern, "\\2", hits, perl = TRUE)
    keep <- nzchar(names) & nchar(values) <= 120L
    names <- make.unique(names[keep])
    values <- values[keep]
    values <- lapply(values, .h5_scalar_value)
    names(values) <- names
    values
}

.h5_scalar_value <- function(x) {
    num <- suppressWarnings(as.numeric(x))
    if (length(num) == 1L && !is.na(num)) return(num)
    x
}

.h5_meta_first <- function(meta, keys) {
    for (key in keys) {
        if (!is.null(meta[[key]])) return(meta[[key]])
    }
    NULL
}

.h5_spectral_dim <- function(dims, file_meta) {
    n <- .h5_meta_first(file_meta, .h5_axis_metadata_keys$n)
    if (!is.null(n)) {
        idx <- which(dims == as.integer(n))[1L]
        if (!is.na(idx)) return(idx)
    }
    which.max(dims)
}

.h5_wavenumbers <- function(file_meta, n, required = FALSE) {
    start <- .h5_meta_first(file_meta, .h5_axis_metadata_keys$start)
    end <- .h5_meta_first(file_meta, .h5_axis_metadata_keys$end)
    if (!is.null(start) && !is.null(end) &&
        is.finite(as.numeric(start)) && is.finite(as.numeric(end))) {
        if (!required || (n > 1L && as.numeric(start) != as.numeric(end))) {
            return(seq(as.numeric(start), as.numeric(end), length.out = n))
        }
    }
    if (required) {
        stop("H5 particle import requires a valid spectral range and at least two bands.",
             call. = FALSE)
    }
    warning("H5 spectral range not found, using index values instead",
            call. = FALSE)
    seq_len(n)
}

.h5_region_metadata <- function(h5, reg) {
    path <- paste0("/Regions/", reg, "/-StagePosXYZ")
    if (!h5$exists(path)) return(data.table())
    vals <- tryCatch(as.numeric(h5[[path]]$read()), error = function(e) NULL)
    if (is.null(vals)) return(data.table())
    out <- as.data.table(as.list(vals))
    names(out) <- paste0("stage_pos_", seq_along(vals))
    out
}

.h5_region_stage <- function(h5, reg, ny, nx) {
    path <- paste0("/Regions/", reg, "/-StagePosXYZ")
    if (!h5$exists(path)) return(NULL)
    vals <- tryCatch(as.numeric(h5[[path]]$read()), error = function(e) NULL)
    if (is.null(vals) || length(vals) < 6L || any(!is.finite(vals[1:6]))) {
        return(NULL)
    }
    .h5_stage_extent(vals[1L], vals[4L], vals[2L], vals[5L],
                     vals[3L], vals[6L], ny = ny, nx = nx, region = reg,
                     source = path)
}

.h5_region_stage_from_metadata <- function(file_meta, region_index, ny, nx,
                                           region) {
    suffix <- if (region_index == 1L) "" else paste0(".", region_index - 1L)
    value <- function(name) {
        out <- file_meta[[paste0(name, suffix)]]
        if (is.null(out) && region_index == 1L) out <- file_meta[[name]]
        suppressWarnings(as.numeric(out)[1L])
    }
    x_start <- value("m_LL_X")
    y_start <- value("m_LL_Y")
    z_start <- value("m_LL_Z")
    width <- value("m_WidthInNM")
    height <- value("m_HeightInNM")
    if (any(!is.finite(c(x_start, y_start, width, height)))) return(NULL)
    if (!is.finite(z_start)) z_start <- NA_real_
    .h5_stage_extent(x_start, x_start + width, y_start, y_start + height,
                     z_start, z_start, ny = ny, nx = nx, region = region,
                     source = "/FileInfo/MetaData")
}

.h5_stage_extent <- function(x_start, x_end, y_start, y_end, z_start, z_end,
                             ny, nx, region = NULL, source = NULL) {
    stage_z <- if (is.finite(z_start) && is.finite(z_end) &&
                   isTRUE(all.equal(z_start, z_end))) z_start else NA_real_
    list(
        region = region,
        source = source,
        stage_units = "nm",
        stage_x_start = x_start,
        stage_x_end = x_end,
        stage_y_start = y_start,
        stage_y_end = y_end,
        stage_z_start = z_start,
        stage_z_end = z_end,
        stage_x = seq(x_start, x_end, length.out = nx),
        stage_y = seq(y_start, y_end, length.out = ny),
        stage_z = stage_z,
        x_min = min(x_start, x_end),
        x_max = max(x_start, x_end),
        y_min = min(y_start, y_end),
        y_max = max(y_start, y_end),
        x_center = mean(c(x_start, x_end)),
        y_center = mean(c(y_start, y_end)),
        map_dim = c(nx, ny)
    )
}

.read_h5_visual_image <- function(h5, region_extents = list()) {
    if (!h5$exists("/Mosaic")) return(list(image = NULL))
    mosaic <- h5[["/Mosaic"]]
    images <- .h5_mosaic_image_names(mosaic)
    if (!length(images)) return(list(image = NULL))
    centers <- if (h5$exists("/Mosaic/Centers")) {
        tryCatch(as.data.table(h5[["/Mosaic/Centers"]]$read()),
                 error = function(e) NULL)
    } else {
        NULL
    }
    tiles <- .h5_mosaic_stage_tiles(centers)
    if (is.null(tiles) || !nrow(tiles)) return(list(image = NULL))
    tiles <- tiles[tiles$center_index <= length(images)]
    tiles$source <- paste0("/Mosaic/", images[tiles$center_index])

    region_extents <- Filter(Negate(is.null), region_extents)
    region_visuals <- lapply(region_extents, function(extent) {
        hits <- .h5_intersecting_tiles(tiles, extent)
        if (!length(hits)) return(NULL)
        .h5_stitch_region_mosaic(mosaic, tiles[hits], extent)
    })
    names(region_visuals) <- vapply(region_extents, `[[`, character(1),
                                    "region")
    region_visuals <- Filter(Negate(is.null), region_visuals)

    if (length(region_visuals) == 1L) {
        out <- region_visuals[[1L]]
    } else {
        out <- list(
            image = NULL,
            bottom_left = NULL,
            top_right = NULL,
            map_dim = NULL,
            source = "/Mosaic",
            transform = list(
                method = "h5_mosaic_centers",
                stage_units = "nm",
                image_col_axis = "stage_x_increasing",
                image_row_axis = "stage_y_decreasing"
            ),
            regions = region_visuals
        )
    }
    collection_diagnostics <- list(
        available_images = length(images),
        registered_regions = names(region_visuals),
        tile_counts = vapply(region_visuals, function(x) nrow(x$tiles),
                             integer(1)),
        center_layout = c("stage_y_edge_1", "stage_y_edge_2",
                          "stage_y_center", "stage_x_center",
                          "stage_x_edge_1", "stage_x_edge_2")
    )
    if (length(region_visuals) == 1L) {
        out$diagnostics$collection <- collection_diagnostics
    } else {
        out$diagnostics <- collection_diagnostics
    }
    out
}

.h5_mosaic_image_names <- function(mosaic) {
    images <- names(mosaic)[grepl("^Image[0-9]+$", names(mosaic))]
    idx <- suppressWarnings(as.integer(sub("^Image", "", images)))
    images[order(idx)]
}

.h5_map_stage_extent <- function(metadata) {
    if (is.null(metadata)) return(NULL)
    if (is.list(metadata) &&
        all(c("x_min", "x_max", "y_min", "y_max") %in% names(metadata))) {
        return(metadata)
    }
    if (all(c("stage_x_nm", "stage_y_nm") %in% names(metadata))) {
        x <- suppressWarnings(as.numeric(metadata[["stage_x_nm"]]))
        y <- suppressWarnings(as.numeric(metadata[["stage_y_nm"]]))
        if (any(is.finite(x)) && any(is.finite(y))) {
            x <- x[is.finite(x)]
            y <- y[is.finite(y)]
            return(list(x_min = min(x), x_max = max(x),
                        y_min = min(y), y_max = max(y),
                        x_center = mean(range(x)), y_center = mean(range(y))))
        }
    }
    x_min <- .h5_metadata_number(metadata, c("m_LL_X", "m_LL_X.1"))
    y_min <- .h5_metadata_number(metadata, c("m_LL_Y", "m_LL_Y.1"))
    width <- .h5_metadata_number(metadata, c("m_WidthInNM", "m_WidthInNM.1"))
    height <- .h5_metadata_number(metadata, c("m_HeightInNM", "m_HeightInNM.1"))
    if (any(vapply(list(x_min, y_min, width, height), is.null, logical(1))))
        return(NULL)
    x_max <- x_min + width
    y_max <- y_min + height
    list(x_min = min(x_min, x_max), x_max = max(x_min, x_max),
         y_min = min(y_min, y_max), y_max = max(y_min, y_max),
         x_center = mean(c(x_min, x_max)), y_center = mean(c(y_min, y_max)))
}

.h5_metadata_number <- function(metadata, keys) {
    for (key in keys) {
        if (!key %in% names(metadata)) next
        value <- suppressWarnings(as.numeric(metadata[[key]]))
        value <- value[is.finite(value)]
        if (length(value)) return(value[1L])
    }
    NULL
}

.h5_mosaic_stage_tiles <- function(centers) {
    dt <- as.data.table(centers)
    if (ncol(dt) == 1L && nrow(dt) %% 6L == 0L) {
        dt <- as.data.table(matrix(dt[[1L]], ncol = 6L, byrow = TRUE))
    }
    nums <- dt[, lapply(.SD, function(x) suppressWarnings(as.numeric(x)))]
    keep <- vapply(nums, function(x) any(is.finite(x)), logical(1))
    nums <- nums[, keep, with = FALSE]
    if (ncol(nums) < 6L) return(NULL)
    values <- as.matrix(nums[, seq_len(6L), with = FALSE])
    data.table(
        center_index = seq_len(nrow(values)),
        image_index = seq_len(nrow(values)) - 1L,
        x_min = pmin(values[, 5L], values[, 6L]),
        x_max = pmax(values[, 5L], values[, 6L]),
        x_center = values[, 4L],
        y_min = pmin(values[, 1L], values[, 2L]),
        y_max = pmax(values[, 1L], values[, 2L]),
        y_center = values[, 3L]
    )
}

.h5_intersecting_tiles <- function(tiles, extent) {
    which(tiles$x_max >= extent$x_min & tiles$x_min <= extent$x_max &
          tiles$y_max >= extent$y_min & tiles$y_min <= extent$y_max)
}

.read_h5_particle_mosaic <- function(h5, scale_nm) {
    if (!h5$exists("/Mosaic")) return(NULL)
    mosaic <- h5[["/Mosaic"]]
    on.exit(mosaic$close(), add = TRUE)
    if (!inherits(mosaic, "H5Group") || !mosaic$exists("Centers")) return(NULL)
    tiles <- tryCatch(.h5_mosaic_stage_tiles(mosaic[["Centers"]]$read()),
                      error = function(e) NULL)
    if (is.null(tiles)) return(NULL)
    images <- paste0("Image", tiles$image_index)
    valid <- images %in% .h5_mosaic_image_names(mosaic) &
        is.finite(tiles$x_min) & is.finite(tiles$x_max) &
        is.finite(tiles$y_min) & is.finite(tiles$y_max) &
        tiles$x_min < tiles$x_max & tiles$y_min < tiles$y_max
    tiles <- tiles[valid]
    images <- images[valid]
    if (!length(images)) return(NULL)

    x_bounds <- c(min(tiles$x_min), max(tiles$x_max))
    y_bounds <- c(min(tiles$y_min), max(tiles$y_max))
    extent <- c(diff(x_bounds), diff(y_bounds))
    if (!all(is.finite(extent))) return(NULL)
    size <- pmax(1L, as.integer(round(2048 * extent / max(extent))))
    xs <- x_bounds[1L] + (seq_len(size[1L]) - 0.5) * extent[1L] / size[1L]
    ys <- y_bounds[2L] - (seq_len(size[2L]) - 0.5) * extent[2L] / size[2L]
    canvas <- array(as.raw(255), dim = c(size[2L], size[1L], 3L))

    rendered <- unreadable <- 0L
    for (i in seq_along(images)) {
        cols <- which(xs >= tiles$x_min[i] & xs < tiles$x_max[i])
        rows <- which(ys > tiles$y_min[i] & ys <= tiles$y_max[i])
        if (!length(cols) || !length(rows)) next
        tile <- tryCatch(
            .h5_sample_mosaic_tile(
                mosaic, images[[i]],
                (xs[cols] - tiles$x_min[i]) / (tiles$x_max[i] - tiles$x_min[i]),
                (tiles$y_max[i] - ys[rows]) / (tiles$y_max[i] - tiles$y_min[i])
            ),
            error = function(e) NULL
        )
        if (is.null(tile)) {
            unreadable <- unreadable + 1L
        } else {
            canvas[rows, cols, ] <- tile
            rendered <- rendered + 1L
        }
    }
    if (!rendered) return(NULL)

    list(
        image = canvas,
        bottom_left = c(1L, size[2L]),
        top_right = c(size[1L], 1L),
        source = "/Mosaic",
        transform = list(
            method = "h5_particle_mosaic",
            stage_units = "nm",
            canvas_stage_extent = as.list(stats::setNames(
                c(x_bounds, y_bounds) * scale_nm,
                c("x_min", "x_max", "y_min", "y_max")
            ))
        ),
        diagnostics = list(
            registered_tiles = length(images),
            rendered_tiles = rendered, unreadable_tiles = unreadable
        )
    )
}

.h5_sample_mosaic_tile <- function(mosaic, name, x_fraction, y_fraction) {
    dataset <- mosaic[[name]]
    on.exit(dataset$close(), add = TRUE)
    dims <- dataset$dims
    if (length(dims) != 1L || dims > 16 * 1024^2) return(NULL)
    .read_visual_bmp_bytes(dataset$read(), x_fraction, y_fraction)
}

.h5_stitch_region_mosaic <- function(mosaic, tiles, extent) {
    tile_images <- vector("list", nrow(tiles))
    readable <- logical(nrow(tiles))
    for (i in seq_len(nrow(tiles))) {
        raw_img <- tryCatch(mosaic[[basename(tiles$source[i])]]$read(),
                            error = function(e) NULL)
        tile_images[[i]] <- tryCatch(.read_visual_bmp_bytes(raw_img),
                                     error = function(e) NULL)
        readable[i] <- !is.null(tile_images[[i]])
    }
    if (!all(readable)) {
        warning("Could not decode ", sum(!readable),
                " intersecting H5 mosaic tile(s) for ", extent$region,
                call. = FALSE)
        tiles <- tiles[readable]
        tile_images <- tile_images[readable]
    }
    if (!length(tile_images)) return(NULL)

    widths <- vapply(tile_images, function(x) dim(x)[2L], integer(1))
    heights <- vapply(tile_images, function(x) dim(x)[1L], integer(1))
    x_resolution <- stats::median((tiles$x_max - tiles$x_min) /
                                  pmax(widths - 1L, 1L))
    y_resolution <- stats::median((tiles$y_max - tiles$y_min) /
                                  pmax(heights - 1L, 1L))
    if (!is.finite(x_resolution) || !is.finite(y_resolution) ||
        x_resolution <= 0 || y_resolution <= 0) return(NULL)

    canvas_extent <- list(
        x_min = min(tiles$x_min), x_max = max(tiles$x_max),
        y_min = min(tiles$y_min), y_max = max(tiles$y_max)
    )
    canvas_width <- as.integer(round((canvas_extent$x_max -
                                      canvas_extent$x_min) / x_resolution)) + 1L
    canvas_height <- as.integer(round((canvas_extent$y_max -
                                       canvas_extent$y_min) / y_resolution)) + 1L
    canvas <- array(as.raw(255L), dim = c(canvas_height, canvas_width, 3L))

    for (i in seq_along(tile_images)) {
        image <- tile_images[[i]]
        image_raw <- as.raw(round(.normalize_image_channel(image) * 255))
        dim(image_raw) <- dim(image)
        col_start <- as.integer(round((tiles$x_min[i] - canvas_extent$x_min) /
                                      x_resolution)) + 1L
        row_start <- as.integer(round((canvas_extent$y_max - tiles$y_max[i]) /
                                      y_resolution)) + 1L
        rows <- row_start + seq_len(dim(image_raw)[1L]) - 1L
        cols <- col_start + seq_len(dim(image_raw)[2L]) - 1L
        keep_rows <- rows >= 1L & rows <= canvas_height
        keep_cols <- cols >= 1L & cols <= canvas_width
        canvas[rows[keep_rows], cols[keep_cols], ] <-
            image_raw[keep_rows, keep_cols, , drop = FALSE]
        tiles$image_row_min[i] <- min(rows[keep_rows])
        tiles$image_row_max[i] <- max(rows[keep_rows])
        tiles$image_col_min[i] <- min(cols[keep_cols])
        tiles$image_col_max[i] <- max(cols[keep_cols])
    }

    stage_x_to_image <- function(x) {
        1 + (x - canvas_extent$x_min) / x_resolution
    }
    stage_y_to_image <- function(y) {
        1 + (canvas_extent$y_max - y) / y_resolution
    }
    list(
        image = canvas,
        bottom_left = c(stage_x_to_image(extent$stage_x_start),
                        stage_y_to_image(extent$stage_y_start)),
        top_right = c(stage_x_to_image(extent$stage_x_end),
                      stage_y_to_image(extent$stage_y_end)),
        map_dim = extent$map_dim,
        source = tiles$source,
        tiles = tiles,
        transform = list(
            method = "h5_mosaic_centers",
            region = extent$region,
            stage_units = "nm",
            image_col_axis = "stage_x_increasing",
            image_row_axis = "stage_y_decreasing",
            x_resolution_nm = x_resolution,
            y_resolution_nm = y_resolution,
            canvas_stage_extent = canvas_extent,
            source = "/Mosaic/Centers"
        ),
        diagnostics = list(tile_count = nrow(tiles), map_stage_extent = extent)
    )
}
