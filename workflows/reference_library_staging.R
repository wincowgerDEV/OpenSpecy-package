# Restart-safe helpers for the updatedv1 reference-library overhaul.
#
# These helpers deliberately remain workflow code: build_lib() owns scientific
# processing, while this file owns one-dataset-at-a-time orchestration and the
# final no-filter assembly of already completed recipe/type artifacts.

.reference_internal <- function(name) {
  getFromNamespace(name, "OpenSpecy")
}

.reference_sha256 <- function(path) {
  digest::digest(file = path, algo = "sha256", serialize = FALSE)
}

.reference_read_rds <- function(path) {
  warnings <- character()
  object <- withCallingHandlers(
    readRDS(path),
    warning = function(warning) {
      warnings <<- c(warnings, conditionMessage(warning))
      invokeRestart("muffleWarning")
    }
  )
  if (length(warnings)) {
    stop("Serialized artifact emitted warning(s): ", path, ": ",
         paste(unique(warnings), collapse = "; "), call. = FALSE)
  }
  object
}

.reference_valid_object <- function(x) {
  warnings <- character()
  valid <- is_OpenSpecy(x) && isTRUE(withCallingHandlers(
    check_OpenSpecy(x),
    warning = function(warning) {
      warnings <<- c(warnings, conditionMessage(warning))
      invokeRestart("muffleWarning")
    }
  ))
  valid && !length(warnings) &&
    ncol(x$spectra) == nrow(x$metadata) &&
    length(x$wavenumber) == nrow(x$spectra) &&
    all(is.finite(x$wavenumber)) && !anyDuplicated(x$wavenumber) &&
    !is.unsorted(x$wavenumber, strictly = TRUE)
}

.reference_metadata_rule_version <- "canonical_dataset_metadata_v1"
.reference_metadata_target_columns <- c("library_name", "spectrum_origin")
.reference_native_intensity_sources <- c(
  usgs_v7 = "USGS v7",
  legacy_ftir_nist_jdx = "The NIST Chemistry WebBook FTIR subset"
)

reference_dataset_metadata <- function(admitted, dictionary_path) {
  required <- c("slug", "origin")
  if (!is.data.frame(admitted) || !nrow(admitted) ||
      !all(required %in% names(admitted))) {
    stop("Admitted metadata requires nonempty slug and origin columns",
         call. = FALSE)
  }
  if (!is.character(dictionary_path) || length(dictionary_path) != 1L ||
      !file.exists(dictionary_path)) {
    stop("Canonical dataset dictionary does not exist", call. = FALSE)
  }
  dictionary <- data.table::fread(
    dictionary_path, encoding = "UTF-8", na.strings = c("", "NA")
  )
  if (!identical(names(dictionary), c("slug", "library_name")) ||
      anyNA(dictionary$slug) || anyNA(dictionary$library_name) ||
      any(!nzchar(trimws(dictionary$slug))) ||
      any(!nzchar(trimws(dictionary$library_name))) ||
      anyDuplicated(dictionary$slug) || anyDuplicated(dictionary$library_name)) {
    stop("Canonical dataset dictionary must contain unique nonblank slugs and library names",
         call. = FALSE)
  }
  if (any(nchar(trimws(dictionary$library_name)) < 8L) ||
      any(!grepl("[[:space:]]", dictionary$library_name))) {
    stop("Canonical library names must be descriptive rather than acronym-only",
         call. = FALSE)
  }
  slugs <- as.character(admitted$slug)
  if (anyNA(slugs) || any(!nzchar(trimws(slugs))) || anyDuplicated(slugs)) {
    stop("Admitted dataset slugs must be unique and nonblank", call. = FALSE)
  }
  missing <- setdiff(slugs, dictionary$slug)
  extra <- setdiff(dictionary$slug, slugs)
  if (length(missing) || length(extra)) {
    stop(
      "Canonical dataset dictionary coverage differs (missing: ",
      paste(missing, collapse = ", "), "; extra: ",
      paste(extra, collapse = ", "), ")", call. = FALSE
    )
  }
  origin <- tolower(trimws(as.character(admitted$origin)))
  spectrum_origin <- ifelse(
    origin == "experimental", "Observed",
    ifelse(origin %in% c("computed_solid", "computed_molecule"),
           "Computed", NA_character_)
  )
  if (anyNA(spectrum_origin)) {
    stop("Unsupported admitted origin value(s): ",
         paste(unique(origin[is.na(spectrum_origin)]), collapse = ", "),
         call. = FALSE)
  }
  index <- match(slugs, dictionary$slug)
  data.table::data.table(
    slug = slugs,
    library_name = as.character(dictionary$library_name[index]),
    detailed_origin = origin,
    spectrum_origin = spectrum_origin,
    metadata_rule_version = .reference_metadata_rule_version
  )
}

.reference_validate_dataset_metadata <- function(dataset_metadata) {
  required <- c(
    "slug", "library_name", "spectrum_origin", "metadata_rule_version"
  )
  required_values <- if (is.data.frame(dataset_metadata) &&
                         all(required %in% names(dataset_metadata))) {
    as.data.frame(dataset_metadata)[, required, drop = FALSE]
  } else NULL
  if (!is.data.frame(dataset_metadata) || !nrow(dataset_metadata) ||
      !all(required %in% names(dataset_metadata)) ||
      is.null(required_values) || anyNA(required_values) ||
      anyDuplicated(dataset_metadata$slug) ||
      any(!nzchar(trimws(as.character(dataset_metadata$slug)))) ||
      any(!nzchar(trimws(as.character(dataset_metadata$library_name)))) ||
      any(!as.character(dataset_metadata$spectrum_origin) %in%
          c("Observed", "Computed")) ||
      any(as.character(dataset_metadata$metadata_rule_version) !=
          .reference_metadata_rule_version)) {
    stop("Canonical dataset metadata is malformed", call. = FALSE)
  }
  invisible(TRUE)
}

.reference_dataset_keys <- function(metadata, source_slug) {
  # A separate dataset build has an authoritative manifest slug. Its source
  # metadata may still carry the publisher's own dataset name.
  if (!is.null(source_slug)) {
    if (!is.character(source_slug) || length(source_slug) != 1L ||
        is.na(source_slug) || !nzchar(source_slug)) {
      stop("Canonical metadata requires one nonblank source slug",
           call. = FALSE)
    }
    return(rep(source_slug, nrow(metadata)))
  }
  if (!"source_dataset" %in% names(metadata)) {
    stop("A source slug is required when source_dataset is absent",
         call. = FALSE)
  }
  as.character(metadata$source_dataset)
}

reference_apply_dataset_metadata <- function(object, dataset_metadata,
                                             source_slug = NULL,
                                             block_size = 100000L) {
  if (!.reference_valid_object(object)) {
    stop("Canonical metadata requires a valid OpenSpecy object", call. = FALSE)
  }
  .reference_validate_dataset_metadata(dataset_metadata)
  block_size <- as.integer(block_size)
  if (length(block_size) != 1L || is.na(block_size) || block_size < 1L) {
    stop("Metadata block size must be one positive integer", call. = FALSE)
  }
  metadata <- object$metadata
  if (!data.table::is.data.table(metadata)) {
    metadata <- data.table::as.data.table(metadata)
    object$metadata <- metadata
  }
  source_dataset <- .reference_dataset_keys(metadata, source_slug)
  if (anyNA(source_dataset) || any(!nzchar(source_dataset))) {
    stop("Canonical metadata requires nonblank source_dataset values",
         call. = FALSE)
  }
  map_index <- match(source_dataset, as.character(dataset_metadata$slug))
  if (anyNA(map_index)) {
    stop("Canonical metadata has unmapped source_dataset values: ",
         paste(unique(source_dataset[is.na(map_index)]), collapse = ", "),
         call. = FALSE)
  }
  rows <- nrow(metadata)
  library_name <- rep(NA_character_, rows)
  spectrum_origin <- rep(NA_character_, rows)
  starts <- seq.int(1L, max(1L, rows), by = block_size)
  if (!rows) starts <- integer()
  for (start in starts) {
    end <- min(rows, start + block_size - 1L)
    index <- start:end
    mapped <- map_index[index]
    library_name[index] <- as.character(dataset_metadata$library_name[mapped])
    spectrum_origin[index] <-
      as.character(dataset_metadata$spectrum_origin[mapped])
  }
  old_library <- if ("library_name" %in% names(metadata)) {
    as.character(metadata$library_name)
  } else rep(NA_character_, rows)
  old_origin <- if ("spectrum_origin" %in% names(metadata)) {
    as.character(metadata$spectrum_origin)
  } else rep(NA_character_, rows)
  changed <- function(old, new) {
    sum(is.na(old) != is.na(new) |
          (!is.na(old) & !is.na(new) & old != new))
  }
  data.table::setalloccol(metadata, ncol(metadata) + 2L)
  data.table::set(metadata, j = "library_name", value = library_name)
  data.table::set(metadata, j = "spectrum_origin", value = spectrum_origin)
  target_order <- intersect(
    c("library_name", "spectrum_origin"), names(metadata)
  )
  data.table::setcolorder(
    metadata, c(
      setdiff(names(metadata), target_order), target_order
    )
  )
  object$metadata <- metadata
  if (!.reference_valid_object(object) ||
      !identical(as.character(object$metadata$sample_name),
                 colnames(object$spectra))) {
    stop("Canonical metadata update broke OpenSpecy alignment", call. = FALSE)
  }
  list(
    object = object,
    telemetry = data.table::data.table(
      rows = as.integer(rows),
      chunks = as.integer(length(starts)),
      largest_block = as.integer(if (rows) min(rows, block_size) else 0L),
      changed_library_name = as.integer(changed(old_library, library_name)),
      changed_spectrum_origin = as.integer(changed(old_origin, spectrum_origin)),
      metadata_full_copy = FALSE,
      rule_version = .reference_metadata_rule_version
    )
  )
}

reference_validate_dataset_metadata_values <- function(object,
                                                       dataset_metadata,
                                                       source_slug = NULL) {
  if (!.reference_valid_object(object)) {
    stop("Canonical metadata validation requires a valid OpenSpecy object",
         call. = FALSE)
  }
  .reference_validate_dataset_metadata(dataset_metadata)
  metadata <- object$metadata
  required <- c("library_name", "spectrum_origin")
  required_values <- if (all(required %in% names(metadata))) {
    as.data.frame(metadata)[, required, drop = FALSE]
  } else NULL
  if (!all(required %in% names(metadata)) ||
      is.null(required_values) || anyNA(required_values) ||
      any(!nzchar(trimws(as.character(metadata$library_name)))) ||
      any(!as.character(metadata$spectrum_origin) %in%
          c("Observed", "Computed"))) {
    stop("Canonical metadata fields are missing, blank, or invalid",
         call. = FALSE)
  }
  source_dataset <- .reference_dataset_keys(metadata, source_slug)
  map_index <- match(source_dataset, as.character(dataset_metadata$slug))
  expected_library <- as.character(dataset_metadata$library_name[map_index])
  expected_origin <- as.character(dataset_metadata$spectrum_origin[map_index])
  actual_library <- as.character(metadata$library_name)
  actual_origin <- as.character(metadata$spectrum_origin)
  differs <- function(actual, expected) {
    is.na(actual) != is.na(expected) |
      (!is.na(actual) & !is.na(expected) & actual != expected)
  }
  mismatch <- which(
    is.na(map_index) | differs(actual_library, expected_library) |
      differs(actual_origin, expected_origin)
  )
  if (length(mismatch)) {
    examples <- head(mismatch, 5L)
    stop(
      "Canonical metadata values differ from the tracked dataset mapping ",
      "at ", length(mismatch), " row(s); examples: ",
      paste0(
        source_dataset[examples], " [library=", actual_library[examples],
        "/", expected_library[examples], "; origin=",
        actual_origin[examples], "/", expected_origin[examples], "]",
        collapse = ", "
      ), call. = FALSE
    )
  }
  invisible(TRUE)
}

.reference_material_decisions <- function(workflow_data, slug) {
  path <- file.path(workflow_data, "reference_material_decisions.csv")
  if (!file.exists(path)) return(NULL)
  rules <- data.table::fread(path, encoding = "UTF-8")
  required <- c("source_dataset", "spectrum_type", "source_sample_name",
                "spectrum_identity", "assigned_class", "decision")
  if (!all(required %in% names(rules)) ||
      any(vapply(rules[, ..required], function(values) {
        anyNA(values) || any(!nzchar(values))
      }, logical(1L))) ||
      anyDuplicated(rules[, .(source_dataset, spectrum_type, source_sample_name)]) ||
      !all(rules$spectrum_type %in% c("ftir", "raman")) ||
      !all(rules$decision %in% c("source_identity", "spectral_similarity")) ||
      any(rules$decision == "spectral_similarity" &
          !rules$assigned_class %in% c("organic matter", "mineral"))) {
    stop("Source material decisions have invalid keys or assignments",
         call. = FALSE)
  }
  scoped <- rules[source_dataset == slug]
  if (!nrow(scoped)) return(NULL)
  groups <- data.table::fread(
    file.path(workflow_data, "material_group_reference.csv"),
    encoding = "UTF-8"
  )
  routes <- match(scoped$assigned_class, groups$material_class)
  # A documented source identity can be specific even when its class is
  # "other material", as with carbonaceous pigments.
  verified_other_material <- scoped$decision == "source_identity" &
    scoped$assigned_class == "other material" &
    groups$material_type[routes] == "not plastic"
  if (anyNA(routes) || anyDuplicated(groups$material_class) ||
      anyNA(groups$material_group[routes]) ||
      any(groups$material_group[routes] == "generic" &
          !verified_other_material, na.rm = TRUE) ||
      !all(groups$material_type[routes] %in% c("plastic", "not plastic"))) {
    stop("Source material decisions require canonical material routes",
         call. = FALSE)
  }
  scoped[, `:=`(assigned_type = groups$material_type[routes],
                assigned_group = groups$material_group[routes])]
  exact <- data.table::fread(
    file.path(workflow_data, "classes_reference.csv"), encoding = "UTF-8"
  )
  hierarchy <- data.table::fread(
    file.path(workflow_data, "material_hierarchy.csv"), encoding = "UTF-8"
  )
  identity <- trimws(tolower(scoped$spectrum_identity))
  material <- exact$material[match(identity, exact$spectrum_identity)]
  exact_class <- hierarchy$material_class[match(material, hierarchy$material)]
  confirmed <- scoped$decision == "source_identity" & !is.na(exact_class) &
    exact_class == scoped$assigned_class
  scoped[, assigned_material := data.table::fifelse(confirmed, material,
                                                    assigned_class)]
  data.table::setorder(scoped, spectrum_type, source_sample_name)
  scoped
}

.reference_apply_material_decisions <- function(object, rules) {
  metadata <- object$metadata
  fields <- c("material", "material_class", "material_type", "material_group")
  if (!all(c(fields, "sample_name", "spectrum_identity") %in% names(metadata)) ||
      !identical(as.character(metadata$sample_name), colnames(object$spectra)) ||
      anyDuplicated(metadata$sample_name)) {
    stop("Material decisions require aligned source-local recipe metadata",
         call. = FALSE)
  }
  if ("reference_prior_content_id" %in% names(metadata)) {
    matched <- match(metadata$reference_prior_content_id, rules$source_sample_name)
    unmatched <- is.na(matched)
    matched[unmatched] <- match(metadata$sample_name[unmatched], rules$source_sample_name)
    rows <- which(!is.na(matched))
    retained <- matched[rows]
  } else {
    locations <- match(rules$source_sample_name, metadata$sample_name)
    retained <- which(!is.na(locations))
    rows <- locations[retained]
  }
  labels <- trimws(tolower(as.character(metadata$spectrum_identity[rows])))
  expected <- trimws(tolower(rules$spectrum_identity[retained]))
  if (!identical(labels, expected)) {
    stop("Source material decision disagrees with a retained spectrum identity",
         call. = FALSE)
  }
  prior <- as.character(metadata$material_class[rows])
  verified <- rules$decision[retained] == "source_identity"
  generic <- !is.na(prior) & prior == "other material"
  apply_rule <- verified | generic
  promotion_rows <- rows[apply_rule]
  selected <- retained[apply_rule]
  assigned_class <- rules$assigned_class[selected]
  material <- as.character(metadata$material[promotion_rows])
  keep_material <- !is.na(prior[apply_rule]) & prior[apply_rule] == assigned_class &
    !is.na(material) & nzchar(trimws(material))
  assigned_material <- rules$assigned_material
  if (is.null(assigned_material)) assigned_material <- rules$assigned_class
  material[!keep_material] <- assigned_material[selected[!keep_material]]
  values <- list(material, assigned_class, rules$assigned_type[selected],
                 rules$assigned_group[selected])
  changed <- Reduce(`|`, Map(function(column, expected) {
    existing <- as.character(metadata[[column]][promotion_rows])
    is.na(existing) | existing != expected
  }, fields, values))
  for (i in seq_along(fields)) {
    data.table::set(metadata, i = promotion_rows[changed], j = fields[i],
                    value = values[[i]][changed])
  }
  list(
    object = object,
    rules = nrow(rules),
    matched = length(unique(retained)),
    changed = sum(changed),
    preserved_specific = sum(!verified & !generic &
                               prior != rules$assigned_class[retained],
                             na.rm = TRUE),
    remaining_generic = sum(metadata$material_class == "other material",
                            na.rm = TRUE)
  )
}

.reference_recipe_types <- function(path, recipe, release_dir,
                                    dataset_metadata, source_slug,
                                    material_decisions = NULL) {
  promote <- .reference_internal(".lib_promote_rds")
  object <- .reference_read_rds(path)
  if (!is.list(object) || !length(object) ||
      !all(vapply(object, .reference_valid_object, logical(1L)))) {
    stop("Completed recipe is not a nonempty typed OpenSpecy list: ", path,
         call. = FALSE)
  }
  rows <- lapply(names(object), function(type) {
    normalized <- reference_apply_dataset_metadata(
      object[[type]], dataset_metadata = dataset_metadata,
      source_slug = source_slug
    )
    object[[type]] <- normalized$object
    reference_validate_dataset_metadata_values(
      object[[type]], dataset_metadata = dataset_metadata,
      source_slug = source_slug
    )
    type_key <- tolower(type)
    observed <- unique(tolower(as.character(
      object[[type]]$metadata$spectrum_type
    )))
    observed <- observed[!is.na(observed) & nzchar(observed)]
    if (length(observed) != 1L || !identical(observed, type_key)) {
      stop("Recipe/type artifact has inconsistent spectrum_type: ",
           recipe, "/", type, call. = FALSE)
    }
    decisions <- NULL
    if (!is.null(material_decisions)) {
      applicable <- material_decisions[spectrum_type == type_key]
      if (nrow(applicable)) {
        decisions <- .reference_apply_material_decisions(object[[type]],
                                                         applicable)
        object[[type]] <- decisions$object
      }
    }
    target <- file.path(release_dir, paste0(recipe, "_", type_key, ".rds"))
    promoted <- promote(object[[type]], target)
    row <- data.table::data.table(
      recipe = recipe,
      spectrum_type = type_key,
      spectra = as.integer(ncol(object[[type]]$spectra)),
      wavenumbers = as.integer(length(object[[type]]$wavenumber)),
      metadata_columns = as.integer(ncol(object[[type]]$metadata)),
      path = as.character(promoted$path),
      size = as.numeric(promoted$size),
      checksum_algorithm = "sha256",
      checksum = as.character(promoted$checksum),
      metadata_rule_version = .reference_metadata_rule_version,
      metadata_rows = normalized$telemetry$rows,
      metadata_chunks = normalized$telemetry$chunks,
      metadata_largest_block = normalized$telemetry$largest_block,
      metadata_full_copy = normalized$telemetry$metadata_full_copy
    )
    if (!is.null(decisions)) {
      row[, `:=`(material_decisions = decisions$rules,
                material_decisions_matched = decisions$matched,
                material_decisions_changed = decisions$changed,
                material_specific_labels_preserved = decisions$preserved_specific,
                material_generic_remaining = decisions$remaining_generic)]
    }
    row
  })
  rm(object)
  gc(verbose = FALSE, full = TRUE)
  data.table::rbindlist(rows, fill = TRUE)
}

.reference_validate_search_input <- function(search_input, slug, input_path,
                                             source_checksum, source_spectra,
                                             verify_hashes = TRUE) {
  text_fields <- c("slug", "native_path", "native_checksum", "path", "checksum",
                   "ledger_path", "ledger_sha256")
  count_fields <- c("native_records", "eligible_records", "unit_changed",
                    "unit_changed_retained")
  one_text <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  one_count <- function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0 && x == floor(x)
  }
  if (!is.list(search_input) ||
      !all(vapply(search_input[text_fields], one_text, logical(1L))) ||
      !all(vapply(search_input[count_fields], one_count, logical(1L)))) {
    stop("Prepared search input is malformed: ", slug, call. = FALSE)
  }
  original_path <- normalizePath(input_path, winslash = "/", mustWork = TRUE)
  native_path <- normalizePath(search_input$native_path, winslash = "/", mustWork = TRUE)
  removed <- search_input$native_records - search_input$eligible_records
  if (!identical(search_input$slug, slug) || !identical(native_path, original_path) ||
      basename(search_input$path) != "CleanedOS_search_input.rds" ||
      basename(dirname(search_input$path)) != "Processed" ||
      !isTRUE(search_input$minimum_contiguous_cm == 800) ||
      search_input$eligible_records < 1L || removed < 0 ||
      search_input$unit_changed > search_input$native_records ||
      search_input$unit_changed_retained > search_input$unit_changed ||
      search_input$unit_changed_retained > search_input$eligible_records ||
      search_input$unit_changed - search_input$unit_changed_retained > removed ||
      !identical(search_input$native_checksum, source_checksum) ||
      (!is.null(source_spectra) && !isTRUE(search_input$native_records == source_spectra))) {
    stop("Prepared search input differs from its admitted source: ", slug, call. = FALSE)
  }
  paths <- c(search_input$path, search_input$ledger_path)
  checksums <- c(search_input$checksum, search_input$ledger_sha256)
  quarantine <- search_input$coverage_quarantine
  if (removed > 0) {
    if (!is.list(quarantine) || !one_text(quarantine$path) ||
        !one_text(quarantine$checksum) || !isTRUE(quarantine$removals == removed)) {
      stop("Prepared search input lacks balanced coverage quarantine: ", slug, call. = FALSE)
    }
    paths <- c(paths, quarantine$path)
    checksums <- c(checksums, quarantine$checksum)
  } else if (!is.null(quarantine)) {
    stop("Unexpected coverage quarantine for prepared search input: ", slug, call. = FALSE)
  }
  if (any(!file.exists(paths)) || any(!grepl("^[0-9a-f]{64}$", checksums)) ||
      (isTRUE(verify_hashes) &&
       !identical(unname(vapply(paths, .reference_sha256, character(1L))), checksums))) {
    stop("Prepared search input files or checksums differ: ", slug, call. = FALSE)
  }
  mapped <- search_input$mapped_exclusion_ids
  if (!is.null(mapped) &&
      (!is.character(mapped) || anyNA(mapped) || anyDuplicated(mapped) ||
       any(!grepl("^[0-9a-f]{32}$", mapped)) ||
       !one_text(search_input$known_bad_sha256) ||
       !grepl("^[0-9a-f]{64}$", search_input$known_bad_sha256))) {
    stop("Prepared search input has invalid curated exclusion mappings: ", slug, call. = FALSE)
  }
  invisible(TRUE)
}

reference_build_dataset <- function(input_path, slug, workflow_data,
                                    build_fun = build_lib,
                                    source_checksum = NULL,
                                    source_spectra = NULL,
                                    dataset_metadata,
                                    progress = TRUE,
                                    search_input = NULL) {
  if (!is.character(input_path) || length(input_path) != 1L ||
      !file.exists(input_path) || basename(input_path) != "CleanedOS_raw.rds" ||
      basename(dirname(input_path)) != "Processed") {
    stop("Dataset input must be an existing Processed/CleanedOS_raw.rds",
         call. = FALSE)
  }
  if (!is.character(slug) || length(slug) != 1L || is.na(slug) ||
      !nzchar(slug)) {
    stop("'slug' must be one nonempty dataset identifier", call. = FALSE)
  }
  if (!is.null(source_checksum) &&
      (!is.character(source_checksum) || length(source_checksum) != 1L ||
       is.na(source_checksum) || !grepl("^[0-9a-f]{64}$", source_checksum))) {
    stop("'source_checksum' must be NULL or one lowercase SHA-256 value",
         call. = FALSE)
  }
  if (!is.null(source_spectra) &&
      (!is.numeric(source_spectra) || length(source_spectra) != 1L ||
       !is.finite(source_spectra) || source_spectra < 1 ||
       source_spectra != floor(source_spectra) ||
       source_spectra > .Machine$integer.max)) {
    stop("'source_spectra' must be NULL or one positive integer",
         call. = FALSE)
  }
  .reference_validate_dataset_metadata(dataset_metadata)
  dataset_metadata <- data.table::as.data.table(
    data.table::copy(dataset_metadata)
  )
  if (nrow(dataset_metadata) != 1L ||
      !identical(as.character(dataset_metadata$slug), slug)) {
    stop("Dataset build requires one matching canonical metadata row",
         call. = FALSE)
  }
  build_input_path <- input_path
  exclude_ids <- NULL
  if (!is.null(search_input)) {
    actual_checksum <- .reference_sha256(input_path)
    if (!is.null(source_checksum) && !identical(actual_checksum, source_checksum)) {
      stop("Admitted source checksum differs before preparation: ", slug, call. = FALSE)
    }
    source_checksum <- actual_checksum
    .reference_validate_search_input(search_input, slug, input_path, source_checksum, source_spectra)
    source_spectra <- search_input$native_records
    build_input_path <- search_input$path
    if (!is.null(search_input$known_bad_sha256)) {
      exclusion_path <- file.path(workflow_data, "known_bad_ids.csv")
      if (!identical(.reference_sha256(exclusion_path), search_input$known_bad_sha256)) {
        stop("Prepared search inputs use a different curated exclusion table: ", slug, call. = FALSE)
      }
      if (length(search_input$mapped_exclusion_ids)) {
        known_bad <- data.table::fread(exclusion_path, encoding = "UTF-8")$sample_name
        exclude_ids <- unique(c(known_bad, search_input$mapped_exclusion_ids))
      }
    }
  }
  output_dir <- file.path(dirname(build_input_path), "OpenSpecy_reference_library")
  material_decisions <- .reference_material_decisions(workflow_data, slug)
  # These sources carry measurement-specific native intensities. The generic
  # reflectance conversion assumes a percent scale that the sources can violate.
  convert_intensity <- !slug %in% names(.reference_native_intensity_sources) &&
    (is.null(search_input) || search_input$unit_changed == 0L)
  result <- build_fun(
    x = build_input_path,
    output_dir = output_dir,
    artifact_scope = "libraries",
    previous_library_dir = NULL,
    reuse = TRUE,
    remove_other = TRUE,
    exclude_ids = exclude_ids,
    dedupe = TRUE,
    dedupe_correlation_threshold = 0.99,
    convert_intensity = convert_intensity,
    prune = list(
      derivative = list(cross_class = FALSE, min_n = 10L),
      nobaseline = list(cross_class = FALSE, min_n = 10L)
    ),
    progress = progress,
    workflow_data = workflow_data
  )
  if (!inherits(result, "OpenSpecyLibraryOnlyReferenceBuild") ||
      !identical(sort(names(result$libraries)),
                 sort(c("raw", "derivative", "nobaseline")))) {
    stop("Dataset build did not return all three library-only recipes: ", slug,
         call. = FALSE)
  }
  processing_release_dir <- attr(result, "output_dir", exact = TRUE)
  processing_build_signature <- attr(result, "build_signature", exact = TRUE)
  metadata_contract <- list(
    schema = "OpenSpecy_dataset_canonical_metadata_v1",
    processing_build_signature = processing_build_signature,
    canonical_metadata = data.table::as.data.table(dataset_metadata)[, .(
      slug, library_name, detailed_origin, spectrum_origin,
      metadata_rule_version
    )]
  )
  if (!is.null(material_decisions)) {
    metadata_contract$material_decisions <- digest::digest(list(
      rule_version = "source_material_class_v3",
      decisions = as.list(material_decisions)
    ), algo = "sha256")
  }
  if (!is.null(search_input)) {
    .reference_validate_search_input(search_input, slug, input_path, source_checksum, source_spectra)
    if (!identical(.reference_sha256(input_path), source_checksum)) {
      stop("Admitted source checksum changed during processing: ", slug, call. = FALSE)
    }
    metadata_contract$search_input <- search_input
  }
  metadata_signature <- digest::digest(metadata_contract, algo = "sha256")
  release_dir <- file.path(
    output_dir, "releases", substr(metadata_signature, 1L, 12L)
  )
  dir.create(release_dir, recursive = TRUE, showWarnings = FALSE)
  artifact_rows <- lapply(names(result$libraries), function(recipe) {
    .reference_recipe_types(
      result$libraries[[recipe]], recipe = recipe, release_dir = release_dir,
      dataset_metadata = dataset_metadata, source_slug = slug,
      material_decisions = material_decisions
    )
  })
  artifacts <- data.table::rbindlist(artifact_rows, fill = TRUE)
  data.table::setorder(artifacts, recipe, spectrum_type)
  expected <- unique(artifacts[, .(recipe, spectrum_type)])
  if (!all(c("raw", "derivative", "nobaseline") %in% expected$recipe)) {
    stop("Promoted dataset artifacts are incomplete: ", slug, call. = FALSE)
  }
  source_info <- file.info(input_path)
  quarantine_path <- file.path(
    processing_release_dir, "quarantined_spectra.rds"
  )
  assessments_path <- file.path(processing_release_dir, "assessments.rds")
  manifest <- list(
    schema = "OpenSpecy_dataset_library_manifest_v1",
    slug = slug,
    source = data.table::data.table(
      path = normalizePath(input_path, winslash = "/", mustWork = TRUE),
      size = as.numeric(source_info$size),
      spectra = if (is.null(source_spectra)) NA_integer_ else
        as.integer(source_spectra),
      checksum_algorithm = "sha256",
      checksum = if (is.null(source_checksum)) {
        .reference_sha256(input_path)
      } else source_checksum
    ),
    build_signature = metadata_signature,
    processing_build_signature = processing_build_signature,
    policy = list(
      artifact_scope = "libraries",
      correlation_threshold = 0.99,
      correlation_operator = ">",
      convert_intensity = convert_intensity,
      prune = list(
        derivative = list(cross_class = FALSE, min_n = 10L),
        nobaseline = list(cross_class = FALSE, min_n = 10L)
      ),
      medoids = FALSE,
      models = FALSE,
      canonical_metadata = as.list(dataset_metadata[1L, .(
        slug, library_name, detailed_origin, spectrum_origin,
        metadata_rule_version
      )])
    ),
    artifacts = artifacts,
    assessments = data.table::data.table(
      path = normalizePath(assessments_path, winslash = "/", mustWork = TRUE),
      size = as.numeric(file.info(assessments_path)$size),
      checksum_algorithm = "sha256",
      checksum = .reference_sha256(assessments_path)
    ),
    quarantine = data.table::data.table(
      path = normalizePath(quarantine_path, winslash = "/", mustWork = TRUE),
      removals = as.integer(nrow(result$quarantine$removals)),
      size = as.numeric(file.info(quarantine_path)$size),
      checksum_algorithm = "sha256",
      checksum = .reference_sha256(quarantine_path)
    )
  )
  if (!is.null(material_decisions)) {
    manifest$policy$material_decision_sha256 <- metadata_contract$material_decisions
  }
  if (!is.null(search_input)) {
    manifest$search_input <- search_input
  }
  promote <- .reference_internal(".lib_promote_rds")
  manifest_path <- file.path(release_dir, "dataset_manifest.rds")
  manifest_row <- promote(manifest, manifest_path)
  pointer <- list(
    schema = "OpenSpecy_dataset_library_pointer_v1",
    slug = slug,
    source_checksum = manifest$source$checksum,
    build_signature = manifest$build_signature,
    manifest_path = normalizePath(
      manifest_path, winslash = "/", mustWork = TRUE
    ),
    manifest_checksum = as.character(manifest_row$checksum)
  )
  .reference_internal(".lib_atomic_saveRDS")(
    pointer, file.path(output_dir, "current_dataset_manifest.rds")
  )
  rm(result)
  gc(verbose = FALSE, full = TRUE)
  manifest
}

reference_validate_dataset_manifest <- function(manifest, input_path = NULL,
                                                slug = NULL,
                                                verify_hashes = TRUE) {
  if (!is.list(manifest) ||
      !identical(manifest$schema, "OpenSpecy_dataset_library_manifest_v1") ||
      !is.character(manifest$slug) || length(manifest$slug) != 1L ||
      !is.data.frame(manifest$source) || nrow(manifest$source) != 1L ||
      !is.data.frame(manifest$artifacts) || !nrow(manifest$artifacts)) {
    stop("Dataset library manifest is malformed", call. = FALSE)
  }
  if (manifest$slug %in% names(.reference_native_intensity_sources) &&
      !identical(manifest$policy$convert_intensity, FALSE)) {
    stop(.reference_native_intensity_sources[[manifest$slug]],
         " requires a dataset rebuild with native intensity units", call. = FALSE)
  }
  canonical_metadata <- tryCatch(
    data.table::as.data.table(manifest$policy$canonical_metadata),
    error = function(error) NULL
  )
  if (is.null(canonical_metadata) || nrow(canonical_metadata) != 1L) {
    stop("Dataset library manifest lacks canonical dataset metadata: ",
         manifest$slug, call. = FALSE)
  }
  .reference_validate_dataset_metadata(canonical_metadata)
  if (!identical(as.character(canonical_metadata$slug), manifest$slug)) {
    stop("Dataset library manifest canonical metadata slug differs: ",
         manifest$slug, call. = FALSE)
  }
  if (!is.null(slug) && !identical(manifest$slug, slug)) {
    stop("Dataset library manifest slug differs: ", slug, call. = FALSE)
  }
  if (!is.null(input_path)) {
    observed <- normalizePath(input_path, winslash = "/", mustWork = TRUE)
    if (!identical(as.character(manifest$source$path), observed)) {
      stop("Dataset library manifest source path differs: ", manifest$slug,
           call. = FALSE)
    }
  }
  if (!is.null(manifest$search_input)) {
    .reference_validate_search_input(
      manifest$search_input, manifest$slug, manifest$source$path,
      manifest$source$checksum, manifest$source$spectra, verify_hashes
    )
    if (manifest$search_input$unit_changed > 0L &&
        !identical(manifest$policy$convert_intensity, FALSE)) {
      stop("Prepared absorbance must be built without generic intensity conversion: ",
           manifest$slug, call. = FALSE)
    }
  }
  expected_recipes <- c("raw", "derivative", "nobaseline")
  if (!all(expected_recipes %in% manifest$artifacts$recipe) ||
      anyDuplicated(manifest$artifacts[, c("recipe", "spectrum_type")])) {
    stop("Dataset library manifest recipe/type coverage is incomplete: ",
         manifest$slug, call. = FALSE)
  }
  paths <- c(
    as.character(manifest$source$path),
    as.character(manifest$artifacts$path),
    as.character(manifest$assessments$path),
    as.character(manifest$quarantine$path)
  )
  checksums <- c(
    as.character(manifest$source$checksum),
    as.character(manifest$artifacts$checksum),
    as.character(manifest$assessments$checksum),
    as.character(manifest$quarantine$checksum)
  )
  if (any(!file.exists(paths))) {
    stop("Dataset library manifest path is missing: ", manifest$slug,
         call. = FALSE)
  }
  if (isTRUE(verify_hashes)) {
    actual <- unname(vapply(paths, .reference_sha256, character(1L)))
    if (!identical(actual, checksums)) {
      stop("Dataset library manifest checksum differs: ", manifest$slug,
           call. = FALSE)
    }
  }
  invisible(TRUE)
}

reference_read_dataset_manifest <- function(input_path, slug,
                                            verify_hashes = TRUE,
                                            search_input = NULL) {
  build_input_path <- if (is.null(search_input)) input_path else search_input$path
  output_dir <- file.path(dirname(build_input_path), "OpenSpecy_reference_library")
  pointer_path <- file.path(output_dir, "current_dataset_manifest.rds")
  if (!file.exists(pointer_path)) {
    stop("Dataset library pointer is missing: ", slug, call. = FALSE)
  }
  pointer <- .reference_read_rds(pointer_path)
  if (!is.list(pointer) ||
      !identical(pointer$schema, "OpenSpecy_dataset_library_pointer_v1") ||
      !identical(pointer$slug, slug) ||
      !file.exists(pointer$manifest_path) ||
      !identical(.reference_sha256(pointer$manifest_path),
                 pointer$manifest_checksum)) {
    stop("Dataset library pointer is invalid: ", slug, call. = FALSE)
  }
  manifest <- .reference_read_rds(pointer$manifest_path)
  reference_validate_dataset_manifest(
    manifest, input_path = input_path, slug = slug,
    verify_hashes = verify_hashes
  )
  if (!identical(manifest$search_input, search_input)) {
    stop("Dataset library manifest search preparation differs: ", slug, call. = FALSE)
  }
  manifest
}

.reference_read_search_input_index <- function(path, admitted) {
  index <- .reference_read_rds(path)
  if (!is.list(index) || !identical(index$schema, "OpenSpecy_dataset_search_inputs_v1") ||
      !is.data.frame(index$covered_sources) ||
      !all(c("slug", "checksum") %in% names(index$covered_sources)) ||
      anyDuplicated(index$covered_sources$slug) || !is.list(index$prepared) ||
      anyDuplicated(names(index$prepared)) ||
      !setequal(index$covered_sources$slug, admitted$slug) ||
      !all(names(index$prepared) %in% admitted$slug)) {
    stop("Search input index must describe the complete admitted source roster", call. = FALSE)
  }
  covered <- match(admitted$slug, index$covered_sources$slug)
  if (!identical(index$covered_sources$checksum[covered], admitted$output_sha256)) {
    stop("Search input index was prepared against a different source snapshot", call. = FALSE)
  }
  index$prepared
}

.reference_join_typed_paths <- function(paths, expected_counts, source_slugs,
                                        dataset_metadata, recipe, type,
                                        release_dir, signature,
                                        progress = TRUE) {
  if (!length(paths) || any(!file.exists(paths))) {
    stop("Final join requires existing typed artifact paths", call. = FALSE)
  }
  if (length(expected_counts) != length(paths) ||
      length(source_slugs) != length(paths) ||
      anyNA(source_slugs) || any(!nzchar(source_slugs)) ||
      anyDuplicated(source_slugs)) {
    stop("Final join requires one unique dataset slug per typed artifact path",
         call. = FALSE)
  }
  input_hashes <- vapply(paths, .reference_sha256, character(1L))
  safe <- gsub("[^A-Za-z0-9_.-]+", "_", paste(recipe, type, sep = "_"))
  checkpoint_dir <- file.path(dirname(dirname(release_dir)), "checkpoints")
  dir.create(checkpoint_dir, recursive = TRUE, showWarnings = FALSE)
  staging_dir <- tempfile(
    paste0("join-", safe, "-"),
    tmpdir = checkpoint_dir
  )
  dir.create(staging_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(staging_dir)) {
    stop("Could not create final-join staging directory", call. = FALSE)
  }
  on.exit({
    normalized <- normalizePath(staging_dir, winslash = "/", mustWork = FALSE)
    parent <- normalizePath(checkpoint_dir, winslash = "/", mustWork = FALSE)
    if (startsWith(normalized, paste0(parent, "/join-")) &&
        dir.exists(staging_dir)) {
      unlink(staging_dir, recursive = TRUE, force = TRUE)
    }
  }, add = TRUE)

  build_core <- .reference_internal(".lib_build_core")
  core <- build_core(
    x = paths,
    recipes = stats::setNames(list(list()), recipe),
    range = "full",
    res = 6,
    id_col = "sample_name",
    exclude_ids = NULL,
    dedupe = FALSE,
    dedupe_correlation_threshold = NULL,
    metadata_lookups = NULL,
    material_hierarchy = NULL,
    metadata_name_lookup = NULL,
    clean_metadata_values = FALSE,
    convert_intensity = FALSE,
    restrict_range_args = NULL,
    signal_noise = FALSE,
    assess = FALSE,
    prune = NULL,
    progress = progress,
    .recipe_staging_dir = staging_dir
  )
  if (.reference_internal(".lib_is_staged_recipe_collection")(core)) {
    object <- .reference_internal(".lib_materialize_staged_recipe")(
      core$artifacts[[recipe]]
    )
  } else {
    object <- core[[recipe]]
  }
  rm(core)
  expand_metadata <- .reference_internal(".lib_expand_staged_metadata")
  object$metadata <- expand_metadata(object$metadata)
  gc(verbose = FALSE, full = TRUE)
  if (!.reference_valid_object(object)) {
    stop("Final joined type is not a valid OpenSpecy object: ",
         recipe, "/", type, call. = FALSE)
  }
  observed_type <- unique(tolower(as.character(object$metadata$spectrum_type)))
  observed_type <- observed_type[!is.na(observed_type) & nzchar(observed_type)]
  if (length(observed_type) != 1L || !identical(observed_type, type)) {
    stop("Final joined type has inconsistent spectrum_type: ",
         recipe, "/", type, call. = FALSE)
  }
  expected_counts <- as.numeric(expected_counts)
  if (anyNA(expected_counts) || any(!is.finite(expected_counts)) ||
      any(expected_counts < 1) || any(expected_counts != floor(expected_counts))) {
    stop("Final join requires positive integer source counts", call. = FALSE)
  }
  expected <- sum(expected_counts)
  if (!identical(as.numeric(ncol(object$spectra)), expected)) {
    stop("Final join changed the retained spectrum count for ",
         recipe, "/", type, call. = FALSE)
  }
  source_dataset <- rep(source_slugs, times = as.integer(expected_counts))
  ids <- as.character(object$metadata$sample_name)
  if (length(source_dataset) != length(ids)) {
    stop("Final join source provenance is not aligned with retained spectra: ",
         recipe, "/", type, call. = FALSE)
  }
  if (anyNA(ids) || any(!nzchar(ids))) {
    stop("Final joined type requires nonempty sample_name IDs: ",
         recipe, "/", type, call. = FALSE)
  }
  source_starts <- cumsum(c(1L, head(as.integer(expected_counts), -1L)))
  source_ends <- cumsum(as.integer(expected_counts))
  local_duplicates <- vapply(seq_along(source_starts), function(i) {
    anyDuplicated(ids[source_starts[[i]]:source_ends[[i]]]) > 0L
  }, logical(1L))
  if (any(local_duplicates)) {
    stop("Final joined type contains dataset-local duplicate sample_name IDs: ",
         paste(source_slugs[local_duplicates], collapse = ", "), call. = FALSE)
  }
  temporary_ids <- make.unique(ids, sep = ".")
  if (!identical(temporary_ids, colnames(object$spectra))) {
    stop("Final joined type has misaligned staged sample_name IDs: ",
         recipe, "/", type, call. = FALSE)
  }
  object$metadata$source_dataset <- source_dataset
  object$metadata$source_sample_name <- ids
  reference_validate_dataset_metadata_values(
    object, dataset_metadata = dataset_metadata
  )
  collision <- duplicated(ids) | duplicated(ids, fromLast = TRUE)
  collision_groups <- unique(ids[collision])
  if (any(collision)) {
    ids[collision] <- paste(source_dataset[collision], ids[collision], sep = "::")
    object$metadata$sample_name <- ids
    colnames(object$spectra) <- ids
  }
  if (anyDuplicated(ids) || !identical(ids, colnames(object$spectra))) {
    stop("Dataset-qualified final sample_name IDs are not globally unique: ",
         recipe, "/", type, call. = FALSE)
  }
  object <- .reference_internal(".lib_slim_reference_object")(object)
  target <- file.path(release_dir, paste0(recipe, "_", type, ".rds"))
  promoted <- .reference_internal(".lib_promote_rds")(object, target)
  final_wavenumbers <- length(object$wavenumber)
  metadata_columns <- ncol(object$metadata)
  rm(object)
  gc(verbose = FALSE, full = TRUE)
  if (!identical(unname(vapply(paths, .reference_sha256, character(1L))),
                 unname(input_hashes))) {
    stop("Final-join input changed while it was being consumed: ",
         recipe, "/", type, call. = FALSE)
  }
  data.table::data.table(
    recipe = recipe,
    spectrum_type = type,
    spectra = as.integer(expected),
    wavenumbers = as.integer(final_wavenumbers),
    metadata_columns = as.integer(metadata_columns),
    sources = as.integer(length(paths)),
    path = as.character(promoted$path),
    size = as.numeric(promoted$size),
    checksum_algorithm = "sha256",
    checksum = as.character(promoted$checksum),
    join_signature = signature,
    dedupe = FALSE,
    cross_dataset_removals = 0L,
    cross_dataset_id_collision_groups = as.integer(length(collision_groups)),
    cross_dataset_id_collision_rows = as.integer(sum(collision)),
    id_collision_policy =
      "qualify_colliding_sample_name_with_dataset_slug_v1"
  )
}

reference_join_dataset_manifests <- function(manifests, output_dir,
                                             progress = TRUE) {
  if (!is.list(manifests) || !length(manifests)) {
    stop("Final join requires one or more dataset manifests", call. = FALSE)
  }
  manifest_slugs <- vapply(manifests, `[[`, character(1L), "slug")
  if (anyNA(manifest_slugs) || any(!nzchar(manifest_slugs)) ||
      anyDuplicated(manifest_slugs)) {
    stop("Final join requires globally unique dataset manifest slugs",
         call. = FALSE)
  }
  invisible(lapply(manifests, reference_validate_dataset_manifest,
                   verify_hashes = FALSE))
  dataset_metadata <- data.table::rbindlist(lapply(manifests, function(x) {
    data.table::as.data.table(x$policy$canonical_metadata)
  }), fill = TRUE)
  .reference_validate_dataset_metadata(dataset_metadata)
  if (!identical(as.character(dataset_metadata$slug), manifest_slugs)) {
    stop("Dataset manifest order differs from canonical metadata order",
         call. = FALSE)
  }
  source_rows <- data.table::rbindlist(lapply(manifests, function(manifest) {
    data.table::copy(manifest$artifacts)[, slug := manifest$slug]
  }), fill = TRUE)
  data.table::setcolorder(
    source_rows, c("slug", setdiff(names(source_rows), "slug"))
  )
  join_contract <- list(
    schema = "OpenSpecy_final_library_join_v2",
    artifact_checksums = source_rows[, .(
      slug, recipe, spectrum_type, spectra, checksum
    )],
    canonical_metadata = dataset_metadata[, .(
      slug, library_name, detailed_origin, spectrum_origin,
      metadata_rule_version
    )],
    policy = list(
      range = "full", res = 6, dedupe = FALSE,
      cross_dataset_removals = FALSE,
      id_collision_policy =
        "qualify_colliding_sample_name_with_dataset_slug_v1",
      medoids = FALSE, models = FALSE
    )
  )
  search_inputs <- lapply(manifests, function(x) x$search_input)
  if (any(!vapply(search_inputs, is.null, logical(1L)))) {
    join_contract$search_inputs <- search_inputs
  }
  signature <- digest::digest(join_contract, algo = "sha256")
  release_dir <- file.path(output_dir, "releases", substr(signature, 1L, 12L))
  dir.create(release_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(output_dir, "checkpoints"), recursive = TRUE,
             showWarnings = FALSE)

  groups <- split(
    seq_len(nrow(source_rows)),
    paste(source_rows$recipe, source_rows$spectrum_type, sep = "\r")
  )
  typed_rows <- lapply(groups, function(rows) {
    group <- source_rows[rows]
    .reference_join_typed_paths(
      paths = as.character(group$path),
      expected_counts = group$spectra,
      source_slugs = as.character(group$slug),
      dataset_metadata = dataset_metadata,
      recipe = group$recipe[[1L]],
      type = group$spectrum_type[[1L]],
      release_dir = release_dir,
      signature = signature,
      progress = progress
    )
  })
  typed <- data.table::rbindlist(typed_rows, fill = TRUE)
  data.table::setorder(typed, recipe, spectrum_type)

  promote <- .reference_internal(".lib_promote_rds")
  recipe_rows <- lapply(unique(typed$recipe), function(recipe_name) {
    rows <- typed[recipe == recipe_name]
    objects <- lapply(rows$path, .reference_read_rds)
    names(objects) <- rows$spectrum_type
    if (!all(vapply(objects, .reference_valid_object, logical(1L)))) {
      stop("Final recipe bundle contains an invalid typed object: ", recipe_name,
           call. = FALSE)
    }
    promoted <- promote(
      objects, file.path(release_dir, paste0(recipe_name, ".rds"))
    )
    spectra <- sum(vapply(objects, function(x) ncol(x$spectra), integer(1L)))
    rm(objects)
    gc(verbose = FALSE, full = TRUE)
    data.table::data.table(
      recipe = recipe_name,
      spectra = as.integer(spectra),
      types = nrow(rows),
      path = as.character(promoted$path),
      size = as.numeric(promoted$size),
      checksum_algorithm = "sha256",
      checksum = as.character(promoted$checksum)
    )
  })
  recipes <- data.table::rbindlist(recipe_rows, fill = TRUE)
  data.table::setorder(recipes, recipe)
  index <- list(
    schema = "OpenSpecy_final_reference_libraries_v1",
    build_signature = signature,
    policy = list(
      artifact_scope = "libraries",
      final_join_dedupe = FALSE,
      cross_dataset_removals = FALSE,
      medoids = FALSE,
      models = FALSE
    ),
    sources = source_rows,
    typed_artifacts = typed,
    libraries = recipes,
    dataset_manifests = stats::setNames(lapply(manifests, function(x) {
      record <- list(
        slug = x$slug,
        build_signature = x$build_signature,
        source_path = x$source$path,
        source_checksum = x$source$checksum,
        source_spectra = x$source$spectra,
        assessments_path = x$assessments$path,
        assessments_checksum = x$assessments$checksum,
        quarantine_path = x$quarantine$path,
        quarantine_checksum = x$quarantine$checksum,
        quarantine_removals = x$quarantine$removals,
        canonical_metadata = x$policy$canonical_metadata
      )
      if (!is.null(x$search_input)) {
        record$search_input <- x$search_input
      }
      record
    }), vapply(manifests, `[[`, character(1L), "slug"))
  )
  index_row <- promote(
    index, file.path(release_dir, "reference_library_build.rds")
  )
  pointer <- list(
    schema = "OpenSpecy_final_reference_library_pointer_v1",
    build_signature = signature,
    release_dir = normalizePath(release_dir, winslash = "/", mustWork = TRUE),
    index_path = as.character(index_row$path),
    index_checksum = as.character(index_row$checksum)
  )
  .reference_internal(".lib_atomic_saveRDS")(
    pointer, file.path(output_dir, "current_reference_library.rds")
  )
  index
}

reference_freeze_overhaul_contract <- function(admitted, manifest_path,
                                               output_dir, package_dir,
                                               comparator_dir,
                                               probe_evidence_path,
                                               search_input_index_path = NULL) {
  required <- c(
    "slug", "raw_sha256", "output_path", "output_sha256", "cleaner_path",
    "cleaner_sha256"
  )
  if (!is.data.frame(admitted) || !all(required %in% names(admitted)) ||
      !nrow(admitted)) {
    stop("Admitted intake rows are incomplete for the frozen contract",
         call. = FALSE)
  }
  if (!is.character(probe_evidence_path) ||
      length(probe_evidence_path) != 1L ||
      !file.exists(probe_evidence_path)) {
    stop("Frozen representative-probe evidence does not exist",
         call. = FALSE)
  }
  code_paths <- sort(unique(c(
    file.path(package_dir, c("DESCRIPTION", "NAMESPACE")),
    list.files(
      file.path(package_dir, "R"), pattern = "[.]R$", full.names = TRUE
    ),
    file.path(package_dir, c(
      "workflows/reference_intake.R",
      "workflows/reference_library_staging.R",
      "workflows/OpenSpecy_reference_library.R"
    ))
  )))
  workflow_paths <- list.files(
    file.path(package_dir, "workflows", "data"),
    pattern = "[.]csv$", full.names = TRUE
  )
  consumed <- c(manifest_path, code_paths, workflow_paths,
                probe_evidence_path, search_input_index_path)
  if (any(!file.exists(consumed))) {
    stop("Frozen contract input is missing: ",
         paste(consumed[!file.exists(consumed)], collapse = ", "),
         call. = FALSE)
  }
  if (!dir.exists(comparator_dir)) {
    stop("Frozen comparator release does not exist: ", comparator_dir,
         call. = FALSE)
  }
  comparator_paths <- list.files(
    comparator_dir, full.names = TRUE, recursive = TRUE, all.files = TRUE,
    no.. = TRUE
  )
  comparator_paths <- comparator_paths[file.exists(comparator_paths) &
    !file.info(comparator_paths)$isdir]
  if (!length(comparator_paths)) {
    stop("Frozen comparator release contains no files", call. = FALSE)
  }
  runtime_packages <- c("OpenSpecy", "data.table", "digest", "hdf5r")
  contract <- list(
    schema = "OpenSpecy_reference_overhaul_contract_v1",
    manifest = data.table::data.table(
      path = normalizePath(manifest_path, winslash = "/", mustWork = TRUE),
      checksum = .reference_sha256(manifest_path)
    ),
    admitted = admitted[, required, with = FALSE],
    consumed = data.table::data.table(
      path = normalizePath(consumed, winslash = "/", mustWork = TRUE),
      checksum = vapply(consumed, .reference_sha256, character(1L))
    ),
    output_dir = normalizePath(
      output_dir, winslash = "/", mustWork = FALSE
    ),
    comparator = data.table::data.table(
      path = normalizePath(
        comparator_paths, winslash = "/", mustWork = TRUE
      ),
      checksum = vapply(comparator_paths, .reference_sha256, character(1L))
    ),
    representative_probes = list(
      path = normalizePath(
        probe_evidence_path, winslash = "/", mustWork = TRUE
      ),
      checksum = .reference_sha256(probe_evidence_path),
      evidence = .reference_read_rds(probe_evidence_path)
    ),
    policy = list(
      datasets = nrow(admitted),
      source_hash_block = 20000L,
      correlation_query_block = 256L,
      correlation_candidate_block = 5000L,
      merge_block = 5000L,
      recipe_block = 5000L,
      metadata_join_block = 100000L,
      diagnostic_value_limit = 1000L,
      gc_interval = 10L,
      staged_completion_threshold = 250000L,
      storage_mode = "file_backed",
      correlation_threshold = 0.99,
      correlation_operator = ">",
      final_join_dedupe = FALSE,
      maximum_ram_fraction = 0.80,
      minimum_free_disk_bytes = 75 * 1024^3,
      no_progress_seconds = 600L,
      runtime_overrun_multiplier = 2,
      changed_contract_requires_fresh_target = TRUE,
      artifact_scope = "libraries",
      medoids = FALSE,
      models = FALSE
    ),
    runtime = list(
      R = R.version.string,
      platform = R.version$platform,
      packages = stats::setNames(vapply(runtime_packages, function(package) {
        if (!requireNamespace(package, quietly = TRUE)) return(NA_character_)
        as.character(utils::packageVersion(package))
      }, character(1L)), runtime_packages)
    )
  )
  signature <- digest::digest(contract, algo = "sha256")
  contract$signature <- signature
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(output_dir, "frozen_contract.rds")
  if (file.exists(path)) {
    existing <- .reference_read_rds(path)
    if (!identical(existing, contract)) {
      stop("Frozen overhaul contract changed; use a fresh output target",
           call. = FALSE)
    }
  } else {
    .reference_internal(".lib_atomic_saveRDS")(contract, path)
  }
  contract
}
