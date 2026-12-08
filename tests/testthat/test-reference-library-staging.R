reference_staging_helpers <- local({
  roots <- c(
    testthat::test_path("..", ".."),
    Sys.getenv("GITHUB_WORKSPACE", unset = "")
  )
  candidates <- file.path(
    unique(roots[nzchar(roots)]), "workflows", "reference_library_staging.R"
  )
  existing <- candidates[file.exists(candidates)]
  if (!length(existing)) {
    NULL
  } else {
    staging_path <- normalizePath(existing[[1L]], winslash = "/", mustWork = TRUE)
    workflow_root <- dirname(staging_path)
    helper_environment <- new.env(parent = environment())
    sys.source(staging_path, envir = helper_environment)
    patch_path <- file.path(
      workflow_root, "patch_reference_library_metadata.R"
    )
    if (file.exists(patch_path)) {
      sys.source(patch_path, envir = helper_environment)
    }
    attr(helper_environment, "workflow_root") <- workflow_root
    helper_environment
  }
})

staging_fixture <- function(prefix, wavenumber, offset = 0) {
  spectra <- cbind(
    seq_along(wavenumber) + offset,
    rev(seq_along(wavenumber)) + offset
  )
  colnames(spectra) <- paste0(prefix, "_", seq_len(ncol(spectra)))
  as_OpenSpecy(
    wavenumber,
    spectra = spectra,
    metadata = data.table::data.table(
      sample_name = colnames(spectra),
      spectrum_identity = paste0("polyethylene_", seq_len(ncol(spectra))),
      organization = prefix,
      user_name = prefix,
      spectrum_type = "ftir",
      intensity_units = "absorbance",
      origin = "experimental"
    ),
    attributes = list(intensity_unit = "absorbance")
  )
}

staging_dataset_manifest <- function(root, slug, object) {
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  source <- file.path(root, "CleanedOS_raw.rds")
  saveRDS(object, source)
  canonical <- data.table::data.table(
    slug = slug,
    library_name = paste("Descriptive", toupper(slug), "Reference Library"),
    detailed_origin = if (slug == "b") "computed_molecule" else "experimental",
    spectrum_origin = if (slug == "b") "Computed" else "Observed",
    metadata_rule_version = "canonical_dataset_metadata_v1"
  )
  object <- reference_staging_helpers$reference_apply_dataset_metadata(
    object, dataset_metadata = canonical, source_slug = slug, block_size = 1L
  )$object
  artifact_rows <- lapply(
    c("raw", "derivative", "nobaseline"), function(recipe) {
      path <- file.path(root, paste0(recipe, "_ftir.rds"))
      saveRDS(object, path)
      data.table::data.table(
        recipe = recipe,
        spectrum_type = "ftir",
        spectra = ncol(object$spectra),
        wavenumbers = length(object$wavenumber),
        metadata_columns = ncol(object$metadata),
        path = normalizePath(path, winslash = "/", mustWork = TRUE),
        size = as.numeric(file.info(path)$size),
        checksum_algorithm = "sha256",
        checksum = reference_staging_helpers$.reference_sha256(path)
      )
    }
  )
  assessment <- file.path(root, "assessments.rds")
  quarantine <- file.path(root, "quarantined_spectra.rds")
  saveRDS(list(), assessment)
  saveRDS(list(), quarantine)
  list(
    schema = "OpenSpecy_dataset_library_manifest_v1",
    slug = slug,
    source = data.table::data.table(
      path = normalizePath(source, winslash = "/", mustWork = TRUE),
      size = as.numeric(file.info(source)$size),
      checksum_algorithm = "sha256",
      checksum = reference_staging_helpers$.reference_sha256(source)
    ),
    build_signature = paste0("fixture-", slug),
    policy = list(
      medoids = FALSE, models = FALSE,
      canonical_metadata = as.list(canonical)
    ),
    artifacts = data.table::rbindlist(artifact_rows),
    assessments = data.table::data.table(
      path = normalizePath(assessment, winslash = "/", mustWork = TRUE),
      size = as.numeric(file.info(assessment)$size),
      checksum_algorithm = "sha256",
      checksum = reference_staging_helpers$.reference_sha256(assessment)
    ),
    quarantine = data.table::data.table(
      path = normalizePath(quarantine, winslash = "/", mustWork = TRUE),
      removals = 0L,
      size = as.numeric(file.info(quarantine)$size),
      checksum_algorithm = "sha256",
      checksum = reference_staging_helpers$.reference_sha256(quarantine)
    )
  )
}

test_that("USGS and NIST manifests require source-native intensity processing", {
  skip_if(is.null(reference_staging_helpers),
          "repository-only staging helpers are unavailable")
  object <- staging_fixture("native", seq(1000, 1060, by = 6))
  validate <- reference_staging_helpers$reference_validate_dataset_manifest

  for (slug in c("usgs_v7", "legacy_ftir_nist_jdx")) {
    manifest <- staging_dataset_manifest(tempfile("native-units-"), slug, object)
    expect_error(validate(manifest), "requires a dataset rebuild")
    manifest$policy$convert_intensity <- TRUE
    expect_error(validate(manifest), "requires a dataset rebuild")
    manifest$policy$convert_intensity <- FALSE
    expect_true(validate(manifest))
  }
  standard <- staging_dataset_manifest(tempfile("standard-units-"), "ordinary", object)
  standard$policy$convert_intensity <- TRUE
  expect_true(validate(standard))
})

test_that("prepared search inputs retain native and coverage provenance", {
  skip_if(is.null(reference_staging_helpers),
          "repository-only staging helpers are unavailable")
  stage <- reference_staging_helpers
  root <- tempfile("prepared-search-")
  native_dir <- file.path(root, "native", "Processed")
  prepared_dir <- file.path(root, "candidate", "Processed")
  dir.create(native_dir, recursive = TRUE)
  dir.create(prepared_dir, recursive = TRUE)
  native_path <- file.path(native_dir, "CleanedOS_raw.rds")
  prepared_path <- file.path(prepared_dir, "CleanedOS_search_input.rds")
  ledger_path <- file.path(prepared_dir, "search_input_disposition.csv")
  quarantine_path <- file.path(prepared_dir, "search_input_quarantine.rds")
  native <- staging_fixture("a", seq(600, 1800, by = 6))
  saveRDS(native, native_path)
  saveRDS(filter_spec(native, 1L), prepared_path)
  saveRDS(filter_spec(native, 2L), quarantine_path)
  writeLines(c("id,retained", "a_1,TRUE", "a_2,FALSE"), ledger_path)
  sha <- stage$.reference_sha256
  prepared <- list(
    slug = "a", native_path = native_path, native_checksum = sha(native_path),
    native_records = 2L, path = prepared_path, checksum = sha(prepared_path),
    eligible_records = 1L, unit_changed = 1L, unit_changed_retained = 1L,
    minimum_contiguous_cm = 800, ledger_path = ledger_path, ledger_sha256 = sha(ledger_path),
    coverage_quarantine = list(
      path = quarantine_path, checksum = sha(quarantine_path), removals = 1L
    )
  )
  canonical <- data.table::data.table(
    slug = "a", library_name = "Descriptive Prepared Reference Library",
    detailed_origin = "experimental", spectrum_origin = "Observed",
    metadata_rule_version = "canonical_dataset_metadata_v1"
  )
  build_prepared <- function(x, output_dir, artifact_scope, convert_intensity, ...) {
    expect_identical(x, prepared_path)
    expect_identical(artifact_scope, "libraries")
    expect_false(convert_intensity)
    dir.create(output_dir)
    expect_identical(
      normalizePath(output_dir, winslash = "/", mustWork = TRUE),
      normalizePath(file.path(prepared_dir, "OpenSpecy_reference_library"),
                    winslash = "/", mustWork = TRUE)
    )
    recipes <- c("raw", "derivative", "nobaseline")
    recipe_paths <- stats::setNames(file.path(output_dir, paste0(recipes, ".rds")), recipes)
    for (path in recipe_paths) {
      saveRDS(list(ftir = readRDS(x)), path)
    }
    saveRDS(list(), file.path(output_dir, "assessments.rds"))
    saveRDS(list(), file.path(output_dir, "quarantined_spectra.rds"))
    structure(
      list(libraries = recipe_paths, quarantine = list(removals = data.frame())),
      class = c("OpenSpecyLibraryOnlyReferenceBuild", "list"),
      output_dir = output_dir, build_signature = "prepared-unit-test"
    )
  }

  manifest <- stage$reference_build_dataset(
    native_path, "a", root, build_fun = build_prepared, dataset_metadata = canonical,
    search_input = prepared, progress = FALSE
  )
  expect_identical(manifest$search_input, prepared)
  expect_true(stage$reference_validate_dataset_manifest(manifest, native_path))
  expect_identical(
    stage$reference_read_dataset_manifest(native_path, "a", search_input = prepared),
    manifest
  )
  expect_identical(sha(native_path), prepared$native_checksum)
  expect_false(file.exists(file.path(native_dir, "OpenSpecy_reference_library")))
  manifest$policy$convert_intensity <- TRUE
  expect_error(stage$reference_validate_dataset_manifest(manifest), "without generic intensity conversion")
  manifest$policy$convert_intensity <- FALSE
  writeLines("altered", ledger_path)
  expect_error(stage$reference_validate_dataset_manifest(manifest), "checksums differ")
})

test_that("dataset promotion uses the manifest slug for native source names", {
  skip_if(is.null(reference_staging_helpers),
          "repository-only staging helpers are unavailable")
  object <- staging_fixture("a", seq(1000, 1060, by = 6))
  object$metadata[, source_dataset := "native publisher name"]
  mapping <- data.table::data.table(
    slug = "a", library_name = "Descriptive Native Library",
    spectrum_origin = "Observed",
    metadata_rule_version = "canonical_dataset_metadata_v1"
  )
  normalize <- reference_staging_helpers$reference_apply_dataset_metadata
  validate <- reference_staging_helpers$reference_validate_dataset_metadata_values
  result <- normalize(object, mapping, source_slug = "a")$object
  expect_identical(result$metadata$source_dataset, rep("native publisher name", 2L))
  expect_identical(result$metadata$library_name, rep("Descriptive Native Library", 2L))
  expect_true(validate(result, mapping, source_slug = "a"))
  expect_error(validate(result, mapping), "values differ")
})

test_that("verified source identities can use a specific polymer class", {
  skip_if(is.null(reference_staging_helpers),
          "repository-only staging helpers are unavailable")
  tables <- tempfile("source-material-tables-")
  dir.create(tables)
  data.table::fwrite(data.table::data.table(
    material_class = c("polyacrylates", "other plastic", "other material"),
    material_type = c("plastic", "plastic", "not plastic"),
    material_group = c("acrylic", "generic", "generic")
  ), file.path(tables, "material_group_reference.csv"))
  data.table::fwrite(data.table::data.table(
    spectrum_identity = "eudragit", material = "eudragit"
  ), file.path(tables, "classes_reference.csv"))
  data.table::fwrite(data.table::data.table(
    material = "eudragit", material_class = "polyacrylates"
  ), file.path(tables, "material_hierarchy.csv"))
  file <- file.path(tables, "reference_material_decisions.csv")
  rule <- data.table::data.table(
    source_dataset = "pharmaceutical", spectrum_type = "raman",
    source_sample_name = "verified_id", spectrum_identity = "eudragit",
    assigned_class = "polyacrylates", decision = "source_identity"
  )
  data.table::fwrite(rule, file)
  scoped <- reference_staging_helpers$.reference_material_decisions
  verified <- scoped(tables, rule$source_dataset)
  expect_identical(verified$assigned_type, "plastic")
  expect_identical(verified$assigned_group, "acrylic")
  expect_identical(verified$assigned_material, "eudragit")
  rule[, decision := "spectral_similarity"]
  data.table::fwrite(rule, file)
  expect_error(scoped(tables, rule$source_dataset), "invalid keys or assignments")
  rule[, `:=`(decision = "source_identity", assigned_class = "other plastic")]
  data.table::fwrite(rule, file)
  expect_error(scoped(tables, rule$source_dataset), "canonical material routes")
  rule[, assigned_class := "other material"]
  data.table::fwrite(rule, file)
  verified_nonplastic <- scoped(tables, rule$source_dataset)
  expect_identical(verified_nonplastic$assigned_type, "not plastic")
  expect_identical(verified_nonplastic$assigned_group, "generic")
  expect_identical(verified_nonplastic$assigned_material, "other material")
  rule[, decision := "spectral_similarity"]
  data.table::fwrite(rule, file)
  expect_error(scoped(tables, rule$source_dataset), "invalid keys or assignments")
})

test_that("source class rules preserve specific labels and spectral payloads", {
  skip_if(is.null(reference_staging_helpers),
          "repository-only staging helpers are unavailable")
  object <- staging_fixture("test_source", seq(1000, 1060, by = 6))
  object$metadata[, `:=`(
    material = c("other material", "polyethylene"),
    material_class = c("other material", "polyethylene"),
    material_type = c("not plastic", "plastic"),
    material_group = c("generic", "polymer")
  )]
  before_attributes <- attributes(object)
  before <- data.table::copy(object)
  decisions <- data.table::data.table(
    source_sample_name = c(object$metadata$sample_name, "absent_reference"),
    spectrum_identity = c(object$metadata$spectrum_identity, "absent material"),
    assigned_class = c("organic matter", "mineral", "mineral"),
    assigned_type = "not plastic", assigned_group = "non-polymer",
    decision = "spectral_similarity"
  )
  apply <- reference_staging_helpers$.reference_apply_material_decisions
  inferred <- apply(object, decisions)
  expect_identical(inferred$matched, 2L)
  expect_identical(inferred$changed, 1L)
  expect_identical(inferred$preserved_specific, 1L)
  expect_identical(inferred$object$metadata$material_class,
                   c("organic matter", "polyethylene"))
  expect_identical(inferred$object$spectra, before$spectra)
  expect_identical(inferred$object$wavenumber, before$wavenumber)
  expect_identical(attributes(inferred$object), before_attributes)
  expect_identical(inferred$object$metadata$spectrum_identity,
                   before$metadata$spectrum_identity)
  decisions[2L, decision := "source_identity"]
  verified <- apply(inferred$object, decisions)
  expect_identical(verified$object$metadata$material_class,
                   c("organic matter", "mineral"))
  expect_identical(verified$object$metadata$material_group,
                   c("non-polymer", "non-polymer"))
  prepared <- data.table::copy(before)
  prepared$metadata[, reference_prior_content_id := sample_name]
  colnames(prepared$spectra) <- c("new_content_one", "new_content_two")
  prepared$metadata[, sample_name := colnames(prepared$spectra)]
  converted <- apply(prepared, decisions)
  expect_identical(converted$matched, 2L)
  expect_identical(converted$object$metadata$material_class, c("organic matter", "mineral"))
  expect_identical(converted$object$metadata$sample_name, c("new_content_one", "new_content_two"))
  decisions[2L, `:=`(assigned_class = "other material", assigned_group = "generic")]
  restored <- apply(converted$object, decisions)
  expect_identical(restored$object$metadata$material_class,
                   c("organic matter", "other material"))
  expect_identical(restored$object$metadata$material_group,
                   c("non-polymer", "generic"))
  expect_identical(restored$object$spectra, prepared$spectra)
  decisions[2L, spectrum_identity := "wrong identity"]
  expect_error(apply(verified$object, decisions), "retained spectrum identity")
})

test_that("reviewed Horiba PDMS survives staging, pruning and medoid selection", {
  skip_if(is.null(reference_staging_helpers),
          "repository-only staging helpers are unavailable")
  tables <- file.path(attr(reference_staging_helpers, "workflow_root"), "data")
  rules <- reference_staging_helpers$.reference_material_decisions(
    tables, "legacy_raman_horiba"
  )
  expect_identical(nrow(rules), 1L)
  expect_identical(rules$assigned_class, "polysiloxanes")
  expect_identical(rules$assigned_material, "poly(dimethylsiloxane) (pdms)")
  sample_ids <- c("pdms_rebuilt_content", "comparison_polyester")
  object <- staging_fixture("horiba", seq(900, 3300, by = 6))
  colnames(object$spectra) <- sample_ids
  object$metadata[, `:=`(
    sample_name = sample_ids,
    reference_prior_content_id = c(rules$source_sample_name, NA_character_),
    spectrum_identity = c("polydimethylsiloxane", "polyester"),
    spectrum_type = "raman", library_name = "Horiba polymer Raman",
    material = "polyesters", material_class = "polyesters",
    material_type = "plastic", material_group = "polyester"
  )]
  spectra <- object$spectra
  apply <- reference_staging_helpers$.reference_apply_material_decisions
  corrected <- apply(object, rules)
  expect_identical(corrected$matched, 1L)
  expect_identical(corrected$changed, 1L)
  expect_identical(corrected$object$metadata$material_group[1L], "siloxane")
  expect_identical(corrected$object$spectra, spectra)
  expect_identical(corrected$object$metadata$spectrum_identity[1L],
                   "polydimethylsiloxane")
  expect_identical(corrected$object$metadata$material[1L],
                   "poly(dimethylsiloxane) (pdms)")
  preserved <- apply(corrected$object, rules)
  expect_identical(preserved$changed, 0L)
  expect_identical(preserved$object$metadata$material[1L],
                   "poly(dimethylsiloxane) (pdms)")

  pruned <- prune_lib(preserved$object, min_n = 10L, cross_class = FALSE,
                      return = "report", progress = FALSE)
  expect_identical(pruned$retained_ids, sample_ids)
  expect_identical(pruned$object$metadata$material_class,
                   c("polysiloxanes", "polyesters"))
  expect_identical(nrow(pruned$excluded_classes), 0L)
  medoids <- reduce_lib(pruned$object, k = 50L, min_n = 50L,
                        progress = FALSE)
  expect_setequal(medoids$metadata$sample_name, sample_ids)
  pdms <- medoids$metadata[sample_name == sample_ids[1L]]
  expect_identical(pdms$material_class, "polysiloxanes")
  expect_identical(pdms$material, "poly(dimethylsiloxane) (pdms)")
})

test_that("verified ethylene oxide polymers have a polyether route", {
  skip_if(is.null(reference_staging_helpers),
          "repository-only staging helpers are unavailable")
  tables <- file.path(attr(reference_staging_helpers, "workflow_root"), "data")
  aliases <- data.table::fread(file.path(tables, "classes_reference.csv"))
  hierarchy <- data.table::fread(file.path(tables, "material_hierarchy.csv"))
  identities <- c("poly(ethylene glycol)", "poly(ethylene oxide)")
  materials <- aliases$material[match(identities, aliases$spectrum_identity)]
  expect_identical(materials, identities)
  routes <- match(materials, hierarchy$material)
  expect_identical(hierarchy$material_class[routes], rep("polyethers", 2L))
  expect_identical(hierarchy$material_type[routes], rep("plastic", 2L))
})

test_that("documented HIDA PET-G decisions preserve the source label and spectrum", {
  skip_if(is.null(reference_staging_helpers),
          "repository-only staging helpers are unavailable")
  tables <- file.path(attr(reference_staging_helpers, "workflow_root"), "data")
  rules <- reference_staging_helpers$.reference_material_decisions(tables, "legacy_ftir_hida")
  petg <- rules[spectrum_identity == "pet-g"]
  expect_identical(nrow(petg), 15L)
  expect_true(all(petg$decision == "source_identity"))
  expect_true(all(petg$assigned_class == "polyesters"))
  expect_true(all(nzchar(petg$support_reference)))
  object <- staging_fixture("hida", seq(900, 3300, by = 6))
  ids <- c(petg$source_sample_name[1L], "unverified_petg")
  colnames(object$spectra) <- ids
  object$metadata[, `:=`(sample_name = ids, spectrum_identity = "pet-g",
                        material = "poly(ethylene glycol)", material_class = "polyethers",
                        material_type = "plastic", material_group = "ether-epoxy")]
  corrected <- reference_staging_helpers$.reference_apply_material_decisions(object, petg)
  expect_identical(corrected$changed, 1L)
  expect_identical(corrected$object$metadata$spectrum_identity, rep("pet-g", 2L))
  expect_identical(corrected$object$metadata$material_class, c("polyesters", "polyethers"))
  expect_identical(corrected$object$spectra, object$spectra)
})

test_that("final staging join retains every dataset-local spectrum", {
  skip_if(is.null(reference_staging_helpers),
          "repository-only staging helpers are unavailable")
  skip_if_not_installed("hdf5r")
  root <- file.path(tempdir(), paste0("final-staging-", sample.int(1e8, 1)))
  first <- staging_fixture("dataset_a", seq(1000, 1060, by = 6))
  second <- staging_fixture("dataset_b", seq(1012, 1072, by = 6), offset = 20)
  first$metadata[, material_class := "polyethylene"]
  second$metadata[, material_class := c("polyacrylates", "mineral")]
  colnames(second$spectra) <- colnames(first$spectra)
  second$metadata$sample_name <- colnames(first$spectra)
  manifests <- list(
    staging_dataset_manifest(file.path(root, "a"), "a", first),
    staging_dataset_manifest(file.path(root, "b"), "b", second)
  )
  old_options <- options(
    OpenSpecy.build_workers = 1L,
    OpenSpecy.source_hash_chunk_size = 2L,
    OpenSpecy.source_record_staging = TRUE,
    OpenSpecy.source_prefilter_staging = TRUE,
    OpenSpecy.compact_staged_metadata = TRUE,
    OpenSpecy.source_merge_file_backed = TRUE,
    OpenSpecy.source_merge_chunk_size = 2L,
    OpenSpecy.source_merge_gc_interval = 1L,
    OpenSpecy.metadata_join_chunk_size = 2L,
    OpenSpecy.metadata_join_report_value_limit = 2L,
    OpenSpecy.recipe_record_staging = TRUE,
    OpenSpecy.recipe_chunk_size = 2L
  )
  on.exit(options(old_options), add = TRUE)

  result <- reference_staging_helpers$reference_join_dataset_manifests(
    manifests, output_dir = file.path(root, "final"), progress = FALSE
  )

  expect_identical(result$schema, "OpenSpecy_final_reference_libraries_v1")
  expect_false(result$policy$final_join_dedupe)
  expect_false(result$policy$medoids)
  expect_false(result$policy$models)
  expect_named(
    stats::setNames(result$libraries$path, result$libraries$recipe),
    sort(c("derivative", "nobaseline", "raw")), ignore.order = TRUE
  )
  expect_true(all(file.exists(result$libraries$path)))
  expect_true(all(result$libraries$spectra == 4L))
  expect_true(all(result$typed_artifacts$cross_dataset_removals == 0L))
  expect_true(all(
    result$typed_artifacts$cross_dataset_id_collision_groups == 2L
  ))
  expect_true(all(
    result$typed_artifacts$cross_dataset_id_collision_rows == 4L
  ))
  expect_false(any(grepl(
    "medoid|model", list.files(file.path(root, "final"), recursive = TRUE)
  )))

  raw <- readRDS(result$libraries[recipe == "raw", path])
  expect_named(raw, "ftir")
  expect_true(check_OpenSpecy(raw$ftir))
  expect_identical(ncol(raw$ftir$spectra), 4L)
  expect_identical(raw$ftir$metadata$sample_name, colnames(raw$ftir$spectra))
  expect_identical(anyDuplicated(raw$ftir$metadata$sample_name), 0L)
  expect_identical(
    raw$ftir$metadata$source_dataset,
    rep(c("a", "b"), each = 2L)
  )
  expect_identical(
    raw$ftir$metadata$source_sample_name,
    rep(colnames(first$spectra), 2L)
  )
  expect_identical(
    raw$ftir$metadata$library_name,
    rep(c("Descriptive A Reference Library",
          "Descriptive B Reference Library"), each = 2L)
  )
  expect_identical(
    raw$ftir$metadata$spectrum_origin,
    rep(c("Observed", "Computed"), each = 2L)
  )
  expect_identical(
    raw$ftir$metadata$material_class,
    c("polyethylene", "polyethylene", "polyacrylates", "mineral")
  )
  expect_identical(
    raw$ftir$metadata$sample_name,
    paste(
      rep(c("a", "b"), each = 2L),
      rep(colnames(first$spectra), 2L),
      sep = "::"
    )
  )
  expect_identical(raw$ftir$wavenumber, seq(1002, 1068, by = 6))
  first_rows <- raw$ftir$wavenumber <= max(first$wavenumber)
  second_rows <- raw$ftir$wavenumber >= min(second$wavenumber)
  expected_first <- vapply(seq_len(ncol(first$spectra)), function(i) {
    stats::approx(
      first$wavenumber, first$spectra[, i],
      xout = raw$ftir$wavenumber[first_rows]
    )$y
  }, numeric(sum(first_rows)))
  expected_second <- vapply(seq_len(ncol(second$spectra)), function(i) {
    stats::approx(
      second$wavenumber, second$spectra[, i],
      xout = raw$ftir$wavenumber[second_rows]
    )$y
  }, numeric(sum(second_rows)))
  expect_equal(unname(raw$ftir$spectra[first_rows, 1:2]), expected_first,
               tolerance = 1e-12)
  expect_true(all(is.na(raw$ftir$spectra[!first_rows, 1:2])))
  expect_equal(unname(raw$ftir$spectra[second_rows, 3:4]), expected_second,
               tolerance = 1e-12)
  expect_true(all(is.na(raw$ftir$spectra[1:2, 3:4])))
})

test_that("canonical dataset metadata requires exact descriptive coverage", {
  skip_if(is.null(reference_staging_helpers),
          "repository-only staging helpers are unavailable")
  root <- file.path(tempdir(), paste0("metadata-map-", sample.int(1e8, 1)))
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  dictionary <- file.path(root, "dictionary.csv")
  data.table::fwrite(data.table::data.table(
    slug = c("observed", "computed"),
    library_name = c(
      "Observed Materials Reference Library",
      "Computed Molecules Reference Library"
    )
  ), dictionary)
  mapping <- reference_staging_helpers$reference_dataset_metadata(
    data.table::data.table(
      slug = c("observed", "computed"),
      origin = c("experimental", "computed_molecule")
    ),
    dictionary
  )
  expect_identical(mapping$spectrum_origin, c("Observed", "Computed"))
  expect_identical(mapping$library_name, c(
    "Observed Materials Reference Library",
    "Computed Molecules Reference Library"
  ))
  expect_error(
    reference_staging_helpers$reference_dataset_metadata(
      data.table::data.table(slug = "observed", origin = "experimental"),
      dictionary
    ),
    "coverage differs"
  )
})

test_that("metadata-only child releases preserve protected OpenSpecy content", {
  skip_if(is.null(reference_staging_helpers),
          "repository-only staging helpers are unavailable")
  root <- file.path(tempdir(), paste0("metadata-patch-", sample.int(1e8, 1)))
  parent_release <- file.path(root, "parent", "releases", "parent")
  dir.create(parent_release, recursive = TRUE, showWarnings = FALSE)
  object <- staging_fixture("parent", seq(1000, 1060, by = 6))
  object$metadata[, `:=`(
    source_dataset = c("observed", "computed"),
    library_name = c(NA_character_, "CMP"),
    retained_note = c("first", "second")
  )]
  original_spectra <- object$spectra
  original_wavenumber <- object$wavenumber
  original_ids <- object$metadata$sample_name
  original_note <- object$metadata$retained_note

  typed <- data.table::rbindlist(lapply(
    c("raw", "derivative", "nobaseline"), function(recipe) {
      path <- file.path(parent_release, paste0(recipe, "_ftir.rds"))
      saveRDS(object, path)
      data.table::data.table(
        recipe = recipe, spectrum_type = "ftir",
        spectra = ncol(object$spectra),
        wavenumbers = length(object$wavenumber),
        metadata_columns = ncol(object$metadata),
        path = normalizePath(path, winslash = "/", mustWork = TRUE),
        size = as.numeric(file.info(path)$size),
        checksum_algorithm = "sha256",
        checksum = reference_staging_helpers$.reference_sha256(path)
      )
    }
  ))
  bundles <- data.table::rbindlist(lapply(
    c("raw", "derivative", "nobaseline"), function(recipe) {
      path <- file.path(parent_release, paste0(recipe, ".rds"))
      saveRDS(list(ftir = object), path)
      data.table::data.table(
        recipe = recipe, spectra = ncol(object$spectra), types = 1L,
        path = normalizePath(path, winslash = "/", mustWork = TRUE),
        size = as.numeric(file.info(path)$size),
        checksum_algorithm = "sha256",
        checksum = reference_staging_helpers$.reference_sha256(path)
      )
    }
  ))
  parent_index <- list(
    schema = "OpenSpecy_final_reference_libraries_v1",
    build_signature = "parent-build",
    policy = list(medoids = FALSE, models = FALSE),
    sources = data.table::data.table(),
    typed_artifacts = typed, libraries = bundles,
    dataset_manifests = list()
  )
  index_path <- file.path(parent_release, "reference_library_build.rds")
  saveRDS(parent_index, index_path)
  pointer_path <- file.path(root, "parent", "current_reference_library.rds")
  saveRDS(list(
    schema = "OpenSpecy_final_reference_library_pointer_v1",
    build_signature = "parent-build",
    release_dir = normalizePath(
      parent_release, winslash = "/", mustWork = TRUE
    ),
    index_path = normalizePath(index_path, winslash = "/", mustWork = TRUE),
    index_checksum = reference_staging_helpers$.reference_sha256(index_path)
  ), pointer_path)

  manifest_path <- file.path(root, "datasets.csv")
  dictionary_path <- file.path(root, "dictionary.csv")
  data.table::fwrite(data.table::data.table(
    slug = c("observed", "computed"),
    origin = c("experimental", "computed_solid"),
    state = "admitted"
  ), manifest_path)
  data.table::fwrite(data.table::data.table(
    slug = c("observed", "computed"),
    library_name = c(
      "Observed Materials Reference Library",
      "Computed Minerals Reference Library"
    )
  ), dictionary_path)
  workflow_root <- attr(reference_staging_helpers, "workflow_root")
  child_root <- file.path(root, "child")
  contract <- reference_staging_helpers$reference_freeze_metadata_patch_contract(
      parent_pointer_path = pointer_path,
      admitted_manifest_path = manifest_path,
      dictionary_path = dictionary_path,
      output_dir = child_root,
      code_paths = file.path(workflow_root, c(
        "reference_library_staging.R",
        "patch_reference_library_metadata.R"
      )),
      metadata_block = 1L, spectral_block = 1L,
      minimum_free_disk_bytes = 0
    )
  child <- reference_staging_helpers$reference_patch_joined_library(
    contract, progress = FALSE
  )
  expect_identical(child$parent_build_signature, "parent-build")
  expect_true(child$policy$metadata_patch$enabled)
  expect_false(child$policy$metadata_patch$medoids)
  expect_false(child$policy$metadata_patch$models)
  expect_true(all(file.exists(child$typed_artifacts$path)))
  expect_true(all(file.exists(child$libraries$path)))
  expect_true(all(child$typed_artifacts$metadata_full_copy == FALSE))
  expect_true(all(child$typed_artifacts$changed_library_name == 2L))
  expect_true(all(child$typed_artifacts$changed_spectrum_origin == 2L))

  patched <- readRDS(child$typed_artifacts[recipe == "raw", path])
  expect_identical(patched$wavenumber, original_wavenumber)
  expect_identical(patched$spectra, original_spectra)
  expect_identical(patched$metadata$sample_name, original_ids)
  expect_identical(patched$metadata$retained_note, original_note)
  expect_identical(patched$metadata$library_name, c(
    "Observed Materials Reference Library",
    "Computed Minerals Reference Library"
  ))
  expect_identical(patched$metadata$spectrum_origin,
                   c("Observed", "Computed"))
  parent_after <- readRDS(typed[recipe == "raw", path])
  expect_true(is.na(parent_after$metadata$library_name[[1L]]))
  expect_false("spectrum_origin" %in% names(parent_after$metadata))

  reused <- reference_staging_helpers$reference_patch_joined_library(
    contract, progress = FALSE
  )
  expect_identical(reused$build_signature, child$build_signature)
  expect_false(any(grepl(
    "medoid|model", list.files(child_root, recursive = TRUE),
    ignore.case = TRUE
  )))
})
