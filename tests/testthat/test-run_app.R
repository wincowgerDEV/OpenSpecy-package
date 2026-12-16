test_that("run_app() resolves the bundled app", {
  app_path <- run_app(test_mode = TRUE)

  expect_true(dir.exists(app_path))
  expect_true(all(file.exists(file.path(
    app_path,
    .openspecy_bundled_shiny_files()
  ))))
})

test_that("run_app() supports explicit local app directories", {
  tmp <- file.path(tempdir(), "OpenSpecy-testthat-run-app")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  local_app <- file.path(tmp, "local_app")
  dir.create(local_app, showWarnings = FALSE, recursive = TRUE)
  file.create(file.path(local_app, c("server.R", "ui.R")))

  expect_equal(
    run_app(path = tmp, test_mode = TRUE),
    normalizePath(local_app, winslash = "/", mustWork = TRUE)
  )
})

test_that("run_app() rejects directories without a Shiny app", {
  tmp <- file.path(tempdir(), "OpenSpecy-testthat-missing-app")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  dir.create(tmp, showWarnings = FALSE, recursive = TRUE)

  expect_error(
    run_app(path = tmp, test_mode = TRUE),
    "Unable to locate a Shiny app"
  )
})

test_that("run_app() reports ignored historical remote arguments", {
  expect_warning(
    run_app(ref = "main", test_mode = TRUE),
    "`ref` is ignored",
    fixed = TRUE
  )

  expect_warning(
    run_app(check_local = FALSE, test_mode = TRUE),
    "`check_local` is ignored",
    fixed = TRUE
  )
})

test_that("bundled Shiny app source files parse", {
  app_path <- run_app(test_mode = TRUE)

  for(file in c("global.R", "server.R", "ui.R")) {
    expect_error(parse(file.path(app_path, file)), NA)
  }
})

test_that("bundled app uses one 10 GiB total upload ceiling", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  setwd(app_path)
  on.exit(setwd(old_wd), add = TRUE)
  sys.source(file.path(app_path, "global.R"), envir = env)

  limit <- 10 * 1024^3
  expect_identical(env$app_upload_limit_bytes(), limit)
  expect_identical(env$app_max_request_size_bytes(), limit)
  expect_true(env$app_validate_upload_size(data.frame(size = limit))$ok)
  expect_false(env$app_validate_upload_size(
    data.frame(size = limit + 1)
  )$ok)
  expect_true(env$app_validate_upload_size(
    data.frame(size = c(limit - 1, 1))
  )$ok)
  multi_over <- env$app_validate_upload_size(
    data.frame(size = c(limit - 1, 2))
  )
  expect_false(multi_over$ok)
  expect_match(multi_over$message, "10 GiB", fixed = TRUE)
  expect_false(env$app_validate_upload_size(data.frame(size = NA_real_))$ok)
  expect_false(env$app_validate_upload_size(data.frame(size = Inf))$ok)
  expect_false(env$app_validate_upload_size(data.frame(size = -1))$ok)

  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")
  bridge_source <- paste(readLines(
    file.path(app_path, "www", "parent-frame.js"), warn = FALSE
  ), collapse = "\n")
  expect_match(
    server_source,
    "options(shiny.maxRequestSize = app_max_request_size_bytes())",
    fixed = TRUE
  )
  expect_match(bridge_source,
               "10 * 1024 * 1024 * 1024", fixed = TRUE)
  expect_match(bridge_source, "showUploadError(", fixed = TRUE)
  expect_match(bridge_source, "data-openspecy-upload-status", fixed = TRUE)
  expect_match(server_source, '"openspecy-run-ready"', fixed = TRUE)
  expect_match(bridge_source, '"openspecy-run-ready"', fixed = TRUE)
  expect_match(bridge_source, "setRunButtonReady(enabled)", fixed = TRUE)
  expect_match(bridge_source, "setRunButtonReady(true)", fixed = TRUE)
  expect_match(bridge_source, "data-openspecy-run-ready", fixed = TRUE)
  expect_match(bridge_source, "runReadyGeneration", fixed = TRUE)
  expect_match(bridge_source, "Files mounted and ready", fixed = TRUE)
  expect_false(grepl(
    "mounted; reading the complete dataset into OpenSpecy memory",
    bridge_source, fixed = TRUE
  ))
  expect_false(grepl("showUploadLimitPopup", bridge_source, fixed = TRUE))
})

test_that("hosted mounted-file metadata stays inside its session mount", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  setwd(app_path)
  on.exit(setwd(old_wd), add = TRUE)
  sys.source(file.path(app_path, "global.R"), envir = env)

  mount_id <- paste(rep("a", 32), collapse = "")
  payload <- list(
    transport = "workerfs", mount_id = mount_id,
    name = c("map.hdr", "map.dat"), size = c(100, 200),
    type = c("text/plain", "application/octet-stream"),
    datapath = paste0(
      "/tmp/openspecy-upload-", mount_id, "/",
      c("map.hdr", "map.dat")
    )
  )
  info <- env$app_mounted_file_info(payload)
  expect_s3_class(info, "data.frame")
  expect_identical(info$name, payload$name)
  expect_identical(info$datapath, payload$datapath)
  # Shiny reserves datapath for uploads written by its own file handler.
  payload$datapath <- NULL
  expect_identical(env$app_mounted_file_info(payload), info)
  unsafe_name <- payload
  unsafe_name$name[[1L]] <- "../map.hdr"
  expect_error(env$app_mounted_file_info(unsafe_name), "safe")
  expect_true(env$app_validate_upload_size(info)$ok)

  escaped <- payload
  escaped$datapath <- c("/tmp/map.hdr", info$datapath[[2L]])
  expect_error(env$app_mounted_file_info(escaped), "escaped")
  collision <- payload
  collision$name <- c("map.dat", "MAP.DAT")
  collision$datapath <- paste0(
    "/tmp/openspecy-upload-", mount_id, "/", collision$name
  )
  expect_error(env$app_mounted_file_info(collision), "unique")
  expect_match(
    env$app_upload_failure_guidance(2.5, mounted = TRUE),
    "failed after 2.5 seconds", fixed = TRUE
  )

  csv <- OpenSpecy::read_extdata("raman_hdpe.csv")
  mounted_text <- env$app_read_uploaded_members(csv, mounted = TRUE)
  ordinary_text <- read_any(csv, c_spec = FALSE)
  expect_s3_class(mounted_text, "OpenSpecy")
  expect_equal(mounted_text$wavenumber, ordinary_text$wavenumber)
  expect_equal(mounted_text$spectra, ordinary_text$spectra)
  expect_identical(mounted_text$metadata$file_name,
                   ordinary_text$metadata$file_name)
})

test_that("local file pickers preserve normalized direct paths", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  setwd(app_path)
  on.exit(setwd(old_wd), add = TRUE)
  sys.source(file.path(app_path, "global.R"), envir = env)

  # Windows can list a drive even when its device cannot resolve a path.
  env$.Platform <- .Platform
  env$.Platform$OS.type <- "windows"
  env$dir.exists <- function(paths) paths %in% c("C:/", "D:/", "E:/")
  env$normalizePath <- function(path, winslash, mustWork) {
    if("D:/" %in% path) stop("The device is not ready")
    path
  }
  expect_identical(env$app_local_roots(), c(C = "C:/", E = "E:/"))
  env$dir.exists <- function(paths) paths == "D:/"
  expect_error(env$app_local_roots(), "No readable local filesystem roots")
  rm(list = c(".Platform", "dir.exists", "normalizePath"), envir = env)

  workspace_file <- normalizePath(
    file.path(old_wd, "test-run_app.R"), winslash = "/", mustWork = TRUE
  )
  drive_selected <- data.frame(
    name = basename(workspace_file), size = file.info(workspace_file)$size,
    type = "text/plain", datapath = workspace_file
  )
  expect_identical(
    env$app_native_file_info(drive_selected)$datapath,
    workspace_file
  )
  expect_true(env$app_native_dialog_available(
    os_type = "windows", sysname = "Windows", tcltk_available = FALSE
  ))
  expect_true(env$app_native_dialog_available(
    os_type = "unix", sysname = "Darwin", tcltk_available = TRUE
  ))
  expect_false(env$app_native_dialog_available(
    os_type = "unix", sysname = "Darwin", tcltk_available = FALSE
  ))
  chooser_calls <- 0L
  chooser <- function(...) {
    chooser_calls <<- chooser_calls + 1L
    workspace_file
  }
  chosen <- env$app_choose_local_paths(chooser = chooser)
  expect_identical(chosen, workspace_file)
  expect_identical(env$app_choose_local_paths(chooser = chooser), workspace_file)
  expect_identical(chooser_calls, 2L)
  old_options <- options(openspecy.shiny.native_file_chooser = chooser)
  on.exit(options(old_options), add = TRUE)
  expect_identical(env$app_choose_local_paths(), workspace_file)
  expect_identical(chooser_calls, 3L)
  expect_identical(
    env$app_direct_file_info(chosen)$datapath,
    workspace_file
  )

  root <- tempfile("openspecy-local-root-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  source <- file.path(root, "map.dat")
  writeBin(as.raw(1:16), source)
  selected <- data.frame(
    name = basename(source), size = file.info(source)$size,
    type = "application/octet-stream", datapath = source
  )
  info <- env$app_native_file_info(selected)
  normalized <- normalizePath(source, winslash = "/", mustWork = TRUE)
  expect_identical(info$datapath, normalized)
  expect_true(file.exists(normalized))
  expect_identical(as.numeric(file.info(normalized)$size), info$size)

  roots <- stats::setNames(normalizePath(
    root, winslash = "/", mustWork = TRUE
  ), "test")
  expect_identical(env$app_local_file_info(selected, roots)$datapath,
                   normalized)

  selected$datapath <- root
  expect_error(env$app_native_file_info(selected), "files, not directories")
})

test_that("local and hosted modes render exactly one upload control", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  old_option <- getOption("openspecy.shiny.wasm")
  old_env <- Sys.getenv("OPENSPECY_SHINY_WASM", unset = NA_character_)
  setwd(app_path)
  on.exit(setwd(old_wd), add = TRUE)
  on.exit(options(openspecy.shiny.wasm = old_option), add = TRUE)
  on.exit({
    if(is.na(old_env)) Sys.unsetenv("OPENSPECY_SHINY_WASM") else
      Sys.setenv(OPENSPECY_SHINY_WASM = old_env)
  }, add = TRUE)
  sys.source(file.path(app_path, "global.R"), envir = env)
  Sys.unsetenv("OPENSPECY_SHINY_WASM")

  render_mode <- function(wasm, native_dialog) {
    options(openspecy.shiny.wasm = wasm)
    ui_env <- new.env(parent = env)
    # Exercise the controls without initializing Tk on a headless runner.
    ui_env$app_native_dialog_available <- function() native_dialog
    as.character(source(file.path(app_path, "ui.R"),
                        local = ui_env)$value)
  }
  native_html <- render_mode(FALSE, TRUE)
  filesystem_html <- render_mode(FALSE, FALSE)
  hosted_html <- render_mode(TRUE, TRUE)

  expect_match(native_html, 'id="local_native_files"', fixed = TRUE)
  expect_false(grepl('id="local_files"', native_html, fixed = TRUE))
  expect_match(filesystem_html, 'id="local_files"', fixed = TRUE)
  expect_false(grepl('id="local_native_files"', filesystem_html, fixed = TRUE))
  for (local_html in c(native_html, filesystem_html)) {
    expect_length(
      regmatches(local_html, gregexpr("Choose spectra...", local_html,
                                      fixed = TRUE))[[1L]],
      1L
    )
    expect_match(local_html, 'id="openspecy_local_file_count"', fixed = TRUE)
    expect_match(local_html, "No files uploaded", fixed = TRUE)
    expect_false(grepl('id="upload_status"', local_html, fixed = TRUE))
    expect_false(grepl("openspecy_workerfs_files", local_html, fixed = TRUE))
  }
  expect_false(grepl('id="local_files"', hosted_html, fixed = TRUE))
  expect_false(grepl('id="local_native_files"', hosted_html, fixed = TRUE))
  expect_match(hosted_html, 'id="openspecy_workerfs_files"', fixed = TRUE)
  expect_match(hosted_html, 'id="openspecy_workerfs_file_count"',
               fixed = TRUE)
  expect_match(hosted_html, "Choose files", fixed = TRUE)
  expect_match(hosted_html, "No files uploaded", fixed = TRUE)
  expect_match(hosted_html, " disabled", fixed = TRUE)
  expect_false(grepl('id="upload_status"', hosted_html, fixed = TRUE))
  expect_false(grepl("Mounted files bypass", hosted_html, fixed = TRUE))
})

test_that("app labels reference libraries by name and default to global Top N", {
  app_path <- run_app(test_mode = TRUE)
  ui_source <- paste(readLines(file.path(app_path, "ui.R"), warn = FALSE),
                     collapse = "\n")
  global_source <- paste(
    readLines(file.path(app_path, "global.R"), warn = FALSE),
    collapse = "\n"
  )
  server_source <- paste(
    readLines(file.path(app_path, "server.R"), warn = FALSE),
    collapse = "\n"
  )
  bridge_source <- paste(
    readLines(file.path(app_path, "www", "parent-frame.js"), warn = FALSE),
    collapse = "\n"
  )

  expect_match(
    ui_source,
    '"top_n_per_organization", "Top N per Library Name"', fixed = TRUE
  )
  expect_match(ui_source, "inline = TRUE, value = FALSE", fixed = TRUE)
  expect_match(ui_source, '"lib_org", "Library Name"', fixed = TRUE)
  expect_match(ui_source,
               "If you want to change the number of top matches then",
               fixed = TRUE)
  expect_match(ui_source,
               "choose in Identification > Top N matches retained",
               fixed = TRUE)
  expect_match(global_source, 'organization = "Library Name"', fixed = TRUE)
  expect_match(server_source, '" Library Name "', fixed = TRUE)
  expect_match(bridge_source, "acceptedFileCount", fixed = TRUE)
  expect_match(bridge_source, "data-openspecy-upload-count", fixed = TRUE)
  expect_match(bridge_source, '"No files uploaded"', fixed = TRUE)
  expect_false(grepl("Top N per organization", ui_source, fixed = TRUE))
  expect_false(grepl("Library Organization", ui_source, fixed = TRUE))
})

test_that("bundled app has one mode-specific direct or mounted read route", {
  app_path <- run_app(test_mode = TRUE)
  source_paths <- file.path(app_path, c(
    "global.R", "server.R", "ui.R", file.path("www", "parent-frame.js")
  ))
  app_source <- paste(unlist(lapply(source_paths, readLines, warn = FALSE)),
                      collapse = "\n")
  prohibited <- c(
    "app_local_file_mode", "open_via_filespecs",
    "openspecy.shiny.local_files", "OPENSPECY_SHINY_LOCAL_FILES",
    "Local H5 / ENVI"
  )
  expect_false(any(vapply(
    prohibited, grepl, logical(1), x = app_source, fixed = TRUE
  )))

  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")
  expect_match(server_source,
               "serialized <- readRDS(as.character(file_info$datapath[[1L]]))",
               fixed = TRUE)
  expect_match(server_source, "if(is_Specs(serialized))", fixed = TRUE)
  expect_match(server_source, "compute_file_id = FALSE", fixed = TRUE)
  expect_match(server_source, "read_uploaded_files <- function(file_info",
               fixed = TRUE)
  expect_match(server_source, "app_mounted_file_info(input$mounted_files)",
               fixed = TRUE)
  expect_false(grepl('id = "placeholder1"', app_source, fixed = TRUE))
  expect_false(grepl("active_spectrum_status", app_source, fixed = TRUE))
  expect_match(server_source, '"Upload some data to get started."',
               fixed = TRUE)
  expect_match(server_source, "app_choose_local_paths()", fixed = TRUE)
  expect_match(server_source, "app_direct_file_info(paths)", fixed = TRUE)
  expect_match(server_source, "shinyFileChoose", fixed = TRUE)
  expect_match(server_source, "parseFilePaths", fixed = TRUE)
  expect_match(server_source, "app_read_uploaded_members(", fixed = TRUE)
  expect_match(server_source,
               "combined <- if(is_OpenSpecy(members) || is_Specs(members))",
               fixed = TRUE)
  expect_match(server_source, "set_upload_status(upload_size$message, \"error\")",
               fixed = TRUE)
  expect_match(server_source,
               "candidates <- which(distance == min(distance))",
               fixed = TRUE)
  expect_match(server_source, "candidates[[length(candidates)]]",
               fixed = TRUE)
})

test_that("particle archives contain only canonical requested artifacts", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  setwd(app_path)
  on.exit(setwd(old_wd), add = TRUE)
  sys.source(file.path(app_path, "global.R"), envir = env)

  directory <- tempfile("openspecy-particle-outputs-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  expected <- c("particle_details.csv", "particles_processed.rds",
                "pixel_to_unit.csv", "top_matches.csv")
  file.create(file.path(directory, expected))

  archive <- tempfile(fileext = ".zip")
  env$app_write_particle_archive(
    file.path(directory, expected[c(1, 3, 4)]), archive, directory
  )
  expect_setequal(utils::unzip(archive, list = TRUE)$Name,
                  expected[c(1, 3, 4)])
})

test_that("bundled Shiny app no longer advertises YAML uploads", {
  app_path <- run_app(test_mode = TRUE)
  app_source <- unlist(lapply(
    file.path(app_path, c("server.R", "ui.R")),
    readLines,
    warn = FALSE
  ))

  expect_false(any(grepl("\\.ya?ml|yml", app_source, ignore.case = TRUE)))
})

test_that("bundled Shiny app avoids app-local library data assumptions", {
  app_path <- run_app(test_mode = TRUE)
  server_source <- readLines(file.path(app_path, "server.R"), warn = FALSE)

  expect_false(any(grepl("data/.*\\.rds", server_source)))
  expect_true(any(grepl("load_app_library", server_source, fixed = TRUE)))
  expect_false(any(grepl("apply\\(library\\$spectra, 2", server_source)))
  expect_true(any(grepl(
    "app_match_spec_shared_ranges(", server_source, fixed = TRUE
  )))
  expect_true(any(grepl("batch_size = batch_size", server_source,
                        fixed = TRUE)))
  expect_false(any(grepl("vapply\\(\\.\\$spectra", server_source)))
  expect_true(any(grepl("colnames\\(analysis_library\\(\\)\\$spectra\\)", server_source)))
  expect_true(any(grepl("colnames\\(DataR\\(\\)\\$spectra\\)", server_source)))
  expect_false(any(grepl("\\bnames\\(library_filtered\\(\\)\\$spectra\\)", server_source)))
  expect_false(any(grepl("\\bnames\\(DataR\\(\\)\\$spectra\\)", server_source)))
  expect_true(any(grepl(
    "analysis_library <- reactiveVal(NULL)", server_source, fixed = TRUE
  )))
})

test_that("identification outputs use the library committed by Run", {
  app_path <- run_app(test_mode = TRUE)
  server_source <- paste(
    readLines(file.path(app_path, "server.R"), warn = FALSE), collapse = "\n"
  )

  expect_match(
    server_source,
    "analysis_library(run_library)\n      spatial <- spatial_data()",
    fixed = TRUE
  )
  expect_match(
    server_source,
    "DataR(), model_library, top_n = settings$top_n",
    fixed = TRUE
  )
  expect_match(
    server_source,
    "if(isTRUE(settings$identification_active)) {\n          pixel_matches <- canonical_state()$pixel_matches",
    fixed = TRUE
  )
  expect_match(server_source, "} else max_cor_identity()", fixed = TRUE)
  expect_match(
    server_source, "library = analysis_library()", fixed = TRUE
  )
  expect_match(
    server_source,
    'updatePickerInput(session, "lib_org", choices = orgs,\n                        selected = orgs)',
    fixed = TRUE
  )
  expect_false(grepl(
    "library = libraryR()", server_source, fixed = TRUE
  ))
})

test_that("bundled app updates map selection through stable widget renders", {
  app_path <- run_app(test_mode = TRUE)
  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")
  ui_source <- paste(readLines(file.path(app_path, "ui.R"), warn = FALSE),
                     collapse = "\n")
  global_source <- paste(readLines(file.path(app_path, "global.R"), warn = FALSE),
                         collapse = "\n")

  expect_match(server_source, "source_count(preprocessed$data) > 1",
               fixed = TRUE)
  expect_match(
    server_source,
    "source_count(preprocessed$data) > 1 &&\n                  !isTRUE(analysis_needs_reset()) &&\n                  !is.null(pixel_projection())",
    fixed = TRUE
  )
  expect_match(server_source, "output$heatmapA <- plotly::renderPlotly({",
               fixed = TRUE)
  expect_false(grepl("app_draw_server_heatmap(", server_source, fixed = TRUE))
  expect_false(grepl("observeEvent(input$heatmap_click, {", server_source,
                     fixed = TRUE))
  expect_false(grepl("heatmap_popover_info", server_source, fixed = TRUE))
  expect_false(grepl("output$heatmap_popover <- renderUI({", server_source,
                     fixed = TRUE))
  expect_match(server_source, 'event_data("plotly_click", source = "heat_plot"',
               fixed = TRUE)
  # The selected point is part of the render contract. Avoid proxy calls that
  # can reach Shinylive before the new widget has installed its marker trace.
  expect_match(server_source, "select = current_select_xy()", fixed = TRUE)
  expect_false(grepl('plotlyProxy("heatmapA", session)', server_source,
                     fixed = TRUE))
  expect_match(ui_source, 'identical(dependency$name, "dt-core")',
               fixed = TRUE)
  expect_match(ui_source, 'class = "openspecy-dt-dependency"', fixed = TRUE)
  expect_false(grepl("DT::dataTableProxy", server_source, fixed = TRUE))
  expect_false(grepl("searchHighlight = TRUE", server_source, fixed = TRUE))
  expect_false(grepl("searchHighlight = TRUE", global_source, fixed = TRUE))
  expect_match(server_source, "app_uploaded_metadata_table(", fixed = TRUE)
  expect_match(ui_source, 'plotly::plotlyOutput("heatmapA"', fixed = TRUE)
  expect_false(grepl('plotOutput(\n                  "heatmapA"', ui_source,
                     fixed = TRUE))
  expect_false(grepl('plotly::plotlyOutput("heatmapB"', ui_source,
                     fixed = TRUE))
  expect_match(ui_source, "openspecy-heatmap-pending", fixed = TRUE)
  bridge_source <- paste(readLines(
    file.path(app_path, "www", "parent-frame.js"), warn = FALSE
  ), collapse = "\n")
  expect_match(bridge_source, '"openspecy-heatmap-pending"', fixed = TRUE)
  expect_match(bridge_source, "revealHeatmapWhenPainted", fixed = TRUE)
  expect_match(server_source, "selected_match <- reactive({", fixed = TRUE)
  expect_match(server_source, "selected_match()", fixed = TRUE)
  expect_false(grepl("selected_match_cache", server_source, fixed = TRUE))

  spectrum_block <- sub(
    ".*output\\$MyPlotC <- renderPlotly\\(\\{", "", server_source
  )
  spectrum_block <- sub("#Heatmap ----.*", "", spectrum_block)
  expect_false(grepl("analysis_phase(", spectrum_block, fixed = TRUE))

  expect_match(
    ui_source,
    'choices = app_library_type_choices(), selected = "medoid"',
    fixed = TRUE
  )
  expect_match(ui_source, '"All" = "all"', fixed = TRUE)
  expect_match(ui_source, 'selected = "all"', fixed = TRUE)
  expect_match(
    server_source,
    'app_select_library_spectrum_type(', fixed = TRUE
  )
  expect_match(
    server_source,
    'read_uploaded_files(\n        files, mounted = isTRUE(attr(files, "mounted", exact = TRUE))',
    fixed = TRUE
  )
  quantification_ui <- sub(
    ".*quantification_controls <- tagList\\(", "", ui_source
  )
  quantification_ui <- sub("# UI ----.*", "", quantification_ui)
  expect_false(grepl("sliderInput(", quantification_ui, fixed = TRUE))
})

test_that("run_app() launches without app-only local-file state", {
  tmp <- file.path(tempdir(), "OpenSpecy-testthat-run-app-launch")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  dir.create(tmp, showWarnings = FALSE, recursive = TRUE)
  file.create(file.path(tmp, c("server.R", "ui.R")))

  local_mocked_bindings(
    .openspecy_require_shiny_packages = function() invisible(TRUE),
    runApp = function(...) "app-returned",
    .package = "OpenSpecy"
  )

  expect_identical(
    run_app(path = tmp, launch.browser = FALSE), "app-returned"
  )

  expect_identical(run_app(path = tmp, test_mode = TRUE),
                   normalizePath(tmp, winslash = "/", mustWork = TRUE))
})

test_that("bundled Shiny app does not block startup or auto-load remote images", {
  app_path <- run_app(test_mode = TRUE)
  ui_source <- readLines(file.path(app_path, "ui.R"), warn = FALSE)

  expect_false(any(grepl("modalDialog\\(", ui_source)))
  expect_false(any(grepl("img\\(src = \"https?://", ui_source)))
  expect_false(any(grepl("<iframe", ui_source, fixed = TRUE)))
  expect_false(any(grepl("width: 15vw", ui_source, fixed = TRUE)))
  expect_true(any(grepl("object-fit:contain", ui_source, fixed = TRUE)))
  expect_true(any(grepl("html.openspecy-busy-visible", ui_source,
                        fixed = TRUE)))
  expect_true(any(grepl('id = "openspecy_busy_overlay"', ui_source,
                        fixed = TRUE)))
  expect_true(any(grepl('id = "openspecy_busy_elapsed"', ui_source,
                        fixed = TRUE)))
  expect_true(any(grepl('id = "openspecy_busy_progress"', ui_source,
                        fixed = TRUE)))
  expect_false(any(grepl("openspecy_busy_eta", ui_source, fixed = TRUE)))
  bridge <- readLines(file.path(app_path, "www", "parent-frame.js"),
                      warn = FALSE)
  expect_true(any(grepl("shiny:busy.openspecyBusy", bridge, fixed = TRUE)))
  expect_true(any(grepl("busyDelay = 650", bridge, fixed = TRUE)))
  expect_true(any(grepl("openspecy-analysis-phase", bridge, fixed = TRUE)))
  expect_true(any(grepl("analysisPhaseActive", bridge, fixed = TRUE)))
  expect_true(any(grepl("if (!analysisPhaseActive && !busyAction) return", bridge,
                        fixed = TRUE)))
  expect_true(any(grepl("openspecy:analysis-phase", bridge, fixed = TRUE)))
  expect_true(any(grepl("function beginBusyAction", bridge, fixed = TRUE)))
  expect_true(any(grepl("data-openspecy-busy-action", bridge, fixed = TRUE)))
  expect_true(any(grepl("function bindAnalysisSettings", bridge,
                        fixed = TRUE)))
  expect_true(any(grepl("if (!analysisPhaseActive || !shinyIsBusy) return", bridge,
                        fixed = TRUE)))
  expect_true(any(grepl("elapsedTimer", bridge, fixed = TRUE)))
  expect_true(any(grepl("aria-valuenow", bridge, fixed = TRUE)))
  expect_true(any(grepl("busyState.progress", bridge, fixed = TRUE)))
  expect_false(any(grepl("Estimated remaining|state.eta", bridge)))
  expect_false(any(grepl("shiny:value.openspecyBusy", bridge, fixed = TRUE)))

  server_source <- readLines(file.path(app_path, "server.R"), warn = FALSE)
  expect_false(any(grepl("withProgress\\(", server_source)))
  expect_true(any(grepl("observeEvent(input$support_openspecy", server_source,
                        fixed = TRUE)))
  expect_true(any(grepl("showModal(modalDialog", server_source,
                        fixed = TRUE)))
})

test_that("bundled app runs corrections and identification unconditionally", {
  app_path <- run_app(test_mode = TRUE)
  ui_source <- paste(readLines(file.path(app_path, "ui.R"), warn = FALSE),
                     collapse = "\n")
  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")
  global_source <- paste(readLines(file.path(app_path, "global.R"),
                                   warn = FALSE), collapse = "\n")
  expect_false(grepl("active_preprocessing", ui_source, fixed = TRUE))
  expect_false(grepl("active_identification", ui_source, fixed = TRUE))
  expect_false(grepl("active_advanced", ui_source, fixed = TRUE))
  expect_false(grepl("active_quantification", ui_source, fixed = TRUE))
  expect_match(ui_source, '"spike_decision", "Remove Isolated Spikes", FALSE',
               fixed = TRUE)
  expect_match(ui_source,
               '"saturation_decision", "Remove Saturated Ranges", FALSE',
               fixed = TRUE)
  expect_lt(regexpr('"co2_decision"', ui_source, fixed = TRUE)[[1L]],
            regexpr('"spike_decision"', ui_source, fixed = TRUE)[[1L]])
  expect_lt(regexpr('"spike_decision"', ui_source, fixed = TRUE)[[1L]],
            regexpr('"saturation_decision"', ui_source, fixed = TRUE)[[1L]])
  expect_match(ui_source, "Legacy robust local residual compares each point",
               fixed = TRUE)
  expect_match(ui_source, "Neighbor Points per Side controls the prediction context",
               fixed = TRUE)
  expect_match(ui_source, "Detector Ceiling is expressed in the uploaded intensity units",
               fixed = TRUE)
  expect_match(ui_source, "0.10 means 10%", fixed = TRUE)
  expect_match(ui_source, '"range_automate"', fixed = TRUE)
  expect_match(ui_source, '"co2_automate"', fixed = TRUE)
  expect_match(server_source, "restrict_range = FALSE", fixed = TRUE)
  expect_match(server_source, "flatten_range = FALSE", fixed = TRUE)
  expect_match(server_source, "app_apply_range_automation", fixed = TRUE)
  expect_match(server_source, "app_apply_spectral_corrections", fixed = TRUE)
  expect_gt(regexpr("process_spec(", server_source, fixed = TRUE)[[1]], 0)
  expect_lt(
    regexpr("app_apply_spectral_corrections(", server_source,
            fixed = TRUE)[[1]],
    regexpr("process_spec(", server_source, fixed = TRUE)[[1]]
  )
  expect_gt(regexpr("app_apply_range_automation(", server_source,
                    fixed = TRUE)[[1]],
            regexpr("process_spec(", server_source, fixed = TRUE)[[1]])
  expect_match(server_source, "req(!is.null(preprocessed$data))", fixed = TRUE)
  expect_false(grepl("Library Spectra", server_source, fixed = TRUE))
  expect_match(ui_source, 'plotlyOutput("MyPlotC", height = "45vh")',
               fixed = TRUE)
  expect_match(
    ui_source,
    'shinyjs::disabled(\n        numericInput("MinRange"',
    fixed = TRUE
  )
  expect_match(
    ui_source,
    'shinyjs::disabled(\n        numericInput("MaxRange"',
    fixed = TRUE
  )
  expect_match(ui_source, "scans the full processed wavenumber axis",
               fixed = TRUE)
  expect_match(
    ui_source,
    "Manual bounds are ignored and locked while automatic mode is on",
    fixed = TRUE
  )
  expect_match(server_source,
               "observeEvent(list(input$range_automate, range_definitions()), {",
               fixed = TRUE)
  expect_match(server_source,
               "manual_range <- !isTRUE(input$range_automate)",
               fixed = TRUE)
  expect_match(server_source,
               'shinyjs::toggleState("MinRange", condition = manual_range)',
               fixed = TRUE)
  expect_match(server_source,
               'shinyjs::toggleState("MaxRange", condition = manual_range)',
               fixed = TRUE)
  expect_match(server_source, "app_empty_spectrum_plot(message)", fixed = TRUE)
  expect_match(server_source, "active_ratio_definitions", fixed = TRUE)
  expect_match(server_source, "quantified_data", fixed = TRUE)
  expect_match(server_source, "app_attach_quantification", fixed = TRUE)
  expect_match(server_source, "RawR_plot <- reactive({", fixed = TRUE)
  expect_match(server_source, "reference <- selected_match()", fixed = TRUE)
  expect_match(server_source, "selected_match_correlation_interval <- reactive({",
               fixed = TRUE)
  expect_match(server_source, "app_match_correlation_interval(", fixed = TRUE)
  expect_match(server_source, "app_identification_plot_inputs(", fixed = TRUE)
  expect_match(server_source, "app_plot_peak_positions(", fixed = TRUE)
  expect_match(server_source, "app_spectrum_plot(", fixed = TRUE)
  expect_match(server_source, 'report = "all"', fixed = TRUE)
  expect_match(server_source, "quality_findings <- reactive({", fixed = TRUE)
  expect_match(server_source, "app_threshold_quality_report(", fixed = TRUE)
  expect_match(server_source, "canonical_state_gate <- run_gated_reactive(function() {",
               fixed = TRUE)
  expect_match(server_source, "canonical_final <- reactive({", fixed = TRUE)
  expect_match(server_source, "particle_pipeline_enabled <- reactive({",
               fixed = TRUE)
  expect_match(server_source, "isTRUE(input$collapse_decision) && count > 1L",
               fixed = TRUE)
  expect_match(server_source, "current_heatmap_data <- reactive({",
               fixed = TRUE)
  expect_match(server_source, "app_match_spec_shared_ranges(",
                fixed = TRUE)
  expect_match(server_source, "app_identification_block_progress(",
               fixed = TRUE)
  expect_match(
    server_source,
    "progress = function(completed_blocks, total_blocks, ...)", fixed = TRUE
  )
  expect_match(global_source, "open_specs(spectral_paths)", fixed = TRUE)
  expect_match(server_source, ".filespec_collapse_connected_mean(",
               fixed = TRUE)
  expect_match(global_source, "conform = FALSE, type = \"roll\"",
                fixed = TRUE)
  expect_match(server_source, "app_prepare_correlation_reference(",
               fixed = TRUE)
  expect_match(server_source, "app_prepare_cluster_buster_reference(",
               fixed = TRUE)
  expect_match(ui_source, 'role = "group"', fixed = TRUE)
  expect_match(ui_source, '"quality_automatic_details"', fixed = TRUE)
  expect_match(ui_source, '"quality_warning_details"', fixed = TRUE)
  expect_match(ui_source, '"quality_success_details"', fixed = TRUE)
  expect_false(grepl('"quality_error_details"', ui_source, fixed = TRUE))
  expect_false(grepl('"quality_pass_details"', ui_source, fixed = TRUE))
  expect_false(grepl("correlation_head", ui_source, fixed = TRUE))
  expect_false(grepl("output$correlation_head", server_source, fixed = TRUE))
})

test_that("bundled app namespaces dashboard boxes", {
  app_path <- run_app(test_mode = TRUE)
  sources <- unlist(lapply(c("ui.R", "server.R"), function(file) {
    readLines(file.path(app_path, file), warn = FALSE)
  }))

  expect_true(any(grepl("bs4Dash::box\\(", sources)))
  expect_false(any(grepl("(?<![:[:alnum:]_])box\\(", sources,
                         perl = TRUE)))
})

test_that("bundled Shiny app prunes imported orphan assets", {
  app_path <- run_app(test_mode = TRUE)
  assets <- list.files(file.path(app_path, "www"), recursive = TRUE)

  expect_false(any(grepl(
    paste0("jumbotron\\.png|dancing\\.jpg|jqfp\\.js|md5\\.js|",
           "shinyBindings\\.js|googletranslate\\.html"),
    assets
  )))
})

test_that("bundled app presents one analysis workspace with advanced and quantification controls", {
  app_path <- run_app(test_mode = TRUE)
  ui_source <- paste(readLines(file.path(app_path, "ui.R"), warn = FALSE),
                     collapse = "\n")
  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")
  global_source <- paste(readLines(file.path(app_path, "global.R"),
                                   warn = FALSE), collapse = "\n")

  expect_match(ui_source, "dashboardSidebar(disable = TRUE)", fixed = TRUE)
  expect_false(grepl("sidebarMenu(", ui_source, fixed = TRUE))
  expect_false(grepl("googletranslate|uiOutput(\"translate\")", ui_source))
  expect_false(grepl("output$translate", server_source, fixed = TRUE))
  expect_match(ui_source, 'tabPanel(\n              "Preprocessing"', fixed = TRUE)
  expect_match(ui_source, 'tabPanel(\n              "Identification"', fixed = TRUE)
  expect_match(ui_source, 'tabPanel(\n              "Advanced"', fixed = TRUE)
  expect_match(ui_source, 'tabPanel(\n              "Quantification"', fixed = TRUE)
  expect_true(all(vapply(
    c("threshold_decision", "cor_threshold_decision", "spatial_decision",
      "xy_grid", "xy_crop_decision", "xy_crop_x_min", "xy_crop_x_max",
      "xy_crop_y_min", "xy_crop_y_max", "xy_crop_from_upload",
      "load_entire_map",
      "collapse_decision"),
    function(id) grepl(paste0('"', id, '"'), ui_source, fixed = TRUE),
    logical(1)
  )))
  advanced_ids <- c(
    "cor_threshold_decision", "threshold_decision", "collapse_decision",
    "spatial_decision", "simple_metadata", "show_peak_positions",
    "load_entire_map", "xy_grid", "xy_crop_decision"
  )
  advanced_positions <- vapply(advanced_ids, function(id) {
    regexpr(paste0('"', id, '"'), ui_source, fixed = TRUE)[[1L]]
  }, integer(1))
  expect_true(all(diff(advanced_positions) > 0L))
  expect_match(ui_source, '"identify_batch_size", "Identification Batch Size"',
               fixed = TRUE)
  expect_match(ui_source, '"load_entire_map", "Load Entire File into Memory"',
               fixed = TRUE)
  expect_match(ui_source,
               '"xy_crop_from_upload", "Use Uploaded Range"', fixed = TRUE)
  expect_false(grepl('"xy_crop_clear"', ui_source, fixed = TRUE))
  expect_false(grepl("input$xy_crop_clear", server_source, fixed = TRUE))
  expect_match(
    server_source,
    '"xy_crop_from_upload", condition = files_ready && !running',
    fixed = TRUE
  )
  expect_match(server_source,
               "observeEvent(input$xy_crop_from_upload, {", fixed = TRUE)
  crop_action <- strsplit(
    server_source,
    "observeEvent(input$xy_crop_from_upload, {",
    fixed = TRUE
  )[[1L]][[2L]]
  crop_action <- strsplit(
    crop_action, "\n  }, ignoreInit = TRUE)", fixed = TRUE
  )[[1L]][[1L]]
  expect_match(crop_action, "source <- preprocessed$data", fixed = TRUE)
  expect_match(crop_action, "if(!is.null(source))", fixed = TRUE)
  expect_lt(
    regexpr("if(!is.null(source))", crop_action, fixed = TRUE)[[1L]],
    regexpr("read_uploaded_files(", crop_action, fixed = TRUE)[[1L]]
  )
  expect_match(crop_action, "app_spatial_extent(\n        source", fixed = TRUE)
  expect_match(crop_action, 'crop_bounds_policy("default")', fixed = TRUE)
  expect_false(grepl('"columns_selected"', server_source, fixed = TRUE))
  expect_false(grepl('"columns_selected_ui"', ui_source, fixed = TRUE))
  expect_match(server_source,
               'path <- file.path(archive_root, "particle_details.csv")',
               fixed = TRUE)
  expect_match(server_source,
               "details <- app_selection_metadata_display(", fixed = TRUE)
  expect_match(server_source,
               "simple = isTRUE(input$simple_metadata), particle = TRUE",
               fixed = TRUE)
  expect_match(ui_source,
               '"top_n_input", "Top N matches retained",\n      value = 1',
               fixed = TRUE)
  expect_match(server_source,
               "output$eventmetadata <- DT::renderDT({",
               fixed = TRUE)
  expect_match(server_source, "output$event <- DT::renderDT({", fixed = TRUE)
  expect_false(grepl("click.openspecyRank", server_source, fixed = TRUE))
  expect_match(ui_source, 'DT::DTOutput("event")', fixed = TRUE)
  expect_match(ui_source, '"baseline_method", "Baseline Method"',
               fixed = TRUE)
  expect_match(ui_source, '"Fill Peaks (4S)" = "fill_peaks"',
               fixed = TRUE)
  expect_true(all(vapply(
    c(
      "quant_ratio_name", "quant_ratio_type",
      "quant_numerator_area_min", "quant_numerator_area_max",
      "quant_denominator_area_min", "quant_denominator_area_max",
      "quant_numerator_peak", "quant_denominator_peak",
      "quant_ratio_add", "quant_saved_ratios",
      "quant_measurement_name", "quant_measurement_type",
      "quant_measurement_area_min",
      "quant_measurement_area_max", "quant_measurement_wavenumber",
      "quant_measurement_add", "quant_measurement_remove",
      "quant_measurement_clear", "quant_measurement_definitions",
      "quantification_all_toggle_ui"
    ),
    function(id) grepl(paste0('"', id, '"'), ui_source, fixed = TRUE),
    logical(1)
  )))
  expect_false(grepl("quant_measurement_enabled", ui_source, fixed = TRUE))
  expect_match(server_source,
               '"quantification_remove_all", "Remove All"', fixed = TRUE)
  expect_match(server_source, '"openspecy-tab-active-state"', fixed = TRUE)
  expect_match(ui_source, ".openspecy-tab-has-active", fixed = TRUE)
  expect_false(grepl('"quant_ratio_bounds"', ui_source, fixed = TRUE))
  expect_false(grepl("app_quantification_indices", global_source,
                     fixed = TRUE))
  expect_false(grepl("quant_carbonyl_saub", ui_source, fixed = TRUE))
  expect_match(ui_source, 'class = "openspecy-run-label"', fixed = TRUE)
  expect_match(ui_source, 'class = "fas fa-play"', fixed = TRUE)
  expect_false(grepl("openspecy-run-ready-label", ui_source, fixed = TRUE))
  expect_false(grepl("openspecy-run-pending-label", ui_source, fixed = TRUE))
  expect_match(ui_source,
               "#run_analysis.openspecy-run-button { display: none; }",
               fixed = TRUE)
  expect_match(ui_source, "shinyjs::disabled(", fixed = TRUE)
  expect_match(server_source,
               'shinyjs::toggleState("run_analysis", condition = !is.null(active_file_info()))',
               fixed = TRUE)
  expect_true(all(vapply(
    c("range_artifact_ratio", "co2_artifact_ratio"),
    function(id) grepl(paste0('"', id, '"'), ui_source, fixed = TRUE),
    logical(1)
  )))
  expect_false(grepl("range_automation_status", ui_source, fixed = TRUE))
  expect_false(grepl("co2_automation_status", ui_source, fixed = TRUE))
  expect_match(
    ui_source,
    "Every ratio uses exactly the final processed uploaded spectrum visible",
    fixed = TRUE
  )
  expect_false(grepl("quant_treatment|quant_fill_|quant_poly_", ui_source))
  expect_false(grepl("app_prepare_quantification_source", global_source,
                     fixed = TRUE))
  expect_false(grepl("quantification_treatment", server_source,
                     fixed = TRUE))
  expect_match(server_source,
               "app_attach_quantification(processed, definitions, measurements)",
               fixed = TRUE)
})

test_that("bundled app exposes the on-demand historical donation choices", {
  app_path <- run_app(test_mode = TRUE)
  ui_source <- paste(readLines(file.path(app_path, "ui.R"), warn = FALSE),
                     collapse = "\n")
  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")

  expect_match(ui_source, '"Support Open Source Software"', fixed = TRUE)
  expect_match(ui_source, 'icon("donate")', fixed = TRUE)
  expect_match(server_source, 'title = tagList(icon("donate")', fixed = TRUE)
  expect_match(server_source, '"$25" = "https://www.paypal.com/donate/',
               fixed = TRUE)
  expect_match(server_source, '"Other" = "https://www.paypal.com/donate/',
               fixed = TRUE)
  expect_match(server_source, "easyClose = TRUE", fixed = TRUE)
})

test_that("bundled app uses collapsed responsive panels and one shared theme", {
  app_path <- run_app(test_mode = TRUE)
  ui_source <- paste(readLines(file.path(app_path, "ui.R"), warn = FALSE),
                     collapse = "\n")
  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")

  expect_match(ui_source, 'id = "analysis_settings"', fixed = TRUE)
  expect_match(ui_source, 'id = "download_panel_box"', fixed = TRUE)
  expect_match(ui_source, 'id = "spectra_box"', fixed = TRUE)
  expect_match(ui_source, "dark = NULL", fixed = TRUE)
  expect_match(ui_source, "help = NULL", fixed = TRUE)
  expect_match(ui_source, "rightUi = tagList(", fixed = TRUE)
  expect_lt(
    regexpr("openspecy-version-item", ui_source, fixed = TRUE)[[1L]],
    regexpr("openspecy-support-item", ui_source, fixed = TRUE)[[1L]]
  )
  expect_match(ui_source, "collapsed = TRUE", fixed = TRUE)
  expect_match(ui_source, "title = shiny::downloadButton(", fixed = TRUE)
  expect_match(ui_source, "app_theme_css()", fixed = TRUE)
  expect_match(ui_source, "width: 100% !important",
               fixed = TRUE)
  expect_match(ui_source, "flex: 0 0 calc(100% - 44px)", fixed = TRUE)
  expect_match(ui_source, "gap: .65rem", fixed = TRUE)
  expect_match(ui_source, "white-space: nowrap", fixed = TRUE)
  expect_match(ui_source,
               ".selectize-control.dropdown-active { z-index: 1100; }",
               fixed = TRUE)
  expect_match(ui_source,
               ".selectize-dropdown { z-index: 1101 !important; }",
               fixed = TRUE)
  expect_match(ui_source,
               "#choice_names { position: relative; z-index: 20; }",
               fixed = TRUE)
  expect_match(ui_source, "background: var(--openspecy-success)",
               fixed = TRUE)
  expect_match(
    ui_source,
    ".btn.openspecy-quality-success {\n          background: var(--openspecy-success)",
    fixed = TRUE
  )
  expect_match(
    ui_source,
    ".openspecy-quality-icon-success {\n          color: var(--openspecy-canvas)",
    fixed = TRUE
  )
  expect_match(ui_source, "background: #FFFFFF", fixed = TRUE)
  expect_match(ui_source, 'class = "openspecy-summary-column"', fixed = TRUE)
  expect_match(ui_source, '#spectra_box,\n        #analysis_summary_box',
               fixed = TRUE)
  expect_false(grepl("bs4Dash::popover", ui_source, fixed = TRUE))
  expect_false(grepl('data-toggle="popover"', ui_source, fixed = TRUE))
  expect_match(
    ui_source,
    "#spectra_box .direct-chat-contacts {\n          z-index: 40;",
    fixed = TRUE
  )
  expect_match(ui_source, "#sidebar_tables {", fixed = TRUE)
  expect_match(ui_source, "#spectra_box #mycardsidebar {", fixed = TRUE)
  expect_match(
    ui_source,
    "#spectra_box.direct-chat-contacts-open #mycardsidebar",
    fixed = TRUE
  )
  expect_match(
    ui_source,
    "#spectra_box.direct-chat-contacts-open #choice_names {",
    fixed = TRUE
  )
  expect_match(ui_source, "pointer-events: none;", fixed = TRUE)
  expect_match(ui_source,
               "background: var(--openspecy-panel) !important;",
               fixed = TRUE)

  expect_match(server_source, 'id = "analysis_summary_box"', fixed = TRUE)
  expect_match(server_source, "app_spectrum_plot(", fixed = TRUE)
  expect_match(server_source, "app_ratio_metadata_columns",
               fixed = TRUE)
  expect_match(server_source, "quantified_data()$metadata", fixed = TRUE)
  expect_match(server_source, "app_summary_row(metric_items)", fixed = TRUE)
  expect_match(server_source, "app_summary_row(plot_items)", fixed = TRUE)
  expect_match(server_source, "automatic_report_gate <- run_gated_reactive(function() {",
               fixed = TRUE)
  expect_match(server_source, "app_automatic_modal_content(automatic_report())",
               fixed = TRUE)
  expect_match(server_source, '"quality_automatic_details",', fixed = TRUE)
  expect_match(server_source, '"openspecy-automatic-applied",', fixed = TRUE)
  expect_false(grepl("automation_status_ui <- function", server_source,
                     fixed = TRUE))
  expect_false(grepl("range_automation_status", server_source, fixed = TRUE))
  expect_false(grepl("co2_automation_status", server_source, fixed = TRUE))
  expect_match(server_source,
               "artifact_ratio = co2_artifact_ratio", fixed = TRUE)
  expect_match(server_source,
               "artifact_ratio = range_artifact_ratio", fixed = TRUE)
  expect_match(server_source, 'min = value("MinFlat")', fixed = TRUE)
  expect_match(server_source, 'max = value("MaxFlat")', fixed = TRUE)
  expect_match(server_source,
               'updateNumericInput(\n            session, "MinRange"',
               fixed = TRUE)
  expect_match(server_source,
               'updateNumericInput(\n            session, "MaxRange"',
               fixed = TRUE)
  expect_match(server_source,
               'result$diagnostics$check == "high_tail"', fixed = TRUE)
  expect_match(
    ui_source, '"download_selection", "Download type",',
    fixed = TRUE
  )
  expect_match(
    server_source,
    'updateSelectInput(session, "download_selection",\n                      choices = choice_names, selected = selected)',
    fixed = TRUE
  )
  expect_false(grepl('uiOutput("download_ui")', ui_source, fixed = TRUE))
})

test_that("bundled app keeps disabled child controls out of analysis dependencies", {
  app_path <- run_app(test_mode = TRUE)
  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")
  bridge_source <- paste(readLines(
    file.path(app_path, "www", "parent-frame.js"), warn = FALSE
  ), collapse = "\n")

  expect_match(server_source,
               "intensity_args <- if(intensity_enabled)", fixed = TRUE)
  expect_match(server_source,
               "conform_args <- if(conform_enabled)", fixed = TRUE)
  expect_match(server_source,
               "baseline_args <- if(baseline_enabled)", fixed = TRUE)
  expect_match(server_source,
               "smooth_args <- if(smooth_enabled)", fixed = TRUE)
  expect_match(server_source, "effective_signal_selection", fixed = TRUE)
  expect_false(grepl(
    'if(!isTRUE(input$threshold_decision)) return("run_sig_over_noise")',
    server_source, fixed = TRUE
  ))
  expect_match(server_source, "signal_label = preview_signal_label()", fixed = TRUE)
  expect_match(
    server_source,
    'legend_title <- if(identical(map_color, "Signal/Noise"))',
    fixed = TRUE
  )
  # A single Run button, gated only on upload completion, is the sole
  # trigger for the expensive analysis tranche; there are no per-tab
  # owner switches left to keep child controls inert while disabled.
  expect_false(grepl("set_advanced_child_state <- function(enabled)",
                     server_source, fixed = TRUE))
  expect_false(grepl(
    "enabled ? el.selectize.enable() : el.selectize.disable()",
    server_source, fixed = TRUE
  ))
  expect_match(server_source,
               'shinyjs::toggleState("run_analysis", condition = !is.null(active_file_info()))',
               fixed = TRUE)
  expect_false(grepl("active_preprocessing|active_identification|active_advanced|active_quantification",
                     server_source))
  expect_false(grepl("list(DataR(), input$signal_selection)", server_source,
                     fixed = TRUE))
  expect_match(server_source, "active_ratio_definitions", fixed = TRUE)
  expect_match(server_source, "active_measurement_definitions", fixed = TRUE)
  expect_false(grepl("quant_measurement_enabled", server_source,
                     fixed = TRUE))
  expect_match(server_source, "isolate(input$quant_ratio_name)",
               fixed = TRUE)
  expect_match(server_source,
               paste0(
                 "processed <- DataR()\n",
                 "    definitions <- active_ratio_definitions()\n",
                 "    measurements <- active_measurement_definitions()"
               ),
               fixed = TRUE)
  expect_match(server_source,
               "defaults <- app_quantification_defaults(",
               fixed = TRUE)
  expect_match(server_source, "quantification_axis <- reactiveVal(NULL)",
               fixed = TRUE)
  expect_match(
    server_source,
    "observeEvent(list(quantification_axis(), input$quant_ratio_type)",
    fixed = TRUE
  )
  expect_false(grepl(
    "observeEvent(list(input$file, input$quant_ratio_type)",
    server_source, fixed = TRUE
  ))
  expect_match(server_source,
               "axis = if(is.null(axis_state)) NULL else axis_state$axis",
               fixed = TRUE)
  expect_false(grepl(
    "if(is.null(preprocessed$data)) {\n      return()\n    }",
    server_source, fixed = TRUE
  ))
  expect_false(grepl("quantification_source <- reactive", server_source,
                     fixed = TRUE))
  expect_match(bridge_source,
               "if (!analysisPhaseActive || !shinyIsBusy) return;",
               fixed = TRUE)
})

test_that("a new upload resets Run-gated results and marks the Run button dirty", {
  app_path <- run_app(test_mode = TRUE)
  global_source <- paste(readLines(file.path(app_path, "global.R"), warn = FALSE),
                         collapse = "\n")
  server_source <- paste(readLines(file.path(app_path, "server.R"), warn = FALSE),
                         collapse = "\n")
  ui_source <- paste(readLines(file.path(app_path, "ui.R"), warn = FALSE),
                     collapse = "\n")
  bridge_source <- paste(readLines(
    file.path(app_path, "www", "parent-frame.js"), warn = FALSE
  ), collapse = "\n")
  read_start <- regexpr("read_uploaded_files <- function", server_source,
                        fixed = TRUE)[[1L]]
  stage_start <- regexpr("stage_selected_files <- function", server_source,
                         fixed = TRUE)[[1L]]
  local_start <- regexpr("if(!app_wasm_mode())", server_source,
                         fixed = TRUE)[[1L]]
  read_body <- substr(server_source, read_start, stage_start - 1L)
  stage_body <- substr(server_source, stage_start, local_start - 1L)

  expect_match(read_body, "extent_calibration <- pixel_calibration()", fixed = TRUE)
  expect_false(grepl('session, "pixel_size"', read_body, fixed = TRUE))
  expect_false(grepl('session, "pixel_unit"', read_body, fixed = TRUE))

  # Saved quantification definitions are independent of upload timing, so a
  # definition created before choosing a file must survive source staging.
  expect_false(grepl("ratio_definitions(app_empty_ratio_definitions())",
                     read_body, fixed = TRUE))
  expect_false(grepl(
    "measurement_definitions(app_empty_measurement_definitions())",
    read_body, fixed = TRUE
  ))
  expect_false(grepl("ratio_definitions(app_empty_ratio_definitions())",
                     stage_body, fixed = TRUE))
  expect_false(grepl(
    "measurement_definitions(app_empty_measurement_definitions())",
    stage_body, fixed = TRUE
  ))

  # Every Run-gated result is a reactiveVal cache (not a plain bindEvent()
  # reactive) so a fresh upload can explicitly clear it.
  for(gate in c("canonical_state", "quantified_data", "automatic_report",
                "pixel_projection")) {
    expect_match(
      server_source,
      paste0(gate, "_gate <- run_gated_reactive(function() {"),
      fixed = TRUE
    )
    expect_match(
      server_source,
      paste0(gate, " <- reactive(", gate, "_gate$read())"),
      fixed = TRUE
    )
  }
  expect_match(server_source, "ai_output <- reactive({", fixed = TRUE)
  expect_match(server_source, "quality_report <- reactive({", fixed = TRUE)
  expect_match(server_source, "active_spectrum_view <- reactive({",
               fixed = TRUE)
  expect_match(
    server_source,
    "canonical_state_gate <- run_gated_reactive(function() {\n    req(!is.null(preprocessed$data))\n    # Never let a failed replacement Run expose the prior Run's source pixel\n    # through the rejected-pixel inspection lane.\n    inspection_source_gate(NULL)",
    fixed = TRUE
  )
  expect_match(server_source,
               "selected, step = 10, metric = effective_signal_selection()",
               fixed = TRUE)
  expect_false(grepl(
    "safe_selected_value(canonical_signal_noise())", server_source,
    fixed = TRUE
  ))

  # A successful new upload clears every cache and marks the button dirty;
  # canonical_final() and the heatmap both show a "click Run" state instead
  # of the previous dataset's stale results.
  expect_match(server_source, "analysis_needs_reset(TRUE)", fixed = TRUE)
  expect_match(server_source, '"openspecy-upload-materialized"', fixed = TRUE)
  expect_false(grepl('"openspecy-analysis-complete"', server_source,
                     fixed = TRUE))
  expect_match(server_source, "canonical_state_gate$clear()", fixed = TRUE)
  expect_match(server_source, "quantified_data_gate$clear()", fixed = TRUE)
  expect_match(server_source, "automatic_report_gate$clear()", fixed = TRUE)
  expect_match(server_source, "ai_output_gate$clear()", fixed = TRUE)
  expect_match(server_source, "pixel_projection_gate$clear()", fixed = TRUE)
  clear_position <- regexpr("pixel_projection_gate$clear()", server_source,
                            fixed = TRUE)
  publish_position <- regexpr("preprocessed$data <- rout", server_source,
                              fixed = TRUE)
  expect_true(clear_position < publish_position)
  expect_match(
    server_source,
    'need(\n      !isTRUE(analysis_needs_reset()),\n      "A new dataset was uploaded. Click Run to analyze it."\n    )',
    fixed = TRUE
  )
  expect_match(
    server_source,
    "if(is.null(pixel_projection())) {",
    fixed = TRUE
  )

  # The upload success branch publishes the new source only after clearing
  # all prior Run-gated state; unit restoration may update controls between
  # publishing and clearing the upload status.
  expect_match(server_source, "preprocessed$data <- rout", fixed = TRUE)
  expect_match(server_source, "set_upload_status(NULL)", fixed = TRUE)
  expect_match(
    server_source,
    "invalidate_analysis()\n        analysis_needs_reset(TRUE)\n        canonical_state_gate$clear()",
    fixed = TRUE
  )

  # Settings changes (any effective input tracked for the analysis snapshot)
  # reveal Run. A click records the active run and clears only the work that
  # click captured; changes made during the run remain pending afterward.
  expect_match(
    server_source,
    "analysis_invalidation_revision <- reactiveVal(0L)",
    fixed = TRUE
  )
  expect_match(
    server_source,
    "analysis_run_revision <- reactiveVal(NA_integer_)",
    fixed = TRUE
  )
  expect_match(
    server_source,
    "last_settings_signature <- reactiveVal(NULL)",
    fixed = TRUE
  )
  expect_match(
    server_source,
    "if(!is.null(previous) && !identical(current, previous)) {\n      invalidate_analysis()",
    fixed = TRUE
  )
  expect_match(
    server_source,
    "c(app_live_display_input_ids, app_quantification_builder_input_ids)",
    fixed = TRUE
  )
  expect_match(global_source,
               "app_quantification_builder_input_ids <- c(", fixed = TRUE)
  expect_match(
    server_source,
    "observeEvent(input$run_analysis, {\n    analysis_running(TRUE)\n    analysis_run_revision(isolate(analysis_invalidation_revision()))\n    analysis_dirty(FALSE)\n    analysis_needs_reset(FALSE)",
    fixed = TRUE
  )
  expect_match(server_source, "analysis_running <- reactiveVal(FALSE)",
               fixed = TRUE)
  expect_match(server_source,
               "running <- files_ready && isTRUE(analysis_running())",
               fixed = TRUE)
  expect_match(server_source,
               'output$openspecy_local_file_count <- renderText({',
               fixed = TRUE)
  expect_match(server_source,
               'if(!count) return("No files uploaded")', fixed = TRUE)
  expect_match(server_source,
               '"openspecy-run-dirty", condition = dirty',
               fixed = TRUE)
  expect_match(server_source,
               '"openspecy-run-running", condition = running',
               fixed = TRUE)
  expect_match(server_source, "settings$lib_org <- NULL", fixed = TRUE)
  expect_match(server_source, "library_organizations(orgs)", fixed = TRUE)
  expect_match(ui_source, 'app_static_asset_url("parent-frame.js")',
               fixed = TRUE)
  expect_match(ui_source, "tools::md5sum(source)", fixed = TRUE)
  expect_false(grepl("openspecy-run-ready-label", ui_source, fixed = TRUE))
  expect_false(grepl("openspecy-run-pending-label", ui_source, fixed = TRUE))
  expect_false(grepl("function bindRunButtonContent()", bridge_source,
                     fixed = TRUE))
  expect_false(grepl('addCustomMessageHandler("openspecy-run-content"',
                     bridge_source, fixed = TRUE))
  expect_match(server_source,
               "observeEvent(input$openspecy_run_settled, {", fixed = TRUE)
  expect_match(server_source,
               "completed <- is.list(state) && is.null(state$error)",
               fixed = TRUE)
  expect_match(server_source, "pending <- !identical(", fixed = TRUE)
  expect_match(server_source, "analysis_running(FALSE)", fixed = TRUE)
  expect_match(server_source, "analysis_dirty(!completed || pending)",
               fixed = TRUE)
  expect_match(bridge_source,
               '"openspecy_run_settled", Date.now()', fixed = TRUE)
  expect_match(bridge_source,
               'if (state.action === "run") {', fixed = TRUE)
  expect_match(bridge_source,
               'el.classList.remove("openspecy-run-dirty")', fixed = TRUE)
  expect_match(
    bridge_source,
    'el.classList.add("openspecy-run-running")',
    fixed = TRUE
  )
  expect_false(grepl(
    'el.classList.add("openspecy-run-running", "openspecy-run-ready")',
    bridge_source, fixed = TRUE
  ))

  # The button carries a dedicated class the CSS themes for both states, and
  # is not permanently bootstrap-green.
  expect_match(ui_source, 'class = "openspecy-run-button"', fixed = TRUE)
  expect_false(grepl('"btn-success openspecy-run-button"', ui_source, fixed = TRUE))
  expect_match(ui_source,
               ".btn.openspecy-run-button.openspecy-run-dirty:not(:disabled)",
               fixed = TRUE)
  expect_match(ui_source,
               "#run_analysis.openspecy-run-button.openspecy-run-dirty:not(.openspecy-run-running)",
               fixed = TRUE)
  expect_match(ui_source, "animation: openspecy-run-invite", fixed = TRUE)
  expect_match(ui_source, "@keyframes openspecy-run-invite", fixed = TRUE)
  expect_match(ui_source, "background: var(--openspecy-panel) !important;",
               fixed = TRUE)
})

test_that("bundled app streams fully processed file-backed map summaries", {
  app_path <- run_app(test_mode = TRUE)
  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")
  global_source <- paste(readLines(file.path(app_path, "global.R"),
                                   warn = FALSE), collapse = "\n")

  expect_false(grepl(
    "Fully Processed signal/noise is not available for file-backed",
    server_source, fixed = TRUE
  ))
  expect_match(
    server_source,
    "process = if(fully_processed)", fixed = TRUE
  )
  expect_match(server_source, "app_raw_snr_basis(spatial", fixed = TRUE)
  expect_match(
    server_source,
    "settings <- current_processing_settings()",
    fixed = TRUE
  )
  expect_match(
    server_source,
    "function(block) ordinary_process(\n            block, settings = settings, view_only = TRUE",
    fixed = TRUE
  )
  expect_match(
    server_source,
    "function(block) app_intensity_snr_basis(block, settings)",
    fixed = TRUE
  )
  expect_match(server_source, "app_snr_range_bands(", fixed = TRUE)
  expect_match(server_source, "app_effective_range_settings(", fixed = TRUE)
  expect_match(
    global_source,
    "settings$make_rel_decision <- FALSE", fixed = TRUE
  )
  expect_match(server_source, "serialized_rds <- nrow(file_info) == 1L",
               fixed = TRUE)
  expect_match(server_source, "app_restore_spatial_coordinates(", fixed = TRUE)
  expect_match(server_source, "classify_filespec_best <- function", fixed = TRUE)
  expect_match(server_source, "selected_filespec_library_matches <- reactive",
               fixed = TRUE)
  expect_match(server_source, "selected_filespec_model_predictions <- reactive",
               fixed = TRUE)
  expect_match(global_source, "OpenSpecy:::.filespec_smoothed_values(",
               fixed = TRUE)
  expect_false(grepl("turn off Spatial Smooth", global_source, fixed = TRUE))
})

test_that("Raw/Spatial signal/noise honors active Range Selection", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))
  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  setwd(app_path)
  on.exit(setwd(old_wd), add = TRUE)
  sys.source(file.path(app_path, "global.R"), envir = env)
  ui_source <- paste(readLines(file.path(app_path, "ui.R"), warn = FALSE),
                     collapse = "\n")
  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")
  expect_match(ui_source, 'numericInput("MinRange"', fixed = TRUE)
  expect_match(ui_source, 'numericInput("MaxRange"', fixed = TRUE)
  expect_match(ui_source, '"range_add", "Add Restriction"', fixed = TRUE)
  expect_match(server_source, "range_definitions <- reactiveVal(",
               fixed = TRUE)

  axis <- c(500, 1000, 1500, 2000, 2500)
  object <- as_OpenSpecy(
    x = axis,
    spectra = data.frame(
      first = c(100, 1, 2, 3, 100),
      second = c(50, 2, 4, 8, 80)
    ),
    session_id = FALSE
  )
  settings <- list(
    intensity_decision = FALSE, intensity_corr = "none",
    range_decision = FALSE, range_automate = FALSE,
    range_artifact_ratio = 2, MinRange = 1000, MaxRange = 2000,
    range_definitions = data.frame(
      id = 1:2, minimum = c(1000, 2500), maximum = c(2000, 2500)
    )
  )
  expect_identical(
    env$app_raw_snr_basis(object, settings)$wavenumber,
    object$wavenumber
  )

  settings$range_decision <- TRUE
  expected <- restrict_range(
    object, min = c(1000, 2500), max = c(2000, 2500), make_rel = FALSE
  )
  actual <- env$app_raw_snr_basis(object, settings)
  expect_identical(actual$wavenumber, expected$wavenumber)
  expect_equal(actual$spectra, expected$spectra)
  expect_identical(
    env$app_snr_range_bands(axis, settings), c(2L, 3L, 4L, 5L)
  )
  expect_equal(
    sig_noise(actual, metric = "sig_times_noise", abs = FALSE),
    sig_noise(expected, metric = "sig_times_noise", abs = FALSE)
  )
  expect_false(isTRUE(all.equal(
    sig_noise(actual, metric = "sig_times_noise", abs = FALSE),
    sig_noise(object, metric = "sig_times_noise", abs = FALSE)
  )))

  settings$range_automate <- TRUE
  expect_identical(env$app_snr_range_bands(axis, settings), seq_along(axis))

  settings$range_automate <- FALSE
  settings$range_definitions <- env$app_empty_range_definitions()
  expect_identical(
    env$app_snr_range_bands(axis, settings), c(2L, 3L, 4L)
  )

  definitions <- env$app_add_range_definition(
    env$app_empty_range_definitions(), 800, 2200
  )
  definitions <- env$app_add_range_definition(definitions, 2420, 3200)
  expect_equal(definitions$minimum, c(800, 2420))
  expect_equal(definitions$maximum, c(2200, 3200))
  expect_error(
    env$app_add_range_definition(definitions, 800, 2200),
    "already been added"
  )
  settings$range_definitions <- definitions
  first_signature <- env$app_effective_range_settings(settings)
  settings$MinRange <- 1200
  settings$MaxRange <- 1800
  expect_identical(
    env$app_effective_range_settings(settings), first_signature
  )
})

test_that("bundled app exposes the gated Cluster Buster strategy", {
  app_path <- run_app(test_mode = TRUE)
  ui_source <- paste(readLines(file.path(app_path, "ui.R"), warn = FALSE),
                     collapse = "\n")
  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")

  expect_match(ui_source,
               '"Cluster Buster 1000" = "cluster_buster_1000"',
               fixed = TRUE)
  expect_match(server_source,
               "Cluster Buster 1000 requires Threshold Signal / Noise",
               fixed = TRUE)
  expect_match(server_source, "app_stream_filespec_processed_mean(",
               fixed = TRUE)
  expect_match(server_source,
               "prepared_reference_override = temporary_reference",
               fixed = TRUE)
  expect_match(server_source, "app_cluster_buster_decisions(", fixed = TRUE)
})

test_that("pixel operations skip single spectra and explicit centroid sources", {
  app_path <- run_app(test_mode = TRUE)
  server_source <- paste(readLines(file.path(app_path, "server.R"), warn = FALSE),
                         collapse = "\n")

  expect_match(
    server_source,
    "!isTRUE(input$spatial_decision) || ncol(uploaded$spectra) <= 1L",
    fixed = TRUE
  )
  expect_match(server_source, "if(app_is_explicit_centroid_source(uploaded) ||",
               fixed = TRUE)
  expect_match(server_source,
               "if(app_is_explicit_centroid_source(source)) return(FALSE)",
               fixed = TRUE)
  expect_match(server_source, "!app_is_explicit_centroid_source(da) &&",
               fixed = TRUE)
  expect_match(
    server_source,
    "isTRUE(input$collapse_decision) && count > 1L",
    fixed = TRUE
  )
})

test_that("Mean Up conform replaces the preserve-uploaded-axis switch", {
  app_path <- run_app(test_mode = TRUE)
  ui_source <- paste(readLines(file.path(app_path, "ui.R"), warn = FALSE),
                     collapse = "\n")
  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")
  global_source <- paste(readLines(file.path(app_path, "global.R"),
                                   warn = FALSE), collapse = "\n")

  expect_false(grepl("preserve_uploaded_axis\"", ui_source, fixed = TRUE))
  expect_match(ui_source, '"Mean Up" = "mean_up"', fixed = TRUE)
  expect_match(ui_source, 'selected = "mean_up"', fixed = TRUE)

  expect_match(global_source, "app_conform_preserve_axis <- function(",
               fixed = TRUE)

  # ordinary_process() decides once per call whether to resample the
  # uploaded spectra or leave the axis alone, and stamps that decision onto
  # its result so identify_blockwise() (called separately, on the already-
  # processed object, from several different pipeline stages) makes exactly
  # the same choice when aligning shared reference support.
  expect_match(
    server_source,
    paste0(
      "preserve_uploaded_axis <- app_conform_preserve_axis(\n",
      "        processed, value(\"conform_decision\"), ",
      "value(\"conform_selection\"),\n",
      "        value(\"conform_res\")\n      )"
    ),
    fixed = TRUE
  )
  expect_match(
    server_source,
    'attr(result, "preserve_uploaded_axis") <- preserve_uploaded_axis',
    fixed = TRUE
  )
  expect_match(
    server_source,
    'preserve_axis <- isTRUE(attr(object, "preserve_uploaded_axis", exact = TRUE))',
    fixed = TRUE
  )
})

test_that("bundled app keeps a stable native download link", {
  app_path <- run_app(test_mode = TRUE)
  ui_source <- paste(readLines(file.path(app_path, "ui.R"), warn = FALSE),
                     collapse = "\n")
  global_source <- paste(readLines(file.path(app_path, "global.R"),
                                   warn = FALSE), collapse = "\n")
  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")

  expect_match(ui_source, 'shiny::downloadButton(\n              "download_data"',
               fixed = TRUE)
  expect_false(grepl("downloadButton <- function", global_source, fixed = TRUE))
  expect_false(grepl('label = downloadButton("download_data"', server_source,
                     fixed = TRUE))
  expect_match(server_source, "overwrite = TRUE", fixed = TRUE)
  expect_match(
    server_source,
    'return(paste0("os_metadata_", human_ts(), ".csv"))',
    fixed = TRUE
  )
  expect_match(
    server_source,
    'fwrite(data.table::as.data.table(user_metadata()), file)',
    fixed = TRUE
  )
  expect_match(server_source, "did not create a nonempty download", fixed = TRUE)
})

test_that("bundled Shiny app helpers can be sourced when app packages exist", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:",
    paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)

  expect_error(sys.source(file.path(app_path, "global.R"), envir = env), NA)
  expect_true(is.function(env$load_app_library))
  expect_true(is.function(env$app_library_dir))
  expect_true(is.function(env$app_download_choices))
  expect_true(is.function(env$app_download_label))
  expect_true(is.function(env$app_apply_range_automation))
  expect_true(is.function(env$app_apply_spectral_corrections))
  expect_true(is.function(env$app_attach_correction_metadata))
  expect_true(is.function(env$app_conform_axis))
  expect_true(is.function(env$app_quality_ui_report))
  expect_true(is.function(env$app_quality_status_report))
  expect_true(is.function(env$app_threshold_quality_report))
  expect_true(is.function(env$app_quality_counts))
  expect_true(is.function(env$app_quality_success_description))
  expect_true(is.function(env$app_quality_modal_content))
  expect_true(is.function(env$app_automatic_report))
  expect_true(is.function(env$app_automatic_modal_content))
  expect_true(is.function(env$app_category_palette))
  expect_true(is.function(env$app_category_colorscale))
  expect_true(is.function(env$app_heatmap_legend_layout))
  expect_true(is.function(env$app_add_measurement_definition))
  expect_true(is.function(env$app_measurement_definition_label))
  expect_true(is.function(env$app_spectrum_legend_layout))
  expect_true(is.function(env$app_theme_css))
  expect_true(is.function(env$app_summary_row))
  expect_true(is.function(env$app_style_plotly))
  expect_true(is.function(env$app_spectrum_plot))
  expect_true(is.function(env$app_tab_active_states))
  expect_true(is.function(env$app_empty_spectrum_plot))
  expect_match(env$app_version_display$text, "^OpenSpecy ")

  off_settings <- stats::setNames(
    as.list(rep(FALSE, length(unique(unlist(env$app_tab_switch_ids()))))),
    unique(unlist(env$app_tab_switch_ids()))
  )
  off_states <- env$app_tab_active_states(
    off_settings, env$app_empty_ratio_definitions(),
    env$app_empty_measurement_definitions()
  )
  expect_false(any(off_states))
  off_settings$make_rel_decision <- TRUE
  on_states <- env$app_tab_active_states(
    off_settings, env$app_empty_ratio_definitions(),
    env$app_empty_measurement_definitions()
  )
  expect_true(on_states[["preprocessing"]])
  expect_false(on_states[["quantification"]])
  saved_ratio <- env$app_add_ratio_definition(
    env$app_empty_ratio_definitions(), "Carbonyl", "area",
    c(1650, 1850), c(1420, 1500)
  )
  quant_states <- env$app_tab_active_states(
    off_settings, saved_ratio, env$app_empty_measurement_definitions()
  )
  expect_true(quant_states[["quantification"]])

  expect_true(all(c(
    "canvas", "panel", "panel_2", "border", "accent", "success", "text",
    "muted", "grid", "axis", "raw", "reference", "spectrum"
  ) %in% names(env$app_theme)))
  theme_css <- env$app_theme_css()
  expect_match(theme_css, "--openspecy-canvas:", fixed = TRUE)
  expect_match(theme_css, "--openspecy-panel-2:", fixed = TRUE)
  expect_match(theme_css, "--openspecy-accent:", fixed = TRUE)
  expect_match(theme_css, "--openspecy-success:", fixed = TRUE)
  expect_identical(env$app_plot_palette$primary, env$app_theme$accent)
  expect_identical(env$app_plot_palette$raw, env$app_theme$raw)
  expect_identical(env$app_plot_palette$reference, env$app_theme$reference)
  expect_identical(env$app_plot_palette$spectrum, "#FFFFFF")
  expect_error(env$app_theme_css(list()), "required color tokens")

  info <- htmltools::renderTags(env$footnote(
    "More information", "A substantive explanation."
  ))$html
  expect_match(paste(info, collapse = "\n"), "A substantive explanation.",
               fixed = TRUE)
  expect_error(env$footnote("More information"), "substantive details")

  one_item <- as.character(env$app_summary_row(list(tags$span("one"))))
  two_items <- as.character(env$app_summary_row(list(
    tags$span("one"), tags$span("two")
  )))
  three_items <- as.character(env$app_summary_row(list(
    tags$span("one"), tags$span("two"), tags$span("three")
  )))
  expect_match(one_item, "row openspecy-summary-grid", fixed = TRUE)
  expect_match(one_item, "col-sm-12 openspecy-summary-panel", fixed = TRUE)
  expect_equal(lengths(regmatches(
    two_items, gregexpr("col-sm-6", two_items, fixed = TRUE)
  )), 2L)
  expect_equal(lengths(regmatches(
    three_items, gregexpr("col-sm-4", three_items, fixed = TRUE)
  )), 3L)
  expect_null(env$app_summary_row(list(NULL, NULL)))

  expect_s3_class(env$app_empty_spectrum_plot(), "plotly")
  empty_plot <- plotly::plotly_build(env$app_empty_spectrum_plot())
  expect_identical(
    empty_plot$x$layout$annotations[[1L]]$text,
    "Upload some data to get started."
  )
  expect_identical(empty_plot$x$layout$paper_bgcolor,
                   env$app_plot_palette$panel)
  expect_identical(empty_plot$x$layout$xaxis$gridcolor,
                   env$app_plot_palette$grid)

  axis <- c(1000, 1100, 1200)
  active <- as_OpenSpecy(axis, data.frame(active = c(0.2, 0.8, 0.3)))
  raw <- as_OpenSpecy(axis, data.frame(raw = c(10, 20, 12)))
  reference <- as_OpenSpecy(axis, data.frame(reference = c(0.1, 0.7, 0.4)))
  spectrum_plot <- plotly::plotly_build(env$app_spectrum_plot(
    active = active, raw = raw, reference = reference
  ))
  spectrum_traces <- spectrum_plot$x$data
  expect_identical(
    vapply(spectrum_traces, `[[`, character(1), "name"),
    c("Raw spectrum", "Active spectrum", "Identification match")
  )
  expect_identical(
    vapply(spectrum_traces, function(trace) trace$line$color, character(1)),
    c("rgba(203, 213, 225, 0.24)", env$app_plot_palette$spectrum,
      env$app_plot_palette$reference)
  )
  expect_identical(
    vapply(spectrum_traces, function(trace) trace$line$dash, character(1)),
    c("solid", "solid", "dot")
  )
  expect_true(all(vapply(
    spectrum_traces, function(trace) isTRUE(trace$showlegend), logical(1)
  )))
  expect_identical(spectrum_plot$x$layout$legend$orientation, "h")
  expect_identical(spectrum_plot$x$layout$legend$x, 0)
  expect_gt(spectrum_plot$x$layout$legend$y, 1)
  expect_gte(spectrum_plot$x$layout$margin$t, 70)
  expect_lt(spectrum_plot$x$layout$margin$r, 40)

  mobile_plot <- plotly::plotly_build(env$app_spectrum_plot(
    active, raw = raw, reference = reference, plot_width = 390
  ))
  expect_identical(mobile_plot$x$layout$legend$orientation, "h")
  expect_gt(mobile_plot$x$layout$legend$y, 1)
  expect_gte(mobile_plot$x$layout$margin$t, 90)

  active_only <- plotly::plotly_build(env$app_spectrum_plot(active))
  expect_identical(
    vapply(active_only$x$data, `[[`, character(1), "name"),
    "Active spectrum"
  )
  raw_overlay <- plotly::plotly_build(env$app_spectrum_plot(active, raw = raw))
  expect_identical(
    vapply(raw_overlay$x$data, `[[`, character(1), "name"),
    c("Raw spectrum", "Active spectrum")
  )
  reference_overlay <- plotly::plotly_build(env$app_spectrum_plot(
    active, reference = reference
  ))
  expect_identical(
    vapply(reference_overlay$x$data, `[[`, character(1), "name"),
    c("Active spectrum", "Identification match")
  )

  normalized_overlays <- plotly::plotly_build(env$app_spectrum_plot(
    active, raw = raw, reference = reference, make_rel = TRUE
  ))
  expect_equal(
    as.numeric(normalized_overlays$x$data[[2L]]$y),
    c(0, 1, 1 / 6)
  )
  expect_equal(range(normalized_overlays$x$data[[1L]]$y), c(0, 1))
  expect_equal(range(normalized_overlays$x$data[[2L]]$y), c(0, 1))
  expect_equal(range(normalized_overlays$x$data[[3L]]$y), c(0, 1))

  coefficients <- data.table::data.table(
    dimensions_used = c(1L, 3L), dimension_units = c(-2, 1),
    variable = 1L, name = "ftir_test class", names = c(1000, 1200)
  )
  model <- list(
    model_type = "logistic_regression", coefficients = coefficients,
    dimension_conversion = data.table::data.table(
      factor_num = 1L, name = "ftir_test class"
    ),
    all_variables = axis
  )
  weighted <- plotly::plotly_build(env$app_spectrum_plot(
    active, model = model, model_class = "ftir_test class"
  ))
  weighted_names <- vapply(weighted$x$data, function(trace) {
    if(is.null(trace$name)) "" else trace$name
  }, character(1))
  heat_index <- which(vapply(
    weighted$x$data, function(trace) identical(trace$type, "heatmap"),
    logical(1)
  ))
  legend_index <- which(weighted_names == "Logistic weight")
  expect_length(heat_index, 1L)
  expect_length(legend_index, 1L)
  expect_identical(weighted$x$data[[heat_index]]$legendgroup,
                   "logistic_weight")
  expect_identical(weighted$x$data[[legend_index]]$legendgroup,
                   "logistic_weight")
  expect_true(isTRUE(weighted$x$data[[legend_index]]$showlegend))
  expect_identical(weighted$x$layout$legend$groupclick, "togglegroup")

  data_table_active <- active
  data_table_active$spectra <- data.table::as.data.table(active$spectra)
  data_table_plot <- plotly::plotly_build(
    env$app_spectrum_plot(data_table_active)
  )
  expect_identical(
    as.numeric(data_table_plot$x$data[[1L]]$y),
    c(0.2, 0.8, 0.3)
  )

  local({
    env$load_data()
    expect_s3_class(testdata, "data.table")
    expect_true(all(c("wavenumber", "intensity") %in% names(testdata)))
    expect_gt(nrow(testdata), 0)
  })
})

test_that("bundled app correction and quality helpers preserve auditable state", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  plateau <- cbind(first = seq_len(40), second = seq_len(40) / 2)
  plateau[20:21, 1] <- 100
  saturated <- as_OpenSpecy(seq_len(40), as.data.frame(plateau))
  restricted <- env$app_apply_spectral_corrections(
    saturated, spike = FALSE, saturation = "auto",
    saturation_args = list(saturation_guard = 1L)
  )
  diagnostic <- attr(restricted, "saturation_restriction")
  expect_true(diagnostic$applied)
  expect_identical(
    attr(restricted, "app_automatic_correction_state"),
    c(spike = FALSE, saturation = TRUE)
  )
  rebuilt <- as_OpenSpecy(
    restricted$wavenumber,
    as.data.frame(restricted$spectra),
    metadata = restricted$metadata
  )
  rebuilt <- env$app_copy_correction_history(restricted, rebuilt)
  expect_identical(
    attr(rebuilt, "app_automatic_correction_state"),
    c(spike = FALSE, saturation = TRUE)
  )
  expect_false(any(env$app_conform_axis(restricted, 1) %in% 19:22))
  annotated <- env$app_attach_correction_metadata(restricted)
  expect_true(all(c(
    "saturation_restriction_applied",
    "saturation_restriction_reason",
    "saturation_loss_fraction",
    "saturation_excluded_ranges",
    "saturation_proposed_loss_fraction",
    "saturation_proposed_excluded_ranges",
    "saturation_detected_spectra"
  ) %in% names(annotated$metadata)))
  expect_true(all(annotated$metadata$saturation_restriction_applied))

  rejected_values <- c(0, rep(10, 9), 0)
  rejected_source <- as_OpenSpecy(
    0:10, data.frame(sample = rejected_values)
  )
  rejected <- env$app_apply_spectral_corrections(
    rejected_source, spike = FALSE, saturation = 10,
    saturation_args = list(
      saturation_guard = 0L, max_saturation_loss = 0.70
    )
  )
  rejected_metadata <- env$app_attach_correction_metadata(rejected)$metadata
  expect_false(rejected_metadata$saturation_restriction_applied)
  expect_equal(rejected_metadata$saturation_loss_fraction, 0)
  expect_gt(rejected_metadata$saturation_proposed_loss_fraction, 0.70)
  expect_true(is.na(rejected_metadata$saturation_excluded_ranges))
  expect_false(is.na(
    rejected_metadata$saturation_proposed_excluded_ranges
  ))

  report <- data.frame(
    status = c("error", "warning", "pass", "warning"),
    test_id = c(
      "spectrum:a:missing_values", "spectrum:a:low_snr",
      "spectrum:a:flat_spectrum", "spectrum:a:spike"
    ),
    check = c("missing_values", "low_snr", "flat_spectrum", "spike"),
    description = c(
      "Missing values found", "Low signal found", "Flat check passed",
      "Spike detected"
    ),
    likely_cause = c("Import problem", "Weak signal", NA, "Impulse"),
    potential_fix = c(
      "Repair the import", "Recollect", "No action required.", "Correct it"
    ),
    metric = c("non_finite_count", "snr", NA, "score"),
    value = c(1, 2, NA, 9), threshold = c(0, 4, NA, 8),
    region_min = c(NA, NA, NA, 60),
    region_max = c(NA, NA, NA, 60),
    stringsAsFactors = FALSE
  )
  ui_report <- env$app_quality_ui_report(report)
  # app_quality_ui_report() processes whatever check rows the given report
  # contains -- it does not filter by app_quality_checks (low_snr here is
  # deliberately not one of the app's configured checks, demonstrating that
  # loose coupling), and it no longer drops app_automatic_quality_checks
  # members (spike/saturation/co2_region/high_tail) either: those are also
  # reported as Warnings/Successes now, in addition to Automatic
  # Corrections Made, not exclusively there.
  expect_false("low_snr" %in% env$app_quality_checks)
  expect_true("spike" %in% env$app_automatic_quality_checks)
  expect_identical(ui_report$check,
                   c("missing_values", "low_snr", "flat_spectrum", "spike"))
  expect_identical(ui_report$status,
                   c("warning", "warning", "success", "warning"))
  expect_identical(
    env$app_quality_counts(report),
    c(warning = 3L, success = 1L)
  )
  warning_html <- paste(as.character(
    env$app_quality_modal_content(report, "warning")
  ), collapse = "")
  success_html <- paste(as.character(
    env$app_quality_modal_content(report, "success")
  ), collapse = "")
  expect_match(warning_html, "Finding:", fixed = TRUE)
  expect_match(warning_html, "Evidence:", fixed = TRUE)
  expect_match(warning_html, "Interpretation:", fixed = TRUE)
  expect_match(warning_html, "Action:", fixed = TRUE)
  expect_match(warning_html, "Missing values found", fixed = TRUE)
  expect_match(warning_html, "Low signal found", fixed = TRUE)
  expect_false(grepl("Flat check passed", warning_html, fixed = TRUE))
  # spike is an app_automatic_quality_checks member, but Warnings/Successes
  # no longer excludes those (see app_quality_ui_report()) -- it now shows
  # here in addition to Automatic Corrections Made, not instead of it.
  expect_match(warning_html, "Spike detected", fixed = TRUE)
  expect_match(success_html, "Finding:", fixed = TRUE)
  expect_match(success_html, "Evidence:", fixed = TRUE)
  expect_match(
    success_html,
    "finite intensity range exceeds the configured flat-spectrum tolerance",
    fixed = TRUE
  )
  expect_false(grepl("check passed", success_html, fixed = TRUE))
  expect_false(grepl("Interpretation:", success_html, fixed = TRUE))
  expect_false(grepl("Action:", success_html, fixed = TRUE))
  expect_false(grepl("No likely cause was recorded", success_html,
                     fixed = TRUE))
  expect_false(grepl("No action required", success_html, fixed = TRUE))
  expect_false(grepl("Missing values found", success_html, fixed = TRUE))
  expect_false(grepl("Low signal found", success_html, fixed = TRUE))
  expect_false(grepl("Automatic correction:", warning_html, fixed = TRUE))
  expect_false(grepl("Automatic correction:", success_html, fixed = TRUE))

  empty_warning_html <- paste(as.character(
    env$app_quality_modal_content(data.frame(), "warning")
  ), collapse = "")
  empty_success_html <- paste(as.character(
    env$app_quality_modal_content(data.frame(), "success")
  ), collapse = "")
  expect_match(empty_warning_html, "No warning findings", fixed = TRUE)
  expect_match(empty_success_html, "No success findings", fixed = TRUE)
  expect_false(grepl("Upload a spectrum", empty_warning_html, fixed = TRUE))
  expect_false(grepl("Upload a spectrum", empty_success_html, fixed = TRUE))

  threshold_report <- env$app_threshold_quality_report(
    "a", snr_value = 5, snr_threshold = 4,
    correlation_value = 0.7, correlation_threshold = 0.7
  )
  expect_identical(threshold_report$check,
                   c("snr_threshold", "correlation_threshold"))
  expect_identical(threshold_report$status, c("success", "warning"))
  expect_match(threshold_report$description[[1L]], "is above", fixed = TRUE)
  expect_match(threshold_report$description[[2L]], "does not exceed",
               fixed = TRUE)

  below <- env$app_threshold_quality_report(
    "a", snr_value = 3, snr_threshold = 4
  )
  unavailable <- env$app_threshold_quality_report(
    "a", correlation_value = NA_real_, correlation_threshold = 0.7
  )
  expect_identical(below$status, "warning")
  expect_match(below$description, "is below", fixed = TRUE)
  expect_identical(unavailable$status, "warning")
  expect_match(unavailable$description, "could not be evaluated",
               fixed = TRUE)
  infinite_snr <- env$app_threshold_quality_report(
    "a", snr_value = Inf, snr_threshold = 4
  )
  expect_identical(infinite_snr$status, "success")
  expect_match(infinite_snr$description, "Inf is above", fixed = TRUE)
  alternate_signal <- env$app_threshold_quality_report(
    "a", snr_value = 5, snr_threshold = 4,
    signal_metric = "sig_times_noise"
  )
  expect_identical(alternate_signal$metric, "signal_times_noise")
  expect_match(alternate_signal$description, "Signal times noise",
               fixed = TRUE)
  sniff <- env$app_threshold_quality_report(
    "a", snr_value = 5, snr_threshold = 4, signal_metric = "SNiff"
  )
  expect_identical(env$app_signal_metric_label("SNiff"), "SNiff")
  expect_identical(sniff$metric, "sniff")
  expect_match(sniff$description, "SNiff", fixed = TRUE)
  expect_error(
    env$app_threshold_quality_report(
      "a", snr_value = 5, snr_threshold = Inf
    ),
    "finite number"
  )

  combined_report <- data.table::rbindlist(
    list(report, threshold_report), use.names = TRUE, fill = TRUE
  )
  warning_rows <- env$app_quality_status_report(combined_report, "warning")
  success_rows <- env$app_quality_status_report(combined_report, "success")
  expect_true(nrow(warning_rows) > 0L)
  expect_true(nrow(success_rows) > 0L)
  expect_true(all(warning_rows$status == "warning"))
  expect_true(all(success_rows$status == "success"))
  expect_length(intersect(warning_rows$test_id, success_rows$test_id), 0L)
  expect_true("correlation_threshold" %in% warning_rows$check)
  expect_false("snr_threshold" %in% warning_rows$check)
  expect_true("snr_threshold" %in% success_rows$check)
  expect_false("correlation_threshold" %in% success_rows$check)

  automatic_source <- saturated
  attr(automatic_source, "automatic_spike") <- list(
    applied = TRUE,
    corrected_regions = data.frame(
      spectrum_id = "first", region_min = 20, region_max = 20
    ),
    affected_spectra = "first"
  )
  range_diagnostics <- data.frame(
    check = c("co2_region", "high_tail"),
    accepted = c(TRUE, FALSE),
    total_spectra = c(2L, 2L),
    before_passes = c(1L, 2L),
    after_passes = c(2L, 2L),
    reason = c("improved", "no_failures"),
    message = c("", ""),
    original_range_min = c(400, 400),
    original_range_max = c(4000, 4000),
    applied_range_min = c(2200, 400),
    applied_range_max = c(2400, 4000),
    stringsAsFactors = FALSE
  )
  automatic <- env$app_automatic_report(
    automatic_source,
    diagnostics = range_diagnostics,
    enabled = c(spike = TRUE, saturation = TRUE,
                flatten = TRUE, tails = TRUE)
  )
  expect_identical(automatic$step,
                   c("spike", "saturation", "flatten", "tails"))
  expect_identical(sum(automatic$applied), 2L)
  expect_match(
    automatic$summary[automatic$step == "spike"],
    "at 20 cm^-1", fixed = TRUE
  )
  expect_match(
    automatic$summary[automatic$step == "flatten"],
    "Flattened 2200-2400 cm^-1", fixed = TRUE
  )
  expect_false(grepl(
    "disabled", automatic$summary[automatic$step == "saturation"],
    fixed = TRUE
  ))
  automatic_html <- paste(as.character(
    env$app_automatic_modal_content(automatic)
  ), collapse = "")
  expect_identical(
    lengths(regmatches(
      automatic_html,
      gregexpr("openspecy-quality-finding-automatic", automatic_html,
               fixed = TRUE)
    )),
    4L
  )
  expect_identical(
    lengths(regmatches(
      automatic_html,
      gregexpr("openspecy-automatic-applied", automatic_html, fixed = TRUE)
    )),
    2L
  )

  canonical_state <- saturated
  attr(canonical_state, "app_automatic_correction_state") <- c(
    spike = FALSE, saturation = TRUE
  )
  state_report <- env$app_automatic_report(
    canonical_state,
    enabled = c(spike = TRUE, saturation = FALSE,
                flatten = FALSE, tails = FALSE)
  )
  expect_identical(
    state_report$outcome[state_report$step == "saturation"], "not_needed"
  )
  expect_identical(
    state_report$outcome[state_report$step == "spike"], "disabled"
  )

  colors <- vapply(env$app_heatmap_colorscale, `[[`, character(1), 2L)
  rgb <- grDevices::col2rgb(colors)
  expect_true(all(colMeans(rgb) > 85))
  expect_false(any(tolower(colors) %in% c("#000000", "#440154")))
})

test_that("bundled app renders scalable numeric and class heatmaps", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  no_identification <- env$app_map_color_choices(
    identification_active = FALSE, model_library = FALSE, collapse = FALSE
  )
  expect_identical(
    unname(no_identification), "Signal/Noise"
  )
  expect_false(any(c("Material Class", "Match ID", "Match Value") %in%
                     unname(no_identification)))
  no_available_map <- env$app_map_color_choices(
    identification_active = FALSE, model_library = FALSE, collapse = FALSE,
    availability = c("Signal/Noise" = FALSE)
  )
  expect_length(no_available_map, 0L)
  quantitative_map <- env$app_map_color_choices(
    identification_active = FALSE, model_library = FALSE, collapse = FALSE,
    availability = c("Signal/Noise" = TRUE, custom_ratio = TRUE),
    quantification = c("My custom ratio" = "custom_ratio")
  )
  expect_identical(
    quantitative_map[["My custom ratio"]], "custom_ratio"
  )

  map <- as_OpenSpecy(
    c(1000, 1100),
    data.frame(a = c(1, 2), b = c(2, 3), c = c(3, 4), d = c(4, 5)),
    metadata = data.frame(x = c(0, 1, 0, 1), y = c(0, 0, 1, 1))
  )
  numeric_data <- env$app_ordinary_heatmap_data(
    map$metadata, c(0.2, 0.4, 0.6, 0.8), categorical = FALSE,
    legend_title = "Match Value"
  )
  widget <- expect_silent(env$app_particle_plotly(numeric_data))
  expect_s3_class(widget, "plotly")

  categories <- c("PET", "PE", "PP", "PE")
  palette <- env$app_category_palette(categories)
  colorscale <- env$app_category_colorscale(categories)
  expect_identical(names(palette), sort(unique(categories)))
  expect_identical(
    vapply(colorscale[seq.int(1L, length(colorscale), by = 2L)],
           `[[`, character(1), 2L),
    unname(palette)
  )
  masked_categories <- factor(
    c("PE", NA, "PP"), levels = c("PE", "PET", "PP")
  )
  expect_identical(
    names(env$app_category_palette(masked_categories)),
    levels(masked_categories)
  )

  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")
  expect_match(server_source,
               "match_name_palette <- reactive({", fixed = TRUE)
  expect_match(server_source,
               "app_category_palette(pixel_projection()$material)",
               fixed = TRUE)
  expect_match(server_source, "keep[is.na(keep)] <- FALSE", fixed = TRUE)
  expect_match(
    server_source,
    "correlation_rejected = correlation_rejected",
    fixed = TRUE
  )
  expect_match(server_source, "rejected = rejected", fixed = TRUE)
  expect_match(server_source, "app_material_summary_plotly(", fixed = TRUE)
  expect_match(server_source, "map_color_choices <- reactive({", fixed = TRUE)
  expect_match(server_source, "resolved_map_color <- reactive({", fixed = TRUE)
  expect_match(server_source,
               'identical(selection, "Thresholded Particles")',
               fixed = TRUE)
  expect_false(grepl("app_draw_server_heatmap(", server_source, fixed = TRUE))
  expect_match(
    server_source, "heatmap_state <- reactive({", fixed = TRUE
  )
  expect_match(
    server_source, "app_particle_plotly(heatmap_data, source = \"heat_plot\"", fixed = TRUE
  )
  expect_match(server_source, 'plotly::event_data("plotly_brushed"',
               fixed = TRUE)
  expect_match(server_source, 'modeBarButtonsToAdd = list("select2d")',
               fixed = TRUE)
  expect_false(grepl('modeBarButtonsToAdd = list("drawrect")', server_source,
                     fixed = TRUE))
})

test_that("bundled app applies spike correction through the registered API", {
  app_path <- run_app(test_mode = TRUE)
  namespace_path <- normalizePath(
    file.path(app_path, "..", "..", "NAMESPACE"),
    winslash = "/", mustWork = FALSE
  )
  registered <- file.exists(namespace_path) && any(grepl(
    "^S3method\\(correct_spike,OpenSpecy\\)$",
    readLines(namespace_path, warn = FALSE)
  ))
  skip_if(!registered,
          "correct_spike.OpenSpecy is registered when documentation is regenerated")
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  axis <- seq_len(121)
  baseline <- rep(5, length(axis))
  values <- baseline
  values[61] <- values[61] + 40
  spiked <- as_OpenSpecy(axis, data.frame(sample = values))
  corrected <- env$app_apply_spectral_corrections(
    spiked,
    spike_args = list(interpolation_points = 5L),
    saturation = NULL
  )
  expect_true(attr(corrected, "automatic_spike")$applied)
  expect_equal(
    unname(corrected$spectra[59:63, 1]), baseline[59:63]
  )
  expect_identical(attr(corrected, "automatic_spike")$method,
                   "mad_prominence_width")
})

test_that("bundled app material summaries report uncertainty in Plotly", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))
  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  setwd(app_path)
  on.exit(setwd(old_wd), add = TRUE)
  sys.source(file.path(app_path, "global.R"), envir = env)

  object <- as_OpenSpecy(
    seq_len(3), matrix(seq_len(9), nrow = 3),
    metadata = data.frame(
      material_class = c("PE", "PE", "PET"), area = c(1, 4, 9)
    )
  )
  summary <- env$app_particle_summary_table(object)
  expect_contains(
    names(summary),
    c("particle_count", "total_particle_count", "percentage",
      "confidence_level", "percentage_uncertainty",
      "percentage_ci_lower", "percentage_ci_upper",
      "total_concentration_rsd")
  )
  expect_equal(sum(summary$percentage), 100)
  expect_true(all(summary$total_particle_count == 3L))
  expect_equal(summary$total_concentration_rsd, rep(3^(-1 / 2), 2))

  material_data <- env$app_material_summary_data(c("PE", "PE", "PET"))
  expect_identical(tail(material_data$material_class, 1L), "All Materials")
  expect_equal(tail(material_data$count, 1L), 3)
  expect_equal(tail(material_data$count_uncertainty, 1L), sqrt(3))
  class_rows <- material_data$material_class != "All Materials"
  expect_equal(
    material_data$concentration_rsd[class_rows],
    material_data$count[class_rows]^(-1 / 2)
  )
  expect_true(all(is.na(material_data$total_concentration_rsd[class_rows])))
  expect_true(is.na(tail(material_data$concentration_rsd, 1L)))
  expect_equal(tail(material_data$total_concentration_rsd, 1L), 3^(-1 / 2))
  material_widget <- env$app_material_summary_plotly(c("PE", "PE", "PET"))
  material_build <- plotly::plotly_build(material_widget)
  expect_s3_class(material_widget, "plotly")
  material_hover <- material_build$x$data[[1]]$text
  all_hover <- material_hover[grepl("Material: All Materials", material_hover,
                                    fixed = TRUE)]
  class_hover <- material_hover[!grepl("Material: All Materials",
                                       material_hover, fixed = TRUE)]
  expect_length(all_hover, 1L)
  expect_true(all(grepl("Concentration RSD:", class_hover, fixed = TRUE)))
  expect_false(any(grepl("Total concentration RSD:", class_hover,
                         fixed = TRUE)))
  expect_match(all_hover, "Total concentration RSD:", fixed = TRUE)
  expect_false(any(grepl("Half-width:", material_hover, fixed = TRUE)))
  expect_false(any(grepl("Uncertainty shown:", material_hover, fixed = TRUE)))
  expect_true(all(material_build$x$data[[1]]$textposition == "none"))
  expect_equal(as.numeric(material_build$x$data[[1]]$error_x$array),
               material_data$count_uncertainty)

  size_widget <- env$app_particle_size_plotly(object)
  size_build <- plotly::plotly_build(size_widget)
  expect_s3_class(size_widget, "plotly")
  expect_null(size_widget$width)
  expect_true(all(
    as.character(size_build$x$data[[1]]$hovertemplate) ==
      "Count: %{y}<extra></extra>"
  ))
  expect_null(size_build$x$data[[1]]$customdata)
  expect_equal(sum(size_build$x$data[[1]]$y), 3)
  size_data <- env$app_particle_size_data(object)
  expect_equal(
    as.numeric(size_build$x$data[[1]]$width),
    as.numeric(size_data$bin_max - size_data$bin_min)
  )

  one_particle <- as_OpenSpecy(
    seq_len(3), matrix(seq_len(3), nrow = 3),
    metadata = data.frame(material_class = "PE", area = 25)
  )
  one_data <- env$app_particle_size_data(one_particle)
  expect_equal(one_data$bin_mid, 5)
  expect_equal(one_data$count, 1L)
  expect_gt(one_data$bin_max - one_data$bin_min, 0)
  one_widget <- env$app_particle_size_plotly(one_particle)
  expect_null(one_widget$width)
  one_build <- plotly::plotly_build(one_widget)
  expect_equal(as.numeric(one_build$x$data[[1]]$x), 5)
  expect_equal(as.numeric(one_build$x$data[[1]]$y), 1)
  expect_equal(
    as.numeric(one_build$x$data[[1]]$width),
    as.numeric(one_data$bin_max - one_data$bin_min)
  )
  expect_true(diff(one_build$x$layout$xaxis$range) > 0)
})

test_that("bundled app quantifies the displayed processed spectra", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  wavenumber <- seq(900, 3400, by = 10)
  spectra <- cbind(
    first = 1 + wavenumber / max(wavenumber),
    second = 2 + wavenumber / max(wavenumber)
  )
  processed <- as_OpenSpecy(wavenumber, as.data.frame(spectra))
  processed$spectra <- processed$spectra^2
  expect_identical(
    env$app_quantification_source_value,
    "displayed_processed_spectra"
  )

  definitions <- env$app_empty_ratio_definitions()
  expect_identical(
    names(definitions),
    c(
      "id", "name", "column", "type", "numerator_min", "numerator_max",
      "denominator_min", "denominator_max"
    )
  )
  expect_identical(nrow(definitions), 0L)

  area_defaults <- env$app_quantification_defaults(wavenumber, "area")
  expect_equal(area_defaults$min, 900)
  expect_equal(area_defaults$max, 3400)
  expect_equal(area_defaults$step, 1)
  expect_equal(area_defaults$numerator, c(1650, 1850))
  expect_equal(area_defaults$denominator, c(1420, 1500))
  expect_true(all(vapply(area_defaults, function(value) {
    is.numeric(value)
  }, logical(1))))

  peak_defaults <- env$app_quantification_defaults(wavenumber, "peak")
  expect_equal(peak_defaults$numerator, 1710)
  expect_equal(peak_defaults$denominator, 1460)
  expect_true(all(vapply(peak_defaults, function(value) {
    is.numeric(value)
  }, logical(1))))

  fractional_defaults <- env$app_quantification_defaults(
    seq(900.25, 3400.25, by = 10), "area"
  )
  expect_equal(fractional_defaults$min, 900.25)
  expect_equal(fractional_defaults$max, 3400.25)
  expect_equal(fractional_defaults$step, 1)
  expect_true(all(vapply(fractional_defaults, function(value) {
    is.numeric(value)
  }, logical(1))))

  definitions <- env$app_add_ratio_definition(
    definitions,
    name = "Custom Carbonyl",
    type = "area",
    numerator = c(1650, 1850),
    denominator = c(1420, 1500),
    axis = wavenumber
  )
  definitions <- env$app_add_ratio_definition(
    definitions,
    name = "Point Check",
    type = "peak",
    numerator = 1710,
    denominator = 1460,
    axis = wavenumber
  )
  expect_identical(
    definitions$column,
    c("area_ratio_custom_carbonyl", "peak_ratio_point_check")
  )
  preupload_ratio <- env$app_add_ratio_definition(
    env$app_empty_ratio_definitions(), name = "Before upload", type = "area",
    numerator = c(1650, 1850), denominator = c(1420, 1500)
  )
  expect_identical(preupload_ratio$column, "area_ratio_before_upload")

  measurements <- env$app_empty_measurement_definitions()
  expect_identical(
    names(measurements),
    c("id", "name", "column", "type", "minimum", "maximum")
  )
  measurements <- env$app_add_measurement_definition(
    measurements,
    name = "Carbonyl Area",
    type = "area",
    values = c(1650, 1850),
    axis = wavenumber
  )
  measurements <- env$app_add_measurement_definition(
    measurements,
    name = "Typed Point",
    type = "point",
    values = 1715,
    axis = wavenumber
  )
  expect_identical(
    measurements$column,
    c("area_under_band_carbonyl_area", "point_intensity_typed_point")
  )
  expect_identical(measurements$type, c("area", "point"))
  preupload_measurement <- env$app_add_measurement_definition(
    env$app_empty_measurement_definitions(), name = "Before upload",
    type = "point", values = 1715
  )
  expect_identical(preupload_measurement$column,
                   "point_intensity_before_upload")

  expected_area <- area_under_band(
    processed, min = 1650, max = 1850
  ) / area_under_band(
    processed, min = 1420, max = 1500
  )
  expect_equal(
    env$app_area_ratio(
      processed, numerator = c(1650, 1850),
      denominator = c(1420, 1500)
    ),
    expected_area
  )
  expected_peak <- peak_ratio(
    processed, numerator = 1710, denominator = 1460
  )
  expected_measurement_area <- area_under_band(
    processed, min = 1650, max = 1850
  )
  expect_warning(
    uncovered_area <- env$app_area_measurement(
      processed, bounds = c(1650, max(processed$wavenumber) + 1)
    ),
    "does not fully cover"
  )
  expect_true(all(is.na(uncovered_area)))
  expected_point <- point_intensity(
    processed, wavenumber = 1715, method = "nearest"
  )

  quantified <- env$app_attach_quantification(
    processed, definitions, measurements
  )

  expect_s3_class(quantified, "OpenSpecy")
  expect_identical(quantified$spectra, processed$spectra)
  expect_false("quantification_source" %in% names(processed$metadata))
  expect_false("quantification_treatment" %in% names(quantified$metadata))
  expect_identical(
    quantified$metadata$quantification_source,
    rep("displayed_processed_spectra", ncol(processed$spectra))
  )
  expect_true(all(grepl(
    paste0(
      "Ratios: Custom Carbonyl (area: 1650-1850 / 1420-1500 cm^-1); ",
      "Point Check (peak: 1710 / 1460 cm^-1)"
    ),
    quantified$metadata$quantification_definitions,
    fixed = TRUE
  )))
  expect_true(all(grepl(
    paste0(
      "Measurements: Carbonyl Area (area: 1650-1850 cm^-1); ",
      "Typed Point (intensity: 1715 cm^-1)"
    ),
    quantified$metadata$quantification_definitions,
    fixed = TRUE
  )))
  expect_equal(
    quantified$metadata$area_ratio_custom_carbonyl,
    as.numeric(expected_area)
  )
  expect_equal(
    quantified$metadata$peak_ratio_point_check,
    as.numeric(expected_peak)
  )
  expect_equal(
    quantified$metadata$area_under_band_carbonyl_area,
    as.numeric(expected_measurement_area)
  )
  expect_equal(
    quantified$metadata$point_intensity_typed_point,
    as.numeric(expected_point)
  )
  expect_identical(
    attr(quantified, "openspecy_quantification_labels"),
    c(
      area_ratio_custom_carbonyl = "Custom Carbonyl",
      peak_ratio_point_check = "Point Check",
      area_under_band_carbonyl_area = "Carbonyl Area",
      point_intensity_typed_point = "Typed Point"
    )
  )
  expect_true(all(env$app_ratio_metadata_columns(
    definitions, measurements
  ) %in% names(quantified$metadata)))
  expect_identical(
    env$app_attach_quantification(
      processed, env$app_empty_ratio_definitions(),
      env$app_empty_measurement_definitions()
    ),
    processed
  )

  expect_error(
    env$app_add_ratio_definition(
      definitions,
      name = "Custom Carbonyl",
      type = "area",
      numerator = c(1650, 1850),
      denominator = c(1420, 1500),
      axis = wavenumber
    ),
    "same quantification name"
  )
  expect_error(
    env$app_add_measurement_definition(
      measurements, name = " custom carbonyl ", type = "point",
      values = 1715, axis = wavenumber,
      other_names = definitions$name
    ),
    "same quantification name"
  )
  conflicting_measurements <- measurements
  conflicting_measurements$name[[1L]] <- "CUSTOM CARBONYL"
  expect_error(
    env$app_validate_quantification_names(definitions, conflicting_measurements),
    "unique across all"
  )
  expect_error(
    env$app_add_ratio_definition(
      definitions,
      name = "Outside",
      type = "area",
      numerator = c(800, 850),
      denominator = c(1420, 1500),
      axis = wavenumber
    ),
    "within the displayed processed wavenumber range"
  )
  expect_warning(
    outside <- env$app_area_ratio(
      processed, numerator = c(800, 850),
      denominator = c(1420, 1500)
    ),
    "does not fully cover"
  )
  expect_true(all(is.na(outside)))
  expect_named(outside, colnames(processed$spectra))
})

test_that("bundled informational disclosures all contain detail content", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), "Missing Shiny app packages")

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)
  ui <- source(file.path(app_path, "ui.R"), local = env)$value
  html <- paste(htmltools::renderTags(ui)$html, collapse = "\n")
  blocks <- regmatches(
    html,
    gregexpr(
      '(?s)<details class="openspecy-info-details">.*?</details>',
      html, perl = TRUE
    )
  )[[1]]

  expect_gte(length(blocks), 15L)
  expect_true(all(grepl("openspecy-info-details-body", blocks,
                        fixed = TRUE)))
  expect_true(all(nchar(trimws(gsub("<[^>]+>", " ", blocks))) > 30L))
})

test_that("bundled app accepts only improving post-processing corrections", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  wavenumber <- seq(1000, 3000, by = 10)
  spectra <- matrix(
    0.1,
    nrow = length(wavenumber), ncol = 3,
    dimnames = list(NULL, c("co2", "tail", "clean"))
  )
  spectra[wavenumber == 1600, ] <- 0.35
  spectra[wavenumber > 2200 & wavenumber < 2400, "co2"] <- 1
  spectra[seq_len(5), "tail"] <- 1
  batch <- as_OpenSpecy(wavenumber, as.data.frame(spectra))
  batch$metadata$group <- c("a", "b", "c")
  attr(batch, "source_tag") <- "post-processing fixture"

  real_flatten <- OpenSpecy::flatten_range
  real_restrict <- OpenSpecy::restrict_range

  clean <- filter_spec(batch, logic = "clean")
  flatten_calls <- restrict_calls <- 0L
  env$flatten_range <- function(...) {
    flatten_calls <<- flatten_calls + 1L
    stop("clean CO2 spectra must not be corrected")
  }
  env$restrict_range <- function(...) {
    restrict_calls <<- restrict_calls + 1L
    stop("clean spectral tails must not be corrected")
  }
  clean_result <- env$app_apply_range_automation(clean)
  expect_identical(clean_result$data, clean)
  expect_identical(c(flatten_calls, restrict_calls), c(0L, 0L))
  expect_identical(clean_result$diagnostics$reason,
                   c("no_failures", "no_failures"))
  expect_false(any(clean_result$diagnostics$attempted))

  co2_only <- filter_spec(batch, logic = "co2")
  env$flatten_range <- function(x, ...) {
    flatten_calls <<- flatten_calls + 1L
    attr(x, "candidate_only") <- TRUE
    x
  }
  rejected <- env$app_apply_range_automation(
    co2_only, flatten = TRUE, restrict = FALSE
  )
  expect_identical(rejected$data, co2_only)
  expect_identical(rejected$diagnostics$reason,
                   c("not_improved", "disabled"))
  expect_true(rejected$diagnostics$attempted[[1]])
  expect_false(rejected$diagnostics$accepted[[1]])
  expect_identical(rejected$diagnostics$before_passes[[1]], 0L)
  expect_identical(rejected$diagnostics$after_passes[[1]], 0L)

  env$flatten_range <- real_flatten
  flattened <- env$app_apply_range_automation(
    batch, flatten = TRUE, restrict = FALSE
  )
  expect_true(flattened$diagnostics$accepted[[1]])
  expect_identical(flattened$diagnostics$before_passes[[1]], 2L)
  expect_identical(flattened$diagnostics$after_passes[[1]], 3L)
  expect_equal(
    unlist(flattened$diagnostics[1, c(
      "applied_range_min", "applied_range_max"
    )], use.names = FALSE),
    c(2200, 2420)
  )

  restrict_received_flattened <- FALSE
  env$restrict_range <- function(x, ...) {
    restrict_received_flattened <<-
      !is.null(attr(x, "automatic_flatten"))
    x
  }
  staged <- env$app_apply_range_automation(batch)
  expect_true(restrict_received_flattened)
  expect_identical(staged$data, flattened$data)
  expect_identical(staged$diagnostics$reason,
                   c("improved", "not_improved"))

  env$restrict_range <- real_restrict
  corrected <- env$app_apply_range_automation(batch)
  expect_identical(corrected$diagnostics$reason,
                   c("improved", "improved"))
  expect_true(all(corrected$diagnostics$accepted))
  expect_identical(corrected$diagnostics$before_passes, c(2L, 2L))
  expect_identical(corrected$diagnostics$after_passes, c(3L, 3L))
  expect_equal(ncol(corrected$data$spectra), ncol(batch$spectra))
  expect_identical(colnames(corrected$data$spectra),
                   colnames(batch$spectra))
  expect_identical(corrected$data$metadata, batch$metadata)
  expect_identical(attr(corrected$data, "source_tag"),
                   attr(batch, "source_tag"))
  expect_false(is.null(attr(corrected$data, "automatic_flatten")))
  expect_false(is.null(attr(corrected$data, "automatic_tail")))
  tail_detail <- attr(corrected$data, "automatic_tail")
  expect_equal(
    unlist(corrected$diagnostics[2, c(
      "original_range_min", "original_range_max"
    )], use.names = FALSE),
    tail_detail$original_range
  )
  expect_equal(
    unlist(corrected$diagnostics[2, c(
      "applied_range_min", "applied_range_max"
    )], use.names = FALSE),
    tail_detail$corrected_range
  )
  expect_equal(nrow(assess_spec(
    corrected$data, checks = c("co2_region", "high_tail")
  )), 0L)
})

test_that("bundled Test Map exercises both post-processing corrections", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  test_map <- suppressWarnings(
    read_any(read_extdata("CA_tiny_map.zip")) |>
      c_spec(range = "common", res = 6) |>
      manage_na(ig = c(NA, 0), type = "remove")
  )
  processed <- process_spec(
    test_map,
    active = TRUE,
    adj_intens = FALSE,
    conform_spec = TRUE,
    conform_spec_args = list(range = NULL, res = 6, type = "interp"),
    restrict_range = FALSE,
    flatten_range = FALSE,
    subtr_baseline = FALSE,
    smooth_intens = TRUE,
    smooth_intens_args = list(
      polynomial = 3,
      window = calc_window_points(seq(100, 4000, by = 6), 90),
      derivative = 1,
      abs = TRUE
    ),
    make_rel = TRUE
  )

  result <- env$app_apply_range_automation(processed)
  expect_identical(result$diagnostics$step,
                   c("flatten_range", "restrict_range"))
  expect_true(all(result$diagnostics$attempted))
  expect_true(all(result$diagnostics$accepted))
  expect_true(all(result$diagnostics$after_passes >
                    result$diagnostics$before_passes))
  expect_identical(colnames(result$data$spectra),
                   colnames(processed$spectra))
  expect_identical(result$data$metadata, processed$metadata)
  expect_equal(nrow(assess_spec(
    result$data, checks = c("co2_region", "high_tail")
  )), 0L)
})

test_that("bundled Test Map metadata renders and keeps spectrum alignment", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  test_map <- suppressWarnings(read_any(read_extdata("CA_tiny_map.zip")))
  expect_identical(ncol(test_map$spectra), 208L)
  expect_identical(nrow(test_map$metadata), 208L)
  spectrum_ids <- colnames(test_map$spectra)
  signal_to_noise <- seq_along(spectrum_ids)
  original_metadata <- data.table::copy(test_map$metadata)

  cache <- env$app_uploaded_metadata_cache(test_map, signal_to_noise)
  expect_identical(test_map$metadata, original_metadata)
  expect_identical(cache$.openspecy_index, seq_len(208L))
  expect_identical(cache$signal_to_noise, signal_to_noise)

  table <- env$app_uploaded_metadata_table(
    cache, selected = 37L, simple = FALSE
  )
  expect_s3_class(table, "datatables")
  expect_identical(nrow(table$x$data), 208L)
  expect_identical(table$x$filter, "top")
  expect_identical(table$x$options$pageLength, 5)
  expect_match(table$x$options$sDom, "ip", fixed = TRUE)
  expect_identical(attr(table$x$options, "escapeIdx"), "true")
  expect_identical(table$x$selection$selected, 37L)
  expect_identical(
    table$x$data$signal_to_noise,
    signif(as.numeric(signal_to_noise), 3)
  )
  simple_table <- env$app_uploaded_metadata_table(
    cache, selected = 37L, simple = TRUE
  )
  expect_identical(names(simple_table$x$data), c(
    "Signal to Noise", "File Name", "Column ID", "X", "Y"
  ))

  reordered <- test_map
  reordered$metadata <- data.table::copy(test_map$metadata[208:1])
  reordered_before <- data.table::copy(reordered$metadata)
  reordered_cache <- env$app_uploaded_metadata_cache(
    reordered, signal_to_noise
  )
  selected_row <- 37L
  expected_spectrum <- match(
    reordered$metadata$col_id[[selected_row]], spectrum_ids
  )
  expect_identical(
    env$app_uploaded_metadata_spectrum(reordered_cache, selected_row),
    as.integer(expected_spectrum)
  )
  expect_identical(
    env$app_uploaded_metadata_row(reordered_cache, expected_spectrum),
    selected_row
  )

  selected_match <- data.table::data.table(
    object_id = spectrum_ids[[137L]],
    material_class = "test material",
    spectrum_identity = "test reference",
    match_val = 0.91
  )
  selected <- env$app_selected_metadata(
    reordered, selected_match, signal_to_noise
  )
  expect_identical(reordered$metadata, reordered_before)
  expect_identical(selected$col_id, spectrum_ids[[137L]])
  expect_identical(selected$signal_to_noise, signif(137, 3))
  expect_identical(
    selected$x,
    test_map$metadata[col_id == spectrum_ids[[137L]], x]
  )
  selected_without_match <- env$app_selected_metadata(
    reordered,
    selected_match[, .(object_id, material_class, spectrum_identity)],
    signal_to_noise
  )
  expect_false("match_val" %in% names(selected_without_match))
  expect_identical(selected_without_match$col_id, spectrum_ids[[137L]])
  reordered_with_class <- reordered
  reordered_with_class$metadata[, material_class := "uploaded class"]
  selected_without_identification <- env$app_selected_metadata(
    reordered_with_class,
    data.table::data.table(object_id = spectrum_ids[[137L]]),
    signal_to_noise
  )
  expect_identical(selected_without_identification$col_id, spectrum_ids[[137L]])
  expect_identical(
    selected_without_identification$material_class,
    "uploaded class"
  )

  server_source <- paste(
    readLines(file.path(app_path, "server.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_match(
    server_source,
    'outputOptions(output, "sidebar_metadata", suspendWhenHidden = FALSE)',
    fixed = TRUE
  )
  sidebar_start <- regexpr(
    "output$sidebar_metadata <- DT::renderDT({", server_source, fixed = TRUE
  )
  sidebar_end <- regexpr(
    'outputOptions(output, "sidebar_metadata"', server_source, fixed = TRUE
  )
  sidebar_source <- substr(server_source, sidebar_start, sidebar_end)
  expect_match(sidebar_source, "}, server = TRUE)", fixed = TRUE)
  expect_false(grepl("setkey(dataR_metadata", server_source, fixed = TRUE))
})

test_that("app_top_matches_table populates AI mode instead of erroring", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  # Real-library mode: matches_to_single() is already scoped to the selected
  # spectrum's ranked candidates -- selected_index is unused, every listed
  # column is present, and the literal select() must still work unchanged.
  library_rows <- data.table::data.table(
    match_val = c(0.95, 0.80), material_class = c("PET", "PE"),
    spectrum_identity = c("polyethylene terephthalate", "polyethylene"),
    organization = c("Lab A", "Lab A"), sample_name = c("ref_1", "ref_2")
  )
  library_result <- env$app_top_matches_table(
    library_rows, FALSE, 1L, simple = FALSE
  )
  expect_identical(nrow(library_result), 2L)
  expect_identical(
    names(library_result),
    c("match_val", "material_class", "spectrum_identity", "Library Name",
      "sample_name")
  )
  simple_library <- env$app_top_matches_table(library_rows, FALSE, 1L)
  expect_identical(names(simple_library), c(
    "Correlation", "Material Class", "Spectrum Identity", "Library Name"
  ))

  # AI mode: matches_to_single() has one prediction row per spectrum in the
  # whole dataset (only match_val/material_class/object_id), indexed by
  # selected_unit_index() -- this must return the one selected row instead
  # of the empty table the unfixed req(!grepl("^model$", ...)) guard used to
  # produce, and must not error on the missing library-metadata columns.
  model_rows <- data.table::data.table(
    object_id = c("spec_1", "spec_2", "spec_3"),
    material_class = c("PET", "PVC", "PE"),
    match_val = c(0.7, 0.4, 0.9)
  )
  model_result <- env$app_top_matches_table(
    model_rows, TRUE, 2L, simple = FALSE
  )
  expect_identical(nrow(model_result), 1L)
  expect_identical(names(model_result), c("match_val", "material_class"))
  expect_identical(model_result$material_class, "PVC")
  expect_identical(model_result$match_val, 0.4)
  simple_model <- env$app_top_matches_table(model_rows, TRUE, 2L)
  expect_identical(names(simple_model), c("Probability", "Material Class"))

  ranked_model_rows <- data.table::data.table(
    spectrum_index = c(1L, 1L, 2L, 2L),
    prediction_rank = c(1L, 2L, 1L, 2L),
    material_class = c("PET", "PE", "PVC", "PP"),
    match_val = c(0.7, 0.2, 0.6, 0.3)
  )
  ranked_result <- env$app_top_matches_table(
    ranked_model_rows, TRUE, 2L, simple = FALSE
  )
  expect_identical(ranked_result$prediction_rank, c(1L, 2L))
  expect_identical(ranked_result$material_class, c("PVC", "PP"))
  expect_identical(ranked_result$match_val, c(0.6, 0.3))

  server_source <- paste(
    readLines(file.path(app_path, "server.R"), warn = FALSE), collapse = "\n"
  )
  expect_match(server_source, "app_top_matches_table(", fixed = TRUE)
  expect_false(grepl(
    'req(!grepl("^model$", input$lib_type))\n      req(!is.na(selected_unit_index()))',
    server_source, fixed = TRUE
  ))

  event_source <- sub(
    '.*output\\$event <- DT::renderDT\\(\\{', "", server_source
  )
  event_source <- sub("\\}\\)\\n\\n.*", "", event_source)
  expect_false(grepl(
    'req(!grepl("^model$", input$lib_type))', event_source, fixed = TRUE
  ))
})

test_that("active-spectrum peak positions rank derivative-zero maxima", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))
  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  setwd(app_path)
  on.exit(setwd(old_wd), add = TRUE)
  sys.source(file.path(app_path, "global.R"), envir = env)

  spectrum <- as_OpenSpecy(
    101:109,
    spectra = matrix(c(0, 2, 2, 2, 0, 1, 3, 1, 0), ncol = 1,
                     dimnames = list(NULL, "active")),
    compute_file_id = FALSE
  )
  peaks <- env$app_peak_positions(spectrum, top_n = 7L)
  expect_identical(peaks$index, c(7L, 3L))
  expect_identical(peaks$rank, 1:2)
  expect_equal(peaks$wavenumber, c(107, 103))
  expect_equal(peaks$intensity, c(3, 2))

  tied <- spectrum
  tied$spectra[, 1L] <- c(0, 2, 0, 0, 2, 0, NA, 4, 0)
  tied_peaks <- env$app_peak_positions(tied, top_n = 1L)
  expect_equal(tied_peaks$wavenumber, 102)
  expect_error(env$app_peak_positions(c_spec(list(spectrum, spectrum))),
               "exactly one")
  expect_error(env$app_peak_positions(spectrum, 21L), "1 through 20")

  ui_source <- paste(readLines(file.path(app_path, "ui.R"), warn = FALSE),
                     collapse = "\n")
  server_source <- paste(
    readLines(file.path(app_path, "server.R"), warn = FALSE), collapse = "\n"
  )
  expect_match(ui_source, '"show_peak_positions", "Show Peak Positions"',
               fixed = TRUE)
  expect_match(ui_source, '"peak_count", "Number of top peaks", min = 1, max = 20',
               fixed = TRUE)
  expect_lt(
    regexpr("advanced_controls <-", ui_source, fixed = TRUE)[[1L]],
    regexpr('"show_peak_positions", "Show Peak Positions"', ui_source,
            fixed = TRUE)[[1L]]
  )
  expect_false(grepl('mode = "markers+text"', server_source, fixed = TRUE))
  expect_match(server_source,
               'if(!isTRUE(input$show_peak_positions)) return(NULL)',
               fixed = TRUE)
  expect_match(server_source,
               '"openspecy_selection_status"), "retained"', fixed = TRUE)
})

test_that("app_quality_checks covers every assess_spec() check with a real success description", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  # assess_spec()'s own full check vocabulary (R/assess_spec.R's
  # valid_checks). low_snr is deliberately excluded from app_quality_checks
  # -- it's redundant with the app's existing separate "SNR Threshold"
  # finding (app_threshold_quality_report(), tied to input$MinSNR) -- but
  # every other check should be assessed for the viewed spectrum regardless
  # of whether its matching correction toggle is on.
  all_checks <- c(
    "high_tail", "silent_region", "co2_region", "missing_values",
    "flat_spectrum", "negative_intensity", "low_snr", "spike", "saturation"
  )
  expect_identical(
    sort(env$app_quality_checks), sort(setdiff(all_checks, "low_snr"))
  )
  expect_false("low_snr" %in% env$app_quality_checks)

  # Every check assess_spec() supports needs a real, specific success
  # description -- not the generic "The X check passed." fallback, which
  # reads as a placeholder rather than an actual finding -- regardless of
  # whether app_quality_checks currently requests it, so this stays
  # complete if the configured set changes again later.
  for(check in all_checks) {
    row <- data.frame(
      check = check, description = paste0("The ", check, " check passed."),
      metric = "some_metric", value = 1, threshold = 2,
      region_min = 1800, region_max = 2000, stringsAsFactors = FALSE
    )
    description <- env$app_quality_success_description(row)
    expect_false(
      grepl("check passed", description, fixed = TRUE),
      info = paste("check:", check)
    )
    expect_gt(nchar(description), 20L)
  }
})

test_that("app treats assessment regions outside a restricted axis as successes", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  report <- data.frame(
    status = c("error", "error"),
    test_id = c("spectrum:1:a:silent_region", "spectrum:1:a:co2_region"),
    check = c("silent_region", "co2_region"),
    issue = c("Check unavailable", "Check unavailable"),
    description = c("unavailable", "unavailable"),
    likely_cause = c("no coverage", "no coverage"),
    potential_fix = c("change range", "change range"),
    finding_count = c(1L, 1L), stringsAsFactors = FALSE
  )
  marked <- env$app_mark_absent_quality_regions(
    report, 800:2000,
    list(silent_region = c(2420, 2550), co2_region = c(2200, 2420))
  )
  expect_true(all(marked$status == "pass"))
  expect_true(all(marked$issue == "Region not in spectrum"))
  expect_true(all(marked$finding_count == 0L))
  expect_true(all(grepl("outside the restricted spectrum", marked$description,
                        fixed = TRUE)))
  expect_true(all(env$app_quality_ui_report(marked)$status == "success"))

  covered <- env$app_mark_absent_quality_regions(
    report, c(2200, 2300, 2450),
    list(silent_region = c(2420, 2550), co2_region = c(2200, 2420))
  )
  expect_identical(covered, report)
})

test_that("app spectrum-type router supports complete and specific artifacts", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  make_reference <- function(type, axis) {
    id <- paste0(type, "_reference")
    as_OpenSpecy(
      axis,
      spectra = stats::setNames(data.frame(seq_along(axis)), id),
      metadata = data.table::data.table(
        col_id = id, sample_name = id, spectrum_type = type,
        organization = "test"
      )
    )
  }
  typed <- list(
    ftir = make_reference("ftir", seq(800, 824, by = 6)),
    raman = make_reference("raman", seq(200, 224, by = 6)),
    nir = make_reference("nir", seq(4000, 4024, by = 6))
  )
  expect_identical(
    env$app_select_library_spectrum_type(typed, "raman"), typed$raman
  )
  complete <- env$app_select_library_spectrum_type(typed, "all")
  expect_true(is_OpenSpecy(complete))
  expect_identical(ncol(complete$spectra), 3L)
  expect_true(anyNA(complete$spectra))
  expect_identical(
    attr(complete, "openspecy_spectrum_types"), c("ftir", "raman", "nir")
  )

  legacy_model <- list(model = structure(list(), class = "legacy"),
                       dimension_conversion = data.table::data.table())
  expect_identical(
    env$app_select_library_spectrum_type(legacy_model, "all"), legacy_model
  )
  typed_models <- list(
    ftir = legacy_model, raman = legacy_model, nir = legacy_model
  )
  expect_s3_class(
    env$app_select_library_spectrum_type(typed_models, "all"),
    "openspecy_typed_models"
  )

  model_for <- function(type, axis, score) {
    list(
      fill = make_reference(type, axis), score = score,
      model = structure(list(), class = "test_model"),
      dimension_conversion = data.table::data.table()
    )
  }
  models <- env$app_select_library_spectrum_type(list(
    ftir = model_for("ftir", seq(800, 824, by = 6), 0.6),
    raman = model_for("raman", seq(800, 824, by = 6), 0.8),
    nir = model_for("nir", seq(4000, 4024, by = 6), 0.99)
  ), "all")
  observed_top_n <- integer()
  env$match_spec <- function(x, library, ...) {
    observed_top_n <<- c(observed_top_n, list(...)$top_n)
    data.table::data.table(
      x = seq_len(ncol(x$spectra)), y = 1L,
      value = library$score, name = paste0("class_", library$score)
    )
  }
  prediction <- env$app_classify_model_library(typed$ftir, models)
  expect_identical(prediction$spectrum_type, c("raman", "ftir"))
  expect_identical(prediction$value, c(0.8, 0.6))
  expect_identical(prediction$rank, c(1L, 2L))
  expect_true(all(observed_top_n == 5L))

  observed_top_n <- integer()
  top_one <- env$app_classify_model_library(typed$ftir, models, top_n = 1L)
  expect_identical(top_one$spectrum_type, "raman")
  expect_identical(top_one$rank, 1L)
  expect_true(all(observed_top_n == 1L))
})

test_that("bundled app orders downloads from the current analysis state", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  expect_identical(env$app_download_choices(FALSE, TRUE),
                   c("Test Data", "Test Map", "User Metadata"))
  expect_identical(env$app_download_choices(TRUE, FALSE),
                   c("Processed Spectra", "Test Data", "Test Map",
                     "User Metadata"))
  expect_identical(env$app_download_choices(TRUE, TRUE),
                   c("Top Matches", "Processed Spectra", "Test Data", "Test Map",
                     "User Metadata"))
  expect_identical(env$app_download_choices(TRUE, TRUE, collapse = TRUE),
                   c("Top Matches", "Processed Spectra", "Thresholded Particles",
                     "Test Data", "Test Map", "User Metadata"))
  expect_identical(
    env$app_download_choices(TRUE, TRUE, collapse = TRUE, compact = TRUE),
    c("Top Matches", "Processed Spectra", "Compact Map (RDS)",
      "Thresholded Particles", "Test Data", "Test Map", "User Metadata")
  )
  expect_identical(
    env$app_download_choices(TRUE, TRUE, specypro = TRUE),
    c("Top Matches", "SpecyPro Export", "Processed Spectra", "Test Data",
      "Test Map", "User Metadata")
  )

  expected_labels <- c(
    "Test Data" = "Download Test Data",
    "Test Map" = "Download Test Map",
    "Processed Spectra" = "Download Processed Spectra",
    "Compact Map (RDS)" = "Download Compact Map (RDS)",
    "Top Matches" = "Download Top Matches",
    "SpecyPro Export" = "Download SpecyPro Export",
    "Thresholded Particles" = "Download Thresholded Particles",
    "User Metadata" = "Download User Metadata"
  )
  expect_identical(
    vapply(names(expected_labels), env$app_download_label, character(1)),
    expected_labels
  )
  expect_identical(env$app_download_label(NULL), "Download selected")
  expect_identical(env$app_download_label("unsupported"), "Download selected")
})

test_that("bundled app builds bounded SpecyPro v1 exports", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  expect_identical(
    env$app_specypro_js_number(2.50860457745273e-5),
    "0.0000250860457745273"
  )
  expect_identical(env$app_specypro_js_number(2.5e-7), "2.5e-7")
  expect_identical(env$app_specypro_js_number(1e20),
                   "100000000000000000000")
  expect_identical(env$app_specypro_js_number(1e21), "1e+21")
  expect_identical(
    env$app_specypro_canonical_json(list(`_x` = 0, a = 1, A = 2)),
    "{\"_x\":0,\"a\":1,\"A\":2}"
  )

  schema <- file.path(
    dirname(app_path), "schema", "specypro-export-v1.schema.json"
  )
  expect_true(file.exists(schema))
  expect_identical(
    digest::digest(schema, algo = "sha256", file = TRUE),
    env$app_specypro_schema_sha256
  )

  axis <- seq(400, 1800, length.out = 64L)
  query <- as_OpenSpecy(
    axis,
    spectra = matrix(
      sin(seq(0, 4 * pi, length.out = length(axis))), ncol = 1L,
      dimnames = list(NULL, "query-1")
    ),
    metadata = data.frame(
      file_name = "raman.csv", col_id = "query-1",
      spectrum_type = "raman", flag = TRUE, missing = NA_character_,
      quant_peak = 0.75, stringsAsFactors = FALSE
    )
  )
  attr(query, "intensity_unit") <- "relative intensity"
  attr(query, "openspecy_selection_status") <- "retained"
  attr(query, "openspecy_quantification_labels") <- c(
    quant_peak = "Peak ratio"
  )
  reference <- as_OpenSpecy(
    axis,
    spectra = matrix(
      cos(seq(0, 4 * pi, length.out = length(axis))), ncol = 1L,
      dimnames = list(NULL, "reference-1")
    ),
    metadata = data.frame(
      sample_name = "reference-1", spectrum_identity = "HDPE",
      material_class = "polyethylene", spectrum_type = "raman",
      stringsAsFactors = FALSE
    )
  )
  attr(reference, "intensity_unit") <- "relative intensity"
  candidate_rows <- data.table::data.table(
    object_id = "query-1", sample_name = "reference-1",
    spectrum_identity = "HDPE", material_class = "polyethylene",
    organization = "Test library", citation = "Test citation",
    license = "CC BY 4.0", spectrum_type = "raman",
    match_val = seq(0.99, 0.88, length.out = 12L)
  )
  settings <- list(
    collapse = FALSE, strategy = "collapse", file_backed_selection = FALSE,
    source_count = 1L, identification_spectrum_type = "raman",
    identification_transformation = "nobaseline", library_type = "medoid",
    model_library = FALSE, top_n = 12L, threshold_active = TRUE,
    min_snr = 10, max_snr = 1000, correlation_active = TRUE, min_cor = 0.7,
    processing = list(
      spike_decision = FALSE, saturation_decision = FALSE,
      intensity_decision = FALSE, conform_decision = FALSE,
      baseline_decision = FALSE, smooth_decision = FALSE,
      make_rel_decision = TRUE, co2_decision = FALSE,
      range_decision = TRUE, range_automate = FALSE,
      MinRange = 400, MaxRange = 1800,
      range_definitions = env$app_empty_range_definitions()
    ),
    committed_settings = list(
      id_spec_type = "raman", id_strategy = "nobaseline",
      make_rel_decision = TRUE
    ),
    run_hash = paste0("run-", strrep("a", 64L))
  )

  payload <- env$app_build_specypro_export_v1(
    query, settings, candidate_rows = candidate_rows, library = reference,
    signal_metrics = list(signalToNoise = 25, ignored = Inf),
    openspecy_version = "test"
  )
  expect_error(env$app_validate_specypro_export_v1(payload), NA)
  expect_identical(payload$schemaVersion, "1.0.0")
  expect_identical(payload$modality, "Raman")
  expect_identical(payload$selection$type, "spectrum")
  expect_identical(payload$processedSpectrum$axisUnit, "raman_shift_cm-1")
  expect_type(payload$processing$corrections, "list")
  expect_type(payload$identification$libraryProvenance, "list")
  expect_false(is.null(names(payload$metadata)))
  expect_length(payload$identification$candidates, 10L)
  expect_named(payload$identification$candidates[[1L]]$reference,
               c("name", "libraryId", "axis", "intensity", "axisUnit",
                 "intensityUnit"))
  expect_identical(payload$source$payloadChecksum,
                   env$app_specypro_checksum(payload))
  expect_false("missing" %in% names(payload$metadata))
  expect_identical(payload$metadata$flag, TRUE)
  expect_identical(payload$processing$quantification$quant_peak$value, 0.75)
  expect_false("ignored" %in% names(payload$processing$signalMetrics))

  path <- tempfile(fileext = ".specypro.json")
  on.exit(unlink(path), add = TRUE)
  expect_error(env$app_write_specypro_export(payload, path), NA)
  expect_gt(file.info(path)$size, 0)
  expect_lte(file.info(path)$size, env$app_specypro_max_bytes())
  restored <- jsonlite::read_json(path, simplifyVector = FALSE)
  expect_identical(restored$source$payloadChecksum,
                   payload$source$payloadChecksum)

  invalid <- query
  invalid$spectra[[1L]] <- NA_real_
  expect_error(
    env$app_build_specypro_export_v1(invalid, settings),
    "aligned finite"
  )
  nir <- query
  nir$metadata$spectrum_type <- "nir"
  expect_error(
    env$app_build_specypro_export_v1(nir, settings),
    "NIR and mixed modalities"
  )
})

test_that("SpecyPro download is owned by committed current Run state", {
  app_path <- run_app(test_mode = TRUE)
  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")
  expect_match(server_source, "specypro_export_ready <- reactive({",
               fixed = TRUE)
  expect_match(
    server_source,
    "isTRUE(analysis_dirty()) || isTRUE(analysis_running()) ||\n       isTRUE(analysis_needs_reset())",
    fixed = TRUE
  )
  expect_match(
    server_source,
    'attr(processed, "openspecy_selection_status", exact = TRUE), "retained"',
    fixed = TRUE
  )
  expect_match(server_source, "committed_settings = committed_settings",
               fixed = TRUE)
  expect_match(server_source, "run_hash = paste0(\"run-\"",
               fixed = TRUE)
  expect_match(server_source, "specypro = specypro_export_ready()",
               fixed = TRUE)
  expect_match(server_source,
               "app_write_specypro_export(build_current_specypro_payload(), file)",
               fixed = TRUE)
  builder <- regmatches(
    server_source,
    regexpr(
      "(?s)build_current_specypro_payload <- function\\(\\) \\{.*?\\n  \\}",
      server_source, perl = TRUE
    )
  )
  expect_length(builder, 1L)
  expect_false(grepl("input$", builder, fixed = TRUE))
  expect_match(builder, "state <- canonical_state()", fixed = TRUE)
  expect_match(builder, "processed <- specypro_processed_selection()",
               fixed = TRUE)
})

test_that("top matches table guards against a rejected pixel selection", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  server_source <- paste(
    readLines(file.path(app_path, "server.R"), warn = FALSE),
    collapse = "\n"
  )

  block <- regmatches(
    server_source,
    regexpr("(?s)top_matches <- reactive\\(\\{.*?\\n  \\}\\)",
            server_source, perl = TRUE)
  )
  expect_length(block, 1L)
  expect_match(block, "req(!is.na(selected_unit_index()))", fixed = TRUE)

  # The guard must run before matches_to_single() is piped into
  # dplyr::select(), so a rejected (NA) selection halts the reactive instead
  # of reaching the select() call with matches_to_single()'s two-column
  # "nothing selected" stub, which is missing "material_class" and crashes.
  guard_pos <- regexpr("req(!is.na(selected_unit_index()))", block,
                        fixed = TRUE)
  select_pos <- regexpr("matches_to_single()", block, fixed = TRUE)
  expect_true(guard_pos < select_pos)
})

test_that("bundled app exports one-row metadata snapshots without restoring them", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  expected_input_ids <- c(
    "spike_decision", "spike_method", "spike_direction",
    "spike_width_threshold", "spike_noise_multiplier",
    "spike_interpolation_window", "spike_residual_threshold",
    "spike_residual_window",
    "saturation_decision", "saturation_mode", "saturation_ceiling",
    "saturation_max_loss", "make_rel_decision", "smooth_decision",
    "smoother", "derivative_order", "smoother_window", "derivative_abs",
    "conform_decision", "conform_selection", "conform_res",
    "intensity_decision", "intensity_corr", "baseline_decision",
    "baseline_method", "baseline", "refit", "baseline_lambda",
    "baseline_hwi", "iterations", "range_decision", "range_automate",
    "range_artifact_ratio", "MinRange", "MaxRange", "co2_decision",
    "co2_automate", "co2_artifact_ratio", "MinFlat", "MaxFlat",
    "identification_active", "id_spec_type", "id_strategy", "lib_type",
    "top_n_input", "top_n_per_organization", "filter_lib", "lib_org",
    "threshold_decision", "signal_basis",
    "MinSNR", "MaxSNR", "signal_selection", "cor_threshold_decision", "MinCor",
    "spatial_decision", "sigma", "xy_grid", "xy_crop_decision",
    "xy_crop_x_min", "xy_crop_x_max", "xy_crop_y_min", "xy_crop_y_max",
    "load_entire_map",
    "identify_batch_size",
    "collapse_decision",
    "collapse_type", "particle_id_strategy", "particle_pca_components",
    "particle_cluster_k", "particle_area_threshold",
    "pixel_size", "pixel_unit", "simple_metadata", "show_peak_positions",
    "peak_count", "visual_overlay", "overlay_transparency",
    "quant_ratio_name", "quant_ratio_type", "quant_numerator_area_min",
    "quant_numerator_area_max", "quant_denominator_area_min",
    "quant_denominator_area_max", "quant_numerator_peak",
    "quant_denominator_peak", "quant_measurement_name",
    "quant_measurement_type",
    "quant_measurement_area_min", "quant_measurement_area_max",
    "quant_measurement_wavenumber"
  )
  expect_identical(env$app_user_metadata_input_ids, expected_input_ids)

  settings <- stats::setNames(as.list(seq_along(expected_input_ids)),
                              expected_input_ids)
  settings$lib_org <- c("polymer", "fiber")
  snapshot <- env$app_user_metadata_snapshot(
    settings = settings,
    definitions = env$app_empty_ratio_definitions(),
    recorded_at = "2026-07-23 12:34:56 -0700",
    app_version = "1.2.3",
    session_id = "session-test"
  )
  provenance <- c(
    "metadata_schema_version", "recorded_at", "app_version", "session_id", "data_uploaded",
    "data_file_name", "data_file_size_bytes", "data_file_type",
    "data_file_last_modified", "data_digest_md5", "data_spectrum_count",
    "data_wavenumber_count", "data_wavenumber_min", "data_wavenumber_max"
  )
  expect_identical(
    names(snapshot),
    c(provenance, expected_input_ids, "range_saved_count",
      "range_saved_definitions", "quant_saved_ratio_count",
      "quant_saved_ratio_definitions", "quant_saved_measurement_count",
      "quant_saved_measurement_definitions")
  )
  expect_true(all(lengths(snapshot) == 1L))
  expect_false(snapshot$data_uploaded)
  expect_true(is.na(snapshot$data_digest_md5))
  expect_identical(snapshot$lib_org, "polymer | fiber")
  expect_equal(nrow(data.table::as.data.table(snapshot)), 1L)

  ui_source <- paste(readLines(file.path(app_path, "ui.R"), warn = FALSE),
                     collapse = "\n")
  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                  warn = FALSE), collapse = "\n")
  expect_match(ui_source, 'fileInput(\n      "settings_csv"', fixed = TRUE)
  expect_match(ui_source, '"settings_preset", "Standard Settings"',
               fixed = TRUE)
  expect_match(server_source, "observeEvent(input$settings_csv", fixed = TRUE)
  expect_match(server_source,
               "observeEvent(list(input$settings_preset, settings_defaults())",
               fixed = TRUE)
  expect_match(
    server_source,
    "session$onFlushed(function() {\n    defaults <- shiny::isolate(",
    fixed = TRUE
  )
})

test_that("bundled app standard settings reset defaults and apply MIPPR", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))
  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  setwd(app_path)
  on.exit(setwd(old_wd), add = TRUE)
  sys.source(file.path(app_path, "global.R"), envir = env)

  defaults <- stats::setNames(
    rep(list("default-marker"), length(env$app_user_metadata_input_ids)),
    env$app_user_metadata_input_ids
  )
  default <- env$app_standard_settings("default", defaults)
  expect_identical(default$settings, defaults)
  expect_equal(nrow(default$ranges), 0L)
  expect_equal(nrow(default$ratios), 0L)
  expect_equal(nrow(default$measurements), 0L)

  preset <- env$app_standard_settings("mippr_in10_mx", defaults)
  mippr <- preset$settings
  expect_identical(mippr$spatial_decision, TRUE)
  expect_identical(mippr$collapse_decision, TRUE)
  expect_identical(mippr$pixel_size, 25)
  expect_identical(mippr$pixel_unit, "um")
  expect_identical(mippr$particle_area_threshold, 2)
  expect_identical(mippr$threshold_decision, TRUE)
  expect_identical(mippr$signal_basis, "raw_smoothed")
  expect_identical(mippr$signal_selection, "sig_times_noise")
  expect_identical(mippr$MinSNR, 0.01)
  expect_identical(mippr$cor_threshold_decision, FALSE)
  expect_identical(mippr$load_entire_map, TRUE)
  expect_identical(mippr$id_spec_type, "ftir")
  expect_identical(mippr$top_n_per_organization, FALSE)
  expect_identical(mippr$co2_decision, TRUE)
  expect_identical(mippr$co2_automate, FALSE)
  expect_identical(mippr$range_decision, TRUE)
  expect_identical(mippr$range_automate, FALSE)
  expect_identical(c(mippr$MinRange, mippr$MaxRange), c(800, 2200))
  expect_equal(preset$ranges$minimum, c(800, 2420))
  expect_equal(preset$ranges$maximum, c(2200, 3200))
  expect_identical(mippr$spike_method, "default-marker")
})

test_that("bundled app updates the native download label without replacing it", {
  app_path <- run_app(test_mode = TRUE)
  server_source <- paste(readLines(file.path(app_path, "server.R"),
                                   warn = FALSE), collapse = "\n")
  script_source <- paste(readLines(
    file.path(app_path, "www", "parent-frame.js"), warn = FALSE
  ), collapse = "\n")

  expect_match(server_source, '"openspecy-download-label"', fixed = TRUE)
  expect_match(server_source, "app_download_label(input$download_selection)",
               fixed = TRUE)
  expect_match(script_source,
               'addCustomMessageHandler("openspecy-download-label"',
               fixed = TRUE)
  expect_match(script_source,
               'addCustomMessageHandler("openspecy-tab-active-state"',
               fixed = TRUE)
  expect_match(script_source, '"openspecy-tab-has-active"', fixed = TRUE)
  expect_match(script_source, 'document.getElementById(state.id || "download_data")',
               fixed = TRUE)
  expect_match(script_source, 'button.setAttribute("aria-label", label)',
               fixed = TRUE)
  expect_match(script_source, "button.appendChild(icon)", fixed = TRUE)
  expect_match(script_source, 'target.closest("#analysis_settings .nav-link")',
               fixed = TRUE)
  expect_match(script_source, 'document.getElementById("analysis_settings_box")',
               fixed = TRUE)
  expect_match(script_source, '}, true);', fixed = TRUE)
  expect_match(script_source,
               ':scope > .card-header [data-card-widget="collapse"]',
               fixed = TRUE)
  expect_false(grepl('output$download_data <- renderUI', server_source,
                     fixed = TRUE))
})

test_that("bundled app manages downloads through preparation in both runtimes", {
  app_path <- run_app(test_mode = TRUE)
  ui_source <- paste(readLines(file.path(app_path, "ui.R"), warn = FALSE),
                     collapse = "\n")
  bridge <- paste(readLines(
    file.path(app_path, "www", "parent-frame.js"), warn = FALSE
  ), collapse = "\n")

  expect_match(ui_source, 'name = "openspecy-wasm-mode"', fixed = TRUE)
  expect_match(ui_source, 'if(app_wasm_mode()) "true" else "false"',
               fixed = TRUE)
  expect_match(bridge, "function bindManagedDownloads()", fixed = TRUE)
  expect_false(grepl("downloadFeedbackTimer", bridge, fixed = TRUE))
  expect_false(grepl("setTimeout(function () {\n          hideBusy();\n        }, 4000)",
                     bridge, fixed = TRUE))
  expect_match(bridge, "event.preventDefault()", fixed = TRUE)
  expect_match(bridge, "window.fetch(href", fixed = TRUE)
  expect_match(bridge, "if (response.status >= 500)", fixed = TRUE)
  expect_match(bridge, "response.blob()", fixed = TRUE)
  expect_match(bridge, "window.URL.createObjectURL(blob)", fixed = TRUE)
  expect_match(bridge, "localLink.download = safeFilename(filename)",
               fixed = TRUE)
  expect_match(bridge, "HTML page instead of the file", fixed = TRUE)
})

test_that("bundled Shiny app uses package-downloaded libraries before network", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:",
    paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  expected_library <- structure(list(source = "package"), class = "fake_lib")
  env$load_lib <- function(type, path = "system") {
    expect_identical(type, "medoid_derivative")
    if(identical(path, "system")) {
      return(expected_library)
    }
    stop("cache should not be checked when package library exists")
  }
  env$get_lib <- function(...) {
    stop("get_lib() should not run when package library exists")
  }

  expect_identical(env$load_app_library("medoid_derivative"), expected_library)
})

test_that("bundled Shiny app can match with a local cached library", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:",
    paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  old_library_path <- Sys.getenv("OPENSPECY_SHINY_LIBRARY_PATH", unset = NA)
  on.exit(setwd(old_wd), add = TRUE)
  on.exit({
    if(is.na(old_library_path)) {
      Sys.unsetenv("OPENSPECY_SHINY_LIBRARY_PATH")
    } else {
      Sys.setenv(OPENSPECY_SHINY_LIBRARY_PATH = old_library_path)
    }
  }, add = TRUE)

  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  library_path <- file.path(tempdir(), "OpenSpecy-shiny-library-test")
  dir.create(library_path, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(library_path, recursive = TRUE), add = TRUE)
  Sys.setenv(OPENSPECY_SHINY_LIBRARY_PATH = library_path)

  x <- read_any(read_extdata("raman_hdpe.csv"))
  processed <- process_spec(
    x,
    active = TRUE,
    conform_spec = TRUE,
    conform_spec_args = list(range = NULL, res = 8, type = "interp"),
    smooth_intens = TRUE,
    smooth_intens_args = list(
      polynomial = 3,
      window = calc_window_points(seq(100, 4000, by = 8), 90),
      derivative = 1,
      abs = TRUE
    ),
    make_rel = TRUE
  )
  processed$metadata$organization <- "OpenSpecy smoke"
  processed$metadata$spectrum_type <- "raman"
  processed$metadata$material_class <- "HDPE"
  processed$metadata$spectrum_identity <- "HDPE smoke"
  processed$metadata$sample_name <- colnames(processed$spectra)
  saveRDS(processed, file.path(library_path, "derivative.rds"))

  real_load_lib <- load_lib
  download_attempted <- FALSE
  env$load_lib <- function(type, path = "system") {
    if(identical(path, "system")) {
      stop("simulate missing installed library")
    }
    real_load_lib(type, path = path)
  }
  env$get_lib <- function(...) {
    download_attempted <<- TRUE
    stop("network download should not be attempted")
  }

  local_library <- env$load_app_library("derivative")
  cors <- cor_spec(processed, library = local_library, conform = TRUE,
                   type = "roll")
  top_match <- max_cor_named(cors)

  expect_false(download_attempted)
  expect_identical(names(top_match)[[1]], colnames(local_library$spectra)[[1]])
  expect_gt(unname(top_match[[1]]), 0.99)
})

test_that("bundled Shiny app downloads the latest unversioned library", {
  missing <- .openspecy_app_packages()[
    !vapply(.openspecy_app_packages(), requireNamespace, logical(1),
            quietly = TRUE)
  ]
  skip_if(length(missing), paste(
    "Missing Shiny app packages:", paste(missing, collapse = ", ")
  ))

  app_path <- run_app(test_mode = TRUE)
  env <- new.env(parent = globalenv())
  old_wd <- getwd()
  old_library_path <- Sys.getenv("OPENSPECY_SHINY_LIBRARY_PATH", unset = NA)
  on.exit(setwd(old_wd), add = TRUE)
  on.exit({
    if (is.na(old_library_path)) Sys.unsetenv("OPENSPECY_SHINY_LIBRARY_PATH")
    else Sys.setenv(OPENSPECY_SHINY_LIBRARY_PATH = old_library_path)
  }, add = TRUE)
  setwd(app_path)
  sys.source(file.path(app_path, "global.R"), envir = env)

  library_path <- tempfile("OpenSpecy-shiny-latest-")
  Sys.setenv(OPENSPECY_SHINY_LIBRARY_PATH = library_path)
  downloaded <- FALSE
  expected <- structure(list(source = "latest"), class = "fake_lib")
  env$load_lib <- function(type, path = "system") {
    if (downloaded && identical(path, library_path)) return(expected)
    stop("library unavailable")
  }
  env$get_lib <- function(type, path, ...) {
    expect_identical(type, "medoid_derivative")
    expect_identical(path, library_path)
    expect_length(list(...), 0L)
    downloaded <<- TRUE
    invisible()
  }

  expect_identical(env$load_app_library("medoid_derivative"), expected)
  expect_true(downloaded)
  expect_false(exists("app_library_revisions", envir = env, inherits = FALSE))
})
