# Helpers shared by the unit tests in tests/testthat/<dir>/. run_unit()
# (run_unit.R) loads them before every folder; testthat doesn't load this file
# on its own (it isn't called helper-*.R).

# the app folder (the runners run from tests/)
app_dir <- normalizePath("..")
app_www <- function(...) file.path(app_dir, "www", ...)

# the SummarizedExperiment of the test data for `omic`
test_data <- function(omic){
  rds <- readRDS(app_www(paste0(omic, "_only_precompiled-LS.RDS")))
  rds[[grep("SumExp", names(rds))[1]]]
}

# log10 Pre-processing with global filtering at 0: the default run of the tests
LOG10 <- list(preprocessing_procedure = "log10", preprocessing_filtering = "filterOnly", filter_threshold = 0)

# A run as preprocessing_server() returns it: run_preprocessing() on the
# Selection's data with `options` (named like the arguments of preprocessing()),
# of an Upload whose whole raw data is `raw`
preprocessing_run <- function(selection, omic_type, options, batch_column = NULL, run = 1,
                              raw = selection$data, organism = NULL){
  res <- suppressMessages(run_preprocessing(selection$data, omic_type, options, batch_column))
  new_preprocessing_run(res, options, batch_column, selection, raw, omic_type, organism, run)
}

# The private state of a Dataset as dataset_server() keeps it: one run of
# `options` on a Selection of all of `data` (version 2: an "Add as Dataset",
# then the run), no results. No organism, as the test data's Upload has none.
dataset_state <- function(data, omic_type, options = LOG10, batch_column = NULL){
  list(
    run = preprocessing_run(resolve_selection(data, list()), omic_type, options, batch_column),
    version = 2,
    results = list()
  )
}

fake_dataset_cache <- new.env()
# A pre-processed Dataset of all of the test data for `omic_type`, with the
# same accessors as dataset_server()'s handle and no Shiny session. `...` are
# further options, which replace the defaults (global filtering at 0; for
# vst_DESeq the condition column as factor). Cached per arguments.
fake_dataset <- function(omic_type = "Lipidomics", procedure = "log10", batch_column = NULL, ...){
  key <- paste(omic_type, procedure, batch_column %||% "none", deparse(list(...)))
  if (is.null(fake_dataset_cache[[key]])) {
    data <- test_data(omic_type)
    # 3000 genes are enough for DESeq2 and keep the tests fast
    if (omic_type == "Transcriptomics") data <- data[1:3000, ]
    # c(), not modifyList(), so a NULL deseq_factors stays an entry
    options <- modifyList(c(
      modifyList(LOG10, list(preprocessing_procedure = procedure)),
      list(deseq_factors = if (procedure == "vst_DESeq") {
        list(Transcriptomics = "condition", Lipidomics = "diet")[[omic_type]]
      })
    ), list(...))
    state <- dataset_state(data, omic_type, options, batch_column)
    fake_dataset_cache[[key]] <- dataset_handle("fake", dataset_name(omic_type, 1), function(piece) state[[piece]])
  }
  fake_dataset_cache[[key]]
}

# A log10 pre-processed Dataset of all of the test data for `omic_type` whose
# state the test can change, e.g. state$version for a new run (fake_dataset()
# is fixed). Returns list(state, handle).
changeable_dataset <- function(omic_type = "Lipidomics"){
  state <- do.call(reactiveValues, dataset_state(test_data(omic_type), omic_type))
  list(state = state, handle = dataset_handle("dataset_1", dataset_name(omic_type, 1), function(piece) state[[piece]]))
}

# Replaces the Pre-processing module that dataset_server() starts by a fake
# until `env` ends: its result and failed are reactiveVals, so that a test
# inside testServer(dataset_server, ...) sets the Dataset's run with
# preprocessing$result(run) (`preprocessing` is the module's return there)
local_fake_preprocessing <- function(env = parent.frame()){
  rlang::local_bindings(
    preprocessing_server = function(id, ...) list(
      result = reactiveVal(NULL), failed = reactiveVal(NULL), settings = reactiveVal(NULL)
    ),
    .env = environment(dataset_server), .frame = env
  )
}

# Arguments for testServer(dataset_server, ...): an "Add as Dataset" of all
# of the Lipidomics test data, the session's first Dataset. The registry
# makes the Dataset's folder, so without one a test can set the Dataset's run
# with preprocessing$result(...) after local_fake_preprocessing()
dataset_args <- function() list(name = "Lipidomics_1", origin = test_origin())

# An Upload of `data` as upload_server()'s current() gives it, of the
# File Input, with the key `key`
test_upload <- function(data, omic_type, organism = NULL, report = NULL, key = "upload_1"){
  list(
    key = key, source = "file_input", raw = data, omic_type = omic_type,
    organism = organism, report = report
  )
}

# The origin (new_dataset_origin()) of an "Add as Dataset" of all of the test
# data for `omic_type`, or of its `selection`
test_origin <- function(omic_type = "Lipidomics", selection = NULL, organism = NULL,
                        upload_report = NULL){
  data <- test_data(omic_type)
  new_dataset_origin(
    selection %||% resolve_selection(data, list()),
    test_upload(data, omic_type, organism, upload_report)
  )
}

# The test "dataset_server() puts the result into results()[[key]]; a new run
# clears it", for the module collected under `key`: after a log10 run of the
# Lipidomics test data, run_module(session, handle) sets the module's
# (namespaced) inputs and runs it; `version_of` finds the version in the
# collected result. Returns the collected result.
expect_collected <- function(key, run_module, version_of = function(result) result$version){
  collected <- NULL
  local_fake_preprocessing()
  testServer(dataset_server, args = dataset_args(), {
    run_all <- preprocessing_run(resolve_selection(test_data("Lipidomics"), list()), "Lipidomics", LOG10)
    preprocessing$result(run_all)
    session$flushReact()
    handle <- session$returned$handle
    run_module(session, handle)
    collected <<- handle$results()[[key]]
    expect_equal(version_of(collected), handle$version())

    preprocessing$result(modifyList(run_all, list(run = 2)))
    session$flushReact()
    expect_null(handle$results()[[key]])
  })
  invisible(collected)
}

# A report for a module tested on its own, outside a Dataset: its
# report_dir() is the session's folder www/<token>/ with a Report.md; a
# module inside a Dataset keeps its Dataset's folder. Relative to the app
# folder. Changes into
# the app folder until `env` (the test's environment) ends, then deletes the
# session folder. Returns a function that reads the report.
local_session_report <- function(session, env){
  withr::local_dir(app_dir, .local_envir = env)
  folder <- file.path(app_dir, session_dir(session))
  dir.create(folder)
  file.create(file.path(folder, "Report.md"))
  rlang::local_bindings(
    report_dir = function(session) {
      dataset <- module_dataset(session)
      if (is.null(dataset)) session_dir(session) else dataset_dir(session, dataset)
    },
    .env = environment(report_dir), .frame = env
  )
  withr::defer(unlink(folder, recursive = TRUE), envir = env)
  function() paste(readLines(file.path(folder, "Report.md")), collapse = "\n")
}

# shinyjs::toggleElement() messages the browser; this records the last
# condition per element id instead, until `env` ends. Returns a function
# giving it for an id: TRUE shown, FALSE hidden, NULL never toggled.
local_shown <- function(env = parent.frame()){
  shown <- new.env()
  local_mocked_bindings(
    toggleElement = function(id = NULL, condition = NULL, ...) assign(id, condition, envir = shown),
    .package = "shinyjs", .env = env
  )
  function(id) shown[[id]]
}

# Makes the app function `name` fail until `env` ends, e.g. the computation
# of a module, to test what a failed run leaves behind
local_failing <- function(name, env = parent.frame()){
  rlang::local_bindings(
    !!name := function(...) stop("failed for the test"),
    .env = environment(dataset_server), .frame = env
  )
}

# The files of an R-code zip, unpacked; returns the folder
unpack_zip <- function(zip_file){
  dir <- tempfile()
  utils::unzip(zip_file, exdir = dir)
  dir
}

# The `parameters` a downloaded script reads, from the Data.rds of an R-code
# zip; expects the zip to hold Code.R and Data.rds
rcode_parameters <- function(zip_file){
  dir <- unpack_zip(zip_file)
  expect_true(all(c("Code.R", "Data.rds") %in% list.files(dir)))
  readRDS(file.path(dir, "Data.rds"))$parameters
}

# Records the dialogs shown (showModal(): a count `modals` and the text of
# the last, `modal_text`) instead of messaging the browser, until `env` ends.
# Returns the record, an environment the helpers below add to.
local_modal_ui <- function(env = parent.frame()){
  seen <- new.env()
  seen$modals <- 0
  seen$modal_text <- NULL
  local_mocked_bindings(
    showModal = function(ui, ...) {
      seen$modals <- seen$modals + 1
      seen$modal_text <- as.character(ui)
    },
    removeModal = function(...) invisible(),
    .package = "shiny", .env = env
  )
  seen
}

# local_modal_ui() for the soft-cap warning (dataset_cap_server()); also
# records the JavaScript run (the cookie) in `js`
local_cap_ui <- function(env = parent.frame()){
  seen <- local_modal_ui(env)
  seen$js <- character()
  local_mocked_bindings(
    runjs = function(code) seen$js <- c(seen$js, code),
    .package = "shinyjs", .env = env
  )
  seen
}

# local_modal_ui() for the removal (dataset_remove_server()); also records
# the toasts' titles (shinyWidgets::show_toast()) in `toasts`
local_remove_ui <- function(env = parent.frame()){
  seen <- local_modal_ui(env)
  seen$toasts <- character()
  local_mocked_bindings(
    show_toast = function(title, ...) seen$toasts <- c(seen$toasts, title),
    .package = "shinyWidgets", .env = env
  )
  seen
}
