# The session's Datasets: "Add as Dataset" adds a Dataset dataset_<k>
# (dataset_registry()); removing one destroys its module scope. The soft cap
# before the registry: test_dataset_cap.R

# The Lipidomics test data uploaded, no warning before 5 Datasets and no
# prompt for Datasets of the same Upload (unless `same_source`); `expr`
# runs in the app's testServer() with `add()` ("Add as Dataset"),
# `remove(id)` ("Remove Dataset" and its confirmation), `ids()` (the ids of
# the Datasets), `handle(id)` and `folder(id)`
with_registry <- function(expr, same_source = FALSE){
  expr <- substitute(expr)
  withr::local_dir(app_dir)
  withr::local_options(shiny.testmode = TRUE, cOmicsArt.max_datasets = 5)
  seen <- local_remove_ui()
  eval(bquote(testServer(shinyAppDir("."), {
    seen <- .(seen)
    session$setInputs(`dataset_source-skip` = .(!same_source))
    on.exit(unlink(file.path("www", session$token), recursive = TRUE), add = TRUE)
    clicks <- 0
    add <- function() {
      clicks <<- clicks + 1
      session$setInputs(`selection-add_dataset` = clicks)
    }
    confirmed <- 0
    remove <- function(id) {
      confirmed <<- confirmed + 1
      session$setInputs(`dataset_remove-request` = id)
      session$setInputs(`dataset_remove-confirm` = confirmed)
    }
    ids <- function() names(registry$datasets())
    handle <- function(id) registry$datasets()[[id]]$handle
    folder <- function(id) file.path("www", session$token, id)
    session$setInputs(`upload-omic_type_testdata` = "Lipidomics", first_visit = FALSE)
    session$setInputs(`upload-EasyTestForUser` = 1)
    .(expr)
  })))
}

# log10 Pre-processing of the Dataset `id`, the n-th click
preprocess_inputs <- function(session, id, n){
  inputs <- list("Log-Based", "log10", "filterOnly", "NULL", n)
  names(inputs) <- paste0(id, "-preprocessing-", c(
    "processing_type", "preprocessing_procedure", "preprocessing_filtering",
    "batch_column", "get_preprocessing"
  ))
  do.call(session$setInputs, inputs[-5])
  do.call(session$setInputs, inputs[5])
}

test_that("'Add as Dataset' adds a Dataset each time, with its folder and a default name", {
  with_registry({
    expect_length(ids(), 0)
    expect_null(registry$current())
    add()
    add()
    expect_equal(ids(), c("dataset_1", "dataset_2"))
    expect_equal(registry$datasets()$dataset_2$name, "Lipidomics_2")
    expect_equal(handle("dataset_2")$name(), "Lipidomics_2")
    expect_equal(registry$datasets()$dataset_2$origin$upload$omic_type, "Lipidomics")
    expect_true(file.exists(file.path(folder("dataset_1"), "Report.md")))
    expect_true(file.exists(file.path(folder("dataset_2"), "Report.md")))
    # each its own Pre-processing
    preprocess_inputs(session, "dataset_2", 1)
    expect_null(handle("dataset_1")$processed())
    expect_equal(ncol(handle("dataset_2")$processed()), 28)
  })
})

test_that("each Dataset has its colour; its header shows the open tab's title", {
  with_registry({
    add()
    add()
    expect_equal(registry$datasets()$dataset_2$colour, dataset_colour(2))
    session$setInputs(`dataset_2-tabs` = "preprocessing")
    expect_equal(output$`dataset_2-tab_title`, "I. Pre-processing")
    session$setInputs(`dataset_2-tabs` = "pca")
    expect_equal(output$`dataset_2-tab_title`, "III. PCA")
  })
})

test_that("a removed Dataset leaves a record, listed in the Upload tab with the note", {
  with_registry({
    add()
    add()
    session$setInputs(`dataset_remove-note` = "only one diet")
    remove("dataset_1")
    expect_equal(ids(), "dataset_2")
    record <- registry$removed()[[1]]
    expect_equal(record[c("id", "name", "colour", "omic_type", "note")], list(
      id = "dataset_1", name = "Lipidomics_1", colour = dataset_colour(1),
      omic_type = "Lipidomics", note = "only one diet"
    ))
    expect_named(record$selection, c("samples", "entities"))
    listed <- output$`dataset_remove-removed`$html
    expect_match(listed, "Lipidomics_1", fixed = TRUE)
    expect_match(listed, "only one diet", fixed = TRUE)
    # removed without a note
    registry$remove("dataset_2")
    expect_null(registry$removed()[[2]]$note)
  })
})

test_that("current() is the open Dataset, else the last one added; current_dataset() its entry", {
  with_registry({
    expect_null(registry$current_dataset())
    add()
    add()
    session$setInputs(tabsetPanel1 = "dataset_1")
    expect_equal(registry$current(), "dataset_1")
    expect_equal(registry$current_dataset()$name, "Lipidomics_1")
    session$setInputs(tabsetPanel1 = "upload")
    expect_equal(registry$current(), "dataset_2")
    expect_equal(registry$current_dataset()$id, "dataset_2")
  })
})

test_that("removing a Dataset destroys its scope, inputs and folder; the others go on", {
  with_registry({
    add()
    add()
    removed <- handle("dataset_1")
    pca_destroyed <- FALSE
    session$makeScope("dataset_1-pca")$onDestroy(function() pca_destroyed <<- TRUE)
    preprocess_inputs(session, "dataset_1", 1)
    expect_true(any(startsWith(names(reactiveValuesToList(input)), "dataset_1-")))

    remove("dataset_1")
    expect_equal(ids(), "dataset_2")
    # every module in it is torn down, its reactives can't be read
    expect_true(pca_destroyed)
    expect_error(removed$processed(), class = "shiny.destroyed.error")
    expect_false(any(startsWith(names(reactiveValuesToList(input)), "dataset_1-")))
    expect_false(dir.exists(folder("dataset_1")))

    preprocess_inputs(session, "dataset_2", 1)
    expect_equal(ncol(handle("dataset_2")$processed()), 28)
    remove("dataset_2")
    expect_null(registry$current())
  })
})

test_that("ids are never reused; a removed Dataset's name may be", {
  with_registry({
    add()
    add()
    remove("dataset_2")
    add()
    expect_equal(ids(), c("dataset_1", "dataset_3"))
    expect_equal(registry$datasets()$dataset_3$name, "Lipidomics_3")
  })
})

test_that("a new Upload keeps the Datasets", {
  with_registry({
    add()
    preprocess_inputs(session, "dataset_1", 1)
    session$setInputs(`upload-omic_type_testdata` = "Metabolomics")
    session$setInputs(`upload-EasyTestForUser` = 2)
    add()
    expect_equal(ncol(handle("dataset_1")$processed()), 28)
    expect_equal(handle("dataset_1")$omic_type(), "Lipidomics")
    expect_equal(registry$datasets()$dataset_2$name, "Metabolomics_2")
    expect_true(dir.exists(folder("dataset_1")))
  })
})

test_that("the app warns before a Dataset beyond the cap", {
  withr::local_dir(app_dir)
  withr::local_options(shiny.testmode = TRUE, cOmicsArt.max_datasets = 1)
  seen <- local_cap_ui()
  testServer(shinyAppDir("."), {
    on.exit(unlink(file.path("www", session$token), recursive = TRUE), add = TRUE)
    session$setInputs(`upload-omic_type_testdata` = "Lipidomics", first_visit = FALSE)
    session$setInputs(`dataset_source-skip` = TRUE)
    session$setInputs(`upload-EasyTestForUser` = 1)
    session$setInputs(`selection-add_dataset` = 1)
    session$setInputs(`selection-add_dataset` = 2)
    expect_equal(seen$modals, 1)
    expect_equal(names(registry$datasets()), "dataset_1")
    session$setInputs(`dataset_cap-add_anyway` = 1)
    expect_equal(names(registry$datasets()), c("dataset_1", "dataset_2"))
  })
})

test_that("each Dataset has its own colour, none of the logo's red and magenta", {
  colours <- vapply(1:5, dataset_colour, character(1))
  expect_length(unique(colours), 5)
  expect_false(any(toupper(colours) %in% c("#EC0014", "#EF0089")))
  # beyond the palette the colours repeat
  expect_equal(dataset_colour(length(DATASET_COLOURS) + 1), dataset_colour(1))
})

test_that("'New Dataset from this one' brings back its Upload and Selection; the new one starts from its controls, unrun", {
  with_registry({
    session$setInputs(
      `selection-providedSampleAnnotationTypes` = "diet",
      `selection-sample_selection` = c("CD_CD_HFD", "HFD_HFD_CD")
    )
    add()
    preprocess_inputs(session, "dataset_1", 1)
    # the Upload tab's Selection moves on
    session$setInputs(`selection-sample_selection` = "all")

    session$setInputs(`dataset_derive-request` = "dataset_1")
    expect_equal(seen$modals, 0)
    expect_match(
      output$`selection-sample_selection_ui`$html, '<option value="HFD_HFD_CD" selected>', fixed = TRUE
    )
    expect_equal(upload$current()$key, registry$datasets()$dataset_1$origin$upload$key)

    add()
    expect_equal(ids(), c("dataset_1", "dataset_2"))
    expect_equal(registry$datasets()$dataset_2$name, "Lipidomics_2")
    inherited <- registry$datasets()$dataset_2$origin$preprocessing
    expect_equal(inherited$preprocessing_procedure, "log10")
    expect_equal(inherited$processing_type, "Log-Based")
    expect_null(handle("dataset_2")$processed())
    session$setInputs(`dataset_2-preprocessing-processing_type` = "Log-Based")
    expect_match(
      output$`dataset_2-preprocessing-dynamic_options_ui`$html, '<option value="log10" selected>', fixed = TRUE
    )
  })
})

test_that("'New Dataset from this one' over an Upload no Dataset uses asks first", {
  with_registry({
    add()
    lipids_key <- upload$current()$key
    session$setInputs(`upload-omic_type_testdata` = "Metabolomics")
    session$setInputs(`upload-EasyTestForUser` = 2)
    session$setInputs(`dataset_derive-request` = "dataset_1")
    expect_equal(seen$modals, 1)
    expect_equal(upload$current()$omic_type, "Metabolomics")
    session$setInputs(`dataset_derive-confirm` = 1)
    expect_equal(upload$current()$key, lipids_key)
    expect_equal(upload$current()$omic_type, "Lipidomics")
  })
})

test_that("the inheritance is for one Dataset, of the parent's Upload", {
  with_registry({
    add()
    preprocess_inputs(session, "dataset_1", 1)
    session$setInputs(`dataset_derive-request` = "dataset_1")
    add()
    add()
    expect_false(is.null(registry$datasets()$dataset_2$origin$preprocessing))
    expect_null(registry$datasets()$dataset_3$origin$preprocessing)
  })
})

test_that("a new Upload ends the inheritance: its Datasets start from the defaults", {
  with_registry({
    add()
    preprocess_inputs(session, "dataset_1", 1)
    session$setInputs(`dataset_derive-request` = "dataset_1")
    session$setInputs(`upload-omic_type_testdata` = "Metabolomics")
    session$setInputs(`upload-EasyTestForUser` = 2)
    add()
    expect_null(registry$datasets()$dataset_2$origin$preprocessing)
  })
})

test_that("the same Upload again: Replace removes the ticked Datasets, Keep both keeps them", {
  with_registry(same_source = TRUE, {
    add()
    add()
    expect_equal(seen$modals, 1)
    expect_equal(ids(), "dataset_1")
    session$setInputs(`dataset_source-keep` = 1)
    expect_equal(ids(), c("dataset_1", "dataset_2"))

    add()
    session$setInputs(`dataset_source-replace` = c("dataset_1", "dataset_2"))
    session$setInputs(`dataset_source-replace_ticked` = 1)
    expect_equal(ids(), "dataset_3")
    expect_equal(seen$modals, 2)
    expect_equal(registry$removed()[[1]]$note, "Replaced by Lipidomics_3")
    expect_equal(registry$current(), "dataset_3")
  })
})
