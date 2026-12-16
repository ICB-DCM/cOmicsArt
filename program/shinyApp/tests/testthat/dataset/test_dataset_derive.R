# "New Dataset from this one" (dataset_derive_server()): asks first only when
# the Upload tab's Upload has no Dataset; restores the Upload and Selection;
# the next Dataset of that Upload gets the Pre-processing controls. End to
# end in the app: test_dataset_registry.R

# A registry with the Dataset dataset_1 (Lipidomics_1) of the Upload
# upload_1, its controls log2; add(id, key) adds a Dataset of the Upload
# `key`, `opened` records open()
derive_registry <- function(){
  dataset <- function(id, key) list(
    id = id, name = paste0("Lipidomics_", sub("dataset_", "", id)),
    origin = list(upload = list(key = key), selection = list(params = list(sample_type = "diet"))),
    settings = function() list(preprocessing_procedure = "log2")
  )
  datasets <- reactiveVal(list(dataset_1 = dataset("dataset_1", "upload_1")))
  record <- new.env()
  record$opened <- character()
  list(
    datasets = reactive(datasets()),
    open = function(tab) record$opened <- c(record$opened, tab),
    add = function(id, key) datasets(c(datasets(), setNames(list(dataset(id, key)), id))),
    set = datasets,
    record = record
  )
}

# An Upload tab holding the Upload `key`; restore() and the Selection's
# restore() are recorded in `record`
derive_upload <- function(key, record){
  current <- reactiveVal(list(key = key))
  list(
    upload = list(
      current = current,
      restore = function(upload, name) {
        record$restored <- c(record$restored, name)
        current(upload)
      }
    ),
    selection = list(restore = function(params, key) record$selection <- list(params = params, key = key))
  )
}

# testServer() on the module with the Upload tab holding the Upload `key`;
# `expr` runs with `registry`, `seen` (local_modal_ui()), `record` (restores),
# `request(id)` (the header's button), `confirm()` (the confirmation) and
# `origin_now(key)` (the origin of an "Add as Dataset" of the Upload `key`)
test_derive <- function(expr, key = "upload_1"){
  expr <- substitute(expr)
  test_env <- parent.frame()
  seen <- local_modal_ui()
  registry <- derive_registry()
  record <- new.env()
  record$restored <- character()
  tab <- derive_upload(key, record)
  args <- list(registry = registry, upload = tab$upload, selection = tab$selection)
  eval(bquote(testServer(dataset_derive_server, args = .(args), {
    registry <- .(registry)
    seen <- .(seen)
    record <- .(record)
    request <- function(id) session$setInputs(request = id)
    clicks <- 0
    confirm <- function() {
      clicks <<- clicks + 1
      session$setInputs(confirm = clicks)
    }
    origin_now <- function(key) session$returned$origin(list(), list(key = key))
    .(expr)
  })), test_env)
}

test_that("with the Upload of a Dataset in the Upload tab it restores at once and opens the Upload tab", {
  test_derive({
    request("dataset_1")
    expect_equal(seen$modals, 0)
    expect_equal(record$restored, "Lipidomics_1")
    expect_equal(record$selection, list(params = list(sample_type = "diet"), key = "upload_1"))
    expect_equal(registry$record$opened, "upload")
    # unknown: nothing
    request("dataset_7")
    expect_equal(record$restored, "Lipidomics_1")
  })
})

test_that("an unused Upload in the Upload tab: asks first, then restores once", {
  test_derive(key = "upload_9", {
    request("dataset_1")
    expect_equal(seen$modals, 1)
    expect_match(seen$modal_text, "Lipidomics_1", fixed = TRUE)
    expect_length(record$restored, 0)
    confirm()
    expect_equal(record$restored, "Lipidomics_1")
    confirm()
    expect_equal(record$restored, "Lipidomics_1")
  })
})

test_that("a Dataset removed while the confirmation is open restores nothing", {
  test_derive(key = "upload_9", {
    request("dataset_1")
    registry$set(list())
    confirm()
    expect_length(record$restored, 0)
  })
})

test_that("the next Dataset of the Upload inherits the controls, one Dataset only", {
  test_derive({
    expect_null(origin_now("upload_1")$preprocessing)
    request("dataset_1")
    expect_equal(origin_now("upload_1")$preprocessing, list(preprocessing_procedure = "log2"))
    # another Upload: none
    expect_null(origin_now("upload_2")$preprocessing)
    # a Dataset of another Upload leaves it waiting
    registry$add("dataset_2", "upload_2")
    session$flushReact()
    expect_false(is.null(origin_now("upload_1")$preprocessing))
    # its Dataset ends it
    registry$add("dataset_3", "upload_1")
    session$flushReact()
    expect_null(origin_now("upload_1")$preprocessing)
  })
})

test_that("the header button sends the request with the Dataset's id", {
  button <- dataset_derive_button("dataset_3")
  expect_equal(button$attribs$id, "dataset_3-derive")
  expect_match(button$attribs$onclick, sprintf("'%s-request', 'dataset_3'", DATASET_DERIVE_ID), fixed = TRUE)
})

test_that("an Upload is unused while no Dataset has its key", {
  datasets <- list(dataset_1 = list(origin = list(upload = list(key = "upload_1"))))
  expect_false(upload_unused(NULL, datasets))
  expect_false(upload_unused(list(key = "upload_1"), datasets))
  expect_true(upload_unused(list(key = "upload_2"), datasets))
  expect_true(upload_unused(list(key = "upload_2"), list()))
})

test_that("a derivation takes the parent's Upload key and Pre-processing controls", {
  parent <- list(
    origin = list(upload = list(key = "upload_4")),
    settings = function() list(preprocessing_procedure = "log2")
  )
  expect_equal(dataset_derivation(parent), list(
    upload_key = "upload_4", preprocessing = list(preprocessing_procedure = "log2")
  ))
})

test_that("an 'Add as Dataset' takes the derivation only on the derivation's Upload", {
  data <- test_data("Lipidomics")
  selected <- resolve_selection(data, list())
  derivation <- list(upload_key = "upload_1", preprocessing = list(violin_color = "ID"))
  origin <- derived_origin(selected, test_upload(data, "Lipidomics"), derivation)
  expect_equal(origin$preprocessing, list(violin_color = "ID"))
  expect_equal(origin$upload$key, "upload_1")
  # another Upload, or none
  expect_null(derived_origin(selected, test_upload(data, "Lipidomics", key = "upload_2"), derivation)$preprocessing)
  expect_null(derived_origin(selected, test_upload(data, "Lipidomics"), NULL)$preprocessing)
})
