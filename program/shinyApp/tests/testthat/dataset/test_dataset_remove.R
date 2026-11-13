# Removing a Dataset (dataset_remove_server()): always confirmed, with an
# optional note; then a toast. What the registry does with it (scope, tab,
# folder, the record the Upload tab lists): test_dataset_registry.R

# A registry with the Datasets dataset_1 (Lipidomics_1) and dataset_2
# (Lipidomics_2); remove(id, note) drops one and records the call in `calls`
fake_registry <- function(){
  datasets <- reactiveVal(list(
    dataset_1 = list(id = "dataset_1", name = "Lipidomics_1"),
    dataset_2 = list(id = "dataset_2", name = "Lipidomics_2")
  ))
  record <- new.env()
  record$calls <- list()
  list(
    datasets = reactive(datasets()),
    removed = reactive(list()),
    remove = function(id, note = NULL) {
      record$calls[[length(record$calls) + 1]] <- list(id = id, note = note)
      datasets(datasets()[names(datasets()) != id])
    },
    record = record
  )
}

# testServer() on the removal; `expr` runs with `registry`, `seen`
# (local_remove_ui()), `request(id)` (the header's "Remove Dataset") and
# `confirm(note)` (the confirmation's "Remove")
test_remove <- function(expr){
  expr <- substitute(expr)
  test_env <- parent.frame()
  seen <- local_remove_ui()
  registry <- fake_registry()
  eval(bquote(testServer(dataset_remove_server, args = list(registry = .(registry)), {
    registry <- .(registry)
    seen <- .(seen)
    request <- function(id) session$setInputs(request = id)
    clicks <- 0
    confirm <- function(note = "") {
      clicks <<- clicks + 1
      session$setInputs(note = note)
      session$setInputs(confirm = clicks)
    }
    .(expr)
  })), test_env)
}

test_that("'Remove Dataset' asks first; nothing is removed before 'Remove'", {
  test_remove({
    request("dataset_1")
    expect_equal(seen$modals, 1)
    expect_match(seen$modal_text, "Lipidomics_1", fixed = TRUE)
    expect_match(seen$modal_text, "discards its Selection, Pre-processing and analyses", fixed = TRUE)
    expect_length(registry$record$calls, 0)
  })
})

test_that("'Remove' removes the Dataset with the trimmed note and shows a toast", {
  test_remove({
    request("dataset_2")
    confirm("  wrong diets  ")
    expect_equal(registry$record$calls, list(list(id = "dataset_2", note = "wrong diets")))
    expect_equal(seen$toasts, "Removed Lipidomics_2")
  })
})

test_that("the note is optional; a second 'Remove' click removes nothing more", {
  test_remove({
    request("dataset_1")
    confirm()
    confirm()
    expect_equal(registry$record$calls, list(list(id = "dataset_1", note = NULL)))
  })
})

test_that("an unknown or already removed Dataset asks nothing", {
  test_remove({
    request("dataset_7")
    expect_equal(seen$modals, 0)
  })
})

test_that("the header button sends the removal's request with the Dataset's id", {
  button <- dataset_remove_button("dataset_3")
  expect_equal(button$attribs$id, "dataset_3-remove")
  expect_match(button$attribs$onclick, sprintf("'%s-request', 'dataset_3'", DATASET_REMOVE_ID), fixed = TRUE)
})
