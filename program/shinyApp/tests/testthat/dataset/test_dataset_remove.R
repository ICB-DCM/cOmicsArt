# Removing a Dataset (dataset_remove_server()): always confirmed, with an
# optional note; then a toast and an entry in the Upload tab's list of
# removed Datasets. The registry's side (scope, tab, folder):
# test_dataset_registry.R

# A registry with the Datasets `ids` of the Lipidomics test data; remove(id)
# drops one and records it in `removed`
fake_registry <- function(ids){
  lipids <- test_data("Lipidomics")
  origin <- test_origin("Lipidomics", selection = resolve_selection(lipids, list(
    sample_type = "diet", sample_selection = c("CD_CD_HFD", "HFD_HFD_CD")
  )))
  datasets <- reactiveVal(setNames(lapply(seq_along(ids), function(k) list(
    id = ids[k], name = dataset_name("Lipidomics", k), colour = dataset_colour(k), origin = origin
  )), ids))
  record <- new.env()
  record$removed <- character()
  list(
    datasets = reactive(datasets()),
    remove = function(id) {
      record$removed <- c(record$removed, id)
      datasets(datasets()[names(datasets()) != id])
    },
    record = record
  )
}

# testServer() on the removal with the Datasets dataset_1 and dataset_2;
# `expr` runs with `registry`, `seen` (local_remove_ui()), `request(id)` (the
# header's "Remove Dataset") and `confirm(note)` (the confirmation's "Remove")
test_remove <- function(expr){
  expr <- substitute(expr)
  test_env <- parent.frame()
  seen <- local_remove_ui()
  registry <- fake_registry(c("dataset_1", "dataset_2"))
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
    expect_equal(registry$record$removed, character())
    expect_equal(session$returned(), list())
  })
})

test_that("'Remove' removes the Dataset, shows a toast and keeps an entry with the note", {
  test_remove({
    request("dataset_2")
    confirm("  wrong diets  ")
    expect_equal(registry$record$removed, "dataset_2")
    expect_equal(seen$toasts, "Removed Lipidomics_2")
    removed <- session$returned()
    expect_length(removed, 1)
    expect_equal(removed[[1]]$name, "Lipidomics_2")
    expect_equal(removed[[1]]$note, "wrong diets")
    expect_match(removed[[1]]$selection, "diet: CD_CD_HFD, HFD_HFD_CD", fixed = TRUE)
    # the Upload tab's list shows it
    expect_match(output$removed$html, "Lipidomics_2", fixed = TRUE)
    expect_match(output$removed$html, "wrong diets", fixed = TRUE)
  })
})

test_that("the note is optional; a second 'Remove' click removes nothing more", {
  test_remove({
    request("dataset_1")
    confirm()
    confirm()
    expect_equal(registry$record$removed, "dataset_1")
    expect_null(session$returned()[[1]]$note)
    expect_false(grepl("Note", output$removed$html, fixed = TRUE))
  })
})

test_that("an unknown or already removed Dataset asks nothing", {
  test_remove({
    request("dataset_7")
    expect_equal(seen$modals, 0)
  })
})
