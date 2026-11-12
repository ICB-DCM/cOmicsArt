# Two Datasets side by side: one from each of two Uploads, a module
# in each; removing one destroys it, the other goes on.

test_that("Datasets: two from different Uploads; removing one leaves the other working", {
  app <- start_app("datasets-two")
  on.exit(app$stop(), add = TRUE)
  load_test_data(app, "Lipidomics")
  preprocess(app)
  visit_tab(app, "PCA")

  # a new Upload adds dataset_2 next to dataset_1
  load_test_data(app, "Metabolomics")
  expect_equal(app$get_value(input = IDS$tabs), "dataset_2")
  preprocess(app, dataset = 2)
  visit_tab(app, "PCA", dataset = 2)

  # no button yet: the event the button will send
  app$run_js("Shiny.setInputValue('remove_dataset', 'dataset_1', {priority: 'event'})")
  app$wait_for_idle(duration = 1000, timeout = TIMEOUT)
  expect_no_app_errors(app, "Remove dataset_1")
  tabs <- unlist(app$get_js(
    "Array.from(document.querySelectorAll('#tabsetPanel1 a[data-value]')).map(a => a.dataset.value)"
  ))
  expect_false("dataset_1" %in% tabs)
  expect_true("dataset_2" %in% tabs)
  inputs <- names(app$get_values(input = TRUE)$input)
  expect_false(any(startsWith(inputs, "dataset_1-")), label = "dataset_1's inputs left")
  expect_true(any(startsWith(inputs, "dataset_2-")))

  # dataset_2 still works, and its report is the one to download
  visit_tab(app, "Sample Correlation", dataset = 2)
  expect_report(app)
})
