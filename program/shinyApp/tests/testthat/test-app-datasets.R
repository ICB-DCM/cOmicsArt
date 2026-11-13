# Two Datasets side by side: one from each of two Uploads, a module
# in each; the header's path follows the open tab; removing one (confirmed,
# with a note) destroys it and leaves an entry in the Upload tab, the other
# goes on.

test_that("Datasets: two from different Uploads; removing one leaves the other working", {
  app <- start_app("datasets-two")
  on.exit(app$stop(), add = TRUE)
  load_test_data(app, "Lipidomics")
  preprocess(app)
  visit_tab(app, "PCA")
  expect_equal(app$get_value(output = IDS$path), "Lipidomics_1 / III. PCA")

  # a new Upload adds dataset_2 next to dataset_1
  load_test_data(app, "Metabolomics")
  expect_equal(app$get_value(input = IDS$tabs), "dataset_2")
  preprocess(app, dataset = 2)
  visit_tab(app, "PCA", dataset = 2)

  expect_equal(app$get_value(output = dataset_ids(2)$path), "Metabolomics_2 / III. PCA")
  open_tab(app, "sample_correlation", dataset = 2)
  expect_equal(app$get_value(output = dataset_ids(2)$path), "Metabolomics_2 / II. Sample Correlation")

  # "Remove Dataset" in dataset_1's header, confirmed with a note
  open_tab(app, "pca")
  app$run_js(sprintf("document.querySelector('%s').click()", IDS$remove))
  app$wait_for_idle(duration = 1000, timeout = TIMEOUT)
  set_and_wait(app, !!IDS$remove_note := "smoke test")
  click_and_wait(app, IDS$remove_confirm)
  expect_no_app_errors(app, "Remove dataset_1")
  tabs <- unlist(app$get_js(
    "Array.from(document.querySelectorAll('#tabsetPanel1 a[data-value]')).map(a => a.dataset.value)"
  ))
  expect_false("dataset_1" %in% tabs)
  expect_true("dataset_2" %in% tabs)
  inputs <- names(app$get_values(input = TRUE)$input)
  expect_false(any(startsWith(inputs, "dataset_1-")), label = "dataset_1's inputs left")
  expect_true(any(startsWith(inputs, "dataset_2-")))
  # the Upload tab lists it, with the note
  set_and_wait(app, !!IDS$tabs := IDS$upload_tab)
  removed <- app$get_js(sprintf("document.getElementById('%s').innerHTML", IDS$removed))
  expect_match(removed, "Lipidomics_1", fixed = TRUE)
  expect_match(removed, "smoke test", fixed = TRUE)

  # dataset_2 still works, and its report is the one to download
  visit_tab(app, "Sample Correlation", dataset = 2)
  expect_report(app)
})
