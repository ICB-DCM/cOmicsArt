# tests for the module table and its helpers in R/modules.R

test_that("an unknown module id fails, also a title in place of the id", {
  expect_equal(module_title("sample_correlation"), "Sample Correlation")
  expect_equal(module_title("upload"), "Upload")
  expect_error(module_title("Volcano"), "Unknown module")
  expect_error(module_title("PCA"), "Unknown module")
})

test_that("a Dataset's tabs are numbered in roman numerals, in the table's order", {
  expect_equal(DATASET_TABS, c(
    "preprocessing", "sample_correlation", "pca", "ml", "differential",
    "heatmap", "single_entity", "enrichment"
  ))
  expect_equal(module_tab_title("preprocessing"), "I. Pre-processing")
  expect_equal(module_tab_title("ml"), "IV. ML Classification")
  expect_equal(module_tab_title("enrichment"), "VIII. Enrichment Analysis")
  expect_error(module_tab_title("upload"), "no tab in a Dataset")
  expect_error(module_tab_title("PCA"), "Unknown module")
})

test_that("a module's tab has the id as its value and the numbered title", {
  tab <- module_tab_panel("pca", div("sidebar"), div("main"))
  html <- as.character(tabsetPanel(tab))
  expect_match(html, 'data-value="pca"', fixed = TRUE)
  expect_match(html, "III. PCA", fixed = TRUE)
  expect_match(html, "<h4>PCA</h4>", fixed = TRUE)
  expect_match(html, "sidebar.*main")
})

test_that("labels, sidebar classes and report lines follow the title", {
  expect_equal(module_download_label("preprocessing"), "Preprocessing")
  expect_equal(module_download_label("ml"), "MLClassification")
  expect_equal(module_sidebar_class("sample_correlation"), "sidebar-sample-correlation")
  expect_equal(module_report_line("pca", "a ", "line"), "**PCA** - a line")
  expect_equal(report_heading("PCA"), "## PCA {.tabset .tabset-fade}")
})

test_that("a help file that doesn't exist fails", {
  expect_equal(module_help("pca", "choices"), "pca_choices")
  expect_equal(shared_help("downloads"), "shared_downloads")
  expect_error(module_help("pca", "choises"), "No help file")
  expect_error(module_help("PCA", "choices"), "Unknown module")
  expect_error(shared_help("download"), "No help file")
})

test_that("every help file the app refers to exists", {
  withr::local_dir(app_dir)
  code <- unlist(lapply(list.files("R", "\\.R$", recursive = TRUE, full.names = TRUE), readLines, warn = FALSE))
  calls <- regmatches(code, gregexpr('(module_help|shared_help)\\([^)]*\\)', code))
  calls <- unlist(calls)
  # literal arguments only, e.g. module_help("pca", "choices")
  calls <- grep('^(module_help\\("[a-z_]+", "[a-z_]+"\\)|shared_help\\("[a-z_]+"\\))$', calls, value = TRUE)
  expect_gt(length(calls), 30)
  for (call in unique(calls)) expect_no_error(eval(parse(text = call)))
})
