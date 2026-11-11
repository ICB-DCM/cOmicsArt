# tests for download_name() in R/utils/download_name.R (issue #640)
TIMESTAMP <- "\\d{4}-\\d{2}-\\d{2}_\\d{2}-\\d{2}-\\d{2}"

test_that("a plot download is named after its module, item and time", {
  expect_match(download_name("pca", ".png", "Scree"), paste0("^cOmicsArt_PCA_Scree_", TIMESTAMP, "\\.png$"))
})

test_that("the module is its title without spaces or hyphens (issue 62)", {
  expect_match(download_name("sample_correlation", ".png"), "^cOmicsArt_SampleCorrelation_")
  expect_match(download_name("preprocessing", ".png"), "^cOmicsArt_Preprocessing_")
})

test_that("the main plot of a module has no item", {
  expect_match(download_name("heatmap", ".pdf"), paste0("^cOmicsArt_Heatmap_", TIMESTAMP, "\\.pdf$"))
})

test_that("the extension works with and without the dot", {
  expect_match(download_name("upload", "csv", "DataMatrix"), "_DataMatrix_[0-9_-]+\\.csv$")
  expect_match(download_name("upload", ".csv", "DataMatrix"), "_DataMatrix_[0-9_-]+\\.csv$")
})

test_that("R code is a zip with RCode after the item", {
  expect_match(download_name("pca", "rcode", "Scree"), paste0("^cOmicsArt_PCA_Scree_RCode_", TIMESTAMP, "\\.zip$"))
  expect_match(download_name("single_entity", "rcode"), paste0("^cOmicsArt_SingleEntity_RCode_", TIMESTAMP, "\\.zip$"))
})

test_that("an unknown module fails", {
  expect_error(download_name("Volcano", ".png"))
  expect_error(download_name("PCA", ".png"))  # the title, not the id
})

test_that("an item with an underscore or a space fails", {
  expect_error(download_name("enrichment", ".png", "GO_BP"), "letters and digits")
  expect_error(download_name("ml", ".png", "k means"), "letters and digits")
})

test_that("without an extension the name ends after the time (for DT exports, which add it)", {
  expect_match(download_name("ml", NULL, "KMeansResults"), paste0("^cOmicsArt_MLClassification_KMeansResults_", TIMESTAMP, "$"))
})
