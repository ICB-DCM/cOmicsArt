# tests for download_name() in R/utils/download_name.R (issue #640)
TIMESTAMP <- "\\d{4}-\\d{2}-\\d{2}_\\d{2}-\\d{2}-\\d{2}"

test_that("a plot download is named after its Dataset, module, item and time", {
  expect_match(
    download_name("pca", ".png", "Scree", dataset_name = "Lipidomics_1"),
    paste0("^cOmicsArt_Lipidomics_1_PCA_Scree_", TIMESTAMP, "\\.png$")
  )
})

test_that("an Upload download has no Dataset", {
  expect_match(download_name("upload", ".csv", "DataMatrix"), paste0("^cOmicsArt_Upload_DataMatrix_", TIMESTAMP, "\\.csv$"))
})

test_that("dataset_downloads() names every download of a Dataset after it", {
  downloads <- dataset_downloads("Lipidomics_1")
  expect_match(downloads$name("pca", ".png", "Scree"), paste0("^cOmicsArt_Lipidomics_1_PCA_Scree_", TIMESTAMP, "\\.png$"))
  expect_match(downloads$name("ml", NULL, "KMeansResults"), paste0("^cOmicsArt_Lipidomics_1_MLClassification_KMeansResults_", TIMESTAMP, "$"))
})

test_that("the module is its title without spaces or hyphens", {
  expect_match(download_name("sample_correlation", ".png", dataset_name = "Lipidomics_1"), "^cOmicsArt_Lipidomics_1_SampleCorrelation_")
  expect_match(download_name("preprocessing", ".png", dataset_name = "Lipidomics_1"), "^cOmicsArt_Lipidomics_1_Preprocessing_")
})

test_that("the main plot of a module has no item", {
  expect_match(download_name("heatmap", ".pdf", dataset_name = "Lipidomics_1"), paste0("^cOmicsArt_Lipidomics_1_Heatmap_", TIMESTAMP, "\\.pdf$"))
})

test_that("the extension works with and without the dot", {
  expect_match(download_name("upload", "csv", "DataMatrix"), "_DataMatrix_[0-9_-]+\\.csv$")
  expect_match(download_name("upload", ".csv", "DataMatrix"), "_DataMatrix_[0-9_-]+\\.csv$")
})

test_that("R code is a zip with RCode after the item", {
  expect_match(download_name("pca", "rcode", "Scree", dataset_name = "Lipidomics_1"), paste0("^cOmicsArt_Lipidomics_1_PCA_Scree_RCode_", TIMESTAMP, "\\.zip$"))
  expect_match(download_name("single_entity", "rcode", dataset_name = "Lipidomics_1"), paste0("^cOmicsArt_Lipidomics_1_SingleEntity_RCode_", TIMESTAMP, "\\.zip$"))
})

test_that("an unknown module fails", {
  expect_error(download_name("Volcano", ".png", dataset_name = "Lipidomics_1"))
  expect_error(download_name("PCA", ".png", dataset_name = "Lipidomics_1"))  # the title, not the id
})

test_that("an item with an underscore or a space fails", {
  expect_error(download_name("enrichment", ".png", "GO_BP", dataset_name = "Lipidomics_1"), "letters and digits")
  expect_error(download_name("ml", ".png", "k means", dataset_name = "Lipidomics_1"), "letters and digits")
})

test_that("without an extension the name ends after the time (for DT exports, which add it)", {
  expect_match(download_name("ml", NULL, "KMeansResults", dataset_name = "Lipidomics_1"), paste0("^cOmicsArt_Lipidomics_1_MLClassification_KMeansResults_", TIMESTAMP, "$"))
})
