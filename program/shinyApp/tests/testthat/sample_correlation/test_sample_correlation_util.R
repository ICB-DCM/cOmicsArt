dataset_of <- function(m) SummarizedExperiment::SummarizedExperiment(assays = list(m))

set.seed(1)
counts <- matrix(
  sample(0:20, 500 * 12, replace = TRUE), nrow = 500,
  dimnames = list(paste0("entity", 1:500), paste0("sample", 1:12))
)

test_that("Pearson and Spearman equal cor() on data with ties", {
  for (method in c("pearson", "spearman")) {
    expect_equal(get_sample_correlation(dataset_of(counts), method), cor(counts, method = method))
  }
})

test_that("an NA in a sample gives NA where cor() does", {
  counts[3, "sample5"] <- NA
  for (method in c("pearson", "spearman")) {
    expect_equal(get_sample_correlation(dataset_of(counts), method), cor(counts, method = method))
  }
})
