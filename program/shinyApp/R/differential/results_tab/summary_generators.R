# Summary lines of a non-DESeq2 result
generate_manual_summary <- function(result, alpha = 0.05) {
  if (!is.data.frame(result)) {
    stop("result must be a data frame")
  }
  if (!all(c("pvalue", "padj") %in% colnames(result))) {
    stop("result must contain pvalue and padj columns")
  }

  total_genes <- length(rownames(result))

  list(
    paste("Total number of entities compared:", total_genes),
    paste("Number of NA values in pvalue:", sum(is.na(result$pvalue))),
    paste(
      "Number of entities with significant p-value:",
      length(which(result$padj < alpha)),
      ",",
      round(length(which(result$padj < alpha)) / total_genes * 100, 2),
      "%"
    ),
    paste(
      "Number of significant entities without correction:",
      length(which(result$pvalue < alpha)),
      ",",
      round(length(which(result$pvalue < alpha)) / total_genes * 100, 2),
      "%"
    )
  )
}

generate_deseq_summary <- function(result, alpha = 0.05) {
  if (!is.data.frame(result)) {
    stop("result must be a data frame")
  }
  if (!all(c("pvalue", "padj", "log2FoldChange") %in% colnames(result))) {
    stop("result must contain pvalue, padj, and log2FoldChange columns")
  }

  total_genes <- length(rownames(result))

  list(
    paste("Total number of entities compared:", total_genes),
    paste(
      "Number of entities with significant p-value:",
      length(which(result$padj < alpha)),
      ",",
      round(length(which(result$padj < alpha)) / total_genes * 100, 2),
      "%"
    ),
    paste(
      "Number of upregulated significant entities:",
      length(which(result$padj < alpha & result$log2FoldChange > 0)),
      ",",
      round(length(which(result$padj < alpha & result$log2FoldChange > 0)) / total_genes * 100, 2),
      "%"
    ),
    paste(
      "Number of downregulated significant entities:",
      length(which(result$padj < alpha & result$log2FoldChange < 0)),
      ",",
      round(length(which(result$padj < alpha & result$log2FoldChange < 0)) / total_genes * 100, 2),
      "%"
    ),
    paste(
      "Number of significant entities without correction:",
      length(which(result$pvalue < alpha)),
      ",",
      round(length(which(result$pvalue < alpha)) / total_genes * 100, 2),
      "%"
    )
  )
}
