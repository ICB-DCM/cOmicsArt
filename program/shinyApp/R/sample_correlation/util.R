assign_colors_sample_correlation <- function(annotation_df) {
  # Assign more complex colors to annotation.
  # Parameters:
  #   annotation_df: data.frame with annotation
  # Returns:
  #   list with colors for each annotation
  palletteOrder <- c("Paired", "Pastel2", "Dark2")
  anno_colors <- list()
  for (i in seq_len(ncol(annotation_df))) {
    if (i > length(palletteOrder)) break  # Limit palette selection
    unique_vals <- unique(annotation_df[, i])

    if (length(unique_vals) == 2) {
      colors_tmp <- c("navy", "orange")
      names(colors_tmp) <- unique_vals
    } else if (length(unique_vals) <= 8) {
      colors_tmp <- RColorBrewer::brewer.pal(n = length(unique_vals), name = palletteOrder[i])
      names(colors_tmp) <- unique_vals
    } else {
      next  # Skip if too many categories
    }

    anno_colors[[colnames(annotation_df)[i]]] <- colors_tmp
  }
  return(anno_colors)
}  # Currently not used

create_default_title_sc <- function(correlation_method, preprocessing){
    return(paste0(
      "Sample Correlation - ",
      correlation_method,"-",
      "-preprocessing: ",
      preprocessing
    ))
}

get_sample_correlation <- function(data, correlation_method){
  x <- as.matrix(assay(data))
  if(correlation_method == "kendall"){
    return(pcaPP::cor.fk(x = x))
  }
  if(correlation_method == "spearman"){
    x <- apply(x, 2, rank, na.last = "keep")
  }
  # cor() as one BLAS matrix product (far faster at many entities); an NA
  # column's correlations stay NA and the diagonal is 1, as in cor()
  x <- scale(x)
  cormat <- crossprod(x) / (nrow(x) - 1)
  diag(cormat) <- 1
  return(cormat)
}

custom_sample_annotation <- function(data, sample_annotations){
  # Create a Sample Annotation with Custom theme
  annotationDF <- as.data.frame(colData(data)[,sample_annotations,drop = F])
  annotation_colors <- assign_colors_sample_correlation(annotationDF)
  row_anno <- rowAnnotation(
    df = annotationDF, col = annotation_colors,
    # Parameters to mimick CUSTOM_THEME
    annotation_name_gp = gpar(fontsize = 15),
    annotation_legend_param = list(
      title_gp = gpar(fontsize = 15, fontface = "bold"),
      labels_gp = gpar(fontsize = 15)
    )
  )
  return(row_anno)
}

custom_heatmap <- function(cormat, title, correlation_method){
  # Create a custom heatmap
  heatmap_plot <- Heatmap(
    matrix = cormat,
    name = paste0("Correlation (",correlation_method,")"),
    column_title = title,
    cluster_rows = TRUE,
    cluster_columns = TRUE,
    clustering_distance_rows = correlation_method,
    clustering_distance_columns = correlation_method,
    show_row_names = TRUE,
    show_column_names = TRUE,
    show_column_dend = FALSE,
    # Parameters to mimick CUSTOM_THEME
    rect_gp = gpar(col = "black"),
    column_title_gp = gpar(fontsize = 17, fontface = "bold"),
    row_names_gp = gpar(fontsize = 15),
    column_names_gp = gpar(fontsize = 15),
    heatmap_legend_param = list(
      title_gp = gpar(fontsize = 15, fontface = "bold"),  # Legend title size and style
      labels_gp = gpar(fontsize = 15)                     # Legend text size
    )
  )
  return(heatmap_plot)
}
