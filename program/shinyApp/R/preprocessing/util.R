# preprocessing procedures

# The pre-processed data (one assay, named "processed") of `data` by
# `preprocessing_procedure`; for vst_DESeq also the DESeq2 object and the
# filtered counts the DESeq2 batch correction starts from.
preprocessing <- function(
    data,
    omic_type,
    preprocessing_procedure,
    preprocessing_filtering = NULL,
    deseq_factors = NULL,
    filter_threshold = 10,
    filter_threshold_samplewise = NULL,
    filter_samplesize = NULL,
    limma_intercept = NULL,
    limma_formula = NULL){
  print("Remove all entities which are constant over all samples")
  data <- data[rownames(data[which(apply(assay(data),1,sd) != 0),]),]
  # "none" and the filtering procedures stand for themselves, the others
  # filter by the option
  filtering <- if (preprocessing_procedure %in% c("none", "filterOnly", "filterPerSample")) {
    preprocessing_procedure
  } else {
    preprocessing_filtering
  }
  if (identical(filtering, "filterOnly")) {
    data <- prefiltering_user(data, filter_threshold = filter_threshold)
  }
  if (identical(filtering, "filterPerSample")) {
    data <- prefiltering_user(
      data,
      filter_threshold = NULL,
      filter_threshold_samplewise = filter_threshold_samplewise,
      filter_samplesize = filter_samplesize
    )
  }
  res <- switch(
    preprocessing_procedure,
    none = ,
    filterOnly = ,
    filterPerSample = list(data = data),
    # the filtered counts too, which the DESeq2 batch correction starts from
    vst_DESeq = c(deseq_processing(data, omic_type, deseq_factors), list(counts = data)),
    limma_voom = list(data = limma_voom_processing(data, limma_intercept, limma_formula)),
    TMM = list(data = tmm_proccessing(data)),
    simpleCenterScaling = list(data = simple_center_scaling(data)),
    Scaling_0_1 = ,
    pareto_scaling = list(data = scaling_normalisation(data, preprocessing_procedure)),
    log10 = ,
    ln = ,
    log2 = list(data = ln_normalisation(data, preprocessing_procedure)),
    stop("No valid Preprocessing procedure chosen")
  )
  assayNames(res$data) <- "processed"
  return(res)
}

prefiltering_user <- function(data,
                              filter_threshold = NULL,
                              filter_threshold_samplewise = NULL,
                              filter_samplesize = NULL){
  if(!is.null(filter_threshold)){
    print(paste0("Remove anything of rowCount <=",filter_threshold))
    return(data[which(rowSums(assay(data)) > filter_threshold),])
  } else{
    print(paste0("Remove anything of rowCount <=",filter_threshold_samplewise," in at least ",filter_samplesize," samples"))
    return(data[which(rowSums(assay(data) > filter_threshold_samplewise) >= filter_samplesize),])
  }
}

simple_center_scaling <- function(data){
  # Center and scale the data
  processedData <- as.data.frame(t(scale(
    x = as.data.frame(t(as.data.frame(assay(data)))),
    scale = T,
    center = T
  )))
  assay(data) <- processedData
  return(data)
}


scaling_normalisation <- function(data, scaling_procedure){
  # Center and scale the data

  # scaling functions
  fun_scale <- function(x){
    return((x-min(x))/(max(x)-min(x)))
  }
  fun_pareto <- function(x){
    return((x-mean(x))/sqrt(var(x)))
  }
  scaling_function <- ifelse(scaling_procedure == "Scaling_0_1", fun_scale, fun_pareto)
  processedData <- as.data.frame(t(apply(
    X = assay(data),
    MARGIN = 1,
    FUN = scaling_function
  )))
  assay(data) <- processedData
  return(data)
}


ln_normalisation <- function(data, logarithm_procedure){
  # Center and scale the data
  if(logarithm_procedure == "log10")
  {
    logarithm <- log10
  }
  else if(logarithm_procedure == "log2")
  {
    logarithm <- log2
  }
  else
  {
    logarithm <- log
  }

  # log the data and always add 1 to avoid -Inf
  processedData <- as.data.frame(logarithm(as.data.frame(assay(data)) + 1))
  assay(data) <- processedData
  return(data)
}


deseq_processing <- function(
  data, omic_type, deseq_factors
){
  # --- Sanity checks ---
  if(nrow(data) < 100){
    stop(
      "The number of entities is too low for a DESeq2 analysis. Please select at least 100 entities."
    )
  }
  if (omic_type != "Transcriptomics"){
    stop(
      "DESeq2 is only available for Transcriptomics data."
    )
  }
  if(length(deseq_factors) <= 0){
    stop(
      "Please select at least one factor for the DESeq2 analysis."
    )
  }

  # --- DESeq2 preprocessing ---
  design_formula <- paste("~", paste(deseq_factors, collapse = " + "))
  # turn each factor into a factor
  for(i in deseq_factors){
    colData(data)[,i] <- as.factor(colData(data)[,i])
  }
  print(design_formula)

  dds <- DESeq2::DESeqDataSetFromMatrix(
    countData = assay(data),
    colData = colData(data),
    design = as.formula(design_formula)
    )

  de_seq_result <- DESeq2::DESeq(dds)
  dds_vst <- vst(
    object = de_seq_result,
    blind = TRUE
  )
  assay(data) <- as.data.frame(assay(dds_vst))
  return(list(
    data = data,
    DESeq_obj = de_seq_result
  ))
}

limma_voom_processing <- function(data, limma_intercept, limma_formula){
  if(length(limma_formula) <= 0){
    stop(
      "Please select at least one factor for the limma voom design.",
      class = "InvalidInputError"
    )
  }
  # limma-voom
  limma_concat <- paste0(limma_formula, collapse = "+")
  if(limma_intercept){
    design_factors <- paste0("~",limma_concat)
  }else{
    design_factors <- paste0("~0+", limma_concat)
  }
  design_mat <- model.matrix(as.formula(design_factors), data = colData(data))
  data_voom <- limma::voom(
    counts = assay(data),
    design = design_mat,
    plot = FALSE
  )
  assay(data) <- as.data.frame(data_voom$E)
  return(data)
}

tmm_proccessing <- function(data){
  # TMM normalization
  # Create DGEList object
  dge <- edgeR::DGEList(counts = assay(data))
  # TODO visulaize norn factor distribution
  dge_norm <- edgeR::calcNormFactors(dge, method ="TMM")
  # counts per millio
  tmm_counts <- edgeR::cpm(dge_norm, normalized.lib.sizes = TRUE)
  assay(data) <- as.data.frame(tmm_counts)
  return(data)
}

# ComBat on `data` by `batch_column` (NULL for none). DESeq2 redoes its run
# with the batch column as an extra factor, starting from `counts`, the
# filtered counts preprocessing() returns.
batch_correction <- function(
  data, preprocessing_procedure, batch_column = NULL, deseq_factors = NULL, omic_type = NULL,
  counts = NULL
){
  if (is.null(batch_column)){
    return(list(
      data = NULL
    ))
  }
  batch_res <- list()
  if(preprocessing_procedure == "vst_DESeq"){
    batch_res <- deseq_processing(
      data = counts,
      omic_type = omic_type,
      deseq_factors = c(deseq_factors, batch_column)
    )
    data <- batch_res$data
  }
  assay(data) <- sva::ComBat(
    dat = assay(data),
    batch = as.factor(colData(data)[,batch_column])
  )
  # only use complete cases
  data <- data[complete.cases(assay(data)),]
  # also after DESeq2, which started again from the counts (the Upload's
  # assay name)
  assayNames(data) <- "processed"
  batch_res$data <- data
  return(batch_res)
}

# The Shapiro-Wilk p-value of `x`; NA where the test is not possible (fewer
# than 3 or more than 5000 values, or all identical)
shapiro_p_value <- function(x){
  tryCatch(shapiro.test(x)$p.value, error = function(e) NA_real_)
}

add_normality_test <- function(data){
  data2test <- assay(data)
  # Get feature names (e.g., genes)
  feature_names <- rownames(data2test)

  # Function to perform the Shapiro-Wilk test per feature (row)
  normality_test <- data.frame(
    entity = feature_names,
    p_value_shapiro = apply(data2test, 1, shapiro_p_value)
  )

  # Apply multiple testing correction
  normality_test <- normality_test %>%
    mutate(
      p_adjusted_shapiro_FDR = p.adjust(p_value_shapiro, method = "fdr")
    )

  return(normality_test)
}


# Plain functions behind the Pre-processing controls and the run. They take
# the selected SummarizedExperiment and the chosen options, never `input`
# or `output`.

# Procedures offered for a processing type, and whether a filtering choice is
# offered in front of them.
procedure_choices <- function(processing_type){
  procedures <- switch(processing_type,
    "No pre-processing" = c("No pre-processing" = "none"),
    "Filtering" = c("global Filtering" = "filterOnly",
                    "sample-wise Filtering" = "filterPerSample"),
    "Omic-Specific" = c("DESeq2" = "vst_DESeq",
                        "limma voom" = "limma_voom",
                        "TMM" = "TMM"),
    "Log-Based" = c("log10" = "log10", "log2" = "log2", "Natural logarithm" = "ln"),
    "Miscellaneous" = c("Pareto scaling" = "pareto_scaling",
                        "Centering & Scaling" = "simpleCenterScaling",
                        "Scaling 0-1" = "Scaling_0_1")
  )
  list(
    procedures = procedures,
    filtering = !any(procedures %in% c("none", "filterOnly", "filterPerSample"))
  )
}

# The filtering a run does: the procedure itself for "filterOnly" and
# "filterPerSample", none for "none", else the filtering chosen in front of
# the procedure. The filtering input keeps its value while hidden, so it only
# counts where preprocessing() uses it.
applied_filtering <- function(procedure, filtering){
  if (procedure %in% c("filterOnly", "filterPerSample")) return(procedure)
  if (procedure == "none" || is.null(filtering)) return("none")
  filtering
}

# The filter inputs shown for a procedure and the filtering in front of it:
# NULL, global (threshold) or sample-wise (threshold, sample count up to
# n_samples). The threshold defaults to 10 for Transcriptomics, else 0.
filter_inputs <- function(procedure, filtering, omic_type, n_samples){
  kind <- applied_filtering(procedure, filtering)
  threshold <- ifelse(omic_type == "Transcriptomics", 10, 0)
  if (kind == "filterOnly") {
    return(list(kind = "global", threshold = threshold))
  }
  if (kind == "filterPerSample") {
    return(list(
      kind = "samplewise", threshold = threshold, samplesize = 3, max_samplesize = n_samples
    ))
  }
  NULL
}

# The choices of the control "Choose Processing Type"; procedure_choices()
# gives each one's procedures
PROCESSING_TYPES <- c(
  "No pre-processing", "Filtering", "Omic-Specific", "Log-Based", "Miscellaneous"
)

# The Pre-processing controls by input id: what a Dataset from another one
# starts with (preprocessing_server()'s settings())
PREPROCESSING_SETTINGS <- c(
  "processing_type", "preprocessing_procedure", "preprocessing_filtering",
  "filter_threshold", "filter_threshold_samplewise", "filter_samplesize",
  "deseq_factors", "limma_intercept", "limma_formula", "batch_column",
  "violin_color"
)

# Batch-column choices: "NULL" for none (the run turns it into NULL) and the
# sample annotation columns with repeated values; for DESeq2 without its
# design factors.
batch_column_choices <- function(data, procedure = NULL, deseq_factors = NULL){
  annotation <- colData(data)
  columns <- colnames(annotation)
  columns <- columns[sapply(columns, function(col) {
    length(unique(annotation[[col]])) < nrow(annotation)
  })]
  if (isTRUE(procedure == "vst_DESeq")) {
    columns <- columns[!columns %in% c(deseq_factors)]
  }
  c("NULL", columns)
}

# The design inputs of DESeq2 (factors) and limma voom (formula): the sample
# annotation columns and the default choice; NULL for other procedures.
design_inputs <- function(data, procedure){
  columns <- colnames(colData(data))
  if (procedure == "vst_DESeq") {
    return(list(kind = "deseq", choices = columns, selected = "condition"))
  }
  if (procedure == "limma_voom") {
    return(list(kind = "limma", choices = columns, selected = columns[1]))
  }
  NULL
}

# Runs `expr` and collects its console output and its warnings and messages
# (prefixed "Warning:" / "Message:") instead of showing them.
capture_run <- function(expr){
  warnings_output <- character(0)
  console_output <- capture.output({
    value <- withCallingHandlers(
      expr,
      warning = function(w) {
        warnings_output <<- c(warnings_output, paste("Warning:", conditionMessage(w)))
        invokeRestart("muffleWarning")
      },
      message = function(m) {
        warnings_output <<- c(warnings_output, paste("Message:", conditionMessage(m)))
        invokeRestart("muffleMessage")
      }
    )
  }, type = "output")
  list(value = value, console = console_output, warnings = warnings_output)
}

# Runs `expr`; an error in it is signalled again with `class` added.
with_error_class <- function(class, expr){
  tryCatch(expr, error = function(e) {
    class(e) <- c(class, class(e))
    stop(e)
  })
}

# The whole Pre-processing of the selected data: preprocessing() with
# `options`, incomplete rows removed, batch correction by `batch_column`
# (NULL for none), normality test per entity added to rowData.
# `options` are named like the arguments of preprocessing(), which is also how
# the Dataset's preprocessing() holds them for the R code; an absent or NULL
# option takes preprocessing()'s default, as in the R code.
# Returns
#   data: the objects by stage of DATA_STAGES: raw (`data`), processed and
#     batch_corrected (the processed object without a batch column)
#   deseq: the DESeq2 objects (vst_DESeq only, else NULL) at processed and
#     batch_corrected, as for data
#   n_processed: the number of rows before incomplete ones were removed
#   console_output, warnings
# Read data and deseq with run_data() and run_deseq(). A failed batch correction signals a "batch_error", anything else
# a plain error; entities the normality test is not possible for get NA.
run_preprocessing <- function(data, omic_type, options, batch_column = NULL){
  procedure <- options$preprocessing_procedure
  print(paste0("Do chosen Preprocessing:", procedure))
  # data by name, so an error's call doesn't carry the whole object
  preprocess_res <- do.call(
    "preprocessing",
    c(list(data = quote(data), omic_type = omic_type), Filter(Negate(is.null), options))
  )
  processed <- preprocess_res$data
  if (nrow(processed) == 0) {
    stop(
      "No entities left after pre-processing. Please change your selection and pre-processing options. Maybe your filtering is too harsh?",
      call. = FALSE
    )
  }
  complete <- processed[complete.cases(assay(processed)), ]

  batch <- capture_run(with_error_class("batch_error", batch_correction(
    data = complete,
    counts = preprocess_res$counts,
    preprocessing_procedure = procedure,
    batch_column = batch_column,
    deseq_factors = options$deseq_factors,
    omic_type = omic_type
  )))

  normality <- capture_run({
    norm_res <- add_normality_test(complete)
    rowData(complete) <- cbind(
      rowData(complete), norm_res[rownames(complete), c("p_value_shapiro", "p_adjusted_shapiro_FDR")]
    )
    complete
  })

  list(
    data = list(
      raw = data,
      processed = normality$value,
      batch_corrected = batch$value$data %||% normality$value
    ),
    deseq = list(
      processed = preprocess_res$DESeq_obj,
      batch_corrected = batch$value$DESeq_obj %||% preprocess_res$DESeq_obj
    ),
    n_processed = nrow(processed),
    console_output = c(batch$console, normality$console),
    warnings = c(batch$warnings, normality$warnings)
  )
}

# A Pre-processing run as preprocessing_server() returns it and the Dataset
# keeps it: the data and DESeq2 objects of run_preprocessing()'s result `res`
# (read them with run_data() and run_deseq()) for `options` (named like the
# arguments of preprocessing()) and `batch_column` (NULL for none), with
#   selection: the params of the Selection it pre-processed
#     (resolve_selection()); its data is the run's "raw" stage
#   raw, omic_type, organism: its Upload's whole raw data, omic type and
#     organism (NULL without a gene annotation)
#   run: numbers the run, so that a repeated run is a change
new_preprocessing_run <- function(res, options, batch_column, selection, raw, omic_type, organism, run){
  list(
    data = res$data,
    deseq = res$deseq,
    params = c(options, list(batch_column = batch_column)),
    selection = selection$params,
    raw = raw,
    omic_type = omic_type,
    organism = organism,
    run = run
  )
}

# The data of a run (or of run_preprocessing()'s result) at `stage`, one of
# DATA_STAGES; anything else is an error. NULL without a run.
run_data <- function(run, stage = "processed"){
  stopifnot(length(stage) == 1, stage %in% DATA_STAGES)
  run$data[[stage]]
}

# A run's DESeq2 object (vst_DESeq runs only, NULL otherwise) at `stage`,
# "processed" or "batch_corrected"; there is none of the raw data.
run_deseq <- function(run, stage = "processed"){
  stopifnot(length(stage) == 1, stage %in% c("processed", "batch_corrected"))
  run$deseq[[stage]]
}

# The summary's normality section (HTML) for `normality`, one row per entity
# with p_value_shapiro and p_adjusted_shapiro_FDR (NA where the test was not
# possible), measured in `n_samples` samples.
normality_summary <- function(normality, n_samples){
  n_untested <- sum(is.na(normality$p_value_shapiro))
  not_possible <- "needs 3 to 5000 values that are not all identical"
  results <- if (n_untested == nrow(normality)) {
    paste0(
      "<br>The normality test was not possible: each entity ", not_possible,
      if (n_samples < 3 || n_samples > 5000) paste0(" (here: ", n_samples, " samples)"),
      "."
    )
  } else {
    paste0(
      "<br>Number of entities with p-value < 0.05: ", sum(normality$p_value_shapiro < 0.05, na.rm = TRUE), "/", nrow(normality),
      "<br>Number of entities with adj. p-value < 0.05: ", sum(normality$p_adjusted_shapiro_FDR < 0.05, na.rm = TRUE), "/", nrow(normality),
      if (n_untested > 0) paste0(
        "<br>Normality test not possible for ", n_untested,
        if (n_untested == 1) " entity" else " entities", " (it ", not_possible, ")."
      ),
      "<br>If p < 0.05 the normality assumption is violated.",
      "<br>For small sample size this test is not reliable."
    )
  }
  paste0(
    "<br>Overview normality testing (Shapiro-Wilk test) for each entity: ",
    results,
    "<br>(See <a href=https://pmc.ncbi.nlm.nih.gov/articles/PMC6350423/#sec1-7:~:text=Why%20to%20test%20the%20normality%20of%20data' target='_blank'>Why test the normality of data?</a>)"
  )
}

# The summary shown after a run (HTML) of `procedure`, including the
# normality test counts from the rowData of `data`.
preprocessing_summary <- function(raw_dim, data, procedure, warnings){
  num_batches <- NA
  batch_message <- grep("Message: Found\\d+batches", warnings, value = TRUE)
  if (length(batch_message) > 0) {
    num_batches <- sub(".*Message: Found(\\d+)batches.*", "\\1", batch_message[1])
  }
  paste0(
    "The raw data has dimensions: ",
    paste0(raw_dim, collapse = ", "),
    "<br>The processed data has dimensions: ",
    paste0(dim(data), collapse = ", "),
    "<br>", if (!is.na(num_batches)) paste0("Number of Batches found: ", num_batches) else "",
    "<br>", if (procedure %in% c("log10", "log2", "ln")) "logX(data+1) is done" else "",
    "<br>", "See help for details",
    "<br>", ifelse(any(as.data.frame(assay(data)) < 0), "Be aware that processed data has negative values!", ""), ## IS THAT TRUE??
    "<br>",
    normality_summary(rowData(data), ncol(data))
  )
}

# The report's log lines for a run, from the options as the Dataset's
# preprocessing() holds them (see run_preprocessing()) and the dimensions of
# the processed data.
preprocessing_log_lines <- function(params, data_dim){
  procedure <- params$preprocessing_procedure
  filtering <- switch(applied_filtering(procedure, params$preprocessing_filtering),
    "filterOnly" = paste0("global, sum across all samples > ", params$filter_threshold),
    "filterPerSample" = paste0(
      "sample-wise, > ", params$filter_threshold_samplewise,
      " in at least ", params$filter_samplesize, " samples"
    ),
    "none"
  )
  if (procedure == "vst_DESeq") {
    procedure <- paste0(procedure, " ~ ", paste(params$deseq_factors, collapse = " + "))
  }
  module_report_line("preprocessing", c(
    "Always done: removal of all entities which are constant over all samples",
    paste0("Filtering: ", filtering),
    paste0("Procedure: ", procedure),
    if (!is.null(params$batch_column)) paste0("Batch Effect Correction: ", params$batch_column),
    paste0("The resulting dimensions are: ", paste0(data_dim, collapse = ", "))
  ))
}
