### Data stages
# The data a module uses or its R code starts from:
#   "processed": the pre-processed data
#   "batch_corrected": the batch corrected data (the processed data without a
#     batch column; its R code needs parameters$preprocessing$batch_column)
#   "raw": the Selection before Pre-processing
DATA_STAGES <- c("processed", "batch_corrected", "raw")

# A stage of DATA_STAGES in words, e.g. "pre-processed data". A function, so
# that the R code of Single Entity can take it along to util.R.
data_stage_label <- function(stage){
  c(raw = "raw data", processed = "pre-processed data", batch_corrected = "batch corrected data")[[stage]]
}

### A Dataset's origin
# What "Add as Dataset" makes a Dataset of, fixed for its lifetime: the
# Selection (resolve_selection()) and the Upload it is of (upload_server()'s
# current()). A Dataset from another one ("New Dataset from this one") also
# has the other's Pre-processing controls to start with (`preprocessing`,
# preprocessing_server()'s settings(); NULL for none).
new_dataset_origin <- function(selection, upload, preprocessing = NULL){
  list(selection = selection, upload = upload, preprocessing = preprocessing)
}

# The lines a Dataset's report starts with: its Upload's, then its Selection's
dataset_report_lines <- function(origin){
  upload <- origin$upload
  c(
    upload$report,
    selection_report_lines(origin$selection, upload$raw, upload$omic_type, upload$organism)
  )
}

### Dataset handle
# What every module reads a Dataset through: its id and name (the registry's,
# dataset_name()) and a view of its run. `get(piece)` returns one piece of the
# Dataset's private state:
#   run: the last successful Pre-processing run (new_preprocessing_run()),
#     NULL before one and after a failed one
#   version: counts up on every change of the run, also to NULL; never reset
#   results: what the modules returned, by module
# Every accessor but id, name(), version() and results() is NULL without a run.
# dataset_server() reads the state from reactiveValues, fake_dataset() from a
# list.
dataset_handle <- function(id, name, get){
  run <- function() get("run")
  downloads <- dataset_downloads(name)
  list(
    id = id,
    name = function() name,
    omic_type = function() run()$omic_type,
    organism = function() run()$organism,
    # the data of a stage of DATA_STAGES; anything else is an error
    data = function(stage) run_data(run(), stage),
    processed = function() run_data(run()),
    # the DESeq2 object at `stage` (vst_DESeq only, NULL otherwise)
    deseq = function(stage = "processed") run_deseq(run(), stage),
    has_batch = function() !is.null(run()$params$batch_column),
    # the Selection the run pre-processed (resolve_selection()'s params)
    selection = function() run()$selection,
    # the run's options with batch_column (NULL for none)
    preprocessing = function() run()$params,
    version = function() get("version"),
    results = function() get("results"),
    # what the R-code download starts from (rcode_zip())
    code_context = function() code_context(run()),
    # the name of a download of this Dataset, download_name(module, ext,
    # item) with the Dataset's name
    download_name = downloads$name,
    # the "Save plot" download (plot_download(module, item, ext, save,
    # report_button)) named after this Dataset
    plot_download = downloads$plot,
    # the R-code download (downloadHandler) of `pipeline` of the module
    # `module` on this Dataset: params() are the module's params, stored
    # under its id (parameters$<module>);
    # the script starts from their data_stage (DATA_STAGES), "processed" for
    # modules without one (ML); `pipeline` may be a function giving it when
    # the download starts (Enrichment: ORA or GSEA); `extra_files` go into
    # the zip (rcode_zip())
    rcode_download = function(module, item = NULL, pipeline, params, extra_files = NULL){
      downloads$rcode(module, item, function(file){
        module_params <- params()
        rcode_zip(
          file, code_context(run()), if (is.function(pipeline)) pipeline() else pipeline,
          module, module_params,
          module_params$data_stage %||% "processed", extra_files
        )
      })
    },
    # an R-code download of the module `module` whose zip the module writes
    # itself (`write_zip(file)`, rcode_zip()), named after this Dataset
    custom_rcode_download = downloads$rcode
  )
}


### The Dataset's tabs
# hide_tabs() and show_tabs() act on the tabset "tabs" (dataset_ui()) of the
# Dataset whose dataset_server() calls them; showTab()/hideTab() add the
# Dataset's namespace.

# The analysis tabs of a Dataset: every tab of DATASET_TABS but
# Pre-processing
analysis_tabs <- function() setdiff(DATASET_TABS, "preprocessing")

# No analysis tabs: before a successful Pre-processing
hide_tabs <- function(){
  for (id in analysis_tabs()) hideTab(inputId = "tabs", target = id)
}

# The analysis tabs after a successful Pre-processing; Enrichment Analysis
# only for Transcriptomics.
show_tabs <- function(omic_type){
  for (id in analysis_tabs()) {
    if (id == "enrichment" && omic_type != "Transcriptomics") {
      hideTab(inputId = "tabs", target = id)
    } else {
      showTab(inputId = "tabs", target = id)
    }
  }
}


### Shared by the Datasets' header buttons and dialogs

# A button in the header of the Dataset `dataset_id` (element id
# <dataset_id>-<name>). The Datasets' scopes are made by the registry, which
# the module `module_id` reads, so the button sends that module's root input
# <module_id>-request with the Dataset's id instead of an input of its own.
dataset_request_button <- function(dataset_id, name, module_id, label, icon, class){
  tags$button(
    id = NS(dataset_id, name), type = "button",
    class = paste("btn btn-sm", class),
    onclick = sprintf(
      "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
      NS(module_id, "request"), dataset_id
    ),
    icon, label
  )
}

# The Datasets of `datasets` (the registry's datasets()) of the Upload `key`
# (upload_server()'s current()$key)
datasets_of_upload <- function(datasets, key){
  Filter(function(dataset) identical(dataset$origin$upload$key, key), datasets)
}
