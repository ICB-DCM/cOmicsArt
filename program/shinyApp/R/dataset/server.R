### Dataset module server
# Dataset 1 of the single-Dataset app: one long-lived handle whose accessors
# show the Dataset's Pre-processing run. A successful run replaces it; an
# "Add as Dataset", failed run, new Upload, Clear or gene annotation removes
# it.
# Arguments:
#   upload: the return of upload_server()
#   selection: the Dataset's Selection: `selected`, a reactive with
#     the Selection (resolve_selection()) fixed on "Add as Dataset", NULL
#     without one; `added`, a reactive that changes on each "Add as
#     Dataset"
# Runs the Dataset's Pre-processing of the Selection and the analysis modules
# (ML, Sample Correlation, Single Entity, PCA, Heatmap, Enrichment and
# Differential Analysis) in the Dataset's namespace; what the analysis modules
# return is in results(), by module. Each writes its report lines into the
# Dataset's folder (report_dir()), which the app creates (create_dataset_dir()).
# Shows its analysis tabs while it is pre-processed and opens its
# Pre-processing tab on "Add as Dataset".
# Returns the Dataset handle (dataset_handle())
dataset_server <- function(id, upload, selection){
  moduleServer(id, function(input, output, session){
    ds <- reactiveValues(run = NULL, version = 0, results = list())

    # its UI is the Dataset's "I. Pre-processing" tab
    preprocessing <- preprocessing_server(
      "preprocessing",
      upload = upload$raw,
      omic_type = upload$omic_type,
      selected = selection$selected,
      selection_added = selection$added,
      upload_done = upload$done,
      organism = upload$organism
    )

    # every change of the Dataset goes through here: the modules' results are
    # of the old run, and the new version tells the modules to clear
    set_run <- function(run){
      ds$run <- run
      ds$results <- list()
      ds$version <- ds$version + 1
    }

    observeEvent(upload$done(), set_run(NULL))
    observeEvent(upload$cleared(), set_run(NULL))
    observeEvent(upload$annotated(), set_run(NULL))
    # "Add as Dataset" opens the Dataset's Pre-processing tab
    observeEvent(selection$added(), {
      set_run(NULL)
      updateTabsetPanel(session, "tabs", selected = "preprocessing")
    })
    observeEvent(preprocessing$failed(), set_run(NULL))
    observeEvent(preprocessing$result(), set_run(preprocessing$result()))

    handle <- dataset_handle(id, function(name) ds[[name]])

    # the analysis tabs show while the Dataset is pre-processed; the version
    # changes once per new Dataset, run or clear, not on every change of the
    # controls (version 0 at the start hides them)
    observeEvent(ds$version, {
      if (is.null(handle$processed())) hide_tabs() else show_tabs(handle$omic_type())
    })

    # Analysis modules; each returns a reactive with its results on the
    # current version (NULL or empty when there are none), kept in
    # results()[[name]]
    collect <- function(name, returned){
      observeEvent(returned(), {
        results <- ds$results
        results[[name]] <- if (length(returned())) returned()
        ds$results <- results
      }, ignoreNULL = FALSE)
    }
    collect("ml", ml_server("ml", handle))
    collect("sample_correlation", sample_correlation_server("sample_correlation", handle))
    collect("single_entity", single_entity_server("single_entity", handle))
    collect("pca", pca_server("pca", handle))
    collect("heatmap", heatmap_server("heatmap", handle))
    collect("differential", differential_server("differential", handle))
    # reads the genes the Heatmap saved from results()$heatmap
    collect("enrichment", enrichment_server("enrichment", handle))

    handle
  })
}
