### Dataset module server
# One Dataset of the session (dataset_registry() adds and removes it), named
# `name`: a handle whose accessors show the Dataset's Pre-processing run of
# its origin (new_dataset_origin(), fixed for its lifetime). A successful run
# replaces the run, a failed one removes it.
# Runs the Dataset's Pre-processing and the analysis modules (ML, Sample
# Correlation, Single Entity, PCA, Heatmap, Enrichment and Differential
# Analysis) in the Dataset's namespace; what the analysis modules return is in
# results(), by module. Each writes its report lines into the Dataset's folder
# (report_dir(), made by the registry). Shows its analysis tabs while it is
# pre-processed. Its header shows the open tab's title, e.g. "III. PCA".
# Returns list(handle, settings): the Dataset handle (dataset_handle()) and
# its Pre-processing controls (preprocessing_server()'s settings()), what a
# Dataset from this one starts with
dataset_server <- function(id, name, origin){
  moduleServer(id, function(input, output, session){
    ds <- reactiveValues(run = NULL, version = 0, results = list())

    output$tab_title <- renderText(module_tab_title(input$tabs %||% DATASET_TABS[1]))

    # its UI is the Dataset's "I. Pre-processing" tab
    preprocessing <- preprocessing_server("preprocessing", origin = origin, downloads = dataset_downloads(name))

    # every change of the Dataset goes through here: the modules' results are
    # of the old run, and the new version tells the modules to clear
    set_run <- function(run){
      ds$run <- run
      ds$results <- list()
      ds$version <- ds$version + 1
    }

    observeEvent(preprocessing$failed(), set_run(NULL))
    observeEvent(preprocessing$result(), set_run(preprocessing$result()))

    handle <- dataset_handle(id, name, function(piece) ds[[piece]])

    # the analysis tabs show while the Dataset is pre-processed; the version
    # changes once per run or clear, not on every change of the controls
    # (version 0 at the start hides them, so the Dataset's tab must exist
    # before dataset_server() starts)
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

    list(handle = handle, settings = preprocessing$settings)
  })
}
