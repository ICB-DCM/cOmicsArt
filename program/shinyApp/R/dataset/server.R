### Dataset module server
# Dataset 1 of the single-Dataset app: one long-lived handle whose accessors
# show the Dataset's Pre-processing run. The Dataset owns its origin
# (new_dataset_origin()), its folder and its tab in the app's top-level
# tabset "tabsetPanel1":
#   - "Add as Dataset" makes it of a new origin: a new folder whose report
#     starts with the Upload's and the Selection's lines, its tab shown and
#     opened on Pre-processing, no run;
#   - a new Upload, Clear or gene annotation drops it: no origin, no folder,
#     its tab hidden (its Selection is of the old data);
#   - a successful run replaces the run, a failed one removes it.
# Arguments:
#   upload: the return of upload_server(); only its events are read
#   add: reactive, the origin of each "Add as Dataset" (new_dataset_origin())
# Runs the Dataset's Pre-processing of its origin and the analysis modules
# (ML, Sample Correlation, Single Entity, PCA, Heatmap, Enrichment and
# Differential Analysis) in the Dataset's namespace; what the analysis modules
# return is in results(), by module. Each writes its report lines into the
# Dataset's folder (report_dir()). Shows its analysis tabs while it is
# pre-processed.
# Returns the Dataset handle (dataset_handle())
dataset_server <- function(id, upload, add){
  moduleServer(id, function(input, output, session){
    ds <- reactiveValues(origin = NULL, run = NULL, version = 0, results = list())

    # its UI is the Dataset's "I. Pre-processing" tab
    preprocessing <- preprocessing_server("preprocessing", origin = reactive(ds$origin))

    # every change of the Dataset goes through here: the modules' results are
    # of the old run, and the new version tells the modules to clear
    set_run <- function(run){
      ds$run <- run
      ds$results <- list()
      ds$version <- ds$version + 1
    }

    # the Dataset's tab is in the app's top-level tabset, outside its namespace
    app <- session$rootScope()
    observeEvent(add(), {
      origin <- add()
      create_dataset_dir(session, id, dataset_report_lines(origin))
      ds$origin <- origin
      showTab(inputId = "tabsetPanel1", target = id, select = TRUE, session = app)
      updateTabsetPanel(session, "tabs", selected = "preprocessing")
    })
    observeEvent(c(upload$done(), upload$cleared(), upload$annotated()), {
      ds$origin <- NULL
      remove_dataset_dir(session, id)
      hideTab(inputId = "tabsetPanel1", target = id, session = app)
    })
    # a new origin or none: no run
    observeEvent(ds$origin, set_run(NULL), ignoreNULL = FALSE, ignoreInit = TRUE)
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
