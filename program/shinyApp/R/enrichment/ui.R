enrichment_geneset_ui <- function(
  id
){
  ns <- NS(id)
  id_wo_ns <- gsub(".*-", "", id)

  tabPanel(
    title = id_wo_ns,
    tabsetPanel(
      tabPanel(
        title = paste(id_wo_ns, " Enrichment"),
        plotOutput(outputId = ns("EnrichmentPlot")),
        textOutput(outputId = ns("EnrichmentFailure"), container = pre),
        splitLayout(
          style = "border: 1px solid silver:",
          cellWidths = c("70%", "30%"),
          NULL,
          div(
            style = "margin-top: 5px; margin-bottom: 5px;",
            actionButton(
              inputId = ns("only2Report"),
              label = "Send only to Report",
              class = "btn-info"
            )
          )
        ) %>% helper(type = "markdown", content = module_help("help", "downloads")),
        splitLayout(
          style = "border: 1px solid silver:",
          cellWidths = c("70%", "30%"),
          NULL,
          div(
            style = "margin-bottom: 5px;",
            downloadButton(
               outputId = ns("getR_Code"),
               label = "Get underlying R code and data",
               icon = icon("code")
            )
          )
        ),
        splitLayout(
          style = "border: 1px solid silver:", cellWidths = c("70%", "30%"),
          NULL,
          div(
            style = "display: flex; justify-content: flex-start; gap: 5px; margin-bottom: 5px;",
          downloadButton(
            outputId = ns("SavePlot"),
            label = "Save plot",
            class = "btn-info"
          ),
          clipboard_button(
            inputId = ns("copy_EnrichmentPlot"),
            plot_id = ns("EnrichmentPlot")
          )
        )
      ),
        splitLayout(
          style = "border: 1px solid silver:",
          cellWidths = c("70%", "30%"),
          NULL,
          radioGroupButtons(
            inputId = ns("file_ext"),
            label = "File Type:",
            choices = c(".png", ".tiff", ".svg", ".pdf"),
            selected = ".pdf"
          )
        ),
        splitLayout(
          style = "border: 1px solid silver:", cellWidths = c("50%", "50%"),
          cellArgs = list(style = "padding: 15px"),
          div(textAreaInput(
            inputId = ns("Notes"),
            label = "Notes:",
            placeholder = NOTES_PlACEHOLDER,
            width = "1000px"
          ) %>% helper(type = "markdown", content = module_help("help", "notes")),
          helpText(NOTES_HELP)),
          NULL
        ),
      ),
      tabPanel(
        title = paste(id_wo_ns, "Enrichment Table"),
        DT::dataTableOutput(outputId = ns("EnrichmentTable"))
      )
    )
  )
}


enrichment_sidebar_ui <- function(ns){
  sidebarPanel(
    id = ns("sidebar"),
    class = module_sidebar_class("enrichment"),
    uiOutput(outputId = ns("OrganismChoice_ui")) %>% helper(type = "markdown", content = module_help("enrichment", "options")),
    radioButtons(
      inputId = ns("ORA_or_GSE"),
      label = "Choose type of Analysis",
      choices = c("GeneSetEnrichment","OverRepresentation_Analysis"),
      selected = "GeneSetEnrichment"
    ),
    conditionalPanel(
      condition = sprintf("input['%s'] == 'GeneSetEnrichment'", ns("ORA_or_GSE")),
      selectInput(
        inputId = ns("ValueToAttach"),
        label = "Select the metric to sort the genes after",
        choices = list(
          "log fold change (LFC)" = "LFC",
          "absolute LFC" = "LFC_abs",
          "t-statistic value" = "statistic_value"
        )
      ),
      uiOutput(outputId = ns("sample_annotation_types_cmp_GSEA_ui")),
      uiOutput(outputId = ns("Groups2Compare_ref_GSEA_ui")),
      uiOutput(outputId = ns("Groups2Compare_treat_GSEA_ui")),
      uiOutput(outputId = ns("comparison_hint_ui")),
      uiOutput(outputId = ns("UseBatch_ui"))
    ),
    conditionalPanel(
      condition = sprintf("input['%s'] == 'OverRepresentation_Analysis'", ns("ORA_or_GSE")),
      selectInput(
        inputId = ns("GeneSet2Enrich"),
        label = "Choose a gene set to hand over to enrich",
        choices = c(
          "ProvidedGeneSet",
          "heatmap_genes"
        ),
        multiple = F
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'ProvidedGeneSet'", ns("GeneSet2Enrich")),
        shiny::fileInput(
          inputId = ns("UploadedGeneSet"),
          label = HTML('Select a file (.csv, 1 column, ENSEMBL, e.g. ENSMUSG....)<br/><a href="ExampleProvidedGeneSet.csv" download>Download example data</a></small>')
        )
      ),
      selectInput(
        inputId = ns("UniverseOfGene"),
        label = "Select an Universe for enrichment (default is clusterProfilers default",
        choices = c(
          "default",
          "after_pre_process",
          "before_pre_process"
        ),
        selected = "default"
      )
    ),
    selectInput(
      inputId = ns("GeneSetChoice"),
      label = "Choose sets to do enrichment for",
      choices = ENRICHMENT_GENE_SETS,
      multiple = T ,
      selected = c(
        "KEGG", "Hallmarks", "GO_CC"
      )
    ) %>% helper(type = "markdown", content = module_help("enrichment", "gene_sets")),
    selectInput(
        inputId = ns("test_correction"),
        label = "Test correction",
        choices = c(
          "None", "Bonferroni", "Benjamini-Hochberg", "Benjamini Yekutieli",
          "Holm", "Hommel", "Hochberg", "FDR"
        ),
        selected = "Benjamini-Hochberg"
    ),
    actionButton(
      inputId = ns("enrichmentGO"),
      label = "Get Enrichment Analysis",
      icon = icon("fas fa-mouse-pointer")
    ),
    hr(style = "border-top: 1px solid #000000;")
  )
}

enrichment_main_ui <- function(ns){
  mainPanel(
    id = ns("main_panel"),
    textOutput(outputId = ns("EnrichmentInfo"), container = pre),
    hidden(div(id = ns("enrichment_div"),
      # one tab per gene set
      do.call(tabsetPanel, c(
        list(id = ns("EnrichmentTabs")),
        lapply(ENRICHMENT_GENE_SETS, function(gene_set) enrichment_geneset_ui(ns(gene_set)))
      ))
    ))
  )
}

enrichment_ui <- function(id){
  ns <- NS(id)

  tabPanel(
    title = tagList(tags$span(module_tab_title("enrichment"))), 
    value = module_tab_value("enrichment"),
    fluid = TRUE,
    h4(module_title("enrichment")),
    #########################################
    # Enrichment
    #########################################
    enrichment_sidebar_ui(ns),
    enrichment_main_ui(ns),
  )
}
