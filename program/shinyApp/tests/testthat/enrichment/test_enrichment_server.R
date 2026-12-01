# tests for Enrichment on the Dataset handle (issue 34)
colData <- SummarizedExperiment::colData
rowData <- SummarizedExperiment::rowData

HUMAN <- "Human genes (GRCh38.p14)"
# the Transcriptomics test Dataset (airway, human, with Entrez IDs) with an
# organism from its Upload; `heatmap_genes` are the genes the Heatmap saved
# (results()$heatmap$gene_list), NULL for none
human_dataset <- function(heatmap_genes = NULL){
  handle <- fake_dataset("Transcriptomics", "TMM")
  handle$organism <- function() HUMAN
  handle$results <- function() list(heatmap = list(gene_list = heatmap_genes))
  handle
}
# 300 genes as the Heatmap would save them (Ensembl IDs)
saved_genes <- function() head(rownames(isolate(fake_dataset("Transcriptomics", "TMM")$processed())), 300)
# the Heatmap of a changeable_dataset() saves `genes`
save_heatmap_genes <- function(ds, genes) ds$state$results <- list(heatmap = list(gene_list = genes))
ORA_HALLMARKS <- list(
  organism_choice_ea = HUMAN,
  ORA_or_GSE = "OverRepresentation_Analysis",
  GeneSet2Enrich = "heatmap_genes",
  GeneSetChoice = "Hallmarks",
  test_correction = "Benjamini-Hochberg"
)
start_enrichment <- function(session, inputs, go = 1){
  do.call(session$setInputs, inputs)
  session$setInputs(enrichmentGO = go)
}
# replaces `name` where the module finds it, for the rest of the test;
# returns a function giving the arguments of every call
mock_analysis <- function(name, value = list(EnrichmentRes_Hallmarks = NULL), env = parent.frame()){
  calls <- list()
  module_env <- environment(enrichment_server)
  original <- get(name, envir = module_env)
  assign(name, function(...) { calls[[length(calls) + 1]] <<- list(...); value }, envir = module_env)
  withr::defer(assign(name, original, envir = module_env), envir = env)
  function() calls
}

# a run writes report lines into www/<token>/Report.md, which the tests do not
# have: record them instead, for this file
REPORT_LINES <- new.env()
local({
  module_env <- environment(enrichment_server)
  original <- get("fun_LogIt", envir = module_env)
  assign("fun_LogIt", function(session, message = "", ...) {
    REPORT_LINES$lines <- c(REPORT_LINES$lines, paste(message, collapse = "\n"))
    NULL
  }, envir = module_env)
  withr::defer(assign("fun_LogIt", original, envir = module_env), envir = teardown_env())
})

test_that("the organism picker preselects the Upload's organism", {
  ds <- human_dataset()
  testServer(enrichment_server, args = list(dataset = ds), {
    session$flushReact()
    expect_match(as.character(output$OrganismChoice_ui$html), sprintf('<option value="%s" selected>', HUMAN), fixed = TRUE)
  })
  unknown <- fake_dataset("Transcriptomics", "TMM")
  testServer(enrichment_server, args = list(dataset = unknown), {
    session$flushReact()
    expect_match(as.character(output$OrganismChoice_ui$html), '<option value="Mouse genes (GRCm39)" selected>', fixed = TRUE)
  })
})

test_that("ORA on the Heatmap's genes returns the Hallmarks result with its parameters and the version", {
  ds <- human_dataset(saved_genes())
  testServer(enrichment_server, args = list(dataset = ds), {
    expect_null(session$returned())
    start_enrichment(session, ORA_HALLMARKS)
    res <- session$returned()
    expect_named(res$results, "Hallmarks")
    expect_s4_class(res$results$Hallmarks, "enrichResult")
    expect_equal(res$params$ora_or_gse, "OverRepresentation_Analysis")
    expect_equal(res$params$heatmap_genes, saved_genes())
    expect_equal(res$params$organism, HUMAN)
    # every gene set, TRUE for the picked ones
    expect_named(res$params$enrichments2do, ENRICHMENT_GENE_SETS)
    expect_equal(names(which(unlist(res$params$enrichments2do))), "Hallmarks")
    expect_equal(res$params$UniverseOfGene, "default")
    expect_null(res$params$universe)
    expect_true("universe" %in% names(res$params))
    expect_equal(res$version, 2)
  })
})

test_that("ORA on Heatmap genes without saved genes shows the error and returns nothing", {
  ds <- human_dataset()
  testServer(enrichment_server, args = list(dataset = ds), {
    start_enrichment(session, ORA_HALLMARKS)
    expect_null(session$returned())
  })
})

test_that("'Go' without a gene set shows the error and runs nothing", {
  ds <- human_dataset(heatmap_genes = c("ENSG00000141510", "ENSG00000146648"))
  ora <- mock_analysis("over_representation_analysis")
  testServer(enrichment_server, args = list(dataset = ds), {
    no_gene_set <- ORA_HALLMARKS[names(ORA_HALLMARKS) != "GeneSetChoice"]
    start_enrichment(session, no_gene_set)
    expect_null(session$returned())
    expect_length(ora(), 0)
  })
})

test_that("the run uses the analysis type chosen when 'Go' is pressed", {
  ds <- human_dataset(saved_genes())
  ora <- mock_analysis("over_representation_analysis")
  gsea <- mock_analysis("gene_set_enrichment")
  testServer(enrichment_server, args = list(dataset = ds), {
    start_enrichment(session, ORA_HALLMARKS)
    expect_equal(session$returned()$params$ora_or_gse, "OverRepresentation_Analysis")
    session$setInputs(
      ORA_or_GSE = "GeneSetEnrichment", ValueToAttach = "LFC",
      sample_annotation_types_cmp_GSEA = "condition",
      Groups2Compare_ref_GSEA = "untrt", Groups2Compare_treat_GSEA = "trt"
    )
    session$setInputs(enrichmentGO = 2)
    expect_equal(session$returned()$params$ora_or_gse, "GeneSetEnrichment")
    expect_length(ora(), 1)
    expect_length(gsea(), 1)
  })
})

test_that("two runs compute twice, not more", {
  ds <- human_dataset(saved_genes())
  ora <- mock_analysis("over_representation_analysis")
  testServer(enrichment_server, args = list(dataset = ds), {
    start_enrichment(session, ORA_HALLMARKS)
    session$setInputs(enrichmentGO = 2)
    session$setInputs(enrichmentGO = 3)
    expect_length(ora(), 3)
  })
})

test_that("the universe is the processed data's or the Selection's genes", {
  ds <- human_dataset(saved_genes())
  ora <- mock_analysis("over_representation_analysis")
  testServer(enrichment_server, args = list(dataset = ds), {
    start_enrichment(session, c(ORA_HALLMARKS, list(UniverseOfGene = "after_pre_process")))
    expect_equal(ora()[[1]]$universe, rownames(ds$processed()))
    session$setInputs(UniverseOfGene = "before_pre_process")
    session$setInputs(enrichmentGO = 2)
    expect_equal(ora()[[2]]$universe, rownames(ds$data("raw")))
    expect_equal(session$returned()$params$universe, rownames(ds$data("raw")))
    session$setInputs(UniverseOfGene = "default")
    session$setInputs(enrichmentGO = 3)
    expect_null(ora()[[3]]$universe)
  })
})

test_that("a new Dataset version clears the result", {
  ds <- changeable_dataset("Transcriptomics")
  ora <- mock_analysis("over_representation_analysis")
  save_heatmap_genes(ds, head(rownames(isolate(ds$handle$processed())), 50))
  testServer(enrichment_server, args = list(dataset = ds$handle), {
    start_enrichment(session, ORA_HALLMARKS)
    expect_false(is.null(session$returned()))
    ds$state$version <- 3
    session$flushReact()
    expect_null(session$returned())
  })
})

test_that("the R-code zip of a gene set carries the Enrichment parameters", {
  ds <- human_dataset(saved_genes())
  testServer(enrichment_server, args = list(dataset = ds), {
    start_enrichment(session, ORA_HALLMARKS)
    par <- rcode_parameters(output$`Hallmarks-getR_Code`)
    expect_equal(par$enrichment$enrich_set, "Hallmarks")
    expect_equal(par$enrichment$ora_or_gse, "OverRepresentation_Analysis")
    expect_equal(par$enrichment$organism, HUMAN)
    expect_equal(par$preprocessing$preprocessing_procedure, "TMM")
  })
})

test_that("Enrichment reads the Heatmap's saved genes from dataset_server()'s results() and is collected as results()$enrichment", {
  tmm <- list(preprocessing_procedure = "TMM", preprocessing_filtering = "filterOnly", filter_threshold = 0)
  local_fake_preprocessing()
  testServer(dataset_server, args = dataset_args(), {
    run_all <- preprocessing_run(
      resolve_selection(test_data("Transcriptomics"), list()), "Transcriptomics", tmm, organism = HUMAN
    )
    preprocessing$result(run_all)
    session$flushReact()
    handle <- session$returned$handle
    # a Heatmap of the top 300 genes, saved by their Ensembl IDs
    groups <- unique(colData(handle$processed())$condition)
    session$setInputs(
      "heatmap-row_selection_options" = "Top K", "heatmap-TopK" = 300, "heatmap-TopK_order" = "LogFoldChange",
      "heatmap-sample_annotation_types_cmp_heatmap" = "condition",
      "heatmap-Groups2Compare_ref_heatmap" = groups[1], "heatmap-Groups2Compare_treat_heatmap" = groups[2],
      "heatmap-row_label_options" = "ensembl_gene_id"
    )
    session$setInputs("heatmap-Do_Heatmap" = 1)
    session$setInputs("heatmap-continue_heatmap" = 1)
    session$setInputs("heatmap-SaveGeneList_Heatmap" = 1)
    saved <- handle$results()$heatmap$gene_list
    expect_length(saved, 300)

    inputs <- ORA_HALLMARKS
    names(inputs) <- paste0("enrichment-", names(inputs))
    do.call(session$setInputs, inputs)
    session$setInputs("enrichment-enrichmentGO" = 1)
    expect_equal(handle$results()$enrichment$params$heatmap_genes, saved)
    expect_equal(handle$results()$enrichment$version, handle$version())

    preprocessing$result(modifyList(run_all, list(run = 2)))
    session$flushReact()
    expect_null(handle$results()$enrichment)
  })
})

test_that("the result area shows only while there is a result", {
  shown <- local_shown()
  ds <- changeable_dataset("Transcriptomics")
  mock_analysis("over_representation_analysis")
  testServer(enrichment_server, args = list(dataset = ds$handle), {
    session$flushReact()
    expect_false(shown("enrichment_div"))
    # ORA on Heatmap genes before any were saved: no result
    start_enrichment(session, ORA_HALLMARKS)
    expect_false(shown("enrichment_div"))
    save_heatmap_genes(ds, head(rownames(ds$handle$processed()), 50))
    start_enrichment(session, ORA_HALLMARKS, go = 2)
    expect_true(shown("enrichment_div"))
    # a failed run after a successful one
    save_heatmap_genes(ds, NULL)
    start_enrichment(session, ORA_HALLMARKS, go = 3)
    expect_false(shown("enrichment_div"))
    expect_null(session$returned())
    save_heatmap_genes(ds, head(rownames(ds$handle$processed()), 50))
    start_enrichment(session, ORA_HALLMARKS, go = 4)
    ds$state$version <- 3
    session$flushReact()
    expect_false(shown("enrichment_div"))
  })
})

test_that("GSEA on data without a known annotation waits for the annotation type, then runs once", {
  ds <- human_dataset()
  data <- isolate(ds$processed())
  SummarizedExperiment::rowData(data) <- SummarizedExperiment::rowData(data)[, 0]
  ds$processed <- function() data
  ds$data <- function(stage = "processed") data  # GSEA ranks the stage's data
  gsea <- mock_analysis("gene_set_enrichment")
  translate <- mock_analysis("translate_genes_enrichment", value = data)
  testServer(enrichment_server, args = list(dataset = ds), {
    start_enrichment(session, list(
      organism_choice_ea = HUMAN, ORA_or_GSE = "GeneSetEnrichment", ValueToAttach = "LFC",
      sample_annotation_types_cmp_GSEA = "condition",
      Groups2Compare_ref_GSEA = "untrt", Groups2Compare_treat_GSEA = "trt",
      GeneSetChoice = "Hallmarks", test_correction = "Benjamini-Hochberg"
    ))
    expect_null(session$returned())
    expect_false(is.null(pending()))
    expect_length(gsea(), 0)
    session$setInputs(AnnotationSelection = "ensembl_gene_id", AMC = 1)
    expect_equal(translate()[[1]][[2]]$base_annotation, "ensembl_gene_id")
    expect_null(pending())
    expect_length(gsea(), 1)
    res <- session$returned()
    expect_equal(res$params$ora_or_gse, "GeneSetEnrichment")
    expect_equal(res$params$tmp_genes, gsea()[[1]][[2]])
    # a second "Proceed" does nothing without a waiting run
    session$setInputs(AMC = 2)
    expect_length(gsea(), 1)
  })
})

test_that("a run reports its info, the analysis and the snippet once it succeeded", {
  ds <- human_dataset(saved_genes())
  mock_analysis("over_representation_analysis")
  REPORT_LINES$lines <- NULL
  testServer(enrichment_server, args = list(dataset = ds), {
    start_enrichment(session, ORA_HALLMARKS)
    lines <- REPORT_LINES$lines
    expect_equal(lines[1:2], c("## Enrichment Analysis {.tabset .tabset-fade}", "### Info"))
    expect_true(any(grepl("analysed gene set size: 300", lines, fixed = TRUE)))
    expect_true(any(grepl("**Enrichment Analysis** - ORA: The genes were taken from: heatmap_genes", lines, fixed = TRUE)))
    expect_equal(tail(lines, 2)[1], "### Publication Snippet")
  })
  # a failed run reports nothing
  REPORT_LINES$lines <- NULL
  testServer(enrichment_server, args = list(dataset = human_dataset()), {
    start_enrichment(session, ORA_HALLMARKS)
    expect_null(REPORT_LINES$lines)
  })
})

test_that("a gene set's report: its own section, the number of terms, the image and the top 5", {
  test_env <- environment()
  rlang::local_bindings(
    plot_enrichment_results = function(res) ggplot2::ggplot(), .env = environment(enrichment_server)
  )
  terms <- data.frame(
    ID = paste0("T", 1:6), Description = paste("term", 1:6),
    p.adjust = c(0.001, 0.01, 0.02, 0.2, 0.3, 0.4)
  )
  res <- methods::new("enrichResult", result = terms)
  REPORT_LINES$lines <- NULL
  testServer(enrichment_geneset_server, args = list(
    id = "GO_BP", result = reactive(res), params = function() list(), dataset = human_dataset()
  ), {
    local_session_report(session, test_env)
    session$setInputs(only2Report = 1)
    lines <- REPORT_LINES$lines
    expect_equal(lines[1:3], c(
      "## Enrichment Analysis - GO_BP {.tabset .tabset-fade}", "### Info",
      "**Enrichment Analysis** - The number of found enriched terms (p.adj <0.05): 3"
    ))
    expect_true(any(grepl("<table", lines, fixed = TRUE)))
    expect_match(lines[grep("^!\\[", lines)], "cOmicsArt_EnrichmentAnalysis_GOBP_.*\\.png\\)$")
  })
})

## GSEA compares like Differential (issue 59)
GSEA_HALLMARKS <- list(
  organism_choice_ea = HUMAN, ORA_or_GSE = "GeneSetEnrichment", ValueToAttach = "LFC",
  sample_annotation_types_cmp_GSEA = "condition",
  Groups2Compare_ref_GSEA = "untrt", Groups2Compare_treat_GSEA = "trt",
  GeneSetChoice = "Hallmarks", test_correction = "Benjamini-Hochberg"
)

test_that("GSEA ranks the batch corrected data when chosen; the hint and the params name the comparison", {
  ds <- fake_dataset("Transcriptomics", "TMM", batch_column = "batch_factor")
  ds$organism <- function() HUMAN
  gsea <- mock_analysis("gene_set_enrichment")
  REPORT_LINES$lines <- NULL
  testServer(enrichment_server, args = list(dataset = ds), {
    session$flushReact()
    expect_match(as.character(output$UseBatch_ui$html), "Use batch corrected data?", fixed = TRUE)
    expect_match(as.character(output$comparison_hint_ui$html), "Welch t-test, Benjamini-Hochberg adjusted", fixed = TRUE)
    start_enrichment(session, c(GSEA_HALLMARKS, list(UseBatch = "batch_corrected")))
    res <- session$returned()
    expect_equal(res$params$data_stage, "batch_corrected")
    expect_equal(res$params$comparison_method, "Welch t-test, Benjamini-Hochberg adjusted")
    expected <- gsea_ranking(ds$data("batch_corrected"), "LFC", "condition", "untrt", "trt", preprocessing = "TMM")
    expect_equal(res$params$tmp_genes, expected)
    report <- paste(REPORT_LINES$lines, collapse = "\n")
    expect_match(report, "Welch t-test, Benjamini-Hochberg adjusted, on the batch corrected data", fixed = TRUE)
    expect_match(report, "Benjamini-Hochberg adjusted on the batch corrected data.", fixed = TRUE)
  })
})

test_that("on a DESeq2 Dataset GSEA ranks by DESeq2; a column outside the design is refused with the hint", {
  ds <- fake_dataset("Transcriptomics", "vst_DESeq")
  ds$organism <- function() HUMAN
  gsea <- mock_analysis("gene_set_enrichment")
  shown <- new.env()
  rlang::local_bindings(
    error_modal = function(error_message, ...) shown$message <- error_message,
    .env = environment(dataset_server)
  )
  testServer(enrichment_server, args = list(dataset = ds), {
    session$flushReact()
    expect_match(as.character(output$comparison_hint_ui$html), "DESeq2 Wald test, Benjamini-Hochberg adjusted", fixed = TRUE)
    start_enrichment(session, GSEA_HALLMARKS)
    expected <- DESeq2::results(ds$deseq(), contrast = c("condition", "trt", "untrt"), pAdjustMethod = "BH")
    ranking <- session$returned()$params$tmp_genes
    expect_equal(unname(ranking), expected$log2FoldChange[match(names(ranking), rownames(expected))])
    cells <- as.character(unique(colData(ds$processed())$cell))
    start_enrichment(session, list(
      sample_annotation_types_cmp_GSEA = "cell",
      Groups2Compare_ref_GSEA = cells[1], Groups2Compare_treat_GSEA = cells[2]
    ), go = 2)
    expect_null(session$returned())
    expect_match(shown$message, "\"cell\" is not in the DESeq2 design. Add it to the DESeq2 design in Pre-processing.", fixed = TRUE)
  })
})
