# The merged report: the Datasets' reports in one, a tab per Dataset
# (merged_report_lines(), write_merged_report()); with 2+ Datasets the
# report download asks which Datasets go in (report_server())

# A session with its folder www/<token>/ in a temporary app folder, until
# `env` ends; `reports` are the Datasets' report lines by id, each written
# into its folder as create_dataset_dir() and fun_LogIt() would
local_report_session <- function(reports = list(), env = parent.frame()){
  withr::local_dir(withr::local_tempdir(.local_envir = env), .local_envir = env)
  session <- MockShinySession$new()
  dir.create(file.path("www", session$token), recursive = TRUE)
  for (id in names(reports)) create_dataset_dir(session, id, reports[[id]])
  session
}

# Datasets as the registry lists them, by id; only id and name are read
test_datasets <- function(names){
  ids <- sprintf("dataset_%d", seq_along(names))
  datasets <- Map(function(id, name) list(id = id, name = name), ids, names)
  setNames(datasets, ids)
}

PCA_LINES <- c("## PCA {.tabset .tabset-fade}", "### Info", "pca line")
HEATMAP_LINES <- c("## Heatmap {.tabset .tabset-fade}", "### Info", "heatmap line")

test_that("module headings shift one level down; code blocks and other lines stay", {
  expect_equal(
    shift_headings(c("## PCA {.tabset}", "### Info", "#### deeper", "text # not", "#hash", "```", "## code", "```", "~~~", "## code", "~~~")),
    c("### PCA {.tabset}", "#### Info", "##### deeper", "text # not", "#hash", "```", "## code", "```", "~~~", "## code", "~~~")
  )
})

test_that("two Datasets' reports merge into one: the header, then a tab per Dataset in order", {
  lines <- merged_report_lines(list(
    list(name = "Lipidomics_1", lines = PCA_LINES),
    list(name = "Metabolomics_2", lines = HEATMAP_LINES)
  ))
  expect_match(lines[1], "# cOmicsArt Report", fixed = TRUE)
  body <- lines[grep("{.tabset}", lines, fixed = TRUE)[1]:length(lines)]
  body <- body[body != ""]
  expect_equal(body, c(
    "# Datasets {.tabset}",
    "## Lipidomics_1",
    "### PCA {.tabset .tabset-fade}", "#### Info", "pca line",
    "## Metabolomics_2",
    "### Heatmap {.tabset .tabset-fade}", "#### Info", "heatmap line"
  ))
})

test_that("the merged report holds the chosen Datasets' reports only, in the order given", {
  session <- local_report_session(list(dataset_1 = PCA_LINES, dataset_3 = HEATMAP_LINES))
  datasets <- list(
    list(id = "dataset_3", name = "Metabolomics_3"), list(id = "dataset_1", name = "Lipidomics_1")
  )
  file <- write_merged_report(session, datasets[1])
  # named like its download: one Dataset, its name
  expect_equal(dirname(file), file.path("www", session$token))
  expect_match(basename(file), "^cOmicsArt_Metabolomics_3_Report_.*\\.md$")
  report <- readLines(file)
  expect_true("## Metabolomics_3" %in% report)
  expect_false("## Lipidomics_1" %in% report)
  expect_false("pca line" %in% report)

  both <- write_merged_report(session, datasets)
  # several Datasets: no name; the first report keeps its file
  expect_match(basename(both), "^cOmicsArt_Report_.*\\.md$")
  expect_true(file.exists(file))
  report <- readLines(both)
  expect_lt(match("## Metabolomics_3", report), match("## Lipidomics_1", report))
  expect_lt(match("heatmap line", report), match("## Lipidomics_1", report))
})

test_that("the merged report renders with a tab per Dataset", {
  skip_if_not(rmarkdown::pandoc_available())
  session <- local_report_session(list(dataset_1 = PCA_LINES, dataset_2 = HEATMAP_LINES))
  file <- write_merged_report(session, test_datasets(c("Lipidomics_1", "Metabolomics_2")))
  html <- paste(readLines(rmarkdown::render(file, quiet = TRUE)), collapse = "\n")
  expect_match(html, 'class="section level1 tabset"', fixed = TRUE)
  # a module's tabs inside its Dataset's tab
  expect_match(html, 'class="section level3 tabset tabset-fade"', fixed = TRUE)
  expect_match(html, "Lipidomics_1", fixed = TRUE)
  expect_match(html, "Metabolomics_2", fixed = TRUE)
})

# report_server() on the Datasets `names`, with their reports written, the
# dialogs recorded (local_modal_ui()) and the rendering recorded instead of
# run; `expr` runs in its testServer() with `seen` and `rendered()`, the
# lines of the last report rendered (NULL before one)
with_report_server <- function(names, expr){
  expr <- substitute(expr)
  datasets <- test_datasets(names)
  session <- local_report_session(lapply(datasets, function(dataset) paste(dataset$name, "line")))
  seen <- local_modal_ui()
  rendered <- NULL
  local_mocked_bindings(render = function(input, ...) {
    rendered <<- readLines(input)
    sub("\\.md$", ".html", input)
  }, .package = "rmarkdown")
  local_mocked_bindings(show_toast = function(...) invisible(), .package = "shinyWidgets")
  local_mocked_bindings(shinyalert = function(title, text, ...) seen$alert <- text, .package = "shinyalert")
  testServer(report_server, args = list(datasets = reactive(datasets)), session = session, {
    eval(expr)
  })
}

test_that("with one Dataset the report link comes at once, named after the Dataset", {
  with_report_server("Lipidomics_1", {
    session$setInputs(DownloadReport = 1)
    expect_true("Lipidomics_1 line" %in% rendered)
    # the link's file is the one its download is named
    href <- regmatches(seen$modal_text, regexpr('(?<=href=")[^"]+', seen$modal_text, perl = TRUE))
    download <- regmatches(seen$modal_text, regexpr('(?<=download=")[^"]+', seen$modal_text, perl = TRUE))
    expect_equal(href, paste(session$token, download, sep = "/"))
    expect_match(download, "^cOmicsArt_Lipidomics_1_Report_.*\\.html$")
  })
})

test_that("with two Datasets a checkbox per Dataset, all ticked; the report holds the ticked ones", {
  with_report_server(c("Lipidomics_1", "Metabolomics_2"), {
    session$setInputs(DownloadReport = 1)
    expect_null(rendered)
    for (id in c("dataset_1", "dataset_2")) expect_match(
      seen$modal_text,
      sprintf('name="%s" value="%s" checked="checked"', session$ns("chosen"), id), fixed = TRUE
    )

    session$setInputs(chosen = c("dataset_1", "dataset_2"), generate = 1)
    expect_true(all(c("## Lipidomics_1", "## Metabolomics_2") %in% rendered))
    # several Datasets: no Dataset in the name
    expect_match(seen$modal_text, 'download="cOmicsArt_Report_', fixed = TRUE)

    session$setInputs(chosen = "dataset_2", generate = 2)
    expect_false("## Lipidomics_1" %in% rendered)
    expect_true("Metabolomics_2 line" %in% rendered)
    expect_match(seen$modal_text, 'download="cOmicsArt_Metabolomics_2_Report_', fixed = TRUE)
  })
})

test_that("no Dataset ticked: a warning, no report", {
  with_report_server(c("Lipidomics_1", "Metabolomics_2"), {
    session$setInputs(DownloadReport = 1)
    session$setInputs(chosen = NULL, generate = 1)
    expect_null(rendered)
    expect_match(seen$alert, "Tick at least one Dataset", fixed = TRUE)
  })
})

test_that("without a Dataset: a warning, no report", {
  with_report_server(character(), {
    session$setInputs(DownloadReport = 1)
    expect_null(rendered)
    expect_match(seen$alert, "No Report", fixed = TRUE)
  })
})
