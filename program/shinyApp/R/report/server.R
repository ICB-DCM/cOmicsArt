# Report module: the "Download Report" link and its rendering ----
# ui ----
report_ui <- function(id){
  ns <- NS(id)
  tagList(
    actionLink(
      inputId = ns("DownloadReport"),
      label = tagList(icon("download"), "Download Report (as html)"),
      style = "font-size: 18px; font-weight: bold;  color: black;text-decoration: underline;"
    )
  )
}

# server ----
# Renders the merged report (write_merged_report()), a tab per Dataset, and
# links the html. With one Dataset at once, named after it; with 2+ a
# checkbox per Dataset, all ticked, chooses which go in (named after the
# Dataset when only one does).
# `datasets`: reactive, the Datasets in the order they were added
# (dataset_registry()'s datasets())
report_server <- function(id, datasets){
  moduleServer(
    id,
    function(input,output,session){
      warn <- function(text) shinyalert(title = "Warning", text = text, type = "warning")

      # renders the merged report of `chosen` (registry entries) and shows
      # its link
      render_report <- function(chosen){
        show_toast(
          title = "Generating Report....please wait",
          type = "info",
          position = "top",
          timerProgressBar = TRUE,
          width = "30%"
        )
        html <- rmarkdown::render(
          input = write_merged_report(session, chosen),
          html_document(toc = TRUE, toc_float = T ,fig_caption = T)
        )
        dataset_name <- if (length(chosen) == 1) chosen[[1]]$name
        showModal(modalDialog(
          tags$h4(a(
            href=paste(session$token, basename(html), sep = "/"),
            "Download report",
            download=download_name("report", ".html", dataset_name = dataset_name),
            target="_blank"
          )),
          footer=tagList(
            modalButton(label = 'Return')
          )))
      }

      observeEvent(input$DownloadReport,{
        available <- datasets()
        if (length(available) == 0) {
          warn("No Report yet! Add a Dataset first")
        } else if (length(available) == 1) {
          render_report(available)
        } else {
          ids <- names(available)
          showModal(modalDialog(
            title = "Download Report",
            checkboxGroupInput(
              session$ns("chosen"), "Datasets in the report",
              choices = setNames(ids, vapply(available, `[[`, "", "name")),
              selected = ids
            ),
            footer = tagList(
              modalButton("Cancel"),
              actionButton(session$ns("generate"), "Generate report")
            )
          ))
        }
      })

      observeEvent(input$generate, {
        available <- datasets()
        chosen <- available[intersect(names(available), input$chosen)]
        if (length(chosen) == 0) {
          warn("Tick at least one Dataset for the report")
          return()
        }
        render_report(chosen)
      })
    }
  )
}
