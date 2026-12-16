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
# Renders the report of the Dataset `dataset` (its handle), the Report.md in
# its folder www/<token>/<dataset id>/, and links the html
report_server <- function(id, dataset){
  moduleServer(
    id,
    function(input,output,session){
      observeEvent(input$DownloadReport,{
        report_file <- file.path(session_dir(session), dataset$id, "Report.md")
        if(file.exists(report_file)){
          show_toast(
            title = "Generating Report....please wait",
            type = "info",
            position = "top",
            timerProgressBar = TRUE,
            width = "30%"
          )
          rmarkdown::render(
            input = report_file,
            html_document(toc = TRUE, toc_float = T ,fig_caption = T)
          )
          showModal(modalDialog(
            tags$h4(a(
              href=paste(session$token, dataset$id, "Report.html", sep = "/"),
              "Download report",
              download=download_name("report", ".html"),
              target="_blank"
            )),
            footer=tagList(
              modalButton(label = 'Return')
            )))
        } else {
          warning("No Report File yet! Do something first")
          shinyalert(
            title = "Warning",
            text = "No Report File yet! Do something first",
            type = "warning"
          )
        }
      })
    }
  )
}
