server <- function(input,output,session){

  # fill session_if textOutput with current session$token
  output$session_id <- renderText({
      paste0("Current session: ", session$token)
  })

  # getCurrentVersion(updateDESCRIPTION=T) # Where to Place this ? So it does not always get 'updated'?
  # Can we add this somehow as necassary to every new release?

# Security section ----
  options(shiny.maxRequestSize=70*(1024^2)) # request 70MB

  #### Session folder
  # www/<token>/ holds this session's reports and files; it is deleted when
  # the session ends (onSessionEnded below), never at the start of another
  create_session_dir(session)
  observe_helpers()
  
  
# Layout upon Start ----
  shinyjs::hideElement(id = "selection-mainPanel_other")

# Set Up ad Show user Landing page ----
  # Define the guide; the tours (this one, `guide` and `guide_startDiscover`
  # in R/C.R) are not started until the move to multi-datasets is done, their buttons
  # are hidden
  # Note do this in here to avoid setting a global upon close
  guide_welcome <- Cicerone$
    new(id = "guide",
        opacity = 0.9,
        padding = 10,
        keyboard_control = TRUE)$
    step(
      el = "start_tour",
      title = "Welcome to cOmicsArt!",
      position = "right-center",
      description = HTML("
      <div style='min-width: 300px; min-height: 150px; padding: 10px;'>
        <img src='Logo_cOmicsArt_clear.png' alt='cOmicsArt Logo' style='max-width:90%;'>
        <div style='font-size: 18px; margin-top: 10px;'>
          <p><i class='fas fa-question-circle'></i> Need help? Press the blue button</p>
          <p><i class='fas fa-rocket'></i> Want to start directly? Click 'Next'.</p>
            <div style='font-size: 14px; color: #777; margin-top: 15px;'>
              <p><input type='checkbox' id='set_cookie_checkbox'> Do not show next time (sets a cookie)</p>
            </div>
        </div>
      </div>
    ")
    )$
    step(
      el = "tabsetPanel1",
      title = "Welcome to cOmicsArt!",
      description = "You pressed next - redirection triggered",
    )
  
  # A first visit stays on the Welcome tab, later ones go to the Upload;
  # input$first_visit is the page's cookie, read on start
  # (javascript_functions.js)
  observeEvent(input$first_visit, {
    if (!input$first_visit) updateTabsetPanel(session, "tabsetPanel1", selected = "upload")
  })
  
  # Delete the cookie if the toggle input is checked
  observeEvent(input$set_cookie, {
      shinyjs::runjs("deleteCookie('hasBeenBefore')")
      showNotification("Cookie 'hasBeenBefore' deleted. Please refresh the page.")
  })

  
  output$help_tab_info <- renderText({
    HTML(paste0(
    "Please select an image to display within the sidebar(left)<br>",
    "To confirm your selection click the button labelled 'GO show me help!' within the sidebar."
    ))
  })

  # Help tab: WelcomePage image rendering (reactive to width/height sliders)
  # Note: Show/hide logic now handled client-side by conditionalPanel in ui.R
  output$WelcomePage <- renderImage({
    req(input$ImageSelect == "WelcomePage")  # Only render when WelcomePage is selected
    list(
      src = "www/WelcomePage.png",
      contentType = "image/png",
      width = paste0(input$ImageWidth,"%"),
      height = input$ImageHeight
    )
  }, deleteFile = FALSE)

  # Help tab: Info text that updates based on selection
  output$help_tab_info <- renderText({
    if(input$ImageSelect == "WelcomePage") {
      HTML(paste0(
        "As you selected the WelcomePage on the <b>left</b>, you can see a screenshot of the WelcomePage below.<br>",
        "If you want to see the full documentation, click ",
        "<a href='https://icb-dcm.github.io/cOmicsArt/' target='_blank'>here</a>",
        ".<br>or click on the link on the top left of the screen 'Go To Documentation'.<br><br>",
        "Within cOmicsArt this box will display information depending on the current tab you are in.<br> A tab represents an analysis."
      ))
    } else if(input$ImageSelect == "nothing selected") {
      HTML(paste0(
        "You have selected 'nothing selected' - hence there is nothing to show<br>.",
        "Do you want to see something else? Try to select a different Image (Select Image) on the left!<br>",
        "Did you maybe just press the button?"
      ))
    } else {
      ""  # Empty for YouTube Tutorial
    }
  })

  observeEvent(input$NextPanel_tutorial,{
    updateTabsetPanel(session, "tabsetPanel1", selected = "upload")
  })



# Session folder ----
  # www/<token>/ is removed when the session ends, with the Datasets' folders in it
  session$onSessionEnded(function() {
    # Delete the folder with the session token
    if(dir.exists(session_dir(session))){
      # Remove the directory and its contents
      unlink(session_dir(session), recursive = TRUE)
      if (!dir.exists(session_dir(session))) {
        cat("Session cleanup: Directory successfully removed.\n")
      } else {
        cat("Session cleanup: Directory could not be removed.\n")
      }
    }
  })
## Quit App Button ----
  observeEvent(input$Quit_App,{
    showModal(
      modalDialog(
        tags$h4('You can download the complete report by clicking on the link'),
        footer=tagList(
          a(
            href="Report.html", 
            "Download report", 
            download=NA, 
            target="_blank"
          ),
          actionButton(
            inputId = "Done",
            label = "Done"
          ),
          modalButton('Cancel')
        )
      )
    )
  })
  
  observeEvent(input$Done,{
    removeModal()
    show_toast(
      title = "Good Bye!",
      type = "success",
      position = "top",
      timerProgressBar = FALSE,
      width = "100%"
      )
    session$close()
  })
  
# Upload ----
  upload <- upload_server("upload")

  # the Selection controls show after an Upload
  observeEvent(upload$done(), shinyjs::showElement("selection-mainPanel_other"))
  # as before the first Upload
  observeEvent(upload$cleared(), shinyjs::hideElement("selection-mainPanel_other"))

# Selection ----
  selection <- selection_server("selection", upload = upload$current)

# Datasets ----
  # every "Add as Dataset" adds a Dataset of the Upload and its current
  # Selection (dataset_registry()); the Upload's Selection keeps its state
  registry <- dataset_registry(session)
  # "New Dataset from this one" in a Dataset's header: the Upload tab gets
  # its Upload and Selection, the next Dataset of it its Pre-processing
  # controls
  derive <- dataset_derive_server(DATASET_DERIVE_ID, registry, upload, selection)
  requested <- event_stream()
  observeEvent(selection$add(), requested$emit(derive$origin(selection$selected(), upload$current())))
  # with other Datasets of the same Upload: Replace or Keep both
  sourced <- dataset_source_server(DATASET_SOURCE_ID, registry$datasets, requested$event)
  # beyond the soft cap only after a warning
  confirmed <- dataset_cap_server(
    "dataset_cap", n = reactive(length(registry$datasets())), requested = sourced
  )
  observeEvent(confirmed(), registry$add(confirmed()$origin, replace = confirmed()$replace))
  # "Remove Dataset" in a Dataset's header, confirmed; the Upload tab lists
  # the removed Datasets
  dataset_remove_server(DATASET_REMOVE_ID, registry)

# Download Report ----
  # the merged report of the Datasets, a tab each
  report_server("report", registry$datasets)

}
