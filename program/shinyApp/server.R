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
  # www/<token>/ holds this session's report and files; it is deleted when
  # the session ends (onSessionEnded below), never at the start of another
  create_session_dir(session)
  observe_helpers()
  
  
# Layout upon Start ----
  # Dataset 1 shows after an Upload (its tabs: dataset_server())
  hideTab(inputId = "tabsetPanel1", target = "dataset_1")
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
  
  # Check if the cookie is present and update the output
  # On page load, check if the cookie exists
  observe({
    shinyjs::runjs("
      if (!checkHasBeenBeforeCookie()) {
        Shiny.setInputValue('first_visit', true);
      } else {
        Shiny.setInputValue('first_visit', false);
      }
    ")
  })

  # A first visit stays on the Welcome tab, later ones go to the Upload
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

  # Dataset 1's Selection, fixed on "Add as Dataset": `selected`
  # is the Upload's Selection at the click, `added` counts the clicks
  dataset_selection <- list(selected = reactiveVal(NULL), added = reactiveVal(NULL))

  # Show the Selection controls after an Upload. A new Upload, Clear or gene
  # annotation drops Dataset 1 (its Selection is of the old data) with its
  # folder until the next "Add as Dataset"; its run goes in dataset_server()
  drop_dataset <- function(){
    dataset_selection$selected(NULL)
    unlink(dataset_dir(session, "dataset_1"), recursive = TRUE)
    hideTab(inputId = "tabsetPanel1", target = "dataset_1")
  }
  observeEvent(upload$done(), {
    shinyjs::showElement("selection-mainPanel_other")
    drop_dataset()
  })
  observeEvent(upload$cleared(), {
    # as before the first Upload: no Selection controls
    shinyjs::hideElement("selection-mainPanel_other")
    drop_dataset()
  })
  observeEvent(upload$annotated(), drop_dataset())

# Selection ----
  selection <- selection_server(
    "selection",
    raw = upload$raw,
    upload_done = upload$done
  )

# Dataset ----
  # the module id starts with a letter so its IDs are valid CSS selectors;
  # its folder www/<token>/dataset_1/ (holding its report) is made on "Add as
  # Dataset"
  datasets <- list("1" = dataset_server("dataset_1", upload, dataset_selection))

# Add as Dataset ----
  # Dataset 1 of the Upload's current Selection: the Selection's report lines,
  # then the Dataset with a new folder whose report starts with the Upload and
  # Selection lines; dataset_server() opens its Pre-processing tab. The
  # Upload's Selection keeps its state.
  add_dataset <- function(){
    chosen <- selection$inputs()
    selected <- selection$selected()
    # add row and col selection options
    fun_LogIt(session, message = module_report_line("selection", "The following selection was conducted:"))
    fun_LogIt(session, message = module_report_line(
      "selection", "Samples:\n\t based on: ",
      chosen$sample_type, ": ",
      paste(chosen$sample_selection, collapse = ", ")
    ))
    fun_LogIt(session, message = module_report_line(
      "selection", "Entities:\n\t based on: ",
      chosen$row_type, ": ",
      paste(chosen$row_selection, collapse = ", ")
    ))
    
    fun_LogIt(session, message = "### Publication Snippet")
    fun_LogIt(session, message = snippet_selection(
      raw = upload$raw(),
      selection = selected$params,
      omic_type = upload$omic_type(),
      organism = upload$organism()
    ))
    fun_LogIt(session, message = "<br>")
    # a replaced Dataset's report and images go
    unlink(dataset_dir(session, "dataset_1"), recursive = TRUE)
    create_dataset_dir(session, "dataset_1")
    dataset_selection$selected(selected)
    count_up(dataset_selection$added)
    showTab(inputId = "tabsetPanel1", target = "dataset_1", select = TRUE)
  }
  # Dataset 1 with a Pre-processing run is replaced only after a confirmation
  observeEvent(selection$add(), {
    if (is.null(datasets[["1"]]$processed())) return(add_dataset())
    showModal(modalDialog(
      "This replaces Dataset 1 and discards its Pre-processing and analyses.",
      title = "Replace Dataset 1?",
      footer = tagList(
        modalButton("Cancel"),
        actionButton("replace_dataset", "Replace")
      )
    ))
  })
  observeEvent(input$replace_dataset, {
    removeModal()
    add_dataset()
  })

# Download Report ----
  # the report of Dataset 1
  report_server("report", datasets[["1"]])

}
