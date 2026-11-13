data_selection_sidebar_panel <- upload_sidebar_ui("upload")


data_selection_main_panel <- mainPanel(
  id = "mainPanel_DataSelection",
  upload_main_ui("upload"),
  selection_ui("selection"),
  # the Datasets removed in this session (dataset_remove_server())
  dataset_remove_ui(DATASET_REMOVE_ID)
)


# The Upload tab: Upload and Selection
data_selection_panel <- tabPanel(
  title = tagList(tags$span(module_title("upload"))),
  value = "upload",
  h4(module_title("upload")),
  ################################################################################
  # Data Selection
  ################################################################################
  data_selection_sidebar_panel,
  data_selection_main_panel
)
