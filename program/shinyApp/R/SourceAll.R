# Loads all app code once per app, from global.R (R/_disable_autoload.R
# stops Shiny from sourcing R/ itself). Three parts, in this order:
# 1. the core files in a fixed order, then constants/ and utils/: constants
#    and helpers that later files use while they load (e.g. C_strings.R
#    reads the report HTML); then any other file directly in R/;
# 2. every other folder, found automatically: its files only define
#    functions and constants, so their order doesn't matter, and a new file
#    or folder needs no entry here;
# 3. the files that use the modules while they load: panels built from the
#    modules' UI functions, and the R-code generation, which stores the
#    module functions themselves.
# The files are sourced into the global environment; the names used here
# stay local. Sorting is locale-independent, so every machine loads in the
# same order.
local({
  r_files <- function(folder, recursive){
    sort(list.files(folder, pattern = "\\.R$", recursive = recursive, full.names = TRUE), method = "radix")
  }
  source_folder <- function(folder){
    files <- r_files(file.path("R", folder), recursive = TRUE)
    # a renamed or misspelled folder stops here, not later in a session
    if (length(files) == 0) stop("No R files in R/", folder, call. = FALSE)
    for (file in files) source(file)
  }
  core <- file.path("R", c(
    "version.R", "modules.R", "util.R", "C.R", "C_strings.R", "Report_text_snippets.R",
    "fun_LogIt.R", "fun_readInSampleTable.R", "module_DownloadReport.R"
  ))
  loaded_first <- c("constants", "utils")
  loaded_last <- c("data_selection", "help_tab", "code_generation")

  # 1. core files, then any other file directly in R/
  for (file in core) source(file)
  for (folder in loaded_first) source_folder(folder)
  not_loaded_here <- file.path("R", c("SourceAll.R", "_disable_autoload.R"))
  for (file in setdiff(r_files("R", recursive = FALSE), c(core, not_loaded_here))) source(file)

  # 2. every other folder
  folders <- list.dirs("R", full.names = FALSE, recursive = FALSE)
  if (length(folders) == 0) stop("No folders in R/; global.R must run in the app folder", call. = FALSE)
  for (folder in setdiff(folders, c(loaded_first, loaded_last))) source_folder(folder)

  # 3. panels and R-code generation, in this order
  for (folder in loaded_last) source_folder(folder)
})
