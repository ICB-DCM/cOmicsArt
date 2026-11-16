# Filename for a download (issue #640):
# cOmicsArt_[<Dataset>_]<module>[_<item>]_<YYYY-MM-DD_HH-MM-SS>.<ext>
# `module` is a module id (MODULES); the name has its title without spaces
# (module_download_label()).
# `ext` is a file extension with or without the dot (as the file type inputs
# give it), "rcode" for the R-code zip (adds "_RCode" and ".zip"), or NULL for
# no extension (DT's CSV/Excel buttons add their own).
# `item` names the download within the module; NULL for the module's main plot.
# `dataset_name` is the name of the Dataset the download is of; the modules
# of a Dataset name their downloads through dataset_downloads(), the Upload's
# come before a Dataset exists and have none.
download_name <- function(module, ext, item = NULL, dataset_name = NULL){
  if(!is.null(item) && !grepl("^[A-Za-z0-9]+$", item)){
    stop("download_name(): item must be letters and digits only, got '", item, "'")
  }
  if(identical(ext, "rcode")){
    item <- c(item, "RCode")
    ext <- "zip"
  }
  name <- paste(c("cOmicsArt", dataset_name, module_download_label(module), item, format(Sys.time(), "%Y-%m-%d_%H-%M-%S")), collapse = "_")
  if(is.null(ext)){
    return(name)
  }
  paste0(name, ".", sub("^\\.", "", ext))
}

# The downloads of the Dataset named `dataset_name` (dataset$name()), each
# named after it: name() is download_name(), plot() is plot_download() and
# rcode() is rcode_download(), with the Dataset bound. The Dataset handle
# offers them (dataset_handle()); Pre-processing, which starts before the
# handle, gets them from dataset_server().
dataset_downloads <- function(dataset_name){
  list(
    name = function(module, ext, item = NULL){
      download_name(module, ext, item, dataset_name)
    },
    plot = function(module, item = NULL, ext, save, report_button){
      plot_download(module, item, ext, save, report_button, dataset_name)
    },
    rcode = function(module, item = NULL, write_zip){
      rcode_download(module, item, write_zip, dataset_name)
    }
  )
}
