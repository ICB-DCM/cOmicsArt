# Filename for a download (issue #640):
# cOmicsArt_<Dataset>_<module>[_<item>]_<YYYY-MM-DD_HH-MM-SS>.<ext>
# `module` is a module id (MODULES); the name has its title without spaces
# (module_download_label()).
# `dataset_name` is the name of the Dataset the download is of
# (dataset$name()); every module but the Upload has one, the Upload's
# downloads come before a Dataset exists and have none.
# `ext` is a file extension with or without the dot (as the file type inputs
# give it), "rcode" for the R-code zip (adds "_RCode" and ".zip"), or NULL for
# no extension (DT's CSV/Excel buttons add their own).
# `item` names the download within the module; NULL for the module's main plot.
download_name <- function(module, ext, item = NULL, dataset_name = NULL){
  if(!is.null(item) && !grepl("^[A-Za-z0-9]+$", item)){
    stop("download_name(): item must be letters and digits only, got '", item, "'")
  }
  if((module == "upload") != is.null(dataset_name)){
    stop("download_name(): a download has a Dataset unless it is the Upload's, got module '", module, "' with Dataset '", dataset_name %||% "none", "'")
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
