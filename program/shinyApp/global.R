## cOmicsArt Global Configuration
## Loaded once at app startup

# Load required packages
library(DT)
library(plotly)
library(waiter)
library(shiny, lib.loc = .libPaths()[1])
library(shinyWidgets)
library(shinymanager)
library(shinyjs)
library(DESeq2)
library(grid)
library(ggplot2)
library(pheatmap)
library(pathview)
library(clusterProfiler)
library(BiocManager)
library(shinyhelper)
library(dplyr)
library(shinycssloaders)
library(ggpubr)
library(org.Mm.eg.db)
library(org.Hs.eg.db)
library(jsonlite)
library(rmarkdown)
library(tinytex)
library(biomaRt)
library(zip)
library(cicerone)
library(shinyalert)
library(msigdbr)
library(tidyr)
library(kableExtra)
library(readxl)
library(ggvenn)
library(ComplexUpset)
library(gridExtra)
library(sva)
library(pcaPP) # requires gfortran. Not sure how to install on server
library(reshape2)
library(cowplot)  # already imported but now we use it explicitly
library("ComplexHeatmap")
library(svglite)
library(formattable)
library(codetools)
library(vsn)
library(e1071)
# hexbin is optional - only load if available (requires gfortran to compile)
if (!requireNamespace("hexbin", quietly = TRUE)) {
  message("Note: hexbin package not available (optional)")
}
library(htmlwidgets)

# All app code, once per app (R/_disable_autoload.R stops Shiny from
# sourcing R/ itself)
source("R/SourceAll.R")

# folders of sessions a killed process left behind, once per process
delete_abandoned_session_dirs()

# Set global options
options(repos = BiocManager::repositories())
options(spinner.color = "#1c8a3b", spinner.color.background = "#ffffff", spinner.size = 2)
