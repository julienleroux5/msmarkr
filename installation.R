# note to users:
# the app requires the installation of the following packages:
# - shiny
# - plotly
# - DT
# - shinythemes
# - shinyjqui
# - zip
# - latest version of data.table from source

# UI and graphs
install.packages(c('shiny', 'plotly', 'DT', "shinythemes", "shinydashboard", "shinyjqui", "zip", "ggplot2", "RColorBrewer", "sortable")) 
install.packages(c("UpSetR", "proto", "ropls", "FactoMineR", "factoextra", "eulerr"))
# data.table from source
install.packages("data.table", type = "source",repos = "http://Rdatatable.github.io/data.table")
install.packages("dplyr", "dtplyr")
devtools::install_github('andrewsali/shinycssloaders')

if (!requireNamespace("BiocManager", quietly = TRUE)) {install.packages("BiocManager")}
BiocManager::install("limma")
BiocManager::install("Rdisop")
