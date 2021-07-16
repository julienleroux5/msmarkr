# note to users:
# the app requires the installation of the following packages:
# - shiny
# - plotly
# - DT
# - shinythemes
# - shinyjqui
# - zip
# - latest version of data.table from source


install.packages(c('shiny', 'plotly', 'DT', "shinythemes", "shinyjqui", "zip", "ggplot2", "proto", "ropls", "FactoMineR", "factoextra", "eulerr", "sortable"))
install.packages("data.table", type = "source",repos = "http://Rdatatable.github.io/data.table")
install.packages("dplyr", "dtplyr")
devtools::install_github('andrewsali/shinycssloaders')
