#
# global.R — MarkerTable Shiny Application
#
# Sourced automatically by Shiny before ui.R and server.R.
# All analysis functions are loaded via library(msmarkr).
# This file only handles: libraries, options, Shiny-specific modules,
# and the makeNodes() UI utility.
#

# ============================================================================
# LIBRARIES
# ============================================================================
library(shiny)
library(bs4Dash)
library(shinyjs)
library(shinythemes)
library(shinyjqui)
library(shinycssloaders)
library(shinyWidgets)
library(jsTreeR)
library(jsonlite)
library(plotly)
library(DT)
library(data.table)
library(sortable)
library(dplyr)
library(dtplyr)
library(limma)
library(eulerr)
library(factoextra)
library(UpSetR)
library(RColorBrewer)
library(Rdisop)
library(Morpho)
library(ggplot2)
library(forcats)
library(ggpubr)

# Load all msmarkr package functions (includes analysis functions,
# Grpcomp, compare_mt, PFAS, checkAnalysis, etc.)
library(msmarkr)

# ============================================================================
# OPTIONS
# ============================================================================
options(shiny.port = 5424)
options(shiny.maxRequestSize = 2000 * 1024^2)

# ============================================================================
# DEGRADATION MODULE — ensure package function is available in dev mode
# ============================================================================
local({
  app_dir <- getwd()
  dev_R_dir <- normalizePath(file.path(app_dir, "..", "..", "R"), mustWork = FALSE)
  if (file.exists(file.path(dev_R_dir, "degradation_helpers.R"))) {
    source(file.path(dev_R_dir, "degradation_helpers.R"), local = FALSE)
    source(file.path(dev_R_dir, "degradationProducts.R"), local = FALSE)
  } else if (!exists("degradationProductsServer",
                      where = asNamespace("msmarkr"), inherits = FALSE)) {
    warning("degradationProductsServer not found — degradation tab will not work")
  }
})

# ============================================================================
# SOURCE SHINY-SPECIFIC MODULES (not package functions)
# ============================================================================
source("modules.R")              # Download/save button modules
source("degradationProducts.R")  # Degradation products Shiny module wrapper

# ============================================================================
# UTILITY OPERATORS
# ============================================================================

# Shiny validate chaining operator
`%then%` <- function(a, b) if (is.null(a)) b else a

# ============================================================================
# UNIFI CONNECTION PROFILES
# ============================================================================
# Loaded once at startup; available to both ui.R and server.R.
# Users can add profiles by creating ~/.msmarkr/unifi_connections.json.
unifi_connections <- load_unifi_connections()

# ============================================================================
# APP-SPECIFIC UI HELPERS
# ============================================================================

# Build jsTree node hierarchy from a vector of slash-separated paths (UNIFI)
makeNodes <- function(leaves) {
  dfs <- lapply(strsplit(leaves, "/"), function(s) {
    item <- Reduce(function(a, b) paste0(a, "/", b), s[-1], s[1], accumulate = TRUE)
    data.frame(item = item, parent = c("root", item[-length(item)]),
               stringsAsFactors = FALSE)
  })
  dat <- dfs[[1]]
  for (i in 2:length(dfs)) dat <- merge(dat, dfs[[i]], all = TRUE)
  f <- function(parent) {
    i <- match(parent, dat$item)
    item <- dat$item[i]
    children <- dat$item[dat$parent == item]
    label <- tail(strsplit(item, "/")[[1]], 1)
    if (length(children)) {
      list(text = label, data = list(value = item), children = lapply(children, f))
    } else {
      list(text = label, data = list(value = item))
    }
  }
  lapply(dat$item[dat$parent == "root"], f)
}
