#
# global.R — MarkerTable Shiny Application
#
# Sourced automatically by Shiny before ui.R and server.R.
# Contains: libraries, options, module sources, and helper functions
# that are not (yet) part of the msmarkr package.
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

# Load all msmarkr package functions
library(msmarkr)

# ============================================================================
# OPTIONS
# ============================================================================
options(shiny.port = 5424)
options(shiny.maxRequestSize = 2000 * 1024^2)

# ============================================================================
# DEGRADATION MODULE — ensure package function is available in dev mode
# ============================================================================
# When running via devtools::load_all(), the R/ files may not be in the
# installed package yet. Try the development source tree first.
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
# SOURCE APP MODULES
# ============================================================================
source("modules.R")
source("loadData.R")
source("kendrick.R")
source("unifiAnalysisData.R")
source("rawPlot.R")
source("plotly3D.R")
source("pca.R")
source("oplsda.R")
source("summaryStats.R")
source("preprocessing.R")
source("groupComparison.R")
source("foldChange.R")
source("mtComparison.R")
source("degradationProducts.R")
source("pfasAnalysis.R")

# ============================================================================
# UTILITY OPERATORS
# ============================================================================

# Shiny validate chaining operator
`%then%` <- function(a, b) if (is.null(a)) b else a

# ============================================================================
# HELPER FUNCTIONS NOT (YET) IN THE PACKAGE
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

# Group comparison plot: Venn, Euler, or UpSet diagram
Grpcomp <- function(datamatrix, samplemetadata, Graphtype, intensitythreshold) {
  group <- as.factor(samplemetadata$Compgroup)
  dt <- as.data.table(datamatrix[, PrimaryId])
  colnames(dt) <- "PrimaryId"
  for (i in 1:nlevels(group)) {
    samplenames <- samplemetadata[samplemetadata[, Compgroup %in% levels(group)[i]], SampleName]
    tdt <- datamatrix[, names(datamatrix)[names(datamatrix) %in% samplenames], with = FALSE]
    tdt[, mean := rowMeans(.SD)]
    dt <- cbind(dt, tdt$mean)
    names(dt)[names(dt) == "V2"] <- levels(group)[i]
  }
  dt <- melt(dt, id = c("PrimaryId"))
  dt <- dt[dt[, .SD[, value] > intensitythreshold]]
  dt <- dcast(dt, PrimaryId ~ variable, value.var = "value")
  dt[is.na(dt)] <- 0
  if (Graphtype == 1) {
    dt2 <- dt[, -1]
    dt2 <- dt2 > 0
    a <- vennCounts(dt2)
    color <- brewer.pal(5, "Set2")
    p <- vennDiagram(a, circle.col = color)
  }
  if (Graphtype == 2) {
    dt2 <- dt[, -1]
    dt2 <- dt2 > 0
    p <- plot(euler(dt2, shape = "ellipse"), edges = list(col = "black"),
              labels = FALSE, legend = list(labels = colnames(dt2)),
              fontsize = 20, quantities = list(col = "black", fontsize = 15),
              fill = list(fill = brewer.pal(5, "Set2"), alpha = 0.6))
  }
  if (Graphtype == 3) {
    dt2 <- dt[, -1]
    dt2[dt2 != 0] <- 1
    p <- upset(dt2, sets = colnames(dt2), mb.ratio = c(0.55, 0.45),
               order.by = "freq", nintersects = NA,
               main.bar.color = "dodgerblue3", sets.bar.color = "dodgerblue3",
               matrix.color = "dodgerblue3",
               text.scale = c(3, 2, 3, 2, 3, 3))
  }
  return(p)
}

# Compare two marker tables with tolerance-based matching (m/z, RT, DT or CCS)
compare_mt <- function(source, destination, rt_tolerance, dt_tolerance,
                       mz_tolerance, ccs_tolerance) {
  source_data <- source$variablemetadata
  sample <- destination$dt
  sample <- cbind(sample, list_sample = apply(sample > 0, 1,
                  \(x) if (any(x)) names(x)[x]))
  destination_data <- destination$variablemetadata
  destination_data$list_sample <- sample$list_sample
  destination_data$list_sample <- vapply(destination_data$list_sample,
                                         paste, collapse = ", ", character(1L))
  destination_data$lowRetentionTime  <- destination_data$RetentionTime - rt_tolerance
  destination_data$highRetentionTime <- destination_data$RetentionTime + rt_tolerance
  destination_data$lowMZ  <- destination_data$mz - mz_tolerance
  destination_data$highMZ <- destination_data$mz + mz_tolerance
  if (missing(ccs_tolerance)) {
    destination_data$highDT <- destination_data$DriftTime + dt_tolerance
    destination_data$lowDT  <- destination_data$DriftTime - dt_tolerance
    dt_final_data <- setDT(destination_data)[source_data,
      .(PrimaryId, mz, RetentionTime, DriftTime,
        i.PrimaryId, i.RetentionTime, i.mz, i.DriftTime, list_sample),
      on = .(lowRetentionTime < RetentionTime, highRetentionTime >= RetentionTime,
             lowDT < DriftTime, highDT >= DriftTime,
             lowMZ < mz, highMZ >= mz)][!is.na(PrimaryId)]
    setnames(dt_final_data, old = names(dt_final_data),
             new = c("destination.id", "destination.mz", "destination.rt",
                     "destination.dt", "source.id", "source.rt", "source.mz",
                     "source.dt", "present.in.samples.from.destination"))
  } else {
    destination_data$highCCS <- destination_data$ccs + ccs_tolerance
    destination_data$lowCCS  <- destination_data$ccs - ccs_tolerance
    dt_final_data <- setDT(destination_data)[source_data,
      .(PrimaryId, mz, RetentionTime, ccs,
        i.PrimaryId, i.RetentionTime, i.mz, i.ccs, list_sample),
      on = .(lowRetentionTime < RetentionTime, highRetentionTime >= RetentionTime,
             lowCCS < ccs, highCCS >= ccs,
             lowMZ < mz, highMZ >= mz)][!is.na(PrimaryId)]
    setnames(dt_final_data, old = names(dt_final_data),
             new = c("destination.id", "destination.mz", "destination.rt",
                     "destination.ccs", "source.id", "source.rt", "source.mz",
                     "source.ccs", "present.in.samples.from.destination"))
  }
  return(dt_final_data)
}

# Make sample names unique by appending a numeric suffix
custom.make.unique <- function(v1, sep = ".") {
  vec <- as.numeric(ave(v1, v1, FUN = seq_along))
  inds <- vec > 1
  v1[inds] <- paste(v1[inds], vec[inds], sep = sep)
  v1
}

# Check whether a UNIFI samples datatable matches the loaded marker table
checkAnalysis <- function(samples_datatable, samplemetadata) {
  cols <- names(samples_datatable)
  if ("sampleName" %in% cols) {
    setnames(samples_datatable, "sampleName", "SampleName")
  } else if (all(c("Name", "Replicate Number") %in% cols)) {
    samples_datatable[, new := do.call(paste, c(.SD, sep = "_replicate_")),
                      .SDcols = c("Name", "Replicate Number")]
    samples_datatable[, SampleName := unlist(
      custom.make.unique(as.character(samples_datatable$new), sep = "_"))]
  } else {
    samplename_col <- cols[tolower(gsub("[^a-z]", "", tolower(cols))) == "samplename"][1]
    if (!is.na(samplename_col)) {
      setnames(samples_datatable, samplename_col, "SampleName")
    } else {
      return("Could not identify sample name column")
    }
  }
  check <- dplyr::all_equal(samples_datatable[, c("SampleName")],
                             samplemetadata[, c("SampleName")],
                             ignore_row_order = TRUE)
  return(check)
}
