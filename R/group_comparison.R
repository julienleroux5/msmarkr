#' Group Comparison Plot (Venn, Euler, or UpSet diagram)
#'
#' Compares feature presence/absence across sample groups and generates
#' a Venn diagram, Euler diagram, or UpSet plot.
#'
#' @param datamatrix A \code{data.table} with a \code{PrimaryId} column and
#'   sample intensity columns.
#' @param samplemetadata A \code{data.table} with columns \code{Compgroup} and
#'   \code{SampleName} defining the group assignment of each sample.
#' @param Graphtype Integer selecting the plot type: \code{1} = Venn diagram,
#'   \code{2} = Euler diagram, \code{3} = UpSet plot.
#' @param intensitythreshold Numeric. Markers with mean group intensity below
#'   this value are excluded.
#'
#' @return A plot object (base R for Venn, grid for Euler, UpSet for UpSet).
#'
#' @export
Grpcomp <- function(datamatrix, samplemetadata, Graphtype, intensitythreshold) {
  group <- as.factor(samplemetadata$Compgroup)
  dt <- data.table::as.data.table(datamatrix[, PrimaryId])
  colnames(dt) <- "PrimaryId"
  for (i in 1:nlevels(group)) {
    samplenames <- samplemetadata[samplemetadata[, Compgroup %in% levels(group)[i]], SampleName]
    tdt <- datamatrix[, names(datamatrix)[names(datamatrix) %in% samplenames], with = FALSE]
    tdt[, mean := rowMeans(.SD)]
    dt <- cbind(dt, tdt$mean)
    names(dt)[names(dt) == "V2"] <- levels(group)[i]
  }
  dt <- data.table::melt(dt, id = c("PrimaryId"))
  dt <- dt[dt[, .SD[, value] > intensitythreshold]]
  dt <- data.table::dcast(dt, PrimaryId ~ variable, value.var = "value")
  dt[is.na(dt)] <- 0

  if (Graphtype == 1) {
    dt2 <- dt[, -1]
    dt2 <- dt2 > 0
    a <- limma::vennCounts(dt2)
    color <- RColorBrewer::brewer.pal(5, "Set2")
    p <- limma::vennDiagram(a, circle.col = color)
  }
  if (Graphtype == 2) {
    dt2 <- dt[, -1]
    dt2 <- dt2 > 0
    p <- plot(eulerr::euler(dt2, shape = "ellipse"),
              edges = list(col = "black"), labels = FALSE,
              legend = list(labels = colnames(dt2)),
              fontsize = 20,
              quantities = list(col = "black", fontsize = 15),
              fill = list(fill = RColorBrewer::brewer.pal(5, "Set2"), alpha = 0.6))
  }
  if (Graphtype == 3) {
    dt2 <- dt[, -1]
    dt2[dt2 != 0] <- 1
    p <- UpSetR::upset(dt2, sets = colnames(dt2), mb.ratio = c(0.55, 0.45),
                       order.by = "freq", nintersects = NA,
                       main.bar.color = "dodgerblue3",
                       sets.bar.color = "dodgerblue3",
                       matrix.color = "dodgerblue3",
                       text.scale = c(3, 2, 3, 2, 3, 3))
  }
  return(p)
}
