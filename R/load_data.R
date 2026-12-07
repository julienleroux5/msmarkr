#' Load and prepare marker table data
#'
#' @description Functions to import marker tables from various sources (UNIFI CSV, MZmine CSV, RDS files)
#' and prepare them for analysis.
#'
#' @name load_data
NULL

#' Import and prepare marker table from UNIFI CSV file
#'
#' @param dt Data table containing marker data from UNIFI
#' @param mtname Name of the marker table file
#'
#' @return A list containing:
#' \describe{
#'   \item{dt}{Data matrix with intensities}
#'   \item{variablemetadata}{Metadata about variables (mz, RT, DT, etc.)}
#'   \item{samplemetadata}{Metadata about samples}
#'   \item{mtmetadata}{Metadata about the marker table itself}
#' }
#'
#' @export
#' @examples
#' # data <- fread("markertable.csv")
#' # result <- markertable_prep(data, "markertable.csv")
markertable_prep <- function(dt, mtname) {

  # Transpose is much faster than t()
  dtrows <- names(dt)
  dtcols <- as.list(c(dt[, 1]))
  dtcols[[1]][1] <- "mz"
  
  # Get table of sample metadata (sample name, sample group ID, sample type)
  samplemetadata <- dt[-(1:4), .(PrimaryId, `Group ID`, `Sample type`)]
  if (samplemetadata[1, 1] == "ccs")
    samplemetadata <- samplemetadata[-1, ]
  colnames(samplemetadata) <- c("SampleName", "GroupID", "SampleType")

  dt2 <- dt[, -(1:9)]
  dtrows2 <- dtrows[-(1:9)]
  
  # Following tdt table contains all intensities and variablemetadata columns (mz, rt, dt if present, comment)
  tdt <- transpose(dt2)
  
  # Adding PrimaryId column
  tdt <- cbind(dtrows2, tdt)
  setnames(tdt, old = names(tdt), new = c("PrimaryId", dtcols[[1]]))
  
  # Check if DriftTime column is present
  if (!"DriftTime" %in% colnames(tdt)) {
    variablemetadata <- tdt[, 1:4]
    tdtf <- tdt[, -(1:4)]
  } else {
    variablemetadata <- tdt[, 1:5]
    tdtf <- tdt[, -(1:5)]
  }
  
  if ("ccs" %in% names(tdt)) {
    variablemetadata <- cbind(variablemetadata, ccs = tdt$ccs)
    tdtf <- tdt[, -(1:6)]
  }

  mtmetadata <- list("rawmtname" = mtname)

  dtlist <- list("dt" = tdtf, "variablemetadata" = variablemetadata, 
                 "samplemetadata" = samplemetadata, "mtmetadata" = mtmetadata)
  return(dtlist)
}

#' Import and prepare marker table from MZmine CSV file
#'
#' @param featureList Data table containing feature list from MZmine
#' @param mtname Name of the marker table file
#'
#' @return A list containing the same structure as markertable_prep()
#'
#' @export
markertable_prep_mzmine <- function(featureList, mtname) {
  fl = featureList
  vartable = fl[, c("rt", "mz", "ion_mobility")]
  vartable = vartable[, PrimaryId := paste(mz, rt, ion_mobility, sep = "_")]
  setcolorder(vartable, c("PrimaryId", "mz", "rt", "ion_mobility"))
  setnames(vartable, c("PrimaryId", "mz", "rt", "ion_mobility"), 
            c("PrimaryId", "mz", "RetentionTime", "DriftTime"))

  samplestable = select(fl, contains("datafile"))
  samplestable = select(samplestable, contains("area"))
  # Replace NA by 0
  samplestable[is.na(samplestable)] = 0

  samplenames = substring(names(samplestable), 10, nchar(names(samplestable)) - 10)
  samplenames = stringr::str_remove(samplenames, "\\.")

  setnames(samplestable, names(samplestable), samplenames)

  samplemetadata = data.frame("SampleName" = names(samplestable))
  samplemetadata2 = setNames(data.table(matrix(nrow = nrow(samplemetadata), ncol = 2)), 
                            c("GroupID", "SampleType"))
  samplemeta = cbind(samplemetadata, samplemetadata2)
  samplemeta = as.data.table(samplemeta)

  mtmetadata <- list("rawmtname" = mtname)

  dtlist <- list("dt" = samplestable, "variablemetadata" = vartable, 
                 "samplemetadata" = samplemeta, "mtmetadata" = mtmetadata)
  return(dtlist)
}

#' Import and prepare marker table from RDS file (patRoon featureGroups object)
#'
#' @param rdsfile FeatureGroups object from patRoon
#' @param mtname Name of the marker table file
#'
#' @return A list containing the same structure as markertable_prep()
#'
#' @export
markertable_prep_rds <- function(rdsfile, mtname) {
  # rdsfile <- readRDS("/path/to/file.rds")
  dtrows <- names(rdsfile@groups)
  dt <- rdsfile@groups
  tdt <- transpose(dt)
  setnames(tdt, old = names(tdt), new = rdsfile@analysisInfo[["analysis"]])
  
  if (!is.null(rdsfile@groupInfo[["dts"]])) {
    dts = rdsfile@groupInfo[["dts"]]
  } else {
    dts = 0
  }

  # Get table of variables metadata (PrimaryId, m/z, RT and DT (if any) of all markers)
  variablemetadata <- data.table(
    PrimaryId = dtrows,
    mz = rdsfile@groupInfo[["mzs"]],
    RetentionTime = rdsfile@groupInfo[["rts"]] / 60,
    DriftTime = dts,
    Comment = NA
  )
  
  # Get table of sample metadata (sample name, sample group ID, sample type)
  samplemetadata <- data.table(
    SampleName = rdsfile@analysisInfo[["analysis"]],
    GroupID = rdsfile@analysisInfo[["group"]],
    SampleType = "unknown"
  )

  mtmetadata <- list("rawmtname" = mtname)

  dtlist <- list("dt" = tdt, "variablemetadata" = variablemetadata, 
                 "samplemetadata" = samplemetadata, "mtmetadata" = mtmetadata)
  return(dtlist)
}

#' Prepare Marker Table Data for Plotting
#'
#' Selects samples from a marker table, binds variable metadata, melts to long
#' format, and optionally filters by intensity threshold. This is the standard
#' way to prepare data for visualization functions such as
#' \code{\link{plotly2Dscattergl}}, \code{\link{plotly3Dscatter}}, and
#' \code{\link{rawPlot}}.
#'
#' @param mt A marker table list as returned by \code{\link{markertable_prep}}
#'   (elements: \code{[[1]]} data matrix, \code{[[2]]} variable metadata,
#'   \code{[[3]]} sample metadata).
#' @param samples Character vector of sample names to include. If \code{NULL}
#'   (default), all samples are included.
#' @param threshold Numeric. Rows with \code{value <= threshold} are removed.
#'   Default \code{0} keeps all positive intensities.
#'
#' @return A \code{data.table} in long format with columns from the variable
#'   metadata (e.g. \code{PrimaryId}, \code{mz}, \code{RetentionTime},
#'   \code{DriftTime}), plus \code{variable} (sample name) and \code{value}
#'   (intensity).
#'
#' @export
prepare_plot_data <- function(mt, samples = NULL, threshold = 0) {
  datamatrix <- data.table::copy(mt[[1]])
  variablemetadata <- mt[[2]]

  # Select samples

  if (!is.null(samples)) {
    available <- intersect(samples, names(datamatrix))
    if (length(available) == 0) {
      stop("None of the requested samples were found in the data matrix.", call. = FALSE)
    }
    datamatrix <- datamatrix[, available, with = FALSE]
  }

  # Bind metadata + data, then melt
  combined <- cbind(variablemetadata, datamatrix)
  id_vars <- names(variablemetadata)
  datastack <- data.table::melt(combined, id.vars = id_vars,
                                variable.name = "variable", value.name = "value")

  # Always filter: removes zero-intensity rows when threshold = 0
  datastack <- datastack[value > threshold]

  datastack
}

#' @rdname prepare_plot_data
#' @usage markertable_melt(dt)
#' @param dt Ignored. This function is deprecated.
#' @export
markertable_melt <- function(dt) {
  .Deprecated("prepare_plot_data")
  prepare_plot_data(dt)
}