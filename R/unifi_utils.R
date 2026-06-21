#' Make Sample Names Unique
#'
#' Appends numeric suffixes to duplicate sample names (e.g. for UNIFI data
#' where replicate injections may share a name).
#'
#' @param v1 Character vector of sample names.
#' @param sep Character separator between name and suffix (default \code{"."}).
#'
#' @return Character vector with unique names.
#'
#' @export
custom.make.unique <- function(v1, sep = ".") {
  vec <- as.numeric(ave(v1, v1, FUN = seq_along))
  inds <- vec > 1
  v1[inds] <- paste(v1[inds], vec[inds], sep = sep)
  v1
}

#' Check UNIFI Analysis Match
#'
#' Validates that a UNIFI analysis sample list matches the sample names in
#' the loaded marker table.
#'
#' @param samples_datatable A \code{data.table} of samples from the UNIFI API,
#'   containing a sample name column (auto-detected).
#' @param samplemetadata A \code{data.table} with a \code{SampleName} column.
#'
#' @return \code{TRUE} if sample names match, or a character string describing
#'   the mismatch.
#'
#' @export
checkAnalysis <- function(samples_datatable, samplemetadata) {
  cols <- names(samples_datatable)
  if ("sampleName" %in% cols) {
    data.table::setnames(samples_datatable, "sampleName", "SampleName")
  } else if (all(c("Name", "Replicate Number") %in% cols)) {
    samples_datatable[, new := do.call(paste, c(.SD, sep = "_replicate_")),
                      .SDcols = c("Name", "Replicate Number")]
    samples_datatable[, SampleName := unlist(
      custom.make.unique(as.character(samples_datatable$new), sep = "_"))]
  } else {
    samplename_col <- cols[tolower(gsub("[^a-z]", "", tolower(cols))) == "samplename"][1]
    if (!is.na(samplename_col)) {
      data.table::setnames(samples_datatable, samplename_col, "SampleName")
    } else {
      return("Could not identify sample name column")
    }
  }
  check <- dplyr::all_equal(samples_datatable[, c("SampleName")],
                             samplemetadata[, c("SampleName")],
                             ignore_row_order = TRUE)
  return(check)
}
