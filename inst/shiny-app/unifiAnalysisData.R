# Check if selected Analysis from Unifi has same samples than the loaded marker table

# duplicate names are changed by Unifi when generating the marker table, e.g. (A1, A1, A1, B1) gives (A1, A1_2, A1_3, B1)
# so we must use a custom make.unique function to append a suffix starting with 2 at the second occurence
  custom.make.unique <- function(v1, sep = '.') {
    vec <- as.numeric(ave(v1, v1, FUN = seq_along))
    inds <- vec > 1
    v1[inds] <- paste(v1[inds], vec[inds], sep = sep)
    v1
  }

checkAnalysis <- function(samples_datatable, samplemetadata){

  cols <- names(samples_datatable)

  if ("sampleName" %in% cols) {
    # arcMS / Unifi direct path: sampleName column already available
    setnames(samples_datatable, "sampleName", "SampleName")
  } else if (all(c("Name", "Replicate Number") %in% cols)) {
    # JSON path (older Unifi): build sampleName from Name + Replicate Number
    samples_datatable[, new := do.call(paste, c(.SD, sep = "_replicate_")), .SDcols = c("Name", "Replicate Number")]
    samples_datatable[, SampleName := unlist(custom.make.unique(as.character(samples_datatable$new), sep = '_'))]
  } else {
    # Fallback: try to find any column resembling a sample name
    samplename_col <- cols[tolower(gsub("[^a-z]", "", tolower(cols))) == "samplename"][1]
    if (!is.na(samplename_col)) {
      setnames(samples_datatable, samplename_col, "SampleName")
    } else {
      return("Could not identify sample name column")
    }
  }

  check <- dplyr::all_equal(samples_datatable[, c("SampleName")], samplemetadata[, c("SampleName")], ignore_row_order = TRUE)
  return(check)
}
