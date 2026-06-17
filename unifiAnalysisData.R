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

if (length(samples_datatable) != 1) {
# in older versions of Unifi, sample names in marker tables combine the sample name and the replicate number, and add a suffix in case of duplicates (function above)
 samples_datatable[, new := do.call(paste, c(.SD, sep = "_replicate_")), .SDcols = c("Name","Replicate Number")]
 samples_datatable[, sampleName := unlist(custom.make.unique(as.character(samples_datatable$new), sep = '_'))]
}
  setnames(samples_datatable, "sampleName", "SampleName")
# in recent versions (with waters_connect), sampleName is directly accessible
 check <- dplyr::all_equal(samples_datatable[, c("SampleName")], samplemetadata[, c("SampleName")], ignore_row_order = TRUE)

  # check <- samples_datatable[, c("SampleName")]
  # check$new2 <- samplemetadata[,c("SampleName")]
  return(check)
}
