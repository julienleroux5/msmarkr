#' Preprocessing functions for marker table data
#'
#' @description Functions for filtering, normalizing, and preprocessing marker table data.
#'
#' @name preprocessing
NULL

#' Filter markers based on replicate presence
#'
#' @param dt Data matrix with intensities
#' @param variablemetadata Variable metadata
#' @param samplemetadata Sample metadata
#'
#' @return List containing filtered variable metadata and data matrix
#'
#' @export
repfilter <- function(dt, variablemetadata, samplemetadata) {
  group <- as.factor(samplemetadata$GroupID)

  # Create replicate filtered table
  tdtfiltered <- data.table(NULL)
  tdt <- data.table(NULL)

  # If marker present in only one or two replicates, replace by 0
  for(i in 1:nlevels(group)) {
    samplenames <- samplemetadata[samplemetadata[, GroupID %in% levels(group)[i]], SampleName]
    tdt <- dt[, names(dt)[names(dt) %in% samplenames], with = FALSE]
    test <- rowSums(tdt > 0)
    tdt[test < ncol(tdt)] <- 0
    tdtfiltered <- cbind(tdtfiltered, tdt)
  }
  
  tdtfiltered[] <- lapply(tdtfiltered, as.numeric)
  tdtfiltered <- cbind(dt[, 1], tdtfiltered)
  
  # Remove markers with only 0 values in all samples
  tdtfiltered <- tdtfiltered %>% filter_if(is.numeric, any_vars(. > 0)) %>% as.data.table()
  tdtfiltered <- merge(variablemetadata, tdtfiltered, by = "PrimaryId")
  
  newvariablemetadata = tdtfiltered[, 1:ncol(variablemetadata)]
  newdatamatrix = tdtfiltered[, -(1:ncol(variablemetadata))]
  
  return(list(newvariablemetadata, newdatamatrix))
}

#' Subtract blank samples from marker table
#'
#' @param mt Marker table list
#' @param blanksample Vector of blank sample names to subtract
#'
#' @return Marker table list with blank subtraction applied
#'
#' @export
substractblank <- function(mt, blanksample) {
  datamatrix <- mt[[1]]
  samplemetadata <- mt[[3]]
  variablemetadata <- mt[[2]]
  
  # Add PrimaryId to datamatrix for filtering
  dtsub <- cbind(variablemetadata[, 1], datamatrix)

  # Keep only blanks still present in the datamatrix
  blanksample <- blanksample[blanksample %in% names(dtsub)]

  for(sample in blanksample) {
    # Test needed if replicates have been filtered previously
    if(colSums(dtsub[, ..sample]) != 0) {
      # Keep only rows where blank is at 0
      dtsub <- dtsub[dtsub[[sample]] == 0, ]
      # Update variablemetadata based on remaining PrimaryId
      variablemetadata <- variablemetadata[PrimaryId %in% dtsub$PrimaryId]
    }
    # Remove blank column after processing
    dtsub[, (sample) := NULL]
  }

  # Remove PrimaryId column from final datamatrix
  dtsub[, PrimaryId := NULL]

  submt <- list(dtsub, variablemetadata, samplemetadata)
  return(submt)
}

#' Normalize by Internal Standard intensity
#'
#' @param dt Data matrix with intensities
#' @param ISmarker PrimaryId of the internal standard marker
#'
#' @return Normalized data matrix
#'
#' @export
ISNormalization <- function(dt, ISmarker) {
  # Separate PrimaryId column
  PrimaryIds <- dt[, "PrimaryId"]
  
  # Creates NaN values when dividing 0 by 0:
  tdtnorm <- as.data.table(mapply('/', dt[, 2:ncol(dt)], dt[PrimaryId == ISmarker, 2:ncol(dt)]))
  setnafill(tdtnorm, fill = 0)
  
  # Rounding digits to limit the size of the exported csv table
  tdtnorm = round(tdtnorm, 6)
  
  # Remove IS marker to avoid bugs in statistics (e.g. PCA scaling) due to zero variance
  tdtnorm <- cbind(PrimaryIds, tdtnorm)
  tdtnorm <- tdtnorm[!(tdtnorm$PrimaryId %in% ISmarker), ]
  
  # Remove PrimaryId column
  tdtnorm <- tdtnorm[, -1]
  
  return(tdtnorm)
}

#' Normalize by Total Intensity of sample
#'
#' @param dt Data matrix with intensities
#'
#' @return Normalized data matrix
#'
#' @export
TINormalization <- function(dt) {
  tdtnorm <- as.data.table(mapply('/', dt, colSums(dt)))
  setnafill(tdtnorm, fill = 0)
  tdtnorm = round(tdtnorm, 6)
  return(tdtnorm)
}

#' Replace zero values by minimum value
#'
#' @param dt Data matrix with intensities
#'
#' @return Data matrix with zero values replaced by minimum values
#'
#' @export
replace_zeros_with_min <- function(dt) {
  # Calculate minimum value for each row (excluding zeros)
  min_vals <- apply(dt, 1, FUN = function(x) {min(x[x > 0])})
  
  # For each column, replace 0 values by min value of the line
  for(j in 1:ncol(dt)) {
    i1 <- dt[[j]] == 0
    set(dt, i = which(i1), j = j, value = min_vals[i1])
  }
  
  return(dt)
}