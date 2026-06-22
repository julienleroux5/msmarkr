#' Convert Drift Time to CCS via the UNIFI / Waters Connect API
#'
#' Requests calibrated collision cross-section (CCS) values from the UNIFI or
#' Waters Connect API for every marker in the variable metadata, using a
#' two-step workflow:
#' \enumerate{
#'   \item Fetch the aligned drift-time bin table for the target sample
#'     (\code{arcMS::convert_bin_to_aligned_drifttime}).
#'   \item Convert the best-matching bin of each marker to CCS
#'     (\code{arcMS::convert_bin_to_ccs}).
#' }
#' The CCS values are added as a new \code{ccs} column in
#' \code{mt[[2]]} (variable metadata) and the updated marker table list is
#' returned.
#'
#' @param mt A marker table list as returned by
#'   \code{\link{markertable_prep}} or equivalent.
#' @param sample_id Character. The UNIFI / Waters Connect sample UUID to use
#'   for CCS calibration. Obtain from the API via
#'   \code{arcMS::analyses_samples()} or from the app's sample selection table.
#' @param connection_params A connection object created by
#'   \code{arcMS::create_connection_params()}.
#' @param bins Integer vector of drift-time bins to scan per marker.
#'   Default \code{1:200}.
#' @param verbose Logical. Print progress messages. Default \code{TRUE}.
#'
#' @return The input \code{mt} list with a \code{ccs} column (rounded to 2
#'   decimal places) added to \code{mt[[2]]}.
#'
#' @export
convert_dt_to_ccs <- function(mt, sample_id, connection_params,
                               bins = 1L:200L, verbose = TRUE) {
  if (!requireNamespace("arcMS", quietly = TRUE))
    stop("Package 'arcMS' is required for DT-to-CCS conversion.", call. = FALSE)

  vm       <- mt[[2]]
  n_markers <- nrow(vm)
  n_bins    <- length(bins)

  if (!"DriftTime" %in% names(vm))
    stop("Variable metadata does not contain a 'DriftTime' column.", call. = FALSE)
  if (!"mz" %in% names(vm) || !"RetentionTime" %in% names(vm))
    stop("Variable metadata must contain 'mz' and 'RetentionTime' columns.", call. = FALSE)

  # Step 1: fetch aligned DT for every (bin × marker mz) pair in one API call
  if (verbose) message("Step 1/2: fetching aligned drift-time bins for ",
                       n_markers, " markers...")
  aligned_dts <- arcMS::convert_bin_to_aligned_drifttime(
    sample_id         = sample_id,
    bins              = rep(bins, times = n_markers),
    mzs               = rep(vm$mz, each = n_bins),
    connection_params = connection_params
  )

  # Reshape to n_bins × n_markers, pick the bin closest to each marker's DT
  aligned_dt_matrix <- matrix(aligned_dts, nrow = n_bins, ncol = n_markers)
  best_bins <- integer(n_markers)
  for (i in seq_len(n_markers)) {
    col       <- aligned_dt_matrix[, i]
    valid_idx <- which(col > 0)
    if (length(valid_idx) == 0L) {
      best_bins[i] <- bins[1L]   # fallback when calibration returned nothing
    } else {
      best_local  <- which.min(abs(col[valid_idx] - vm$DriftTime[i]))
      best_bins[i] <- bins[valid_idx[best_local]]
    }
  }

  # Step 2: convert best bins to CCS in one API call
  if (verbose) message("Step 2/2: converting bins to CCS values...")
  marker_data <- data.table::data.table(
    bin = best_bins,
    mz  = vm$mz,
    rt  = vm$RetentionTime
  )
  sd_obj <- methods::new("sample_dataset",
    sample_data            = marker_data,
    sample_metadata        = data.table::data.table(id = sample_id),
    spectrum_metadata      = data.table::data.table(),
    sample_metadata_json   = "",
    spectrum_metadata_json = ""
  )
  sd_result  <- arcMS::convert_bin_to_ccs(sd_obj, connection_params = connection_params)
  ccs_values <- round(arcMS::get_sample_data(sd_result)$ccs, 2)

  mt[[2]][, ccs := ccs_values]
  if (verbose) message("CCS conversion complete: ", n_markers, " values added.")
  mt
}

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
