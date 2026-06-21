#' Compare Two Marker Tables
#'
#' Searches for markers from a \emph{source} table in a \emph{destination}
#' table using tolerance-based matching on retention time, m/z, and either
#' drift time or CCS.
#'
#' @param source A marker table list (with elements \code{$variablemetadata}
#'   and \code{$dt}).
#' @param destination A marker table list (same structure as \code{source}).
#' @param rt_tolerance Numeric. Retention time tolerance (minutes).
#' @param dt_tolerance Numeric. Drift time tolerance.
#' @param mz_tolerance Numeric. m/z tolerance (Da).
#' @param ccs_tolerance Numeric (optional). If provided, CCS is used instead
#'   of drift time for matching.
#'
#' @return A \code{data.table} with matched marker pairs from both tables,
#'   including their properties and which destination samples contain each
#'   marker.
#'
#' @export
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
    dt_final_data <- data.table::setDT(destination_data)[source_data,
      .(PrimaryId, mz, RetentionTime, DriftTime,
        i.PrimaryId, i.RetentionTime, i.mz, i.DriftTime, list_sample),
      on = .(lowRetentionTime < RetentionTime, highRetentionTime >= RetentionTime,
             lowDT < DriftTime, highDT >= DriftTime,
             lowMZ < mz, highMZ >= mz)][!is.na(PrimaryId)]
    data.table::setnames(dt_final_data, old = names(dt_final_data),
             new = c("destination.id", "destination.mz", "destination.rt",
                     "destination.dt", "source.id", "source.rt", "source.mz",
                     "source.dt", "present.in.samples.from.destination"))
  } else {
    destination_data$highCCS <- destination_data$ccs + ccs_tolerance
    destination_data$lowCCS  <- destination_data$ccs - ccs_tolerance
    dt_final_data <- data.table::setDT(destination_data)[source_data,
      .(PrimaryId, mz, RetentionTime, ccs,
        i.PrimaryId, i.RetentionTime, i.mz, i.ccs, list_sample),
      on = .(lowRetentionTime < RetentionTime, highRetentionTime >= RetentionTime,
             lowCCS < ccs, highCCS >= ccs,
             lowMZ < mz, highMZ >= mz)][!is.na(PrimaryId)]
    data.table::setnames(dt_final_data, old = names(dt_final_data),
             new = c("destination.id", "destination.mz", "destination.rt",
                     "destination.ccs", "source.id", "source.rt", "source.mz",
                     "source.ccs", "present.in.samples.from.destination"))
  }
  return(dt_final_data)
}
