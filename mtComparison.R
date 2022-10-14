compare_mt <- function(source, destination, rt_tolerance, dt_tolerance, mz_tolerance, ccs_tolerance){

    source_data = source$variablemetadata

    # get list of samples where each marker is present, add the lists in a new column
    sample <- destination$dt
    sample = cbind(sample, list_sample = apply(sample > 0, 1, \(x) if (any(x)) names(x)[x]))
    destination_data = destination$variablemetadata
    destination_data$list_sample = sample$list_sample
    destination_data$list_sample <- vapply(destination_data$list_sample, paste, collapse = ", ", character(1L))

    # add columns with tolerances in the destination table (markers from the source table will be searched in the destination table within those column values)
    destination_data$lowRetentionTime = destination_data$RetentionTime - rt_tolerance
    destination_data$highRetentionTime = destination_data$RetentionTime + rt_tolerance

    destination_data$lowMZ = destination_data$mz - mz_tolerance
    destination_data$highMZ = destination_data$mz + mz_tolerance

      if (missing(ccs_tolerance)) {
         destination_data$highDT = destination_data$DriftTime + dt_tolerance
         destination_data$lowDT = destination_data$DriftTime - dt_tolerance

         # use data.table non-equi join (ex. https://medium.com/analytics-vidhya/r-data-table-joins-48f00b46ce29) (also named fuzzy join - https://stackoverflow.com/questions/55550325/fuzzyjoin-two-data-frames-using-data-table)
        dt_final_data <- setDT(destination_data)[source_data,
                                    .(PrimaryId, mz, RetentionTime, DriftTime, i.PrimaryId, i.RetentionTime, i.mz, i.DriftTime, list_sample),
                                    on = .(lowRetentionTime < RetentionTime, highRetentionTime >= RetentionTime, lowDT < DriftTime, highDT >= DriftTime, lowMZ < mz, highMZ >= mz)][!is.na(PrimaryId)]

        setnames(dt_final_data,  old = names(dt_final_data), new = c("destination.id", "destination.mz", "destination.rt", "destination.dt", "source.id", "source.rt", "source.mz", "source.dt", "present.in.samples.from.destination"))

      } else {
         destination_data$highCCS = destination_data$ccs + ccs_tolerance
         destination_data$lowCCS = destination_data$ccs - ccs_tolerance

         # use data.table non-equi join (ex. https://medium.com/analytics-vidhya/r-data-table-joins-48f00b46ce29) (also named fuzzy join - https://stackoverflow.com/questions/55550325/fuzzyjoin-two-data-frames-using-data-table)
        dt_final_data <- setDT(destination_data)[source_data,
                                    .(PrimaryId, mz, RetentionTime, ccs, i.PrimaryId, i.RetentionTime, i.mz, i.ccs, list_sample),
                                    on = .(lowRetentionTime < RetentionTime, highRetentionTime >= RetentionTime, lowCCS < ccs, highCCS >= ccs, lowMZ < mz, highMZ >= mz)][!is.na(PrimaryId)]

        setnames(dt_final_data,  old = names(dt_final_data), new = c("destination.id", "destination.mz", "destination.rt", "destination.ccs", "source.id", "source.rt", "source.mz", "source.ccs", "present.in.samples.from.destination"))
      }




   return(dt_final_data)
}
