#' Unified Marker Statistics Calculator
#'
#' This file contains a unified function for calculating summary statistics
#' across different analysis types (summary stats, group comparison, fold change).
#'
#' @author Your Name
#' @version 1.0

#' Calculate Summary Statistics for Markers
#'
#' This unified function calculates average and median values for marker properties
#' (m/z, retention time, drift time, intensity) for a given set of markers.
#'
#' @param marker_data A data.table containing marker data with properties
#' @param group_column Name of the column containing group/category information (optional)
#' @param include_intensity Logical indicating whether to include intensity calculations
#' @param intensity_columns Vector of column names containing intensity values
#'
#' @return A data.table with summary statistics for each group/category
#'
#' @examples
#' # For summary statistics (no grouping)
#' stats <- calculate_marker_stats(marker_data)
#'
#' # For group comparison (with grouping)
#' stats <- calculate_marker_stats(marker_data, group_column = "Group")
#'
#' # For fold change (with custom intensity columns)
#' stats <- calculate_marker_stats(marker_data, group_column = "fcclass",
#'                              intensity_columns = c("Group1", "Group2"))
calculate_marker_stats <- function(marker_data, group_column = NULL, 
                                   intensity_columns = NULL, include_intensity = TRUE) {
  
  if (!is.data.table(marker_data)) {
    stop("marker_data must be a data.table")
  }
  
  if (nrow(marker_data) == 0) {
    return(create_empty_stats_result(group_column))
  }
  
  has_grouping <- !is.null(group_column) && group_column %in% colnames(marker_data)
  
  if (has_grouping) {
    groups <- unique(marker_data[[group_column]])
    stats_list <- list()
    for (group in groups) {
      group_data <- marker_data[get(group_column) == group]
      stats_list[[as.character(group)]] <- calculate_group_stats(group_data, group, group_column, intensity_columns)
    }
    summary_df <- rbindlist(stats_list, fill = TRUE)
  } else {
    summary_df <- calculate_group_stats(marker_data, "Overall", "Sample", intensity_columns)
  }
  
  return(summary_df)
}

#' Helper function to calculate statistics for a specific group
calculate_group_stats <- function(group_data, group_name, id_column, intensity_columns = NULL) {
  if (nrow(group_data) == 0) {
    return(create_empty_stats_row(group_name, id_column))
  }
  
  mean_mz    <- mean(group_data$mz, na.rm = TRUE)
  mean_rt    <- mean(group_data$RetentionTime, na.rm = TRUE)
  mean_dt    <- if ("DriftTime" %in% colnames(group_data)) mean(group_data$DriftTime, na.rm = TRUE) else NA_real_
  median_mz  <- median(group_data$mz, na.rm = TRUE)
  median_rt  <- median(group_data$RetentionTime, na.rm = TRUE)
  median_dt  <- if ("DriftTime" %in% colnames(group_data)) median(group_data$DriftTime, na.rm = TRUE) else NA_real_
  
  # Intensity stats from the group sample columns
  if (!is.null(intensity_columns) && length(intensity_columns) > 0) {
    valid_cols <- intensity_columns[intensity_columns %in% colnames(group_data)]
    if (length(valid_cols) > 0) {
      intensity_vals <- unlist(group_data[, valid_cols, with = FALSE])
      intensity_vals <- intensity_vals[intensity_vals > 0]
      mean_intensity   <- if (length(intensity_vals) > 0) mean(intensity_vals, na.rm = TRUE) else NA_real_
      median_intensity <- if (length(intensity_vals) > 0) median(intensity_vals, na.rm = TRUE) else NA_real_
    } else {
      mean_intensity <- NA_real_; median_intensity <- NA_real_
    }
  } else {
    mean_intensity <- NA_real_; median_intensity <- NA_real_
  }
  
  result <- data.table(
    tmp_id                          = as.character(group_name),
    `Number of markers`             = nrow(group_data),
    `Average m/z`                   = mean_mz,
    `Average Retention Time (min)`  = mean_rt,
    `Average Drift Time (ms)`       = mean_dt,
    `Average Intensity`             = mean_intensity,
    `Median m/z`                    = median_mz,
    `Median Retention Time (min)`   = median_rt,
    `Median Drift Time (ms)`        = median_dt,
    `Median Intensity`              = median_intensity
  )
  setnames(result, "tmp_id", id_column)
  return(result)
}

#' Create empty statistics result
create_empty_stats_result <- function(group_column) {
  id_column <- if (is.null(group_column)) "Sample" else group_column
  result <- data.table(
    tmp_id                          = character(),
    `Number of markers`             = integer(),
    `Average m/z`                   = numeric(),
    `Average Retention Time (min)`  = numeric(),
    `Average Drift Time (ms)`       = numeric(),
    `Average Intensity`             = numeric(),
    `Median m/z`                    = numeric(),
    `Median Retention Time (min)`   = numeric(),
    `Median Drift Time (ms)`        = numeric(),
    `Median Intensity`              = numeric()
  )
  setnames(result, "tmp_id", id_column)
  return(result)
}

#' Create empty statistics row
create_empty_stats_row <- function(group_name, id_column) {
  result <- data.table(
    tmp_id                          = as.character(group_name),
    `Number of markers`             = 0L,
    `Average m/z`                   = NA_real_,
    `Average Retention Time (min)`  = NA_real_,
    `Average Drift Time (ms)`       = NA_real_,
    `Average Intensity`             = NA_real_,
    `Median m/z`                    = NA_real_,
    `Median Retention Time (min)`   = NA_real_,
    `Median Drift Time (ms)`        = NA_real_,
    `Median Intensity`              = NA_real_
  )
  setnames(result, "tmp_id", id_column)
  return(result)
}

#' Wrapper function for summary statistics (replaces Propaverage)
#'
#' @param datamatrix Data matrix with marker properties and samples
#' @param samplelist List of sample names to include
#' @return Data table with average statistics per sample
Propaverage_unified <- function(datamatrix, samplelist) {
  if("DriftTime" %in% colnames(datamatrix)) {
    selectedsampledata <- datamatrix[, c("mz", "RetentionTime","DriftTime", noquote(samplelist)), with=F]
    columnnames <- c("Sample","Average m/z", "Average Retention Time (min)", "Average Drift Time (ms)", "Average Intensity")
  } else {
    selectedsampledata <- datamatrix[, c("mz", "RetentionTime", noquote(samplelist)), with=F]
    columnnames <- c("Sample","Average m/z", "Average Retention Time (min)", "Average Intensity")
  }
  
  dt <- melt(selectedsampledata, id=c("mz","RetentionTime"))
  if ("DriftTime" %in% colnames(selectedsampledata)) {
    dt <- melt(selectedsampledata, id=c("mz","RetentionTime", "DriftTime"))
  }
  
  dt <- dt[dt[, .SD[, value] > 0]]
  dt <- as.data.table(dt)
  average <- aggregate(dt[, -1], list(dt$variable), mean)
  colnames(average) <- columnnames
  return(average)
}

#' Wrapper function for summary statistics (replaces Propmedian)
#'
#' @param datamatrix Data matrix with marker properties and samples
#' @param samplelist List of sample names to include
#' @return Data table with median statistics per sample
Propmedian_unified <- function(datamatrix, samplelist) {
  if("DriftTime" %in% colnames(datamatrix)) {
    selectedsampledata <- datamatrix[, c("mz", "RetentionTime","DriftTime", noquote(samplelist)), with=F]
    columnnames <- c("Sample","m/z median", "Retention Time median (min)", "Drift Time median (ms)", "Intensity median")
  } else {
    selectedsampledata <- datamatrix[, c("mz", "RetentionTime", noquote(samplelist)), with=F]
    columnnames <- c("Sample","m/z median", "Retention Time median (min)", "Intensity median")
  }
  
  dt <- melt(selectedsampledata, id=c("mz","RetentionTime"))
  if ("DriftTime" %in% colnames(selectedsampledata)) {
    dt <- melt(selectedsampledata, id=c("mz","RetentionTime", "DriftTime"))
  }
  
  dt <- dt[dt[, .SD[, value] > 0]]
  dt <- as.data.table(dt)
  median <- aggregate(dt[, -1], list(dt$variable), median)
  colnames(median) <- columnnames
  return(median)
}

#' Calculate statistics for group comparison marker groups
#'
#' @param marker_groups_data List of data.tables with markers for each group
#' @return Data table with summary statistics for all groups
create_marker_groups_summary_unified <- function(marker_groups_data) {
  stats_list <- list()
  
  for (group_name in names(marker_groups_data)) {
    group_data <- marker_groups_data[[group_name]]
    
    # Determine intensity columns (group columns that aren't metadata)
    intensity_cols <- colnames(group_data)[!colnames(group_data) %in% c("PrimaryId", "mz", "RetentionTime", "DriftTime", "fcclass")]
    
    group_stats <- calculate_marker_stats(group_data, group_column = NULL, 
                                         intensity_columns = intensity_cols)
    group_stats$Group <- group_name
    stats_list[[group_name]] <- group_stats
  }
  
  if (length(stats_list) == 0) {
    return(create_empty_stats_result("Group"))
  }
  
  summary_df <- rbindlist(stats_list, fill = TRUE)
  
  # Reorder columns to have Group first
  if ("Group" %in% colnames(summary_df)) {
    cols <- c("Group", setdiff(colnames(summary_df), "Group"))
    setcolorder(summary_df, cols)
  }
  
  return(summary_df)
}

#' Calculate statistics for fold change categories
#'
#' @param fc_data Fold change data with fcclass column
#' @param mt_data Full marker data for property lookup
#' @return Data table with summary statistics for each fold change category
calculate_fc_category_stats_unified <- function(fc_data, mt_data) {
  # Merge with marker properties
  variablemetadata <- mt_data[[2]]
  merged_data <- variablemetadata[fc_data, on = "PrimaryId"]
  
  # Determine intensity columns (Group columns)
  intensity_cols <- colnames(merged_data)[grepl("Group", colnames(merged_data))]
  
  # Calculate statistics by fcclass
  result <- calculate_marker_stats(merged_data, group_column = "fcclass", 
                                   intensity_columns = intensity_cols)
  
  # Order categories logically
  category_order <- c("consistent", "eliminated", "decreased", "increased", "formed")
  result$Sample <- factor(result$Sample, levels = category_order)
  
  return(result)
}