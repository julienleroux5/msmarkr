## Group comparison
#------------------

#datamatrix<-dtlist[[1]]
#samplemetadata<-dataTable0[[2]]
#samplenames <- "blanc_replicate_1"

# Function to calculate summary statistics for a group of markers
calculate_marker_group_stats <- function(marker_data) {
  if (nrow(marker_data) == 0) {
    return(data.table(
      `Number of markers` = 0,
      `Average m/z` = NA,
      `Average Retention Time (min)` = NA,
      `Average Drift Time (ms)` = NA,
      `Average Intensity` = NA,
      `Median m/z` = NA,
      `Median Retention Time (min)` = NA,
      `Median Drift Time (ms)` = NA,
      `Median Intensity` = NA,
      stringsAsFactors = FALSE
    ))
  }
  
  # Calculate mean values
  mean_mz <- mean(marker_data$mz, na.rm = TRUE)
  mean_rt <- mean(marker_data$RetentionTime, na.rm = TRUE)
  mean_dt <- if ("DriftTime" %in% colnames(marker_data)) mean(marker_data$DriftTime, na.rm = TRUE) else NA
  
  # Calculate intensity mean (average across all group columns except metadata)
  intensity_cols <- colnames(marker_data)[!colnames(marker_data) %in% c("PrimaryId", "mz", "RetentionTime", "DriftTime")]
  if (length(intensity_cols) > 0) {
    mean_intensity <- mean(rowMeans(marker_data[, ..intensity_cols], na.rm = TRUE), na.rm = TRUE)
    median_intensity <- median(rowMeans(marker_data[, ..intensity_cols], na.rm = TRUE), na.rm = TRUE)
  } else {
    mean_intensity <- NA
    median_intensity <- NA
  }
  
  # Calculate median values
  median_mz <- median(marker_data$mz, na.rm = TRUE)
  median_rt <- median(marker_data$RetentionTime, na.rm = TRUE)
  median_dt <- if ("DriftTime" %in% colnames(marker_data)) median(marker_data$DriftTime, na.rm = TRUE) else NA
  
  return(data.table(
    `Number of markers` = nrow(marker_data),
    `Average m/z` = mean_mz,
    `Average Retention Time (min)` = mean_rt,
    `Average Drift Time (ms)` = mean_dt,
    `Average Intensity` = mean_intensity,
    `Median m/z` = median_mz,
    `Median Retention Time (min)` = median_rt,
    `Median Drift Time (ms)` = median_dt,
    `Median Intensity` = median_intensity,
    stringsAsFactors = FALSE
  ))
}

# Function to create a summary table for all marker groups
create_marker_groups_summary <- function(marker_groups_data, has_drift_time = TRUE) {
  stats_list <- list()
  
  for (group_name in names(marker_groups_data)) {
    group_data <- marker_groups_data[[group_name]]
    group_stats <- calculate_marker_group_stats(group_data)
    group_stats$Group <- group_name
    stats_list[[group_name]] <- group_stats
  }
  
  if (length(stats_list) == 0) {
    return(data.table(
      Group = character(),
      `Number of markers` = integer(),
      `Average m/z` = numeric(),
      `Average Retention Time (min)` = numeric(),
      `Average Drift Time (ms)` = numeric(),
      `Average Intensity` = numeric(),
      `Median m/z` = numeric(),
      `Median Retention Time (min)` = numeric(),
      `Median Drift Time (ms)` = numeric(),
      `Median Intensity` = numeric(),
      stringsAsFactors = FALSE
    ))
  }
  
  summary_df <- rbindlist(stats_list, fill = TRUE)
  
  # Reorder columns to have Group first
  if ("Group" %in% colnames(summary_df)) {
    cols <- c("Group", setdiff(colnames(summary_df), "Group"))
    setcolorder(summary_df, cols)
  }
  
  return(summary_df)
}

Grpcomp<-function(datamatrix, samplemetadata, Graphtype, intensitythreshold){

  group <- as.factor(samplemetadata$Compgroup) #GroupID

  dt <- as.data.table(datamatrix[,PrimaryId])
  colnames(dt)<-"PrimaryId"
  # calculate intensity mean for each marker in each group
  for(i in 1:nlevels(group)) {
    samplenames <- samplemetadata[samplemetadata[,Compgroup %in% levels(group)[i]], SampleName] #GroupID
    tdt <- datamatrix[, names(datamatrix)[names(datamatrix) %in% samplenames], with=F]
    tdt[,mean:=rowMeans(.SD)]
    dt <- cbind(dt, tdt$mean)
    names(dt)[names(dt) == "V2"] <- levels(group)[i]
  }

  dt <- melt(dt, id=c("PrimaryId"))
  dt <- dt[dt[, .SD[, value] > intensitythreshold]]
  dt <- dcast(dt, PrimaryId ~ variable, value.var = "value")
  dt[is.na(dt)] <- 0

  # Get variable metadata for properties (mz, RetentionTime, DriftTime)
  variablemetadata <- datamatrix[, c("PrimaryId", "mz", "RetentionTime", "DriftTime"), with = FALSE]
  
  # Merge with intensity data
  dt_with_props <- variablemetadata[dt, on = .(PrimaryId)]
  
  #dt<-dt[,1:6]
  if (Graphtype==1){
    #Venn
    dt2<-dt[,-1]
    dt2<-dt2>0
    a<-vennCounts(dt2)
    color<- brewer.pal(5,"Set2")
    p <- vennDiagram(a, circle.col = color)
  }

  if (Graphtype==2){
    #euler
    dt2<-dt[,-1]
    dt2<-dt2>0
    p<-plot(euler(dt2, shape = "ellipse"),edges = list(col = "black"), labels=F, legend = list(labels = colnames(dt2)),
            fontsize = 20, quantities = list(col = "black" ,fontsize = 15), fill= list(fill = brewer.pal(5,"Set2"), alpha=0.6))
  }

  if (Graphtype==3){
    #Upset
    dt2<-dt[,-1]
    dt2[dt2!=0]<-1
    p<-upset(dt2, sets = colnames(dt2), mb.ratio = c(0.55, 0.45), order.by = "freq", nintersects = NA,
             main.bar.color = "dodgerblue3", sets.bar.color = "dodgerblue3", matrix.color= "dodgerblue3",
             text.scale = c(3, 2, 3, 2, 3, 3))
  }

  # Create marker group assignments
  # For each marker, determine which groups it belongs to (exclusive or common)
  groups_present <- dt2 <- dt[,-1] > 0
  
  # Create a list of markers for each possible combination
  group_names <- colnames(groups_present)
  n_groups <- length(group_names)
  
  # Generate all possible combinations (for 2-5 groups)
  marker_groups <- list()
  marker_groups_data <- list()
  
  # Helper function to get combination name
  get_combination_name <- function(present_groups) {
    if (length(present_groups) == 0) return("None")
    if (length(present_groups) == 1) return(paste("Only", present_groups))
    return(paste("Common to", paste(present_groups, collapse = ", ")))
  }
  
  # For each marker, identify which groups it belongs to
  for (i in 1:nrow(groups_present)) {
    present_in <- group_names[as.logical(groups_present[i,])]
    if (length(present_in) > 0) {
      comb_name <- get_combination_name(present_in)
      
      # Create the combination key (sorted for consistency)
      comb_key <- paste(sort(present_in), collapse = ",")
      
      if (!(comb_key %in% names(marker_groups))) {
        marker_groups[[comb_key]] <- list()
        marker_groups_data[[comb_key]] <- data.table(
          PrimaryId = character(),
          mz = numeric(),
          RetentionTime = numeric(),
          DriftTime = numeric(),
          stringsAsFactors = FALSE
        )
      }
      
      # Add marker to the appropriate group
      marker_id <- dt$PrimaryId[i]
      marker_groups[[comb_key]] <- c(marker_groups[[comb_key]], marker_id)
      
      # Add marker data with properties
      marker_row <- dt_with_props[PrimaryId == marker_id]
      if (nrow(marker_row) > 0) {
        marker_groups_data[[comb_key]] <- rbindlist(list(
          marker_groups_data[[comb_key]],
          marker_row
        ), fill = TRUE)
      }
    }
  }
  
  # Rename combinations for display
  display_names <- sapply(names(marker_groups), function(comb_key) {
    parts <- strsplit(comb_key, ",")[[1]]
    if (length(parts) == 1) {
      paste("Only", parts)
    } else {
      paste("Common to", paste(parts, collapse = ", "))
    }
  })
  names(marker_groups) <- display_names
  names(marker_groups_data) <- display_names
  
  # Return both plot and marker data
  return(list(
    plot = p,
    marker_groups = marker_groups,
    marker_groups_data = marker_groups_data,
    group_names = group_names,
    all_markers_data = dt_with_props
  ))
}
