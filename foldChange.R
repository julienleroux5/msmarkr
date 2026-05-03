## Fold Change
#---------------

# Function to calculate summary statistics for fold change categories
calculate_fc_category_stats <- function(fc_data, mt_data) {
  # Merge with marker properties
  variablemetadata <- mt_data[[2]]
  merged_data <- variablemetadata[fc_data, on = "PrimaryId"]
  
  # Calculate statistics for each category
  categories <- unique(merged_data$fcclass)
  stats_list <- list()
  
  for (category in categories) {
    cat_data <- merged_data[fcclass == category]
    
    if (nrow(cat_data) == 0) {
      stats_list[[as.character(category)]] <- data.table(
        Category = as.character(category),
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
      )
    } else {
      # Calculate mean values
      mean_mz <- mean(cat_data$mz, na.rm = TRUE)
      mean_rt <- mean(cat_data$RetentionTime, na.rm = TRUE)
      mean_dt <- if ("DriftTime" %in% colnames(cat_data)) mean(cat_data$DriftTime, na.rm = TRUE) else NA
      
      # Calculate intensity mean (average across all samples)
      intensity_cols <- colnames(cat_data)[grepl("Group", colnames(cat_data))]
      if (length(intensity_cols) > 0) {
        mean_intensity <- mean(rowMeans(cat_data[, ..intensity_cols], na.rm = TRUE), na.rm = TRUE)
        median_intensity <- median(rowMeans(cat_data[, ..intensity_cols], na.rm = TRUE), na.rm = TRUE)
      } else {
        mean_intensity <- NA
        median_intensity <- NA
      }
      
      # Calculate median values
      median_mz <- median(cat_data$mz, na.rm = TRUE)
      median_rt <- median(cat_data$RetentionTime, na.rm = TRUE)
      median_dt <- if ("DriftTime" %in% colnames(cat_data)) median(cat_data$DriftTime, na.rm = TRUE) else NA
      
      stats_list[[as.character(category)]] <- data.table(
        Category = as.character(category),
        `Number of markers` = nrow(cat_data),
        `Average m/z` = mean_mz,
        `Average Retention Time (min)` = mean_rt,
        `Average Drift Time (ms)` = mean_dt,
        `Average Intensity` = mean_intensity,
        `Median m/z` = median_mz,
        `Median Retention Time (min)` = median_rt,
        `Median Drift Time (ms)` = median_dt,
        `Median Intensity` = median_intensity,
        stringsAsFactors = FALSE
      )
    }
  }
  
  if (length(stats_list) == 0) {
    return(data.table(
      Category = character(),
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
  
  # Order categories logically
  category_order <- c("consistent", "eliminated", "decreased", "increased", "formed")
  summary_df$Category <- factor(summary_df$Category, levels = category_order)
  setcolorder(summary_df, c("Category", setdiff(colnames(summary_df), "Category")))
  
  return(summary_df)
}

#======Get fold change values between two samples or two groups of samples

fcValuesCalc <- function(mt, group1, group2) {
  datamatrix = cbind(mt[[2]], mt[[1]])
  samplemetadata = mt[[3]]
  g1meta = samplemetadata[samplemetadata$SampleName %in% group1,]
  g1meta$Compgroup = "Group1"
  g2meta = samplemetadata[samplemetadata$SampleName %in% group2,]
  g2meta$Compgroup = "Group2"
  selmeta = rbind(g1meta, g2meta)

  group <- as.factor(selmeta$Compgroup) #Group factors

  data = datamatrix
  dtIds <- as.data.table(data[,PrimaryId])
  colnames(dtIds) <- "PrimaryId"
  # calculate intensity mean for each marker by group
  for(i in 1:nlevels(group)) {
     samplenames <- selmeta[selmeta[,Compgroup %in% levels(group)[i]], SampleName]
     tdt <- data[, names(data)[names(data) %in% samplenames], with=F]
     tdt[,mean:=rowMeans(.SD)]
     dtIds <- cbind(dtIds, tdt$mean)
     names(dtIds)[names(dtIds) == "V2"] <- levels(group)[i]
  }
   # remove markers with 0 intensity in both group
   dtIds = dtIds[Group1 != 0 | Group2 != 0,]
   # replace zero values by small value
   setDT(dtIds)[Group1 == 0, Group1 := 0.0000000001]
   setDT(dtIds)[Group2 == 0, Group2 := 0.0000000001]
   # calculate fold change values
   dtIds[, fc:=Group2/Group1]

   # replace Inf values by large value (10)
   #t[fc == Inf,"fc"] = 10

   # add category name for each class
   dtIds = dtIds %>% mutate(fcclass =
                      case_when(fc < 0.2 ~ "eliminated",
                                fc < 0.5 & fc > 0.2 ~ "decreased",
                                fc < 2 & fc > 0.5 ~ "consistent",
                                fc < 5 & fc > 2 ~ "increased",
                                fc >= 5 ~ "formed")
   ) %>% mutate(fcclass = fct_relevel(fcclass,
             "consistent", "eliminated", "decreased",
             "increased", "formed"))

  return(dtIds)

}

fcPlotGen <- function(t) {
  g <- ggplot(t, aes(fcclass, fill=factor(fcclass)))
  ggplotly(g + geom_bar() + geom_text(stat = "count", aes(label = after_stat(count), y = after_stat(count)+100), position = position_dodge(width = 0.9)) + labs(y = "count") + theme_light() + theme(axis.title.x=element_blank(), legend.position="none") + scale_fill_brewer(palette="Spectral", direction = -1))
}

fcpropPlot <- function(fcvalues, mt, var, type) {
  # Filtrer uniquement les catégories d'intérêt en une seule opération
  fc_filtered <- fcvalues[fcclass %in% c("consistent", "eliminated", "formed"),
                          .(PrimaryId, cat = as.character(fcclass))]

  # Jointure unique au lieu de 3 subset + rbind
  df <- mt[[2]][fc_filtered, on = "PrimaryId", nomatch = NULL]
  df[, cat := fc_filtered[.SD, cat, on = "PrimaryId"]]

  colors <- c("consistent" = "#00AFBB", "eliminated" = "#E7B800", "formed" = "#FC4E07")

  if (type == 1) {
    # Density plot natif plotly
    p <- plot_ly()
    for (cat_name in unique(df$cat)) {
      subset_data <- df[cat == cat_name, get(var)]
      if (length(subset_data) > 1) {
        dens <- density(subset_data, na.rm = TRUE)
        mean_val <- mean(subset_data, na.rm = TRUE)
        max_y <- max(dens$y)
        p <- p |> add_lines(x = dens$x, y = dens$y, name = cat_name,
                            line = list(color = colors[cat_name]),
                            fill = "tozeroy", fillcolor = paste0(colors[cat_name], "40"))
        # Ligne verticale pour la moyenne
        p <- p |> add_segments(x = mean_val, xend = mean_val, y = 0, yend = max_y,
                               line = list(color = colors[cat_name], dash = "dash", width = 2),
                               showlegend = FALSE)
      }
    }
    p <- p |> layout(xaxis = list(title = var), yaxis = list(title = "Density"))
  } else {
    bw <- if (var == "RetentionTime") 2 else 50
    p <- plot_ly(df, x = as.formula(paste0("~", var)), color = ~cat,
                 colors = colors, type = "histogram") |>
      layout(barmode = "group", xaxis = list(title = var))
  }

  p
}
