## Summary stats
#---------------

#datamatrix<-dataTable0[[1]]
#variablemetadata<-datamatrix[,1:5]
#samplemetadata<-dataTable0[[2]]
#datamatrix<-datamatrix[,-(2:5)]

#======Number of features per sample
NbMarker<-function(data, samplemetadata){
  #cat(file=stderr(), head(datamatrix), "\n")
  datamatrix<-cbind(data[[2]][,1], data[[1]])
  namesnb = names(datamatrix)
  Number<-as.data.table(colSums(datamatrix > 0))
  Number$SampleName = namesnb
  Number<-Number[-1,]
  # merge ti and samplemetadata tables to get whole number of samples (ti does not contain  ll samples when threshold is high):
  Number = Number[samplemetadata, on = .(SampleName)]
  # replace NA with 0 or mean/stdev are not calculated (return NA) leading to a shift in error bars on plotly graph:
  Number[is.na(Number)] = 0
  dt <- setDT(Number)[, .(mean(V1)), by=GroupID]
  stdev <- setDT(Number)[, .(stdev = sd(V1)), by=GroupID]
  dt <- cbind(dt, stdev$stdev)
  fig <- plot_ly(
    x = dt$GroupID,
    y = dt$V1,
    type = "bar",
    error_y = ~list(array = dt$V2, color = '#000000')
  )
  fig <- fig %>% layout(yaxis = list(title = 'Number of markers'), xaxis = list(title = 'Samples'))
  return(fig)
}

#======Total intensity of features per sample
totalIntensity<-function(data, samplemetadata){
  datamatrix<-data[[1]]
  ti = datamatrix[, lapply(.SD, sum)]
  namesti = names(ti)
  ti = as.data.table(t(ti))
  ti$SampleName = namesti
  # merge ti and samplemetadata tables to get whole number of samples (ti does not contain  ll samples when threshold is high):
  ti2 = ti[samplemetadata, on = .(SampleName)]
  # replace NA with 0 or mean/stdev are not calculated (return NA) leading to a shift in error bars on plotly graph:
  ti2[is.na(ti2)] = 0
  dt <- setDT(ti2)[, .(mean(V1)), by=GroupID]
  stdev <- setDT(ti2)[, .(stdev = sd(V1)), by=GroupID]
  dt <- cbind(dt, stdev$stdev)
  fig <- plot_ly(
    x = dt$GroupID,
    y = dt$V1,
    type = "bar",
    error_y = ~list(array = dt$V2, color = '#000000')
  )
  fig <- fig %>% layout(yaxis = list(title = 'Total intensity of markers'), xaxis = list(title = 'Samples'))
  return(fig)
}

#=====Distribution panel

#samplelist<-c("Bassin aux bois_replicate_1", "Bassin St Gervais_replicate_1", "Bassin Grd Quevilly_replicate_1")
#datamatrix<-dataTable0[[1]]
#distributionaxis<-"Area"

distribution<-function(datamatrix, samplelist, distributionaxis){

  if("DriftTime" %in% colnames(datamatrix)) {
    selectedsampledata <- datamatrix[, c("RetentionTime", "mz", "DriftTime", noquote(samplelist)), with=F]
    datastack2 <- melt(selectedsampledata, id=c("RetentionTime","mz","DriftTime"))
  } else {
    selectedsampledata <- datamatrix[, c("RetentionTime", "mz", noquote(samplelist)), with=F]
    datastack2 <- melt(selectedsampledata, id=c("RetentionTime","mz"))
  }

  datastack2 <- datastack2 %>% dplyr::filter(value > 0)
  datastack2 <- as.data.table(datastack2)

  if(distributionaxis == 1) { xvals <- datastack2$mz;                bin <- 10; xaxistitle <- "m/z" }
  if(distributionaxis == 2) { xvals <- datastack2$RetentionTime;      bin <- 15; xaxistitle <- "Retention Time (min)" }
  if(distributionaxis == 4) { xvals <- log10(datastack2$value);       bin <- 15; xaxistitle <- "log(Area)" }
  if(distributionaxis == 3) { xvals <- datastack2$DriftTime;          bin <- 15; xaxistitle <- "Drift Time (ms)" }

  # Compute shared bin breaks across all samples to ensure alignment
  breaks <- pretty(range(xvals, na.rm = TRUE), n = bin)

  p <- plot_ly(alpha = 0.5)
  for (smp in unique(datastack2$variable)) {
    x_smp <- xvals[datastack2$variable == smp]
    counts <- hist(x_smp, breaks = breaks, plot = FALSE)$counts
    p <- p %>% add_bars(
      x = breaks[-length(breaks)],
      y = counts,
      name = as.character(smp)
    )
  }

  p <- p %>% plotly::layout(
    barmode = "overlay",
    bargap = 0.1,
    xaxis = list(title = xaxistitle),
    yaxis = list(title = "Counts")
  )
  return(p)
}



#========Average and median tables panel

# Shared helper: melt datamatrix to long format, filter zero values
.melt_markers <- function(datamatrix, samplelist) {
  meta_cols <- intersect(c("mz", "RetentionTime", "DriftTime"), colnames(datamatrix))
  intensity_cols <- intersect(samplelist, colnames(datamatrix))
  cols <- c(meta_cols, intensity_cols)
  long <- melt(datamatrix[, cols, with = FALSE],
               id.vars = meta_cols,
               measure.vars = intensity_cols,
               variable.name = "Sample")
  long[value > 0]
}

Propaverage <- function(datamatrix, samplelist) {
  long   <- .melt_markers(datamatrix, samplelist)
  has_dt <- "DriftTime" %in% colnames(long)
  result <- long[, c(
    list(`Average m/z`                  = mean(mz,            na.rm = TRUE),
         `Average Retention Time (min)` = mean(RetentionTime, na.rm = TRUE),
         `Average Intensity`            = mean(value,         na.rm = TRUE)),
    if (has_dt) list(`Average Drift Time (ms)` = mean(DriftTime, na.rm = TRUE))
  ), by = .(Sample)]
  setcolorder(result, c("Sample", "Average m/z", "Average Retention Time (min)",
                        if (has_dt) "Average Drift Time (ms)", "Average Intensity"))
  result
}

Propmedian <- function(datamatrix, samplelist) {
  long   <- .melt_markers(datamatrix, samplelist)
  has_dt <- "DriftTime" %in% colnames(long)
  result <- long[, c(
    list(`Median m/z`                    = median(mz,            na.rm = TRUE),
         `Median Retention Time (min)`   = median(RetentionTime, na.rm = TRUE),
         `Median Intensity`              = median(value,         na.rm = TRUE)),
    if (has_dt) list(`Median Drift Time (ms)` = median(DriftTime, na.rm = TRUE))
  ), by = .(Sample)]
  setcolorder(result, c("Sample", "Median m/z", "Median Retention Time (min)",
                        if (has_dt) "Median Drift Time (ms)", "Median Intensity"))
  result
}



# boxplots
summaryBoxplots <- function(dtstackfiltered, session) {

p <- plot_ly(data = dtstackfiltered, x= ~variable, y = ~value, type = "box"
             , boxpoints="all", jitter = 0.3
             )

  return(p)
}

# replicates management

# set groups of samples for comparisons inside group (ex. before/after treatment)


# number of peaks (mean and sd) per groups of replicate samples

peaknumber <- function(dtfiltered) {
  peaknumber_sample <- dtfiltered[, .('number_of_peaks' = .N), by = .(variable, group, groupsample)]
  peaknumber_mean <- peaknumber_sample[, mean(number_of_peaks), by = .(group, groupsample)]
  peaknumber_sd <- peaknumber_sample[, sd(number_of_peaks), by = .(group, groupsample)]
  peaknumber <- cbind(peaknumber_mean, peaknumber_sd[, V1])

  return(peaknumber)
}

# two lines necessary?
#peaknumber$group <- factor(peaknumber$group, levels = c("blanc", "blanc ex", "pool", "brute SEC", "brute SEC - 10 ppm PFA", "décantée SEC", "décantée SEC - 10 ppm PFA", "rejet SEV 1", "rejet SEV 1 - 2 ppm PFA", "rejet SEV 2", "rejet SEV 2 - 2 ppm PFA", "rejet SEV 3", "rejet SEV 3 - 1 ppm PFA", "rejet SEV 3 - 2 ppm PFA", "rejet SEV 3 - 30 ppm PFA", "rejet SEV 3 - 100 ppm PFA", "rejet SEV 3 - NO2 - 1 ppm PFA"))
#peaknumber$groupsample <- factor(peaknumber$groupsample, levels = c("blanc", "pool", "brute SEC", "décantée SEC", "rejet SEV 1", "rejet SEV 2", "rejet SEV 3"))

# total intensity of peaks (mean and sd) per groups of replicate samples
peakintensity <- function(dtfiltered) {
  peakintensity_sample <- dtstackfiltered[, sum(value), by = .(variable, group, groupsample)]
  peakintensity_mean <- peakintensity_sample[, mean(V1), by = .(group, groupsample)]
  peakintensity_sd <- peakintensity_sample[, sd(V1), by = .(group, groupsample)]
  peakintensity <- cbind(peakintensity_mean, peakintensity_sd[, V1])
  return(peakintensity)
  }
