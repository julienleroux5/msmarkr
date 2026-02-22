#' Kendrick mass analysis functions
#'
#' @description Functions for Kendrick mass defect analysis and visualization.
#'
#' @name kendrick_analysis
NULL

#' Calculate Kendrick mass for a given molecular formula
#'
#' @param kendrickratiogroup Character string representing the Kendrick ratio group (e.g., "CH2")
#'
#' @return Data frame with molecular information and Kendrick ratio
#'
#' @export
kendrickMassCalc <- function(kendrickratiogroup) {
  masses <- getMolecule(kendrickratiogroup)
  masses <- as.data.frame(masses)
  masses$NM <- round(masses$exactmass, 0)
  masses$kendrickratio <- masses$NM / masses$exactmass
  return(masses)
}

#' Calculate Kendrick mass values for marker data
#'
#' @param datamatrix Data matrix with marker intensities and metadata
#' @param masses Data frame with Kendrick mass information
#'
#' @return Data table with Kendrick mass values added
#'
#' @export
calcKendrick <- function(datamatrix, masses) {
  if (!"DriftTime" %in% colnames(datamatrix)) {
    dt <- melt(datamatrix, id = c("PrimaryId", "RetentionTime", "mz"))
  } else {
    dt <- melt(datamatrix, id = c("PrimaryId", "RetentionTime", "mz", "DriftTime"))
  }
  
  dt <- dt[value > 0, ]

  # CH2 gives two lines (one with isotopes, one with relative proportion of isotopes) so must select first value:
  dt$KM <- dt$mz * masses$kendrickratio[1]
  dt$KMn <- round(dt$KM, 0)
  dt$KMD <- round(dt$KMn - dt$KM, 4)
  return(dt)
}

#' Perform Kendrick mass comparison between two samples
#'
#' @param datamatrix Data matrix with marker intensities and metadata
#' @param sample1 Name of first sample for comparison
#' @param sample2 Name of second sample for comparison
#' @param masses Data frame with Kendrick mass information
#' @param mode Comparison mode (1 or 2)
#' @param diffthreshold Difference threshold for considering changes
#'
#' @return Data table with Kendrick mass comparison results
#'
#' @export
kendrickComp <- function(datamatrix, sample1, sample2, masses, mode, diffthreshold) {
  s1 <- noquote(sample1)
  s2 <- noquote(sample2)

  # Selection of variables:
  if (!"DriftTime" %in% colnames(datamatrix)) {
    dt <- datamatrix[, c("PrimaryId", "RetentionTime", "mz", ..s1, ..s2), with = FALSE]
    dt2 <- melt(dt, id = c("PrimaryId", "mz", "RetentionTime"))
  } else {
    dt <- datamatrix[, c("PrimaryId", "RetentionTime", "mz", "DriftTime", ..s1, ..s2), with = FALSE]
    dt2 <- melt(dt, id = c("PrimaryId", "mz", "DriftTime", "RetentionTime"))
  }
  
  dt2 <- dt2[value > 0, ]
  kendrickratio <- masses$kendrickratio[1]
  dt2[, KM := mz * kendrickratio]
  dt2[, NKM := round(KM, 0)]
  dt2[, KMD := NKM - KM]  # Not rounded now as in calcKendrick() function
  
  if (!"DriftTime" %in% colnames(datamatrix)) {
    dt3 <- dcast(dt2, PrimaryId + mz + RetentionTime + KM + NKM + KMD ~ variable, fill = 0)
  } else {
    dt3 <- dcast(dt2, PrimaryId + mz + DriftTime + RetentionTime + KM + NKM + KMD ~ variable, fill = 0)
  }

  dt3[, inc := ifelse((dt3[, ..s2] - dt3[, ..s1]) * 100 / dt3[, ..s2] > diffthreshold, TRUE, FALSE)]
  dt3[, dec := ifelse((dt3[, ..s1] - dt3[, ..s2]) * 100 / dt3[, ..s1] > diffthreshold, TRUE, FALSE)]
  dt3[, KMR := round(KM / 5, 4) * 5]
  dt3[, KMDR := round(KMD * 5, 3) / 5]

  dtinc <- dt3[inc == TRUE]
  dtdec <- dt3[dec == TRUE]

  # Filter all peaks having same KMD values in precursors table (dtdec) and products table (dtinc)
  dtdecfiltered <- dtdec[dtdec[, KMDR] %in% intersect(dtdec[, KMDR], dtinc[, KMDR]), ]
  dtincfiltered <- dtinc[dtinc[, KMDR] %in% intersect(dtdec[, KMDR], dtinc[, KMDR]), ]

  if (mode == 1) {
    rexactmass <- round(masses["exactmass"][1, ], 0)
  } else {
    rexactmass <- -round(masses["exactmass"][1, ], 0)
  }
  
  precursors <- dt3[dt3[, KMR] %in% intersect(dtdecfiltered[, KMR], dtincfiltered[, KMR - rexactmass]), ]
  products <- dt3[dt3[, KMR] %in% intersect(dtdecfiltered[, KMR + rexactmass], dtincfiltered[, KMR]), ]

  # Keep precursors decreasing in 2nd sample and products increasing in 2nd sample
  precursors <- precursors[dec == TRUE]
  products <- products[inc == TRUE]

  precursors[, NKMprod := NKM + rexactmass]
  precursors[, NKMprod2 := NKMprod]

  precursors[, join_KMR := KMR]
  products[, join_KMR := KMR]

  # Merge lines with NKMprod = NKM
  setkey(precursors, NKMprod, join_KMR)
  setkey(products, NKM, join_KMR)
  
  if (mode == 1) {
    merge <- precursors[products, roll = TRUE]
    merge[, NKMprec := NKM]
  } else {
    merge <- products[precursors, roll = TRUE]
    merge[, NKMprec := i.NKM]
  }

  return(merge)
}

#' Create Kendrick analysis plot comparing two samples
#'
#' @param df Data frame with Kendrick comparison data
#' @param threshold Intensity threshold
#' @param bubblesize Bubble size range
#' @param sample1 Name of first sample
#' @param sample2 Name of second sample
#' @param session Shiny session (optional)
#'
#' @return Plotly scatter plot showing Kendrick analysis results
#'
#' @export
ka_kendrickPlot <- function(df, threshold, bubblesize, sample1, sample2, session = NULL) {

  if("DriftTime" %in% colnames(df)) {
    hovertext1 = paste("RT (min):", df[, RetentionTime], "; m/z:", df[, mz], 
                      "; Drift Time (ms):", df[, DriftTime])
    hovertext2 = paste("RT (min):", df[, i.RetentionTime], "; m/z:", df[, i.mz], 
                      "; Drift Time (ms):", df[, i.DriftTime])
  } else {
    hovertext1 = paste("RT (min):", df[, RetentionTime], "; m/z:", df[, mz])
    hovertext2 = paste("RT (min):", df[, i.RetentionTime], "; m/z:", df[, i.mz])
  }

  p <- plot_ly(x = df[, NKMprec], y = df[, KMD], type = "scatter", name = sample1,
               marker = list(size = 10, color = 'rgba(255,90,90,.9'),
               text = hovertext1)
  
  p <- add_trace(p, x = df[, NKMprod2], y = df[, i.KMD], name = sample2,
                marker = list(size = 10, color = 'rgba(90,90,90,.9'),
                text = hovertext2)
  
  p <- layout(p,
             xaxis = list(title = "Nominal Kendrick Mass"),
             yaxis = list(title = "Kendrick Mass Defect")
            )
  p
}