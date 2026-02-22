#' Statistical analysis functions for marker table data
#'
#' @description Functions for principal component analysis (PCA) and orthogonal partial least squares discriminant analysis (OPLS-DA).
#'
#' @name statistical_analysis
NULL

#' Perform PCA on marker table data
#'
#' @param dt Marker table data list
#' @param scale Logical indicating whether to scale the data
#'
#' @return PCA result object
#'
#' @export
pcaCalc <- function(dt, scale) {

  scale <- as.logical(scale)

  # Replace zero values by small values
  tx <- dt[[1]]
  for(i in seq_along(tx)) tx[[i]][tx[[i]] <= 0] <- runif(nrow(tx), 0, 0.0000000001)

  tdt <- t(tx)
  res.pca <- Morpho::prcompfast(tdt, center = TRUE, scale = scale)

  return(res.pca)
}

#' Create PCA individual plot (score plot)
#'
#' @param res.pca PCA result object
#' @param xdim X axis dimension (PC number)
#' @param ydim Y axis dimension (PC number)
#' @param samplemetadata Sample metadata
#'
#' @return Plotly scatter plot showing PCA scores
#'
#' @export
pcaIndPlot <- function(res.pca, xdim, ydim, samplemetadata) {

  xdim <- as.numeric(xdim)
  ydim <- as.numeric(ydim)
  res.pca.scores <- data.frame(res.pca$x)
  res.pca.eig <- data.frame(get_eigenvalue(res.pca))
  
  # Get percentage of variance explained
  xvarianceperc <- round(res.pca.eig[xdim, 2], 1)
  yvarianceperc <- round(res.pca.eig[ydim, 2], 1)

  if (all(is.na(samplemetadata$GroupID))) {
    col = NULL
  } else {
    col = samplemetadata[samplemetadata[, SampleName] %in% row.names(res.pca.scores), GroupID]
  }
  
  p <- plot_ly(res.pca.scores, x = res.pca.scores[[xdim]], y = res.pca.scores[[ydim]], 
                text = row.names(res.pca.scores), color = col,
                type = "scattergl", mode = "markers", marker = list(size = 11))

  p <- plotly::layout(p,
              xaxis = list(title = paste("PC ", xdim, " (", xvarianceperc, "%)", sep = "")),
              yaxis = list(title = paste("PC ", ydim, " (", yvarianceperc, "%)", sep = ""))
              )
  return(p)
}

#' Create PCA scree plot
#'
#' @param res.pca PCA result object
#'
#' @return Plotly bar plot showing variance explained by each PC
#'
#' @export
screePlot <- function(res.pca) {

  res.pca.eig <- data.frame(get_eigenvalue(res.pca))

  p <- plot_ly(x = row.names(res.pca.eig[1:6, ]), y = res.pca.eig[1:6, 2],
               type = "bar")

  return(p)
}

#' Create PCA variables plot (loadings plot)
#'
#' @param coord PCA coordinates
#' @param pcaselectedsamples Selected samples data
#' @param xdim X axis dimension (PC number)
#' @param ydim Y axis dimension (PC number)
#' @param markertype Type of marker display (1=uniform, 2=sized by intensity)
#' @param markermaxintensity Maximum intensity for marker sizing
#'
#' @return Plotly scatter plot showing PCA loadings
#'
#' @export
pcaVarPlot <- function(coord, pcaselectedsamples, xdim, ydim, markertype, markermaxintensity) {
  xdim <- as.numeric(xdim)
  ydim <- as.numeric(ydim)
  varnames = pcaselectedsamples[[2]][, PrimaryId]

  if (markertype == 2) {
    maxintensity <- markermaxintensity[, max]
    markersize = maxintensity
    markersizes <- c(0, 50)
    markersizelist <- list(symbol = 'circle', sizemode = 'diameter')
  }
  else {
    maxintensity <- "Please select 2nd type of marker in menu above"
    markersize = 3
    markersizes <- 3
    markersizelist <- NULL
  }
  
  p <- plot_ly(coord[[7]], x = coord[[xdim]], y = coord[[ydim]],
                size = markersize, sizes = markersizes, marker = markersizelist,
                type = "scattergl", mode = "markers", source = "pcaselect", 
                text = varnames)
  return(p)
}

#' Create 3D PCA plot
#'
#' @param res.pca PCA result object
#' @param xdim X axis dimension (PC number)
#' @param ydim Y axis dimension (PC number)
#' @param zdim Z axis dimension (PC number)
#' @param markersize Marker size
#' @param samplemetadata Sample metadata
#'
#' @return Plotly 3D scatter plot showing PCA scores
#'
#' @export
pca3dIndPlot <- function(res.pca, xdim, ydim, zdim, markersize, samplemetadata) {

  xdim <- as.numeric(xdim)
  ydim <- as.numeric(ydim)
  zdim <- as.numeric(zdim)
  res.pca.scores <- data.frame(res.pca$x)
  res.pca.eig <- data.frame(get_eigenvalue(res.pca))
  
  # Get percentage of variance explained
  xvarianceperc <- round(res.pca.eig[xdim, 2], 1)
  yvarianceperc <- round(res.pca.eig[ydim, 2], 1)
  zvarianceperc <- round(res.pca.eig[zdim, 2], 1)

  p <- plot_ly(res.pca.scores, x = res.pca.scores[[xdim]], y = res.pca.scores[[ydim]], 
                z = res.pca.scores[[zdim]], text = row.names(res.pca.scores),
                color = samplemetadata[samplemetadata[, SampleName] %in% row.names(res.pca.scores), GroupID],
                type = "scatter3d", mode = "markers", marker = list(size = markersize))

  p <- layout(p,
              scene = list(
                xaxis = list(title = paste("PC ", xdim, " (", xvarianceperc, "%)", sep = "")),
                yaxis = list(title = paste("PC ", ydim, " (", yvarianceperc, "%)", sep = "")),
                zaxis = list(title = paste("PC ", zdim, " (", zvarianceperc, "%)", sep = ""))
              )
             )
  return(p)
}

#' Perform OPLS-DA on marker table data
#'
#' @param dt Marker table data list
#' @param factors Vector of group factors
#' @param variablemetadata Variable metadata
#'
#' @return OPLS-DA result object
#'
#' @export
oplsCalc <- function(dt, factors, variablemetadata) {

  factors <- as.numeric(factors)
  dt <- cbind(variablemetadata[, 1], dt)
  
  # Remove variables (markers) with only 0s in all of the selected samples
  excludedt <- dt[rowSums(abs(dt[, -1])) > 0, ]

  # Transpose only afterwards for faster replacement of all negative or zero values
  tx <- excludedt[, -1]
  for(i in seq_along(tx)) tx[[i]][tx[[i]] <= 0] <- runif(nrow(tx), 0, 0.0000000001)

  x.x <- data.table::as.data.table(t(tx))
  names(x.x) <- excludedt$PrimaryId

  normalize <- TRUE
  if (normalize) {
    x.t <- t(x.x)
    x.s <- matrix(colSums(x.t), nrow = 1)
    uni = matrix(rep(1, nrow(x.t)), ncol = 1)
    area.uni <- uni %*% x.s
    x.areanorm <- x.t/area.uni
    x.areanorm = t(x.areanorm)
    x.processed <- x.areanorm
  }
  else {
    x.processed <- x.x
  }

  scaling <- "pareto"
  if (scaling == "Pareto" | scaling == "pareto" | scaling == "P" | scaling == "p") {
    x.areanorm.tc <- scale(x.processed, center = TRUE, scale = FALSE)
    all.sd <- matrix(apply(x.areanorm.tc, 2, sd), nrow = 1)
    uni.exp.all = matrix(rep(1, nrow(x.areanorm.tc)), ncol = 1)
    all.sdm = uni.exp.all %*% all.sd
    all.sqsd = sqrt(all.sdm)
    all.pareto <- x.areanorm.tc/all.sqsd
    all.processed <- as.data.table(all.pareto)
  }

  # Prepare data for OPLS-DA
  sorted = cbind(factors, all.processed)
  k = matrix(sorted[, 1], ncol = 1)
  
  Y = matrix(rep(NA, nrow(sorted)), ncol = 1)
  for (i in 1:nrow(sorted)) {
    for (l in 1:2) {
      if (sorted[i, 1] == l) {
        Y[i, ] = 0
      } else {
        Y[i, ] = 1
      }
    }
  }
  
  X = as.matrix(sorted[, -c(1, 2)], ncol = ncol(sorted) - 1)
  nf = 1
  T = c()
  P = c()
  C = c()
  W = c()
  Tortho = c()
  Portho = c()
  Wortho = c()
  Cortho = c()
  
  for (j in 1:nf) {
    w = (t(X) %*% Y) %*% solve(t(Y) %*% Y)
    w1 = t(w) %*% w
    w2 = abs(sqrt(w1))
    w = w %*% solve(w2)
    t = (X %*% w) %*% solve(t(w) %*% w)
    t1 = t(t) %*% t
    c = t(Y) %*% t %*% solve(t1)
    c1 = t(c) %*% c
    u = Y %*% c %*% solve(c1)
    u1 = t(u) %*% u
    u2 = abs(sqrt(u1))
    p = (t(X) %*% t) %*% solve(t1)
    wortho = p - w
    wortho1 = t(wortho) %*% wortho
    wortho2 = abs(sqrt(abs(wortho1)))
    wortho = wortho %*% solve(wortho2)
    tortho = X %*% wortho %*% solve(t(wortho) %*% wortho)
    tortho1 = t(tortho) %*% tortho
    portho = t(X) %*% tortho %*% solve(tortho1)
    cortho = t(Y) %*% tortho %*% solve(tortho1)
    X = X - tortho %*% t(portho)

    T = matrix(c(T, t))
    P = matrix(c(P, p))
    C = matrix(c(C, c))
    W = matrix(c(W, w))
    Tortho = matrix(c(Tortho, tortho))
    Portho = matrix(c(Portho, portho))
    Wortho = matrix(c(Wortho, wortho))
    Cortho = matrix(c(Cortho, cortho))
  }
  
  T = matrix(T, ncol = nf)
  T = scale(T, scale = FALSE, center = TRUE)
  P = matrix(P, ncol = nf)
  C = matrix(C, ncol = nf)
  W = matrix(W, ncol = nf)
  Tortho = matrix(Tortho, ncol = nf)
  Portho = matrix(Portho, ncol = nf)
  Cortho = matrix(Cortho, ncol = nf)
  Wortho = matrix(Wortho, ncol = nf)
  Xortho = Tortho %*% t(Portho)

  res.opls <- list(sorted, T, Tortho)
  return(res.opls)
}

#' Create OPLS-DA score plot
#'
#' @param res.opls OPLS-DA result object
#' @param samplenames Vector of sample names
#' @param groups Vector of group identifiers
#'
#' @return Plotly scatter plot showing OPLS-DA scores
#'
#' @export
oplsScorePlot <- function(res.opls, samplenames, groups) {

  factors <- res.opls[[1]][, 1]
  names(samplenames) <- "name"

  scoreplotdt <- data.table(
    lv1 = as.vector(res.opls[[2]]),
    lv2 = as.vector(res.opls[[3]]),
    samplenames
  )

  max.pc1 = 1.1 * (max(abs(scoreplotdt[, lv1])))
  max.pc2 = 1.1 * (max(abs(scoreplotdt[, lv2])))
  xlim = c(-max.pc1, max.pc1)
  ylim = c(-max.pc2, max.pc2)

  tutticolors = matrix(c(1, 2, 3, 4, 5, 6, 7, 8, "rosybrown4", "green4", "navy", "purple2", 
                        "orange", "pink", "chocolate2", "coral3", "khaki3", "thistle", 
                        "turquoise3", "palegreen1", "moccasin", "olivedrab3", "azure4", 
                        "gold3", "deeppink"), ncol = 1)
  
  col = c()
  for(i in 1:nrow(factors)) {
    col = c(col, tutticolors[as.numeric(factors[i]), ])
  }

  p <- ggplot(data = scoreplotdt, aes(x = scoreplotdt[, lv1], y = scoreplotdt[, lv2], 
                                      color = col, label = scoreplotdt[, samplenames])) +
    geom_point() +
    lims(x = xlim, y = ylim) +
    xlab("t1") + ylab("to1") +
    labs(color = "Groups") + stat_ellipse()

  p <- ggplotly(p)
  return(p)
}

#' Calculate OPLS-DA S-plot data
#'
#' @param variablemetadata Variable metadata
#' @param res.opls OPLS-DA result object
#'
#' @return Data table with S-plot coordinates
#'
#' @export
oplsSPlotCalc <- function(variablemetadata, res.opls) {

  s <- res.opls[[1]][, -1]
  T <- res.opls[[2]]

  p1 <- sapply(s, FUN = function(x) {cov(x, T)})

  t <- transpose(s)
  sds <- apply(t, 1, sd)
  den <- sd(T) * sds
  corr1 <- p1/den
  pcorr1 <- corr1

  splotdt <- data.table(
    "p1" = p1,
    "pcorr1" = pcorr1,
    "PrimaryId" = names(s)
  )
  
  # Manage NA values
  splotdt[is.na(splotdt)] <- 0
  return(splotdt)
}

#' Create OPLS-DA S-plot
#'
#' @param splotdt S-plot data table
#' @param type Plot type ("scattergl" or "scatter")
#' @param markertype Marker type (1=uniform, 2=sized by intensity)
#'
#' @return Plotly scatter plot showing S-plot
#'
#' @export
oplsSPlot <- function(splotdt, type, markertype) {
  if (markertype == 2) {
    markersize = splotdt$max
    markersizes <- c(0, 50)
    markersizelist <- list(symbol = 'circle', sizemode = 'diameter')
  }
  else {
    markersize = 3
    markersizes <- 3
    markersizelist <- NULL
  }

  p <- plot_ly(splotdt, x = splotdt[, p1], y = splotdt[, pcorr1],
               text = paste("Marker PrimaryID:", splotdt[, PrimaryId], 
                           "; Maximum intensity among samples :", splotdt[, max]),
               type = type, mode = "markers", source = "oplsselect",
               size = markersize, sizes = markersizes, marker = markersizelist)
  
  p <- layout(p, xaxis = list(title = "p[1]"), 
              yaxis = list(title = "p(corr)[1]"))
  return(p)
}