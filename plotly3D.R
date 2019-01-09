plotly3Dscatter <- function(sample, selectedsample, threshold, session) {

  selectedsampledata <- sample[, c("RetentionTime", "m/z", "DriftTime", noquote(selectedsample)), with=F]
  selectedsampledata <- selectedsampledata[apply(selectedsampledata[,noquote(selectedsample), with=F], MARGIN = 1, function(x) any(x > threshold)), ]
  datastack <- melt(selectedsampledata, id=c("RetentionTime","m/z","DriftTime"))

  intensities <- selectedsampledata[, get(noquote(selectedsample))]
  tmax <- max(datastack[,value])
  updateSliderInput(session, "intensitythreshold", step = 1, min = 0, max = tmax)


colors <- c('#4AC6B7', '#1972A4', '#965F8A', '#FF7070', '#C61951')

p <- plot_ly(datastack, type='scatter3d', x = ~RetentionTime, y = ~`m/z`, z = ~DriftTime, split = ~variable, size = ~value, colors = '#4AC6B7',
             marker = list(symbol = 'circle', sizemode = 'diameter'), sizes = c(1, 25)
             ) %>%
  layout(
         scene = list(xaxis = list(title = 'RT (min)',
                                   gridcolor = 'rgb(255, 255, 255)',
                                   zerolinewidth = 1,
                                   ticklen = 5,
                                   gridwidth = 2),
                      yaxis = list(title = 'm/z',
                                   gridcolor = 'rgb(255, 255, 255)',
                                   zerolinewidth = 1,
                                   ticklen = 5,
                                   gridwith = 2),
                      zaxis = list(title = 'Drift Time (ms)',
                                   gridcolor = 'rgb(255, 255, 255)',
                                   zerolinewidth = 1,
                                   ticklen = 5,
                                   gridwith = 2))
  )

 # add_trace(x = sample2$RetentionTime, y = sample2$`m/z`, z = sample2$DriftTime, size = sample2$V4, colors = '#1972A4',
  #           marker = list(symbol = 'circle', sizemode = 'diameter'), sizes = c(1, 25))
return(p)
}
