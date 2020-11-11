plotly3Dscatter <- function(selecteddata, threshold, bubblesize, session) {

  # selectedsampledata <- sample[, c("RetentionTime", "m/z", "DriftTime", noquote(selectedsample)), with=F]
  # selectedsampledata <- selectedsampledata[apply(selectedsampledata[,noquote(selectedsample), with=F], MARGIN = 1, function(x) any(x > threshold)), ]
  # datastack <- melt(selectedsampledata, id=c("RetentionTime","m/z","DriftTime"))

  # intensities <- selectedsampledata[, get(noquote(selectedsample))]
  tmax <- max(selecteddata[,value])
  updateSliderInput(session, "intensitythreshold", step = 1, min = 0, max = tmax)

p <- plot_ly(selecteddata, type='scatter3d', mode='markers', x = ~RetentionTime, y = ~`m/z`, z = ~DriftTime, split = ~variable, size = ~value, colors = '#4AC6B7', key = ~PrimaryId, source = "rawplotselect",
             marker = list(symbol = 'circle', sizemode = 'diameter'),
             sizes = bubblesize,
             text = paste("RT (min):", selecteddata[,RetentionTime], "; m/z:", selecteddata[,`m/z`], "; Drift Time (ms):", selecteddata[,DriftTime], "; intensity:", selecteddata[,value])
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
                                   gridwith = 2)
                   ),
                   legend = list(x=0, y=-0.3)
  )
return(p)
}
