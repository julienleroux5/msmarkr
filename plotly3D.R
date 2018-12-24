plotly3Dscatter <- function(sample, sample2) {
  

colors <- c('#4AC6B7', '#1972A4', '#965F8A', '#FF7070', '#C61951')

p <- plot_ly(sample, type='scatter3d', x = ~RetentionTime, y = ~`m/z`, z = ~DriftTime, size = ~V4, colors = '#4AC6B7',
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
                                   gridwith = 2)),
         paper_bgcolor = 'rgb(243, 243, 243)',
         plot_bgcolor = 'rgb(243, 243, 243)') %>%
  
  add_trace(x = sample2$RetentionTime, y = sample2$`m/z`, z = sample2$DriftTime, size = sample2$V4, colors = '#1972A4',
             marker = list(symbol = 'circle', sizemode = 'diameter'), sizes = c(1, 25))
return(p)
}

plotly2Dscattergl <- function(sample) {
  

  p <- plot_ly(sample, type='scattergl', mode="markers", x = ~RetentionTime, y = ~`m/z`, size = ~V4, colors = '#4AC6B7',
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
                                gridwith = 2)
                   ),
      paper_bgcolor = 'rgb(243, 243, 243)',
      plot_bgcolor = 'rgb(243, 243, 243)') 
  return(p)
}
