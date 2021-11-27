downloadCsvButton <- function(id, label) {
  ns <- NS(id)
    downloadButton(ns("csvexport"), label = label)
}

downloadCsvPlot <- function(id, table) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns
      output$csvexport <- downloadHandler(
        filename = function() {
              paste(ns("csvexport"), ".csv", sep="")
            },
            content = function(file) {
              write.csv(table, file, sep = ",", row.names = FALSE)
            }
      )
  })
}
