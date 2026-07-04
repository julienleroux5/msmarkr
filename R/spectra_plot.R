#' Mirror Plot of MS1 and MS2 Spectra for a Single Marker
#'
#' Creates a head-to-tail mirror plot from one entry of an \code{mt_spectra}
#' list (as returned by \code{arcMS::get_mt_spectra()}). MS1 (low energy)
#' bars point upward; MS2 (high energy) bars point downward.
#'
#' @param entry A single list element from an \code{mt_spectra} object,
#'   containing \code{$low} and \code{$high} data.tables with columns
#'   \code{masses} and \code{intensities}.
#' @param marker_id Character. Label shown in the plot title (e.g. PrimaryId).
#'   Default \code{NULL} (no title).
#' @param ms1_color Character. Bar colour for MS1 trace. Default
#'   \code{"steelblue"}.
#' @param ms2_color Character. Bar colour for MS2 trace. Default
#'   \code{"firebrick"}.
#'
#' @return A plotly figure.
#'
#' @export
plot_spectrum <- function(entry, marker_id = NULL,
                          ms1_color = "steelblue",
                          ms2_color = "firebrick") {
  ms1 <- entry$low
  ms2 <- entry$high

  has_ms1 <- !is.null(ms1) && nrow(ms1) > 0
  has_ms2 <- !is.null(ms2) && nrow(ms2) > 0

  if (!has_ms1 && !has_ms2) {
    return(plotly::plot_ly() |>
             plotly::layout(title = paste0(marker_id, " — no spectra available"),
                            xaxis = list(title = "m/z"),
                            yaxis = list(title = "Intensity")))
  }

  # Normalise intensities to 0-100 per energy level for comparability
  normalise <- function(x) if (max(x, na.rm = TRUE) > 0) x / max(x, na.rm = TRUE) * 100 else x

  p <- plotly::plot_ly()

  if (has_ms1) {
    norm_int <- normalise(ms1$intensities)
    p <- p |> plotly::add_bars(
      x = ms1$masses, y = norm_int,
      name = "MS1 (low energy)",
      marker = list(color = ms1_color),
      hovertemplate = "m/z: %{x:.4f}<br>Intensity: %{customdata:.0f}<extra>MS1</extra>",
      customdata = ms1$intensities
    )
  }

  if (has_ms2) {
    norm_int <- normalise(ms2$intensities)
    p <- p |> plotly::add_bars(
      x = ms2$masses, y = -norm_int,
      name = "MS2 (high energy)",
      marker = list(color = ms2_color),
      hovertemplate = "m/z: %{x:.4f}<br>Intensity: %{customdata:.0f}<extra>MS2</extra>",
      customdata = ms2$intensities
    )
  }

  # y-axis: absolute-value tick labels
  tick_vals <- c(-100, -75, -50, -25, 0, 25, 50, 75, 100)
  tick_vals <- tick_vals[tick_vals >= (if (has_ms2) -100 else 0) &
                           tick_vals <= (if (has_ms1) 100 else 0)]

  source_label <- if (!is.null(entry$source_sample) && !is.na(entry$source_sample))
    paste0("<br><sup>source: ", entry$source_sample, "</sup>") else ""
  n_label      <- if (!is.null(entry$n_samples) && !is.na(entry$n_samples))
    paste0(" (n=", entry$n_samples, ")") else ""

  p |> plotly::layout(
    title      = list(text = paste0(marker_id, n_label, source_label)),
    xaxis      = list(title = "m/z"),
    yaxis      = list(title     = "Relative intensity (%)",
                      tickvals  = tick_vals,
                      ticktext  = abs(tick_vals),
                      zeroline  = TRUE,
                      zerolinewidth = 2,
                      zerolinecolor = "#333"),
    barmode    = "overlay",
    showlegend = TRUE,
    legend     = list(orientation = "h", x = 0, y = -0.15)
  )
}


#' Summarise an mt_spectra Object as a Data Table
#'
#' Converts the nested \code{mt_spectra} list returned by
#' \code{arcMS::get_mt_spectra()} into a flat \code{data.table} suitable for
#' display in a Shiny DT table or downstream analysis.
#'
#' @param mt_spectra A named list of class \code{"mt_spectra"}, as returned by
#'   \code{arcMS::get_mt_spectra()}.
#' @param variablemetadata Optional \code{data.table} (e.g. \code{mt[[2]]})
#'   with columns \code{PrimaryId}, \code{mz}, \code{RetentionTime} (and
#'   optionally \code{DriftTime}, \code{ccs}). If provided, these columns are
#'   joined to the summary.
#'
#' @return A \code{data.table} with one row per marker and columns:
#'   \code{PrimaryId}, \code{mz}, \code{RetentionTime},
#'   \code{n_samples}, \code{source_sample},
#'   \code{MS1_peaks}, \code{MS2_peaks}.
#'
#' @export
mt_spectra_summary <- function(mt_spectra, variablemetadata = NULL) {
  ids <- names(mt_spectra)

  summary <- data.table::data.table(
    PrimaryId     = ids,
    n_samples     = sapply(mt_spectra, \(x) x$n_samples %||% NA_integer_),
    source_sample = sapply(mt_spectra, \(x) {
      s <- x$source_sample
      if (is.null(s) || all(is.na(s))) NA_character_ else as.character(s[1])
    }),
    MS1_peaks     = sapply(mt_spectra, \(x)
      if (!is.null(x$low)  && nrow(x$low)  > 0) nrow(x$low)  else 0L),
    MS2_peaks     = sapply(mt_spectra, \(x)
      if (!is.null(x$high) && nrow(x$high) > 0) nrow(x$high) else 0L)
  )

  if (!is.null(variablemetadata) && "PrimaryId" %in% names(variablemetadata)) {
    meta_cols <- intersect(c("PrimaryId", "mz", "RetentionTime", "DriftTime", "ccs"),
                           names(variablemetadata))
    summary <- variablemetadata[, ..meta_cols][summary, on = "PrimaryId"]
  }

  summary
}

# Internal NULL-coalescing operator (not exported)
`%||%` <- function(a, b) if (!is.null(a)) a else b
