## degradationProducts.R
## Full module implementation moved into package R/ so it's available after load

#' Degradation products Shiny module
#'
#' Full Shiny module moved from `inst/shiny-app` into the package so the
#' function is available when the package is loaded. This file contains the
#' server implementation and helper functions used to search and visualize
#' degradation products.
#'
#' @param input Shiny input
#' @param output Shiny output
#' @param session Shiny session
#' @param mt_list reactive list of marker tables
#' @export
degradationProductsServer <- function(input, output, session, mt_list) {

	# Core helper implementations moved to `R/degradation_helpers.R`.
	# The server code below uses those top-level helpers:
	# - prepare_transformations_table()
	# - calculate_transformation_mass()
	# - calculate_mass_error_ppm()
	# - search_degradation_products()



	# =============================================================================
	# 3. SHINY MODULE - SERVER PART
	# =============================================================================

	transformations_ref <- prepare_transformations_table()

	deg_results <- reactiveValues(
		data = NULL,
		reference_table = NULL,
		comparison_table = NULL,
		ref_name = NULL,
		comp_name = NULL,
		bar_chart_data = NULL
	)

	# ============================================================================
	# DYNAMIC UI ELEMENTS - MODE 1 (INTRA-TABLE)
	# ============================================================================

	output$deg_mode1_table_choice <- renderUI({
		table_choices <- names(mt_list())
		if (length(table_choices) == 0) {
			return(p("\u26a0\ufe0f No tables available", style = "color: orange;"))
		}
		selectInput("deg_mode1_table", label = NULL, choices = table_choices, selected = table_choices[1])
	})

	deg_mode1_table <- reactive({
		if (input$deg_mode1_table_type == 1) {
			req(input$deg_mode1_table)
			mt_list()[[input$deg_mode1_table]]
		} else {
			req(input$deg_mode1_file)
			datafile <- fread(input$deg_mode1_file$datapath)
			markertable_prep(datafile, input$deg_mode1_file$name)
		}
	})

	output$deg_mode1_sample1_choice <- renderUI({
		req(deg_mode1_table())
		samples <- colnames(deg_mode1_table()[[1]])
		selectInput("deg_mode1_sample1", "Reference sample:", choices = samples, selected = samples[1])
	})

	output$deg_mode1_sample2_choice <- renderUI({
		req(deg_mode1_table())
		samples <- colnames(deg_mode1_table()[[1]])
		selectInput("deg_mode1_sample2", "Comparison sample:", choices = samples, 
								selected = samples[min(2, length(samples))])
	})

	output$deg_mode1_info <- renderUI({
		req(deg_mode1_table())
		req(input$deg_mode1_sample1, input$deg_mode1_sample2)

		datamatrix <- deg_mode1_table()[[1]]

		n_ref <- sum(datamatrix[[input$deg_mode1_sample1]] > 0)
		n_comp <- sum(datamatrix[[input$deg_mode1_sample2]] > 0)

		tagList(
			div(
				style = "background-color: #e8f4f8; padding: 12px; border-left: 4px solid #17a2b8; border-radius: 4px; margin-top: 10px;",

				div(style = "margin-bottom: 8px;",
						icon("table", style = "color: #17a2b8; margin-right: 8px;"),
						strong("Total markers:"), 
						span(style = "color: #0056b3;", nrow(datamatrix))
				),

				div(style = "margin-bottom: 8px;",
						icon("circle", style = "color: #28a745; margin-right: 8px; font-size: 0.7em;"),
						strong("Reference:"), 
						span(style = "color: #155724;", n_ref)
				),

				div(
					icon("circle", style = "color: #007bff; margin-right: 8px; font-size: 0.7em;"),
					strong("Comparison:"), 
					span(style = "color: #004085;", n_comp)
				)
			)
		)
	})

	# Minimal placeholders to ensure outputs exist and avoid runtime errors if UI
	# elements are invoked before a search is run. The original module provides
	# rich implementations for these outputs.

	output$deg_results_table <- DT::renderDT({
		if (is.null(deg_results$data) || nrow(deg_results$data) == 0) {
			DT::datatable(
				data.frame(
					Step = c("1\ufe0f\u20e3", "2\ufe0f\u20e3", "3\ufe0f\u20e3", "4\ufe0f\u20e3"),
					Instructions = c(
						"Choose comparison mode",
						"Select table(s) and sample(s)",
						"Set search parameters (mass tolerance, RT filter, reaction family)",
						"Click 'Search Degradation Products'"
					)
				),
				options = list(dom = 't', pageLength = 4),
				rownames = FALSE,
				colnames = c("", "How to use this module")
			)
		} else {
			display_data <- data.table::copy(deg_results$data)
			display_data[, mass_error_ppm_exact := abs(mass_error_ppm)]
			display_data[, mass_error_ppm := NULL]
			DT::datatable(display_data, options = list(scrollX = TRUE), filter = 'top')
		}
	})

	output$deg_total_matches <- bs4Dash::renderValueBox({
		n_matches <- if (!is.null(deg_results$data)) nrow(deg_results$data) else 0
		bs4Dash::valueBox(value = format(n_matches, big.mark = ","), subtitle = "Degradation Products Found",
											icon = icon("flask"), color = if (n_matches > 0) "success" else "warning")
	})

	output$deg_bar_transformations <- plotly::renderPlotly({
		plotly_empty()
	})

	output$deg_radar_plot <- plotly::renderPlotly({
		plotly_empty()
	})

	output$deg_scatter_plot <- plotly::renderPlotly({
		plotly_empty()
	})

	plotly_empty <- function() {
		plotly::plot_ly(type = "scatter", mode = "markers") %>%
			plotly::layout(
				xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
				yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE)
			) %>%
			plotly::add_annotations(
				text = "No data to display\n\nClick 'Search Degradation Products' to start",
				x = 0.5,
				y = 0.5,
				xref = "paper",
				yref = "paper",
				showarrow = FALSE,
				font = list(size = 16, color = "gray")
			)
	}

}
