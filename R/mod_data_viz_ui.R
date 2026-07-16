#' Data Visualization Module
#'
#' @description A Shiny module for interactive data exploration with querychat
#'
#' @param id Shiny module ID
#'
#' @return A UI element
#'
#' @keywords internal
#' @noRd
mod_data_viz_ui <- function(id) {
	shiny::uiOutput(shiny::NS(id, "page"))
}

#' Data Visualization Server Module
#'
#' @param id Shiny module ID
#' @param qc QueryChat object
#' @param qc_vals QueryChat server values
#'
#' @return Server logic for data visualization
#'
#' @import shiny
#' @import bslib
#' @import DT
#' @keywords internal
#' @noRd
mod_data_viz_server <- function(id, qc, qc_vals) {
	shiny::moduleServer(id, function(input, output, session) {
		output$page <- renderUI({
				sidebar = qc$sidebar()

		})

	})
}
