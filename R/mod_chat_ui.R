#' QueryChat UI Module
#'
#' @description A Shiny module for natural language data exploration using QueryChat
#'
#' @param id Shiny module ID
#'
#' @return A UI element
#'
#' @keywords internal
#' @noRd
mod_chat_ui <- function(id) {
	ns <- shiny::NS(id)
	querychat::querychat_ui(ns("qc"))
}

#' QueryChat Server Module
#'
#' @param id Shiny module ID
#' @param db_connection Reactive database connection
#'
#' @return Server logic for querychat interface
#'
#' @keywords internal
#' @noRd
mod_chat_server <- function(id, db_connection) {
	shiny::moduleServer(id, function(input, output, session) {
		qc <- shiny::reactive({
			conn <- db_connection()
			shiny::req(!is.null(conn))
			querychat::querychat(
				conn,
				client = "openai/gpt-4o-mini",
				api_key = Sys.getenv("OPENAI_API_KEY")
			)
		})
		querychat::querychat_server("qc", qc)
	})
}
