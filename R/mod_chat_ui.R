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
	shiny::uiOutput(ns("chat_ui"))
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
		qc <- shiny::reactiveVal(NULL)

		shiny::observeEvent(db_connection(), {
			conn <- db_connection()
			shiny::req(!is.null(conn))
			tryCatch({
				new_qc <- querychat::QueryChat$new(
					data_source = conn,
					table_name  = "reports",
					greeting    = "Bonjour! Je suis votre assistant pour explorer la base de donn\u00e9es des mauvais conducteurs suisses. Posez-moi des questions comme: 'Montrez-moi tous les rapports de ZH' ou 'Quels sont les incidents les plus fr\u00e9quents?'",
					client      = ellmer::chat_openai(
						model       = "gpt-4o-mini",
						credentials = list(
							Authorization = paste("Bearer", Sys.getenv("OPENAI_API_KEY"))
						)
					)
				)
				new_qc$server()
				qc(new_qc)
			}, error = function(e) {
				shinyalert::shinyalert(
					"Chat Unavailable",
					paste("Could not initialize chat:", e$message),
					type = "error"
				)
			})
		}, once = TRUE)

		output$chat_ui <- shiny::renderUI({
			shiny::req(qc())
			qc()$ui()
		})
	})
}
