#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @import dplyr
#' @import bslib
#' @import DT
#' @import shinyalert
#' @import shinyjs
#' @noRd
app_server <- function(input, output, session) {
	
	# Initialize database connection
	db_connection <- reactiveVal(NULL)
	
	# Create connection on app start
	observe({
		tryCatch({
			backend <- if (is_supabase_configured()) "Supabase Postgres" else "SQLite"

			# Initialize database
			db_path <- get_app_config()$database_path
			init_database(db_path)
			
			# Create connection
			conn <- get_db_connection(db_path)
			db_connection(conn)
			
			# Log success
			cat(paste0("Database initialized and connected (", backend, ")\n"))
			
		}, error = function(e) {
			cat("Error initializing database:", e$message, "\n")
			shinyalert::shinyalert(
				"Database Error",
				"Failed to initialize database. Some features may not work.",
				type = "error"
			)
		})
	})
	
	# Close connection on app close
	session$onSessionEnded(function() {
		conn <- isolate(db_connection())
		if (!is.null(conn)) {
			close_db_connection(conn)
		}
	})
	
	# Counter that increments each time a report is submitted (triggers search refresh)
	report_trigger <- reactiveVal(0)

	# Reactive value for triggering tab changes
	trigger_report <- reactive(input$home_report_btn)
	
	# Watch for report button click
	observeEvent(input$home_report_btn, {
		if (!is.null(input$home_report_btn) && input$home_report_btn > 0) {
			# Navigate to report tab
			updateTabsetPanel(session, "main_nav", selected = "report")
		}
	})
	
	# Fetch reports data from local database
	reports_data <- tryCatch({
		db_path <- get_app_config()$database_path
		conn <- DBI::dbConnect(RSQLite::SQLite(), db_path)
		on.exit(DBI::dbDisconnect(conn))
		DBI::dbReadTable(conn, "reports")
	}, error = function(e) {
		message("Could not load reports from database: ", e$message)
		palmerpenguins::penguins
	})
	
	# Initialize QueryChat
	qc <- querychat::QueryChat$new(
		reports_data,
		tools = c("query", "update", "visualize"),
		greeting = "Ask me about incidents in CH. Try: 'Show me incidents in Geneva' or 'What are the most common incident types?'"
	)
	
	# Render data visualization UI
	output$data_viz_ui <- renderUI({
		tagList(
			h2("Data Explorer"),
			p("Ask me about incidents in CH. Try: 'Show me incidents in Geneva' or 'What are the most common incident types?'", class = "text-muted lead"),
			fluidRow(
				column(
					6,
					card(
						card_header("Chat"),
						qc$ui()
					)
				),
				column(
					6,
					card(
						card_header("Data Table"),
						dataTableOutput("data_viz_table")
					)
				)
			)
		)
	})
	
	# QueryChat server - call at module level
	qc_vals <- qc$server()
	
	# Render data table
	output$data_viz_table <- renderDataTable({
		datatable(qc_vals$df(), fillContainer = TRUE)
	})
	
	
	# Fetch reports data (reactive)
	all_reports <- reactive({
		reports_data
	})
	
	# Initialize module servers
	mod_home_server(
		"home",
		db_connection = db_connection
	)
	
	mod_report_server(
		"report",
		db_connection  = db_connection,
		report_trigger = report_trigger
	)
	
	mod_search_server(
		"search",
		db_connection  = db_connection,
		report_trigger = report_trigger
	)
}
