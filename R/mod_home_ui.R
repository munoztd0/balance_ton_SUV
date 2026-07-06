#' Home Module UI
#'
#' @description UI component for the home/dashboard page
#'
#' @param id The input slot that will be used to namespace the module
#'
#' @return A fluidRow containing the home page
#' @keywords internal
#' @noRd
mod_home_ui <- function(id) {
	ns <- NS(id)
	
	fluidRow(
		# Hero banner
		column(
			12,
			div(
				class = "hero-banner",
				h1("Bad Driver Reporter"),
				p("Help keep our roads safe by reporting unsafe driving behavior.", class = "lead"),
				fluidRow(
					column(
						12,
						actionButton(
							ns("report_btn"),
							"Report an Incident",
							class = "btn btn-primary btn-lg hero-btn",
							icon = icon("circle-exclamation")
						)
					)
				)
			)
		),
		
		# Statistics section
		column(
			12,
			h2("Dashboard", class = "mt-4 mb-3"),
			fluidRow(
				column(
					3,
					div(
						class = "stat-box",
						h4("Total Reports"),
						span(textOutput(ns("total_reports")), class = "stat-number")
					)
				),
				column(
					3,
					div(
						class = "stat-box",
						h4("This Week"),
						span(textOutput(ns("week_reports")), class = "stat-number")
					)
				),
				column(
					3,
					div(
						class = "stat-box",
						h4("High Severity"),
						span(textOutput(ns("high_severity")), class = "stat-number")
					)
				),
				column(
					3,
					div(
						class = "stat-box",
						h4("Unique Vehicles"),
						span(textOutput(ns("unique_vehicles")), class = "stat-number")
					)
				)
			)
		),
		
		# Information cards
		column(
			12,
			h2("How It Works", class = "mt-4 mb-3"),
			fluidRow(
				column(
					4,
					div(
						class = "info-card",
						h4(icon("laptop"), " Report Online"),
						p("Submit a report with vehicle details, incident type, and photo evidence.")
					)
				),
				column(
					4,
					div(
						class = "info-card",
						h4(icon("search"), " Search Database"),
						p("Search and filter reports by license plate, location, or incident type.")
					)
				),
				column(
					4,
					div(
						class = "info-card",
						h4(icon("shield"), " Community Safe"),
						p("Help make our roads safer by sharing information with the community.")
					)
				)
			)
		)
	)
}

#' Home Module Server
#'
#' @description Server logic for the home/dashboard page
#'
#' @param id The input slot that will be used to namespace the module
#' @param db_connection Reactive database connection
#'
#' @return NULL (invisibly)
#' @keywords internal
#' @noRd
mod_home_server <- function(id, db_connection) {
	moduleServer(id, function(input, output, session) {
		
		# Total reports
		output$total_reports <- renderText({
			tryCatch({
				result <- DBI::dbGetQuery(db_connection(), "SELECT COUNT(*) as count FROM reports")
				result$count[1]
			}, error = function(e) "0")
		})
		
		# Reports this week
		output$week_reports <- renderText({
			tryCatch({
				result <- DBI::dbGetQuery(
					db_connection(),
					"SELECT COUNT(*) as count FROM reports WHERE created_at >= date('now', '-7 days')"
				)
				result$count[1]
			}, error = function(e) "0")
		})
		
		# High severity reports
		output$high_severity <- renderText({
			tryCatch({
				result <- DBI::dbGetQuery(
					db_connection(),
					"SELECT COUNT(*) as count FROM reports WHERE severity = 'High'"
				)
				result$count[1]
			}, error = function(e) "0")
		})
		
		# Unique vehicles
		output$unique_vehicles <- renderText({
			tryCatch({
				result <- DBI::dbGetQuery(
					db_connection(),
					"SELECT COUNT(DISTINCT license_plate) as count FROM reports"
				)
				result$count[1]
			}, error = function(e) "0")
		})
		
		# Navigate to report form when button clicked
		observeEvent(input$report_btn, {
			shinyjs::addClass(selector = "a[data-value='report']", class = "active")
			shinyjs::addClass(selector = "a[data-value='home']", class = "", asis = TRUE)
		})
	})
}
