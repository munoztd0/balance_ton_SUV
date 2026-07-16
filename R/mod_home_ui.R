#' Home Module UI
#'
#' @description UI component for the home/dashboard page
#'
#' @param id The input slot that will be used to namespace the module
#'
#' @return A fluidRow containing the home page
#' @import shiny
#' @keywords internal
#' @noRd
mod_home_ui <- function(id) {
	ns <- NS(id)
	
	fluidRow(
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
				cutoff <- format(Sys.time() - 7 * 24 * 60 * 60, "%Y-%m-%d %H:%M:%S")
				result <- DBI::dbGetQuery(
					db_connection(),
					"SELECT COUNT(*) as count FROM reports WHERE created_at >= ?",
					params = list(cutoff)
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
	})
}
