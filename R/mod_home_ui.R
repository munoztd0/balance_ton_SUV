#' Home Page UI Module
#'
#' @description UI component for the home/welcome page
#'
#' @param id The input slot that will be used to namespace the module
#'
#' @return A fluidRow containing the home page layout
#' @keywords internal
#' @noRd
mod_home_ui <- function(id) {
	ns <- NS(id)
	
	fluidRow(
		# Hero Banner
		column(
			12,
			div(
				class = "hero-banner",
				h1("Bad Driver Reporter", class = "hero-title"),
				p("Report unsafe driving and help keep our community safe", class = "hero-subtitle"),
				br(),
				actionButton(
					ns("report_btn"),
					"Report an Incident",
					class = "btn btn-primary btn-lg hero-btn",
					icon = icon("alert-circle")
				)
			)
		),
		# Statistics Cards
		column(
			12,
			div(
				class = "stats-section",
				h2("Community Reports", class = "section-title"),
				fluidRow(
					column(
						3,
						div(
							class = "stat-box",
							h3(textOutput(ns("total_reports")), class = "stat-value"),
							p("Total Reports", class = "stat-label"),
							icon("file-lines", class = "stat-icon")
						),
						responsive = TRUE
					),
					column(
						3,
						div(
							class = "stat-box",
							h3(textOutput(ns("reports_week")), class = "stat-value"),
							p("This Week", class = "stat-label"),
							icon("calendar-week", class = "stat-icon")
						),
						responsive = TRUE
					),
					column(
						3,
						div(
							class = "stat-box",
							h3(textOutput(ns("high_severity")), class = "stat-value"),
							p("High Severity", class = "stat-label"),
							icon("triangle-exclamation", class = "stat-icon")
						),
						responsive = TRUE
					),
					column(
						3,
						div(
							class = "stat-box",
							h3(textOutput(ns("unique_vehicles")), class = "stat-value"),
							p("Unique Vehicles", class = "stat-label"),
							icon("car", class = "stat-icon")
						),
						responsive = TRUE
					)
				)
			)
		),
		# Information Cards
		column(
			12,
			div(
				class = "info-section",
				fluidRow(
					column(
						4,
						div(
							class = "info-card",
							h3(icon("question-circle"), "How It Works"),
							ol(
								li("Observe the incident"),
								li("Gather vehicle details"),
								li("Submit your report"),
								li("Help keep community safe")
							)
						),
						responsive = TRUE
					),
					column(
						4,
						div(
							class = "info-card warning-card",
							h3(icon("shield"), "Important Disclaimers"),
							ul(
								li(strong("Emergency:"), " Call 911 for immediate danger"),
								li(strong("Privacy:"), " We protect reporter anonymity"),
								li(strong("Purpose:"), " Community awareness, not vigilantism"),
								li(strong("Legal:"), " Follow local laws when reporting")
							)
						),
						responsive = TRUE
					),
					column(
						4,
						div(
							class = "info-card",
							h3(icon("heart"), "Our Mission"),
							p("We believe in creating safer roads through community collaboration. This platform allows citizens to share information about dangerous driving patterns while maintaining respect for privacy and the legal process.")
						),
						responsive = TRUE
					)
				)
			)
		)
	)
}

#' Home Page Server Module
#'
#' @description Server logic for the home page
#'
#' @param id The input slot that will be used to namespace the module
#' @param db_connection Reactive database connection
#' @param trigger_report Reactive value to navigate to report tab
#'
#' @return NULL (invisibly)
#' @keywords internal
#' @noRd
mod_home_server <- function(id, db_connection, trigger_report) {
	moduleServer(id, function(input, output, session) {
		
		# Calculate statistics
		output$total_reports <- renderText({
			req(db_connection())
			tryCatch({
				result <- DBI::dbGetQuery(db_connection(), "SELECT COUNT(*) as count FROM reports")
				format(result$count[1], big.mark = ",")
			}, error = function(e) "0")
		})
		
		output$reports_week <- renderText({
			req(db_connection())
			tryCatch({
				result <- DBI::dbGetQuery(
					db_connection(),
					"SELECT COUNT(*) as count FROM reports WHERE created_at >= date('now', '-7 days')"
				)
				format(result$count[1], big.mark = ",")
			}, error = function(e) "0")
		})
		
		output$high_severity <- renderText({
			req(db_connection())
			tryCatch({
				result <- DBI::dbGetQuery(
					db_connection(),
					"SELECT COUNT(*) as count FROM reports WHERE severity = 'High'"
				)
				format(result$count[1], big.mark = ",")
			}, error = function(e) "0")
		})
		
		output$unique_vehicles <- renderText({
			req(db_connection())
			tryCatch({
				result <- DBI::dbGetQuery(
					db_connection(),
					"SELECT COUNT(DISTINCT license_plate) as count FROM reports"
				)
				format(result$count[1], big.mark = ",")
			}, error = function(e) "0")
		})
		
		# Navigate to report tab
		observeEvent(input$report_btn, {
			trigger_report(1)
		})
	})
}
