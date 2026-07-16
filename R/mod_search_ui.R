#' Search Reports UI Module
#'
#' @description UI component for searching and filtering reports
#'
#' @param id The input slot that will be used to namespace the module
#'
#' @return A fluidRow containing the search interface
#' @import shiny
#' @keywords internal
#' @noRd
mod_search_ui <- function(id) {
	ns <- NS(id)
	
	fluidRow(
		column(
			12,
			h1("Search Reports"),
			p("Find reports by filtering on various criteria.", class = "lead"),
			br()
		),
		column(
			3,
			div(
				class = "filter-panel",
				h3("Filters"),
				
				# License plate search
				textInput(
					ns("license_plate"),
					"License Plate",
					placeholder = "Search..."
				),
				
				# Date range
				dateRangeInput(
					ns("date_range"),
					"Date Range",
					start = Sys.Date() - 30,
					end = Sys.Date()
				),
				
				# Incident type
				selectInput(
					ns("incident_type"),
					"Incident Type",
					c(
						"All Types",
						"Reckless Driving",
						"Running Red Light",
						"Aggressive Behavior",
						"DUI Suspected",
						"Hit and Run",
						"Road Rage",
						"Illegal Parking",
						"Speeding",
						"Other"
					),
					multiple = TRUE
				),
				
				# Vehicle type
				selectInput(
					ns("vehicle_type"),
					"Vehicle Type",
					c("All", "Car", "Truck", "SUV", "Motorcycle", "Van", "Bus", "Other"),
					multiple = TRUE
				),
				
				# Severity
				div(
					class = "form-group",
					p("Severity"),
					div(
						class = "form-check",
						checkboxInput(ns("severity_all"), "All", TRUE),
						checkboxInput(ns("severity_low"), "Low", FALSE),
						checkboxInput(ns("severity_medium"), "Medium", FALSE),
						checkboxInput(ns("severity_high"), "High", FALSE)
					)
				),
				
				# Location
				textInput(
					ns("location"),
					"Location",
					placeholder = "Search by location..."
				),
				
				# Status
				radioButtons(
					ns("status"),
					"Status",
					c("All" = "all", "Pending" = "pending", "Verified" = "verified", "Resolved" = "resolved"),
					selected = "all",
					inline = FALSE
				),
				
				# Action buttons
				fluidRow(
					column(
						6,
						actionButton(
							ns("apply_filters"),
							"Apply",
							class = "btn btn-primary btn-block",
							icon = icon("search")
						)
					),
					column(
						6,
						actionButton(
							ns("clear_filters"),
							"Clear",
							class = "btn btn-secondary btn-block",
							icon = icon("times")
						)
					)
				),
				
				downloadButton(
					ns("download_csv"),
					"Export CSV",
					class = "btn btn-info btn-block"
				)
			)
		),
		
		column(
			9,
			div(
				class = "results-panel",
				h3("Results"),
				DT::dataTableOutput(ns("results_table"), width = "100%")
			),
			br(),
			div(
				id = ns("alert_container")
			)
		)
	)
}

#' Search Reports Server Module
#'
#' @description Server logic for searching and filtering reports
#'
#' @param id The input slot that will be used to namespace the module
#' @param db_connection Reactive database connection
#'
#' @return NULL (invisibly)
#' @import shiny
#' @import DT
#' @import DBI
#' @import shinyalert
#' @import shinyjs
#' @keywords internal
#' @noRd
mod_search_server <- function(id, db_connection, report_trigger = NULL) {
	moduleServer(id, function(input, output, session) {
		
		ns <- session$ns
		
		# Load config
		config <- get_app_config()
		
		# Populate search form dropdowns
		shiny::updateSelectInput(
			session,
			"incident_type",
			choices = c("All Types", config$incident_types),
			selected = "All Types"
		)
		
		shiny::updateSelectInput(
			session,
			"vehicle_type",
			choices = c("All", config$vehicle_types),
			selected = "All"
		)
		
		# Reactive data
		reports_data <- reactiveVal(data.frame())
		
		# Auto-refresh when a new report is submitted
		if (!is.null(report_trigger)) {
			observeEvent(report_trigger(), {
				tryCatch({
					all_reports <- DBI::dbGetQuery(
						db_connection(),
						"SELECT * FROM reports ORDER BY created_at DESC"
					)
					reports_data(all_reports)
				}, error = function(e) NULL)
			}, ignoreInit = TRUE)
		}

		# Load all reports on startup
		observe({
			tryCatch({
				all_reports <- DBI::dbGetQuery(
					db_connection(),
					"SELECT * FROM reports ORDER BY created_at DESC"
				)
				reports_data(all_reports)
			}, error = function(e) {
				cat("Error loading initial reports:", e$message, "\n")
				reports_data(data.frame())
			})
		})
		
		# Build query
		build_query <- function() {
			query <- "SELECT * FROM reports WHERE 1=1"
			params <- list()
			
			if (input$license_plate != "") {
				query <- paste0(query, " AND license_plate LIKE ?")
				params <- c(params, paste0("%", toupper(input$license_plate), "%"))
			}
			
			if (!is.null(input$date_range)) {
				query <- paste0(query, " AND incident_date BETWEEN ? AND ?")
				params <- c(params, as.character(input$date_range[1]))
				params <- c(params, as.character(input$date_range[2]))
			}
			
			if (!is.null(input$incident_type) && "All Types" %nin% input$incident_type) {
				placeholders <- paste(rep("?", length(input$incident_type)), collapse = ",")
				query <- paste0(query, " AND incident_type IN (", placeholders, ")")
				params <- c(params, input$incident_type)
			}
			
			if (!is.null(input$vehicle_type) && "All" %nin% input$vehicle_type) {
				placeholders <- paste(rep("?", length(input$vehicle_type)), collapse = ",")
				query <- paste0(query, " AND vehicle_type IN (", placeholders, ")")
				params <- c(params, input$vehicle_type)
			}
			
			if (!(input$severity_all)) {
				severity_list <- c()
				if (input$severity_low) severity_list <- c(severity_list, "Low")
				if (input$severity_medium) severity_list <- c(severity_list, "Medium")
				if (input$severity_high) severity_list <- c(severity_list, "High")
				
				if (length(severity_list) > 0) {
					placeholders <- paste(rep("?", length(severity_list)), collapse = ",")
					query <- paste0(query, " AND severity IN (", placeholders, ")")
					params <- c(params, severity_list)
				}
			}
			
			if (input$location != "") {
				query <- paste0(query, " AND location LIKE ?")
				params <- c(params, paste0("%", input$location, "%"))
			}
			
			if (input$status != "all") {
				query <- paste0(query, " AND status = ?")
				params <- c(params, input$status)
			}
			
			query <- paste0(query, " ORDER BY created_at DESC")
			
			list(query = query, params = params)
		}
		
		# Apply filters
		observeEvent(input$apply_filters, {
			tryCatch({
				query_list <- build_query()
				data <- DBI::dbGetQuery(db_connection(), query_list$query, params = query_list$params)
				reports_data(data)
			}, error = function(e) {
				shinyalert::shinyalert("Error", paste("Failed to fetch reports:", e$message), type = "error")
			})
		})
		
		# Clear filters
		observeEvent(input$clear_filters, {
			shinyjs::reset("search_form")
			reports_data(data.frame())
		})
		
		# Results table
		output$results_table <- DT::renderDataTable({
			data <- reports_data()
			
			# Check if data exists and has rows
			if (is.null(data) || nrow(data) == 0) {
				return(DT::datatable(data.frame(Message = "No reports found. Apply filters to search.")))
			}
			
			df <- data |>
				select(license_plate, vehicle_type, incident_type, severity, location, created_at, status) |>
				arrange(desc(created_at))
			
			DT::datatable(
				df,
				options = list(
					pageLength = 10,
					scrollX = TRUE,
					columnDefs = list(
						list(targets = "_all", className = "dt-center")
					)
				),
				colnames = c("License Plate", "Vehicle Type", "Incident", "Severity", "Location", "Reported", "Status")
			)
		})
		
		# Download CSV
		output$download_csv <- downloadHandler(
			filename = function() {
				paste("reports_", Sys.Date(), ".csv", sep = "")
			},
			content = function(file) {
				data <- reports_data()
				if (nrow(data) == 0) {
					shinyalert::shinyalert("Warning", "No data to export", type = "warning")
					return()
				}
				write.csv(data, file, row.names = FALSE)
			}
		)
		
		# Load initial data
		observeEvent(db_connection(), {
			input$apply_filters
		})
	})
}

# Helper function
`%nin%` <- function(x, y) !(x %in% y)
