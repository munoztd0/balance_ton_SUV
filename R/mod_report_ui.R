#' Report Form UI Module
#'
#' @description UI component for the incident report form
#'
#' @param id The input slot that will be used to namespace the module
#'
#' @return A fluidRow containing the report form
#' @keywords internal
#' @noRd
mod_report_ui <- function(id) {
	ns <- NS(id)
	
	fluidRow(
		column(
			12,
			h1("Report an Incident"),
			p("Help us keep track of unsafe driving. Please provide as much detail as possible.", 
			  class = "lead"),
			br()
		),
		column(
			8,
			# Vehicle Information Card
			div(
				class = "form-card",
				h3("Vehicle Information", class = "card-title"),
				fluidRow(
					column(
						6,
						textInput(
							ns("license_plate"),
							"License Plate *",
							placeholder = "e.g., ABC1234"
						)
					),
					column(
						6,
						selectInput(
							ns("state"),
							"State/Province",
							c("")
						)
					)
				),
				fluidRow(
					column(
						6,
						selectInput(
							ns("vehicle_type"),
							"Vehicle Type",
							c("", "Car", "Truck", "SUV", "Motorcycle", "Van", "Bus", "Other")
						)
					),
					column(
						6,
						selectInput(
							ns("vehicle_color"),
							"Vehicle Color",
							c("", "Black", "White", "Silver", "Gray", "Red", "Blue", "Green", "Yellow", "Orange", "Brown", "Other")
						)
					)
				),
				textInput(
					ns("vehicle_make_model"),
					"Make/Model (optional)",
					placeholder = "e.g., Toyota Camry"
				)
			),
			
			# Incident Details Card
			div(
				class = "form-card",
				h3("Incident Details", class = "card-title"),
				selectInput(
					ns("incident_type"),
					"Incident Type *",
					c(
						"",
						"Reckless Driving",
						"Running Red Light",
						"Aggressive Behavior",
						"DUI Suspected",
						"Hit and Run",
						"Road Rage",
						"Illegal Parking",
						"Speeding",
						"Other"
					)
				),
				fluidRow(
					column(
						6,
						dateInput(
							ns("incident_date"),
							"Incident Date *",
							format = "yyyy-mm-dd",
							max = as.character(Sys.Date())
						)
					),
					column(
						6,
						textInput(
							ns("incident_time"),
							"Incident Time * (HH:MM)",
							placeholder = "e.g., 14:30",
							value = format(Sys.time(), "%H:%M")
						)
					)
				),
				textInput(
					ns("location"),
					"Location *",
					placeholder = "e.g., 123 Main St or Main & 5th Ave"
				),
				textAreaInput(
					ns("description"),
					"Description *",
					placeholder = "Describe what happened in detail",
					rows = 5
				),
				div(
					class = "form-group",
					p("Severity *"),
					div(
						class = "form-check form-check-inline",
						checkboxInput(ns("severity_low"), "Low", FALSE),
						checkboxInput(ns("severity_medium"), "Medium", FALSE),
						checkboxInput(ns("severity_high"), "High", FALSE)
					)
				)
			),
			
			# Evidence Card
			div(
				class = "form-card",
				h3("Evidence (Optional)", class = "card-title"),
				fileInput(
					ns("photo"),
					"Upload Photo",
					accept = c("image/jpeg", "image/png", ".jpg", ".jpeg", ".png")
				),
				div(
					id = ns("image_preview_container"),
					uiOutput(ns("image_preview"))
				)
			),
			
			# Reporter Info Card
			div(
				class = "form-card",
				h3("Reporter Information", class = "card-title"),
				textInput(
					ns("contact_info"),
					"Email or Phone (Optional)",
					placeholder = "your@email.com or 555-0000"
				),
				div(
					class = "form-check",
					checkboxInput(
						ns("anonymous"),
						"I prefer to remain anonymous",
						FALSE
					)
				)
			),
			
			# Action Buttons
			div(
				class = "form-actions",
				fluidRow(
					column(
						6,
						actionButton(
							ns("submit"),
							"Submit Report",
							class = "btn btn-primary btn-lg btn-block",
							icon = icon("paper-plane")
						)
					),
					column(
						6,
						actionButton(
							ns("clear"),
							"Clear Form",
							class = "btn btn-secondary btn-lg btn-block",
							icon = icon("redo")
						)
					)
				)
			),
			
			# Alert for messages
			div(id = ns("alert_container"))
		),
		
		column(
			4,
			div(
				class = "sidebar-info",
				h3(icon("lightbulb"), "Tips"),
				tags$ul(
					tags$li("Be as specific as possible"),
					tags$li("Include visible landmarks"),
					tags$li("Note the time and date"),
					tags$li("Describe driver behavior"),
					tags$li("Take photos if safe to do so")
				)
			),
			div(
				class = "sidebar-warning",
				h3(icon("warning"), "Remember"),
				p("Never put yourself in danger. Only report what you safely observed. Your safety is our priority.")
			)
		)
	)
}

#' Report Form Server Module
#'
#' @description Server logic for the report form
#'
#' @param id The input slot that will be used to namespace the module
#' @param db_connection Reactive database connection
#'
#' @return NULL (invisibly)
#' @keywords internal
#' @noRd
mod_report_server <- function(id, db_connection) {
	moduleServer(id, function(input, output, session) {
		
		# Populate state dropdown with Swiss cantons
		config <- get_app_config()
		shiny::updateSelectInput(
			session,
			"state",
			choices = config$ch_states,
			selected = "ZH"
		)
		
		# Populate vehicle type dropdown
		shiny::updateSelectInput(
			session,
			"vehicle_type",
			choices = config$vehicle_types
		)
		
		# Populate vehicle color dropdown
		shiny::updateSelectInput(
			session,
			"vehicle_color",
			choices = config$vehicle_colors
		)
		
		# Populate incident type dropdown
		shiny::updateSelectInput(
			session,
			"incident_type",
			choices = config$incident_types
		)
		
		# Image preview
		output$image_preview <- renderUI({
			req(input$photo)
			tags$img(
				src = paste0("data:image/png;base64,", base64enc::dataURI(input$photo$datapath, mime = "image/png")),
				style = "max-width: 100%; max-height: 400px; border-radius: 8px; margin-top: 10px;"
			)
		})
		
		# Clear form
		observeEvent(input$clear, {
			shinyjs::reset("report_form")
		})
		
		# Submit report
		observeEvent(input$submit, {
			# Validation
			if (input$license_plate == "") {
				shinyalert::shinyalert("Error", "License plate is required", type = "error")
				return()
			}
			
			if (input$incident_type == "") {
				shinyalert::shinyalert("Error", "Incident type is required", type = "error")
				return()
			}
			
			if (input$location == "") {
				shinyalert::shinyalert("Error", "Location is required", type = "error")
				return()
			}
			
			if (input$description == "") {
				shinyalert::shinyalert("Error", "Description is required", type = "error")
				return()
			}
			
			if (!input$severity_low && !input$severity_medium && !input$severity_high) {
				shinyalert::shinyalert("Error", "Please select a severity level", type = "error")
				return()
			}
			
			# Get severity
			severity <- if (input$severity_high) {
				"High"
			} else if (input$severity_medium) {
				"Medium"
			} else {
				"Low"
			}
			
			# Handle anonymous checkbox
			contact_info <- if (input$anonymous) NA_character_ else input$contact_info
			
			# Convert image to base64 if uploaded
			image_base64 <- NA_character_
			if (!is.null(input$photo)) {
				tryCatch({
					image_base64 <- base64enc::base64encode(input$photo$datapath)
				}, error = function(e) NA_character_)
			}
			
			# Insert into database
			tryCatch({
				DBI::dbExecute(
					db_connection(),
					"INSERT INTO reports (
						license_plate, state, vehicle_type, vehicle_color, 
						vehicle_make_model, incident_type, incident_date, incident_time,
						location, description, severity, reporter_contact, image_base64, status
					) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
					params = list(
						toupper(input$license_plate),
						input$state,
						input$vehicle_type,
						input$vehicle_color,
						input$vehicle_make_model,
						input$incident_type,
						as.character(input$incident_date),
						input$incident_time,
						input$location,
						input$description,
						severity,
						contact_info,
						image_base64,
						"pending"
					)
				)
				
				shinyalert::shinyalert(
					"Success!",
					"Your report has been submitted. Thank you for helping keep our community safe.",
					type = "success"
				)
				
				# Clear form
				shinyjs::reset("report_form")
				
			}, error = function(e) {
				shinyalert::shinyalert(
					"Error",
					paste("Failed to submit report:", e$message),
					type = "error"
				)
			})
		})
	})
}
