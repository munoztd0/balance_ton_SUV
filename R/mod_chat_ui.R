#' Chat UI Module
#'
#' @description A Shiny module for chat interface
#'
#' @param id Shiny module ID
#'
#' @return A UI element
#'
#' @keywords internal
#' @noRd
mod_chat_ui <- function(id) {
	ns <- shiny::NS(id)
	
	shiny::fluidPage(
		div(
			class = "container-fluid mt-4",
			div(
				class = "row",
				div(
					class = "col-md-8 offset-md-2",
					div(
						class = "card chat-container",
						div(
							class = "card-header bg-primary text-white",
							h4(
								shiny::icon("message-circle"),
								"Chat Support",
								class = "mb-0"
							)
						),
						div(
							class = "card-body chat-body",
							id = ns("chat_messages"),
							style = "height: 400px; overflow-y: auto; background-color: #f8f9fa;",
							div(
								class = "alert alert-info",
								"Welcome to chat support! Ask anything about reporting bad drivers."
							)
						),
						div(
							class = "card-footer",
							shiny::fluidRow(
								shiny::column(
									10,
									shiny::textInput(
										ns("message_input"),
										label = NULL,
										placeholder = "Type your message here...",
										width = "100%"
									)
								),
								shiny::column(
									2,
									shiny::actionButton(
										ns("send_message"),
										"Send",
										class = "btn btn-primary btn-block"
									)
								)
							)
						)
					),
					div(
						class = "mt-4 p-3 bg-light rounded",
						h5("Quick Resources"),
						shiny::tagList(
							shiny::tags$ul(
								shiny::tags$li(
									"Check .Renviron for configuration options"
								),
								shiny::tags$li(
									"Review .gitignore for tracked files"
								),
								shiny::tags$li(
									"Use the Report tab to submit new incidents"
								),
								shiny::tags$li(
									"Search tab shows all historical reports"
								)
							)
						)
					)
				)
			)
		)
	)
}

#' Chat Server Module
#'
#' @param id Shiny module ID
#'
#' @return Server logic for chat interface
#'
#' @keywords internal
#' @noRd
mod_chat_server <- function(id) {
	shiny::moduleServer(id, function(input, output, session) {
		
		# Store chat messages
		messages <- shiny::reactiveVal(
			data.frame(
				role = "assistant",
				message = "Welcome! How can I help you today?",
				stringsAsFactors = FALSE
			)
		)
		
		# Send message
		shiny::observeEvent(input$send_message, {
			if (input$message_input != "") {
				# Add user message
				user_msg <- data.frame(
					role = "user",
					message = input$message_input,
					stringsAsFactors = FALSE
				)
				messages(rbind(messages(), user_msg))
				
				# Generate assistant response
				response <- get_chat_response(input$message_input)
				bot_msg <- data.frame(
					role = "assistant",
					message = response,
					stringsAsFactors = FALSE
				)
				messages(rbind(messages(), bot_msg))
				
				# Clear input
				shinyjs::reset("message_input")
			}
		})
		
		# Render messages
		output$chat_display <- shiny::renderUI({
			msg_data <- messages()
			if (nrow(msg_data) == 0) {
				return(NULL)
			}
			
			msg_list <- lapply(1:nrow(msg_data), function(i) {
				msg <- msg_data[i, ]
				if (msg$role == "user") {
					div(
						class = "mb-3 text-end",
						div(
							class = "badge bg-primary",
							msg$message
						)
					)
				} else {
					div(
						class = "mb-3",
						div(
							class = "badge bg-secondary",
							msg$message
						)
					)
				}
			})
			
			do.call(tagList, msg_list)
		})
	})
}

#' Generate Chat Response
#'
#' @param user_message User's input message
#'
#' @return Assistant response string
#'
#' @keywords internal
#' @noRd
get_chat_response <- function(user_message) {
	user_lower <- tolower(user_message)
	
	# Simple keyword-based responses
	if (grepl("report|incident", user_lower)) {
		return("To report an incident, go to the Report tab and fill in the form with details about the bad driving behavior you witnessed.")
	}
	
	if (grepl("search|find|filter", user_lower)) {
		return("Use the Search tab to filter and view all reported incidents. You can filter by license plate, date, incident type, and more.")
	}
	
	if (grepl("how|help|what", user_lower)) {
		return("I can help you with reporting bad drivers or searching for existing reports. You can also check the About tab for more information.")
	}
	
	if (grepl("canton|state|location", user_lower)) {
		return("When reporting, select your Swiss canton from the dropdown. This helps organize reports by region.")
	}
	
	if (grepl("renviron|config", user_lower)) {
		return("The .Renviron file contains configuration variables for the app. Check the root directory for configuration options.")
	}
	
	if (grepl("github|git|gitignore", user_lower)) {
		return("The .gitignore file specifies which files should not be tracked by git. Check it to understand version control settings.")
	}
	
	# Default response
	return("I'm not sure about that. Try asking about reporting incidents, searching reports, or configuration.")
}
