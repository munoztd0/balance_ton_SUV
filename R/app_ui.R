#' The application User-Interface
#'
#' @param request Internal parameter for `{shiny}`.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_ui <- function(request) {
	tagList(
		# External resources
		golem_add_external_resources(),
		
		# Use shinyjs for utilities
		shinyjs::useShinyjs(),
		
		# Main page
		navbarPage(
			title = div(
				icon("car", class = "mr-2"),
				"Bad Driver Reporter"
			),
			id = "main_nav",
			header = NULL,
			footer = NULL,
			fluid = TRUE,
			inverse = TRUE,
			collapsible = TRUE,
			windowTitle = "Bad Driver Reporter",
			
			# Home Tab
			tabPanel(
				title = icon("home"),
				value = "home",
				mod_home_ui("home")
			),
			
			# Report Tab
			tabPanel(
				title = icon("file-lines"),
				value = "report",
				mod_report_ui("report")
			),
			
			# Search Tab
			tabPanel(
				title = icon("search"),
				value = "search",
				mod_search_ui("search")
			),
			
			# About Tab
			tabPanel(
				title = icon("circle-info"),
				value = "about",
				div(
					class = "container mt-4",
					div(
						class = "row",
						column(
							12,
							h1("About This Application"),
							p(
								"This is a community-driven platform for reporting unsafe driving behaviors. ",
								"Our mission is to help make our roads safer through citizen engagement and awareness."
							),
							
							h3("How It Works"),
						tags$ul(
							tags$li("Report incidents you witness on the road"),
							tags$li("Include vehicle details and descriptions"),
							tags$li("Contribute to community safety data"),
							tags$li("View aggregated reports and statistics")
						),
						
						h3("Important Reminders"),
						tags$ul(
							tags$li(strong("Safety First:"), " Never report while driving. Your safety is paramount."),
							tags$li(strong("Accuracy:"), " Provide factual, observed information only."),
							tags$li(strong("Privacy:"), " You can choose to remain anonymous."),
							tags$li(strong("Legal:"), " This platform is for awareness, not vigilantism."),
							tags$li(strong("Emergency:"), " Call 911 for immediate safety threats.")
						),
						
							h3("Questions?"),
							p("For more information or to report issues, please contact us at support@baddriver.com"),
							
							hr(),
							p(
								"Version 0.0.1 | ",
								a("Privacy Policy", href = "#"),
								" | ",
								a("Terms of Service", href = "#")
							)
						)
					)
				)
			),
			
			# Chat Tab
			tabPanel(
				title = icon("message-circle"),
				value = "chat",
				mod_chat_ui("chat")
			)
		)
	)
}

#' Add external Resources to the Application
#'
#' This function is internally used to add external
#' resources inside the Shiny application.
#'
#' @import shiny
#' @importFrom golem add_resource_path activate_js favicon bundle_resources
#' @noRd
golem_add_external_resources <- function() {
	add_resource_path(
		"www",
		app_sys("app/www")
	)

	tags$head(
		favicon(),
		bundle_resources(
			path = app_sys("app/www"),
			app_title = "Bad Driver Reporter"
		),
		# Link to custom CSS
		tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
		# Bootstrap CSS for better defaults
		tags$link(
			rel = "stylesheet",
			href = "https://cdn.jsdelivr.net/npm/bootstrap@4.6.0/dist/css/bootstrap.min.css"
		),
		# Font Awesome for icons
		tags$link(
			rel = "stylesheet",
			href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.0.0/css/all.min.css"
		)
	)
}
