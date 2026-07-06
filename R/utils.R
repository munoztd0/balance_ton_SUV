#' Utility Functions
#'
#' @description Helper functions for the application
#' @keywords internal
#' @noRd

#' Validate License Plate
#'
#' @param plate License plate string
#'
#' @return TRUE if valid, FALSE otherwise
#' @keywords internal
#' @noRd
validate_license_plate <- function(plate) {
	# Basic validation - at least 3 characters
	if (is.null(plate) || plate == "") return(FALSE)
	nchar(plate) >= 3
}

#' Format Report Status Badge
#'
#' @param status The status string
#'
#' @return HTML badge
#' @keywords internal
#' @noRd
format_status_badge <- function(status) {
	colors <- list(
		pending = "warning",
		verified = "success",
		resolved = "info"
	)
	color <- colors[[tolower(status)]] %||% "secondary"
	tags$span(class = paste0("badge badge-", color), status)
}

#' Format Severity Badge
#'
#' @param severity The severity string
#'
#' @return HTML badge
#' @keywords internal
#' @noRd
format_severity_badge <- function(severity) {
	colors <- list(
		Low = "info",
		Medium = "warning",
		High = "danger"
	)
	color <- colors[[severity]] %||% "secondary"
	tags$span(class = paste0("badge badge-", color), severity)
}

#' Truncate Text
#'
#' @param text Text to truncate
#' @param length Maximum length
#'
#' @return Truncated text with ellipsis
#' @keywords internal
#' @noRd
truncate_text <- function(text, length = 50) {
	if (nchar(text) > length) {
		paste0(substr(text, 1, length), "...")
	} else {
		text
	}
}

#' Safe Null Coalesce
#'
#' @param x Value to check
#' @param y Default value if x is NULL
#'
#' @return x if not NULL, otherwise y
#' @keywords internal
#' @noRd
`%||%` <- function(x, y) {
	if (is.null(x)) y else x
}

#' Format DateTime
#'
#' @param dt DateTime string
#'
#' @return Formatted DateTime string
#' @keywords internal
#' @noRd
format_datetime <- function(dt) {
	tryCatch({
		as.POSIXct(dt) %>% format("%Y-%m-%d %H:%M")
	}, error = function(e) dt)
}

#' Generate Mock Report Data (for testing/demo)
#'
#' @param n Number of reports to generate
#'
#' @return Data frame with mock report data
#' @keywords internal
#' @noRd
generate_mock_reports <- function(n = 50) {
	config <- get_app_config()
	
	data.frame(
		id = 1:n,
		license_plate = paste0(
			sample(LETTERS, n, replace = TRUE),
			sample(LETTERS, n, replace = TRUE),
			sample(LETTERS, n, replace = TRUE),
			sample(1000:9999, n, replace = TRUE)
		),
		vehicle_type = sample(config$vehicle_types, n, replace = TRUE),
		incident_type = sample(config$incident_types, n, replace = TRUE),
		severity = sample(c("Low", "Medium", "High"), n, replace = TRUE),
		location = paste("Location", 1:n),
		created_at = as.character(Sys.time() - sample(1:30, n, replace = TRUE) * 86400),
		status = sample(c("pending", "verified", "resolved"), n, replace = TRUE),
		stringsAsFactors = FALSE
	)
}
