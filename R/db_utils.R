#' Database Utilities
#'
#' @description Functions for database initialization and management
#' @keywords internal
#' @noRd

#' Initialize Database
#'
#' Creates the SQLite database and tables if they don't exist
#'
#' @param db_path Path to the database file
#'
#' @return Invisible TRUE if successful
#' @keywords internal
#' @noRd
init_database <- function(db_path = app_sys("inst/data/bad_drivers.db")) {
	
	# Create directory if it doesn't exist
	db_dir <- dirname(db_path)
	if (!dir.exists(db_dir)) {
		dir.create(db_dir, recursive = TRUE)
	}
	
	# Connect to database
	conn <- DBI::dbConnect(RSQLite::SQLite(), db_path)
	
	# Create reports table if it doesn't exist
	if (!DBI::dbExistsTable(conn, "reports")) {
		DBI::dbExecute(conn, "
			CREATE TABLE reports (
				id INTEGER PRIMARY KEY AUTOINCREMENT,
				timestamp DATETIME DEFAULT CURRENT_TIMESTAMP,
				license_plate TEXT NOT NULL,
				state TEXT,
				vehicle_type TEXT,
				vehicle_color TEXT,
				vehicle_make_model TEXT,
				incident_type TEXT NOT NULL,
				incident_date DATE,
				incident_time TIME,
				location TEXT NOT NULL,
				description TEXT NOT NULL,
				severity TEXT NOT NULL,
				reporter_contact TEXT,
				image_base64 TEXT,
				status TEXT DEFAULT 'pending',
				created_at DATETIME DEFAULT CURRENT_TIMESTAMP,
				updated_at DATETIME DEFAULT CURRENT_TIMESTAMP
			)
		")
		
		# Create indexes
		DBI::dbExecute(conn, "CREATE INDEX idx_license_plate ON reports(license_plate)")
		DBI::dbExecute(conn, "CREATE INDEX idx_incident_date ON reports(incident_date)")
		DBI::dbExecute(conn, "CREATE INDEX idx_created_at ON reports(created_at)")
		DBI::dbExecute(conn, "CREATE INDEX idx_status ON reports(status)")
	}
	
	DBI::dbDisconnect(conn)
	invisible(TRUE)
}

#' Get Database Connection
#'
#' Creates a connection to the SQLite database
#'
#' @param db_path Path to the database file
#'
#' @return A database connection object
#' @keywords internal
#' @noRd
get_db_connection <- function(db_path = app_sys("inst/data/bad_drivers.db")) {
	# Initialize if needed
	if (!file.exists(db_path)) {
		init_database(db_path)
	}
	
	DBI::dbConnect(RSQLite::SQLite(), db_path)
}

#' Close Database Connection
#'
#' @param conn A database connection object
#'
#' @return Invisible TRUE
#' @keywords internal
#' @noRd
close_db_connection <- function(conn) {
	if (!is.null(conn)) {
		DBI::dbDisconnect(conn)
	}
	invisible(TRUE)
}

#' Get Report Statistics
#'
#' @param conn Database connection
#' @param days Number of days to look back for "this period" stats
#'
#' @return A list with statistics
#' @keywords internal
#' @noRd
get_report_stats <- function(conn, days = 7) {
	list(
		total_reports = as.numeric(DBI::dbGetQuery(
			conn, "SELECT COUNT(*) as count FROM reports"
		)$count),
		reports_period = as.numeric(DBI::dbGetQuery(
			conn, 
			sprintf("SELECT COUNT(*) as count FROM reports WHERE created_at >= date('now', '-%d days')", days)
		)$count),
		high_severity = as.numeric(DBI::dbGetQuery(
			conn, "SELECT COUNT(*) as count FROM reports WHERE severity = 'High'"
		)$count),
		unique_vehicles = as.numeric(DBI::dbGetQuery(
			conn, "SELECT COUNT(DISTINCT license_plate) as count FROM reports"
		)$count)
	)
}

#' Insert Report
#'
#' @param conn Database connection
#' @param report_data List with report data
#'
#' @return The ID of the inserted report
#' @keywords internal
#' @noRd
insert_report <- function(conn, report_data) {
	DBI::dbExecute(
		conn,
		"INSERT INTO reports (
			license_plate, state, vehicle_type, vehicle_color, 
			vehicle_make_model, incident_type, incident_date, incident_time,
			location, description, severity, reporter_contact, image_base64, status
		) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
		params = list(
			report_data$license_plate,
			report_data$state,
			report_data$vehicle_type,
			report_data$vehicle_color,
			report_data$vehicle_make_model,
			report_data$incident_type,
			report_data$incident_date,
			report_data$incident_time,
			report_data$location,
			report_data$description,
			report_data$severity,
			report_data$reporter_contact,
			report_data$image_base64,
			report_data$status
		)
	)
}
