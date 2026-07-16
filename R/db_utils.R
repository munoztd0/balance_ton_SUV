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
	is_supabase <- is_supabase_configured()
	supabase_connected <- FALSE

	# Try to connect to Supabase if configured
	if (is_supabase) {
		conn <- connect_supabase()
		if (!is.null(conn)) {
			supabase_connected <- TRUE
			on.exit(DBI::dbDisconnect(conn), add = TRUE)

			DBI::dbExecute(conn, "
				CREATE TABLE IF NOT EXISTS public.reports (
					id bigserial PRIMARY KEY,
					timestamp timestamptz DEFAULT now(),
					license_plate text NOT NULL,
					state text,
					vehicle_type text,
					vehicle_color text,
					vehicle_make_model text,
					incident_type text NOT NULL,
					incident_date text,
					incident_time text,
					location text NOT NULL,
					description text NOT NULL,
					severity text NOT NULL,
					reporter_contact text,
					image_base64 text,
					status text DEFAULT 'pending',
					created_at timestamptz DEFAULT now(),
					updated_at timestamptz DEFAULT now()
				)
			")

			DBI::dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_license_plate ON public.reports(license_plate)")
			DBI::dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_incident_date ON public.reports(incident_date)")
			DBI::dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_created_at ON public.reports(created_at)")
			DBI::dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_status ON public.reports(status)")

			return(invisible(TRUE))
		} else {
			warning("Supabase is configured but unreachable; falling back to local SQLite database")
		}
	}

	# SQLite fallback for local development (or when Supabase fails)
	db_dir <- dirname(db_path)
	if (!dir.exists(db_dir)) {
		dir.create(db_dir, recursive = TRUE)
	}

	conn <- DBI::dbConnect(RSQLite::SQLite(), db_path)
	on.exit(DBI::dbDisconnect(conn), add = TRUE)

	DBI::dbExecute(conn, "
		CREATE TABLE IF NOT EXISTS reports (
			id INTEGER PRIMARY KEY AUTOINCREMENT,
			timestamp DATETIME DEFAULT CURRENT_TIMESTAMP,
			license_plate TEXT NOT NULL,
			state TEXT,
			vehicle_type TEXT,
			vehicle_color TEXT,
			vehicle_make_model TEXT,
			incident_type TEXT NOT NULL,
			incident_date TEXT,
			incident_time TEXT,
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

	DBI::dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_license_plate ON reports(license_plate)")
	DBI::dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_incident_date ON reports(incident_date)")
	DBI::dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_created_at ON reports(created_at)")
	DBI::dbExecute(conn, "CREATE INDEX IF NOT EXISTS idx_status ON reports(status)")

	invisible(TRUE)
}

#' Get Supabase URL from environment
#'
#' @return Supabase/Postgres connection URL or empty string
#' @keywords internal
#' @noRd
get_supabase_url <- function() {
	url <- Sys.getenv("SUPABASE_DB_URL", "")
	if (!nzchar(url)) {
		url <- Sys.getenv("DATABASE_URL", "")
	}
	url
}

#' Check whether Supabase configuration exists
#'
#' @return TRUE if Supabase env vars are present
#' @keywords internal
#' @noRd
is_supabase_configured <- function() {
	nzchar(Sys.getenv("SUPABASE_DB_HOST", "")) || nzchar(get_supabase_url())
}

#' Open Supabase/Postgres connection
#'
#' @return DBI connection
#' @keywords internal
#' @noRd
connect_supabase <- function() {
	host <- Sys.getenv("SUPABASE_DB_HOST", "")
	# Try connecting to Supabase/Postgres but handle failures gracefully.
	safe_connect <- function(connect_expr) {
		tryCatch(
			connect_expr,
			error = function(e) {
				message("Supabase connection failed: ", conditionMessage(e))
				NULL
			}
		)
	}

	if (nzchar(host)) {
		conn <- safe_connect(
			DBI::dbConnect(
				RPostgres::Postgres(),
				host = host,
				port = as.integer(Sys.getenv("SUPABASE_DB_PORT", "5432")),
				dbname = Sys.getenv("SUPABASE_DB_NAME", "postgres"),
				user = Sys.getenv("SUPABASE_DB_USER", "postgres"),
				password = Sys.getenv("SUPABASE_DB_PASSWORD", ""),
				sslmode = Sys.getenv("SUPABASE_DB_SSLMODE", "require")
			)
		)
		if (!is.null(conn)) return(conn)
		return(NULL)
	}

	safe_connect(
		DBI::dbConnect(
			RPostgres::Postgres(),
			dbname = get_supabase_url(),
			sslmode = Sys.getenv("SUPABASE_DB_SSLMODE", "require")
		)
	)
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
	if (is_supabase_configured()) {
		conn <- connect_supabase()
		if (!is.null(conn)) return(conn)
		warning("Supabase is configured but connection failed; falling back to local SQLite database")
	}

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
	if (!is.null(conn) && DBI::dbIsValid(conn)) {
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
