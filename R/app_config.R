#' Access files in the current app
#'
#' NOTE: If you manually change your package name in the DESCRIPTION,
#' don't forget to change it here too, and in the config file.
#' For a safer name change mechanism, use the `golem::set_golem_name()` function.
#'
#' @param ... character vectors, specifying subdirectory and file(s)
#' within your package. The default, none, returns the root of the app.
#'
#' @noRd
app_sys <- function(
	...
) {
	system.file(..., package = "bTonSUV")
}


#' Read App Config
#'
#' @param value Value to retrieve from the config file.
#' @param config GOLEM_CONFIG_ACTIVE value. If unset, R_CONFIG_ACTIVE.
#' If unset, "default".
#' @param use_parent Logical, scan the parent directory for config file.
#' @param file Location of the config file
#'
#' @noRd
get_golem_config <- function(
	value,
	config = Sys.getenv(
		"GOLEM_CONFIG_ACTIVE",
		Sys.getenv(
			"R_CONFIG_ACTIVE",
			"default"
		)
	),
	use_parent = TRUE,
	# If you don't want to use the default config file,
	# set a `GOLEM_CONFIG_PATH` environment variable that points
	# to your custom config file.
	file = Sys.getenv(
		"GOLEM_CONFIG_PATH",
		app_sys(
			"golem-config.yml"
		)
	)
) {
	config::get(
		value = value,
		config = config,
		file = file,
		use_parent = use_parent
	)
}

#' Get Application Configuration
#'
#' @return A list with app configuration including incident types, vehicle types, states, etc.
#' @keywords internal
#' @noRd
get_app_config <- function() {
	list(
		app_name = "Bad Driver Reporter",
		app_version = "1.0.0",
		database_path = app_sys("inst/data/bad_drivers.db"),
		max_upload_size = 5 * 1024 * 1024, # 5 MB in bytes
		
		# Incident types
		incident_types = c(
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
		
		# Vehicle types
		vehicle_types = c(
			"Car",
			"Truck",
			"SUV",
			"Motorcycle",
			"Van",
			"Bus",
			"Other"
		),
		
		# Vehicle colors
		vehicle_colors = c(
			"Black",
			"White",
			"Silver",
			"Gray",
			"Red",
			"Blue",
			"Green",
			"Yellow",
			"Orange",
			"Brown",
			"Other"
		),
		
		# US States
		us_states = c(
			"AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "FL", "GA",
			"HI", "ID", "IL", "IN", "IA", "KS", "KY", "LA", "ME", "MD",
			"MA", "MI", "MN", "MS", "MO", "MT", "NE", "NV", "NH", "NJ",
			"NM", "NY", "NC", "ND", "OH", "OK", "OR", "PA", "RI", "SC",
			"SD", "TN", "TX", "UT", "VT", "VA", "WA", "WV", "WI", "WY"
		)
	)
}
