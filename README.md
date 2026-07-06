# BalanceTonSUV - Bad Driver Reporter

A community-driven Shiny web application for reporting and tracking unsafe driving behaviors in Switzerland.

## Project Overview

This application allows citizens to report unsafe driving incidents they witness, contributing to community safety awareness. The app includes:

- **Report Submission**: Easy-to-use form for logging bad driving incidents
- **Search & Filter**: Comprehensive search functionality with multiple filters
- **Statistics Dashboard**: Real-time community report metrics

## Dependencies

### Required Packages
- **golem**: Framework for robust Shiny apps
- **shiny**: Web framework
- **DBI / RSQLite**: Database connectivity
- **shinyalert**: Alert dialogs
- **shinyjs**: JavaScript utilities
- **DT**: Interactive data tables
- **base64enc**: Image encoding
- **dplyr**: Data manipulation
- **config**: Configuration management

##  Getting Started

### Installation

1. **Clone the repository**:
```bash
git clone <repo-url>
cd BalanceTonSUV
```

2. **Install dependencies** (in R):
```r
# Install required packages
install.packages(c("golem", "shiny", "DBI", "RSQLite", 
                   "shinyalert", "shinyjs", "DT", "base64enc", 
                   "dplyr", "config"))

# Or install from DESCRIPTION
remotes::install_local(dependencies = TRUE)
```

### Running the App

**Option 1: Using the run_app function**
```r
library(BalanceTonSUV)
run_app()
```

**Option 2: Development mode**
```r
source("dev/01_start.R")  # Run once to setup
source("dev/02_dev.R")    # Run in development
```

**Option 3: Load and run**
```r
devtools::load_all()
run_app()
```

The app will be available at `http://localhost:3838` (or another port if 3838 is busy).

## Database Initialization

The database is automatically created on first run in `inst/data/bad_drivers.db`. To reset the database:

```r
# In R console
library(BalanceTonSUV)
unlink("inst/data/bad_drivers.db")  # Delete database
run_app()  # Recreate with fresh database
```

## Usage Workflows

### Submitting a Report
1. Click "Report an Incident" button or navigate to Report tab
2. Fill in vehicle information
3. Provide incident details (date, time, location, description)
4. Select severity level
5. Optionally upload evidence photo
6. Optionally provide contact info (or stay anonymous)
7. Click "Submit Report"

### Searching Reports
1. Navigate to Search tab
2. Use filter panel to narrow results:
   - License plate search
   - Date range
   - Incident type
   - Severity level
   - Status (pending/verified/resolved)
3. Click "Apply Filters"
4. Click "Export CSV" to download results

### Viewing Statistics
- Home page automatically updates statistics:
  - Total reports submitted
  - Reports from this week
  - High severity incidents
  - Unique vehicles reported

## Development

### Adding New Features

1. **Create a new module** in `R/mod_yourfeature_ui.R`:
```r
mod_yourfeature_ui <- function(id) {
  ns <- NS(id)
  # UI code here
}

mod_yourfeature_server <- function(id, db_connection) {
  moduleServer(id, function(input, output, session) {
    # Server code here
  })
}
```

2. **Add to main UI** in `R/app_ui.R`:
```r
tabPanel(
  title = "Your Feature",
  mod_yourfeature_ui("yourfeature")
)
```

3. **Initialize in server** in `R/app_server.R`:
```r
mod_yourfeature_server("yourfeature", db_connection = db_connection)
```

## License

MIT License - See LICENSE file for details

## Contributing

Contributions are welcome! Please follow the modular design principles and Golem framework conventions.

## Support

For issues, questions, or suggestions, please open an issue in the repository or contact: dvaid.munoztord@mailbox.org

---
