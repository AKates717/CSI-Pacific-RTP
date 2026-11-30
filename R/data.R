# Data access layer -------------------------------------------------------
# The ONLY place the site reads athlete or protocol data.
# Today these functions read local files in athlete/ and protocol/.
# When the database is ready, only this file needs to change.

athlete_dir  <- "athlete"
protocol_dir <- "protocol"

# Intake form: name, sport, injury and surgery details
get_intake <- function() {
  readxl::read_excel(file.path(athlete_dir, "ACL-Intake-Form.xlsx"))
}

# Force plate database
get_force_plates <- function() {
  readxl::read_excel(
    file.path(athlete_dir, "FP-Database.xlsx"),
    sheet = "Database",
    range = readxl::cell_cols("A:BQ"),
    na    = c("", "N/A", "NaN")
  )
}

# Outcome data entered through the data collection app
# sheet: "daily", "Phase_data", "acl_rsi" or "tsk_11"
get_outcomes <- function(sheet) {
  readxl::read_xlsx(file.path(athlete_dir, "outcome_data.xlsx"), sheet = sheet)
}

# Tindeq isometric strength results
get_tindeq <- function() {
  readr::read_csv(file.path(athlete_dir, "tindeq_results.csv"))
}

# Protocol criteria (the same for every athlete)
get_protocol_criteria <- function(sheet = "criteria_full") {
  readxl::read_xlsx(file.path(protocol_dir, "acl-protocol-criteria-2025.xlsx"), sheet = sheet)
}