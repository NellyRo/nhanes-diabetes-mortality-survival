# Load the raw NHANES files into DuckDB and run the SQL layer (sql/01-03).
#
# R does only what SQL cannot: reading SAS transport (.xpt) files. Everything else
# (fixed-width mortality parsing, joins, derivations, eligibility, participant flow) is SQL.
#
# Output: data/nhanes.duckdb with tables raw_*, mortality, participants, eligibility,
# cohort_flow and analytic; reports/cohort_flow.csv.
#
# Usage: Rscript R/build_database.R

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(purrr)
})
source("R/sql_helpers.R")

raw_dir <- file.path("data", "raw")
db_path <- file.path("data", "nhanes.duckdb")

suffixes <- c("", "_B", "_C", "_D", "_E", "_F", "_G", "_H", "_I", "_J")
component_file <- function(component, i) {
  s <- suffixes[i]
  if (component == "ghb") return(c("LAB10", "L10_B", "L10_C")[i] %||% paste0("GHB", s))
  paste0(toupper(component), s)
}
`%||%` <- function(a, b) if (length(a) == 0 || is.na(a)) b else a

read_component <- function(component) {
  cols <- NHANES_COLUMNS[[component]]
  map_dfr(seq_along(suffixes), function(i) {
    df <- read_xpt(file.path(raw_dir, paste0(component_file(component, i), ".xpt")))
    df <- zap_labels(df)
    for (col in setdiff(cols, names(df))) df[[col]] <- NA_real_
    df[cols]
  })
}

if (file.exists(db_path)) file.remove(db_path)
con <- dbConnect(duckdb::duckdb(shared_home = FALSE), db_path)
on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)

for (component in names(NHANES_COLUMNS)) {
  df <- read_component(component)
  if (anyDuplicated(df$SEQN)) stop("duplicate SEQN in ", component)
  dbWriteTable(con, paste0("raw_", component), as.data.frame(df), overwrite = TRUE)
  message(sprintf("raw_%-5s %6d rows", component, nrow(df)))
}

for (f in SQL_FILES) {
  run_sql_file(con, f, params = list(raw_dir = raw_dir))
  message("ran ", f)
}

flow <- dbGetQuery(con, "SELECT * FROM cohort_flow ORDER BY step")
flow$excluded <- c(NA, -diff(flow$n_remaining))
write.csv(flow, file.path("reports", "cohort_flow.csv"), row.names = FALSE)
print(flow)
