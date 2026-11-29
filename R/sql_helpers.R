# Helpers for running the SQL layer of the pipeline against DuckDB.

suppressPackageStartupMessages({
  library(DBI)
  library(duckdb)
})

# Split a .sql file into statements. Statements end with a semicolon at the end of a line;
# `--` comments are removed first so that a semicolon inside a comment cannot split a statement.
read_sql_statements <- function(path, params = list()) {
  sql <- paste(readLines(path, warn = FALSE), collapse = "\n")
  for (key in names(params)) {
    sql <- gsub(paste0("{{", key, "}}"), params[[key]], sql, fixed = TRUE)
  }
  if (grepl("\\{\\{[a-z_]+\\}\\}", sql)) stop("unfilled placeholder in ", path)
  sql <- gsub("--[^\n]*", "", sql)
  stmts <- trimws(strsplit(sql, ";[ \t]*(\n|$)")[[1]])
  stmts[nzchar(stmts)]
}

run_sql_file <- function(con, path, params = list()) {
  for (stmt in read_sql_statements(path, params)) DBI::dbExecute(con, stmt)
  invisible(TRUE)
}

# Columns kept from each NHANES component. Columns absent in a cycle are filled with NA so that
# all cycles stack into one table per component.
NHANES_COLUMNS <- list(
  demo = c("SEQN", "SDDSRVYR", "RIDSTATR", "RIAGENDR", "RIDAGEYR", "RIDRETH1", "DMDEDUC2",
           "INDFMPIR", "RIDEXPRG", "WTMEC2YR", "WTMEC4YR", "SDMVPSU", "SDMVSTRA"),
  ghb = c("SEQN", "LBXGH"),
  diq = c("SEQN", "DIQ010"),
  bmx = c("SEQN", "BMXBMI"),
  smq = c("SEQN", "SMQ020", "SMQ040"),
  mcq = c("SEQN", "MCQ160B", "MCQ160C", "MCQ160D", "MCQ160E", "MCQ160F"),
  bpq = c("SEQN", "BPQ020")
)

SQL_FILES <- c("sql/01_mortality.sql", "sql/02_participants.sql", "sql/03_cohort.sql")
