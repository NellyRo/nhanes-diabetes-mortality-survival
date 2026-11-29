# testthat runs from tests/testthat; resolve everything from the repository root.
ROOT <- normalizePath(file.path("..", ".."))
source(file.path(ROOT, "R", "sql_helpers.R"))

DB_PATH <- file.path(ROOT, "data", "nhanes.duckdb")
RESULTS_PATH <- file.path(ROOT, "reports", "results.json")

sql_path <- function(name) file.path(ROOT, "sql", name)

# Build one fixed-width Linked Mortality File line from named fields (1-based columns).
lmf_line <- function(seqn, eligstat = ".", mortstat = ".", ucod = "...", diabetes = ".",
                     hyperten = ".", permth_int = "  .", permth_exm = "  .") {
  chars <- rep(" ", 48)
  put <- function(chars, start, value) {
    v <- strsplit(value, "")[[1]]
    chars[start:(start + length(v) - 1)] <- v
    chars
  }
  chars <- put(chars, 1, sprintf("%06d", seqn))
  chars <- put(chars, 15, eligstat)
  chars <- put(chars, 16, mortstat)
  chars <- put(chars, 17, ucod)
  chars <- put(chars, 20, diabetes)
  chars <- put(chars, 21, hyperten)
  chars <- put(chars, 43, permth_int)
  chars <- put(chars, 46, permth_exm)
  paste(chars, collapse = "")
}

# A one-row-per-participant fixture for the raw_* tables; unspecified fields get valid defaults.
fixture_person <- function(SEQN, SDDSRVYR = 10, RIDSTATR = 2, RIAGENDR = 1, RIDAGEYR = 50,
                           RIDRETH1 = 3, DMDEDUC2 = 4, INDFMPIR = 2, RIDEXPRG = NA,
                           WTMEC2YR = 50000, WTMEC4YR = NA, SDMVPSU = 1, SDMVSTRA = 140,
                           LBXGH = 5.2, DIQ010 = 2, BMXBMI = 24, SMQ020 = 2, SMQ040 = NA,
                           MCQ160 = 2, BPQ020 = 2) {
  # All columns numeric, as read_xpt returns them (an all-NA column must not become logical).
  df <- data.frame(SEQN, SDDSRVYR, RIDSTATR, RIAGENDR, RIDAGEYR, RIDRETH1, DMDEDUC2, INDFMPIR,
             RIDEXPRG, WTMEC2YR, WTMEC4YR, SDMVPSU, SDMVSTRA, LBXGH, DIQ010, BMXBMI,
             SMQ020, SMQ040, MCQ160B = MCQ160, MCQ160C = 2, MCQ160D = 2, MCQ160E = 2,
             MCQ160F = 2, BPQ020)
  df[] <- lapply(df, as.numeric)
  df
}

# Load fixture people and mortality lines into an in-memory DuckDB and run the SQL layer.
run_fixture_pipeline <- function(people, lmf_lines) {
  dir <- tempfile("lmf"); dir.create(dir)
  writeLines(paste0(lmf_lines, "\r"), file.path(dir, "NHANES_2017_2018_MORT_2019_PUBLIC.dat"))
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  for (component in names(NHANES_COLUMNS)) {
    DBI::dbWriteTable(con, paste0("raw_", component), people[NHANES_COLUMNS[[component]]])
  }
  for (f in SQL_FILES) run_sql_file(con, file.path(ROOT, f), params = list(raw_dir = dir))
  con
}
