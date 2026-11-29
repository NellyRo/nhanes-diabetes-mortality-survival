-- Parse the NCHS public-use Linked Mortality Files (fixed-width ASCII) in SQL.
--
-- Layout from the NCHS NHANES read-in program (R_ReadInProgramAllSurveys.R, 2019 release):
--   SEQN 1-6 | ELIGSTAT 15 | MORTSTAT 16 | UCOD_LEADING 17-19 | DIABETES 20 | HYPERTEN 21 |
--   PERMTH_INT 43-45 | PERMTH_EXM 46-48. Missing values are written as '.' or blanks.
-- {{raw_dir}} is filled in by R/sql_helpers.R.

CREATE OR REPLACE TABLE raw_mortality_lines AS
SELECT
    rtrim(line, chr(13)) AS line,
    regexp_extract(filename, 'NHANES_([0-9]{4})_[0-9]{4}_MORT', 1)::INTEGER AS cycle_start_year
FROM read_csv(
    '{{raw_dir}}/NHANES_*_MORT_2019_PUBLIC.dat',
    columns = {'line': 'VARCHAR'},
    header = false,
    delim = '\x1f',
    quote = '',
    escape = '',
    auto_detect = false,
    filename = true
)
WHERE length(trim(line)) > 0;

CREATE OR REPLACE TABLE mortality AS
SELECT
    CAST(substr(line, 1, 6) AS INTEGER)                        AS seqn,
    cycle_start_year,
    TRY_CAST(nullif(trim(substr(line, 15, 1)), '.') AS INTEGER) AS eligstat,
    TRY_CAST(nullif(trim(substr(line, 16, 1)), '.') AS INTEGER) AS mortstat,
    TRY_CAST(nullif(trim(substr(line, 17, 3)), '.') AS INTEGER) AS ucod_leading,
    TRY_CAST(nullif(trim(substr(line, 20, 1)), '.') AS INTEGER) AS diabetes_mcod,
    TRY_CAST(nullif(trim(substr(line, 21, 1)), '.') AS INTEGER) AS hyperten_mcod,
    TRY_CAST(nullif(trim(substr(line, 43, 3)), '.') AS INTEGER) AS permth_int,
    TRY_CAST(nullif(trim(substr(line, 46, 3)), '.') AS INTEGER) AS permth_exm
FROM raw_mortality_lines;
