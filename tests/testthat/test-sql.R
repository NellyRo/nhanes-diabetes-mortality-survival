# Unit tests for the SQL layer on small hand-built fixtures (no downloaded data needed).

test_that("statement splitter ignores semicolons in comments and fills placeholders", {
  f <- tempfile(fileext = ".sql")
  writeLines(c("-- a comment; with a semicolon", "SELECT 1;", "SELECT '{{x}}' AS y;"), f)
  stmts <- read_sql_statements(f, list(x = "filled"))
  expect_equal(stmts, c("SELECT 1", "SELECT 'filled' AS y"))
  expect_error(read_sql_statements(f), "unfilled placeholder")
})

test_that("Linked Mortality File fixed-width fields are parsed from the NCHS layout", {
  people <- rbind(fixture_person(1), fixture_person(2), fixture_person(3), fixture_person(4))
  con <- run_fixture_pipeline(people, c(
    lmf_line(1, "1", "0", permth_int = "120", permth_exm = "119"),
    lmf_line(2, "1", "1", ucod = "001", diabetes = "1", hyperten = "0", "036", "035"),
    lmf_line(3, "1", "1", ucod = "010", diabetes = "0", hyperten = "1", " 12", " 11"),
    "000004        2.   ..                     .  ."  # real-format line: ineligible, all missing
  ))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  m <- DBI::dbGetQuery(con, "SELECT * FROM mortality ORDER BY seqn")
  expect_equal(m$seqn, 1:4)
  expect_equal(m$eligstat, c(1L, 1L, 1L, 2L))
  expect_equal(m$mortstat, c(0L, 1L, 1L, NA))
  expect_equal(m$ucod_leading, c(NA, 1L, 10L, NA))
  expect_equal(m$diabetes_mcod, c(NA, 1L, 0L, NA))
  expect_equal(m$hyperten_mcod, c(NA, 0L, 1L, NA))
  expect_equal(m$permth_int, c(120L, 36L, 12L, NA))
  expect_equal(m$permth_exm, c(119L, 35L, 11L, NA))
  expect_equal(unique(m$cycle_start_year), 2017L)
})

test_that("glycaemic status follows ADA cut-points and self-report takes priority", {
  people <- rbind(
    fixture_person(1, LBXGH = 5.6),
    fixture_person(2, LBXGH = 5.7),
    fixture_person(3, LBXGH = 6.4),
    fixture_person(4, LBXGH = 6.5),
    fixture_person(5, LBXGH = 5.0, DIQ010 = 1),   # diagnosed, well controlled
    fixture_person(6, LBXGH = 6.0, DIQ010 = 3),   # borderline -> classified by HbA1c
    fixture_person(7, LBXGH = 6.0, DIQ010 = 9),   # don't know -> missing
    fixture_person(8, LBXGH = NA)                 # no HbA1c -> missing
  )
  con <- run_fixture_pipeline(people, vapply(1:8, function(i) lmf_line(i, "1", "0", permth_exm = "100"), ""))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  got <- DBI::dbGetQuery(con, "SELECT glycaemic_status FROM participants ORDER BY seqn")$glycaemic_status
  expect_equal(got, c("Normoglycaemia", "Prediabetes", "Prediabetes", "Undiagnosed diabetes",
                      "Diagnosed diabetes", "Prediabetes", NA, NA))
})

test_that("pooled 20-year weights use the 4-year weight for 1999-2002 and outcomes are coded", {
  people <- rbind(
    fixture_person(1, SDDSRVYR = 1, WTMEC2YR = 999, WTMEC4YR = 40000),
    fixture_person(2, SDDSRVYR = 3, WTMEC2YR = 30000),
    fixture_person(3), fixture_person(4)
  )
  con <- run_fixture_pipeline(people, c(
    lmf_line(1, "1", "1", ucod = "005", permth_exm = "050"),   # stroke -> CVD death
    lmf_line(2, "1", "1", ucod = "002", permth_exm = "060"),   # cancer -> other death
    lmf_line(3, "1", "0", permth_exm = "070"),
    lmf_line(4, "1", "1", ucod = "001", permth_exm = "010")    # heart disease -> CVD death
  ))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  p <- DBI::dbGetQuery(con, "SELECT * FROM participants ORDER BY seqn")
  expect_equal(p$wt_mec_20yr[1:2], c(40000 * 2 / 10, 30000 / 10))
  expect_equal(p$death_all, c(1L, 1L, 0L, 1L))
  expect_equal(p$death_cvd, c(1L, 0L, 0L, 1L))
  expect_equal(p$cr_status, c(1L, 2L, 0L, 1L))
  expect_equal(p$fu_months, c(50L, 60L, 70L, 10L))
})

test_that("covariates map NHANES codes and treat refused / don't know as missing", {
  people <- rbind(
    fixture_person(1, SMQ020 = 1, SMQ040 = 1, DMDEDUC2 = 2, INDFMPIR = NA, BMXBMI = 31, MCQ160 = 1),
    fixture_person(2, SMQ020 = 1, SMQ040 = 3, DMDEDUC2 = 3, INDFMPIR = 0.5, BMXBMI = 27),
    fixture_person(3, SMQ020 = 7, DMDEDUC2 = 9, INDFMPIR = 4, MCQ160 = 9, BPQ020 = 9)
  )
  con <- run_fixture_pipeline(people, vapply(1:3, function(i) lmf_line(i, "1", "0", permth_exm = "100"), ""))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  p <- DBI::dbGetQuery(con, "SELECT * FROM participants ORDER BY seqn")
  expect_equal(p$smoking, c("Current", "Former", NA))
  expect_equal(p$education, c("Less than high school", "High school / GED", NA))
  expect_equal(p$income_pir, c("Missing", "<1.3", ">=3.5"))
  expect_equal(p$bmi_cat, c(">=30", "25-29.9", "<25"))
  expect_equal(p$prevalent_cvd, c(1L, 0L, NA))
  expect_equal(p$hypertension, c(0L, 0L, NA))
})

test_that("eligibility excludes by age, pregnancy, linkage and covariates, and the flow is monotone", {
  people <- rbind(
    fixture_person(1),                       # eligible
    fixture_person(2, RIDAGEYR = 19),        # too young
    fixture_person(3, RIDAGEYR = 80),        # top-coded age band excluded
    fixture_person(4, RIAGENDR = 2, RIDEXPRG = 1),  # pregnant
    fixture_person(5, RIDSTATR = 1),         # interviewed only
    fixture_person(6),                       # not eligible for linkage
    fixture_person(7, SMQ020 = 9)            # missing covariate
  )
  con <- run_fixture_pipeline(people, c(
    vapply(c(1:5, 7), function(i) lmf_line(i, "1", "0", permth_exm = "100"), ""),
    lmf_line(6, "3")
  ))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  a <- DBI::dbGetQuery(con, "SELECT seqn, in_cohort FROM analytic ORDER BY seqn")
  expect_false(5 %in% a$seqn)                       # not examined -> not in the design
  expect_equal(a$seqn[a$in_cohort], 1L)
  flow <- DBI::dbGetQuery(con, "SELECT n_remaining FROM cohort_flow ORDER BY step")$n_remaining
  expect_equal(flow, c(7, 6, 4, 3, 3, 2, 1))
  expect_true(all(diff(flow) <= 0))
})
