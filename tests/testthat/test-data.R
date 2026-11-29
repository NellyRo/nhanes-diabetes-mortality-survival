# Integrity checks on the real NHANES data and the DuckDB database built from it.
# Skipped when the pipeline has not been run.

skip_if_no_db <- function() skip_if_not(file.exists(DB_PATH), "run R/build_database.R first")

with_db <- function(code) {
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), DB_PATH, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  code(con)
}

test_that("every downloaded file matches the SHA-256 manifest", {
  skip_if_not(dir.exists(file.path(ROOT, "data", "raw")), "run R/download_data.R first")
  manifest <- jsonlite::fromJSON(file.path(ROOT, "reports", "data_manifest.json"))$files
  expect_length(manifest, 80)
  for (name in names(manifest)) {
    path <- file.path(ROOT, "data", "raw", name)
    expect_true(file.exists(path), info = name)
    expect_identical(digest::digest(path, algo = "sha256", file = TRUE), manifest[[name]]$sha256,
                     info = name)
  }
})

test_that("participant counts per cycle match the NCHS published sample sizes", {
  skip_if_no_db()
  # Total interviewed + examined participants in each DEMO file (NHANES documentation).
  published <- c(9965, 11039, 10122, 10348, 10149, 10537, 9756, 10175, 9971, 9254)
  got <- with_db(\(con) DBI::dbGetQuery(con,
    "SELECT SDDSRVYR AS cycle, count(*) AS n FROM raw_demo GROUP BY 1 ORDER BY 1"))
  expect_equal(got$cycle, 1:10)
  expect_equal(got$n, published)
})

test_that("each cycle's mortality file covers exactly that cycle's participants", {
  skip_if_no_db()
  res <- with_db(\(con) DBI::dbGetQuery(con, "
    SELECT
      (SELECT count(*) FROM mortality)                                          AS n_mort,
      (SELECT count(*) FROM raw_demo)                                           AS n_demo,
      (SELECT count(*) FROM mortality m ANTI JOIN raw_demo d ON d.SEQN = m.seqn) AS orphans,
      (SELECT count(*) FROM mortality m JOIN raw_demo d ON d.SEQN = m.seqn
        WHERE m.cycle_start_year <> 1997 + 2 * d.SDDSRVYR)                       AS wrong_cycle"))
  expect_equal(res$n_mort, res$n_demo)
  expect_equal(res$orphans, 0)
  expect_equal(res$wrong_cycle, 0)
})

test_that("the analytic cohort is internally consistent", {
  skip_if_no_db()
  res <- with_db(\(con) DBI::dbGetQuery(con, "
    SELECT
      count(*) - count(DISTINCT seqn)                                      AS dup_seqn,
      count(*) FILTER (WHERE in_cohort)                                    AS n_cohort,
      (SELECT n_remaining FROM cohort_flow WHERE step = 6)                 AS n_flow,
      count(*) FILTER (WHERE in_cohort AND (fu_months < 0 OR fu_months > 252)) AS bad_fu,
      count(*) FILTER (WHERE in_cohort AND death_cvd = 1 AND death_all = 0)    AS cvd_not_dead,
      count(*) FILTER (WHERE in_cohort AND (age < 20 OR age > 79))         AS bad_age,
      count(*) FILTER (WHERE in_cohort AND glycaemic_status IS NULL)       AS no_exposure,
      sum(wt_mec_20yr) / 1e6                                               AS weighted_pop_m
    FROM analytic"))
  expect_equal(res$dup_seqn, 0)
  expect_equal(res$n_cohort, res$n_flow)
  expect_equal(res$bad_fu, 0)          # follow-up cannot exceed Jan 1999 -> Dec 2019
  expect_equal(res$cvd_not_dead, 0)
  expect_equal(res$bad_age, 0)
  expect_equal(res$no_exposure, 0)
  # Pooled MEC weights should reproduce the average US civilian non-institutionalised
  # population over 1999-2018 (about 300 million).
  expect_gt(res$weighted_pop_m, 280)
  expect_lt(res$weighted_pop_m, 320)
})

test_that("the participant flow only ever removes people", {
  skip_if_no_db()
  flow <- with_db(\(con) DBI::dbGetQuery(con, "SELECT * FROM cohort_flow ORDER BY step"))
  expect_equal(flow$step, 0:6)
  expect_true(all(diff(flow$n_remaining) <= 0))
  expect_equal(flow$n_remaining[1], 101316)
})
