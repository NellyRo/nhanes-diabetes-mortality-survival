# Checks on the analysis outputs and on the README staying in sync with them.

skip_if_no_results <- function() skip_if_not(file.exists(RESULTS_PATH), "run R/analysis.R first")
load_results <- function() jsonlite::fromJSON(RESULTS_PATH)

test_that("results.json agrees with the database cohort", {
  skip_if_no_results()
  skip_if_not(file.exists(DB_PATH))
  r <- load_results()
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), DB_PATH, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  db <- DBI::dbGetQuery(con, "SELECT count(*) n, sum(death_all) d, sum(death_cvd) c
                              FROM analytic WHERE in_cohort")
  expect_equal(r$cohort$n, db$n)
  expect_equal(r$cohort$deaths, db$d)
  expect_equal(r$cohort$cvd_deaths, db$c)
  expect_equal(sum(sapply(r$cohort$by_group, `[[`, "n")), r$cohort$n)
  expect_equal(sum(sapply(r$cohort$by_group, `[[`, "weighted_prevalence_pct")), 100, tolerance = 1e-6)
})

test_that("every hazard ratio has a valid confidence interval", {
  skip_if_no_results()
  r <- load_results()
  hr <- rbind(r$hazard_ratios, r$fine_gray)
  expect_true(all(is.finite(c(hr$hr, hr$lo, hr$hi))))
  expect_true(all(hr$lo < hr$hr & hr$hr < hr$hi))
  expect_true(all(hr$p >= 0 & hr$p <= 1))
  # 4 main models + 4 sensitivity analyses, 3 contrasts each, plus 3 Fine-Gray contrasts.
  expect_equal(nrow(r$hazard_ratios), 24)
  expect_equal(nrow(r$fine_gray), 3)
})

test_that("cumulative incidences are probabilities and ordered by glycaemic severity", {
  skip_if_no_results()
  cif <- load_results()$cumulative_incidence_15y
  expect_true(all(cif$cvd >= 0 & cif$other >= 0 & cif$cvd + cif$other <= 1))
  ord <- cif$cvd[match(c("Normoglycaemia", "Diagnosed diabetes"), cif$group)]
  expect_lt(ord[1], ord[2])
})

test_that("diagnosed diabetes carries excess mortality in every specification (known epidemiology)", {
  skip_if_no_results()
  hr <- load_results()$hazard_ratios
  dm <- hr[hr$group == "Diagnosed diabetes", ]
  expect_equal(nrow(dm), 8)
  expect_true(all(dm$lo > 1))
})

test_that("the README quotes the current results", {
  skip_if_no_results()
  readme <- paste(readLines(file.path(ROOT, "README.md"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  r <- load_results()
  hr <- r$hazard_ratios
  pick <- function(model, outcome, group) {
    x <- hr[hr$model == model & hr$outcome == outcome & hr$group == group, ]
    enc2utf8(sprintf("%.2f (%.2f\u2013%.2f)", x$hr, x$lo, x$hi))
  }
  for (s in c(pick("Model 2", "All-cause", "Diagnosed diabetes"),
              pick("Model 2", "All-cause", "Prediabetes"),
              pick("Model 2", "CVD (cause-specific)", "Diagnosed diabetes"))) {
    expect_true(grepl(s, readme, fixed = TRUE), info = s)
  }
  expect_true(grepl(format(r$cohort$n, big.mark = ","), readme, fixed = TRUE))
  expect_true(grepl(format(r$cohort$deaths, big.mark = ","), readme, fixed = TRUE))
})
