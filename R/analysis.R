# Survey-weighted survival analysis of glycaemic status and mortality, NHANES 1999-2018
# linked to the National Death Index through 31 December 2019.
#
# Reads the `analytic` table built by the SQL layer and writes, to reports/:
#   results.json, table1.csv, hazard_ratios.csv, and four figures.
#
# Design: every examined participant enters the survey design (masked variance PSUs nested
# in strata, pooled 20-year MEC weights); the analytic cohort is analysed as a domain with
# subset(), so standard errors reflect the full NHANES design.
#
# Usage: Rscript R/analysis.R

suppressPackageStartupMessages({
  library(DBI)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(ggplot2)
  library(survival)
  library(survey)
  library(splines)
  library(jsonlite)
})

options(survey.lonely.psu = "adjust")
set.seed(20191231)
dir.create("reports", showWarnings = FALSE)

GROUPS <- c("Normoglycaemia", "Prediabetes", "Undiagnosed diabetes", "Diagnosed diabetes")
# Categorical palette, fixed order (validated for colour-vision deficiency; labels are always
# direct or in a legend, so identity never relies on colour alone).
PALETTE <- setNames(c("#257de0", "#f47230", "#00b894", "#f2a600"), GROUPS)
INK <- "#191919"; INK_2 <- "#666666"; GRID <- "#e6e6e6"

theme_report <- function() {
  theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = GRID, linewidth = 0.3),
          axis.text = element_text(colour = INK_2), axis.title = element_text(colour = INK_2),
          plot.title = element_text(colour = INK, face = "bold"),
          plot.subtitle = element_text(colour = INK_2),
          plot.caption = element_text(colour = INK_2, hjust = 0),
          legend.position = "top", legend.title = element_blank(),
          plot.background = element_rect(fill = "white", colour = NA))
}

# ---------------------------------------------------------------- data
con <- dbConnect(duckdb::duckdb(shared_home = FALSE), "data/nhanes.duckdb", read_only = TRUE)
dat <- dbGetQuery(con, "SELECT * FROM analytic")
flow <- dbGetQuery(con, "SELECT * FROM cohort_flow ORDER BY step")
dbDisconnect(con, shutdown = TRUE)

dat <- dat |>
  mutate(
    glycaemic_status = factor(glycaemic_status, levels = GROUPS),
    sex = factor(sex, levels = c("Male", "Female")),
    race_ethnicity = factor(race_ethnicity, levels = c("Non-Hispanic White", "Non-Hispanic Black",
                                                       "Mexican American", "Other Hispanic",
                                                       "Other / multiracial")),
    education = factor(education, levels = c("Some college or above", "High school / GED",
                                             "Less than high school")),
    income_pir = factor(income_pir, levels = c(">=3.5", "1.3-3.49", "<1.3", "Missing")),
    smoking = factor(smoking, levels = c("Never", "Former", "Current")),
    bmi_cat = factor(bmi_cat, levels = c("<25", "25-29.9", ">=30")),
    fu_years = fu_months / 12,
    age_exit = age + fu_months / 12,
    early_death = death_all == 1 & fu_months < 24,
    in_cohort = as.logical(in_cohort)
  )

design_all <- svydesign(ids = ~psu, strata = ~strata, weights = ~wt_mec_20yr,
                        nest = TRUE, data = dat)
coh <- subset(design_all, in_cohort)
cd <- dat |> filter(in_cohort)

# ---------------------------------------------------------------- table 1
pct <- function(var, level) {
  f <- as.formula(paste0("~I(", var, " == '", level, "')"))
  r <- svyby(f, ~glycaemic_status, coh, svymean, na.rm = TRUE)
  setNames(100 * r[[paste0("I(", var, " == \"", level, "\")TRUE")]], r$glycaemic_status)
}
mean_by <- function(var) {
  r <- svyby(as.formula(paste0("~", var)), ~glycaemic_status, coh, svymean, na.rm = TRUE)
  setNames(r[[var]], r$glycaemic_status)
}
rows <- list(
  "Participants, n (unweighted)" = table(cd$glycaemic_status),
  "Weighted population, millions" = tapply(cd$wt_mec_20yr, cd$glycaemic_status, sum) / 1e6,
  "Weighted prevalence, %" = 100 * prop.table(tapply(cd$wt_mec_20yr, cd$glycaemic_status, sum)),
  "Age, mean years" = mean_by("age"),
  "HbA1c, mean %" = mean_by("hba1c"),
  "Female, %" = pct("sex", "Female"),
  "Non-Hispanic Black, %" = pct("race_ethnicity", "Non-Hispanic Black"),
  "Mexican American, %" = pct("race_ethnicity", "Mexican American"),
  "Less than high school, %" = pct("education", "Less than high school"),
  "Income-to-poverty ratio <1.3, %" = pct("income_pir", "<1.3"),
  "Current smoker, %" = pct("smoking", "Current"),
  "BMI >=30 kg/m2, %" = pct("bmi_cat", ">=30"),
  "Self-reported hypertension, %" = 100 * mean_by("hypertension"),
  "Prevalent CVD, %" = 100 * mean_by("prevalent_cvd"),
  "Deaths, n" = tapply(cd$death_all, cd$glycaemic_status, sum),
  "CVD deaths, n" = tapply(cd$death_cvd, cd$glycaemic_status, sum),
  "Follow-up, median years" = tapply(cd$fu_years, cd$glycaemic_status, median)
)
table1 <- map_dfr(names(rows), function(nm) {
  v <- rows[[nm]][GROUPS]
  digits <- if (grepl("n \\(|, n$", nm)) 0 else 1
  tibble(characteristic = nm, !!!setNames(as.list(round(as.numeric(v), digits)), GROUPS))
})
write.csv(table1, "reports/table1.csv", row.names = FALSE)

# Weighted crude death rates per 1,000 person-years.
rates <- svyby(~death_all, ~glycaemic_status, coh, svyratio, denominator = ~fu_years)
crude_rate <- setNames(1000 * coef(rates), GROUPS)

# ---------------------------------------------------------------- Cox models
COV_M1 <- "age + sex + race_ethnicity"
COV_M2 <- paste(COV_M1, "+ education + income_pir + smoking + bmi_cat + hypertension + prevalent_cvd")

hr_table <- function(fit, label, outcome) {
  est <- coef(fit); se <- sqrt(diag(vcov(fit)))
  keep <- grep("^glycaemic_status", names(est))
  tibble(model = label, outcome = outcome,
         group = sub("^glycaemic_status", "", names(est)[keep]),
         hr = exp(est[keep]), lo = exp(est[keep] - 1.96 * se[keep]),
         hi = exp(est[keep] + 1.96 * se[keep]),
         p = 2 * pnorm(-abs(est[keep] / se[keep])))
}
fit_cox <- function(event, covs, design = coh, time = "fu_months") {
  svycoxph(as.formula(paste0("Surv(", time, ", ", event, ") ~ glycaemic_status + ", covs)),
           design = design)
}

fits <- list(
  all_m1 = fit_cox("death_all", COV_M1),
  all_m2 = fit_cox("death_all", COV_M2),
  cvd_m1 = fit_cox("death_cvd", COV_M1),
  cvd_m2 = fit_cox("death_cvd", COV_M2)
)
hrs <- bind_rows(
  hr_table(fits$all_m1, "Model 1", "All-cause"),
  hr_table(fits$all_m2, "Model 2", "All-cause"),
  hr_table(fits$cvd_m1, "Model 1", "CVD (cause-specific)"),
  hr_table(fits$cvd_m2, "Model 2", "CVD (cause-specific)")
)

# ---------------------------------------------------------------- sensitivity analyses
sens <- bind_rows(
  hr_table(fit_cox("death_all", COV_M2, subset(coh, !early_death)),
           "Exclude deaths in first 2 years", "All-cause"),
  hr_table(fit_cox("death_all", sub(" \\+ prevalent_cvd", "", COV_M2), subset(coh, prevalent_cvd == 0)),
           "Exclude prevalent CVD", "All-cause"),
  hr_table(fit_cox("death_all", COV_M2, update(subset(coh, income_pir != "Missing"),
                                                 income_pir = droplevels(income_pir))),
           "Complete case (income known)", "All-cause"),
  hr_table(svycoxph(as.formula(paste0("Surv(age, age_exit, death_all) ~ glycaemic_status + ",
                                      sub("^age \\+ ", "", COV_M2))), design = coh),
           "Age as time scale", "All-cause")
)
hrs_all <- bind_rows(hrs, sens)
write.csv(hrs_all |> mutate(across(hr:hi, \(x) round(x, 3)), p = signif(p, 3)),
          "reports/hazard_ratios.csv", row.names = FALSE)

# Proportional hazards: Schoenfeld residual test on the weighted (non-design) Cox model.
ph_fit <- coxph(as.formula(paste0("Surv(fu_months, death_all) ~ glycaemic_status + ", COV_M2)),
                data = cd, weights = wt_mec_20yr / mean(wt_mec_20yr), robust = TRUE)
zph <- cox.zph(ph_fit)
ph <- list(glycaemic_status_p = unname(zph$table["glycaemic_status", "p"]),
           global_p = unname(zph$table["GLOBAL", "p"]))

# ---------------------------------------------------------------- competing risks (CVD death)
# Weighted Aalen-Johansen cumulative incidence: CVD death with non-CVD death as a competing event.
cd$cr_factor <- factor(cd$cr_status, levels = 0:2, labels = c("censor", "cvd", "other"))
aj <- survfit(Surv(fu_years, cr_factor) ~ glycaemic_status, data = cd, weights = wt_mec_20yr)
aj_s <- summary(aj, times = seq(0, 20, by = 0.25), extend = TRUE)
cif <- tibble(group = sub("glycaemic_status=", "", aj_s$strata), time = aj_s$time,
              cvd = aj_s$pstate[, which(aj$states == "cvd")],
              other = aj_s$pstate[, which(aj$states == "other")])
cif_15 <- cif |> filter(abs(time - 15) < 1e-9) |> select(group, cvd, other)

# Weighted Fine-Gray subdistribution hazards (robust SE clustered on PSU; not fully design-based).
cd$psu_id <- interaction(cd$strata, cd$psu, drop = TRUE)
fg_data <- finegray(as.formula(paste0("Surv(fu_months, cr_factor) ~ glycaemic_status + ", COV_M2,
                                      " + wt_mec_20yr + psu_id")),
                    data = cd, etype = "cvd")
fg_fit <- coxph(as.formula(paste0("Surv(fgstart, fgstop, fgstatus) ~ glycaemic_status + ", COV_M2)),
                data = fg_data, weights = fgwt * wt_mec_20yr / mean(cd$wt_mec_20yr),
                cluster = psu_id)
fg <- hr_table(fg_fit, "Fine-Gray (Model 2)", "CVD (subdistribution)")

# ---------------------------------------------------------------- HbA1c spline (no diagnosed diabetes)
nd <- subset(coh, glycaemic_status != "Diagnosed diabetes")
nd_df <- cd |> filter(glycaemic_status != "Diagnosed diabetes")
knots <- quantile(nd_df$hba1c, c(0.10, 0.50, 0.90))
bknots <- quantile(nd_df$hba1c, c(0.01, 0.99))
nd_df_clip <- pmin(pmax(nd_df$hba1c, bknots[1]), bknots[2])
spline_fit <- svycoxph(as.formula(paste0(
  "Surv(fu_months, death_all) ~ ns(pmin(pmax(hba1c, ", bknots[1], "), ", bknots[2], "), knots = c(",
  paste(knots, collapse = ", "), "), Boundary.knots = c(", bknots[1], ", ", bknots[2], ")) + ",
  COV_M2)), design = nd)
grid <- seq(bknots[1], bknots[2], by = 0.05)
ref <- 5.4
basis <- function(x) ns(x, knots = knots, Boundary.knots = bknots)
B <- basis(grid) - matrix(basis(ref), nrow = length(grid), ncol = length(knots) + 1, byrow = TRUE)
idx <- grep("^ns\\(", names(coef(spline_fit)))
lp <- as.vector(B %*% coef(spline_fit)[idx])
lp_se <- sqrt(rowSums((B %*% vcov(spline_fit)[idx, idx]) * B))
spline_curve <- tibble(hba1c = grid, hr = exp(lp), lo = exp(lp - 1.96 * lp_se), hi = exp(lp + 1.96 * lp_se))

# ---------------------------------------------------------------- figures
# Curves are drawn to 15 years: beyond that only the 1999-2004 cycles contribute and fewer
# than 200 participants with undiagnosed diabetes remain at risk.
T_MAX <- 15
at_risk <- function(t) {
  n <- tapply(cd$fu_years >= t, cd$glycaemic_status, sum)[GROUPS]
  paste0(GROUPS, " ", format(n, big.mark = ",", trim = TRUE), collapse = " | ")
}
# Push end-of-line labels apart so that they never overlap.
spread <- function(y, gap) {
  o <- order(y); v <- y[o]
  for (i in seq_along(v)[-1]) v[i] <- max(v[i], v[i - 1] + gap)
  y[o] <- v; y
}
fmt_hr <- function(h, l, u) sprintf("%.2f (%.2f-%.2f)", h, l, u)

# 1. Forest plot of adjusted hazard ratios.
forest <- bind_rows(hrs, fg) |>
  mutate(group = factor(group, levels = rev(GROUPS[-1])),
         panel = factor(paste(outcome, "-", model),
                        levels = c("All-cause - Model 1", "All-cause - Model 2",
                                   "CVD (cause-specific) - Model 1", "CVD (cause-specific) - Model 2",
                                   "CVD (subdistribution) - Fine-Gray (Model 2)")),
         label = fmt_hr(hr, lo, hi))
p_forest <- ggplot(forest, aes(x = hr, y = group, colour = group)) +
  geom_vline(xintercept = 1, colour = INK_2, linewidth = 0.4) +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, linewidth = 0.9) +
  geom_point(size = 2.6) +
  geom_text(aes(label = label, x = hi), hjust = -0.12, size = 3, colour = INK) +
  scale_x_log10(breaks = c(0.8, 1, 1.5, 2, 3, 4), limits = c(0.75, 6)) +
  scale_colour_manual(values = PALETTE, guide = "none") +
  facet_wrap(~panel, ncol = 1) +
  labs(title = "Glycaemic status and mortality, US adults 20-79 (NHANES 1999-2018)",
       subtitle = "Survey-weighted hazard ratios vs normoglycaemia, 95% CI (log scale)",
       x = "Hazard ratio", y = NULL,
       caption = paste("Model 1: age, sex, race/ethnicity. Model 2: + education, income, smoking, BMI,",
                       "hypertension, prevalent CVD.\nMortality follow-up through 31 Dec 2019 (NCHS Linked Mortality Files).")) +
  theme_report() + theme(strip.text = element_text(colour = INK, face = "bold", hjust = 0))
ggsave("reports/hazard_ratios_forest.png", p_forest, width = 8, height = 8.5, dpi = 200, device = ragg::agg_png)

# 2. Weighted Kaplan-Meier survival (crude).
km <- survfit(Surv(fu_years, death_all) ~ glycaemic_status, data = cd, weights = wt_mec_20yr)
km_s <- summary(km, times = seq(0, T_MAX, by = 0.25), extend = TRUE)
km_df <- tibble(group = factor(sub("glycaemic_status=", "", km_s$strata), levels = GROUPS),
                time = km_s$time, surv = km_s$surv, lo = km_s$lower, hi = km_s$upper)
km_end <- km_df |> filter(time == T_MAX) |> mutate(y_lab = spread(surv, 0.025))
p_km <- ggplot(km_df, aes(time, surv, colour = group, fill = group)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, colour = NA) +
  geom_step(linewidth = 0.8) +
  geom_text(data = km_end, aes(x = T_MAX + 0.25, y = y_lab, label = group), hjust = 0, size = 3.1,
            colour = INK) +
  scale_colour_manual(values = PALETTE) + scale_fill_manual(values = PALETTE) +
  scale_x_continuous(breaks = seq(0, T_MAX, 5), limits = c(0, T_MAX + 4.5)) +
  scale_y_continuous(labels = scales::percent, limits = c(0.55, 1)) +
  labs(title = "Survival by glycaemic status (survey-weighted Kaplan-Meier, unadjusted)",
       subtitle = "Differences partly reflect age: people with diabetes are older (see Table 1)",
       x = "Years since examination", y = "Surviving",
       caption = paste("At risk at 15 years:", at_risk(T_MAX))) +
  theme_report()
ggsave("reports/km_survival.png", p_km, width = 8, height = 5, dpi = 200, device = ragg::agg_png)

# 3. Cumulative incidence of CVD death with competing non-CVD death.
cif_df <- cif |> filter(time <= T_MAX) |> mutate(group = factor(group, levels = GROUPS))
cif_end <- cif_df |> filter(time == T_MAX) |> mutate(y_lab = spread(cvd, 0.006))
p_cif <- ggplot(cif_df, aes(time, cvd, colour = group)) +
  geom_step(linewidth = 0.8) +
  geom_text(data = cif_end, aes(x = T_MAX + 0.25, y = y_lab, label = group), hjust = 0, size = 3.1,
            colour = INK) +
  scale_colour_manual(values = PALETTE) +
  scale_x_continuous(breaks = seq(0, T_MAX, 5), limits = c(0, T_MAX + 4.5)) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Cumulative incidence of CVD death (non-CVD death as a competing risk)",
       subtitle = "Survey-weighted Aalen-Johansen estimator, unadjusted",
       x = "Years since examination", y = "Cumulative incidence of CVD death",
       caption = paste("At risk at 15 years:", at_risk(T_MAX))) +
  theme_report()
ggsave("reports/cvd_cumulative_incidence.png", p_cif, width = 8, height = 5, dpi = 200, device = ragg::agg_png)

# 4. HbA1c dose-response among adults without diagnosed diabetes.
p_spline <- ggplot(spline_curve, aes(hba1c, hr)) +
  geom_hline(yintercept = 1, colour = INK_2, linewidth = 0.4) +
  geom_vline(xintercept = c(5.7, 6.5), colour = INK_2, linewidth = 0.3, linetype = "dashed") +
  annotate("text", x = c(5.7, 6.5), y = max(spline_curve$hi), label = c("5.7%", "6.5%"),
           hjust = -0.15, vjust = 1, size = 3, colour = INK_2) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = PALETTE[[1]], alpha = 0.18) +
  geom_line(colour = PALETTE[[1]], linewidth = 0.9) +
  scale_y_log10() +
  labs(title = "HbA1c and all-cause mortality, adults without diagnosed diabetes",
       subtitle = sprintf("Survey-weighted Cox, natural cubic spline (knots at %s%%), reference HbA1c %.1f%%, Model 2",
                          paste(knots, collapse = ", "), ref),
       x = "HbA1c (%)", y = "Hazard ratio (log scale)") +
  theme_report()
ggsave("reports/hba1c_spline.png", p_spline, width = 8, height = 5, dpi = 200, device = ragg::agg_png)

# ---------------------------------------------------------------- results.json
as_list_rows <- function(df) lapply(seq_len(nrow(df)), function(i) as.list(df[i, ]))
results <- list(
  data = list(cycles = "1999-2000 to 2017-2018", mortality_follow_up_end = "2019-12-31"),
  cohort = list(
    flow = as_list_rows(flow),
    n = nrow(cd), deaths = sum(cd$death_all), cvd_deaths = sum(cd$death_cvd),
    person_years = sum(cd$fu_years), median_follow_up_years = median(cd$fu_years),
    weighted_population_millions = sum(cd$wt_mec_20yr) / 1e6,
    n_psu = nlevels(interaction(cd$strata, cd$psu, drop = TRUE)),
    n_strata = length(unique(cd$strata)),
    by_group = lapply(setNames(GROUPS, GROUPS), function(g) list(
      n = sum(cd$glycaemic_status == g), deaths = sum(cd$death_all[cd$glycaemic_status == g]),
      cvd_deaths = sum(cd$death_cvd[cd$glycaemic_status == g]),
      weighted_prevalence_pct = 100 * sum(cd$wt_mec_20yr[cd$glycaemic_status == g]) / sum(cd$wt_mec_20yr),
      crude_death_rate_per_1000py = unname(crude_rate[g])))
  ),
  hazard_ratios = as_list_rows(hrs_all),
  fine_gray = as_list_rows(fg),
  cumulative_incidence_15y = as_list_rows(cif_15),
  proportional_hazards = ph,
  hba1c_spline = list(reference = ref, knots = unname(knots), boundary_knots = unname(bknots),
                      n = nrow(nd_df), deaths = sum(nd_df$death_all),
                      hr_at = lapply(c(`5.0` = 5.0, `6.0` = 6.0, `6.5` = 6.5, `7.0` = 7.0), function(x) {
                        r <- spline_curve[which.min(abs(spline_curve$hba1c - x)), ]
                        list(hba1c = r$hba1c, hr = r$hr, lo = r$lo, hi = r$hi)
                      })),
  software = list(R = R.version.string, survey = as.character(packageVersion("survey")),
                  survival = as.character(packageVersion("survival")),
                  duckdb = as.character(packageVersion("duckdb")))
)
write_json(results, "reports/results.json", auto_unbox = TRUE, pretty = TRUE, digits = 6)

print(table1, n = Inf, width = Inf)
print(hrs_all |> mutate(across(hr:hi, \(x) round(x, 2))), n = Inf, width = Inf)
print(fg); print(cif_15); print(ph)
print(spline_curve[spline_curve$hba1c %in% c(5, 6, 6.5, 7) | abs(spline_curve$hba1c - 6.5) < 1e-9, ])
