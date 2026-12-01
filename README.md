# Diabetes, Prediabetes and Mortality in US Adults: NHANES 1999–2018 Survival Analysis (SQL + R)

## At a glance

| | |
|---|---|
| **Question** | Are undiagnosed diabetes, diagnosed diabetes and prediabetes (by HbA1c) associated with all-cause and cardiovascular mortality in US adults? |
| **Data** | NHANES 1999–2018 (10 cycles) linked to the National Death Index through 31 Dec 2019: **43,998 adults aged 20–79, 5,140 deaths** (1,471 cardiovascular), 428,000 person-years. |
| **Methods** | Cohort built in **SQL (DuckDB)**; analysis in **R**: survey-weighted Cox models (`survey`, `survival`), weighted Kaplan–Meier, competing risks (Aalen–Johansen, Fine–Gray), restricted HbA1c splines, four sensitivity analyses. |
| **Key result** | Diagnosed diabetes: fully adjusted all-cause HR **1.66 (1.51–1.84)**. Prediabetes: no independent excess risk, HR **1.00 (0.90–1.11)** (95% CIs). |
| **Engineering** | SQL parses the fixed-width death records and applies every eligibility rule; 16 `testthat` tests (SQL logic on fixtures, NCHS sample sizes, README-vs-results sync); `renv` lockfile, Docker. |

![Survey-weighted hazard ratios](reports/hazard_ratios_forest.png)

A reproducible, CPU-only epidemiology pipeline in **SQL and R**. It links ten cycles of the **National Health and Nutrition Examination Survey (NHANES)** to the **NCHS public-use Linked Mortality Files** and asks how glycaemic status at examination relates to death over up to 20 years. The pipeline:

1. downloads 70 NHANES component files and 10 mortality files from CDC/NCHS and pins each with SHA-256;
2. loads them into **DuckDB**, where **SQL** parses the fixed-width mortality records, harmonises the cycles, derives exposure, covariates and outcomes, and applies the eligibility criteria with a recorded participant flow;
3. fits **survey-weighted Cox models** in R using NHANES's complex design (masked variance PSUs nested in strata, pooled 20-year examination weights), with the cohort analysed as a domain so standard errors stay correct;
4. treats non-cardiovascular death as a **competing risk**, models HbA1c as a **continuous spline**, and checks the main result in four **sensitivity analyses**.

Every number and chart below comes from a real end-to-end run on the downloaded data, reproduced in a clean Docker build.

> **Read this first: association, not causation.** NHANES is a cross-sectional survey with one HbA1c measurement per person. Glycaemic status can change after the examination, diabetes treatment is not modelled, and residual confounding is possible. The hazard ratios describe **associations in the US population**, not the effect of lowering HbA1c.

---

## 1. Study design

| Element | Definition |
|---|---|
| **Population** | NHANES 1999–2018 participants aged 20–79, examined in the mobile examination centre (MEC), not pregnant |
| **Exposure** (ADA criteria) | **Diagnosed diabetes**: told by a doctor they have diabetes (DIQ010 = 1), whatever their HbA1c. Otherwise by HbA1c: **undiagnosed diabetes** ≥ 6.5%, **prediabetes** 5.7–6.4%, **normoglycaemia** < 5.7% (reference). "Borderline" answers are classified by HbA1c. |
| **Time zero** | Date of the MEC examination (when HbA1c was drawn) |
| **Outcomes** | All-cause death; cardiovascular death (underlying cause: diseases of heart, I00–I09, I11, I13, I20–I51, or cerebrovascular disease, I60–I69) |
| **Follow-up** | Months from examination to death or 31 Dec 2019 (`PERMTH_EXM`); median 9.3 years, maximum 20.8 |
| **Model 1** | Age, sex, race/ethnicity |
| **Model 2** | Model 1 + education, income-to-poverty ratio, smoking, BMI category, self-reported hypertension, prevalent CVD |
| **Survey design** | `svydesign(ids = ~psu, strata = ~strata, weights = ~wt_mec_20yr, nest = TRUE)` on all 96,766 examined participants; the cohort is a `subset()` domain |

**Weights.** Following NCHS guidance for pooling 1999–2018, the 4-year MEC weight is used for 1999–2002 (× 2/10) and the 2-year MEC weight for later cycles (× 1/10). Across all examined participants the pooled weights sum to 298.9 million, matching the average US civilian non-institutionalised population over the period (a test checks this).

### Participant flow (from [`reports/cohort_flow.csv`](reports/cohort_flow.csv), generated in SQL)

| Step | Criterion | Remaining | Excluded |
|---|---|---:|---:|
| 0 | NHANES 1999–2018 participants | 101,316 | |
| 1 | Examined in the MEC | 96,766 | 4,550 |
| 2 | Aged 20–79 years | 48,699 | 48,067 |
| 3 | Not pregnant | 47,230 | 1,469 |
| 4 | HbA1c measured and diabetes question answered | 45,149 | 2,081 |
| 5 | Eligible for mortality linkage | 45,060 | 89 |
| 6 | Complete covariates | **43,998** | 1,062 |

Ages 80+ are excluded because NHANES top-codes age (at 85 in 1999–2006 and 80 afterwards), so exact age, the strongest confounder, is unknown for them.

---

## 2. The SQL layer

R reads only the SAS transport (`.xpt`) files; everything else is SQL in [`sql/`](sql/), run in order against DuckDB:

| File | What it does |
|---|---|
| [`01_mortality.sql`](sql/01_mortality.sql) | Reads all ten fixed-width `.dat` files with one `read_csv` glob, strips Windows line endings, and slices each field by column position (`substr`) following the NCHS layout. `'.'` and blanks become `NULL`. |
| [`02_participants.sql`](sql/02_participants.sql) | Joins demographics, HbA1c, questionnaires, body measures and mortality on `SEQN`; maps NHANES codes to labelled categories (refused / don't know → `NULL`); derives the pooled weight, the ADA exposure, CVD death and the competing-risks status. |
| [`03_cohort.sql`](sql/03_cohort.sql) | Encodes each eligibility rule as a boolean column, counts the flow with `count(*) FILTER (WHERE …)`, and flags the analytic cohort while keeping every examined participant for the survey design. |

For example, the exposure definition:

```sql
CASE
    WHEN q.DIQ010 = 1                    THEN 'Diagnosed diabetes'
    WHEN q.DIQ010 NOT IN (2, 3) OR q.DIQ010 IS NULL OR g.LBXGH IS NULL THEN NULL
    WHEN g.LBXGH >= 6.5                  THEN 'Undiagnosed diabetes'
    WHEN g.LBXGH >= 5.7                  THEN 'Prediabetes'
    ELSE 'Normoglycaemia'
END AS glycaemic_status
```

The SQL is unit-tested on hand-built fixtures (cut-point boundaries at 5.7 and 6.5, the 1999–2002 weight rule, fixed-width parsing of a real NCHS record, every exclusion), so the logic is checked independently of the real data.

---

## 3. Results (real run; source: [`reports/results.json`](reports/results.json))

### Baseline characteristics (survey-weighted; [`reports/table1.csv`](reports/table1.csv))

| | Normoglycaemia | Prediabetes | Undiagnosed diabetes | Diagnosed diabetes |
|---|---:|---:|---:|---:|
| Participants (unweighted) | 27,975 | 9,323 | 1,269 | 5,431 |
| Weighted prevalence | 71.7% | 17.6% | 1.9% | 8.8% |
| Mean age, years | 42.2 | 53.8 | 54.8 | 58.0 |
| Mean HbA1c | 5.2% | 5.9% | 7.7% | 7.4% |
| BMI ≥ 30 | 28.9% | 48.4% | 70.4% | 61.9% |
| Self-reported hypertension | 21.3% | 41.1% | 50.0% | 67.1% |
| Prevalent CVD | 4.4% | 10.6% | 13.2% | 25.8% |
| Deaths (CVD deaths) | 2,345 (607) | 1,184 (343) | 225 (68) | 1,386 (453) |
| Crude death rate per 1,000 person-years | 6.1 | 12.8 | 18.0 | 28.2 |

Of the 10.7% of adults with diabetes (diagnosed or undiagnosed), about 1 in 6 (1.9 percentage points) had not been diagnosed.

### Hazard ratios vs normoglycaemia (survey-weighted Cox)

| Outcome | Group | Model 1 | Model 2 (fully adjusted) |
|---|---|---|---|
| All-cause | Prediabetes | 1.10 (0.99–1.21) | 1.00 (0.90–1.11) |
| All-cause | Undiagnosed diabetes | 1.42 (1.18–1.72) | 1.21 (0.99–1.48) |
| All-cause | Diagnosed diabetes | 2.07 (1.88–2.27) | 1.66 (1.51–1.84) |
| CVD (cause-specific) | Prediabetes | 1.15 (0.96–1.39) | 1.00 (0.82–1.22) |
| CVD (cause-specific) | Undiagnosed diabetes | 1.58 (1.08–2.31) | 1.18 (0.80–1.74) |
| CVD (cause-specific) | Diagnosed diabetes | 2.66 (2.24–3.16) | 1.86 (1.57–2.20) |
| CVD (Fine–Gray subdistribution) | Diagnosed diabetes | | 1.64 (1.37–1.96) |

### Competing risks

![Cumulative incidence of CVD death](reports/cvd_cumulative_incidence.png)

At 15 years the weighted cumulative incidence of CVD death was **2.2%** with normoglycaemia, **5.6%** with prediabetes, **7.5%** with undiagnosed diabetes and **13.7%** with diagnosed diabetes. These curves are unadjusted, so they include the age differences in Table 1. The Fine–Gray model, which adjusts for Model 2 covariates and accounts for non-CVD death, gives a subdistribution HR of 1.64 for diagnosed diabetes. It is smaller than the cause-specific HR of 1.86 because people with diabetes are also more likely to die of other causes first, which removes them from the risk of CVD death.

### Survival

![Weighted Kaplan-Meier survival](reports/km_survival.png)

### HbA1c as a continuous exposure

![HbA1c spline](reports/hba1c_spline.png)

Among the 38,567 adults without diagnosed diabetes, the fully adjusted curve is flat across the prediabetes range (HR 0.98 at 6.0%) and rises above 6.5%, reaching **1.20 (1.00–1.43) at 7.0%**. It also rises at the low end (1.10 at 5.0%), the J-shape seen in other cohorts, usually attributed to frailty, anaemia or liver disease lowering HbA1c.

### Sensitivity analyses (all-cause, Model 2 covariates)

| Analysis | Prediabetes | Undiagnosed diabetes | Diagnosed diabetes |
|---|---|---|---|
| Main analysis | 1.00 (0.90–1.11) | 1.21 (0.99–1.48) | 1.66 (1.51–1.84) |
| Exclude deaths in the first 2 years (reverse causation) | 1.01 (0.91–1.12) | 1.19 (0.96–1.47) | 1.66 (1.49–1.83) |
| Exclude prevalent CVD | 1.00 (0.89–1.13) | 1.17 (0.93–1.47) | 1.61 (1.43–1.81) |
| Complete case (income known) | 0.98 (0.87–1.10) | 1.22 (1.00–1.48) | 1.67 (1.51–1.84) |
| Age as the time scale | 0.97 (0.87–1.08) | 1.20 (0.98–1.47) | 1.63 (1.47–1.80) |

### Interpretation

* **Diagnosed diabetes** is associated with about 60–70% higher all-cause mortality and 86% higher cause-specific CVD mortality after adjustment, stable across every sensitivity analysis.
* **Prediabetes** carries no independent excess mortality: the crude excess (12.8 vs 6.1 deaths per 1,000 person-years) is explained by age, obesity, hypertension and other risk factors.
* **Undiagnosed diabetes** sits between the two (HR about 1.2), with intervals that touch 1. Only 225 deaths occur in this group, so the estimate is imprecise.
* **Proportional hazards.** The Schoenfeld test for glycaemic status is not significant (p = 0.18). The global test is (p < 0.001), driven by covariates such as age in a sample this large; the age-as-time-scale model, which does not assume proportional hazards for age, gives the same answer.

---

## 4. Repository layout

```
.
├── Dockerfile                    # download → SQL cohort → analysis → tests (CPU only)
├── renv.lock                     # R 4.6.2 and package versions (Posit Package Manager snapshot 2026-11-15)
├── README.md
├── R/
│   ├── download_data.R           # 80 CDC/NCHS files, SHA-256 manifest, --accept-new-version
│   ├── build_database.R          # .xpt → DuckDB raw tables, then runs sql/01-03
│   ├── sql_helpers.R             # SQL file runner, column lists
│   └── analysis.R                # survey design, Table 1, Cox, competing risks, splines, figures
├── sql/
│   ├── 01_mortality.sql          # fixed-width Linked Mortality File parsing
│   ├── 02_participants.sql       # joins, recodes, exposure, outcomes, pooled weights
│   └── 03_cohort.sql             # eligibility, participant flow, analytic flag
├── tests/
│   ├── run_tests.R
│   └── testthat/                 # 16 tests: SQL fixtures, data integrity, results, README sync
├── reports/                      # tracked outputs of the real run
│   ├── results.json, table1.csv, hazard_ratios.csv, cohort_flow.csv, data_manifest.json
│   └── hazard_ratios_forest.png, km_survival.png, cvd_cumulative_incidence.png, hba1c_spline.png
└── data/                         # git-ignored; recreated by the scripts (raw/ and nhanes.duckdb)
```

## 5. Running it

### Locally (R 4.6, CPU)

Install the pinned packages:

```bash
Rscript -e 'install.packages("renv"); renv::restore(prompt = FALSE)'
```

Then run the four steps from the repository root:

```bash
Rscript R/download_data.R
```

```bash
Rscript R/build_database.R
```

```bash
Rscript R/analysis.R
```

```bash
Rscript tests/run_tests.R
```

The download is about 210 MB; the database build takes under 10 seconds and the analysis about 30 seconds on 4 cores. If CDC re-releases a file, `download_data.R` stops and names it. To accept the new version, run:

```bash
Rscript R/download_data.R --accept-new-version
```

### Docker

```bash
docker build -t nhanes-diabetes-mortality-survival .
```

```bash
docker run --rm -v "$PWD/reports:/app/reports" nhanes-diabetes-mortality-survival
```

If Docker Hub rate-limits the base image, build from a mirror:

```bash
docker build --build-arg BASE_IMAGE=mirror.gcr.io/rocker/r-ver:4.6.2 -t nhanes-diabetes-mortality-survival .
```

## 6. Tests

`Rscript tests/run_tests.R` runs 16 `testthat` tests:

* **SQL logic on fixtures (6):** fixed-width parsing of hand-built and real-format NCHS records; ADA cut-points at exactly 5.7% and 6.5%; self-report overriding HbA1c; the 1999–2002 weight rule; CVD vs other death coding; NHANES missing-value codes; every exclusion and a monotone participant flow.
* **Real data (5):** all 80 files match the SHA-256 manifest; participant counts per cycle equal the NCHS published sample sizes (9,965 … 9,254); every mortality record belongs to the right cycle; no duplicate participants; follow-up within the possible window; pooled weights reproduce the US population.
* **Results (5):** results agree with the database; every hazard ratio has a valid interval; cumulative incidences are probabilities; diagnosed diabetes shows excess mortality in all 8 specifications; **the headline numbers in this README match `results.json`**, so the README cannot silently go stale.

## 7. Limitations

* **Single measurement.** HbA1c and diabetes status are measured once; people with prediabetes may progress, and treatment after the examination is not captured.
* **Self-reported covariates.** Hypertension, prevalent CVD and diagnosed diabetes are self-reported.
* **Possible over-adjustment.** BMI and hypertension may lie partly on the pathway from dysglycaemia to death, so Model 2 may understate the total association; Model 1 is shown alongside.
* **Competing-risks uncertainty.** The Aalen–Johansen curves are survey-weighted point estimates, and the Fine–Gray model uses PSU-clustered robust standard errors rather than full design-based variance.
* **Public-use linkage.** The public-use mortality files are slightly perturbed by NCHS for confidentiality (cause of death and follow-up time for a small number of records), which NCHS reports has little effect on survival estimates.
* **Long-term tails.** Only the 1999–2004 cycles contribute beyond 15 years, so the survival and incidence curves are drawn to 15 years.

## 8. Data pitfalls and fixes

* **Glycohaemoglobin file names change.** The HbA1c file is `LAB10` in 1999–2000, `L10_B` / `L10_C` in 2001–2004 and `GHB_D` … `GHB_J` afterwards; the downloader maps each cycle explicitly.
* **Pooled weights.** 1999–2000 and 2001–2002 must use the 4-year MEC weight (NCHS guidance), not the 2-year one. A fixture test locks in the rule.
* **Windows line endings in the mortality files.** The `.dat` files end each line with `\r\n`; the SQL strips `\r` before slicing fixed-width columns.
* **Empty factor level in a sensitivity model (bug fixed).** Restricting to participants with known income left the "Missing" income level empty, which made the survey Cox model singular. The level is now dropped for that model.
* **Unstable curve tails (fixed).** The first draft drew curves to 20 years, where fewer than 80 people with undiagnosed diabetes remained at risk and single deaths produced large jumps; the curves now stop at 15 years and show the numbers at risk.

## Data, references & licences

* **NHANES** 1999–2018, CDC National Center for Health Statistics: <https://wwwn.cdc.gov/nchs/nhanes/>. Public domain.
* **NCHS Public-use Linked Mortality Files**, follow-up through 31 Dec 2019: <https://www.cdc.gov/nchs/linked-data/mortality-files/> (files: <https://ftp.cdc.gov/pub/Health_Statistics/NCHS/datalinkage/linked_mortality/>). Public domain.
* American Diabetes Association. 2. Diagnosis and classification of diabetes: *Standards of Care in Diabetes*. Diabetes Care.
* Lumley T. *Complex Surveys: A Guide to Analysis Using R*. Wiley, 2010 (the `survey` package).
* Fine JP, Gray RJ. A proportional hazards model for the subdistribution of a competing risk. *JASA* 1999;94:496–509.

The raw data are not redistributed here; `R/download_data.R` fetches them from CDC/NCHS.

## License

Code in this repository is released under the [MIT License](LICENSE).
