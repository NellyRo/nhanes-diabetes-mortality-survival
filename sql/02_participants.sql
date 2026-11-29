-- One row per NHANES 1999-2018 participant: survey design, exposure, covariates and outcomes.
-- Inputs: raw_demo, raw_ghb, raw_diq, raw_bmx, raw_smq, raw_mcq, raw_bpq (stacked across the
-- 10 cycles by R/build_database.R) and mortality (sql/01_mortality.sql).
-- NHANES response codes 7/77 (refused) and 9/99 (don't know) are treated as missing.

CREATE OR REPLACE TABLE participants AS
SELECT
    d.SEQN::INTEGER                                   AS seqn,
    d.SDDSRVYR::INTEGER                               AS cycle,
    d.RIDSTATR::INTEGER                               AS ridstatr,
    d.RIDAGEYR                                        AS age,
    CASE d.RIAGENDR WHEN 1 THEN 'Male' WHEN 2 THEN 'Female' END AS sex,
    CASE d.RIDRETH1
        WHEN 1 THEN 'Mexican American'
        WHEN 2 THEN 'Other Hispanic'
        WHEN 3 THEN 'Non-Hispanic White'
        WHEN 4 THEN 'Non-Hispanic Black'
        WHEN 5 THEN 'Other / multiracial'
    END                                               AS race_ethnicity,
    CASE
        WHEN d.DMDEDUC2 IN (1, 2) THEN 'Less than high school'
        WHEN d.DMDEDUC2 = 3       THEN 'High school / GED'
        WHEN d.DMDEDUC2 IN (4, 5) THEN 'Some college or above'
    END                                               AS education,
    -- Income-to-poverty ratio is missing for ~9% of adults; kept as its own category.
    CASE
        WHEN d.INDFMPIR IS NULL THEN 'Missing'
        WHEN d.INDFMPIR < 1.3   THEN '<1.3'
        WHEN d.INDFMPIR < 3.5   THEN '1.3-3.49'
        ELSE '>=3.5'
    END                                               AS income_pir,
    (d.RIDEXPRG = 1)                                  AS pregnant,

    -- Pooled 20-year MEC weight (NCHS analytic guidelines): 1999-2002 use the 4-year weight.
    CASE WHEN d.SDDSRVYR IN (1, 2) THEN d.WTMEC4YR * 2.0 / 10.0
         ELSE d.WTMEC2YR / 10.0 END                   AS wt_mec_20yr,
    d.SDMVPSU::INTEGER                                AS psu,
    d.SDMVSTRA::INTEGER                               AS strata,

    g.LBXGH                                           AS hba1c,
    q.DIQ010::INTEGER                                 AS diq010,
    -- ADA categories. A self-reported physician diagnosis takes priority over HbA1c;
    -- "borderline" (DIQ010 = 3) is classified by HbA1c.
    CASE
        WHEN q.DIQ010 = 1                    THEN 'Diagnosed diabetes'
        WHEN q.DIQ010 NOT IN (2, 3) OR q.DIQ010 IS NULL OR g.LBXGH IS NULL THEN NULL
        WHEN g.LBXGH >= 6.5                  THEN 'Undiagnosed diabetes'
        WHEN g.LBXGH >= 5.7                  THEN 'Prediabetes'
        ELSE 'Normoglycaemia'
    END                                               AS glycaemic_status,

    b.BMXBMI                                          AS bmi,
    CASE
        WHEN b.BMXBMI IS NULL THEN NULL
        WHEN b.BMXBMI < 25    THEN '<25'
        WHEN b.BMXBMI < 30    THEN '25-29.9'
        ELSE '>=30'
    END                                               AS bmi_cat,
    CASE
        WHEN s.SMQ020 = 2                           THEN 'Never'
        WHEN s.SMQ020 = 1 AND s.SMQ040 IN (1, 2)    THEN 'Current'
        WHEN s.SMQ020 = 1 AND s.SMQ040 = 3          THEN 'Former'
    END                                               AS smoking,
    CASE p.BPQ020 WHEN 1 THEN 1 WHEN 2 THEN 0 END     AS hypertension,
    -- Prevalent CVD: heart failure, coronary heart disease, angina, heart attack or stroke.
    CASE
        WHEN 1 IN (c.MCQ160B, c.MCQ160C, c.MCQ160D, c.MCQ160E, c.MCQ160F) THEN 1
        WHEN c.MCQ160B = 2 AND c.MCQ160C = 2 AND c.MCQ160D = 2
             AND c.MCQ160E = 2 AND c.MCQ160F = 2                         THEN 0
    END                                               AS prevalent_cvd,

    m.eligstat,
    m.mortstat,
    m.ucod_leading,
    m.permth_exm                                      AS fu_months,
    (m.mortstat = 1)::INTEGER                         AS death_all,
    -- CVD death: diseases of heart (UCOD 1) or cerebrovascular disease (UCOD 5).
    (m.mortstat = 1 AND m.ucod_leading IN (1, 5))::INTEGER AS death_cvd,
    -- Competing-risks status: 0 = alive at 2019-12-31, 1 = CVD death, 2 = other death.
    CASE
        WHEN m.mortstat = 0 THEN 0
        WHEN m.mortstat = 1 AND m.ucod_leading IN (1, 5) THEN 1
        WHEN m.mortstat = 1 THEN 2
    END                                               AS cr_status
FROM raw_demo d
LEFT JOIN raw_ghb g ON g.SEQN = d.SEQN
LEFT JOIN raw_diq q ON q.SEQN = d.SEQN
LEFT JOIN raw_bmx b ON b.SEQN = d.SEQN
LEFT JOIN raw_smq s ON s.SEQN = d.SEQN
LEFT JOIN raw_mcq c ON c.SEQN = d.SEQN
LEFT JOIN raw_bpq p ON p.SEQN = d.SEQN
LEFT JOIN mortality m ON m.seqn = d.SEQN;
