-- Apply the eligibility criteria in order and record the participant flow.
-- The analytic cohort is kept as a flag on `participants` (in_cohort) rather than a separate
-- table, so that the survey design in R can be built on every examined participant and the
-- cohort analysed as a domain (subpopulation), which keeps the variance estimates correct.

CREATE OR REPLACE TABLE eligibility AS
SELECT
    seqn,
    TRUE                                                          AS s0_all,
    ridstatr = 2                                                  AS s1_examined,
    age BETWEEN 20 AND 79                                         AS s2_age,
    NOT coalesce(pregnant, FALSE)                                 AS s3_not_pregnant,
    glycaemic_status IS NOT NULL                                  AS s4_exposure,
    eligstat = 1 AND fu_months IS NOT NULL AND mortstat IS NOT NULL AS s5_linked,
    education IS NOT NULL AND smoking IS NOT NULL AND bmi IS NOT NULL
        AND hypertension IS NOT NULL AND prevalent_cvd IS NOT NULL
        AND sex IS NOT NULL AND race_ethnicity IS NOT NULL         AS s6_covariates
FROM participants;

CREATE OR REPLACE TABLE cohort_flow AS
WITH steps AS (
    SELECT
        count(*)                                                                    AS n0,
        count(*) FILTER (WHERE s1_examined)                                         AS n1,
        count(*) FILTER (WHERE s1_examined AND s2_age)                              AS n2,
        count(*) FILTER (WHERE s1_examined AND s2_age AND s3_not_pregnant)          AS n3,
        count(*) FILTER (WHERE s1_examined AND s2_age AND s3_not_pregnant AND s4_exposure) AS n4,
        count(*) FILTER (WHERE s1_examined AND s2_age AND s3_not_pregnant AND s4_exposure
                               AND s5_linked)                                       AS n5,
        count(*) FILTER (WHERE s1_examined AND s2_age AND s3_not_pregnant AND s4_exposure
                               AND s5_linked AND s6_covariates)                     AS n6
    FROM eligibility
)
SELECT * FROM (
    SELECT 0 AS step, 'NHANES 1999-2018 participants' AS criterion, n0 AS n_remaining FROM steps
    UNION ALL SELECT 1, 'Examined in the mobile examination centre', n1 FROM steps
    UNION ALL SELECT 2, 'Aged 20-79 years', n2 FROM steps
    UNION ALL SELECT 3, 'Not pregnant', n3 FROM steps
    UNION ALL SELECT 4, 'HbA1c measured and diabetes question answered', n4 FROM steps
    UNION ALL SELECT 5, 'Eligible for mortality linkage', n5 FROM steps
    UNION ALL SELECT 6, 'Complete covariates', n6 FROM steps
)
ORDER BY step;

CREATE OR REPLACE TABLE analytic AS
SELECT
    p.*,
    (e.s1_examined AND e.s2_age AND e.s3_not_pregnant AND e.s4_exposure
     AND e.s5_linked AND e.s6_covariates)                         AS in_cohort
FROM participants p
JOIN eligibility e USING (seqn)
-- Only examined participants carry a positive MEC weight; they form the survey design.
WHERE p.ridstatr = 2 AND p.wt_mec_20yr > 0;
