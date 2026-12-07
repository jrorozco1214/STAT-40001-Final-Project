-- First ICU stay per patient (MIMIC-IV v3.1) with severity scores and
-- 30/90/365-day mortality outcomes, measured from ICU admission.
-- Age points are removed from SAPS II, OASIS and Charlson.

WITH earliest AS (
  SELECT
    subject_id,
    MIN(icu_intime) AS first_intime
  FROM `physionet-data.mimiciv_3_1_derived.icustay_detail`
  GROUP BY subject_id
),
first_stay AS (
  SELECT
    d.subject_id,
    d.hadm_id,
    d.stay_id,
    d.icu_intime,
    d.los_icu,
    d.admission_age,
    d.gender,
    d.dod
  FROM `physionet-data.mimiciv_3_1_derived.icustay_detail` d
  JOIN earliest e
    ON d.subject_id = e.subject_id
   AND d.icu_intime = e.first_intime
)
SELECT
  fs.subject_id,
  fs.stay_id,
  fs.admission_age,
  icu.first_careunit,

  -- Demographics (categorical; marital status and insurance are per hospital admission)
  fs.gender,
  a.marital_status,
  a.insurance,

  -- Outcomes: death within N days of ICU admission
  CASE WHEN fs.dod IS NOT NULL
        AND DATE_DIFF(fs.dod, DATE(fs.icu_intime), DAY) <= 30
       THEN 1 ELSE 0 END AS mort_30d,
  CASE WHEN fs.dod IS NOT NULL
        AND DATE_DIFF(fs.dod, DATE(fs.icu_intime), DAY) <= 90
       THEN 1 ELSE 0 END AS mort_90d,
  CASE WHEN fs.dod IS NOT NULL
        AND DATE_DIFF(fs.dod, DATE(fs.icu_intime), DAY) <= 365
       THEN 1 ELSE 0 END AS mort_365d,

  -- SAPS II unaltered
  sapsii.sapsii AS sapsii_full,

  -- SAPS II and OASIS with their age points removed
  sapsii.sapsii - sapsii.age_score AS sapsii_no_age,
  oasis.oasis  - oasis.age_score   AS oasis_no_age,

  -- SOFA components (first 24h), each 0-4.
  -- A component is NULL when its inputs weren't measured; following the
  -- SOFA convention (and how the total score is computed), treat it as 0.
  COALESCE(sofa.respiration, 0)    AS sofa_resp,
  COALESCE(sofa.coagulation, 0)    AS sofa_coag,
  COALESCE(sofa.liver, 0)          AS sofa_liver,
  COALESCE(sofa.cardiovascular, 0) AS sofa_cv,
  COALESCE(sofa.cns, 0)            AS sofa_cns,
  COALESCE(sofa.renal, 0)          AS sofa_renal,

  -- Flags for the two components that are often unmeasured
  CASE WHEN sofa.respiration IS NULL THEN 1 ELSE 0 END AS sofa_resp_missing,
  CASE WHEN sofa.liver IS NULL THEN 1 ELSE 0 END AS sofa_liver_missing,

  -- Charlson index with its age points removed (computed per hospital admission)
  ch.charlson_comorbidity_index - ch.age_score AS charlson_no_age

FROM first_stay fs
LEFT JOIN `physionet-data.mimiciv_3_1_derived.sapsii`         sapsii ON fs.stay_id = sapsii.stay_id
LEFT JOIN `physionet-data.mimiciv_3_1_derived.oasis`          oasis  ON fs.stay_id = oasis.stay_id
LEFT JOIN `physionet-data.mimiciv_3_1_derived.first_day_sofa` sofa   ON fs.stay_id = sofa.stay_id
LEFT JOIN `physionet-data.mimiciv_3_1_derived.charlson`       ch     ON fs.hadm_id = ch.hadm_id
LEFT JOIN `physionet-data.mimiciv_3_1_icu.icustays`           icu    ON fs.stay_id = icu.stay_id
LEFT JOIN `physionet-data.mimiciv_3_1_hosp.admissions`        a      ON fs.hadm_id = a.hadm_id
WHERE fs.los_icu >= 1    -- at least 24h, so day-1 scores are complete
  AND sapsii.sapsii IS NOT NULL
  AND oasis.oasis IS NOT NULL
  AND sofa.sofa IS NOT NULL
  AND ch.charlson_comorbidity_index IS NOT NULL
ORDER BY fs.subject_id
