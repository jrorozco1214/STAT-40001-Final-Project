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
    d.dod
  FROM `physionet-data.mimiciv_3_1_derived.icustay_detail` d
  JOIN earliest e
    ON d.subject_id = e.subject_id
   AND d.icu_intime = e.first_intime
)
SELECT
  fs.subject_id,
  fs.stay_id,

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

  -- SAPS II and OASIS with their age points removed
  sapsii.sapsii - sapsii.age_score AS sapsii_no_age,
  oasis.oasis  - oasis.age_score   AS oasis_no_age,

  -- SOFA components (first 24h), each 0-4
  sofa.respiration    AS sofa_resp,
  sofa.coagulation    AS sofa_coag,
  sofa.liver          AS sofa_liver,
  sofa.cardiovascular AS sofa_cv,
  sofa.cns            AS sofa_cns,
  sofa.renal          AS sofa_renal,

  -- Charlson index with its age points removed (computed per hospital admission)
  ch.charlson_comorbidity_index - ch.age_score AS charlson_no_age

FROM first_stay fs
LEFT JOIN `physionet-data.mimiciv_3_1_derived.sapsii`         sapsii ON fs.stay_id = sapsii.stay_id
LEFT JOIN `physionet-data.mimiciv_3_1_derived.oasis`          oasis  ON fs.stay_id = oasis.stay_id
LEFT JOIN `physionet-data.mimiciv_3_1_derived.first_day_sofa` sofa   ON fs.stay_id = sofa.stay_id
LEFT JOIN `physionet-data.mimiciv_3_1_derived.charlson`       ch     ON fs.hadm_id = ch.hadm_id
WHERE fs.los_icu >= 1    -- at least 24h, so day-1 scores are complete
  AND sapsii.sapsii IS NOT NULL
  AND oasis.oasis IS NOT NULL
  AND sofa.sofa IS NOT NULL
  AND ch.charlson_comorbidity_index IS NOT NULL
ORDER BY fs.subject_id
