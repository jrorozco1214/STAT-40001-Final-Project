-- All ICU stays of at least 24h whose patients survived the ICU
-- (MIMIC-IV v3.1), with day-1 severity scores, for modelling ICU length
-- of stay (LOS).
-- subject_id is for grouping the train/test split only; don't use it as a feature.
-- Unlike first-icu-stays.sql, patients can appear more than once:
-- split train/test by subject_id, not by row.
-- Age points are removed from SAPS II, OASIS and Charlson.

WITH prior AS (
  -- Number of earlier ICU stays for the same patient (0 = first ever)
  SELECT
    d.stay_id,
    COUNT(p.stay_id) AS n_prior_icu_stays
  FROM `physionet-data.mimiciv_3_1_derived.icustay_detail` d
  LEFT JOIN `physionet-data.mimiciv_3_1_derived.icustay_detail` p
    ON p.subject_id = d.subject_id
   AND p.icu_intime < d.icu_intime
  GROUP BY d.stay_id
)
SELECT
  d.subject_id,
  d.stay_id,

  -- Outcomes: ICU length of stay in fractional days, and a prolonged-stay flag
  d.los_icu,
  CASE WHEN d.los_icu > 7 THEN 1 ELSE 0 END AS los_gt_7d,

  -- Readmission information
  pr.n_prior_icu_stays,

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

  -- Charlson index with its age points removed (per hospital admission)
  ch.charlson_comorbidity_index - ch.age_score AS charlson_no_age

FROM `physionet-data.mimiciv_3_1_derived.icustay_detail` d
JOIN prior pr ON d.stay_id = pr.stay_id
LEFT JOIN `physionet-data.mimiciv_3_1_hosp.admissions` a ON d.hadm_id = a.hadm_id
LEFT JOIN `physionet-data.mimiciv_3_1_derived.sapsii` sapsii ON d.stay_id = sapsii.stay_id
LEFT JOIN `physionet-data.mimiciv_3_1_derived.oasis` oasis ON d.stay_id = oasis.stay_id
LEFT JOIN `physionet-data.mimiciv_3_1_derived.first_day_sofa` sofa ON d.stay_id = sofa.stay_id
LEFT JOIN `physionet-data.mimiciv_3_1_derived.charlson` ch ON d.hadm_id = ch.hadm_id
WHERE d.los_icu >= 1    -- at least 24h, so day-1 scores are complete
  -- ICU survivors only: exclude patients who died before leaving the ICU
  AND (a.deathtime IS NULL OR a.deathtime > d.icu_outtime)
  AND sapsii.sapsii IS NOT NULL
  AND oasis.oasis IS NOT NULL
  AND sofa.sofa IS NOT NULL
  AND ch.charlson_comorbidity_index IS NOT NULL
ORDER BY d.subject_id, d.icu_intime