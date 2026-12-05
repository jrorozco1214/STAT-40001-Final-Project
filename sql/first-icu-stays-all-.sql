-- ============================================================
-- FIRST ICU STAY PER PATIENT
-- MIMIC-IV v3.1
--
-- Includes:
--   Patient demographics
--   ICU admission information (known at admission only)
--   30 / 90 / 365-day mortality
--   ICU care-unit indicators
--   Alarm indicators
--   GCS scores (worst in first 24h, no NAs)
--   SAPS II and OASIS (total and without age points)
--   SOFA components (first 24h)
--
-- One row per patient (first ICU stay).
-- ============================================================

WITH

-- ------------------------------------------------------------
-- 1. Find first ICU stay for each patient
-- ------------------------------------------------------------

first_stay AS (
    SELECT *
    FROM (
        SELECT
            subject_id,
            hadm_id,
            stay_id,
            first_careunit,
            last_careunit,
            intime,
            outtime,
            los,
            ROW_NUMBER() OVER (
                PARTITION BY subject_id
                ORDER BY intime, stay_id
            ) AS rn
        FROM `physionet-data.mimiciv_3_1_icu.icustays`
    )
    WHERE rn = 1
),

-- ------------------------------------------------------------
-- 2. Patient demographics
-- ------------------------------------------------------------

demographics AS (
    SELECT
        subject_id,
        gender,
        anchor_age,
        dod
    FROM `physionet-data.mimiciv_3_1_hosp.patients`
),

-- ------------------------------------------------------------
-- 3. Mortality outcomes
-- ------------------------------------------------------------

mortality AS (
    SELECT
        fs.subject_id,
        fs.stay_id,
        fs.hadm_id,

        COALESCE(
            DATE_DIFF(
                DATE(d.dod),
                DATE(fs.intime),
                DAY
            ),
            366
        ) AS days_survived,

        CASE
            WHEN d.dod IS NOT NULL
             AND DATE_DIFF(DATE(d.dod), DATE(fs.intime), DAY)
                 BETWEEN 0 AND 30
            THEN 1 ELSE 0
        END AS Died30,

        CASE
            WHEN d.dod IS NOT NULL
             AND DATE_DIFF(DATE(d.dod), DATE(fs.intime), DAY)
                 BETWEEN 0 AND 90
            THEN 1 ELSE 0
        END AS Died90,

        CASE
            WHEN d.dod IS NOT NULL
             AND DATE_DIFF(DATE(d.dod), DATE(fs.intime), DAY)
                 BETWEEN 0 AND 365
            THEN 1 ELSE 0
        END AS Died365

    FROM first_stay fs
    JOIN demographics d
        ON fs.subject_id = d.subject_id
),

-- ------------------------------------------------------------
-- 4. ICU care-unit indicators
-- ------------------------------------------------------------

icu_features AS (
    SELECT
        stay_id,

        MAX(IF(first_careunit =
            'Cardiac Vascular Intensive Care Unit (CVICU)',1,0))
            AS cu_Cardiac_Vascular_Intensive_Care_Unit_CVICU,

        MAX(IF(first_careunit =
            'Coronary Care Unit (CCU)',1,0))
            AS cu_Coronary_Care_Unit_CCU,

        MAX(IF(first_careunit =
            'Medical Intensive Care Unit (MICU)',1,0))
            AS cu_Medical_Intensive_Care_Unit_MICU,

        MAX(IF(first_careunit =
            'Medical/Surgical Intensive Care Unit (MICU/SICU)',1,0))
            AS cu_Medical_Surgical_Intensive_Care_Unit_MICU_SICU,

        MAX(IF(first_careunit =
            'Surgical Intensive Care Unit (SICU)',1,0))
            AS cu_Surgical_Intensive_Care_Unit_SICU,

        MAX(IF(first_careunit =
            'Trauma SICU (TSICU)',1,0))
            AS cu_Trauma_SICU_TSICU,

        MAX(IF(first_careunit =
            'Neuro Surgical Intensive Care Unit (Neuro SICU)',1,0))
            AS cu_Neuro_Surgical_Intensive_Care_Unit_Neuro_SICU,

        MAX(IF(first_careunit =
            'Med-Surg',1,0))
            AS cu_Med_Surg,

        MAX(IF(first_careunit =
            'Neuro Intermediate',1,0))
            AS cu_Neuro_Intermediate,

        MAX(IF(first_careunit =
            'Neuro Stepdown',1,0))
            AS cu_Neuro_Stepdown,

        MAX(IF(first_careunit =
            'Medicine',1,0))
            AS cu_Medicine,

        MAX(IF(first_careunit =
            'Medicine/Cardiology Intermediate',1,0))
            AS cu_Medicine_Cardiology_Intermediate,

        MAX(IF(first_careunit =
            'Neurology',1,0))
            AS cu_Neurology,

        MAX(IF(first_careunit =
            'PACU',1,0))
            AS cu_PACU,

        MAX(IF(first_careunit =
            'Surgery/Trauma',1,0))
            AS cu_Surgery_Trauma,

        MAX(IF(first_careunit =
            'Surgery/Vascular Intermediate',1,0))
            AS cu_Surgery_Vascular_Intermediate

    FROM first_stay
    GROUP BY stay_id
),

-- ------------------------------------------------------------
-- 5. Alarm feature extraction
-- ------------------------------------------------------------

alarm_items AS (
    SELECT
        itemid,
        label
    FROM `physionet-data.mimiciv_3_1_icu.d_items`
    WHERE REGEXP_CONTAINS(
        LOWER(label),
        r'alarm'
    )
),

alarm_features AS (
    SELECT
        ce.stay_id,

        MAX(IF(LOWER(di.label) = 'heart rate alarm - high',1,0))
            AS `Heart rate Alarm - High`,

        MAX(IF(LOWER(di.label) = 'heart rate alarm - low',1,0))
            AS `Heart Rate Alarm - Low`,

        MAX(IF(LOWER(di.label) = 'arterial blood pressure alarm - low',1,0))
            AS `Arterial Blood Pressure Alarm - Low`,

        MAX(IF(LOWER(di.label) = 'arterial blood pressure alarm - high',1,0))
            AS `Arterial Blood Pressure Alarm - High`,

        MAX(IF(LOWER(di.label) = 'pulmonary artery pressure alarm - high',1,0))
            AS `Pulmonary Artery Pressure Alarm - High`,

        MAX(IF(LOWER(di.label) = 'pulmonary artery pressure alarm - low',1,0))
            AS `Pulmonary Artery Pressure Alarm - Low`,

        MAX(IF(LOWER(di.label) = 'central venous pressure alarm - high',1,0))
            AS `Central Venous Pressure Alarm - High`,

        MAX(IF(LOWER(di.label) = 'central venous pressure alarm - low',1,0))
            AS `Central Venous Pressure  Alarm - Low`,

        MAX(IF(LOWER(di.label) = 'minute volume alarm - low',1,0))
            AS `Minute Volume Alarm - Low`,

        MAX(IF(LOWER(di.label) = 'minute volume alarm - high',1,0))
            AS `Minute Volume Alarm - High`,

        MAX(IF(LOWER(di.label) = 'non-invasive blood pressure alarm - high',1,0))
            AS `Non-Invasive Blood Pressure Alarm - High`,

        MAX(IF(LOWER(di.label) = 'non-invasive blood pressure alarm - low',1,0))
            AS `Non-Invasive Blood Pressure Alarm - Low`,

        MAX(IF(LOWER(di.label) = 'intra cranial pressure alarm - high',1,0))
            AS `Intra Cranial Pressure Alarm - High`,

        MAX(IF(LOWER(di.label) = 'intra cranial pressure alarm - low',1,0))
            AS `Intra Cranial Pressure Alarm - Low`,

        MAX(IF(LOWER(di.label) = 'o2 saturation pulseoxymetry alarm - high',1,0))
            AS `O2 Saturation Pulseoxymetry Alarm - High`,

        MAX(IF(LOWER(di.label) = 'o2 saturation pulseoxymetry alarm - low',1,0))
            AS `O2 Saturation Pulseoxymetry Alarm - Low`,

        MAX(IF(LOWER(di.label) = 'resp alarm - high',1,0))
            AS `Resp Alarm - High`,

        MAX(IF(LOWER(di.label) = 'resp alarm - low',1,0))
            AS `Resp Alarm - Low`,

        COUNT(DISTINCT ce.itemid) AS `Alarms On`

    FROM `physionet-data.mimiciv_3_1_icu.chartevents` ce

    JOIN alarm_items di
        ON ce.itemid = di.itemid

    JOIN first_stay fs
        ON ce.stay_id = fs.stay_id

    WHERE ce.charttime >= fs.intime
      AND ce.charttime < fs.outtime

    GROUP BY ce.stay_id
),

-- ------------------------------------------------------------
-- 6. GCS feature extraction
-- MIMIC-IV is MetaVision only (CareVue IDs are not present).
--   220739 = Eye Opening
--   223900 = Verbal Response
--   223901 = Motor Response
--
-- Step 6a: score every charted GCS row.
--   Uses valuenum when present, otherwise parses the text value.
--   Intubated ("No Response-ETT") verbal = 1.
-- ------------------------------------------------------------

gcs_scored AS (
    SELECT
        ce.stay_id,
        ce.charttime,
        ce.itemid,
        ce.value,

        CASE
            -- Eye opening
            WHEN ce.itemid = 220739 THEN
                COALESCE(
                    ce.valuenum,
                    CASE
                        WHEN LOWER(ce.value) LIKE '%spontan%' THEN 4
                        WHEN LOWER(ce.value) LIKE '%speech%'  THEN 3
                        WHEN LOWER(ce.value) LIKE '%pain%'    THEN 2
                        WHEN LOWER(ce.value) LIKE '%none%'    THEN 1
                    END
                )

            -- Verbal response
            WHEN ce.itemid = 223900 THEN
                CASE
                    WHEN ce.value = 'No Response-ETT' THEN 1
                    ELSE COALESCE(
                        ce.valuenum,
                        CASE
                            WHEN LOWER(ce.value) LIKE '%oriented%'        THEN 5
                            WHEN LOWER(ce.value) LIKE '%confused%'        THEN 4
                            WHEN LOWER(ce.value) LIKE '%inappropriate%'   THEN 3
                            WHEN LOWER(ce.value) LIKE '%incomprehensible%' THEN 2
                            WHEN LOWER(ce.value) LIKE '%no response%'     THEN 1
                        END
                    )
                END

            -- Motor response
            WHEN ce.itemid = 223901 THEN
                COALESCE(
                    ce.valuenum,
                    CASE
                        WHEN LOWER(ce.value) LIKE '%obey%'        THEN 6
                        WHEN LOWER(ce.value) LIKE '%localiz%'     THEN 5
                        WHEN LOWER(ce.value) LIKE '%withdraw%'    THEN 4
                        WHEN LOWER(ce.value) LIKE '%abnormal flex%' THEN 3
                        WHEN LOWER(ce.value) LIKE '%abnormal ext%'  THEN 2
                        WHEN LOWER(ce.value) LIKE '%no respon%'   THEN 1
                    END
                )
        END AS score,

        IF(ce.itemid = 223900 AND ce.value = 'No Response-ETT', 1, 0)
            AS is_ett

    FROM `physionet-data.mimiciv_3_1_icu.chartevents` ce

    JOIN first_stay fs
        ON ce.stay_id = fs.stay_id

    WHERE ce.itemid IN (220739, 223900, 223901)
      AND ce.charttime >= fs.intime
      AND ce.charttime <  TIMESTAMP_ADD(fs.intime, INTERVAL 24 HOUR)
),

-- Step 6b: worst (lowest) score per component, first 24 hours
gcs_raw AS (
    SELECT
        stay_id,
        MIN(IF(itemid = 220739, score, NULL)) AS eye_raw,
        MIN(IF(itemid = 223900, score, NULL)) AS verbal_raw,
        MIN(IF(itemid = 223901, score, NULL)) AS motor_raw,
        MAX(is_ett)                            AS gcs_intubated
    FROM gcs_scored
    GROUP BY stay_id
),

-- Step 6c: fill any missing component with the normal value.
--          gcs_not_charted flags stays with no GCS at all.
gcs_features AS (
    SELECT
        fs.stay_id,

        COALESCE(g.eye_raw,    4) AS `GCS - Eye Opening`,
        COALESCE(g.verbal_raw, 5) AS `GCS - Verbal Response`,
        COALESCE(g.motor_raw,  6) AS `GCS - Motor Response`,

        IF(g.stay_id IS NULL, 1, 0)       AS gcs_not_charted,
        COALESCE(g.gcs_intubated, 0)      AS gcs_intubated

    FROM first_stay fs
    LEFT JOIN gcs_raw g
        ON fs.stay_id = g.stay_id
),

-- ------------------------------------------------------------
-- 7. Severity scores (MIMIC-IV derived concepts, first 24h)
--   sapsii_full   = total SAPS II
--   sapsii_no_age = SAPS II minus its age points
--   oasis_no_age  = OASIS minus its age points
--   sofa_*        = SOFA organ components, each 0-4
--                   (NULL = not measured, treated as 0 per SOFA
--                    convention; flags mark the two components
--                    that are most often unmeasured)
--   sofa_cns is left out: it is built from GCS, which is already
--   included above.
-- All keyed on stay_id. LEFT JOINs, so no stays are dropped.
-- ------------------------------------------------------------

severity_scores AS (
    SELECT
        fs.stay_id,

        s.sapsii                       AS sapsii_full,
        s.sapsii - s.age_score         AS sapsii_no_age,
        o.oasis - o.age_score          AS oasis_no_age,

        COALESCE(sf.respiration, 0)    AS sofa_resp,
        COALESCE(sf.coagulation, 0)    AS sofa_coag,
        COALESCE(sf.liver, 0)          AS sofa_liver,
        COALESCE(sf.cardiovascular, 0) AS sofa_cv,
        COALESCE(sf.renal, 0)          AS sofa_renal,

        IF(sf.respiration IS NULL, 1, 0) AS sofa_resp_missing,
        IF(sf.liver       IS NULL, 1, 0) AS sofa_liver_missing

    FROM first_stay fs
    LEFT JOIN `physionet-data.mimiciv_3_1_derived.sapsii` s
        ON fs.stay_id = s.stay_id
    LEFT JOIN `physionet-data.mimiciv_3_1_derived.oasis` o
        ON fs.stay_id = o.stay_id
    LEFT JOIN `physionet-data.mimiciv_3_1_derived.first_day_sofa` sf
        ON fs.stay_id = sf.stay_id
)

-- ------------------------------------------------------------
-- 8. Final dataset
--    Removed vs. earlier version: last_careunit, outtime, los
--    (only known after the stay) and the raw dod (redundant
--    with days_survived and Died30/90/365).
-- ------------------------------------------------------------

SELECT

    -- ICU identifiers
    fs.stay_id,
    fs.subject_id,
    fs.hadm_id,

    -- ICU information (known at admission)
    fs.first_careunit,
    fs.intime,

    FORMAT_TIMESTAMP('%H', fs.intime) AS intime_hour,

    -- Demographics
    d.gender,
    d.anchor_age,

    -- Mortality
    m.days_survived,
    m.Died30,
    m.Died90,
    m.Died365,

    -- Severity scores
    sc.* EXCEPT(stay_id),

    -- Alarm features
    a.* EXCEPT(stay_id),

    -- GCS components + flags
    g.* EXCEPT(stay_id),

    -- GCS total (never NULL now)
    g.`GCS - Eye Opening`
      + g.`GCS - Verbal Response`
      + g.`GCS - Motor Response` AS gcs_total,

    -- ICU indicators
    i.* EXCEPT(stay_id)

FROM first_stay fs

JOIN demographics d
    ON fs.subject_id = d.subject_id

JOIN mortality m
    ON fs.stay_id = m.stay_id

LEFT JOIN severity_scores sc
    ON fs.stay_id = sc.stay_id

LEFT JOIN alarm_features a
    ON fs.stay_id = a.stay_id

LEFT JOIN gcs_features g
    ON fs.stay_id = g.stay_id

LEFT JOIN icu_features i
    ON fs.stay_id = i.stay_id

ORDER BY fs.subject_id;
