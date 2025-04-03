

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
WITH weight_flags AS (
    SELECT 
        Height_weight_bmi_long.person_id,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_tirzepatide_date - INTERVAL '365' DAY) 
                            AND (Wide_main_dataset.earliest_tirzepatide_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_tirzepatide,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_tirzepatide_date + INTERVAL '1' DAY) 
                            AND (Wide_main_dataset.earliest_tirzepatide_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_tirzepatide,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_semaglutide_date - INTERVAL '365' DAY) 
                            AND (Wide_main_dataset.earliest_semaglutide_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_semaglutide,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_semaglutide_date + INTERVAL '1' DAY) 
                            AND (Wide_main_dataset.earliest_semaglutide_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_semaglutide,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_metformin_date - INTERVAL '365' DAY) 
                            AND (Wide_main_dataset.earliest_metformin_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_metformin,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_metformin_date + INTERVAL '1' DAY) 
                            AND (Wide_main_dataset.earliest_metformin_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_metformin,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_SGLT_2_date - INTERVAL '365' DAY) 
                            AND (Wide_main_dataset.earliest_SGLT_2_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_SGLT_2,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_SGLT_2_date + INTERVAL '1' DAY) 
                            AND (Wide_main_dataset.earliest_SGLT_2_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_SGLT_2
    FROM Height_weight_bmi_long
    JOIN Wide_main_dataset ON Height_weight_bmi_long.person_id = Wide_main_dataset.person_id
    WHERE Height_weight_bmi_long.avg_weight IS NOT NULL  -- Filtering out NULL avg_weight
    GROUP BY Height_weight_bmi_long.person_id
)

SELECT 
    person_id,
    COALESCE(weight_before_tirzepatide, 0) AS weight_before_tirzepatide,
    COALESCE(weight_after_tirzepatide, 0) AS weight_after_tirzepatide,
    COALESCE(weight_before_semaglutide, 0) AS weight_before_semaglutide,
    COALESCE(weight_after_semaglutide, 0) AS weight_after_semaglutide,
    COALESCE(weight_before_metformin, 0) AS weight_before_metformin,
    COALESCE(weight_after_metformin, 0) AS weight_after_metformin,
    COALESCE(weight_before_SGLT_2, 0) AS weight_before_SGLT_2,
    COALESCE(weight_after_SGLT_2, 0) AS weight_after_SGLT_2
FROM weight_flags;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.ddb37185-0fc9-4b40-8cfb-025d036dd2e0"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
WITH weight_flags AS (
    SELECT 
        Height_weight_bmi_long.person_id,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_tirzepatide_date - INTERVAL '365' DAY) 
                            AND (Wide_main_dataset.earliest_tirzepatide_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_tirzepatide,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_tirzepatide_date + INTERVAL '1' DAY) 
                            AND (Wide_main_dataset.earliest_tirzepatide_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_tirzepatide,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_semaglutide_date - INTERVAL '365' DAY) 
                            AND (Wide_main_dataset.earliest_semaglutide_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_semaglutide,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_semaglutide_date + INTERVAL '1' DAY) 
                            AND (Wide_main_dataset.earliest_semaglutide_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_semaglutide,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_metformin_date - INTERVAL '365' DAY) 
                            AND (Wide_main_dataset.earliest_metformin_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_metformin,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_metformin_date + INTERVAL '1' DAY) 
                            AND (Wide_main_dataset.earliest_metformin_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_metformin,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_SGLT_2_date - INTERVAL '365' DAY) 
                            AND (Wide_main_dataset.earliest_SGLT_2_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_SGLT_2,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_SGLT_2_date + INTERVAL '1' DAY) 
                            AND (Wide_main_dataset.earliest_SGLT_2_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_SGLT_2
    FROM Height_weight_bmi_long
    JOIN Wide_main_dataset ON Height_weight_bmi_long.person_id = Wide_main_dataset.person_id
    WHERE Height_weight_bmi_long.avg_weight IS NOT NULL  -- Filtering out NULL avg_weight
    GROUP BY Height_weight_bmi_long.person_id
)

SELECT 
    wf.person_id,
    wf.weight_before_tirzepatide,
    wf.weight_after_tirzepatide,
    wf.weight_before_semaglutide,
    wf.weight_after_semaglutide,
    wf.weight_before_metformin,
    wf.weight_after_metformin,
    wf.weight_before_SGLT_2,
    wf.weight_after_SGLT_2,
    
    -- Indicating whether each drug initiation was before or after COVID diagnosis
    CASE 
        WHEN wd.COVID_first_poslab_or_diagnosis_date IS NULL THEN NULL
        WHEN wd.earliest_tirzepatide_date < wd.COVID_first_poslab_or_diagnosis_date THEN 'Before'
        WHEN wd.earliest_tirzepatide_date >= wd.COVID_first_poslab_or_diagnosis_date THEN 'After'
    END AS tirzepatide_vs_covid,
    
    CASE 
        WHEN wd.COVID_first_poslab_or_diagnosis_date IS NULL THEN NULL
        WHEN wd.earliest_semaglutide_date < wd.COVID_first_poslab_or_diagnosis_date THEN 'Before'
        WHEN wd.earliest_semaglutide_date >= wd.COVID_first_poslab_or_diagnosis_date THEN 'After'
    END AS semaglutide_vs_covid,

    CASE 
        WHEN wd.COVID_first_poslab_or_diagnosis_date IS NULL THEN NULL
        WHEN wd.earliest_metformin_date < wd.COVID_first_poslab_or_diagnosis_date THEN 'Before'
        WHEN wd.earliest_metformin_date >= wd.COVID_first_poslab_or_diagnosis_date THEN 'After'
    END AS metformin_vs_covid,

    CASE 
        WHEN wd.COVID_first_poslab_or_diagnosis_date IS NULL THEN NULL
        WHEN wd.earliest_SGLT_2_date < wd.COVID_first_poslab_or_diagnosis_date THEN 'Before'
        WHEN wd.earliest_SGLT_2_date >= wd.COVID_first_poslab_or_diagnosis_date THEN 'After'
    END AS SGLT_2_vs_covid

FROM weight_flags wf
JOIN Wide_main_dataset wd ON wf.person_id = wd.person_id
WHERE (wf.weight_before_tirzepatide = 1 OR wf.weight_after_tirzepatide = 1
    OR wf.weight_before_semaglutide = 1 OR wf.weight_after_semaglutide = 1
    OR wf.weight_before_metformin = 1 OR wf.weight_after_metformin = 1
    OR wf.weight_before_SGLT_2 = 1 OR wf.weight_after_SGLT_2 = 1);

@transform_pandas(
    Output(rid="ri.vector.main.execute.0aae26b4-ea63-4627-b137-e595dd3373e5"),
    prop_score_tir_met_controlled_covid_data=Input(rid="ri.foundry.main.dataset.4380b7cd-031f-41eb-b756-f542777cb4c1")
)
SELECT *
FROM prop_score_tir_met_controlled_covid_data

