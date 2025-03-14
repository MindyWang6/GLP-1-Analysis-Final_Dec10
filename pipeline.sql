

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
WITH weight_flags AS (
    -- Create flags for weight measurements before and after drug initiation for each drug
    SELECT 
        Height_weight_bmi_long.person_id,
        'tirzepatide' AS drug,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_tirzepatide_date - INTERVAL '365' DAY) 
                            AND (Wide_main_dataset.earliest_tirzepatide_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_tirzepatide,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_tirzepatide_date + INTERVAL '1' DAY) 
                            AND (Wide_main_dataset.earliest_tirzepatide_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_tirzepatide
    FROM Height_weight_bmi_long
    JOIN Wide_main_dataset ON Height_weight_bmi_long.person_id = Wide_main_dataset.person_id
    WHERE Wide_main_dataset.earliest_tirzepatide_date IS NOT NULL
    GROUP BY Height_weight_bmi_long.person_id

    UNION ALL

    SELECT 
        Height_weight_bmi_long.person_id,
        'semaglutide' AS drug,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_semaglutide_date - INTERVAL '365' DAY) 
                            AND (Wide_main_dataset.earliest_semaglutide_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_semaglutide,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_semaglutide_date + INTERVAL '1' DAY) 
                            AND (Wide_main_dataset.earliest_semaglutide_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_semaglutide
    FROM Height_weight_bmi_long
    JOIN Wide_main_dataset ON Height_weight_bmi_long.person_id = Wide_main_dataset.person_id
    WHERE Wide_main_dataset.earliest_semaglutide_date IS NOT NULL
    GROUP BY Height_weight_bmi_long.person_id

    UNION ALL

    SELECT 
        Height_weight_bmi_long.person_id,
        'metformin' AS drug,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_metformin_date - INTERVAL '365' DAY) 
                            AND (Wide_main_dataset.earliest_metformin_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_metformin,
        MAX(CASE 
            WHEN Height_weight_bmi_long.date BETWEEN (Wide_main_dataset.earliest_metformin_date + INTERVAL '1' DAY) 
                            AND (Wide_main_dataset.earliest_metformin_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_metformin
    FROM Height_weight_bmi_long
    JOIN Wide_main_dataset ON Height_weight_bmi_long.person_id = Wide_main_dataset.person_id
    WHERE Wide_main_dataset.earliest_metformin_date IS NOT NULL
    GROUP BY Height_weight_bmi_long.person_id

    UNION ALL

    SELECT 
        Height_weight_bmi_long.person_id,
        'SGLT_2' AS drug,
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
    WHERE Wide_main_dataset.earliest_SGLT_2_date IS NOT NULL
    GROUP BY Height_weight_bmi_long.person_id
)

-- Join the computed weight flags back to the main dataset
SELECT 
    Wide_main_dataset.*,
    COALESCE(weight_flags.weight_before_tirzepatide, 0) AS weight_before_tirzepatide,
    COALESCE(weight_flags.weight_after_tirzepatide, 0) AS weight_after_tirzepatide,
    COALESCE(weight_flags.weight_before_semaglutide, 0) AS weight_before_semaglutide,
    COALESCE(weight_flags.weight_after_semaglutide, 0) AS weight_after_semaglutide,
    COALESCE(weight_flags.weight_before_metformin, 0) AS weight_before_metformin,
    COALESCE(weight_flags.weight_after_metformin, 0) AS weight_after_metformin,
    COALESCE(weight_flags.weight_before_SGLT_2, 0) AS weight_before_SGLT_2,
    COALESCE(weight_flags.weight_after_SGLT_2, 0) AS weight_after_SGLT_2
FROM Wide_main_dataset
LEFT JOIN weight_flags ON Wide_main_dataset.person_id = weight_flags.person_id;

-- Summary of the number of people who have weight data within 1 year before and after drug initiation
SELECT 
    drug,
    COUNT(DISTINCT CASE WHEN weight_before = 1 THEN person_id END) AS people_with_weight_before,
    COUNT(DISTINCT CASE WHEN weight_after = 1 THEN person_id END) AS people_with_weight_after
FROM weight_flags
GROUP BY drug;

