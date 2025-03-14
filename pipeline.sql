

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
WITH weight_flags AS (
    -- Create flags for weight measurements before and after drug initiation for each drug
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
    GROUP BY Height_weight_bmi_long.person_id
)

-- Save only person_id and new weight-related columns as a dataframe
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
    Output(rid="ri.vector.main.execute.38480fc9-0474-4a00-80dd-2e927c0e9742"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab")
)
SELECT *
FROM Height_weight_bmi_long

