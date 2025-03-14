

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
WITH weight_flags AS (
    -- Create flags for weight measurements before and after drug initiation for each drug
    SELECT 
        hw.person_id,
        'tirzepatide' AS drug,
        MAX(CASE 
            WHEN hw.date BETWEEN (wd.earliest_tirzepatide_date - INTERVAL '365' DAY) 
                            AND (wd.earliest_tirzepatide_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_tirzepatide,
        MAX(CASE 
            WHEN hw.date BETWEEN (wd.earliest_tirzepatide_date + INTERVAL '1' DAY) 
                            AND (wd.earliest_tirzepatide_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_tirzepatide
    FROM Height_weight_bmi_long_df hw
    JOIN Wide_main_dataset wd ON hw.person_id = wd.person_id
    WHERE wd.earliest_tirzepatide_date IS NOT NULL
    GROUP BY hw.person_id

    UNION ALL

    SELECT 
        hw.person_id,
        'semaglutide' AS drug,
        MAX(CASE 
            WHEN hw.date BETWEEN (wd.earliest_semaglutide_date - INTERVAL '365' DAY) 
                            AND (wd.earliest_semaglutide_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_semaglutide,
        MAX(CASE 
            WHEN hw.date BETWEEN (wd.earliest_semaglutide_date + INTERVAL '1' DAY) 
                            AND (wd.earliest_semaglutide_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_semaglutide
    FROM Height_weight_bmi_long_df hw
    JOIN Wide_main_dataset wd ON hw.person_id = wd.person_id
    WHERE wd.earliest_semaglutide_date IS NOT NULL
    GROUP BY hw.person_id

    UNION ALL

    SELECT 
        hw.person_id,
        'metformin' AS drug,
        MAX(CASE 
            WHEN hw.date BETWEEN (wd.earliest_metformin_date - INTERVAL '365' DAY) 
                            AND (wd.earliest_metformin_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_metformin,
        MAX(CASE 
            WHEN hw.date BETWEEN (wd.earliest_metformin_date + INTERVAL '1' DAY) 
                            AND (wd.earliest_metformin_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_metformin
    FROM Height_weight_bmi_long_df hw
    JOIN Wide_main_dataset wd ON hw.person_id = wd.person_id
    WHERE wd.earliest_metformin_date IS NOT NULL
    GROUP BY hw.person_id

    UNION ALL

    SELECT 
        hw.person_id,
        'SGLT_2' AS drug,
        MAX(CASE 
            WHEN hw.date BETWEEN (wd.earliest_SGLT_2_date - INTERVAL '365' DAY) 
                            AND (wd.earliest_SGLT_2_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_SGLT_2,
        MAX(CASE 
            WHEN hw.date BETWEEN (wd.earliest_SGLT_2_date + INTERVAL '1' DAY) 
                            AND (wd.earliest_SGLT_2_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_SGLT_2
    FROM Height_weight_bmi_long_df hw
    JOIN Wide_main_dataset wd ON hw.person_id = wd.person_id
    WHERE wd.earliest_SGLT_2_date IS NOT NULL
    GROUP BY hw.person_id
)

-- Join the computed weight flags back to the main dataset
SELECT 
    wd.*,
    COALESCE(wt.weight_before_tirzepatide, 0) AS weight_before_tirzepatide,
    COALESCE(wt.weight_after_tirzepatide, 0) AS weight_after_tirzepatide,
    COALESCE(wt.weight_before_semaglutide, 0) AS weight_before_semaglutide,
    COALESCE(wt.weight_after_semaglutide, 0) AS weight_after_semaglutide,
    COALESCE(wt.weight_before_metformin, 0) AS weight_before_metformin,
    COALESCE(wt.weight_after_metformin, 0) AS weight_after_metformin,
    COALESCE(wt.weight_before_SGLT_2, 0) AS weight_before_SGLT_2,
    COALESCE(wt.weight_after_SGLT_2, 0) AS weight_after_SGLT_2
FROM Wide_main_dataset wd
LEFT JOIN weight_flags wt ON wd.person_id = wt.person_id;

