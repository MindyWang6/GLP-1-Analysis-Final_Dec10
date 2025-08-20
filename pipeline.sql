

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.a3734361-bdc4-4749-b3fa-3327e5eedf62"),
    met_responder_predict_flag=Input(rid="ri.foundry.main.dataset.b268c46e-cf26-4d49-a0a6-1b07cd396247"),
    sema_responder_predict_flag=Input(rid="ri.foundry.main.dataset.cd860d36-2cd3-43a2-812e-05aa361b9d06"),
    sglt_responder_predict_flag=Input(rid="ri.foundry.main.dataset.144f87c0-e8d1-47c1-b3d5-6a660a7f564f"),
    tir_responder_predict_flag=Input(rid="ri.foundry.main.dataset.08272c78-5029-4e20-83d0-e82036bcbd76")
)
SELECT * FROM tir_responder_predict_flag
UNION ALL
SELECT * FROM sema_responder_predict_flag
UNION ALL
SELECT * FROM sglt_responder_predict_flag
UNION ALL
SELECT * FROM met_responder_predict_flag ;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.27152617-ac6d-443a-9c6e-287cce236f66"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    Wide_main_dataset_nondiabete=Input(rid="ri.foundry.main.dataset.8967fde8-2b27-40c0-8019-7d81ea11a0ee")
)
SELECT *
FROM Height_weight_bmi_long
WHERE person_id IN (
    SELECT person_id
    FROM Wide_main_dataset_nondiabete
);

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
    WHERE Height_weight_bmi_long.avg_weight IS NOT NULL 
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
    Output(rid="ri.foundry.main.dataset.6b9f9461-9baa-4f09-b37f-b6fe3849e96c"),
    Height_weight_bmi_long_nd=Input(rid="ri.foundry.main.dataset.27152617-ac6d-443a-9c6e-287cce236f66"),
    Wide_main_dataset_nondiabete=Input(rid="ri.foundry.main.dataset.8967fde8-2b27-40c0-8019-7d81ea11a0ee")
)
WITH weight_flags AS (
    SELECT 
        Height_weight_bmi_long_nd.person_id,
        MAX(CASE 
            WHEN Height_weight_bmi_long_nd.date BETWEEN (Wide_main_dataset_nondiabete.earliest_tirzepatide_date - INTERVAL '365' DAY) 
                            AND (Wide_main_dataset_nondiabete.earliest_tirzepatide_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_tirzepatide,
        MAX(CASE 
            WHEN Height_weight_bmi_long_nd.date BETWEEN (Wide_main_dataset_nondiabete.earliest_tirzepatide_date + INTERVAL '1' DAY) 
                            AND (Wide_main_dataset_nondiabete.earliest_tirzepatide_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_tirzepatide,
        MAX(CASE 
            WHEN Height_weight_bmi_long_nd.date BETWEEN (Wide_main_dataset_nondiabete.earliest_semaglutide_date - INTERVAL '365' DAY) 
                            AND (Wide_main_dataset_nondiabete.earliest_semaglutide_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_semaglutide,
        MAX(CASE 
            WHEN Height_weight_bmi_long_nd.date BETWEEN (Wide_main_dataset_nondiabete.earliest_semaglutide_date + INTERVAL '1' DAY) 
                            AND (Wide_main_dataset_nondiabete.earliest_semaglutide_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_semaglutide,
        MAX(CASE 
            WHEN Height_weight_bmi_long_nd.date BETWEEN (Wide_main_dataset_nondiabete.earliest_metformin_date - INTERVAL '365' DAY) 
                            AND (Wide_main_dataset_nondiabete.earliest_metformin_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_metformin,
        MAX(CASE 
            WHEN Height_weight_bmi_long_nd.date BETWEEN (Wide_main_dataset_nondiabete.earliest_metformin_date + INTERVAL '1' DAY) 
                            AND (Wide_main_dataset_nondiabete.earliest_metformin_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_metformin,
        MAX(CASE 
            WHEN Height_weight_bmi_long_nd.date BETWEEN (Wide_main_dataset_nondiabete.earliest_SGLT_2_date - INTERVAL '365' DAY) 
                            AND (Wide_main_dataset_nondiabete.earliest_SGLT_2_date - INTERVAL '1' DAY) 
            THEN 1 ELSE 0 END) AS weight_before_SGLT_2,
        MAX(CASE 
            WHEN Height_weight_bmi_long_nd.date BETWEEN (Wide_main_dataset_nondiabete.earliest_SGLT_2_date + INTERVAL '1' DAY) 
                            AND (Wide_main_dataset_nondiabete.earliest_SGLT_2_date + INTERVAL '365' DAY) 
            THEN 1 ELSE 0 END) AS weight_after_SGLT_2
    FROM Height_weight_bmi_long_nd
    JOIN Wide_main_dataset_nondiabete ON Height_weight_bmi_long_nd.person_id = Wide_main_dataset_nondiabete.person_id
    WHERE Height_weight_bmi_long_nd.avg_weight IS NOT NULL
    GROUP BY Height_weight_bmi_long_nd.person_id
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
    Output(rid="ri.foundry.main.dataset.3aa9f4ad-23f4-4083-9b71-298765ece5e0"),
    Non_responder_data=Input(rid="ri.foundry.main.dataset.116b00fa-5dda-4e7b-a817-a55260b45b06"),
    processed_data=Input(rid="ri.foundry.main.dataset.156d66b6-afaf-4016-b26c-954f83fe0f86")
)
SELECT p.*
FROM processed_data p
INNER JOIN (
  SELECT DISTINCT person_id
  FROM Non_responder_data
) n ON p.person_id = n.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.0343bc1b-3468-49df-a6f6-ab4ddaba779d"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_met_controlled_covid=Input(rid="ri.foundry.main.dataset.23198caf-3d7b-45f1-ba52-e798d3bafbfc")
)
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_semaglutide_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_sema_met_controlled_covid AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.5dc52e4c-ebec-464e-b600-c5879f10edb5"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_met_controlled_covid_female_hiv=Input(rid="ri.foundry.main.dataset.cfd2c649-4d0a-4056-b965-35d535b5af55")
)
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_semaglutide_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_sema_met_controlled_covid_female_hiv AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.5055a742-6052-416d-993e-9493a15152ce"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_met_controlled_covid_female_nonhiv=Input(rid="ri.foundry.main.dataset.1c4ca3c4-559f-45a7-a15d-93594a95677b")
)
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_semaglutide_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_sema_met_controlled_covid_female_nonhiv AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.856e0c2b-53cc-4c89-b7ab-c9ca669c78c8"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_met_controlled_covid_male_hiv=Input(rid="ri.foundry.main.dataset.21a5b5cd-9580-4a1b-b25b-81ec5092caeb")
)
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_semaglutide_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_sema_met_controlled_covid_male_hiv AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.1a93c478-4eaf-47a2-b897-d8aa1622ff64"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_met_controlled_covid_male_nonhiv=Input(rid="ri.foundry.main.dataset.221d2b79-3b69-4bf1-8ec1-77cc6d049cb7")
)
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_semaglutide_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_sema_met_controlled_covid_male_nonhiv AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.130acac3-ee76-43fe-8ac4-03974e57e6c5"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sglt_met_controlled_covid=Input(rid="ri.foundry.main.dataset.b0124de0-8cae-4921-8be0-90db9d492dd8")
)
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_SGLT_2_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_sglt_met_controlled_covid AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.8f127aca-6db3-45f0-8f5d-a8cb25cc89b1"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sglt_met_controlled_covid_female_hiv=Input(rid="ri.foundry.main.dataset.f0721190-30c9-4553-abbb-d4f1d2f8563c")
)
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_SGLT_2_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_sglt_met_controlled_covid_female_hiv AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.a077162a-c9a6-4713-8a63-8e97c2279e7d"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sglt_met_controlled_covid_female_nonhiv=Input(rid="ri.foundry.main.dataset.87615c8b-52ba-4601-9942-fd38f96be43b")
)
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_SGLT_2_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_sglt_met_controlled_covid_female_nonhiv AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.44af1289-923b-4b59-aa7b-85e4014ab4d8"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sglt_met_controlled_covid_male_hiv=Input(rid="ri.foundry.main.dataset.3bae4908-01d2-40ba-bef3-e1754a14caec")
)
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_SGLT_2_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_sglt_met_controlled_covid_male_hiv AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.8199e3b2-cf70-4064-aa7a-c1412fe72031"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sglt_met_controlled_covid_male_nonhiv=Input(rid="ri.foundry.main.dataset.de205bff-bc47-4f44-9e26-ff7a48a23359")
)
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_SGLT_2_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_sglt_met_controlled_covid_male_nonhiv AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.d2c35433-699b-4104-b10a-b3f386da6f1e"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_tir_met_controlled_covid=Input(rid="ri.foundry.main.dataset.3716c60a-1e8a-4e0f-8fcc-c8b6f1c56289")
)
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_tirzepatide_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_tir_met_controlled_covid AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.dcf90f4d-a3e7-49e6-85dd-0107bc02ff90"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_tir_met_controlled_covid_female_hiv=Input(rid="ri.foundry.main.dataset.6f46f167-f33b-4c31-8b04-af4d690d91cc")
)
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_tirzepatide_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_tir_met_controlled_covid_female_hiv AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.83f1849d-18b9-4d39-8db9-d5f064aa7fe7"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_tir_met_controlled_covid_female_nonhiv=Input(rid="ri.foundry.main.dataset.ad97f3b6-5a5b-43b2-b9d1-c665a33b8fa9")
)
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_tirzepatide_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_tir_met_controlled_covid_female_nonhiv AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.f5b6ddb4-a19f-48ec-9ff3-20bc6ce0bae3"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_tir_met_controlled_covid_male_hiv=Input(rid="ri.foundry.main.dataset.bfe9064d-af8b-4dbd-a169-91e90c09d950")
)
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_tirzepatide_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_tir_met_controlled_covid_male_hiv AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.b35ec569-06e9-4b2d-a5b4-fda9c85089d3"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_tir_met_controlled_covid_male_nonhiv=Input(rid="ri.foundry.main.dataset.e54c8a87-84b6-4612-a672-ab52fbe199be")
)
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_tirzepatide_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_tir_met_controlled_covid_male_nonhiv AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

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
    Output(rid="ri.foundry.main.dataset.7cac4297-996e-4b33-822c-b61d4a26d0c0"),
    Prop_score_sema_met_controlled_covid_female_hiv_data=Input(rid="ri.foundry.main.dataset.5dc52e4c-ebec-464e-b600-c5879f10edb5"),
    Prop_score_sglt_met_controlled_covid_female_hiv_data=Input(rid="ri.foundry.main.dataset.8f127aca-6db3-45f0-8f5d-a8cb25cc89b1"),
    Prop_score_tir_met_controlled_covid_female_hiv_data=Input(rid="ri.foundry.main.dataset.dcf90f4d-a3e7-49e6-85dd-0107bc02ff90")
)
-- UNION of sema
SELECT 
    CONCAT('A', CAST(subclass AS STRING)) AS subclass,
    'sema' AS med_group,
    person_id,
    avg_weight,
    CAST(earliest_semaglutide_date AS DATE) AS earliest_semaglutide_date,
    NULL AS earliest_tirzepatide_date,
    NULL AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM Prop_score_sema_met_controlled_covid_female_hiv_data

UNION ALL

-- UNION of tir
SELECT 
    CONCAT('B', CAST(subclass AS STRING)) AS subclass,
    'tir' AS med_group,
    person_id,
    avg_weight,
    NULL AS earliest_semaglutide_date,
    CAST(earliest_tirzepatide_date AS DATE) AS earliest_tirzepatide_date,
    NULL AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM Prop_score_tir_met_controlled_covid_female_hiv_data

UNION ALL

-- UNION of sglt
SELECT 
    CONCAT('C', CAST(subclass AS STRING)) AS subclass,
    'sglt' AS med_group,
    person_id,
    avg_weight,
    NULL AS earliest_semaglutide_date,
    NULL AS earliest_tirzepatide_date,
    CAST(earliest_SGLT_2_date AS DATE) AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM Prop_score_sglt_met_controlled_covid_female_hiv_data

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.b0e2960a-ef4a-4e5a-9401-7d978f62f614"),
    Prop_score_sema_met_controlled_covid_female_nonhiv_data=Input(rid="ri.foundry.main.dataset.5055a742-6052-416d-993e-9493a15152ce"),
    Prop_score_sglt_met_controlled_covid_female_nonhiv_data=Input(rid="ri.foundry.main.dataset.a077162a-c9a6-4713-8a63-8e97c2279e7d"),
    Prop_score_tir_met_controlled_covid_female_nonhiv_data=Input(rid="ri.foundry.main.dataset.83f1849d-18b9-4d39-8db9-d5f064aa7fe7")
)
-- UNION of sema
SELECT 
    CONCAT('A', CAST(subclass AS STRING)) AS subclass,
    'sema' AS med_group,
    person_id,
    avg_weight,
    CAST(earliest_semaglutide_date AS DATE) AS earliest_semaglutide_date,
    NULL AS earliest_tirzepatide_date,
    NULL AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM Prop_score_sema_met_controlled_covid_female_nonhiv_data

UNION ALL

-- UNION of tir
SELECT 
    CONCAT('B', CAST(subclass AS STRING)) AS subclass,
    'tir' AS med_group,
    person_id,
    avg_weight,
    NULL AS earliest_semaglutide_date,
    CAST(earliest_tirzepatide_date AS DATE) AS earliest_tirzepatide_date,
    NULL AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM Prop_score_tir_met_controlled_covid_female_nonhiv_data

UNION ALL

-- UNION of sglt
SELECT 
    CONCAT('C', CAST(subclass AS STRING)) AS subclass,
    'sglt' AS med_group,
    person_id,
    avg_weight,
    NULL AS earliest_semaglutide_date,
    NULL AS earliest_tirzepatide_date,
    CAST(earliest_SGLT_2_date AS DATE) AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM Prop_score_sglt_met_controlled_covid_female_nonhiv_data

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.627cf895-58db-4241-956c-fc3f37990c7f"),
    Prop_score_sema_met_controlled_covid_data=Input(rid="ri.foundry.main.dataset.0343bc1b-3468-49df-a6f6-ab4ddaba779d"),
    Prop_score_sglt_met_controlled_covid_data=Input(rid="ri.foundry.main.dataset.130acac3-ee76-43fe-8ac4-03974e57e6c5"),
    Prop_score_tir_met_controlled_covid_data=Input(rid="ri.foundry.main.dataset.d2c35433-699b-4104-b10a-b3f386da6f1e")
)
-- UNION of sema
SELECT 
    CONCAT('A', CAST(subclass AS STRING)) AS subclass,
    'sema' AS med_group,
    person_id,
    avg_weight,
    ANY_HIV,
    sex,
    CAST(earliest_semaglutide_date AS DATE) AS earliest_semaglutide_date,
    NULL AS earliest_tirzepatide_date,
    NULL AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM Prop_score_sema_met_controlled_covid_data

UNION ALL

-- UNION of tir
SELECT 
    CONCAT('B', CAST(subclass AS STRING)) AS subclass,
    'tir' AS med_group,
    person_id,
    avg_weight,
    ANY_HIV,
    sex,
    NULL AS earliest_semaglutide_date,
    CAST(earliest_tirzepatide_date AS DATE) AS earliest_tirzepatide_date,
    NULL AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM Prop_score_tir_met_controlled_covid_data

UNION ALL

-- UNION of sglt
SELECT 
    CONCAT('C', CAST(subclass AS STRING)) AS subclass,
    'sglt' AS med_group,
    person_id,
    avg_weight,
    ANY_HIV,
    sex,
    NULL AS earliest_semaglutide_date,
    NULL AS earliest_tirzepatide_date,
    CAST(earliest_SGLT_2_date AS DATE) AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM Prop_score_sglt_met_controlled_covid_data

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.31afa71b-9ec0-4e09-8194-6d279b4cedd7"),
    prop_score_sema_met_controlled_covid_data_nd=Input(rid="ri.foundry.main.dataset.02e698fa-8dc5-40ba-a9ba-92d40581a342"),
    prop_score_sglt_met_controlled_covid_data_nd=Input(rid="ri.foundry.main.dataset.b8b9f50d-2e27-4fd6-b3bc-c2e8aacf5220"),
    prop_score_tir_met_controlled_covid_data_nd=Input(rid="ri.foundry.main.dataset.adb4f73c-d05e-4464-bf34-9c5267bf7e2c")
)
-- UNION of sema
SELECT 
    CONCAT('A', CAST(subclass AS STRING)) AS subclass,
    'sema' AS med_group,
    person_id,
    avg_weight,
    ANY_HIV,
    sex,
    CAST(earliest_semaglutide_date AS DATE) AS earliest_semaglutide_date,
    NULL AS earliest_tirzepatide_date,
    NULL AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM prop_score_sema_met_controlled_covid_data_nd

UNION ALL

-- UNION of tir
SELECT 
    CONCAT('B', CAST(subclass AS STRING)) AS subclass,
    'tir' AS med_group,
    person_id,
    avg_weight,
    ANY_HIV,
    sex,
    NULL AS earliest_semaglutide_date,
    CAST(earliest_tirzepatide_date AS DATE) AS earliest_tirzepatide_date,
    NULL AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM prop_score_tir_met_controlled_covid_data_nd

UNION ALL

-- UNION of sglt
SELECT 
    CONCAT('C', CAST(subclass AS STRING)) AS subclass,
    'sglt' AS med_group,
    person_id,
    avg_weight,
    ANY_HIV,
    sex,
    NULL AS earliest_semaglutide_date,
    NULL AS earliest_tirzepatide_date,
    CAST(earliest_SGLT_2_date AS DATE) AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM prop_score_sglt_met_controlled_covid_data_nd

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.6382bb8a-d01f-4036-9d04-77382cda4255"),
    Prop_score_sema_met_controlled_covid_male_hiv_data=Input(rid="ri.foundry.main.dataset.856e0c2b-53cc-4c89-b7ab-c9ca669c78c8"),
    Prop_score_sglt_met_controlled_covid_male_hiv_data=Input(rid="ri.foundry.main.dataset.44af1289-923b-4b59-aa7b-85e4014ab4d8"),
    Prop_score_tir_met_controlled_covid_male_hiv_data=Input(rid="ri.foundry.main.dataset.f5b6ddb4-a19f-48ec-9ff3-20bc6ce0bae3")
)
-- UNION of sema
SELECT 
    CONCAT('A', CAST(subclass AS STRING)) AS subclass,
    'sema' AS med_group,
    person_id,
    avg_weight,
    CAST(earliest_semaglutide_date AS DATE) AS earliest_semaglutide_date,
    NULL AS earliest_tirzepatide_date,
    NULL AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM Prop_score_sema_met_controlled_covid_male_hiv_data

UNION ALL

-- UNION of tir
SELECT 
    CONCAT('B', CAST(subclass AS STRING)) AS subclass,
    'tir' AS med_group,
    person_id,
    avg_weight,
    NULL AS earliest_semaglutide_date,
    CAST(earliest_tirzepatide_date AS DATE) AS earliest_tirzepatide_date,
    NULL AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM Prop_score_tir_met_controlled_covid_male_hiv_data

UNION ALL

-- UNION of sglt
SELECT 
    CONCAT('C', CAST(subclass AS STRING)) AS subclass,
    'sglt' AS med_group,
    person_id,
    avg_weight,
    NULL AS earliest_semaglutide_date,
    NULL AS earliest_tirzepatide_date,
    CAST(earliest_SGLT_2_date AS DATE) AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM Prop_score_sglt_met_controlled_covid_male_hiv_data

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.ff6b70f3-84a2-46c8-a516-185743adf1c5"),
    Prop_score_sema_met_controlled_covid_male_nonhiv_data=Input(rid="ri.foundry.main.dataset.1a93c478-4eaf-47a2-b897-d8aa1622ff64"),
    Prop_score_sglt_met_controlled_covid_male_nonhiv_data=Input(rid="ri.foundry.main.dataset.8199e3b2-cf70-4064-aa7a-c1412fe72031"),
    Prop_score_tir_met_controlled_covid_male_nonhiv_data=Input(rid="ri.foundry.main.dataset.b35ec569-06e9-4b2d-a5b4-fda9c85089d3")
)
-- UNION of sema
SELECT 
    CONCAT('A', CAST(subclass AS STRING)) AS subclass,
    'sema' AS med_group,
    person_id,
    avg_weight,
    CAST(earliest_semaglutide_date AS DATE) AS earliest_semaglutide_date,
    NULL AS earliest_tirzepatide_date,
    NULL AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM Prop_score_sema_met_controlled_covid_male_nonhiv_data

UNION ALL

-- UNION of tir
SELECT 
    CONCAT('B', CAST(subclass AS STRING)) AS subclass,
    'tir' AS med_group,
    person_id,
    avg_weight,
    NULL AS earliest_semaglutide_date,
    CAST(earliest_tirzepatide_date AS DATE) AS earliest_tirzepatide_date,
    NULL AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM Prop_score_tir_met_controlled_covid_male_nonhiv_data

UNION ALL

-- UNION of sglt
SELECT 
    CONCAT('C', CAST(subclass AS STRING)) AS subclass,
    'sglt' AS med_group,
    person_id,
    avg_weight,
    NULL AS earliest_semaglutide_date,
    NULL AS earliest_tirzepatide_date,
    CAST(earliest_SGLT_2_date AS DATE) AS earliest_SGLT_2_date,
    CAST(earliest_metformin_date AS DATE) AS earliest_metformin_date,
    COVID_first_poslab_or_diagnosis_date,
    date
FROM Prop_score_sglt_met_controlled_covid_male_nonhiv_data

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.e7e8d0e3-9f5f-461d-ad14-99d171d4d2ba"),
    met_responder_flag=Input(rid="ri.foundry.main.dataset.ca460653-417c-42e3-a7bc-8015119de15b"),
    sema_responder_flag=Input(rid="ri.foundry.main.dataset.0c2e504a-e81e-40f4-ad88-44ba7db0aa9a"),
    sglt_responder_flag=Input(rid="ri.foundry.main.dataset.e54b3fd1-e6bf-4d79-8fca-882dced2bd5e"),
    tir_responder_flag=Input(rid="ri.foundry.main.dataset.b706f6b4-2278-45f7-aa3f-6b9e6473ec02")
)
SELECT * FROM tir_responder_flag
UNION ALL
SELECT * FROM sema_responder_flag
UNION ALL
SELECT * FROM sglt_responder_flag
UNION ALL
SELECT * FROM met_responder_flag ;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.dc8e5bc5-e9c0-4d20-918e-4cf8e3f5da9d"),
    Medication_long=Input(rid="ri.foundry.main.dataset.0ef15a9d-c6fa-47b5-b065-c6cab3c0f84f")
)
SELECT DISTINCT person_id, DIA
FROM Medication_long
WHERE DIA IN (1, 2);

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.914243b8-757a-45cd-9e42-5399e346b171"),
    Medication_long=Input(rid="ri.foundry.main.dataset.0ef15a9d-c6fa-47b5-b065-c6cab3c0f84f")
)
SELECT person_id
FROM Medication_long
GROUP BY person_id
HAVING MAX(DIA) = 0 AND MIN(DIA) = 0;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.024846c4-49d2-42f6-aba3-795945adce7b"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    Met_nr=Input(rid="ri.foundry.main.dataset.6af625ca-599c-436b-91b7-7341bbbc6a49")
)
SELECT
  h.person_id,
  h.date,
  w.earliest_metformin_date AS start_date,
  h.avg_weight,
DATEDIFF(h.date, w.earliest_metformin_date) AS days_from_start
FROM Height_weight_bmi_long h
JOIN Met_nr w ON h.person_id = w.person_id
WHERE h.avg_weight IS NOT NULL
  AND w.earliest_metformin_date IS NOT NULL

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.156d66b6-afaf-4016-b26c-954f83fe0f86"),
    data_full_sql=Input(rid="ri.foundry.main.dataset.627cf895-58db-4241-956c-fc3f37990c7f")
)
WITH base_data AS (
  SELECT *
  FROM data_full_sql
  WHERE avg_weight IS NOT NULL
),

with_covid_status AS (
  SELECT *,
    CASE
      WHEN COVID_first_poslab_or_diagnosis_date IS NULL THEN 'before_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_tirzepatide_date
      THEN 'after_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_tirzepatide_date
      THEN 'before_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_semaglutide_date
      THEN 'after_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_semaglutide_date
      THEN 'before_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_SGLT_2_date
      THEN 'after_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_SGLT_2_date
      THEN 'before_covid'

      ELSE NULL
    END AS COVID_status
  FROM base_data
),

with_relative_time AS (
  SELECT *,
    CASE
      WHEN med_group = 'tir'  AND earliest_tirzepatide_date  IS NOT NULL THEN DATEDIFF(date, earliest_tirzepatide_date)  / 30.0
      WHEN med_group = 'tir'  AND earliest_metformin_date    IS NOT NULL AND earliest_tirzepatide_date  IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sema' AND earliest_metformin_date    IS NOT NULL AND earliest_semaglutide_date IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sglt' AND earliest_metformin_date    IS NOT NULL AND earliest_SGLT_2_date      IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sema' AND earliest_semaglutide_date  IS NOT NULL THEN DATEDIFF(date, earliest_semaglutide_date) / 30.0
      WHEN med_group = 'sglt' AND earliest_SGLT_2_date       IS NOT NULL THEN DATEDIFF(date, earliest_SGLT_2_date)      / 30.0
      ELSE NULL
    END AS relative_time
  FROM with_covid_status
),

updated_med_group AS (
  SELECT *,
    CASE
      WHEN med_group = 'tir'  AND earliest_tirzepatide_date IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      WHEN med_group = 'sema' AND earliest_semaglutide_date IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      WHEN med_group = 'sglt' AND earliest_SGLT_2_date      IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      ELSE med_group
    END AS med_group_final
  FROM with_relative_time
)

SELECT 
  person_id,
  avg_weight,
  COVID_status,
  relative_time,
  subclass,
  med_group_final
FROM updated_med_group
WHERE relative_time BETWEEN -12 AND 12;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.665569cb-ccb9-41b5-a91c-66bc5249b625"),
    data_female_hiv_sql=Input(rid="ri.foundry.main.dataset.7cac4297-996e-4b33-822c-b61d4a26d0c0")
)
WITH base_data AS (
  SELECT *
  FROM data_female_hiv_sql
  WHERE avg_weight IS NOT NULL
),

with_covid_status AS (
  SELECT *,
    CASE
      WHEN COVID_first_poslab_or_diagnosis_date IS NULL THEN 'before_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_tirzepatide_date
      THEN 'after_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_tirzepatide_date
      THEN 'before_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_semaglutide_date
      THEN 'after_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_semaglutide_date
      THEN 'before_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_SGLT_2_date
      THEN 'after_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_SGLT_2_date
      THEN 'before_covid'

      ELSE NULL
    END AS COVID_status
  FROM base_data
),

with_relative_time AS (
  SELECT *,
    CASE
      WHEN med_group = 'tir'  AND earliest_tirzepatide_date  IS NOT NULL THEN DATEDIFF(date, earliest_tirzepatide_date)  / 30.0
      WHEN med_group = 'tir'  AND earliest_metformin_date    IS NOT NULL AND earliest_tirzepatide_date  IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sema' AND earliest_metformin_date    IS NOT NULL AND earliest_semaglutide_date IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sglt' AND earliest_metformin_date    IS NOT NULL AND earliest_SGLT_2_date      IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sema' AND earliest_semaglutide_date  IS NOT NULL THEN DATEDIFF(date, earliest_semaglutide_date) / 30.0
      WHEN med_group = 'sglt' AND earliest_SGLT_2_date       IS NOT NULL THEN DATEDIFF(date, earliest_SGLT_2_date)      / 30.0
      ELSE NULL
    END AS relative_time
  FROM with_covid_status
),

updated_med_group AS (
  SELECT *,
    CASE
      WHEN med_group = 'tir'  AND earliest_tirzepatide_date IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      WHEN med_group = 'sema' AND earliest_semaglutide_date IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      WHEN med_group = 'sglt' AND earliest_SGLT_2_date      IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      ELSE med_group
    END AS med_group_final
  FROM with_relative_time
)

SELECT 
  person_id,
  avg_weight,
  COVID_status,
  relative_time,
  subclass,
  med_group_final
FROM updated_med_group
WHERE relative_time BETWEEN -12 AND 12;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.de8997be-72fc-45d1-a6a5-2deaf0067563"),
    data_female_nonhiv_sql=Input(rid="ri.foundry.main.dataset.b0e2960a-ef4a-4e5a-9401-7d978f62f614")
)
WITH base_data AS (
  SELECT *
  FROM data_female_nonhiv_sql
  WHERE avg_weight IS NOT NULL
),

with_covid_status AS (
  SELECT *,
    CASE
      WHEN COVID_first_poslab_or_diagnosis_date IS NULL THEN 'before_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_tirzepatide_date
      THEN 'after_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_tirzepatide_date
      THEN 'before_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_semaglutide_date
      THEN 'after_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_semaglutide_date
      THEN 'before_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_SGLT_2_date
      THEN 'after_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_SGLT_2_date
      THEN 'before_covid'

      ELSE NULL
    END AS COVID_status
  FROM base_data
),

with_relative_time AS (
  SELECT *,
    CASE
      WHEN med_group = 'tir'  AND earliest_tirzepatide_date  IS NOT NULL THEN DATEDIFF(date, earliest_tirzepatide_date)  / 30.0
      WHEN med_group = 'tir'  AND earliest_metformin_date    IS NOT NULL AND earliest_tirzepatide_date  IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sema' AND earliest_metformin_date    IS NOT NULL AND earliest_semaglutide_date IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sglt' AND earliest_metformin_date    IS NOT NULL AND earliest_SGLT_2_date      IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sema' AND earliest_semaglutide_date  IS NOT NULL THEN DATEDIFF(date, earliest_semaglutide_date) / 30.0
      WHEN med_group = 'sglt' AND earliest_SGLT_2_date       IS NOT NULL THEN DATEDIFF(date, earliest_SGLT_2_date)      / 30.0
      ELSE NULL
    END AS relative_time
  FROM with_covid_status
),

updated_med_group AS (
  SELECT *,
    CASE
      WHEN med_group = 'tir'  AND earliest_tirzepatide_date IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      WHEN med_group = 'sema' AND earliest_semaglutide_date IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      WHEN med_group = 'sglt' AND earliest_SGLT_2_date      IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      ELSE med_group
    END AS med_group_final
  FROM with_relative_time
)

SELECT 
  person_id,
  avg_weight,
  COVID_status,
  relative_time,
  subclass,
  med_group_final
FROM updated_med_group
WHERE relative_time BETWEEN -12 AND 12;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.8df911be-81d6-4aa7-81d1-c0dd00bc527b"),
    data_male_hiv_sql=Input(rid="ri.foundry.main.dataset.6382bb8a-d01f-4036-9d04-77382cda4255")
)
WITH base_data AS (
  SELECT *
  FROM data_male_hiv_sql
  WHERE avg_weight IS NOT NULL
),

with_covid_status AS (
  SELECT *,
    CASE
      WHEN COVID_first_poslab_or_diagnosis_date IS NULL THEN 'before_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_tirzepatide_date
      THEN 'after_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_tirzepatide_date
      THEN 'before_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_semaglutide_date
      THEN 'after_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_semaglutide_date
      THEN 'before_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_SGLT_2_date
      THEN 'after_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_SGLT_2_date
      THEN 'before_covid'

      ELSE NULL
    END AS COVID_status
  FROM base_data
),

with_relative_time AS (
  SELECT *,
    CASE
      WHEN med_group = 'tir'  AND earliest_tirzepatide_date  IS NOT NULL THEN DATEDIFF(date, earliest_tirzepatide_date)  / 30.0
      WHEN med_group = 'tir'  AND earliest_metformin_date    IS NOT NULL AND earliest_tirzepatide_date  IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sema' AND earliest_metformin_date    IS NOT NULL AND earliest_semaglutide_date IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sglt' AND earliest_metformin_date    IS NOT NULL AND earliest_SGLT_2_date      IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sema' AND earliest_semaglutide_date  IS NOT NULL THEN DATEDIFF(date, earliest_semaglutide_date) / 30.0
      WHEN med_group = 'sglt' AND earliest_SGLT_2_date       IS NOT NULL THEN DATEDIFF(date, earliest_SGLT_2_date)      / 30.0
      ELSE NULL
    END AS relative_time
  FROM with_covid_status
),

updated_med_group AS (
  SELECT *,
    CASE
      WHEN med_group = 'tir'  AND earliest_tirzepatide_date IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      WHEN med_group = 'sema' AND earliest_semaglutide_date IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      WHEN med_group = 'sglt' AND earliest_SGLT_2_date      IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      ELSE med_group
    END AS med_group_final
  FROM with_relative_time
)

SELECT 
  person_id,
  avg_weight,
  COVID_status,
  relative_time,
  subclass,
  med_group_final
FROM updated_med_group
WHERE relative_time BETWEEN -12 AND 12;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.717c9d6a-c5d7-4fa9-8591-ceea0ab9dbf7"),
    data_male_nonhiv_sql=Input(rid="ri.foundry.main.dataset.ff6b70f3-84a2-46c8-a516-185743adf1c5")
)
WITH base_data AS (
  SELECT *
  FROM data_male_nonhiv_sql
  WHERE avg_weight IS NOT NULL
),

with_covid_status AS (
  SELECT *,
    CASE
      WHEN COVID_first_poslab_or_diagnosis_date IS NULL THEN 'before_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_tirzepatide_date
      THEN 'after_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_tirzepatide_date
      THEN 'before_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_semaglutide_date
      THEN 'after_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_semaglutide_date
      THEN 'before_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_SGLT_2_date
      THEN 'after_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_SGLT_2_date
      THEN 'before_covid'

      ELSE NULL
    END AS COVID_status
  FROM base_data
),

with_relative_time AS (
  SELECT *,
    CASE
      WHEN med_group = 'tir'  AND earliest_tirzepatide_date  IS NOT NULL THEN DATEDIFF(date, earliest_tirzepatide_date)  / 30.0
      WHEN med_group = 'tir'  AND earliest_metformin_date    IS NOT NULL AND earliest_tirzepatide_date  IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sema' AND earliest_metformin_date    IS NOT NULL AND earliest_semaglutide_date IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sglt' AND earliest_metformin_date    IS NOT NULL AND earliest_SGLT_2_date      IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sema' AND earliest_semaglutide_date  IS NOT NULL THEN DATEDIFF(date, earliest_semaglutide_date) / 30.0
      WHEN med_group = 'sglt' AND earliest_SGLT_2_date       IS NOT NULL THEN DATEDIFF(date, earliest_SGLT_2_date)      / 30.0
      ELSE NULL
    END AS relative_time
  FROM with_covid_status
),

updated_med_group AS (
  SELECT *,
    CASE
      WHEN med_group = 'tir'  AND earliest_tirzepatide_date IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      WHEN med_group = 'sema' AND earliest_semaglutide_date IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      WHEN med_group = 'sglt' AND earliest_SGLT_2_date      IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      ELSE med_group
    END AS med_group_final
  FROM with_relative_time
)

SELECT 
  person_id,
  avg_weight,
  COVID_status,
  relative_time,
  subclass,
  med_group_final
FROM updated_med_group
WHERE relative_time BETWEEN -12 AND 12;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.34ffb7a2-e2d8-4ef7-a549-58e900fb90f9"),
    data_full_sql_nd=Input(rid="ri.foundry.main.dataset.31afa71b-9ec0-4e09-8194-6d279b4cedd7")
)
WITH base_data AS (
  SELECT *
  FROM data_full_sql_nd
  WHERE avg_weight IS NOT NULL
),

with_covid_status AS (
  SELECT *,
    CASE
      WHEN COVID_first_poslab_or_diagnosis_date IS NULL THEN 'before_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_metformin_date
      THEN 'after_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_metformin_date
      THEN 'before_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_tirzepatide_date
      THEN 'after_covid'

      WHEN med_group = 'tir'
        AND earliest_tirzepatide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_tirzepatide_date
      THEN 'before_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_semaglutide_date
      THEN 'after_covid'

      WHEN med_group = 'sema'
        AND earliest_semaglutide_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_semaglutide_date
      THEN 'before_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date <= earliest_SGLT_2_date
      THEN 'after_covid'

      WHEN med_group = 'sglt'
        AND earliest_SGLT_2_date IS NOT NULL
        AND COVID_first_poslab_or_diagnosis_date > earliest_SGLT_2_date
      THEN 'before_covid'

      ELSE NULL
    END AS COVID_status
  FROM base_data
),

with_relative_time AS (
  SELECT *,
    CASE
      WHEN med_group = 'tir'  AND earliest_tirzepatide_date  IS NOT NULL THEN DATEDIFF(date, earliest_tirzepatide_date)  / 30.0
      WHEN med_group = 'tir'  AND earliest_metformin_date    IS NOT NULL AND earliest_tirzepatide_date  IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sema' AND earliest_metformin_date    IS NOT NULL AND earliest_semaglutide_date IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sglt' AND earliest_metformin_date    IS NOT NULL AND earliest_SGLT_2_date      IS NULL THEN DATEDIFF(date, earliest_metformin_date) / 30.0
      WHEN med_group = 'sema' AND earliest_semaglutide_date  IS NOT NULL THEN DATEDIFF(date, earliest_semaglutide_date) / 30.0
      WHEN med_group = 'sglt' AND earliest_SGLT_2_date       IS NOT NULL THEN DATEDIFF(date, earliest_SGLT_2_date)      / 30.0
      ELSE NULL
    END AS relative_time
  FROM with_covid_status
),

updated_med_group AS (
  SELECT *,
    CASE
      WHEN med_group = 'tir'  AND earliest_tirzepatide_date IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      WHEN med_group = 'sema' AND earliest_semaglutide_date IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      WHEN med_group = 'sglt' AND earliest_SGLT_2_date      IS NULL AND earliest_metformin_date IS NOT NULL THEN 'met'
      ELSE med_group
    END AS med_group_final
  FROM with_relative_time
)

SELECT 
  person_id,
  avg_weight,
  COVID_status,
  relative_time,
  subclass,
  med_group_final
FROM updated_med_group
WHERE relative_time BETWEEN -12 AND 12;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.02e698fa-8dc5-40ba-a9ba-92d40581a342"),
    Height_weight_bmi_long_nd=Input(rid="ri.foundry.main.dataset.27152617-ac6d-443a-9c6e-287cce236f66"),
    prop_score_sema_met_controlled_covid_nd=Input(rid="ri.foundry.main.dataset.81ab969a-43f6-40ea-8eea-a7b01e025253")
)
SELECT
  p.person_id,
  v.date,
  v.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_semaglutide_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_sema_met_controlled_covid_nd AS p
LEFT JOIN Height_weight_bmi_long_nd AS v
  ON v.person_id = p.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.5c1336b5-670b-4c7e-a394-7044ba5a2f7a"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_tir_controlled_covid_hivN=Input(rid="ri.foundry.main.dataset.43ef3152-d0c3-4beb-b12a-d1ba2f135db3")
)
SELECT 
    p.person_id,
    h.date,
    h.avg_weight,
    p.med,
    p.earliest_semaglutide_date,
    p.earliest_tirzepatide_date,
    p.subclass,
    p.COVID_first_poslab_or_diagnosis_date,
    p.sex,
    p.ANY_HIV

FROM prop_score_sema_tir_controlled_covid_hivN AS p
LEFT JOIN Height_weight_bmi_long AS h
    ON p.person_id = h.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.81a3df82-28b8-4a56-ad17-e3763c94caad"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_tir_controlled_covid_hivP=Input(rid="ri.foundry.main.dataset.76527b66-9e71-4db7-b882-25b9a2d9a808")
)
SELECT 
    p.person_id,
    h.date,
    h.avg_weight,
    p.med,
    p.earliest_semaglutide_date,
    p.earliest_tirzepatide_date,
    p.subclass,
    p.COVID_first_poslab_or_diagnosis_date,
    p.sex,
    p.ANY_HIV

FROM prop_score_sema_tir_controlled_covid_hivP AS p
LEFT JOIN Height_weight_bmi_long AS h
    ON p.person_id = h.person_id;

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.25156821-e976-460b-b326-f65a62a5e68d"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    Sema_nr=Input(rid="ri.foundry.main.dataset.00d4f203-f402-4e75-8960-dd5110faaa99")
)
SELECT
  h.person_id,
  h.date,
  w.earliest_semaglutide_date AS start_date,
  h.avg_weight,
DATEDIFF(h.date, w.earliest_semaglutide_date) AS days_from_start
FROM Height_weight_bmi_long h
JOIN Sema_nr w ON h.person_id = w.person_id
WHERE h.avg_weight IS NOT NULL
  AND w.earliest_semaglutide_date IS NOT NULL

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.8de093d9-0fd0-41d6-bd3a-07242c4a05a1"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    Sglt_nr=Input(rid="ri.foundry.main.dataset.6894d2a2-73a4-4da6-8c4d-d388e8286cce")
)
SELECT
  h.person_id,
  h.date,
  w.earliest_SGLT_2_date AS start_date,
  h.avg_weight,
DATEDIFF(h.date, w.earliest_SGLT_2_date) AS days_from_start
FROM Height_weight_bmi_long h
JOIN Sglt_nr w ON h.person_id = w.person_id
WHERE h.avg_weight IS NOT NULL
  AND w.earliest_SGLT_2_date IS NOT NULL

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.1682ff0d-f5e6-426a-9e5f-3f66c4403fe5"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    Tir_nr=Input(rid="ri.foundry.main.dataset.9abfb9fb-b17c-4611-91f8-49e9fc377b3e")
)
SELECT
  h.person_id,
  h.date,
  w.earliest_tirzepatide_date AS start_date,
  h.avg_weight,
DATEDIFF(h.date, w.earliest_tirzepatide_date) AS days_from_start
FROM Height_weight_bmi_long h
JOIN Tir_nr w ON h.person_id = w.person_id
WHERE h.avg_weight IS NOT NULL
  AND w.earliest_tirzepatide_date IS NOT NULL

@transform_pandas(
    Output(rid="ri.vector.main.execute.4a07c275-5539-469d-8abd-26ffd9f4f8a8"),
    prop_score_sema_met_controlled_covid_female_nonhiv=Input(rid="ri.foundry.main.dataset.1c4ca3c4-559f-45a7-a15d-93594a95677b")
)
SELECT *
FROM prop_score_sema_met_controlled_covid_female_nonhiv
SELECT
  p.person_id,
  h.date,
  h.avg_weight,
  p.med,
  p.earliest_metformin_date,
  p.earliest_semaglutide_date,
  p.subclass,
  p.COVID_first_poslab_or_diagnosis_date,
  p.sex,
  p.ANY_HIV
FROM prop_score_sema_met_controlled_covid_female_hiv AS p
LEFT JOIN Height_weight_bmi_long AS h
  ON h.person_id = p.person_id;

