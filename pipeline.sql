

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.bcc51d21-8c42-4c74-8472-709eb1421c04"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab")
)
SELECT person_id, date
FROM Height_weight_bmi_long

