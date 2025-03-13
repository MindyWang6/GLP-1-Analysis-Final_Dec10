

@transform_pandas(
    Output(rid="ri.vector.main.execute.0bbfc6b9-d03a-4980-8cd9-b25351f9cb62"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab")
)
SELECT *
FROM Height_weight_bmi_long

