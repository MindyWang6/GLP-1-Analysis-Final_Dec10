

@transform_pandas(
    Output(rid="ri.vector.main.execute.72d8a6d3-4ff4-4333-a59f-50005cef0c20"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    dat_full=Input(rid="ri.foundry.main.dataset.e613c816-038c-4d3d-9f6f-f705d5c36846")
)
def final_data(dat_full, Height_weight_bmi_long):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    dat_full = dat_full.join(dat_visit_date_male, on="person_id", how="left")

    return (dat_male_full)

