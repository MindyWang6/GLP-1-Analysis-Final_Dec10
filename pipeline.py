

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.8b1c64a7-c082-47e8-bd45-d4246d387344"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_met_controlled_covid=Input(rid="ri.foundry.main.dataset.23198caf-3d7b-45f1-ba52-e798d3bafbfc")
)
def Prop_score_sema_met_controlled_covid_data_v0( Height_weight_bmi_long, prop_score_sema_met_controlled_covid):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sema_met_controlled_covid = prop_score_sema_met_controlled_covid.join(dat_visit_date, on="person_id", how="left")
    
    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_semaglutide_date","subclass","COVID_first_poslab_or_diagnosis_date","sex","ANY_HIV"]

    prop_score_sema_met_controlled_covid = prop_score_sema_met_controlled_covid[selected_columns]

    return (prop_score_sema_met_controlled_covid)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.68995c1b-4705-45fc-87f8-a5407142a619"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_met_controlled_covid_female_hiv=Input(rid="ri.foundry.main.dataset.cfd2c649-4d0a-4056-b965-35d535b5af55")
)
def Prop_score_sema_met_controlled_covid_female_hiv_data_v0( Height_weight_bmi_long, prop_score_sema_met_controlled_covid_female_hiv):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sema_met_controlled_covid_female_hiv = prop_score_sema_met_controlled_covid_female_hiv.join(dat_visit_date, on="person_id", how="left")
    
    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_semaglutide_date","subclass","COVID_first_poslab_or_diagnosis_date"]

    prop_score_sema_met_controlled_covid_female_hiv = prop_score_sema_met_controlled_covid_female_hiv[selected_columns]

    return (prop_score_sema_met_controlled_covid_female_hiv)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.b155622f-8f58-465d-b339-82cc9282e4b5"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_met_controlled_covid_female_nonhiv=Input(rid="ri.foundry.main.dataset.1c4ca3c4-559f-45a7-a15d-93594a95677b")
)
def Prop_score_sema_met_controlled_covid_female_nonhiv_data_v0( Height_weight_bmi_long, prop_score_sema_met_controlled_covid_female_nonhiv):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sema_met_controlled_covid_female_nonhiv = prop_score_sema_met_controlled_covid_female_nonhiv.join(dat_visit_date, on="person_id", how="left")
    
    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_semaglutide_date","subclass","COVID_first_poslab_or_diagnosis_date"]

    prop_score_sema_met_controlled_covid_female_nonhiv = prop_score_sema_met_controlled_covid_female_nonhiv[selected_columns]

    return (prop_score_sema_met_controlled_covid_female_nonhiv)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.481018b2-1255-4922-b53b-086ac4865ff8"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_met_controlled_covid_male_hiv=Input(rid="ri.foundry.main.dataset.21a5b5cd-9580-4a1b-b25b-81ec5092caeb")
)
def Prop_score_sema_met_controlled_covid_male_hiv_data_v0( Height_weight_bmi_long, prop_score_sema_met_controlled_covid_male_hiv):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sema_met_controlled_covid_male_hiv = prop_score_sema_met_controlled_covid_male_hiv.join(dat_visit_date, on="person_id", how="left")
    
    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_semaglutide_date","subclass","COVID_first_poslab_or_diagnosis_date"]

    prop_score_sema_met_controlled_covid_male_hiv = prop_score_sema_met_controlled_covid_male_hiv[selected_columns]

    return (prop_score_sema_met_controlled_covid_male_hiv)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.8c76f15d-9539-4d0b-a938-58e7e80d45e0"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_met_controlled_covid_male_nonhiv=Input(rid="ri.foundry.main.dataset.221d2b79-3b69-4bf1-8ec1-77cc6d049cb7")
)
def Prop_score_sema_met_controlled_covid_male_nonhiv_data_v0( Height_weight_bmi_long, prop_score_sema_met_controlled_covid_male_nonhiv):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sema_met_controlled_covid_male_nonhiv = prop_score_sema_met_controlled_covid_male_nonhiv.join(dat_visit_date, on="person_id", how="left")
    
    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_semaglutide_date","subclass","COVID_first_poslab_or_diagnosis_date"]

    prop_score_sema_met_controlled_covid_male_nonhiv = prop_score_sema_met_controlled_covid_male_nonhiv[selected_columns]

    return (prop_score_sema_met_controlled_covid_male_nonhiv)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.04351d5b-5303-4f1f-b388-598ebfce7c46"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sglt_met_controlled_covid_female_hiv=Input(rid="ri.foundry.main.dataset.f0721190-30c9-4553-abbb-d4f1d2f8563c")
)
def Prop_score_sglt_met_controlled_covid_female_hiv_data_v0( Height_weight_bmi_long, prop_score_sglt_met_controlled_covid_female_hiv):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sglt_met_controlled_covid_female_hiv = prop_score_sglt_met_controlled_covid_female_hiv.join(dat_visit_date, on="person_id", how="left")

    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_SGLT_2_date","subclass","COVID_first_poslab_or_diagnosis_date"]

    prop_score_sglt_met_controlled_covid_female_hiv = prop_score_sglt_met_controlled_covid_female_hiv[selected_columns]

    return (prop_score_sglt_met_controlled_covid_female_hiv)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.e8e1b42a-3078-4dcf-b51b-a45748112039"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sglt_met_controlled_covid_female_nonhiv=Input(rid="ri.foundry.main.dataset.87615c8b-52ba-4601-9942-fd38f96be43b")
)
def Prop_score_sglt_met_controlled_covid_female_nonhiv_data_v0( Height_weight_bmi_long, prop_score_sglt_met_controlled_covid_female_nonhiv):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sglt_met_controlled_covid_female_nonhiv = prop_score_sglt_met_controlled_covid_female_nonhiv.join(dat_visit_date, on="person_id", how="left")

    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_SGLT_2_date","subclass","COVID_first_poslab_or_diagnosis_date"]

    prop_score_sglt_met_controlled_covid_female_nonhiv = prop_score_sglt_met_controlled_covid_female_nonhiv[selected_columns]

    return (prop_score_sglt_met_controlled_covid_female_nonhiv)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.2ceb37e9-c55d-4cd2-85e3-93542e8a12a0"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sglt_met_controlled_covid_male_hiv=Input(rid="ri.foundry.main.dataset.3bae4908-01d2-40ba-bef3-e1754a14caec")
)
def Prop_score_sglt_met_controlled_covid_male_hiv_data_v0( Height_weight_bmi_long, prop_score_sglt_met_controlled_covid_male_hiv):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sglt_met_controlled_covid_male_hiv = prop_score_sglt_met_controlled_covid_male_hiv.join(dat_visit_date, on="person_id", how="left")

    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_SGLT_2_date","subclass","COVID_first_poslab_or_diagnosis_date"]

    prop_score_sglt_met_controlled_covid_male_hiv = prop_score_sglt_met_controlled_covid_male_hiv[selected_columns]

    return (prop_score_sglt_met_controlled_covid_male_hiv)    

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.78e5dcd5-9959-4c3a-9f05-8d2ce6c2ce5a"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sglt_met_controlled_covid_male_nonhiv=Input(rid="ri.foundry.main.dataset.de205bff-bc47-4f44-9e26-ff7a48a23359")
)
def Prop_score_sglt_met_controlled_covid_male_nonhiv_data_v0( Height_weight_bmi_long, prop_score_sglt_met_controlled_covid_male_nonhiv):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sglt_met_controlled_covid_male_nonhiv = prop_score_sglt_met_controlled_covid_male_nonhiv.join(dat_visit_date, on="person_id", how="left")

    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_SGLT_2_date","subclass","COVID_first_poslab_or_diagnosis_date"]

    prop_score_sglt_met_controlled_covid_male_nonhiv = prop_score_sglt_met_controlled_covid_male_nonhiv[selected_columns]

    return (prop_score_sglt_met_controlled_covid_male_nonhiv)    

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.5a474a3b-a94c-40ad-9261-11ffab3f50b1"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_tir_met_controlled_covid_female_hiv=Input(rid="ri.foundry.main.dataset.6f46f167-f33b-4c31-8b04-af4d690d91cc")
)
def Prop_score_tir_met_controlled_covid_female_hiv_data_v0( Height_weight_bmi_long, prop_score_tir_met_controlled_covid_female_hiv):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_tir_met_controlled_covid_female_hiv = prop_score_tir_met_controlled_covid_female_hiv.join(dat_visit_date, on="person_id", how="left")

    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_tirzepatide_date","subclass","COVID_first_poslab_or_diagnosis_date"]
    
    prop_score_tir_met_controlled_covid_female_hiv = prop_score_tir_met_controlled_covid_female_hiv[selected_columns]

    return (prop_score_tir_met_controlled_covid_female_hiv)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.42fbb23b-4fe2-42ff-9600-c2c96d62695d"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_tir_met_controlled_covid_female_nonhiv=Input(rid="ri.foundry.main.dataset.ad97f3b6-5a5b-43b2-b9d1-c665a33b8fa9")
)
def Prop_score_tir_met_controlled_covid_female_nonhiv_data_v0( Height_weight_bmi_long, prop_score_tir_met_controlled_covid_female_nonhiv):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_tir_met_controlled_covid_female_nonhiv = prop_score_tir_met_controlled_covid_female_nonhiv.join(dat_visit_date, on="person_id", how="left")

    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_tirzepatide_date","subclass","COVID_first_poslab_or_diagnosis_date"]
    
    prop_score_tir_met_controlled_covid_female_nonhiv = prop_score_tir_met_controlled_covid_female_nonhiv[selected_columns]

    return (prop_score_tir_met_controlled_covid_female_nonhiv)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.80238334-d331-44fb-8ca7-f188cb602616"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_tir_met_controlled_covid_male_hiv=Input(rid="ri.foundry.main.dataset.bfe9064d-af8b-4dbd-a169-91e90c09d950")
)
def Prop_score_tir_met_controlled_covid_male_hiv_data_v0( Height_weight_bmi_long, prop_score_tir_met_controlled_covid_male_hiv):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_tir_met_controlled_covid_male_hiv = prop_score_tir_met_controlled_covid_male_hiv.join(dat_visit_date, on="person_id", how="left")

    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_tirzepatide_date","subclass","COVID_first_poslab_or_diagnosis_date"]
    
    prop_score_tir_met_controlled_covid_male_hiv = prop_score_tir_met_controlled_covid_male_hiv[selected_columns]

    return (prop_score_tir_met_controlled_covid_male_hiv)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.8c71f158-3b6f-4e39-b2ee-e5eed3ba9b86"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    dat_full=Input(rid="ri.foundry.main.dataset.e613c816-038c-4d3d-9f6f-f705d5c36846")
)
def final_data(dat_full, Height_weight_bmi_long):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    dat_full = dat_full.join(dat_visit_date, on="person_id", how="left")

    return (dat_full)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.f80da6bb-ef5f-43ff-b564-396e4aadc4ea"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_met=Input(rid="ri.foundry.main.dataset.11725f3e-7071-480a-a411-021393af2a3b")
)
def prop_score_sema_met_data( Height_weight_bmi_long, prop_score_sema_met):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sema_met = prop_score_sema_met.join(dat_visit_date, on="person_id", how="left")

    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_semaglutide_date","subclass","COVID_first_poslab_or_diagnosis_date"]

    prop_score_sema_met = prop_score_sema_met[selected_columns]

    return (prop_score_sema_met)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.b2feedc7-35db-4b6c-9f7c-d0e028034d72"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_met_female_hivN=Input(rid="ri.foundry.main.dataset.26dd51c1-4fc8-42a4-9fc1-f1a5d63fda2d")
)
def prop_score_sema_met_female_hivN_data(Height_weight_bmi_long, prop_score_sema_met_female_hivN):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sema_met_female_hivN = prop_score_sema_met_female_hivN.join(dat_visit_date, on="person_id", how="left")

    return (prop_score_sema_met_female_hivN)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.86e58c66-db76-436b-8d58-9df7a1ff1515"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_met_female_hivP=Input(rid="ri.foundry.main.dataset.8bca61ec-1729-4ca9-bad0-fae6f6536cb8")
)
def prop_score_sema_met_female_hivP_data(Height_weight_bmi_long, prop_score_sema_met_female_hivP):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sema_met_female_hivP = prop_score_sema_met_female_hivP.join(dat_visit_date, on="person_id", how="left")

    return (prop_score_sema_met_female_hivP)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.4da9605a-2784-47f6-aa45-9ac6b823d1bb"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_met_male_hivN=Input(rid="ri.foundry.main.dataset.6fd4f0ce-969a-4b41-b9ba-e3b1065e280e")
)
def prop_score_sema_met_male_hivN_data(Height_weight_bmi_long, prop_score_sema_met_male_hivN):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sema_met_male_hivN = prop_score_sema_met_male_hivN.join(dat_visit_date, on="person_id", how="left")

    return (prop_score_sema_met_male_hivN)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.12d44a1d-5e1d-499c-856a-c208de4a30db"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sema_met_male_hivP=Input(rid="ri.foundry.main.dataset.5aad3e8a-bdfa-47e3-a59f-86d54ebca600")
)
def prop_score_sema_met_male_hivP_data(Height_weight_bmi_long, prop_score_sema_met_male_hivP):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sema_met_male_hivP = prop_score_sema_met_male_hivP.join(dat_visit_date, on="person_id", how="left")

    return (prop_score_sema_met_male_hivP)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.1be6d419-daff-43ba-9d05-8119233c52cc"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sglt_met_controlled_covid=Input(rid="ri.foundry.main.dataset.b0124de0-8cae-4921-8be0-90db9d492dd8")
)
def prop_score_sglt_met_controlled_covid_data( Height_weight_bmi_long, prop_score_sglt_met_controlled_covid):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sglt_met_controlled_covid = prop_score_sglt_met_controlled_covid.join(dat_visit_date, on="person_id", how="left")

    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_SGLT_2_date","subclass","COVID_first_poslab_or_diagnosis_date","sex","ANY_HIV"]

    prop_score_sglt_met_controlled_covid = prop_score_sglt_met_controlled_covid[selected_columns]

    return (prop_score_sglt_met_controlled_covid)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.48e625e1-26ac-4a86-9330-5095859ad6e2"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sglt_met=Input(rid="ri.foundry.main.dataset.d524dcb1-12ab-4d22-a7da-c8071eb3a3cc")
)
def prop_score_sglt_met_data( Height_weight_bmi_long, prop_score_sglt_met):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sglt_met = prop_score_sglt_met.join(dat_visit_date, on="person_id", how="left")

    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_SGLT_2_date","subclass","COVID_first_poslab_or_diagnosis_date"]

    prop_score_sglt_met = prop_score_sglt_met[selected_columns]

    return (prop_score_sglt_met)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.da794c51-f5b1-4da2-9022-8914b8840909"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sglt_met_female_hivN=Input(rid="ri.foundry.main.dataset.a603850c-064f-4787-851f-1690a93a9576")
)
def prop_score_sglt_met_female_hivN_data(Height_weight_bmi_long, prop_score_sglt_met_female_hivN):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sglt_met_female_hivN = prop_score_sglt_met_female_hivN.join(dat_visit_date, on="person_id", how="left")

    return (prop_score_sglt_met_female_hivN)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.53d7bbfe-06b6-4177-aac4-de984c49cbfa"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sglt_met_female_hivP=Input(rid="ri.foundry.main.dataset.8d7b7739-e9ba-4bf9-8f81-3204a7f9c7b4")
)
def prop_score_sglt_met_female_hivP_data(Height_weight_bmi_long, prop_score_sglt_met_female_hivP):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sglt_met_female_hivP = prop_score_sglt_met_female_hivP.join(dat_visit_date, on="person_id", how="left")

    return (prop_score_sglt_met_female_hivP)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.152ae389-c52c-4e6c-a194-0693fc845220"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sglt_met_male_hivN=Input(rid="ri.foundry.main.dataset.091d0a48-706f-41a3-8232-b9e99c317286")
)
def prop_score_sglt_met_male_hivN_data(Height_weight_bmi_long, prop_score_sglt_met_male_hivN):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sglt_met_male_hivN = prop_score_sglt_met_male_hivN.join(dat_visit_date, on="person_id", how="left")

    return (prop_score_sglt_met_male_hivN)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.6c3d5967-e226-4050-8c5d-fc6401b63018"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_sglt_met_male_hivP=Input(rid="ri.foundry.main.dataset.37830505-7368-4750-9567-7aef262b33e1")
)
def prop_score_sglt_met_male_hivP_data(Height_weight_bmi_long, prop_score_sglt_met_male_hivP):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_sglt_met_male_hivP = prop_score_sglt_met_male_hivP.join(dat_visit_date, on="person_id", how="left")

    return (prop_score_sglt_met_male_hivP)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.f189e37a-f4ab-4cff-a7cd-0e69df5a4a0c"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_tir_met_controlled_covid_male_nonhiv=Input(rid="ri.foundry.main.dataset.e54c8a87-84b6-4612-a672-ab52fbe199be")
)
def prop_score_tir_met_controlled_covid_male_nonhiv_data( Height_weight_bmi_long, prop_score_tir_met_controlled_covid_male_nonhiv):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_tir_met_controlled_covid_male_nonhiv = prop_score_tir_met_controlled_covid_male_nonhiv.join(dat_visit_date, on="person_id", how="left")

    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_tirzepatide_date","subclass","COVID_first_poslab_or_diagnosis_date"]
    
    prop_score_tir_met_controlled_covid_male_nonhiv = prop_score_tir_met_controlled_covid_male_nonhiv[selected_columns]

    return (prop_score_tir_met_controlled_covid_male_nonhiv)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.4380b7cd-031f-41eb-b756-f542777cb4c1"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_tir_met_controlled_covid=Input(rid="ri.foundry.main.dataset.3716c60a-1e8a-4e0f-8fcc-c8b6f1c56289")
)
def prop_score_tir_met_controlled_covid_v0( Height_weight_bmi_long, prop_score_tir_met_controlled_covid):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_tir_met_controlled_covid = prop_score_tir_met_controlled_covid.join(dat_visit_date, on="person_id", how="left")

    selected_columns = ["person_id", "date", "avg_weight","med","earliest_metformin_date","earliest_tirzepatide_date","subclass","COVID_first_poslab_or_diagnosis_date","sex","ANY_HIV"]
    
    prop_score_tir_met_controlled_covid = prop_score_tir_met_controlled_covid[selected_columns]

    return (prop_score_tir_met_controlled_covid)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.ce371779-d815-4a32-a4ae-bb168518f19f"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_tir_met=Input(rid="ri.foundry.main.dataset.83520088-767b-4dd5-9c68-7a25113c692f")
)
def prop_score_tir_met_data( Height_weight_bmi_long, prop_score_tir_met):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_tir_met = prop_score_tir_met.join(dat_visit_date, on="person_id", how="left")

    return (prop_score_tir_met)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.6a685889-efe6-4f77-b96a-62756685f4aa"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_tir_met_female_hivN=Input(rid="ri.foundry.main.dataset.f7bbff0b-a993-4e53-af99-115508ef18e9")
)
def prop_score_tir_met_female_hivN_data(Height_weight_bmi_long, prop_score_tir_met_female_hivN):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_tir_met_female_hivN = prop_score_tir_met_female_hivN.join(dat_visit_date, on="person_id", how="left")

    return (prop_score_tir_met_female_hivN)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.27446357-434c-4195-bb3e-5ef54a80f81d"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_tir_met_female_hivP=Input(rid="ri.foundry.main.dataset.793abcae-4d89-4c02-86ad-73f136579606")
)
def prop_score_tir_met_female_hivP_data(Height_weight_bmi_long, prop_score_tir_met_female_hivP):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_tir_met_female_hivP = prop_score_tir_met_female_hivP.join(dat_visit_date, on="person_id", how="left")

    return (prop_score_tir_met_female_hivP)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.3b99dc79-6da7-4d96-a590-13b16bb07578"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_tir_met_male_hivN=Input(rid="ri.foundry.main.dataset.e784b0fd-6942-4e3b-8cdc-e64d0a0333ca")
)
def prop_score_tir_met_male_hivN_data(Height_weight_bmi_long, prop_score_tir_met_male_hivN):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_tir_met_male_hivN = prop_score_tir_met_male_hivN.join(dat_visit_date, on="person_id", how="left")

    return (prop_score_tir_met_male_hivN)

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.db8f8ff1-69cf-493e-828d-eb4bd7450ff4"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    prop_score_tir_met_male_hivP=Input(rid="ri.foundry.main.dataset.b524071d-0dbd-4cec-ab06-13bbafba1de7")
)
def prop_score_tir_met_male_hivP_data(Height_weight_bmi_long, prop_score_tir_met_male_hivP):
    dat_visit_date = Height_weight_bmi_long

    import pandas as pd
    
    prop_score_tir_met_male_hivP = prop_score_tir_met_male_hivP.join(dat_visit_date, on="person_id", how="left")

    return (prop_score_tir_met_male_hivP)

