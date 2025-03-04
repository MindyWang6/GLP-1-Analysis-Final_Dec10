

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.b41795db-7472-4b88-9932-3a8448827944"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
Summary_statistics <- function(Wide_main_dataset) {
# Total number of people
total_people <- nrow(Wide_main_dataset)

# Count for each medication
tirzepatide_users <- sum(!is.na(Wide_main_dataset$earliest_tirzepatide_date))
semaglutide_users <- sum(!is.na(Wide_main_dataset$earliest_semaglutide_date))
metformin_users <- sum(!is.na(Wide_main_dataset$earliest_metformin_date))
sglt2_users <- sum(!is.na(Wide_main_dataset$earliest_SGLT_2_date))

# Count people with more than 1 medication
med_counts <- rowSums(!is.na(Wide_main_dataset[, c("earliest_tirzepatide_date", 
                                     "earliest_semaglutide_date", 
                                     "earliest_metformin_date", 
                                     "earliest_SGLT_2_date"),
                                     drop = FALSE]))
more_than_one_med <- sum(med_counts > 1)

# Summarize
summary_df <- data.frame(
  Category = c("Total People", 
               "Tirzepatide Users", 
               "Semaglutide Users", 
               "Metformin Users", 
               "SGLT2 Users", 
               "People with >1 Medication"),
  Count = c(total_people, 
            tirzepatide_users, 
            semaglutide_users, 
            metformin_users, 
            sglt2_users, 
            more_than_one_med)
)

return(summary_df)
}

