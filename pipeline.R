

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.b41795db-7472-4b88-9932-3a8448827944"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
Summary_statistics <- function(Wide_main_dataset) {

med_columns <- c("earliest_tirzepatide_date", 
                 "earliest_semaglutide_date", 
                 "earliest_metformin_date", 
                 "earliest_SGLT_2_date")

# Check if all required columns exist
missing_cols <- setdiff(med_columns, colnames(Wide_main_dataset))

if (length(missing_cols) > 0) {
    stop(paste("Missing columns:", paste(missing_cols, collapse = ", ")))
}

# Total number of patients (each row is a patient)
total_people <- nrow(Wide_main_dataset)

# Count the number of people with a non-null date for each medication
med_counts_per_drug <- sapply(med_columns, function(col) sum(!is.na(Wide_main_dataset[[col]])))

# Count how many people have more than 1 non-null date (meaning they took more than 1 medication)
# This works because each date column is only populated if the patient took the drug.
med_counts <- rowSums(!is.na(Wide_main_dataset[, med_columns, drop = FALSE]))

more_than_one_med <- sum(med_counts > 1)

# Create a summary table
summary_df <- data.frame(
    Category = c("Total People", 
                 "Tirzepatide Users", 
                 "Semaglutide Users", 
                 "Metformin Users", 
                 "SGLT2 Users", 
                 "People with >1 Medication"),
    Count = c(total_people, 
              med_counts_per_drug["earliest_tirzepatide_date"],
              med_counts_per_drug["earliest_semaglutide_date"],
              med_counts_per_drug["earliest_metformin_date"],
              med_counts_per_drug["earliest_SGLT_2_date"],
              more_than_one_med)
)

# Print the summary
return(summary_df)

}

@transform_pandas(
    Output(rid="ri.vector.main.execute.10c97fdd-035d-4510-a947-2b2a29200a2d")
)
unnamed <- function() {
    
}

