

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.b41795db-7472-4b88-9932-3a8448827944"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
summary_statistics <- function(Wide_main_dataset) {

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
    Output(rid="ri.foundry.main.dataset.475978ab-8d34-4631-aaac-c83c53a0562f"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
summary_statistics_by_HIV <- function(Wide_main_dataset) {

med_columns <- c("earliest_tirzepatide_date", 
                 "earliest_semaglutide_date", 
                 "earliest_metformin_date", 
                 "earliest_SGLT_2_date")

# Check if all required columns exist
required_columns <- c(med_columns, "ANY_HIV")
missing_cols <- setdiff(required_columns, colnames(Wide_main_dataset))

if (length(missing_cols) > 0) {
    stop(paste("Missing columns:", paste(missing_cols, collapse = ", ")))
}

# Ensure the dataset is not empty
if (nrow(Wide_main_dataset) == 0) {
    stop("Dataset is empty — no rows to process.")
}

# Function to calculate summary for a given subset (HIV+ or HIV-)
calculate_summary <- function(df, hiv_status) {
    # Total number of people in this subset
    total_people <- nrow(df)
    
    # Medication counts per drug
    med_counts_per_drug <- sapply(med_columns, function(col) sum(!is.na(df[[col]])))
    
    # People with more than 1 medication
    med_counts <- rowSums(!is.na(df[, med_columns, drop = FALSE]))
    more_than_one_med <- sum(med_counts > 1)

    # Create summary table for this HIV group
    data.frame(
        HIV_Status = paste0("HIV_", hiv_status),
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
}

# Create summaries for HIV+ (ANY_HIV = 1) and HIV- (ANY_HIV = 0)
summary_hiv_1 <- calculate_summary(Wide_main_dataset[Wide_main_dataset$ANY_HIV == 1, ], "Positive")
summary_hiv_0 <- calculate_summary(Wide_main_dataset[Wide_main_dataset$ANY_HIV == 0, ], "Negative")

# Combine both summaries into one table
final_summary <- rbind(summary_hiv_0, summary_hiv_1)

# Print the final summary
return(final_summary)

}

