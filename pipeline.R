

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.b41795db-7472-4b88-9932-3a8448827944"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
summary_statistics <- function(Wide_main_dataset) {

med_columns <- c("earliest_tirzepatide_date", 
                 "earliest_semaglutide_date", 
                 "earliest_metformin_date", 
                 "earliest_SGLT_2_date")

# Total number of patients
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
                 "Tirzepatide", 
                 "Semaglutide", 
                 "Metformin", 
                 "SGLT2", 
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
                     "Tirzepatide", 
                     "Semaglutide", 
                     "Metformin", 
                     "SGLT2", 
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

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.5b858e9d-2e51-4675-ab94-8446dc3dedd9"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
table1 <- function(Wide_main_dataset) {
# Helper functions
mean_min_max <- function(x) {
    x <- na.omit(x)
    if (length(x) == 0) return("NA")
    paste0(round(mean(x), 1), " (", min(x), "-", max(x), ")")
}
count_percent <- function(x, level) {
    if (all(is.na(x))) return("0 (0%)")
    count <- sum(x == level, na.rm = TRUE)
    percent <- round(100 * count / sum(!is.na(x)), 1)
    paste0(count, " (", percent, "%)")
}

# List of medication groups
med_columns <- c("earliest_tirzepatide_date", 
                 "earliest_semaglutide_date", 
                 "earliest_metformin_date", 
                 "earliest_SGLT_2_date")

med_groups <- list(
    Tirzepatide = !is.na(Wide_main_dataset$earliest_tirzepatide_date),
    Semaglutide = !is.na(Wide_main_dataset$earliest_semaglutide_date),
    Metformin = !is.na(Wide_main_dataset$earliest_metformin_date),
    SGLT2 = !is.na(Wide_main_dataset$earliest_SGLT_2_date)
)

# Binary COVID column (yes = 1, no = 0)
Wide_main_dataset$had_COVID <- ifelse(is.na(Wide_main_dataset$COVID_first_poslab_or_diagnosis_date), 0, 1)

# Function to calculate summary stats for one variable across all medication groups
get_summary_for_variable <- function(variable, formatter, levels = NULL) {
    sapply(med_groups, function(filter) {
        group_data <- Wide_main_dataset[filter, variable, drop = TRUE]
        if (is.null(levels)) {
            # Continuous variable (mean min-max)
            formatter(group_data)
        } else {
            # Categorical variable (count percent)
            paste(sapply(levels, function(level) {
                paste0(level, ": ", formatter(group_data, level))
            }), collapse = "; ")
        }
    })
}

# Define the variables you want in the first column (rows)
variables <- c(
    "Total Patients",
    "Sex - Female (%)",
    "Sex - Male (%)",
    "Mean Age (min-max)",
    "Race/Ethnicity",
    "Mean BMI (min-max)",
    "Mean MAX CCI (min-max)",
    "HIV Positive (%)",
    "COVID Positive (%)"
)

# Define the medication groups you want as column names
medication_groups <- c("Tirzepatide", "Semaglutide", "Metformin", "SGLT2")

# Create an empty data frame with NA values (empty table)
empty_table1 <- data.frame(
    Variable = variables,
    matrix(NA, nrow = length(variables), ncol = length(medication_groups))
)

# Assign column names to the medication groups
colnames(empty_table1)[-1] <- medication_groups
print(empty_table1)
return(NULL)

# Total Patients
table1[table1$variable == "Total Patients", ]<- sapply(med_groups, function(filter) sum(filter))
print(sapply(med_groups, function(filter) sum(filter)))
return(NULL)

# Sex
table1["Sex", -1] <- get_summary_for_variable("sex", count_percent, levels = c("Female", "Male"))

# Age (mean min-max)
table1["Current Age", -1] <- get_summary_for_variable("current_age", mean_min_max)

# Race/Ethnicity
table1["Race/Ethnicity", -1] <- get_summary_for_variable("race_ethnicity", count_percent, 
                                                          levels = unique(Wide_main_dataset$race_ethnicity))

# BMI (mean min-max)
table1["Max BMI", -1] <- get_summary_for_variable("BMI_max_observed_or_calculated", mean_min_max)

# CCI (mean min-max)
table1["Max CCI", -1] <- get_summary_for_variable("MAX_CCI", mean_min_max)

# HIV Positive (count percent)
table1["HIV Positive", -1] <- get_summary_for_variable("ANY_HIV", count_percent, levels = c(1))

# COVID Positive (count percent)
table1["COVID Positive", -1] <- get_summary_for_variable("had_COVID", count_percent, levels = c(1))

colnames(table1)[-1] <- names(med_groups)

print(table1, row.names = FALSE)
return(NULL)
}

