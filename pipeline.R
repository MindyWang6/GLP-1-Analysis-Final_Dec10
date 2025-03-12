

@transform_pandas(
    Output(rid="ri.foundry.main.dataset.35be6229-ebdd-4490-bcdf-124ffa0976ef"),
    Height_weight_bmi_long=Input(rid="ri.foundry.main.dataset.bffbeabf-bb3d-43ac-a6f7-0085bfcd1aab"),
    Wide_main_dataset=Input(rid="ri.foundry.main.dataset.80d8048f-2dd7-4cdb-a8f0-cca46acfdc30")
)
Wide_main_dataset_with_weight <- function(Wide_main_dataset, Height_weight_bmi_long) {
# Load necessary libraries
#library(sparklyr)
library(dplyr)
library(SparkR)

# Assume 'df_spark' is your Spark DataFrame

# Register as a temporary SQL table
createOrReplaceTempView(Height_weight_bmi_long, "temp_table")

# Query the table using Spark SQL
df_spark_sql <- sql("SELECT * FROM temp_table")

# Convert Spark DataFrame to R DataFrame
df_r <- collect(df_spark_sql)
return(NULL)

# Define the time window (years to days)
time_window <- 1
days_window <- time_window * 365

# Function to check for weight measurements before and after drug initiation
check_weight_measurements_spark <- function(height_weight_bmi_long, wide_main_dataset, drug) {
  
  drug_date_col <- paste0("earliest_", drug, "_date")
  
  height_weight_bmi_long %>%
    left_join(wide_main_dataset, by = "person_id") %>%
    mutate(date_diff = datediff(col("date"), col(drug_date_col))) %>%
    mutate(
      weight_before = ifelse(date_diff >= -days_window & date_diff < 0, 1, 0),
      weight_after  = ifelse(date_diff > 0 & date_diff <= days_window, 1, 0)
    ) %>%
    group_by(person_id) %>%
    summarise(
      weight_before = max(weight_before, na.rm = TRUE),
      weight_after  = max(weight_after, na.rm = TRUE)
    ) %>%
    rename(
      !!paste0("weight_before_", drug) := weight_before,
      !!paste0("weight_after_", drug) := weight_after
    )
}

# Perform Spark-compatible joins using dplyr::left_join()
wide_main_dataset <- Wide_main_dataset[1:10,] %>% 
  dplyr::left_join(check_weight_measurements_spark(Height_weight_bmi_long, Wide_main_dataset[1:10,] , "tirzepatide"), by = "person_id") %>%
  dplyr::left_join(check_weight_measurements_spark(Height_weight_bmi_long, Wide_main_dataset[1:10,] , "semaglutide"), by = "person_id") %>%
  dplyr::left_join(check_weight_measurements_spark(Height_weight_bmi_long, Wide_main_dataset[1:10,] , "metformin"), by = "person_id") %>%
  dplyr::left_join(check_weight_measurements_spark(Height_weight_bmi_long, Wide_main_dataset[1:10,] , "SGLT_2"), by = "person_id")

# Replace NA values with 0 (since max() might return NA if no records were found)
wide_main_dataset <- wide_main_dataset %>%
  mutate(across(starts_with("weight_"), ~ ifelse(is.na(.), 0, .)))

# Convert numeric 0/1 to Boolean TRUE/FALSE
wide_main_dataset <- wide_main_dataset %>%
  mutate(across(starts_with("weight_"), as.logical))

return(wide_main_dataset)

}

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
# Updated helper functions to safely handle cases with zero patients in a group.

# Count (percent) for categorical variables
count_percent <- function(x, level) {
    if (length(x) == 0 || all(is.na(x))) return("0 (0%)")
    count <- sum(x == level, na.rm = TRUE)
    percent <- round(100 * count / length(na.omit(x)), 1)
    paste0(count, " (", percent, "%)")
}
# Function to return "count (percent%)" for a binary variable like HIV or COVID
get_count_and_percent <- function(variable, level = 1) {
    sapply(med_groups, function(filter) {
        group_data <- Wide_main_dataset[filter, variable, drop = TRUE]
        if (sum(filter) == 0) {
            # If there are no patients in this group, return "0 (0%)"
            return("0 (0%)")
        }
        count <- sum(group_data == level, na.rm = TRUE)
        percent <- round(100 * count / length(na.omit(group_data)), 1)
        paste0(count, " (", percent, "%)")
    })
}

# This is the updated `get_summary_for_variable()` function
get_summary_for_variable <- function(variable, formatter, levels = NULL) {
    # Apply over medication groups
    sapply(med_groups, function(filter) {
        group_data <- Wide_main_dataset[filter, variable, drop = TRUE]

        if (sum(filter) == 0) {
            # If no patients in group, return "0 (0%)" for categorical, or "NA" for continuous
            if (is.null(levels)) {
                return("NA")  # continuous variables
            } else {
                return(paste(sapply(levels, function(level) paste0(level, ": 0 (0%)")), collapse = "; "))
            }
        }

        # Process categorical variable (levels provided) or continuous variable (no levels)
        if (is.null(levels)) {
            # Continuous variable - just return formatter applied to group data
            return(formatter(group_data))
        } else {
            # Categorical variable - return level counts and percentages
            return(paste(sapply(levels, function(level) paste0(level, ": ", formatter(group_data, level))), collapse = "; "))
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

# Total Patients
empty_table1 [1,-1]<- sapply(med_groups, function(filter) sum(filter))

# Sex
# Assign Female to Row 2
empty_table1[2, -1] <- get_summary_for_variable("sex", count_percent, levels = c("FEMALE"))

# Assign Male to Row 3
empty_table1[3, -1] <- get_summary_for_variable("sex", count_percent, levels = c("MALE"))

# Age (mean min-max)
empty_table1[4, -1] <- get_summary_for_variable("current_age", mean_min_max)

# Race/Ethnicity
empty_table1[5, -1] <- get_summary_for_variable("race_ethnicity", count_percent, 
                                                          levels = unique(Wide_main_dataset$race_ethnicity))

# BMI (mean min-max)
empty_table1[6, -1] <- get_summary_for_variable("BMI_max_observed_or_calculated", mean_min_max)

# CCI (mean min-max)
empty_table1[7, -1] <- get_summary_for_variable("MAX_CCI", mean_min_max)

# HIV Positive (count percent)
empty_table1[8, -1] <- get_count_and_percent("ANY_HIV", level = 1)

# COVID Positive (count percent)
empty_table1[9, -1] <-  get_count_and_percent("had_COVID", level = 1)
return(empty_table1)
}

