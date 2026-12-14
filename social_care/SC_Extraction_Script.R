# LOCALITY PROFILES SOCIAL CARE SLF DATA CODE

# Code used to create annual Social Care extracts from the individual
# Source Linkage Files.
#
# Each financial year is:
# 1. Read separately
# 2. Processed separately
# 3. Saved as a separate annual Parquet
# 4. Removed from memory
#
# The annual Parquets are then combined into one partitioned Arrow dataset
# without collecting every year into the R environment at once.


# Set-up ----

# Clear environment
rm(list = ls())
gc()


# Set year for data extracts folder
ext_year <- 2025


# Financial years to extract
#
# Format example:
# FY 2024/25 = "2425"

financial_years <- c(
  "2122",
  "2223",
  "2324",
  "2425"
)


# Source Locality Profile functions

source(
  "Master RMarkdown Document & Render Code/Global Script.R"
)


# Additional packages

library(arrow)
library(dplyr)
library(fs)
library(glue)
library(slfhelper)
library(stringr)
library(tidyr)


# Set file paths ----

lp_path <- path(
  "/conf/LIST_analytics/West Hub/02 - Scaled Up Work/RMarkdown/Locality Profiles"
)


social_care_data_dir <- path(
  lp_path,
  "Social Care",
  glue("DATA {ext_year}")
)


# Annual Parquet files will be saved here

social_care_annual_dir <- path(
  social_care_data_dir,
  "Annual SLF Extracts"
)


# The combined partitioned dataset will be saved here

social_care_combined_dir <- path(
  social_care_data_dir,
  "Social_Care_from_SLF"
)


if (!dir_exists(social_care_data_dir)) {
  
  dir_create(
    social_care_data_dir,
    recurse = TRUE
  )
}


if (!dir_exists(social_care_annual_dir)) {
  
  dir_create(
    social_care_annual_dir,
    recurse = TRUE
  )
}


# Remove any previous combined dataset before rebuilding it

if (dir_exists(social_care_combined_dir)) {
  
  dir_delete(
    social_care_combined_dir
  )
}


# Locality lookup ----

lookup <- read_in_localities(
  dz_level = TRUE
)


# Functions ----

# Convert the four-digit SLF year code to the standard Locality Profile format

format_financial_year <- function(year_code) {
  
  paste0(
    "20",
    substr(
      as.character(year_code),
      1,
      2
    ),
    "/",
    substr(
      as.character(year_code),
      3,
      4
    )
  )
}


# Convert the financial year into a safe filename

format_output_year <- function(year_code) {
  
  str_replace_all(
    format_financial_year(
      year_code
    ),
    "/",
    "_"
  )
}


# Variables required from the individual SLF ----

social_care_variables <- c(
  
  # Person identifiers
  "anon_chi",
  "social_care_id",
  "person_id",
  
  # Reporting year
  "year",
  
  # Demographics
  "gender",
  "age",
  "postcode",
  "dob",
  "death_date",
  "deceased",
  
  # Geography
  "datazone2011",
  "datazone2022",
  "hscp2018",
  "lca",
  "locality",
  
  # Population denominator
  "keep_population",
  
  # SIMD
  "simd2020v2_rank",
  "simd2020v2_sc_decile",
  "simd2020v2_sc_quintile",
  "simd2020v2_hb2019_decile",
  "simd2020v2_hb2019_quintile",
  "simd2020v2_hscp2019_decile",
  "simd2020v2_hscp2019_quintile",
  
  # Care at Home
  "hc_episodes",
  "hc_total_hours",
  "hc_total_cost",
  
  # Care at Home personal care
  "hc_personal_episodes",
  "hc_personal_hours",
  "hc_personal_hours_cost",
  
  # Care at Home non-personal care
  "hc_non_personal_episodes",
  "hc_non_personal_hours",
  "hc_non_personal_hours_cost",
  
  # Care at Home reablement
  "hc_reablement_episodes",
  "hc_reablement_hours",
  "hc_reablement_hours_cost",
  
  # Care Home
  "ch_cis_episodes",
  "ch_beddays",
  "ch_cost",
  
  # Social-care client groups
  "sc_dementia",
  "sc_learning_disability",
  "sc_mental_health_disorders",
  "sc_physical_and_sensory_disability",
  "sc_drugs",
  "sc_alcohol",
  "sc_palliative_care",
  "sc_carer",
  "sc_elderly_frail",
  "sc_neurological_condition",
  "sc_autism",
  "sc_other_vulnerable_groups",
  
  # Other social-care characteristics
  "sc_living_alone",
  "sc_support_from_unpaid_carer",
  "sc_social_worker",
  "sc_type_of_housing",
  "sc_meals",
  "sc_day_care",
  "sc_latest_submission",
  
  # A&E activity
  "ae_attendances",
  "ae_cost",
  
  # Continuous inpatient journeys
  "cij_total",
  "cij_el",
  "cij_non_el",
  "cij_mat",
  "cij_delay",
  
  # Acute inpatient activity
  "acute_inpatient_episodes",
  "acute_inpatient_beddays",
  "acute_el_inpatient_episodes",
  "acute_el_inpatient_beddays",
  "acute_non_el_inpatient_episodes",
  "acute_non_el_inpatient_beddays",
  
  # Geriatric long-stay activity
  "gls_inpatient_episodes",
  "gls_inpatient_beddays",
  "gls_el_inpatient_episodes",
  "gls_el_inpatient_beddays",
  "gls_non_el_inpatient_episodes",
  "gls_non_el_inpatient_beddays",
  
  # Mental-health inpatient activity
  "mh_inpatient_episodes",
  "mh_inpatient_beddays",
  "mh_el_inpatient_episodes",
  "mh_el_inpatient_beddays",
  "mh_non_el_inpatient_episodes",
  "mh_non_el_inpatient_beddays",
  
  # Delayed discharge activity
  "dd_noncode9_episodes",
  "dd_noncode9_beddays",
  "dd_code9_episodes",
  "dd_code9_beddays"
)


# Annual extraction log ----

annual_extraction_log <- tibble(
  slf_year = character(),
  financial_year = character(),
  records = integer(),
  variables = integer(),
  care_at_home_people = integer(),
  care_home_people = integer(),
  output_file = character()
)


# Extract each year separately ----

for (fy in financial_years) {
  
  current_financial_year <- format_financial_year(
    fy
  )
  
  current_output_year <- format_output_year(
    fy
  )
  
  current_output_file <- path(
    social_care_annual_dir,
    paste0(
      "Social_Care_from_SLF_",
      current_output_year,
      ".parquet"
    )
  )
  
  
  cat("\n")
  cat("============================================================\n")
  cat("STARTING SOCIAL CARE SLF EXTRACTION\n")
  cat("============================================================\n")
  cat("SLF year: ", fy, "\n")
  cat("Financial year: ", current_financial_year, "\n\n")
  
  
  # Open current SLF year lazily
  
  slf_source <- read_slf_individual(
    year = fy,
    as_data_frame = FALSE
  )
  
  
  # Check the required variables are available for this year
  
  available_variables <- names(
    slf_source
  )
  
  missing_variables <- setdiff(
    social_care_variables,
    available_variables
  )
  
  
  if (length(missing_variables) > 0) {
    
    stop(
      paste0(
        "The following variables are missing from SLF year ",
        fy,
        ": ",
        paste(
          missing_variables,
          collapse = ", "
        )
      )
    )
  }
  
  
  # Read only the required variables for the current year
  
  slf <- slf_source |>
    select(
      all_of(
        social_care_variables
      )
    ) |>
    filter(
      age >= 0
    ) |>
    collect()
  
  
  # Add Locality Profile geography and calculate derived fields
  
  social_care_slf <- slf |>
    left_join(
      lookup,
      by = "datazone2011",
      relationship = "many-to-one",
      unmatched = "drop"
    ) |>
    drop_na(
      hscp_locality
    ) |>
    mutate(
      
      # Standard financial-year format
      financial_year =
        current_financial_year,
      
      # Standard age groups
      age_group = case_when(
        between(
          age,
          0,
          17
        ) ~ "0-17 years",
        
        between(
          age,
          18,
          64
        ) ~ "18-64 years",
        
        between(
          age,
          65,
          74
        ) ~ "65-74 years",
        
        between(
          age,
          75,
          84
        ) ~ "75-84 years",
        
        age >= 85 ~ "85+ years",
        
        TRUE ~ "Unknown"
      ),
      
      # Standard sex description
      sex = case_when(
        str_to_lower(
          as.character(gender)
        ) %in% c(
          "1",
          "m",
          "male"
        ) ~ "Male",
        
        str_to_lower(
          as.character(gender)
        ) %in% c(
          "2",
          "f",
          "female"
        ) ~ "Female",
        
        TRUE ~
          "Not Known / Unspecified"
      ),
      
      # Stable person identifier
      person_id_clean = na_if(
        str_trim(
          as.character(person_id)
        ),
        ""
      ),
      
      social_care_id_clean = na_if(
        str_trim(
          as.character(
            social_care_id
          )
        ),
        ""
      ),
      
      anon_chi_clean = na_if(
        str_trim(
          as.character(anon_chi)
        ),
        ""
      ),
      
      person_identifier = coalesce(
        person_id_clean,
        social_care_id_clean,
        anon_chi_clean
      ),
      
      # Care at Home flag
      care_at_home_flag = case_when(
        coalesce(
          hc_episodes,
          0
        ) > 0 ~ 1L,
        
        coalesce(
          hc_total_hours,
          0
        ) > 0 ~ 1L,
        
        TRUE ~ 0L
      ),
      
      # Care Home flag
      care_home_flag = case_when(
        coalesce(
          ch_cis_episodes,
          0
        ) > 0 ~ 1L,
        
        coalesce(
          ch_beddays,
          0
        ) > 0 ~ 1L,
        
        TRUE ~ 0L
      ),
      
      # Combined Social Care flag
      social_care_flag = case_when(
        care_at_home_flag == 1 ~ 1L,
        care_home_flag == 1 ~ 1L,
        TRUE ~ 0L
      ),
      
      # Emergency admission measures
      emergency_admissions = coalesce(
        acute_non_el_inpatient_episodes,
        0
      ),
      
      emergency_admission_beddays =
        coalesce(
          acute_non_el_inpatient_beddays,
          0
        ),
      
      # Standard Scotland SIMD quintile
      simd_quintile = case_when(
        !is.na(
          simd2020v2_sc_quintile
        ) ~ as.character(
          simd2020v2_sc_quintile
        ),
        
        TRUE ~ "Unknown"
      )
    ) |>
    select(
      -person_id_clean,
      -social_care_id_clean,
      -anon_chi_clean
    ) |>
    relocate(
      financial_year,
      person_identifier,
      anon_chi,
      social_care_id,
      person_id,
      hscp2019name,
      hscp_locality,
      datazone2011,
      datazone2022,
      age,
      age_group,
      gender,
      sex,
      postcode,
      dob,
      death_date,
      deceased,
      keep_population,
      simd2020v2_rank,
      simd2020v2_sc_decile,
      simd2020v2_sc_quintile,
      simd2020v2_hb2019_decile,
      simd2020v2_hb2019_quintile,
      simd2020v2_hscp2019_decile,
      simd2020v2_hscp2019_quintile,
      simd_quintile,
      care_at_home_flag,
      care_home_flag,
      social_care_flag
    )
  
  
  # Annual QA checks
  
  current_year_qa <- social_care_slf |>
    summarise(
      records = n(),
      
      variables = ncol(
        social_care_slf
      ),
      
      care_at_home_people = n_distinct(
        person_identifier[
          care_at_home_flag == 1 &
            !is.na(
              person_identifier
            )
        ]
      ),
      
      care_home_people = n_distinct(
        person_identifier[
          care_home_flag == 1 &
            !is.na(
              person_identifier
            )
        ]
      )
    )
  
  
  # Save current year separately
  
  write_parquet(
    social_care_slf,
    current_output_file
  )
  
  
  # Add current year to extraction log
  
  annual_extraction_log <- bind_rows(
    annual_extraction_log,
    
    tibble(
      slf_year = fy,
      
      financial_year =
        current_financial_year,
      
      records =
        current_year_qa$records,
      
      variables =
        current_year_qa$variables,
      
      care_at_home_people =
        current_year_qa$care_at_home_people,
      
      care_home_people =
        current_year_qa$care_home_people,
      
      output_file =
        as.character(
          current_output_file
        )
    )
  )
  
  
  cat(
    "Records saved: ",
    format(
      current_year_qa$records,
      big.mark = ","
    ),
    "\n",
    sep = ""
  )
  
  cat(
    "Care at Home people: ",
    format(
      current_year_qa$care_at_home_people,
      big.mark = ","
    ),
    "\n",
    sep = ""
  )
  
  cat(
    "Care Home people: ",
    format(
      current_year_qa$care_home_people,
      big.mark = ","
    ),
    "\n",
    sep = ""
  )
  
  cat(
    "Saved to: ",
    current_output_file,
    "\n",
    sep = ""
  )
  
  
  # Remove the current annual data before reading the next year
  
  rm(
    slf_source,
    available_variables,
    missing_variables,
    slf,
    social_care_slf,
    current_year_qa
  )
  
  gc()
}


# Check annual extraction results ----

print(
  annual_extraction_log,
  n = Inf
)


# Confirm every requested year was created

if (
  nrow(
    annual_extraction_log
  ) !=
  length(
    financial_years
  )
) {
  
  stop(
    paste0(
      "Not all requested financial years were extracted. ",
      "Review annual_extraction_log."
    )
  )
}


if (
  any(
    annual_extraction_log$records == 0
  )
) {
  
  stop(
    paste0(
      "At least one annual Social Care extract contains zero records. ",
      "Review annual_extraction_log."
    )
  )
}


# Save extraction log ----

write_parquet(
  annual_extraction_log,
  path(
    social_care_data_dir,
    "Social_Care_Annual_Extraction_Log.parquet"
  )
)


# Combine annual Parquets into one Arrow dataset ----

# This does not collect all annual files into memory.
#
# The resulting folder is one logical Social Care dataset partitioned by
# financial year.

annual_social_care_dataset <- open_dataset(
  social_care_annual_dir,
  format = "parquet"
)


write_dataset(
  annual_social_care_dataset,
  path = social_care_combined_dir,
  format = "parquet",
  partitioning = "financial_year",
  existing_data_behavior = "delete_matching"
)


# Check combined dataset ----

# Arrow automatically detects the Hive-style financial_year partitions,
# so partitioning does not need to be specified again.

combined_social_care_dataset <- open_dataset(
  social_care_combined_dir,
  format = "parquet"
)


combined_dataset_check <- combined_social_care_dataset |>
  group_by(
    financial_year
  ) |>
  summarise(
    records = n(),
    
    care_at_home_records = sum(
      care_at_home_flag
    ),
    
    care_home_records = sum(
      care_home_flag
    )
  ) |>
  collect() |>
  arrange(
    financial_year
  )


print(
  combined_dataset_check,
  n = Inf
)


# Reconcile annual files with combined dataset ----

combined_reconciliation <- annual_extraction_log |>
  select(
    financial_year,
    annual_file_records = records
  ) |>
  left_join(
    combined_dataset_check |>
      select(
        financial_year,
        combined_dataset_records =
          records
      ),
    by = "financial_year"
  ) |>
  mutate(
    difference =
      annual_file_records -
      combined_dataset_records,
    
    pass =
      difference == 0
  )


print(
  combined_reconciliation,
  n = Inf
)


if (
  any(
    combined_reconciliation$pass %in%
    FALSE,
    na.rm = TRUE
  )
) {
  
  stop(
    paste0(
      "The combined Social Care dataset does not reconcile with the ",
      "annual Parquet files. Review combined_reconciliation."
    )
  )
}


# Check total records ----

annual_total_records <- sum(
  annual_extraction_log$records
)


combined_total_records <- sum(
  combined_dataset_check$records
)


total_record_check <- tibble(
  annual_total_records =
    annual_total_records,
  
  combined_total_records =
    combined_total_records,
  
  difference =
    annual_total_records -
    combined_total_records,
  
  pass =
    annual_total_records ==
    combined_total_records
)


print(
  total_record_check
)


if (!total_record_check$pass) {
  
  stop(
    paste0(
      "Total record count does not reconcile between annual extracts ",
      "and the combined Social Care dataset."
    )
  )
}


# Console summary ----

cat("\n")
cat("============================================================\n")
cat("SOCIAL CARE SLF EXTRACTION COMPLETE\n")
cat("============================================================\n\n")


cat(
  "Annual Parquets:\n",
  social_care_annual_dir,
  "\n\n",
  sep = ""
)


cat(
  "Combined partitioned dataset:\n",
  social_care_combined_dir,
  "\n\n",
  sep = ""
)


cat(
  "Financial years included:\n",
  paste(
    annual_extraction_log$financial_year,
    collapse = ", "
  ),
  "\n\n",
  sep = ""
)


cat(
  "Total records across annual extracts:\n",
  format(
    annual_total_records,
    big.mark = ","
  ),
  "\n\n",
  sep = ""
)


cat(
  "Total records in combined dataset:\n",
  format(
    combined_total_records,
    big.mark = ","
  ),
  "\n\n",
  sep = ""
)


cat(
  "Annual files reconcile with combined dataset: ",
  ifelse(
    all(
      combined_reconciliation$pass
    ),
    "YES",
    "NO"
  ),
  "\n\n",
  sep = ""
)


# Clean up the environment ----

rm(
  annual_social_care_dataset,
  combined_social_care_dataset
)


gc()
