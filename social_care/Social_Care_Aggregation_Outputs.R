## Read combined Social Care SLF dataset ----

# Packages

library(arrow)
library(dplyr)
library(fs)
library(glue)
library(slfhelper)
library(stringr)
library(tidyr)

# Set Social Care data folder explicitly

ext_year <- 2025

lp_path <- paste0(
  "/conf/LIST_analytics/West Hub/02 - Scaled Up Work/",
  "RMarkdown/Locality Profiles/"
)

import_folder <- paste0(
  lp_path,
  "Social Care/DATA ",
  ext_year,
  "/"
)


# Open the combined dataset lazily

social_care_dataset <- open_dataset(
  paste0(
    import_folder,
    "Social_Care_from_SLF"
  ),
  format = "parquet"
)


# Check that all expected financial years are available

available_dataset_years <- social_care_dataset |>
  distinct(
    financial_year
  ) |>
  collect() |>
  arrange(
    financial_year
  )


print(
  available_dataset_years,
  n = Inf
)

## Check financial years before collecting data ----

available_dataset_years <- social_care_dataset |>
  distinct(
    financial_year
  ) |>
  collect() |>
  arrange(
    financial_year
  )


print(
  available_dataset_years,
  n = Inf
)


## Variables required by the Social Care outputs script ----

social_care_output_variables <- c(
  
  # Reporting year
  "financial_year",
  
  # Person identifiers
  "person_identifier",
  "person_id",
  "social_care_id",
  "anon_chi",
  
  # Geography
  "hscp2019name",
  "hscp_locality",
  "datazone2011",
  
  # Demographics
  "age",
  "age_group",
  "gender",
  "sex",
  
  # Population denominator
  "keep_population",
  
  # SIMD
  "simd_quintile",
  
  # Service flags
  "care_at_home_flag",
  "care_home_flag",
  "social_care_flag",
  
  # Care at Home
  "hc_episodes",
  "hc_total_hours",
  
  # Care Home
  "ch_cis_episodes",
  "ch_beddays",
  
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
  
  # Hospital activity
  "ae_attendances",
  "emergency_admissions",
  "emergency_admission_beddays"
)


## Check that all required fields exist ----

available_dataset_variables <- names(
  social_care_dataset
)


missing_output_variables <- setdiff(
  social_care_output_variables,
  available_dataset_variables
)


if (length(missing_output_variables) > 0) {
  
  stop(
    paste0(
      "The combined Social Care dataset is missing the following fields: ",
      paste(
        missing_output_variables,
        collapse = ", "
      )
    )
  )
}


## Read required records and variables into R ----

# Only records up to max_fy are retained.
#
# Only fields required by this Outputs script are collected, which reduces
# memory use compared with collecting every field from all annual extracts.

## Set maximum financial year ----

max_fy <- "2024/25"

social_care_slf <- social_care_dataset |>
  filter(
    financial_year <= max_fy
  ) |>
  select(
    all_of(
      social_care_output_variables
    )
  ) |>
  collect()


## Stop immediately if the import is empty ----

if (nrow(social_care_slf) == 0) {
  
  stop(
    paste0(
      "The combined Social Care dataset contains no records after applying ",
      "max_fy = ",
      max_fy,
      ". Check the available_dataset_years object."
    )
  )
}


## Display imported years and record counts ----

imported_social_care_years <- social_care_slf |>
  count(
    financial_year,
    name = "records"
  ) |>
  arrange(
    financial_year
  )


cat(
  "\nSocial Care records imported: ",
  format(
    nrow(social_care_slf),
    big.mark = ","
  ),
  "\n\n",
  sep = ""
)


print(
  imported_social_care_years,
  n = Inf
)


## Check expected financial years are present ----

expected_social_care_years <- c(
  "2021/22",
  "2022/23",
  "2023/24",
  "2024/25"
)


missing_social_care_years <- setdiff(
  expected_social_care_years,
  imported_social_care_years$financial_year
)


if (length(missing_social_care_years) > 0) {
  
  warning(
    paste0(
      "The following expected financial years were not imported: ",
      paste(
        missing_social_care_years,
        collapse = ", "
      )
    )
  )
}


## Add health-board geography ----

# Health-board geography was not retained in the annual Social Care outputs,
# so add it from the current Locality Profile lookup.

## Locality Profile functions ----

source(
  "Master RMarkdown Document & Render Code/Global Script.R"
)


## Locality lookup ----

localities <- read_in_localities()

social_care_slf <- social_care_slf |>
  left_join(
    localities |>
      select(
        hscp_locality,
        hscp2019name,
        hb2019name
      ) |>
      distinct(),
    by = join_by(
      hscp_locality,
      hscp2019name
    ),
    relationship = "many-to-one"
  )


## Validate health-board join ----

health_board_join_qa <- social_care_slf |>
  summarise(
    records = n(),
    
    matched_health_board = sum(
      !is.na(hb2019name)
    ),
    
    missing_health_board = sum(
      is.na(hb2019name)
    ),
    
    percentage_matched = round_half_up(
      matched_health_board /
        records *
        100,
      digits = 1
    )
  )


print(
  health_board_join_qa
)


if (health_board_join_qa$missing_health_board > 0) {
  
  warning(
    paste0(
      format(
        health_board_join_qa$missing_health_board,
        big.mark = ","
      ),
      " Social Care records could not be assigned to a health board."
    )
  )
}


## Validate person identifier ----

# person_identifier was created during the annual extraction.
#
# Recreate it only where it is missing, using the same field hierarchy.

social_care_slf <- social_care_slf |>
  mutate(
    person_id_clean = na_if(
      str_trim(
        as.character(person_id)
      ),
      ""
    ),
    
    social_care_id_clean = na_if(
      str_trim(
        as.character(social_care_id)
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
      na_if(
        str_trim(
          as.character(person_identifier)
        ),
        ""
      ),
      person_id_clean,
      social_care_id_clean,
      anon_chi_clean
    )
  ) |>
  select(
    -person_id_clean,
    -social_care_id_clean,
    -anon_chi_clean
  )


## Person identifier QA ----

person_identifier_qa <- social_care_slf |>
  summarise(
    records = n(),
    
    records_with_person_identifier = sum(
      !is.na(person_identifier)
    ),
    
    records_without_person_identifier = sum(
      is.na(person_identifier)
    ),
    
    percentage_with_person_identifier = round_half_up(
      records_with_person_identifier /
        records *
        100,
      digits = 1
    )
  )


print(
  person_identifier_qa
)


## Person-level analytical file ----

social_care_people <- social_care_slf |>
  filter(
    !is.na(person_identifier)
  )


## Check Social Care cohorts by year ----

social_care_cohort_check <- social_care_people |>
  group_by(
    financial_year
  ) |>
  summarise(
    records = n(),
    
    care_at_home_people = n_distinct(
      person_identifier[
        care_at_home_flag == 1
      ]
    ),
    
    care_home_people = n_distinct(
      person_identifier[
        care_home_flag == 1
      ]
    ),
    
    positive_hc_episodes = sum(
      hc_episodes > 0,
      na.rm = TRUE
    ),
    
    positive_hc_hours = sum(
      hc_total_hours > 0,
      na.rm = TRUE
    ),
    
    positive_ch_episodes = sum(
      ch_cis_episodes > 0,
      na.rm = TRUE
    ),
    
    positive_ch_beddays = sum(
      ch_beddays > 0,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )


print(
  social_care_cohort_check,
  n = Inf
)


## Stop if any year has no Care at Home cohort ----

if (
  any(
    social_care_cohort_check$care_at_home_people == 0
  )
) {
  
  stop(
    paste0(
      "At least one financial year has no identified Care at Home users. ",
      "Review social_care_cohort_check."
    )
  )
}


## Warn if any year has no Care Home cohort ----

if (
  any(
    social_care_cohort_check$care_home_people == 0
  )
) {
  
  warning(
    paste0(
      "At least one financial year has no identified Care Home residents. ",
      "Review social_care_cohort_check."
    )
  )
}


########################## SECTION 3: Functions ##########################


## Create locality, HSCP, HB and Scotland records ----

create_social_care_areas <- function(data) {
  
  locality_data <- data |>
    mutate(
      location = hscp_locality,
      area_type = "Locality"
    )
  
  hscp_data <- data |>
    mutate(
      location = hscp2019name,
      area_type = "HSCP"
    )
  
  hb_data <- data |>
    mutate(
      location = hb2019name,
      area_type = "HB"
    )
  
  scotland_data <- data |>
    mutate(
      location = "Scotland",
      area_type = "Scotland"
    )
  
  bind_rows(
    locality_data,
    hscp_data,
    hb_data,
    scotland_data
  ) |>
    mutate(
      area_type = factor(
        area_type,
        levels = c(
          "Locality",
          "HSCP",
          "HB",
          "Scotland"
        )
      )
    )
}


## Retain comparison areas ----

filter_social_care_comparison_areas <- function(data) {
  
  data |>
    filter(
      location == LOCALITY |
        location == HSCP |
        location == HB |
        location == "Scotland"
    )
}


## Rate per 1,000 ----

calculate_rate_per_1000 <- function(
    numerator,
    denominator,
    digits = 1
) {
  
  if_else(
    is.na(denominator) |
      denominator <= 0,
    NA_real_,
    round_half_up(
      numerator /
        denominator *
        1000,
      digits = digits
    )
  )
}


## Percentage ----

calculate_percentage <- function(
    numerator,
    denominator,
    digits = 1
) {
  
  if_else(
    is.na(denominator) |
      denominator <= 0,
    NA_real_,
    round_half_up(
      numerator /
        denominator *
        100,
      digits = digits
    )
  )
}


## Percentage change ----

percent_change_calc <- function(
    numerator,
    denominator,
    digits = 1
) {
  
  if (
    length(numerator) != 1 ||
    length(denominator) != 1 ||
    is.na(numerator) ||
    is.na(denominator) ||
    denominator == 0
  ) {
    
    return(
      NA_real_
    )
  }
  
  round_half_up(
    abs(
      numerator -
        denominator
    ) /
      denominator *
      100,
    digits = digits
  )
}


## Direction of change ----

word_change_calc <- function(
    latest,
    first
) {
  
  if (
    length(latest) != 1 ||
    length(first) != 1 ||
    is.na(latest) ||
    is.na(first)
  ) {
    
    return(
      NA_character_
    )
  }
  
  case_when(
    near(
      latest,
      first
    ) ~ "change",
    
    latest > first ~ "increase",
    
    latest < first ~ "decrease"
  )
}


## Area chart ----

area_trend_social_care <- function(
    data_for_plot,
    plot_title,
    yaxis_title,
    source
) {
  
  if (nrow(data_for_plot) == 0) {
    
    stop(
      paste0(
        "No data were supplied to area_trend_social_care(): ",
        plot_title
      )
    )
  }
  
  data_for_plot |>
    mutate(
      location = fct_reorder(
        as.factor(
          str_wrap(
            location,
            23
          )
        ),
        as.numeric(
          area_type
        )
      )
    ) |>
    ggplot(
      aes(
        x = financial_year,
        y = data,
        group = location,
        colour = location,
        linetype = area_type
      )
    ) +
    geom_line(
      linewidth = 1
    ) +
    geom_point(
      size = 2
    ) +
    scale_colour_manual(
      values = palette
    ) +
    theme_profiles() +
    expand_limits(
      y = 0
    ) +
    scale_x_discrete(
      breaks = unique(
        data_for_plot$financial_year
      )
    ) +
    scale_y_continuous(
      labels = comma
    ) +
    labs(
      title = plot_title,
      y = yaxis_title,
      x = "Financial Year",
      caption = source
    ) +
    theme(
      plot.title = element_text(
        hjust = 0.5,
        size = 12
      ),
      legend.title = element_blank()
    ) +
    guides(
      linetype = "none",
      colour = guide_legend(
        nrow = 1,
        byrow = TRUE
      )
    )
}


## Age-group chart ----

age_group_trend_social_care <- function(
    data_for_plot,
    plot_title,
    yaxis_title,
    source
) {
  
  if (nrow(data_for_plot) == 0) {
    
    stop(
      paste0(
        "No data were supplied to age_group_trend_social_care(): ",
        plot_title
      )
    )
  }
  
  data_for_plot |>
    ggplot(
      aes(
        x = financial_year,
        y = data,
        group = age_group,
        colour = age_group
      )
    ) +
    geom_line(
      linewidth = 1
    ) +
    geom_point() +
    scale_colour_manual(
      values = palette
    ) +
    theme_profiles() +
    expand_limits(
      y = 0
    ) +
    scale_x_discrete(
      breaks = unique(
        data_for_plot$financial_year
      )
    ) +
    scale_y_continuous(
      labels = comma
    ) +
    labs(
      title = plot_title,
      y = yaxis_title,
      x = "Financial Year",
      colour = "Age Group",
      caption = source
    ) +
    theme(
      plot.title = element_text(
        hjust = 0.5,
        size = 12
      )
    )
}


########################## SECTION 4: Reporting years ##########################


## Calculate reporting years once, after validating the imported file ----

available_social_care_years <- sort(
  unique(
    social_care_slf$financial_year
  )
)


earliest_social_care_year <- min(
  available_social_care_years
)


latest_social_care_year <- max(
  available_social_care_years
)


multiple_social_care_years <-
  length(
    available_social_care_years
  ) > 1


########################## SECTION 5: Population denominators ##########################


## All-age population ----

# Define locality for testing ----

LOCALITY <- "Ayr North"


# Identify HSCP and NHS health board ----

HSCP <- localities |>
  filter(
    hscp_locality == LOCALITY
  ) |>
  distinct(
    hscp2019name
  ) |>
  pull(
    hscp2019name
  ) |>
  as.character()


HB <- localities |>
  filter(
    hscp_locality == LOCALITY
  ) |>
  distinct(
    hb2019name
  ) |>
  pull(
    hb2019name
  ) |>
  as.character()


# Other localities in the selected HSCP ----

other_locs <- localities |>
  select(
    hscp_locality,
    hscp2019name
  ) |>
  filter(
    hscp2019name == HSCP,
    hscp_locality != LOCALITY
  ) |>
  distinct() |>
  arrange(
    hscp_locality
  )


# Number of localities in the selected HSCP ----

n_loc <- count_localities(
  localities,
  HSCP
)


# Check geography objects ----

cat(
  "LOCALITY: ",
  LOCALITY,
  "\n",
  sep = ""
)

cat(
  "HSCP: ",
  HSCP,
  "\n",
  sep = ""
)

cat(
  "HB: ",
  HB,
  "\n",
  sep = ""
)

print(
  other_locs
)

social_care_population <- social_care_slf |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location
  ) |>
  summarise(
    population = sum(
      keep_population,
      na.rm = TRUE
    ),
    .groups = "drop"
  )


social_care_population_areas <- social_care_population |>
  filter_social_care_comparison_areas()


## Population by age ----

social_care_population_age <- social_care_slf |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location,
    age_group
  ) |>
  summarise(
    population = sum(
      keep_population,
      na.rm = TRUE
    ),
    .groups = "drop"
  )


## Population by sex ----

social_care_population_sex <- social_care_slf |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location,
    sex
  ) |>
  summarise(
    population = sum(
      keep_population,
      na.rm = TRUE
    ),
    .groups = "drop"
  )


########################## SECTION 6: Care at Home indicators ##########################


## CAH01: Care at Home users per 1,000 population ----

care_at_home_users <- social_care_people |>
  filter(
    care_at_home_flag == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location
  ) |>
  summarise(
    people = n_distinct(
      person_identifier
    ),
    .groups = "drop"
  ) |>
  left_join(
    social_care_population,
    by = join_by(
      financial_year,
      area_type,
      location
    )
  ) |>
  mutate(
    rate_per_1000 = calculate_rate_per_1000(
      people,
      population
    )
  )


care_at_home_users_areas <- care_at_home_users |>
  filter_social_care_comparison_areas() |>
  mutate(
    data = rate_per_1000
  )


CAH_users_loc_ts <- area_trend_social_care(
  data_for_plot = care_at_home_users_areas,
  plot_title =
    "Care at Home users per 1,000 population",
  yaxis_title =
    "Care at Home users\nper 1,000 population",
  source =
    "Source: PHS Source Linkage Files"
)


## Other localities ----

other_loc_care_at_home_users <- care_at_home_users |>
  filter(
    area_type == "Locality",
    location %in%
      other_locs$hscp_locality,
    financial_year ==
      latest_social_care_year
  ) |>
  transmute(
    hscp_locality = location,
    
    data = format(
      rate_per_1000,
      big.mark = ",",
      nsmall = 1
    )
  ) |>
  pivot_wider(
    names_from = hscp_locality,
    values_from = data
  )


## CAH01 narrative objects ----

min_year_cah_users <-
  earliest_social_care_year

max_year_cah_users <-
  latest_social_care_year


latest_cah_users_loc <- care_at_home_users_areas |>
  filter(
    location == LOCALITY,
    financial_year ==
      latest_social_care_year
  )


latest_cah_users_loc_rate <-
  latest_cah_users_loc |>
  pull(
    rate_per_1000
  )


latest_cah_users_loc_people <-
  latest_cah_users_loc |>
  pull(
    people
  )


latest_cah_users_loc_rate_formatted <-
  latest_cah_users_loc |>
  mutate(
    formatted_data = format(
      rate_per_1000,
      big.mark = ",",
      nsmall = 1
    )
  ) |>
  pull(
    formatted_data
  )


first_cah_users_loc_rate <-
  care_at_home_users_areas |>
  filter(
    location == LOCALITY,
    financial_year ==
      earliest_social_care_year
  ) |>
  pull(
    rate_per_1000
  )


if (multiple_social_care_years) {
  
  cah_users_percent_change <-
    percent_change_calc(
      latest_cah_users_loc_rate,
      first_cah_users_loc_rate
    )
  
  cah_users_word_change <-
    word_change_calc(
      latest_cah_users_loc_rate,
      first_cah_users_loc_rate
    )
  
} else {
  
  cah_users_percent_change <- NA_real_
  
  cah_users_word_change <- NA_character_
}


## CAH06: Care at Home users by age ----

care_at_home_users_age <- social_care_people |>
  filter(
    care_at_home_flag == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location,
    age_group
  ) |>
  summarise(
    people = n_distinct(
      person_identifier
    ),
    .groups = "drop"
  ) |>
  left_join(
    social_care_population_age,
    by = join_by(
      financial_year,
      area_type,
      location,
      age_group
    )
  ) |>
  mutate(
    rate_per_1000 = calculate_rate_per_1000(
      people,
      population
    )
  )


care_at_home_users_age_locality <-
  care_at_home_users_age |>
  filter(
    area_type == "Locality",
    location == LOCALITY,
    age_group != "Unknown"
  ) |>
  mutate(
    data = rate_per_1000
  )


CAH_users_age_ts <- age_group_trend_social_care(
  data_for_plot =
    care_at_home_users_age_locality,
  plot_title = paste(
    "Care at Home users per 1,000 population by age group\nfor",
    LOCALITY
  ),
  yaxis_title =
    "Care at Home users\nper 1,000 population",
  source =
    "Source: PHS Source Linkage Files"
)


## CAH07: Care at Home users by client group ----

care_at_home_client_group_variables <- c(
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
  "sc_other_vulnerable_groups"
)


care_at_home_client_groups <- social_care_people |>
  filter(
    care_at_home_flag == 1
  ) |>
  select(
    financial_year,
    hscp2019name,
    hscp_locality,
    hb2019name,
    person_identifier,
    all_of(
      care_at_home_client_group_variables
    )
  ) |>
  pivot_longer(
    cols = all_of(
      care_at_home_client_group_variables
    ),
    names_to = "client_group",
    values_to = "client_group_flag"
  ) |>
  filter(
    suppressWarnings(
      as.numeric(
        client_group_flag
      )
    ) == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location,
    client_group
  ) |>
  summarise(
    people = n_distinct(
      person_identifier
    ),
    .groups = "drop"
  ) |>
  left_join(
    social_care_population,
    by = join_by(
      financial_year,
      area_type,
      location
    )
  ) |>
  mutate(
    rate_per_1000 =
      calculate_rate_per_1000(
        people,
        population
      ),
    
    client_group = recode(
      client_group,
      
      "sc_dementia" =
        "Dementia",
      
      "sc_learning_disability" =
        "Learning Disability",
      
      "sc_mental_health_disorders" =
        "Mental Health Disorders",
      
      "sc_physical_and_sensory_disability" =
        "Physical and Sensory Disability",
      
      "sc_drugs" =
        "Drugs",
      
      "sc_alcohol" =
        "Alcohol",
      
      "sc_palliative_care" =
        "Palliative Care",
      
      "sc_carer" =
        "Carer",
      
      "sc_elderly_frail" =
        "Elderly/Frail",
      
      "sc_neurological_condition" =
        "Neurological Condition",
      
      "sc_autism" =
        "Autism",
      
      "sc_other_vulnerable_groups" =
        "Other Vulnerable Groups"
    )
  )


care_at_home_client_groups_locality <-
  care_at_home_client_groups |>
  filter(
    area_type == "Locality",
    location == LOCALITY
  )


## Annual Care at Home hours ----

care_at_home_hours_year <- social_care_people |>
  filter(
    care_at_home_flag == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location
  ) |>
  summarise(
    people = n_distinct(
      person_identifier
    ),
    
    hours = sum(
      hc_total_hours,
      na.rm = TRUE
    ),
    
    average_hours_per_person =
      hours /
      people,
    
    .groups = "drop"
  )


## Annual SIMD distribution ----

care_at_home_simd <- social_care_people |>
  filter(
    care_at_home_flag == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location,
    simd_quintile
  ) |>
  summarise(
    people = n_distinct(
      person_identifier
    ),
    .groups = "drop"
  ) |>
  group_by(
    financial_year,
    area_type,
    location
  ) |>
  mutate(
    denominator = sum(
      people
    ),
    
    percentage = calculate_percentage(
      people,
      denominator
    )
  ) |>
  ungroup()


########################## SECTION 7: Care at Home hospital activity ##########################


care_at_home_hospital_denominator <-
  social_care_people |>
  filter(
    care_at_home_flag == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location
  ) |>
  summarise(
    care_at_home_people =
      n_distinct(
        person_identifier
      ),
    .groups = "drop"
  )


## CAH08: A&E attendances ----

care_at_home_ae <- social_care_people |>
  filter(
    care_at_home_flag == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location
  ) |>
  summarise(
    attendances = sum(
      ae_attendances,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  left_join(
    care_at_home_hospital_denominator,
    by = join_by(
      financial_year,
      area_type,
      location
    )
  ) |>
  mutate(
    rate_per_1000 =
      calculate_rate_per_1000(
        attendances,
        care_at_home_people
      )
  )


## CAH09: Emergency admissions ----

care_at_home_emergency_admissions <-
  social_care_people |>
  filter(
    care_at_home_flag == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location
  ) |>
  summarise(
    emergency_admissions = sum(
      emergency_admissions,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  left_join(
    care_at_home_hospital_denominator,
    by = join_by(
      financial_year,
      area_type,
      location
    )
  ) |>
  mutate(
    rate_per_1000 =
      calculate_rate_per_1000(
        emergency_admissions,
        care_at_home_people
      )
  )


## CAH10: Emergency admission bed days ----

care_at_home_emergency_beddays <-
  social_care_people |>
  filter(
    care_at_home_flag == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location
  ) |>
  summarise(
    emergency_beddays = sum(
      emergency_admission_beddays,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  left_join(
    care_at_home_hospital_denominator,
    by = join_by(
      financial_year,
      area_type,
      location
    )
  ) |>
  mutate(
    rate_per_1000 =
      calculate_rate_per_1000(
        emergency_beddays,
        care_at_home_people
      )
  )


care_at_home_ae_areas <- care_at_home_ae |>
  filter_social_care_comparison_areas() |>
  mutate(
    data = rate_per_1000
  )


care_at_home_emergency_admissions_areas <-
  care_at_home_emergency_admissions |>
  filter_social_care_comparison_areas() |>
  mutate(
    data = rate_per_1000
  )


care_at_home_emergency_beddays_areas <-
  care_at_home_emergency_beddays |>
  filter_social_care_comparison_areas() |>
  mutate(
    data = rate_per_1000
  )


CAH_ae_loc_ts <- area_trend_social_care(
  data_for_plot =
    care_at_home_ae_areas,
  plot_title =
    "A&E attendances per 1,000 Care at Home users",
  yaxis_title =
    "A&E attendances\nper 1,000 Care at Home users",
  source =
    "Source: PHS Source Linkage Files"
)


CAH_emergency_adm_loc_ts <-
  area_trend_social_care(
    data_for_plot =
      care_at_home_emergency_admissions_areas,
    plot_title =
      "Emergency admissions per 1,000 Care at Home users",
    yaxis_title =
      "Emergency admissions\nper 1,000 Care at Home users",
    source =
      "Source: PHS Source Linkage Files"
  )


CAH_emergency_beddays_loc_ts <-
  area_trend_social_care(
    data_for_plot =
      care_at_home_emergency_beddays_areas,
    plot_title =
      "Emergency admission bed days per 1,000 Care at Home users",
    yaxis_title =
      "Emergency admission bed days\nper 1,000 Care at Home users",
    source =
      "Source: PHS Source Linkage Files"
  )


########################## SECTION 8: Care Home indicators ##########################


## All-Stay Care Home residents ----

care_home_residents <- social_care_people |>
  filter(
    care_home_flag == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location
  ) |>
  summarise(
    people = n_distinct(
      person_identifier
    ),
    .groups = "drop"
  ) |>
  left_join(
    social_care_population,
    by = join_by(
      financial_year,
      area_type,
      location
    )
  ) |>
  mutate(
    stay_type = "All Stays",
    
    rate_per_1000 =
      calculate_rate_per_1000(
        people,
        population
      )
  )


care_home_residents_areas <-
  care_home_residents |>
  filter_social_care_comparison_areas() |>
  mutate(
    data = rate_per_1000
  )


CH_residents_loc_ts <- area_trend_social_care(
  data_for_plot =
    care_home_residents_areas,
  plot_title =
    "Care Home residents per 1,000 population",
  yaxis_title =
    "Care Home residents\nper 1,000 population",
  source =
    "Source: PHS Source Linkage Files"
)


## Care Home residents by age ----

care_home_residents_age <- social_care_people |>
  filter(
    care_home_flag == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location,
    age_group
  ) |>
  summarise(
    people = n_distinct(
      person_identifier
    ),
    .groups = "drop"
  ) |>
  left_join(
    social_care_population_age,
    by = join_by(
      financial_year,
      area_type,
      location,
      age_group
    )
  ) |>
  mutate(
    stay_type = "All Stays",
    
    rate_per_1000 =
      calculate_rate_per_1000(
        people,
        population
      )
  )


care_home_residents_age_locality <-
  care_home_residents_age |>
  filter(
    area_type == "Locality",
    location == LOCALITY,
    age_group != "Unknown"
  ) |>
  mutate(
    data = rate_per_1000
  )


CH_residents_age_ts <-
  age_group_trend_social_care(
    data_for_plot =
      care_home_residents_age_locality,
    plot_title = paste(
      "Care Home residents per 1,000 population by age group\nfor",
      LOCALITY
    ),
    yaxis_title =
      "Care Home residents\nper 1,000 population",
    source =
      "Source: PHS Source Linkage Files"
  )


## Care Home residents by sex ----

care_home_residents_sex <- social_care_people |>
  filter(
    care_home_flag == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location,
    sex
  ) |>
  summarise(
    people = n_distinct(
      person_identifier
    ),
    .groups = "drop"
  ) |>
  left_join(
    social_care_population_sex,
    by = join_by(
      financial_year,
      area_type,
      location,
      sex
    )
  ) |>
  mutate(
    stay_type = "All Stays",
    
    rate_per_1000 =
      calculate_rate_per_1000(
        people,
        population
      )
  )


########################## SECTION 9: Care Home exploratory hospital activity ##########################


## These are All-Stay exploratory measures.
## They are not the final Long Stay Care Home indicators.

care_home_hospital_denominator <-
  social_care_people |>
  filter(
    care_home_flag == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location
  ) |>
  summarise(
    care_home_people =
      n_distinct(
        person_identifier
      ),
    .groups = "drop"
  )


care_home_ae_all_stays <-
  social_care_people |>
  filter(
    care_home_flag == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location
  ) |>
  summarise(
    attendances = sum(
      ae_attendances,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  left_join(
    care_home_hospital_denominator,
    by = join_by(
      financial_year,
      area_type,
      location
    )
  ) |>
  mutate(
    rate_per_1000 =
      calculate_rate_per_1000(
        attendances,
        care_home_people
      )
  )


care_home_emergency_admissions_all_stays <-
  social_care_people |>
  filter(
    care_home_flag == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location
  ) |>
  summarise(
    emergency_admissions = sum(
      emergency_admissions,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  left_join(
    care_home_hospital_denominator,
    by = join_by(
      financial_year,
      area_type,
      location
    )
  ) |>
  mutate(
    rate_per_1000 =
      calculate_rate_per_1000(
        emergency_admissions,
        care_home_people
      )
  )


care_home_emergency_beddays_all_stays <-
  social_care_people |>
  filter(
    care_home_flag == 1
  ) |>
  create_social_care_areas() |>
  group_by(
    financial_year,
    area_type,
    location
  ) |>
  summarise(
    emergency_beddays = sum(
      emergency_admission_beddays,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  left_join(
    care_home_hospital_denominator,
    by = join_by(
      financial_year,
      area_type,
      location
    )
  ) |>
  mutate(
    rate_per_1000 =
      calculate_rate_per_1000(
        emergency_beddays,
        care_home_people
      )
  )


########################## SECTION 10: Summary objects ##########################


latest_care_at_home_summary <-
  care_at_home_users |>
  filter(
    area_type == "Locality",
    location == LOCALITY,
    financial_year ==
      latest_social_care_year
  ) |>
  select(
    financial_year,
    location,
    people,
    population,
    rate_per_1000
  )


latest_care_home_summary <-
  care_home_residents |>
  filter(
    area_type == "Locality",
    location == LOCALITY,
    financial_year ==
      latest_social_care_year
  ) |>
  select(
    financial_year,
    location,
    stay_type,
    people,
    population,
    rate_per_1000
  )


social_care_area_summary <-
  care_at_home_users_areas |>
  select(
    financial_year,
    area_type,
    location,
    care_at_home_people = people,
    care_at_home_rate =
      rate_per_1000
  ) |>
  full_join(
    care_home_residents_areas |>
      select(
        financial_year,
        area_type,
        location,
        care_home_people = people,
        care_home_rate =
          rate_per_1000
      ),
    by = join_by(
      financial_year,
      area_type,
      location
    )
  ) |>
  filter(
    financial_year ==
      latest_social_care_year
  ) |>
  arrange(
    area_type
  )


care_at_home_hospital_summary <-
  care_at_home_hospital_denominator |>
  filter_social_care_comparison_areas() |>
  left_join(
    care_at_home_ae |>
      select(
        financial_year,
        area_type,
        location,
        ae_attendances =
          attendances,
        ae_rate =
          rate_per_1000
      ),
    by = join_by(
      financial_year,
      area_type,
      location
    )
  ) |>
  left_join(
    care_at_home_emergency_admissions |>
      select(
        financial_year,
        area_type,
        location,
        emergency_admissions,
        emergency_admission_rate =
          rate_per_1000
      ),
    by = join_by(
      financial_year,
      area_type,
      location
    )
  ) |>
  left_join(
    care_at_home_emergency_beddays |>
      select(
        financial_year,
        area_type,
        location,
        emergency_beddays,
        emergency_beddays_rate =
          rate_per_1000
      ),
    by = join_by(
      financial_year,
      area_type,
      location
    )
  ) |>
  filter(
    financial_year ==
      latest_social_care_year
  ) |>
  arrange(
    area_type
  )


########################## SECTION 11: QA ##########################


## Duplicate person-year records ----

social_care_person_year_duplicates <-
  social_care_people |>
  count(
    financial_year,
    person_identifier,
    name = "records"
  ) |>
  filter(
    records > 1
  ) |>
  arrange(
    desc(
      records
    )
  )


## Geography completeness ----

social_care_geography_qa <-
  social_care_slf |>
  summarise(
    records = n(),
    
    missing_locality = sum(
      is.na(
        hscp_locality
      )
    ),
    
    missing_hscp = sum(
      is.na(
        hscp2019name
      )
    ),
    
    missing_health_board = sum(
      is.na(
        hb2019name
      )
    )
  )


## Service-cohort counts ----

social_care_cohort_qa <-
  social_care_people |>
  group_by(
    financial_year
  ) |>
  summarise(
    population_records = n(),
    
    care_at_home_people =
      n_distinct(
        person_identifier[
          care_at_home_flag == 1
        ]
      ),
    
    care_home_people =
      n_distinct(
        person_identifier[
          care_home_flag == 1
        ]
      ),
    
    both_services_people =
      n_distinct(
        person_identifier[
          care_at_home_flag == 1 &
            care_home_flag == 1
        ]
      ),
    
    .groups = "drop"
  )


print(
  social_care_cohort_qa
)

print(
  latest_care_at_home_summary
)

print(
  latest_care_home_summary
)


########################## SECTION 12: Housekeeping ##########################


## Remove the large imported object once all outputs have been calculated ----

rm(
  social_care_dataset,
  social_care_slf
)

gc()
