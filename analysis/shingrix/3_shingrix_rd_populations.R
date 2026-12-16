# Load packages ----
library("tidyverse")
library("arrow")
library("here")
library("glue")
library("checkmate")

# Specify command-line arguments ----
args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 0) {
  threshold_year <- "2023"
  population <- "general"
} else {
  threshold_year <- args[[1]]
  population <- args[[2]]
}

assert_choice(
  threshold_year,
  c("2023")
)

assert_choice(
  population,
  c(
    "general",
    "reduced_excl",
    "aged64_67",
    "aged63_68",
    "women",
    "men",
    "zostavax_yes",
    "zostavax_no",
    "cogimp_yes",
    "cogimp_no",
    "thresholdm_no"
  )
)

# Specify parameters ----
vaccine_name <- "shingrix"


if (threshold_year == "2023") {
  dob_threshold_date <- as.Date("1958-09-01")
  threshold_date <- as.Date("2023-09-01")
  lcd <- as.Date("2027-03-01")
}

# Create output directory ----
output_dir <- here("output", vaccine_name, "populations")
fs::dir_create(output_dir)

# Source functions ----
source(here::here("analysis", "common_code", "rd_input_checks.R"))

# Load data ----
df_processed <- read_feather(here(
  "output",
  vaccine_name,
  "processed",
  glue("dataset_processed_{vaccine_name}_{threshold_year}.arrow")
))

# Create population: general ----
if (population == "general") {
  df_population <- df_processed |>
    filter(common_exclusions_w_dementia == FALSE)
}

# Create population: reduced exclusions ----
if (population == "reduced_excl") {
  df_population <- df_processed |>
    filter(common_exclusions_wo_dementia == FALSE)
}

# Create population: aged 64 to 67 ----
if (population == "aged64_67") {
  df_population <- df_processed |>
    filter(common_exclusions_w_dementia == FALSE) |>
    filter(age >= 64 & age <= 67)
}

# Create population: aged 63 to 68 ----
if (population == "aged63_68") {
  df_population <- df_processed |>
    filter(common_exclusions_w_dementia == FALSE) |>
    filter(age >= 63 & age <= 68)
}

# Create population: zostavax yes ----
if (population == "zostavax_yes") {
  df_population <- df_processed |>
    filter(common_exclusions_w_dementia == FALSE) |>
    filter(!is.na(zostavax_date_1) < threshold_date)
}

# Create population: zostavax no ----
if (population == "zostavax_no") {
  df_population <- df_processed |>
    filter(common_exclusions_w_dementia == FALSE) |>
    filter(is.na(zostavax_date_1) | (zostavax_date_1 >= threshold_date))
}

# Create population: women ----
if (population == "women") {
  df_population <- df_processed |>
    filter(common_exclusions_w_dementia == FALSE) |>
    filter(sex == "female")
}

# Create population: men ----
if (population == "men") {
  df_population <- df_processed |>
    filter(common_exclusions_w_dementia == FALSE) |>
    filter(sex == "male")
}

# Create population: evidence of cognitive impairment ----
if (population == "cogimp_yes") {
  df_population <- df_processed |>
    filter(common_exclusions_w_dementia == FALSE) |>
    filter(cognitive_impair_before_threshold == TRUE)
}

# Create population: no evidence of cognitive impairment ----
if (population == "cogimp_no") {
  df_population <- df_processed |>
    filter(common_exclusions_w_dementia == FALSE) |>
    filter(cognitive_impair_before_threshold == FALSE)
}

# Create population: exclude people born in the threshold month ----
if (population == "thresholdm_no") {
  df_population <- df_processed |>
    filter(common_exclusions_w_dementia == FALSE) |>
    mutate(
      month_diff_threshold = as.integer(time_length(
        interval(dob_threshold_date, date_of_birth),
        unit = "months"
      ))
    ) |>
    filter(month_diff_threshold != 0)
}

# Make analysis ready dataset ----

df_analysis <- df_population |>
  mutate(
    month_diff_threshold = as.integer(
      time_length(
        interval(dob_threshold_date, date_of_birth),
        unit = "months"
      )
    ),
    pat_end_date = pmin(lcd, date_of_death, reg_end_date, na.rm = TRUE)
  ) |>
  select(
    patient_id,
    date_of_birth,
    pat_end_date,
    month_diff_threshold,
    shingrix_date_1,

    # Outcomes: primary
    dementia_first_date_ever,
    shingles_first_date_after,
    neuralgia_first_date_after,
    date_of_death,

    # Outcomes: alternative definitions
    dementia_charlson_first_date_ever,

    # Outcomes: dementia subtypes
    alzheimers_first_date_ever,
    vascular_first_date_ever,

    # Outcomes: GP-only
    dementia_gp_first_date_ever,
    shingles_gp_first_date_after,
    neuralgia_gp_first_date_after,
    date_of_death_gp,
    # Outcomes: control
    asthma_first_date_ever,
    afib_first_date_ever,
    chd_first_date_ever,
    ckd_first_date_ever,
    copd_first_date_ever,
    depression_first_date_ever,
    t2dm_first_date_ever,
    epilepsy_first_date_ever,
    hf_first_date_ever,
    hypothyroid_first_date_ever,
    osteoporosis_first_date_ever,
    pad_first_date_ever,
    ra_first_date_ever,
    smi_first_date_ever,
    obese_first_date_ever,
    stroke_first_date_after,
    tia_first_date_after,

    # Additional exclusions for control outcomes
    asthma_before_threshold,
    afib_before_threshold,
    chd_before_threshold,
    ckd_before_threshold,
    copd_before_threshold,
    depression_before_threshold,
    t2dm_before_threshold,
    epilepsy_before_threshold,
    hf_before_threshold,
    hypothyroid_before_threshold,
    osteoporosis_before_threshold,
    pad_before_threshold,
    ra_before_threshold,
    smi_before_threshold,
    obese_before_threshold,
    stroke_before_threshold,
    tia_before_threshold,

    # Additional pre-baseline balance characteristics
    shingles_last_date_before,
    smoker_last_date_before,
    lrti_last_date_before,
    cognitive_impair_last_date_before,
    stroke_last_date_before,
    tia_last_date_before,
    neuralgia_last_date_before
  )

# Save ----
arrow::write_feather(
  df_analysis,
  here::here(
    "output",
    vaccine_name,
    "populations",
    paste0(
      "dataset_analysis_",
      vaccine_name,
      "_",
      threshold_year,
      "_",
      population,
      ".arrow"
    )
  ),
  compression = "zstd"
)
