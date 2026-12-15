# Load libraries ----
library("tidyverse")
library("arrow")
library("here")
library("glue")
library("checkmate")
library("lubridate")

# Specify command-line arguments ----
args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 0) {
  threshold_year_arg <- args[[1]]
  population_arg <- args[[2]]
  analysis_group_arg <- args[[3]]
}

# Specify parameters ----
vaccine_name <- "shingrix"

if (threshold_year_arg == "2023") {
  dob_threshold_date <- as.Date("1958-09-01")
  threshold_date <- as.Date("2023-09-01")
  lcd <- as.Date("2026-09-02")
}


# Create output directory ----
output_dir <- here("output", vaccine_name, "results")
fs::dir_create(output_dir)

# Source functions ----
source(here::here("analysis", "common_code", "rd_input_checks.R"))
source(here::here("analysis", "common_code", "extract_rd_results.R"))
source(here::here("analysis", "common_code", "rd_analysis.R"))

# Check arguments ----

assert_choice(
  threshold_year_arg,
  c("2023")
)

assert_choice(
  population_arg,
  c(
    "general",
    "reduced_excl",
    "index_sens",
    "aged64_67",
    "aged63_68",
    "women",
    "men",
    "cogimp_yes",
    "cogimp_no",
    "thresholdm_no"
  )
)

assert_choice(
  analysis_group_arg,
  c(
    "primary",
    "alt_outcome",
    "alt_kernel",
    "alt_msebw",
    "alt_polynomial",
    "annual_fup",
    "reduced_excl",
    "index_sens",
    "fixed_bw_aged64_67",
    "fixed_bw_aged63_68",
    "sub_sex_women",
    "sub_sex_men",
    "sub_cogimp_yes",
    "sub_cogimp_no",
    "thresholdm_no",
    "pre_outcome",
    "pre_outcome_reduced_excl"
  )
)

# Load and filter analyses table ----
analyses <- read_csv(glue("lib/{vaccine_name}.csv")) |>
  filter(
    analysis_group == analysis_group_arg,
    threshold_year == threshold_year_arg
  ) |>
  mutate(analysis_id = row_number())

# Load MSE-optimal bandwidth ----
rd_msebw <- read.csv(glue("output/{vaccine_name}/setup/rd_msebw.csv"))

# Load data ----
df_population <- read_feather(here::here(
  "output",
  vaccine_name,
  "populations",
  paste0(
    "dataset_analysis_",
    vaccine_name,
    "_",
    threshold_year_arg,
    "_",
    population_arg,
    ".arrow"
  )
))

# Run RD analysis ----
results <- vector("list", nrow(analyses))

for (i in seq_len(nrow(analyses))) {
  ## Apply additional exclusion criteria ----
  outcome <- analyses$outcome[i]
  if (analysis_group_arg == "alt_outcome") {
    df_excl <- df_population |>
      filter(
        case_when(
          outcome == "asthma_first_date_ever" ~ asthma_before_threshold == 0,
          outcome == "afib_first_date_ever" ~ afib_before_threshold == 0,
          outcome == "chd_first_date_ever" ~ chd_before_threshold == 0,
          outcome == "ckd_first_date_ever" ~ ckd_before_threshold == 0,
          outcome == "copd_first_date_ever" ~ copd_before_threshold == 0,
          outcome == "depression_first_date_ever" ~
            depression_before_threshold == 0,
          outcome == "t2dm_first_date_ever" ~ t2dm_before_threshold == 0,
          outcome == "epilepsy_first_date_ever" ~
            epilepsy_before_threshold == 0,
          outcome == "hf_first_date_ever" ~ hf_before_threshold == 0,
          outcome == "hypothyroid_first_date_ever" ~
            hypothyroid_before_threshold == 0,
          outcome == "osteoporosis_first_date_ever" ~
            osteoporosis_before_threshold == 0,
          outcome == "pad_first_date_ever" ~ pad_before_threshold == 0,
          outcome == "ra_first_date_ever" ~ ra_before_threshold == 0,
          outcome == "smi_first_date_ever" ~ smi_before_threshold == 0,
          outcome == "obese_first_date_ever" ~ obese_before_threshold == 0,
          TRUE ~ TRUE
        )
      )
  } else {
    df_excl <- df_population
  }

  ## Make analysis ready dataset ----
  df_analysis <- df_excl |>
    select(
      patient_id,
      pat_end_date,
      month_diff_threshold,
      glue("{vaccine_name}_date_1"),
      all_of(outcome)
    )

  ## Define threshold ----
  threshold <- as.Date(
    paste0("01-09-", analyses$threshold_year[i]),
    format = "%d-%m-%Y"
  )

  index <- if (analyses$analysis_group[i] == "index_sens") {
    as.Date(
      paste0("01-09-", analyses$threshold_year[i] + 1),
      format = "%d-%m-%Y"
    )
  } else {
    as.Date(
      paste0("01-03-", analyses$threshold_year[i] + 1),
      format = "%d-%m-%Y"
    )
  }

  ## Define end date ----
  if (!is.na(analyses$end_date_years[i])) {
    end <- threshold %m+% years(analyses$end_date_years[i])
  } else {
    end <- lcd
  }

  ## Define age bandwidth ----
  if (!is.na(analyses$msebw_multiplier[i])) {
    h_left <- analyses$msebw_multiplier[i] * rd_msebw$h_left
    h_right <- analyses$msebw_multiplier[i] * rd_msebw$h_right
    b_left <- analyses$msebw_multiplier[i] * rd_msebw$b_left
    b_right <- analyses$msebw_multiplier[i] * rd_msebw$b_right
  } else if (grepl("fixed_bw", analysis_group_arg)) {
    bw <- case_match(
      analysis_group_arg,
      "fixed_bw_aged64_67" ~ 12,
      "fixed_bw_aged63_68" ~ 24,
      .default = NA_real_
    )
    h_left <- bw
    h_right <- bw
    b_left <- NULL # will be determined by rdrobust()
    b_right <- NULL # will be determined by rdrobust()
  }

  ## Set design ----
  if (analysis_group_arg == "reduced_excl") {
    design <- "sharp"
  } else {
    design <- c("sharp", "fuzzy")
  }

  ## Run analysis ----
  rd <- rd_analysis(
    data = df_analysis,
    design = design,
    bandwidth = c(h_left, h_right),
    bias_bandwidth = c(b_left, b_right),
    threshold = threshold,
    kernel = analyses$kernel[i],
    polynomial = analyses$polynomial[i],
    dependent = outcome,
    running = "month_diff_threshold",
    fuzzy_date = glue("{vaccine_name}_date_1"),
    index = index,
    end = end
  )

  ## Record additional info ----
  rd <- rd |>
    mutate(
      analysis_id = analyses$analysis_id[i],
      running = "month_diff_threshold",
      fuzzy_date = glue("{vaccine_name}_date_1")
    )

  ## Record results ----
  results[[i]] <- rd
}

# Flatten results and record analyses info ----
all_results <- bind_rows(results)
output <- analyses |>
  left_join(all_results, by = "analysis_id") |>
  select(-analysis_id)

# Save output ----
write_csv(
  output,
  here::here(
    "output",
    vaccine_name,
    glue("results/rd_results_{threshold_year_arg}_{analysis_group_arg}.csv")
  )
)
