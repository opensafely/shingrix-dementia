library(tidyverse)
library(readr)
library(arrow)
library(fs)
library(here)

exclusion_flow_chart <- function(vaccine_name, threshold_year = "2013") {

  
  output_dir <- here("output", vaccine_name, "flow_chart")
  fs::dir_create(output_dir)

  # Define exclusion criteria
  exclusions <- c(
    exclude_not_mf_sex = "Non male/female sex",
    exclude_missing_imd = "Missing IMD",
    exclude_missing_region = "Missing region",
    exclude_died = "Died before index date",
    exclude_deregister = "Deregistered before index date"
  )

  # Additional exclusions for main population
  if (threshold_year == "2013") {
    exclusions <- c(
      exclusions,
      exclude_shingles = "Shingles 28 days before threshold",
      exclude_past_vax = "Previous shingles vax",
      exclude_immunosuppressed = "Immunosuppressed",
      dementia_exclude_before_threshold = "History of dementia before threshold date",
      dementia_exclude_bw_threshold_index = "Dementia diagnosis between threshold and index dates"
    )
  }

  # Read data
  df <- read_feather(
    here::here(
      "output",
      vaccine_name,
      "processed",
      paste0("dataset_processed_", vaccine_name, "_", threshold_year, ".arrow")
    )
  ) %>%
    mutate(
      across(
        all_of(names(exclusions)),
        ~ coalesce(.x, FALSE)
      )
    )

  # Initialise flow chart
  flow_chart <- tibble(
    step = "Full population",
    remaining = nrow(df)
  )

  # Apply exclusions sequentially
  for (variable in names(exclusions)) {
    df <- df %>%
      filter(!.data[[variable]])

    flow_chart <- add_row(
      flow_chart,
      step = exclusions[[variable]],
      remaining = nrow(df)
    )
  }

  # Apply disclosure control
  flow_chart <- flow_chart %>%
  mutate(
    remaining = sdc.rounding(replace_na(as.numeric(remaining), 0), 5),
    excluded = lag(remaining) - remaining,

    # Identify primary suppression
    suppress = !is.na(excluded) & excluded < 8,

    # Apply primary and secondary suppression
    excluded = if_else(
      suppress | lag(suppress, default = FALSE),
      NA_real_,
      excluded
    ),
    remaining = if_else(
      suppress,
      NA_real_,
      remaining
    )
  ) %>%
  select(step, excluded, remaining)

  # Export flow chart
  write_csv(
    flow_chart,
    here::here(
      "output",
      vaccine_name,
      "flow_chart",
      paste0("flow_chart_", vaccine_name, "_", threshold_year, ".csv")
    )
  )
}