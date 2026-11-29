library(dplyr)
library(readr)
library(arrow)
library(fs)
library(here)
library(lubridate)

processing <- function(threshold_date, index_date, vaccine_name, analysis) {
  
  control_conditions <- c(
    "asthma", "afib", "chd", "ckd",
    "copd", "depression", "t2dm",
    "epilepsy", "hf", "hypothyroid",
    "smi", "obese", "osteoporosis",
    "pad", "ra"
  )
  control_date_cols <- setNames(
    paste0(control_conditions, "_gp_first_date_ever"),
    control_conditions
  )
  
  df <- read_feather(
    here::here("output", vaccine_name, paste0("dataset_",vaccine_name,"_",analysis,".arrow"))
    )
  
  processed_df <- df %>%
    mutate(
      across(contains("date"), as.Date),

      # vaccine eligibility, according to date / age threshold
      shingrix_eligibility_main = between(
        date_of_birth,
        as.Date("1958-09-02"),
        as.Date("1959-09-01")),

      # Earliest date of outcomes
      dementia_first_date_ever = pmin(
        dementia_gp_first_date_ever,
        dementia_hosp_first_date_ever,
        dementia_ons_date,
        na.rm = TRUE
      ),
      dementia_charlson_first_date_ever = pmin(
        dementia_charlson_gp_first_date_ever,
        dementia_hosp_first_date_ever,
        dementia_ons_date,
        na.rm = TRUE
      ),
      dementia_exclude_first_date_ever = pmin(
        dementia_exclude_gp_first_date_ever,
        dementia_hosp_first_date_ever,
        na.rm = TRUE
      ),
      alzheimers_first_date_ever = pmin(
        alzheimers_gp_first_date_ever,
        alzheimers_hosp_first_date_ever,
        alzheimers_ons_date,
        na.rm = TRUE
      ),
      vascular_first_date_ever = pmin(
        vascular_gp_first_date_ever,
        vascular_hosp_first_date_ever,
        vascular_ons_date,
        na.rm = TRUE
      ),
      shingles_first_date_after = pmin(
        shingles_gp_first_date_after,
        shingles_hosp_first_date_after,
        na.rm = TRUE
      ),
      shingles_last_date_before = pmax(
        shingles_gp_last_date_before,
        shingles_hosp_last_date_before,
        na.rm = TRUE
      ),
      neuralgia_first_date_after = pmin(
        neuralgia_gp_first_date_after,
        neuralgia_hosp_first_date_after,
        na.rm = TRUE
      ),
      neuralgia_last_date_before = pmax(
        neuralgia_gp_last_date_before,
        neuralgia_hosp_last_date_before,
        na.rm = TRUE
      ),

      # Missing data
      exclude_not_mf_sex = coalesce(!sex %in% c("male", "female"), FALSE),
      exclude_missing_imd = coalesce(imd_quintile == "unknown" | is.na(imd_quintile), FALSE),
      exclude_missing_region = coalesce(is.na(region), FALSE),

      # Previous immunosuppression / vaccination
      exclude_immunosuppressed = coalesce(immunosupp_gp_any_before, FALSE),
      exclude_past_vax = coalesce(
        zostavax_date_1 < threshold_date |
          shingrix_date_1 < threshold_date |
            shvacgp_first_date_ever < threshold_date,
        FALSE
      ),

      # Outcomes before threshold
      dementia_exclude_before_threshold = coalesce(
        dementia_exclude_first_date_ever <= threshold_date |
        dementia_hosp_first_date_ever <= threshold_date,
        FALSE
      ),
      dementia_exclude_bw_threshold_index = coalesce(
        (dementia_exclude_first_date_ever > threshold_date & 
          dementia_exclude_first_date_ever <= index_date) |
        (dementia_hosp_first_date_ever > threshold_date &
          dementia_hosp_first_date_ever <= index_date),
        FALSE
      ),
      shingles_before_threshold = coalesce(
        shingles_last_date_before >= threshold_date - 28,
        FALSE
      ),
      neuralgia_before_threshold = coalesce(
        neuralgia_last_date_before < threshold_date,
        FALSE
      ),

      # Died / deregistered between threshold and index date
      exclude_died = coalesce(!is.na(date_of_death) & (date_of_death <= index_date), FALSE),
      exclude_deregister = coalesce(!is.na(reg_end_date) & (reg_end_date <= index_date), FALSE),

      # Flag for exclusions common to all analyses
      common_exclusions_w_dementia = coalesce(
        shingles_before_threshold |
          dementia_exclude_before_threshold |
          dementia_exclude_bw_threshold_index |
          exclude_died |
          exclude_deregister |
          exclude_not_mf_sex |
          exclude_past_vax |
          exclude_immunosuppressed |
          exclude_missing_imd |
          exclude_missing_region,
        FALSE
      ),
      common_exclusions_wo_dementia = coalesce(
        shingles_before_threshold |
          exclude_immunosuppressed |
          exclude_missing_imd |
          exclude_missing_region |
          exclude_not_mf_sex |
          exclude_past_vax |
          exclude_deregister |
          exclude_died, 
        FALSE
      ),
      no_common_exclusions = coalesce(
        !shingles_before_threshold &
          !dementia_exclude_before_threshold &
          !dementia_exclude_bw_threshold_index &
          !exclude_not_mf_sex &
          !exclude_past_vax &
          !exclude_immunosuppressed &
          !exclude_missing_imd &
          !exclude_missing_region &
          !exclude_died &
          !exclude_deregister,
        FALSE
      ),
      no_exclusions_control = coalesce(
          !exclude_not_mf_sex &
          !exclude_missing_imd &
          !exclude_missing_region &
          !exclude_died &
          !exclude_deregister,
        FALSE
      ),
      # Control conditions before threshold
      across(
        all_of(control_date_cols),
        ~ coalesce(.x <= threshold_date, FALSE),
        .names = "{.col}_before_threshold"
      ),

      # Vaccinations/prescriptions 5 years before threshold
      fluvax_before_threshold = coalesce(
        fluvax_last_date_before >= threshold_date - years(5) &
          fluvax_last_date_before <= threshold_date,
        FALSE
      ),
      pneumovax_before_threshold = coalesce(
        pneumovax_last_date_before >= threshold_date - years(5) &
          pneumovax_last_date_before <= threshold_date,
        FALSE
      ),
      statins_before_threshold = coalesce(
        statins_rx_last_date_before >= threshold_date - years(5) &
          statins_rx_last_date_before <= threshold_date,
        FALSE
      ),
      antihypertensives_before_threshold = coalesce(
        antihypertensives_rx_last_date_before >= threshold_date - years(5) &
          antihypertensives_rx_last_date_before <= threshold_date,
        FALSE
      ),
      cognitive_impair_before_threshold = coalesce(
        cognitive_impair_gp_last_date_before <= threshold_date,
        FALSE
      ),
      smoker_before_threshold = coalesce(
        smoker_gp_last_date_before <= threshold_date |
          past_smoker_gp_last_date_before <= threshold_date,
        FALSE
      ),
      lrti_before_threshold = coalesce(
        lrti_gp_last_date_before <= threshold_date,
        FALSE
      ),
      stroke_before_threshold = coalesce(
        stroke_gp_last_date_before <= threshold_date,
        FALSE
      ),
      tia_before_threshold = coalesce(
        tia_gp_last_date_before <= threshold_date,
        FALSE
      ),
    ) %>%
    select(
      -c(
        immunosupp_gp_any_before,
        antihypertensives_rx_last_date_before,
        statins_rx_last_date_before,
        fluvax_last_date_before,
        pneumovax_last_date_before,
        shingles_gp_last_date_before,
        alzheimers_gp_first_date_ever,
        vascular_gp_first_date_ever,
        alzheimers_hosp_first_date_ever,
        vascular_hosp_first_date_ever,
        dementia_exclude_gp_first_date_ever,
        dementia_hosp_first_date_ever,
        neuralgia_hosp_first_date_after,
        neuralgia_hosp_last_date_before,
        shingles_hosp_first_date_after,
        shingles_hosp_last_date_before,
        dementia_ons_date,
        alzheimers_ons_date,
        vascular_ons_date,
        lrti_gp_last_date_before,
        smoker_gp_last_date_before,
        past_smoker_gp_last_date_before,
        cognitive_impair_gp_last_date_before,
        dementia_exclude_first_date_ever,
        stroke_gp_last_date_before,
        tia_gp_last_date_before
      )
    )

  arrow::write_feather(
    processed_df,
    here::here(
      "output", vaccine_name, "processed",
      paste0("dataset_processed_", vaccine_name, "_", analysis, ".arrow")
      ),
    compression="zstd"
    )

    return(processed_df)
  
}