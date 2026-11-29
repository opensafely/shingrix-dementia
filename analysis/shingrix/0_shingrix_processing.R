library(tidyverse)
library(lubridate)
library(arrow)
library(fs)

source(here::here("analysis", "common_code", "processing.R"))

# Create output directory
fs::dir_create(
  here::here("output", "shingrix", "processed"),
  recurse = TRUE
)

df_processed_main <- processing(
  as.Date("2023-09-01"),
  as.Date("2024-03-01"),
  "shingrix",
  "main"
)
