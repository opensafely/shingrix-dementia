library(tidyverse)

source(here::here("analysis", "common_code", "utility.R"))
source(here::here("analysis", "common_code", "exclusions_flow_chart.R"))


exclusion_flow_chart(
  "shingrix", 
  "2023"
  )
