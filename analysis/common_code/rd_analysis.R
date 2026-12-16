# Load libraries ----
library(rdrobust)

# Define function ----
rd_analysis <- function(
  data,
  design = c("sharp", "fuzzy"),
  bandwidth,
  bias_bandwidth,
  threshold,
  kernel = "triangular",
  polynomial = 1,
  dependent,
  running,
  fuzzy_date = NULL,
  index,
  end
) {
  ## Validate function inputs ----
  rd_input_checks(
    fn = "rd_analysis",
    data = data,
    design = design,
    bandwidth = bandwidth,
    bias_bandwidth = bias_bandwidth,
    threshold = threshold,
    kernel = kernel,
    polynomial = polynomial,
    dependent = dependent,
    running = running,
    fuzzy_date = fuzzy_date,
    end = end
  )

  ## Make fuzzy ----
  data$fuzzy <- dplyr::if_else(
    dplyr::between(data[[fuzzy_date]], threshold, index),
    1L,
    0L,
    missing = 0L
  )

  ## Apply end date to dependent variable and make it binary ----
  if (end == threshold) {
    data <- data |>
      dplyr::mutate(
         dependent_binary = !is.na(.data[[dependent]]) &
          .data[[dependent]] <= threshold
      )
  } else {
    data <- data |>
      dplyr::mutate(
        dependent_binary = !is.na(.data[[dependent]]) &
          .data[[dependent]] >= index &
          .data[[dependent]] <= pmin(pat_end_date, end)
      )
  }
  
  ## Make results dataframe ----
  results <- list()

  ## Run sharp RD ----
  if ("sharp" %in% design) {
    rd_sharp <- rdrobust(
      y = data[["dependent_binary"]],
      x = data[[running]],
      p = polynomial,
      kernel = kernel,
      vce = "hc0",
      c = 0,
      h = bandwidth,
      b = bias_bandwidth
    )
    results[["sharp"]] <- extract_rd_results(rd = rd_sharp, design = "sharp")
  }

  ## Run fuzzy RD ----
  if ("fuzzy" %in% design) {
    rd_fuzzy <- rdrobust(
      y = data[["dependent_binary"]],
      x = data[[running]],
      fuzzy = data[["fuzzy"]],
      p = polynomial,
      kernel = kernel,
      vce = "hc0",
      c = 0,
      h = bandwidth,
      b = bias_bandwidth
    )
    results[["fuzzy"]] <- extract_rd_results(rd = rd_fuzzy, design = "fuzzy")
  }

  ## Return RD results ----
  rd_analysis_results <- bind_rows(results)
  return(rd_analysis_results)
}
