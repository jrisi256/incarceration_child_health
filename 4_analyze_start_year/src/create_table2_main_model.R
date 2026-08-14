library(here)
library(dplyr)
library(purrr)
library(tidyr)
library(stringr)
library(modelsummary)

################################################################################
# Read in models.
################################################################################
models <-
  readRDS(here("4_analyze_start_year", "output", "1_estimated_models.Rds"))

##################################################################
##                Create table of model results.                ##
##################################################################
extract_coef <- function(model, ind_var) {
  coefs <- model$coefficients
  names(coefs) <- str_replace(names(coefs), "_lag[0-9]*", "")
  coefficient <- coefs[[ind_var]]
  return(coefficient)
}

extract_pvalue <- function(model) {
  coef_table <- as.data.frame(summary(model)$coeftable)
  coef_table <- coef_table |> mutate(var_name = rownames(coef_table))
  
  # Pull out the lagged incarceration rate p-value.
  lag <- coef_table |> filter(str_detect(var_name, "lag"))
  pvalue <- lag |> pull("Pr(>|t|)")
  return(pvalue)
}

data_wide_pvalue <-
  models |>
  filter(outcome == "PC[0-9]_health") |>
  mutate(
    across(
      matches("lag"),
      list(
        coef = function(model) {unlist(pmap(list(model, ind_variable), extract_coef))},
        pvalue = function(model) {unlist(pmap(list(model), extract_pvalue))}
      )
    )
  ) |>
  select(-matches("lag[0-9]+$|df")) |>
  pivot_longer(
    cols = matches("coef|pvalue"),
    names_to = c("lag", "statistic"),
    names_pattern = "(lag[0-9]+)_(coef|pvalue)",
    values_to = "value"
  ) |>
  pivot_wider(names_from = "statistic", values_from = "value") |>
  mutate(
    coef = signif(coef, 2),
    display_value =
      case_when(
        pvalue > 0.1 ~ as.character(coef),
        pvalue <= 0.1 & pvalue > 0.05 ~ paste0(coef, "+"),
        pvalue <= 0.05 & pvalue > 0.01 ~ paste0(coef, "*"),
        pvalue <= 0.01 & pvalue > 0.001 ~ paste0(coef, "**"),
        pvalue <= 0.001 ~ paste0(coef, "***"),
      )
  ) |>
  mutate(
    ind_variable = str_replace(str_replace(ind_variable, "total_", ""), "_rate", ""),
    controls = if_else(controls == "", "none", controls)
  ) |>
  pivot_wider(
    id_cols = "lag", names_from = "controls", values_from = "display_value"
  ) |>
  mutate(lag = paste0(str_extract(lag, "[0-9]+"), " Year Lag of Prison Admission Rate")) |>
  rename(
    "No controls" = "none",
    "Lag" = "lag",
    "Index of Neighborhood Disadvantage" = "PC1_dis",
    "Disadvantage + % Non-Hispanic Black + Homicide Rate" = "PC1_dis|non_hispanic_black|homicide"
  )

datasummary_df(
  data_wide_pvalue,
  output =
    here("4_analyze_start_year", "output", "table2_main_model_estimates.docx")
)
