library(here)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(fixest)
library(stringr)
library(recipes)

#################################################################
##                        Read in data.                        ##
#################################################################
data_end_year <-
  read_csv(
    here(
      "2_visualize_missing_descriptive", "output", "2_vera_chrrwphi_2016.csv.gz"
    )
  ) |>
  filter(
    !(
      variable %in%
        c(
          "low_birthweight",
          "teen_births",
          "child_mortality",
          "infant_mortality"
        )
    )
  ) |>
  rename(year = end_year) |>
  select(-start_year, -release_year)

data_start_year <-
  read_csv(
    here(
      "1_clean_chrr_wphi",
      "output",
      "4_dedupe_start_end",
      "longitudinal_late_start_year_max.csv.gz"
    )
  ) |>
  filter(
    stem == "raw_value",
    race == "all",
    variable %in%
      c(
        "low_birthweight",
        "teen_births",
        "child_mortality",
        "infant_mortality"
      )
  ) |>
  rename(year = start_year) |>
  select(
    -end_year, -release_year, -stem, -race, -matches("long"), -matches("dedupe")
  )

data <- bind_rows(data_start_year, data_end_year)

##################################################################
##                        Make data wide                        ##
##################################################################
data_wide <-
  data |>
  pivot_wider(
    id_cols = c("full_fips", "year"),
    names_from = "variable",
    values_from = "values"
  ) |>
  select(
    -population, -total_pop_15to64, -school_funding_adequacy_2023,
    -total_jail_pop_dcrp, -total_jail_adm_dcrp,
    -percentage_of_households_with_overcrowding,
    -percentage_of_households_with_lack_of_kitchen_or_plumbing,
    -percentage_of_households_with_high_housing_costs
  ) |>
  arrange(full_fips, year) |>
  # Create lags.
  group_by(full_fips) |>
  mutate(
    across(
      .cols = matches("prison_pop|prison_adm|jail_pop|jail_adm"),
      list(
        lag1 = ~ lag(.x, n = 1),
        lag2 = ~ lag(.x, n = 2),
        lag3 = ~ lag(.x, n = 3),
        lag4 = ~ lag(.x, n = 4),
        lag5 = ~ lag(.x, n = 5),
        lag6 = ~ lag(.x, n = 6),
        lag7 = ~ lag(.x, n = 7),
        lag8 = ~ lag(.x, n = 8),
        lag9 = ~ lag(.x, n = 9),
        lag10 = ~ lag(.x, n = 10)
      )
    )
  ) |>
  ungroup() |>
  # Prior to 2000, many of our control variables are missing.
  filter(year >= 2000) |>
  rename_with(function(col) {str_replace(col, "%", "prcnt")}) |>
  rename_with(function(col) {str_replace(col, "-", "_")})

##################################################################
##                     Estimate PCA models.                     ##
##################################################################
keep_complete_obs <- function(df, cols) {
  # Keep only columns to be used for generating the PCA.
  # Drop rows with a missing value on any column.
  df <-
    df |>
    select("full_fips", "year", any_of(cols)) |> 
    filter(if_all(everything(), function(col) {!is.na(col)}))
  
  # As long as the data frame is not empty, return the resulting data frame.
  if(nrow(df) != 0) {
    return(df)
  } else {
    return(tibble())
  }
}

pca_vars <-
  list(
    "health" =
      c(
        "low_birthweight", "teen_births", "child_mortality", "infant_mortality"
      ),
    "disadvantage" =
      c(
        "unemployment", "children_in_poverty", "median_household_income",
        "children_in_single_parent_households"
      )
  )

complete_obs_pca <- map(.x = pca_vars, .f = keep_complete_obs, df = data_wide)
complete_obs_pca_df <-
  tibble(
    pca = names(complete_obs_pca),
    df = unname(complete_obs_pca)
  )

pca_recipe <- function(df, pca_cols = pca_vars) {
  recipe(~ ., data = df) |>
    step_normalize(any_of(unique(unlist(pca_cols)))) |>
    step_pca(any_of(unique(unlist(pca_cols))), keep_original_cols = T)
}

pca_models <-
  complete_obs_pca_df |>
  mutate(
    # Create the recipe.
    recipes = map(df, pca_recipe),
    # Estimate the model.
    models = map(recipes, prep),
    # Generate PCA values of for each observation.
    pca_predictions = map(models, juice),
    # Rename PCA variables so I can distinguish between them.
    pca_predictions =
      pmap(
        list(pca_predictions, pca),
        function(df, pca_name) {
          df |>
            rename_with(
              function(col) {paste0(col, "_", pca_name, recycle0 = T)},
              matches("PC[0-9]+")
            )
        }
      )
  )

#################################################################
##               Create data frames for analysis               ##
#################################################################
# Full data.
data_wide_pca <-
  map(
    pca_models$pca_predictions,
    # Join every PCA variable to main data.
    function(df, df2) {
      df |>
        select("full_fips", "year", matches("PC[0-9]+")) |>
        full_join(df2, by = c("full_fips", "year"))
    },
    df2 = data_wide
  ) |>
  # Join the new data frames together.
  reduce(
    .f =
      function(df1, df2) {
        df1 |>
          full_join(
            select(df2, "full_fips", "year", matches("PC[0-9]+")),
            by = c("full_fips", "year")
          )
      }
  )

possible_combinations <-
  expand_grid(
    ind_variable = "total_prison_adm_rate",
    controls = c("none", "PC1_dis", "PC1_dis|non_hispanic_black|homicide"),
    outcome = "PC1_health"
  )

data_wide_list <-
  pmap(
    list(
      possible_combinations$ind_variable,
      possible_combinations$controls,
      possible_combinations$outcome
    ),
    function(ind_var_col, control_cols, outcome_col, df) {
      # Create column regular expression.
      if(control_cols != "none") {
        cols <- paste0(ind_var_col, "|", control_cols, "|", outcome_col)
        cols_no_ind <- paste0(control_cols, "|", outcome_col)
      } else if(control_cols == "none") {
        cols <- paste0(ind_var_col, "|", outcome_col)
        cols_no_ind <- paste0(outcome_col)
      }
      
      # Keep only relevant columns and complete observations.
      df_new <-
        df |>
        select("full_fips", "year", matches(cols)) |>
        # Do not filter on the ind. variable because it changes w/ every model.
        filter(if_all(matches(cols_no_ind), function(col) {!is.na(col)}))
      
      return(df_new)
    },
    df = data_wide_pca
  )

data_wide_nest <- possible_combinations |> mutate(df = data_wide_list)

##################################################################
##                       Estimate models.                       ##
##################################################################
estimate_onelag_model <- function(df, ind, controls, outcome, lag) {
  # Standardize variables.
  df <-
    df |>
    mutate(
      across(-matches("full_fips|year"), function(col){scale(col)[,1]})
    )
  
  ind_var <- paste0(ind, "_lag", lag, "$|")
  cols <- paste0(ind_var, controls)
  ind_vars <- colnames(df)[str_detect(colnames(df), cols)]
  dep_var <- paste0(outcome, "~")
  
  formula <-
    paste(dep_var, paste(ind_vars, collapse = "+"), "| full_fips + year")
  print(formula)
  model <- feols(as.formula(formula), data = df, vcov = ~full_fips)
  return(model)
}

estimate_twolag_models <- function(df, ind, controls, outcome, lag) {
  # Standardize variables.
  df <-
    df |>
    mutate(
      across(-matches("full_fips|year"), function(col){scale(col)[,1]})
    )
  
  # Estimate a model and recover the isolated portion of lag 1.
  lag_var <- paste0(ind, "_lag", lag)
  iso_var <- paste0(ind, "_lag1")
  formula_iso <- paste0(iso_var, " ~ ", lag_var)
  eq_iso <- lm(as.formula(formula_iso), data = df)
  new_var_name <- paste0("isolated_", iso_var)
  
  df <-
    df %>%
    filter(!is.na(.data[[iso_var]]) & !is.na(.data[[lag_var]])) %>%
    mutate("{new_var_name}" := eq_iso$residuals)

  dep_var <- paste0(outcome, "~")
  
  # Estimate the normal model with 1-lag isolated and n-lag normal.
  cols_isoTwoLag <- paste0(new_var_name, "|", lag_var, "|", controls)
  ind_vars_isoTwoLag <- colnames(df)[str_detect(colnames(df), cols_isoTwoLag)]
  formula_isoTwoLag <-
    paste(
      dep_var,
      paste(ind_vars_isoTwoLag, collapse = "+"), "| full_fips + year"
    )
  model_isoTwoLag <- feols(as.formula(formula_isoTwoLag), data = df, vcov = ~full_fips)
  
  # Estimate the normal model with only the isolated lag.
  cols_isoLag <- paste0(new_var_name, "|", controls)
  ind_vars_isoLag <- colnames(df)[str_detect(colnames(df), cols_isoLag)]
  formula_isoLag <-
    paste(
      dep_var, paste(ind_vars_isoLag, collapse = "+"), "| full_fips + year"
    )
  model_isoLag <- feols(as.formula(formula_isoLag), data = df, vcov = ~full_fips)
  
  # Estimate the normal model with both 1-lag and n-lag normal.
  cols_twoLag <- paste0("^", iso_var, "$|", lag_var, "|", controls)
  ind_vars_twoLag <- colnames(df)[str_detect(colnames(df), cols_twoLag)]
  formula_twoLag <-
    paste(
      dep_var, paste(ind_vars_twoLag, collapse = "+"), "| full_fips + year"
    )
  model_twoLag <- feols(as.formula(formula_twoLag), data = df, vcov = ~full_fips)
  
  return(
    tibble(
      isolate_twoLag = list(model_isoTwoLag),
      isolate_oneLag = list(model_isoLag),
      noIsolate_twoLag = list(model_twoLag)
    )
  )
}

data_wide_models <-
  data_wide_nest %>%
  mutate(
    lag1_noIsolate_oneLag = pmap(list(df, ind_variable, controls, outcome), estimate_onelag_model, lag = 1),
    lag2_noIsolate_oneLag = pmap(list(df, ind_variable, controls, outcome), estimate_onelag_model, lag = 2),
    lag3_noIsolate_oneLag = pmap(list(df, ind_variable, controls, outcome), estimate_onelag_model, lag = 3),
    lag4_noIsolate_oneLag = pmap(list(df, ind_variable, controls, outcome), estimate_onelag_model, lag = 4),
    lag5_noIsolate_oneLag = pmap(list(df, ind_variable, controls, outcome), estimate_onelag_model, lag = 5),
    lag6_noIsolate_oneLag = pmap(list(df, ind_variable, controls, outcome), estimate_onelag_model, lag = 7),
    lag7_noIsolate_oneLag = pmap(list(df, ind_variable, controls, outcome), estimate_onelag_model, lag = 6),
    lag8_noIsolate_oneLag = pmap(list(df, ind_variable, controls, outcome), estimate_onelag_model, lag = 8),
    lag9_noIsolate_oneLag = pmap(list(df, ind_variable, controls, outcome), estimate_onelag_model, lag = 9),
    lag10_noIsolate_oneLag = pmap(list(df, ind_variable, controls, outcome), estimate_onelag_model, lag = 10),
    lag2 = pmap(list(df, ind_variable, controls, outcome), estimate_twolag_models, lag = 2),
    lag3 = pmap(list(df, ind_variable, controls, outcome), estimate_twolag_models, lag = 3),
    lag4 = pmap(list(df, ind_variable, controls, outcome), estimate_twolag_models, lag = 4),
    lag5 = pmap(list(df, ind_variable, controls, outcome), estimate_twolag_models, lag = 5),
    lag6 = pmap(list(df, ind_variable, controls, outcome), estimate_twolag_models, lag = 6),
    lag7 = pmap(list(df, ind_variable, controls, outcome), estimate_twolag_models, lag = 7),
    lag8 = pmap(list(df, ind_variable, controls, outcome), estimate_twolag_models, lag = 8),
    lag9 = pmap(list(df, ind_variable, controls, outcome), estimate_twolag_models, lag = 9),
    lag10 = pmap(list(df, ind_variable, controls, outcome), estimate_twolag_models, lag = 10)
  )

saveRDS(
  data_wide_models,
  file =
    here("4_analyze_start_year", "output", "2_estimated_mult_lag_models.Rds")
)
