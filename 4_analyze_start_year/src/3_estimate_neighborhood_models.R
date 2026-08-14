library(here)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(fixest)
library(recipes)
library(stringr)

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
  # Prior to 2002, many of our control variables are missing.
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

##################################################################
##             Split counties based on disadvantage             ##
##################################################################
disadvantage_halves <-
  data_wide_pca %>%
  group_by(full_fips) %>%
  summarise(mean_advantage = mean(PC1_disadvantage, na.rm = T)) %>%
  ungroup() %>%
  mutate(
    advantaged_neighborhood =
      if_else(
        mean_advantage >= median(mean_advantage, na.rm = T),
        "Upper Half",
        "Lower Half"
      )
  )

# Most advantaged half of neighborhoods.
upper_half <-
  inner_join(
    data_wide_pca,
    disadvantage_halves %>% filter(advantaged_neighborhood == "Upper Half"),
    by = "full_fips"
  ) %>%
  select(-mean_advantage)

# Least advantaged half of neighborhoods.
lower_half <-
  inner_join(
    data_wide_pca,
    disadvantage_halves %>% filter(advantaged_neighborhood == "Lower Half"),
    by = "full_fips"
  ) %>%
  select(-mean_advantage)

saveRDS(
  bind_rows(upper_half, lower_half),
  file = here("4_analyze_start_year", "output", "3_stratified_data.Rds")
)

#################################################################
##               Create data frames for analysis               ##
#################################################################
possible_combinations <-
  expand_grid(
    ind_variable = "total_prison_adm_rate",
    controls = c("", "non_hispanic_black|homicide"),
    outcome = c("PC[0-9]_health", "teen_births", "infant_mortality", "child_mortality", "low_birthweight")
  )

upper_half_list <-
  pmap(
    list(
      possible_combinations$ind_variable,
      possible_combinations$controls,
      possible_combinations$outcome
    ),
    function(ind_var_col, control_cols, outcome_col, df) {
      # Create column regular expression.
      if(control_cols != "") {
        cols <- paste0(ind_var_col, "|", control_cols, "|", outcome_col)
        cols_no_ind <- paste0(control_cols, "|", outcome_col)
      } else if(control_cols == "") {
        cols <- paste0(ind_var_col, "|", outcome_col)
        cols_no_ind <- paste0(outcome_col)
      }
      
      # Keep only relevant columns and complete observations.
      df_new <-
        df %>%
        select("full_fips", "year", matches(cols)) %>%
        # Do not filter on the ind. variable because it changes w/ every model.
        filter(if_all(matches(cols_no_ind), function(col) {!is.na(col)}))
      
      return(df_new)
    },
    df = upper_half
  )

lower_half_list <-
  pmap(
    list(
      possible_combinations$ind_variable,
      possible_combinations$controls,
      possible_combinations$outcome
    ),
    function(ind_var_col, control_cols, outcome_col, df) {
      # Create column regular expression.
      if(control_cols != "") {
        cols <- paste0(ind_var_col, "|", control_cols, "|", outcome_col)
        cols_no_ind <- paste0(control_cols, "|", outcome_col)
      } else if(control_cols == "") {
        cols <- paste0(ind_var_col, "|", outcome_col)
        cols_no_ind <- paste0(outcome_col)
      }
      
      # Keep only relevant columns and complete observations.
      df_new <-
        df %>%
        select("full_fips", "year", matches(cols)) %>%
        # Do not filter on the ind. variable because it changes w/ every model.
        filter(if_all(matches(cols_no_ind), function(col) {!is.na(col)}))
      
      return(df_new)
    },
    df = lower_half
  )

upper_half_nest <-
  possible_combinations %>% mutate(df = upper_half_list, sample = "Upper")
lower_half_nest <-
  possible_combinations %>% mutate(df = lower_half_list, sample = "Lower")
all_halves_nest <- bind_rows(upper_half_nest, lower_half_nest)

##################################################################
##                       Estimate models.                       ##
##################################################################
estimate_model <- function(df, ind, controls, outcome, lag) {
  df <-
    df |>
    mutate(
      across(-matches("full_fips|year"), function(col){scale(col)[,1]})
    )
  
  if(controls != "") {
    cols <- paste0(ind, "_lag", lag, "$|", controls)
  } else if(controls == "") {
    cols <- paste0(ind, "_lag", lag, "$")
  }
  
  ind_vars <- colnames(df)[str_detect(colnames(df), cols)]
  
  dep_var <-
    case_when(
      outcome == "teen_births" ~ "teen_births~",
      outcome == "low_birthweight" ~ "low_birthweight~",
      outcome == "child_mortality" ~ "child_mortality~",
      outcome == "infant_mortality" ~ "infant_mortality~",
      outcome == "PC[0-9]_health" ~ "PC1_health~",
      outcome == "children_in_poverty" ~ "children_in_poverty~",
      outcome == "homicides" ~ "homicides~"
    )
  
  formula <-
    paste(dep_var, paste(ind_vars, collapse = "+"), "| full_fips + year")
  model <- feols(as.formula(formula), data = df, vcov = ~full_fips)
  return(model)
}

all_halves_models <-
  all_halves_nest %>%
  mutate(
    lag1 = pmap(list(df, ind_variable, controls, outcome), estimate_model, lag = 1),
    lag2 = pmap(list(df, ind_variable, controls, outcome), estimate_model, lag = 2),
    lag3 = pmap(list(df, ind_variable, controls, outcome), estimate_model, lag = 3),
    lag4 = pmap(list(df, ind_variable, controls, outcome), estimate_model, lag = 4),
    lag5 = pmap(list(df, ind_variable, controls, outcome), estimate_model, lag = 5),
    lag6 = pmap(list(df, ind_variable, controls, outcome), estimate_model, lag = 6),
    lag7 = pmap(list(df, ind_variable, controls, outcome), estimate_model, lag = 7),
    lag8 = pmap(list(df, ind_variable, controls, outcome), estimate_model, lag = 8),
    lag9 = pmap(list(df, ind_variable, controls, outcome), estimate_model, lag = 9),
    lag10 = pmap(list(df, ind_variable, controls, outcome), estimate_model, lag = 10)
  )

saveRDS(
  all_halves_models,
  file =
    here("4_analyze_start_year", "output", "3_estimated_stratified_models.Rds")
)
