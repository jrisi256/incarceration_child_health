library(here)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(fixest)
library(recipes)
library(rsample)
library(ggplot2)
library(stringr)
library(modelsummary)

#################################################################
##                        Read in data.                        ##
#################################################################
data <-
  read_csv(
    here(
      "2_visualize_missing_descriptive",
      "output",
      "2_vera_chrrwphi_2016.csv.gz"
    )
  )

##################################################################
##                        Make data wide                        ##
##################################################################
data_wide <-
  data %>%
  select(-start_year, -release_year) %>%
  pivot_wider(
    id_cols = c("full_fips", "end_year"),
    names_from = "variable",
    values_from = "values"
  ) %>%
  select(
    -population, -total_pop_15to64, -school_funding_adequacy_2023,
    -total_jail_pop_dcrp, -total_jail_adm_dcrp,
    -percentage_of_households_with_overcrowding,
    -percentage_of_households_with_lack_of_kitchen_or_plumbing,
    -percentage_of_households_with_high_housing_costs
  ) %>%
  arrange(full_fips, end_year) %>%
  # Create lags.
  group_by(full_fips) %>%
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
  ) %>%
  ungroup() %>%
  # Prior to 2002, many of our control variables are missing.
  filter(end_year >= 2002) %>%
  rename_with(function(col) {str_replace(col, "%", "prcnt")}) %>%
  rename_with(function(col) {str_replace(col, "-", "_")})

##################################################################
##                     Estimate PCA models.                     ##
##################################################################
keep_complete_obs <- function(df, cols) {
  # Keep only columns to be used for generating the PCA.
  # Drop rows with a missing value on any column.
  df <-
    df %>%
    select("full_fips", "end_year", any_of(cols)) %>% 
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
  recipe(~ ., data = df) %>%
    step_normalize(any_of(unique(unlist(pca_cols)))) %>%
    step_pca(any_of(unique(unlist(pca_cols))), keep_original_cols = T)
}

pca_models <-
  complete_obs_pca_df %>%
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
          df %>%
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
data_wide_pca <-
  map(
    pca_models$pca_predictions,
    # Join every PCA variable to main data.
    function(df, df2) {
      df %>%
        select("full_fips", "end_year", matches("PC[0-9]+")) %>%
        full_join(df2, by = c("full_fips", "end_year"))
    },
    df2 = data_wide
  ) %>%
  # Join the new data frames together.
  reduce(
    .f =
      function(df1, df2) {
        df1 %>%
          full_join(
            select(df2, "full_fips", "end_year", matches("PC[0-9]+")),
            by = c("full_fips", "end_year")
          )
      }
  )

################################################################################
# Estimate main models.
################################################################################
estimate_main_fe_model <- function(data_arg, dep_var, ind_var, fe_var) {
  formula_str <-
    paste0(
      dep_var,
      "~",
      paste(ind_var, collapse = "+"),
      "|",
      paste(fe_var, collapse = "+")
    )
  
  model <- feols(as.formula(formula_str), data = data_arg, vcov = ~full_fips)
}

# Estimate main FE models.
main_models <-
  tibble(
    dep_vars = c("PC1_health", "PC1_health", "PC1_health"),
    ind_vars =
      list(
        c("PC1_disadvantage", "homicides", "prcnt_non_hispanic_black", "total_prison_adm_rate_lag1"),
        c("PC1_disadvantage", "homicides", "prcnt_non_hispanic_black", "total_prison_adm_rate_lag5"),
        c("PC1_disadvantage", "homicides", "prcnt_non_hispanic_black", "total_prison_adm_rate_lag10")
      ),
    fe_vars =
      list(
        c("full_fips", "end_year"),
        c("full_fips", "end_year"),
        c("full_fips", "end_year")
      ),
    model_id = c("adm_lag1", "adm_lag5", "adm_lag10")
  ) |>
  mutate(
    df = 
      pmap(
        list(dep_vars, ind_vars, fe_vars),
        function(dep_var, ind_vars, fe_vars, df) {
          df |>
            select(all_of(c(dep_var, ind_vars, fe_vars))) |>
            filter(if_all(everything(), ~ !is.na(.x)))
        },
        df = data_wide_pca
      ),
    main_model =
      pmap(list(df, dep_vars, ind_vars, fe_vars), estimate_main_fe_model)
  )

# Make predictions while systematically changing min to max.
main_model_predictions <-
  pmap(
    list(
      main_models$ind_vars,
      main_models$ind_vars,
      main_models$df,
      main_models$main_model,
      main_models$model_id
    ),
    function(ind_vars, other_vars, df, model, model_id) {
      map(
        ind_vars,
        function(ind_var, other_vars, df, model, model_id) {
          other_vars <- other_vars[other_vars != ind_var]
          tibble(
            min_max_var = ind_var,
            other_vars = list(other_vars),
            df = list(df),
            model = list(model),
            id = model_id
          )
        },
        df = df,
        other_vars = other_vars,
        model = model,
        model_id = model_id
      )
    }
  ) |>
  bind_rows() |>
  mutate(
    min_max_diff_df =
      pmap(
        list(min_max_var, other_vars, df),
        function(main_var, other_vars, df) {
          df |>
            group_by(full_fips) |>
            summarise(
              across(all_of(main_var), min, .names = "min"),
              across(all_of(main_var), max, .names = "max"),
              across(all_of(other_vars), mean)
            ) |>
            ungroup() |>
            mutate(diff = max - min, end_year = 2012)
        }
      ),
    min_max_predictions =
      pmap(
        list(min_max_var, model, min_max_diff_df),
        function(main_var_arg, model_arg, min_max_df_arg) {
          min <- min_max_df_arg |> rename_with(~ main_var_arg, .cols = "min")
          max <- min_max_df_arg |> rename_with(~ main_var_arg, .cols = "max")
          min_predictions <- predict(model_arg, min)
          max_predictions <- predict(model_arg, max)
          
          tibble(min_pred = min_predictions, max_pred = max_predictions) |>
            mutate(pred_diff = max_pred - min_pred)
        }
      )
  )

# Summarize across all counties the difference in outcomes by shifting from min to max.
summarise_main_model_predictions <-
  pmap(
    list(
      main_model_predictions$min_max_var,
      main_model_predictions$other_vars,
      main_model_predictions$min_max_diff_df,
      main_model_predictions$min_max_predictions,
      main_model_predictions$id
    ),
    function(main_var, other_vars, min_max_diff_df, min_max_pred_df, id) {
      summary_df <-
        bind_cols(min_max_diff_df, min_max_pred_df) |>
        filter(!is.na(pred_diff))
      
      summary_df |>
        summarise(
          p10_diff = quantile(diff, seq(0, 1, 0.05))[["10%"]],
          p25_diff = quantile(diff, seq(0, 1, 0.05))[["25%"]],
          median_diff = median(diff),
          p75_diff = quantile(diff, seq(0, 1, 0.05))[["75%"]],
          p90_diff = quantile(diff, seq(0, 1, 0.05))[["90%"]],
          mean_diff = mean(diff),
          p10_pred_diff = quantile(pred_diff, seq(0, 1, 0.05))[["10%"]],
          p25_pred_diff = quantile(pred_diff, seq(0, 1, 0.05))[["25%"]],
          median_pred_diff = median(pred_diff),
          p75_pred_diff = quantile(pred_diff, seq(0, 1, 0.05))[["75%"]],
          p90_pred_diff = quantile(pred_diff, seq(0, 1, 0.05))[["90%"]],
          mean_pred_diff = mean(pred_diff)
        ) |>
        mutate(main_var = main_var, other_vars = list(other_vars), id = id)
    }
  ) |>
  bind_rows()

################################################################################
# Estimate models for each Monte Carlo sub-sample.
################################################################################
estimate_fe_model <- function(data_arg, dep_var, ind_var, fe_var) {
  formula_str <-
    paste0(
      dep_var,
      "~",
      paste(ind_var, collapse = "+"),
      "|",
      paste(fe_var, collapse = "+")
    )
  
  model <- feols(as.formula(formula_str), data = analysis(data_arg), vcov = ~full_fips)
}

# Estimate a model for each Monte Carlo sub-sample.
set.seed(69)
monte_carlo_models <-
  tibble(
    dep_vars = c("PC1_health", "PC1_health", "PC1_health"),
    ind_vars =
      list(
        c("PC1_disadvantage", "homicides", "prcnt_non_hispanic_black", "total_prison_adm_rate_lag1"),
        c("PC1_disadvantage", "homicides", "prcnt_non_hispanic_black", "total_prison_adm_rate_lag5"),
        c("PC1_disadvantage", "homicides", "prcnt_non_hispanic_black", "total_prison_adm_rate_lag10")
      ),
    fe_vars =
      list(
        c("full_fips", "end_year"),
        c("full_fips", "end_year"),
        c("full_fips", "end_year")
      ),
    model_id = c("adm_lag1", "adm_lag5", "adm_lag10")
  ) |>
  mutate(
    df = 
      pmap(
        list(dep_vars, ind_vars, fe_vars),
        function(dep_var, ind_vars, fe_vars, df) {
          df |>
            select(all_of(c(dep_var, ind_vars, fe_vars))) |>
            filter(if_all(everything(), ~ !is.na(.x)))
        },
        df = data_wide_pca
      ),
    monte_carlo_splits =
      map(
        df,
        function(df_arg) {
          group_mc_cv(df_arg, group = "full_fips", prop = 0.9, times = 1000)
        }
      ),
    models =
      pmap(
        list(dep_vars, ind_vars, fe_vars, monte_carlo_splits),
        function(dep_var_arg, ind_vars_arg, fe_vars_arg, list_of_splits) {
          map(
            list_of_splits$splits,
            estimate_fe_model,
            dep_var = dep_var_arg,
            ind_var = ind_vars_arg,
            fe_var = fe_vars_arg
          )
        }
      )
  )

# Make predictions with the Monte Carlo models while changing min to max.
monte_carlo_model_predictions <-
  pmap(
    list(
      monte_carlo_models$ind_vars,
      monte_carlo_models$ind_vars,
      monte_carlo_models$df,
      monte_carlo_models$models,
      monte_carlo_models$model_id
    ),
    function(ind_vars, other_vars, df, models, model_id) {
      map(
        ind_vars,
        function(ind_var, other_vars, df, model, model_id) {
          other_vars <- other_vars[other_vars != ind_var]
          tibble(
            min_max_var = ind_var,
            other_vars = list(other_vars),
            df = list(df),
            models = list(models),
            id = model_id
          )
        },
        df = df,
        other_vars = other_vars,
        model = models,
        model_id = model_id
      )
    }
  ) |>
  bind_rows() |>
  mutate(
    min_max_diff_df =
      pmap(
        list(min_max_var, other_vars, df),
        function(main_var, other_vars, df) {
          df |>
            group_by(full_fips) |>
            summarise(
              across(all_of(main_var), min, .names = "min"),
              across(all_of(main_var), max, .names = "max"),
              across(all_of(other_vars), mean)
            ) |>
            ungroup() |>
            mutate(diff = max - min, end_year = 2012)
        }
      ),
    min_max_predictions =
      pmap(
        list(min_max_var, models, min_max_diff_df),
        function(main_var_arg, models_arg, min_max_df_arg) {
          min <- min_max_df_arg |> rename_with(~ main_var_arg, .cols = "min")
          max <- min_max_df_arg |> rename_with(~ main_var_arg, .cols = "max")
          
          map(
            models_arg,
            function(model, min_df, max_df) {
              min_predictions <- predict(model, min_df)
              max_predictions <- predict(model, max_df)
              
              tibble(min_pred = min_predictions, max_pred = max_predictions) |>
                mutate(pred_diff = max_pred - min_pred)
            },
            min_df = min,
            max_df = max
          )
        }
      )
  )

# Summarize across all counties the difference in outcomes by shifting from min to max.
summarise_mc_model_predictions <-
  pmap(
    list(
      monte_carlo_model_predictions$min_max_var,
      monte_carlo_model_predictions$other_vars,
      monte_carlo_model_predictions$min_max_diff_df,
      monte_carlo_model_predictions$min_max_predictions,
      monte_carlo_model_predictions$id
    ),
    function(main_var, other_vars, min_max_diff_df, min_max_pred_dfs, id) {
      map(
        min_max_pred_dfs,
        function(min_max_pred_df, min_max_diff_df) {
          summary_df <- bind_cols(min_max_diff_df, min_max_pred_df)
          summary_df |>
            summarise(
              p10_diff = quantile(diff, seq(0, 1, 0.05), na.rm = T)[["10%"]],
              p25_diff = quantile(diff, seq(0, 1, 0.05), na.rm = T)[["25%"]],
              median_diff = median(diff, na.rm = T),
              p75_diff = quantile(diff, seq(0, 1, 0.05), na.rm = T)[["75%"]],
              p90_diff = quantile(diff, seq(0, 1, 0.05), na.rm = T)[["90%"]],
              mean_diff = mean(diff, na.rm = T),
              p10_pred_diff = quantile(pred_diff, seq(0, 1, 0.05), na.rm = T)[["10%"]],
              p25_pred_diff = quantile(pred_diff, seq(0, 1, 0.05), na.rm = T)[["25%"]],
              median_pred_diff = median(pred_diff, na.rm = T),
              p75_pred_diff = quantile(pred_diff, seq(0, 1, 0.05), na.rm = T)[["75%"]],
              p90_pred_diff = quantile(pred_diff, seq(0, 1, 0.05), na.rm = T)[["90%"]],
              mean_pred_diff = mean(pred_diff, na.rm = T)
            ) |>
            mutate(main_var = main_var, other_vars = list(other_vars), id = id)
        },
        min_max_diff_df = min_max_diff_df
      ) |>
        bind_rows()
    }
  )

construct_cis <-
  map(
    summarise_mc_model_predictions,
    function(df_summ) {
      tibble(
        ci_025 = quantile(df_summ$mean_pred_diff, seq(0, 1, 0.005))[["2.5%"]],
        ci_975 = quantile(df_summ$mean_pred_diff, seq(0, 1, 0.005))[["97.5%"]],
        id = unique(df_summ$id),
        main_var = unique(df_summ$main_var)
      )
    }
  ) |>
  bind_rows()

################################################################################
# Construct final table of results.
################################################################################
final_table <-
  summarise_main_model_predictions |>
  select(mean_diff, mean_pred_diff, main_var, id) |>
  full_join(construct_cis, by = c("main_var", "id"))

saveRDS(
  final_table,
  file = here("3_analyze_end_year", "output", "4_prediction_table.Rds")
)
