library(here)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(recipes)
library(ggplot2)

#################################################################
##                        Read in data.                        ##
#################################################################
data <-
  read_csv(
    here(
      "2_visualize_missing_descriptive", "output", "2_vera_chrrwphi_2016.csv.gz"
    )
  )

##################################################################
##                        Make data wide                        ##
##################################################################
data_wide <-
  data |>
  select(-start_year, -release_year) |>
  filter(end_year >= 2002) |>
  pivot_wider(
    id_cols = c("full_fips", "end_year"),
    names_from = "variable",
    values_from = "values"
  ) |>
  select(
    -population, -total_pop_15to64, -school_funding_adequacy_2023,
    -total_jail_pop_dcrp, -total_jail_adm_dcrp,
    -percentage_of_households_with_overcrowding,
    -percentage_of_households_with_lack_of_kitchen_or_plumbing,
    -percentage_of_households_with_high_housing_costs
  )

##################################################################
##    Nest the variables within year and create list-columns    ##
##################################################################
keep_complete_obs <- function(df, cols) {
  # Keep only columns to be used for generating the PCA.
  # Drop rows with a missing value on any column.
  df <-
    df |>
    select(any_of(cols)) |> 
    filter(if_all(everything(), function(col) {!is.na(col)}))
  
  # As long as the data frame is not empty, return the resulting data frame.
  if(nrow(df) != 0) {
    return(df)
  } else {
    return(tibble())
  }
}

data_wide_nest <-
  data_wide |>
  nest(.by = end_year, .key = "full_data_frame") |>
  arrange(end_year) |>
  mutate(
    pca_health =
      map(
        full_data_frame,
        keep_complete_obs,
        cols =
          c(
            "low_birthweight", "teen_births", "child_mortality",
            "infant_mortality"
          )
      ),
    pca_dis =
      map(
        full_data_frame,
        keep_complete_obs,
        cols = 
          c(
            "unemployment", "children_in_poverty", "median_household_income",
            "children_in_single-parent_households"
          )
      )
  )

#################################################################
##                 Fit PCA model for each year                 ##
#################################################################
pca_recipe <- function(df) {
  recipe(~ ., data = df) |>
    step_normalize(all_predictors()) |>
    step_pca(all_predictors())
}

data_pca <-
  data_wide_nest |>
  filter(end_year >= 2010) |>
  mutate(
    across(matches("pca_"), function(list_col) {map(list_col, pca_recipe)}),
    across(matches("pca_"), function(list_col) {map(list_col, prep)}),
    across(
      matches("pca_"),
      function(list_col) {map(list_col, tidy, number = 2, type = "coef")},
      .names = "tidy_{.col}"
    ),
    across(
      matches("^pca_"),
      function(list_col) {map(list_col, tidy, number = 2, type = "variance")},
      .names = "variance_{.col}"
    )
  )

#################################################################
##                        Graph results                        ##
#################################################################
pca_variance_graphs <-
  pmap(
    list(
      as.list(select(data_pca, matches("variance"))),
      as.list(colnames(select(data_pca, matches("variance"))))
    ),
    # Iterate through each list-column where each list-column is a different PCA model.
    function(list_col, pca_col_name) {
      pmap(
        list(
          list_col,
          as.list(data_pca$end_year)
        ),
        # Iterate through each year of the current PCA model.
        function(pca_variance, year, pca) {
          if(nrow(pca_variance) != 0) {
            pca_variance |>
              select(-id) |>
              filter(terms %in% c("cumulative percent variance", "percent variance")) |>
              pivot_wider(id_cols = component, names_from = terms, values_from = value) |>
              ggplot() +
              geom_bar(aes(x = component, y = `percent variance`), stat = "identity") +
              geom_point(aes(x = component, y = `cumulative percent variance`)) +
              geom_line(aes(x = component, y = `cumulative percent variance`)) +
              theme_bw() +
              labs(title = paste0("PCA Model: ", pca, "\nYear: ", year)) +
              scale_y_continuous(breaks = seq(0, 100, 10))
          }
        },
        pca = pca_col_name
      )
    }
  )

pca_variable_loadings <-
  map(
    colnames(select(data_pca, matches("^pca_"))),
    function(pca_model_name) {
      pmap(
        list(
          as.list(data_pca[[paste0("tidy_", pca_model_name)]]),
          as.list(data_pca[[paste0("variance_", pca_model_name)]]),
          as.list(data_pca$end_year)
        ),
        function(tidy_pca, pca_variance, year, pca_model) {
          if(nrow(pca_variance) != 0) {
            pca_variance <-
              pca_variance |>
              mutate(component = paste0("PC", component)) |>
              select(-id) |>
              filter(terms == "percent variance") |>
              rename(percent_variance = value) |>
              select(-terms) |>
              mutate(title = factor(paste0(component, ": ", round(percent_variance, 2))))
            
            join <- full_join(pca_variance, tidy_pca, by = "component")
            
            join |>
              mutate(component = as.numeric(str_remove_all(component, "PC"))) |>
              ggplot(aes(x = terms, y = value)) +
              geom_bar(stat = "identity") +
              facet_wrap(~title) +
              theme_bw() +
              coord_flip() +
              labs(title = paste0("PCA Model: ", pca_model, "\nYear: ", year))
          }
        },
        pca_model = pca_model_name
      )
    }
  )

pca_across_time <-
  map(
    colnames(select(data_pca, matches("^pca_"))),
    function(pca_model_name) {
      pmap(
        list(
          as.list(data_pca[[paste0("tidy_", pca_model_name)]]),
          as.list(data_pca[[paste0("variance_", pca_model_name)]]),
          as.list(data_pca$end_year)
        ),
        function(tidy_pca, pca_variance, year) {
          pca_variance <-
            pca_variance |>
            mutate(component = paste0("PC", component)) |>
            select(-id) |>
            filter(terms == "cumulative percent variance") |>
            rename(cumulative_percent_variance = value) |>
            select(-terms) |>
            mutate(threshold = cumulative_percent_variance <= 80) |>
            mutate(
              keep =
                case_when(
                  threshold ~ T,
                  !threshold & !lag(threshold) ~ F,
                  !threshold & lag(threshold) ~ T
                )
            ) |>
            filter(keep) |>
            select(-threshold, -keep)
          
          join <-
            left_join(pca_variance, tidy_pca, by = "component") |>
            mutate(year = year) |>
            select(-id) |>
            mutate(
              terms =
                case_when(
                  terms == "child_mortality" ~ "Child Mortality",
                  terms == "infant_mortality" ~ "Infant Mortality",
                  terms == "low_birthweight" ~ "Low Birthweight",
                  terms == "teen_births" ~ "Teen Births",
                  terms == "children_in_poverty" ~ "Children in Poverty",
                  terms == "children_in_single-parent_households" ~ "Children in Single-Parent Households",
                  terms == "median_household_income" ~ "Median Household Income",
                  terms == "unemployment" ~ "Unemployment"
                )
            )
        }
      ) |>
        bind_rows()
    }
  ) |>
  set_names(colnames(select(data_pca, matches("^pca_"))))

saveRDS(
  pca_across_time,
  file = here("3_analyze_end_year", "output", "5_pca_models.Rds")
)
