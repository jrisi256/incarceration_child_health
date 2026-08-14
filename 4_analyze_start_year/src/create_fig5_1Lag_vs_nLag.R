library(here)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(stringr)

################################################################################
# Read in models.
################################################################################
models <-
  readRDS(
    here("4_analyze_start_year", "output", "2_estimated_mult_lag_models.Rds")
  )

#################################################################
##  Create a table where we have the extracted lagged values.  ##
#################################################################
extract_ci_upper <- function(model, ind_var) {
  ci_df <- confint(model, level = 0.95)
  ci_df <-
    ci_df |>
    mutate(variable = rownames(ci_df)) |>
    filter(variable == ind_var)
  ci_upper <- ci_df[["97.5 %"]]
  return(ci_upper)
}

extract_ci_lower <- function(model, ind_var) {
  ci_df <- confint(model, level = 0.95)
  ci_df <-
    ci_df |>
    mutate(variable = rownames(ci_df)) |>
    filter(variable == ind_var)
  ci_lower <- ci_df[["2.5 %"]]
  return(ci_lower)
}

extract_lags <- function(model) {
  if(class(model) == "list") {model <- model[[1]]}
  
  coef_table <- as.data.frame(summary(model)$coeftable)
  coef_table <- coef_table |> mutate(var_name = rownames(coef_table))
  
  # Pull out lag 1.
  lag_1 <- coef_table |> filter(str_detect(var_name, "^total.*lag1$"))
  if(nrow(lag_1) != 0) {
    coef_lag_1 <- lag_1 |> pull(Estimate)
    pvalue_lag_1 <- lag_1 |> pull("Pr(>|t|)")
    ci_upper_lag_1 <- extract_ci_upper(model, lag_1 |> pull(var_name))
    ci_lower_lag_1 <- extract_ci_lower(model, lag_1 |> pull(var_name))
  } else {
    coef_lag_1 <- NA_real_
    pvalue_lag_1 <- NA_real_
    ci_upper_lag_1 <- NA_real_
    ci_lower_lag_1 <- NA_real_
  }
  
  # Pull out lag n
  lag_n <- coef_table |> filter(str_detect(var_name, "^total.*lag[2-9]|^total.*lag10"))
  if(nrow(lag_n != 0)) {
    coef_lag_n <- lag_n |> pull(Estimate)
    pvalue_lag_n <- lag_n |> pull("Pr(>|t|)")
    ci_upper_lag_n <- extract_ci_upper(model, lag_n |> pull(var_name))
    ci_lower_lag_n <- extract_ci_lower(model, lag_n |> pull(var_name))
  } else {
    coef_lag_n <- NA_real_
    pvalue_lag_n <- NA_real_
    ci_upper_lag_n <- NA_real_
    ci_lower_lag_n <- NA_real_
  }
  
  # Pull out isolated lag1.
  iso_lag <- coef_table |> filter(str_detect(var_name, "isolated"))
  if(nrow(iso_lag) != 0) {
    coef_iso_lag <- iso_lag |> pull(Estimate)
    pvalue_iso_lag <- iso_lag |> pull("Pr(>|t|)")
    ci_upper_iso_lag <- extract_ci_upper(model, iso_lag |> pull(var_name))
    ci_lower_iso_lag <- extract_ci_lower(model, iso_lag |> pull(var_name))
  } else {
    coef_iso_lag <- NA_real_
    pvalue_iso_lag <- NA_real_
    ci_upper_iso_lag <- NA_real_
    ci_lower_iso_lag <- NA_real_
  }
  
  df <-
    tibble(
      coef_lag_1 = coef_lag_1, pvalue_lag_1 = pvalue_lag_1,
      ci_upper_lag_1 = ci_upper_lag_1, ci_lower_lag_1 = ci_lower_lag_1,
      coef_lag_n = coef_lag_n, pvalue_lag_n = pvalue_lag_n,
      ci_upper_lag_n = ci_upper_lag_n, ci_lower_lag_n = ci_lower_lag_n,
      coef_iso_lag = coef_iso_lag, pvalue_iso_lag = pvalue_iso_lag,
      ci_upper_iso_lag = ci_upper_iso_lag, ci_lower_iso_lag = ci_lower_iso_lag
    )
  
  return(df)
}

lag_progression_table <-
  models |>
  select(-matches("df")) |>
  unnest_wider(matches("lag[2-9]$|lag10$"), names_sep = "_") |>
  pivot_longer(
    cols = matches("lag"), names_to = "model_name", values_to = "model"
  ) |>
  mutate(lag_table = map(model, extract_lags)) |>
  select(-model) |>
  unnest_wider(lag_table) |>
  pivot_longer(
    cols = matches("coef_"),
    names_to = "statistic",
    values_to = "value"
  ) |>
  filter(!is.na(value)) |>
  separate_wider_delim(
    model_name, delim = "_", names = c("lag", "lag_type", "lag_number")
  ) |>
  mutate(
    lag = as.numeric(str_remove(lag, "lag")),
    pvalue =
      case_when(
        statistic == "coef_lag_1" ~ pvalue_lag_1,
        statistic == "coef_lag_n" ~ pvalue_lag_n,
        statistic == "coef_iso_lag" ~ pvalue_iso_lag
      ),
    ci_upper =
      case_when(
        statistic == "coef_lag_1" ~ ci_upper_lag_1,
        statistic == "coef_lag_n" ~ ci_upper_lag_n,
        statistic == "coef_iso_lag" ~ ci_upper_iso_lag
      ),
    ci_lower =
      case_when(
        statistic == "coef_lag_1" ~ ci_lower_lag_1,
        statistic == "coef_lag_n" ~ ci_lower_lag_n,
        statistic == "coef_iso_lag" ~ ci_lower_iso_lag
      ),
    significant = if_else(pvalue <= 0.05, "Significant", "Not Significant")
  ) |>
  select(-matches("pvalue_|ci_upper_|ci_lower_")) |>
  mutate(
    controls =
      case_when(
        controls == "none" ~ "No Controls",
        controls == "PC1_dis" ~ "Index of Neighborhood Disadvantage",
        controls == "PC1_dis|non_hispanic_black|homicide" ~
          "Disadvantage + % Non-Hispanic Black + Homicide Rate"
      ),
    statistic =
      case_when(
        statistic == "coef_iso_lag" ~ "Residualized 1-year lag",
        statistic == "coef_lag_n" ~ "Nth-year lag (corresponds to x-axis)",
        statistic == "coef_lag_1" ~ "1-year lag"
      )
  ) |>
  mutate(
    controls =
      factor(
        controls,
        levels =
          c(
            "No Controls",
            "Index of Neighborhood Disadvantage",
            "Disadvantage + % Non-Hispanic Black + Homicide Rate"
          )
      ),
    lag_type =
      case_when(
        lag_type == "isolate" ~ "Model estimated with residualized portion of lag-1",
        lag_type == "noIsolate" ~ "Model estimated with normal lag-1"
      ),
    lag_number =
      case_when(
        lag_number == "oneLag" ~ "Estimated without 1-year lag",
        lag_number == "twoLag" ~ "Estimated with 1-year lag"
      )
  )

no_isolate_graph <-
  lag_progression_table |>
  filter(
    lag_type == "Model estimated with normal lag-1",
    #statistic == "Nth-year lag (corresponds to x-axis)",
    lag_number == "Estimated with 1-year lag",
  ) |>
  select(-lag_type) |>
  ggplot(aes(x = lag, y = value)) +
  geom_point(aes(shape = statistic, color = significant), size = 4) +
  geom_line(aes(lty = statistic, group = statistic), alpha = 0.4) +
  labs(
    x = "Lag",
    y = "Coefficient",
    color = "Significance",
    shape = "Lag structure",
    lty = "Lag structure"
  ) +
  facet_wrap(~controls) +
  scale_x_continuous(breaks = c(0:10)) +
  geom_hline(yintercept = 0) +
  theme_bw() + 
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 15),
    title = element_text(size = 15),
    strip.text = element_text(size = 10),
    legend.text = element_text(size = 11)
  )

ggsave(
  here("4_analyze_start_year", "output", "fig5_1Lag_vs_nLag.png"),
  no_isolate_graph,
  height = 5,
  width = 18
)
