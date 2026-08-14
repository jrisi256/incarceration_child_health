library(here)
library(dplyr)
library(purrr)
library(tidyr)
library(stringr)
library(ggplot2)

################################################################################
# Read in models.
################################################################################
models <-
  readRDS(here("4_analyze_start_year", "output", "1_estimated_models.Rds"))

################################################################################
# Extract coefficients and confidence intervals.
################################################################################
extract_coef <- function(model, ind_var) {
  coefs <- model$coefficients
  names(coefs) <- str_replace(names(coefs), "_lag[0-9]*", "")
  coefficient <- coefs[[ind_var]]
  return(coefficient)
}

extract_ci_upper <- function(model, ind_var) {
  ci_df <- confint(model, level = 0.95)
  rownames(ci_df) <- str_replace(rownames(ci_df), "_lag[0-9]*", "")
  ci_df <-
    ci_df |>
    mutate(variable = rownames(ci_df)) |>
    filter(variable == ind_var)
  ci_upper <- ci_df[["97.5 %"]]
  return(ci_upper)
}

extract_ci_lower <- function(model, ind_var) {
  ci_df <- confint(model, level = 0.95)
  rownames(ci_df) <- str_replace(rownames(ci_df), "_lag[0-9]*", "")
  ci_df <-
    ci_df |>
    mutate(variable = rownames(ci_df)) |>
    filter(variable == ind_var)
  ci_lower <- ci_df[["2.5 %"]]
  return(ci_lower)
}

data_wide_models <-
  models |>
  mutate(
    across(
      matches("lag"),
      list(
        coef =
          function(model) {
            unlist(pmap(list(model, ind_variable), extract_coef))
          },
        ciUpper =
          function(model) {
            unlist(pmap(list(model, ind_variable), extract_ci_upper))
          },
        ciLower =
          function(model) {
            unlist(pmap(list(model, ind_variable), extract_ci_lower))
          }
      )
    )
  )

################################################################################
# Create figures.
################################################################################
graph_table <-
  data_wide_models |>
  select(-matches("lag[0-9]+$|df")) |>
  pivot_longer(
    cols = matches("coef|ci"),
    names_to = c("lag", "statistic"),
    names_pattern = "(lag[0-9]+)_(coef|ciLower|ciUpper)",
    values_to = "value"
  ) |>
  pivot_wider(names_from = "statistic", values_from = "value") |>
  mutate(
    significant =
      case_when(
        ciLower > 0 & ciUpper > 0 ~ "significant",
        ciLower < 0 & ciUpper < 0 ~ "significant",
        T ~ "not significant"
      ),
    lag = as.numeric(str_replace(lag, "lag", "")),
    ind_variable =
      str_replace(str_replace(ind_variable, "total_", ""), "_rate", ""),
    controls = if_else(controls == "", "none", controls)
  ) |>
  mutate(
    outcome =
      case_when(
        outcome == "PC[0-9]_health" ~ "Index of Child's Health & Well-Being",
        outcome == "child_mortality" ~ "Child Mortality Rate",
        outcome == "infant_mortality" ~ "Infant Mortality Rate",
        outcome == "teen_births" ~ "Teen Birth Rate",
        outcome == "low_birthweight" ~ "Infant Low-Birthweight Rate"
      ),
    controls =
      case_when(
        controls == "none" ~ "No controls",
        controls == "PC1_dis" ~ "Index of Neighborhood Disadvantage",
        controls == "PC1_dis|non_hispanic_black|homicide" ~
          "Disadvantage + % Non-Hispanic Black + Homicide Rate"
      )
  )

################################################################################
# Create figure.
fig_main_model_estimates <-
  graph_table |>
  filter(outcome == "Index of Child's Health & Well-Being") |>
  mutate(
    controls =
      factor(
        controls,
        levels =
          c(
            "No controls",
            "Index of Neighborhood Disadvantage",
            "Disadvantage + % Non-Hispanic Black + Homicide Rate"
          )
      )
  ) |>
  ggplot(aes(x = lag, y = coef)) +
  geom_point(size = 3) +
  geom_line() +
  geom_errorbar(aes(ymin = ciLower, ymax = ciUpper)) +
  theme_bw() +
  geom_hline(yintercept = 0) +
  facet_wrap(~controls, nrow = 1) +
  scale_x_continuous(breaks = c(0:10)) +
  labs(
    title = paste0("Outcome: ", "Index of Child's Health & Well-Being"),
    x = "Lag of prison admission rate",
    y = "Coefficient"
  ) +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 15),
    title = element_text(size = 15),
    strip.text = element_text(size = 11)
  )

ggsave(
  here("4_analyze_start_year", "output", "fig4_main_model_estimates.png"),
  fig_main_model_estimates,
  height = 5,
  width = 15
)

################################################################################
# Create figure.
fig_supp_model_estimates <-
  graph_table |>
  filter(outcome != "Index of Child's Health & Well-Being") |>
  ggplot(aes(x = lag, y = coef)) +
  geom_point(aes(color = significant, shape = controls), size = 4) +
  geom_line(aes(group = controls, lty = controls)) +
  theme_bw() +
  geom_hline(yintercept = 0) +
  facet_wrap(~outcome, nrow = 2) +
  scale_x_continuous(breaks = c(0:10)) +
  labs(
    x = "Lag of prison admission rate",
    y = "Coefficient",
    lty = "Model specification",
    shape = "Model specification",
    color = "Significance"
  ) +
  theme(
    axis.text = element_text(size = 12),
    legend.text = element_text(size = 11),
    axis.title = element_text(size = 15),
    title = element_text(size = 15),
    strip.text = element_text(size = 11)
  )

ggsave(
  here("4_analyze_start_year", "output", "figA3_supp_model_estimates.png"),
  fig_supp_model_estimates,
  height = 8,
  width = 14
)
