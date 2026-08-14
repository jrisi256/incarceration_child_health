library(here)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(ggplot2)

################################################################################
# Read in models.
################################################################################
models <-
  readRDS(
    here("4_analyze_start_year", "output", "3_estimated_stratified_models.Rds")
  )

################################################################################
# Create figure.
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
  ci_upper <- ci_df[["2.5 %"]]
  return(ci_upper)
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

graph_table <-
  data_wide_models |>
  select(-matches("lag[0-9]+$|df")) |>
  filter(outcome == "PC[0-9]_health") |>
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
    controls =
      case_when(
        controls == "none" ~ "No controls",
        controls == "non_hispanic_black|homicide" ~ "% Non-Hispanic Black + Homicide Rate"
      ),
    sample =
      case_when(
        sample == "Lower" ~ "More disadvantaged",
        sample == "Upper" ~ "Less disadvantaged"
      ),
    controls =
      factor(
        controls,
        levels = c("No controls", "% Non-Hispanic Black + Homicide Rate")
      )
  )

fig_neighborhood_estimates <-
  graph_table |>
  ggplot(aes(x = lag, y = coef)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = ciLower, ymax = ciUpper)) +
  geom_line() +
  theme_bw() +
  geom_hline(yintercept = 0) +
  facet_wrap(~controls+sample, ncol = 2) +
  scale_x_continuous(breaks = c(0:10)) +
  labs(
    x = "Lag of prison admission rate",
    y = "Coefficient",
    title = "Comparing effects of prison admission by neighborhood"
  ) +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 15),
    title = element_text(size = 15),
    strip.text = element_text(size = 11)
  )

ggsave(
  here("4_analyze_start_year", "output", "fig7_neighborhood_estimates.png"),
  fig_neighborhood_estimates,
  height = 10,
  width = 10
)

################################################################################
# Graph all outcomes.
################################################################################
graph_table_all_outcomes <-
  data_wide_models |>
  select(-matches("lag[0-9]+$|df")) |>
  filter(outcome != "PC[0-9]_health") |>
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
    controls =
      case_when(
        controls == "none" ~ "No controls",
        controls == "non_hispanic_black|homicide" ~ "% Non-Hispanic Black + Homicide Rate"
      ),
    sample =
      case_when(
        sample == "Lower" ~ "More disadvantaged",
        sample == "Upper" ~ "Less disadvantaged"
      ),
    controls =
      factor(
        controls,
        levels = c("No controls", "% Non-Hispanic Black + Homicide Rate")
      ),
    outcome =
      case_when(
        outcome == "child_mortality" ~ "Child Mortality Rate",
        outcome == "infant_mortality" ~ "Infant Mortality Rate",
        outcome == "teen_births" ~ "Teen Birth Rate",
        outcome == "low_birthweight" ~ "Infant Low-Birthweight Rate"
      )
    )

fig_ <-
  graph_table_all_outcomes |>
  ggplot(aes(x = lag, y = coef)) +
  geom_point(aes(color = significant, shape = controls), size = 2) +
  geom_line(aes(group = controls, lty = controls)) +
  theme_bw() +
  geom_hline(yintercept = 0) +
  facet_wrap(~outcome+sample, ncol = 2) +
  scale_x_continuous(breaks = c(0:10)) +
  labs(
    x = "Lag of prison admission rate",
    y = "Coefficient",
    color = "Significance",
    shape = "Model specification",
    lty = "Model specification"
  ) +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 15),
    title = element_text(size = 15),
    strip.text = element_text(size = 11)
  )

###########################################################################
##  Tests of statistical significance in the difference of coefficients  ##
###########################################################################
extract_se <- function(model) {
  std_errors <- model$se
  se_prison <- std_errors[str_detect(names(std_errors), "prison")]
  return(se_prison)
}

compare_coefficients <- function(c1, c2, se1, se2, ci = 0.95) {
  diff <- c1 - c2
  joint_se <- sqrt(se1 ^ 2 + se2 ^ 2)
  
  # Calculate 95% CI
  ci_level <- 1 - ((1 - ci) / 2)
  crit_value <- qnorm(ci_level)
  margin_of_error <- crit_value * joint_se
  ci_upper <- diff + margin_of_error
  ci_lower <- diff - margin_of_error
  
  # Calculate p-value
  z_statistic <- diff / joint_se
  p_value <- 2 * pnorm(abs(z_statistic), lower = F)
  
  return(
    tibble(
      diff = diff, ci_upper = ci_upper, ci_lower = ci_lower, p_value = p_value
    )
  )
}

compare_coef_table <-
  models |>
  mutate(
    across(
      matches("lag"),
      list(
        coef = function(model) {unlist(pmap(list(model, ind_variable), extract_coef))},
        se = function(model) {unlist(map(model, extract_se))}
      )
    )
  ) |>
  select(-matches("lag[0-9]+$|df")) |>
  pivot_longer(
    cols = matches("coef|se"),
    names_to = c("lag", "statistic"),
    names_pattern = "(lag[0-9]+)_(coef|se)",
    values_to = "value"
  ) |>
  pivot_wider(names_from = c("sample", "statistic"), values_from = "value") |>
  mutate(sig_diff = compare_coefficients(Upper_coef, Lower_coef, Upper_se, Lower_se)) |>
  unnest_wider(sig_diff) |>
  mutate(
    significant = if_else(p_value <= 0.05, "significant", "not significant"),
    lag = as.numeric(str_remove(lag, "lag")),
    controls = if_else(controls == "", "none", controls)
  ) |>
  mutate(
    controls =
      case_when(
        controls == "none" ~ "No controls",
        controls == "non_hispanic_black|homicide" ~ "% Non-Hispanic Black + Homicide Rate"
      ),
    controls =
      factor(
        controls,
        levels = c("No controls", "% Non-Hispanic Black + Homicide Rate")
      )
  )

# Graph differences in coefficients.
fig_coef_compare_neighborhood <-
  compare_coef_table |>
  filter(outcome == "PC[0-9]_health") |>
  ggplot(aes(x = lag, y = diff)) +
  geom_point() +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.25) +
  geom_hline(yintercept = 0) +
  theme_bw() +
  facet_wrap(~controls, ncol = 2) +
  scale_x_continuous(breaks = c(0:10)) +
  labs(
    x = "Lag",
    y = "Coefficient Difference",
    title = "Difference in coefficient estimates: More vs. Less Disadvantaged"
  ) +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 15),
    title = element_text(size = 15),
    strip.text = element_text(size = 11)
  )

ggsave(
  here("4_analyze_start_year", "output", "figA6_coef_compare_neighborhood.png"),
  fig_coef_compare_neighborhood,
  height = 6,
  width = 12
)
