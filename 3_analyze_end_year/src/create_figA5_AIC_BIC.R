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
    here("3_analyze_end_year", "output", "2_estimated_mult_lag_models.Rds")
  )

##################################################################
##                     Extract AIC and BIC.                     ##
##################################################################
my_AIC <- function(model) {
  if(class(model) == "list") {model <- model[[1]]}
  AIC(model)
}

my_BIC <- function(model) {
  if(class(model) == "list") {model <- model[[1]]}
  BIC(model)
}

aic_bic_table <-
  models |>
  select(-matches("df")) |>
  unnest_wider(matches("lag[2-9]$|lag10$"), names_sep = "_") |>
  select(
    matches("ind_variable|controls|_noIsolate_oneLag|_isolate_twoLag|outcome")
  ) %>%
  pivot_longer(
    cols = matches("lag"), names_to = "model_name", values_to = "model"
  ) |>
  rowwise() |>
  mutate(aic = my_AIC(model), bic = my_BIC(model)) |>
  select(-model) |>
  separate_wider_delim(
    model_name, delim = "_", names = c("lag", "lag_type", "lag_number")
  ) |>
  mutate(lag = as.numeric(str_remove(lag, "lag"))) |>
  filter(lag != 1) |>
  mutate(
    controls =
      case_when(
        controls == "none" ~ "No controls",
        controls == "PC1_dis" ~ "Index of Neighborhood Disadvantage",
        controls == "PC1_dis|non_hispanic_black|homicide" ~
          "Disadvantage + % Non-Hispanic Black + Homicide Rate"
      ),
    lag_type =
      case_when(
        lag_type == "isolate" ~ "Estimated with residualized 1-year lag",
        lag_type == "noIsolate" ~ "Estimated without residualized 1-year lag"
      )
  )

################################## Compare composite index of child health.
aic_graph <-
  aic_bic_table |>
  ggplot(aes(x = lag, y = aic)) +
  geom_point(aes(color = lag_type)) +
  geom_line(aes(group = lag_type, color = lag_type)) +
  facet_wrap(~controls) +
  theme_bw() +
  labs(
    title = "Comparison of AIC across models with and without residualized 1-year lag",
    x = "Lag of prison admission rate",
    y = "AIC",
    color = "Model type"
  ) +
  theme(
    axis.text = element_text(size = 13),
    axis.title = element_text(size = 15),
    title = element_text(size = 15),
    strip.text = element_text(size = 10),
    legend.text = element_text(size = 12)
  )

ggsave(
  here("3_analyze_end_year", "output", "figA5_AIC.png"),
  aic_graph,
  height = 8,
  width = 17
)

bic_graph <-
  aic_bic_table |>
  ggplot(aes(x = lag, y = bic)) +
  geom_point(aes(color = lag_type)) +
  geom_line(aes(group = lag_type, color = lag_type)) +
  facet_wrap(~controls) +
  theme_bw() +
  labs(
    title = "Comparison of BIC across models with and without residualized 1-year lag",
    x = "Lag of prison admission rate",
    y = "BIC",
    color = "Model type"
  ) +
  theme(
    axis.text = element_text(size = 13),
    axis.title = element_text(size = 15),
    title = element_text(size = 15),
    strip.text = element_text(size = 10),
    legend.text = element_text(size = 12)
  )

ggsave(
  here("3_analyze_end_year", "output", "figA5_BIC.png"),
  bic_graph,
  height = 8,
  width = 17
)
