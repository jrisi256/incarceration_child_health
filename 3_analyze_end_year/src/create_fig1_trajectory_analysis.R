library(here)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(tidycensus)
dir <- here("3_analyze_end_year", "output")

#################################################################
##                        Read in data.                        ##
#################################################################
state_fips <- fips_codes |> distinct(state, state_code, state_name)

data_wide <-
  readRDS(here(dir, "1_data_wide_pca.Rds")) |>
  select(full_fips, end_year, total_prison_adm_rate, PC1_health) |>
  filter(
    !is.na(total_prison_adm_rate), !is.na(PC1_health),
    end_year >= 2010,
    end_year <= 2016
  ) |>
  mutate(state_code = str_sub(full_fips, 1, 2)) |>
  left_join(state_fips, by = c("state_code"))

################################################################################
# Calculate trajectories.
################################################################################
data_trajectories <-
  data_wide |>
  group_by(state_name, end_year) |>
  summarise(
    p10_adm = quantile(total_prison_adm_rate, seq(0, 1, 0.1))[["10%"]],
    p25_adm = quantile(total_prison_adm_rate)[["25%"]],
    median_adm = median(total_prison_adm_rate),
    p75_adm = quantile(total_prison_adm_rate)[["75%"]],
    p90_adm = quantile(total_prison_adm_rate, seq(0, 1, 0.1))[["90%"]]
  ) |>
  ungroup() |>
  pivot_longer(
    cols = matches("adm"), names_to = "percentile", values_to = "values"
  ) |>
  separate_wider_delim(
    cols = percentile, delim = "_", names = c("percentile", "ind_var")
  )

################################################################################
# Graph trajectories of prison admission rate.
################################################################################
trajectories <-
  data_wide |>
  filter(total_prison_adm_rate <= 2525) |>
  ggplot(aes(x = end_year, y = total_prison_adm_rate)) +
  geom_point(aes(color = full_fips), alpha = 0.15) +
  geom_line(aes(color = full_fips, group = full_fips), alpha = 0.15) +
  facet_wrap(~state_name, scale = "free_y") +
  geom_point(
    data = data_trajectories |> filter(percentile == "median"),
    aes(x = end_year, y = values),
    color = "black",
    alpha = 0.5
  ) +
  geom_line(
    data = data_trajectories |> filter(percentile == "median"),
    aes(x = end_year, y = values, group = percentile),
    color = "black",
    alpha = 0.5
  ) +
  theme_bw() +
  theme(legend.position = "none") +
  labs(
    x = "Year",
    y = "Prison Admission Rates Per 100,000 Residents Aged 15-64",
    title = "Trajectories of prison admission rates in counties by state"
  ) +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 15),
    title = element_text(size = 15),
    strip.text = element_text(size = 11)
  )

ggsave(
  here(dir, "fig1_incar_trajectory.png"),
  trajectories,
  height = 10,
  width = 15
)
