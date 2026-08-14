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

data_wide_pca <-
  readRDS(here(dir, "1_data_wide_pca.Rds")) |>
  select(full_fips, end_year, PC1_health, total_prison_adm_rate) |>
  filter(
    !is.na(PC1_health), !is.na(total_prison_adm_rate),
    end_year >= 2010,
    end_year <= 2016
  ) |>
  mutate(state_code = str_sub(full_fips, 1, 2)) |>
  left_join(state_fips, by = c("state_code"))

################################################################################
# Calculate trajectories.
################################################################################
data_trajectories <-
  data_wide_pca |>
  group_by(state_name, end_year) |>
  summarise(
    p10_health = quantile(PC1_health, seq(0, 1, 0.1))[["10%"]],
    p25_health = quantile(PC1_health)[["25%"]],
    median_health = median(PC1_health),
    p75_health = quantile(PC1_health)[["75%"]],
    p90_health = quantile(PC1_health, seq(0, 1, 0.1))[["90%"]]
  ) |>
  ungroup() |>
  pivot_longer(
    cols = matches("_health"), names_to = "percentile", values_to = "values"
  ) |>
  separate_wider_delim(
    cols = percentile, delim = "_", names = c("percentile", "var")
  )

################################################################################
# Graph trajectories of children's health & well-being.
################################################################################
trajectories <-
  data_wide_pca |>
  filter(state_name != "District of Colombia") |>
  ggplot(aes(x = end_year, y = PC1_health)) +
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
    y = "Index of children's health & well-being",
    title = "Trajectories of children's health & well-being in counties by state"
  ) +
  theme(
    axis.text = element_text(size = 11),
    axis.title = element_text(size = 15),
    title = element_text(size = 15),
    strip.text = element_text(size = 11)
  )

ggsave(
  here(dir, "fig2_childHealth_trajectory.png"),
  trajectories,
  height = 9,
  width = 16
)
