library(here)
library(dplyr)
library(ggplot2)

################################################################################
# Read in data
################################################################################
data <-
  readRDS(here("3_analyze_end_year", "output", "3_stratified_data.Rds")) |>
  filter(!is.na(total_prison_adm_rate), end_year >= 2010, end_year <= 2016)

################################################################################
# Graphs of the differences in incarceration rates for different communities.
################################################################################
data_fltr <-
  data |>
  filter(total_prison_adm_rate <= 2525) |>
  mutate(
    advantaged_neighborhood =
      case_when(
        advantaged_neighborhood == "Lower Half" ~ "Disadvantaged",
        advantaged_neighborhood == "Upper Half" ~ "Not Disadvantaged"
      )
  )

fig_incar_distribution <-
  ggplot(data_fltr, aes(x = total_prison_adm_rate)) +
  geom_density(aes(color = advantaged_neighborhood)) +
  theme_bw() +
  labs(
    x = "Prison admission rate",
    y = "Density",
    title = "Comparison of prison admission rates by neighborhood disadvantage",
    color = "Neighborhood advantage"
  ) +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 15),
    title = element_text(size = 15)
  )

ggsave(
  here("3_analyze_end_year", "output", "figA7_incar_distribution.png"),
  fig_incar_distribution,
  height = 8,
  width = 14
)
