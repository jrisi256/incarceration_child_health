library(here)
library(dplyr)
library(modelsummary)
dir <- here("3_analyze_end_year", "output")

################################################################################
# Read in data.
################################################################################
data_nested <- readRDS(here(dir, "1_data_nested.Rds"))
data_wide <- readRDS(here(dir, "1_data_wide.Rds"))

descriptive_df <-
  data_nested |>
  filter(
    outcome == "PC[0-9]_health",
    controls == "PC1_dis|non_hispanic_black|homicide"
  ) |>
  pull(df)

descriptive_df <-
  descriptive_df[[1]] |>
  select(
    full_fips, end_year, PC1_health, homicides, prcnt_non_hispanic_black,
    total_prison_adm_rate, PC1_disadvantage
  ) |>
  left_join(
    select(
      data_wide, full_fips, end_year, low_birthweight, teen_births,
      child_mortality, infant_mortality, unemployment, children_in_poverty,
      median_household_income, children_in_single_parent_households
    ),
    by = c("full_fips", "end_year")
  ) |>
  select(-full_fips, -end_year) |>
  rename(
    "Index of Children's Health & Well-Being" = "PC1_health",
    "Homicides per 100,000" = "homicides",
    "% Non-Hispanic Black" = "prcnt_non_hispanic_black",
    "Prison Admissions Per 100,000 15-64 year olds" = "total_prison_adm_rate",
    "Index of Neighborhood Disadvantage" = "PC1_disadvantage",
    "% of births that are low birth weight" = "low_birthweight",
    "Teen births per 1,000 female teenagers" = "teen_births",
    "Deaths per 100,000 children" = "child_mortality",
    "Infant deaths per 1,000 births" = "infant_mortality",
    "% Unemployed" = "unemployment",
    "% of children living in poverty" = "children_in_poverty",
    "Median Household Income" = "median_household_income",
    "% of children living in a single-parent household" = "children_in_single_parent_households"
  )

datasummary(
  All(descriptive_df) ~ Mean + SD + Min + P25 + Median + P75 + Max,
  fmt = 3,
  data = descriptive_df,
  output = here(dir, "table1_descriptive.docx")
)
