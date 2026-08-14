library(here)
library(readr)
library(dplyr)
library(tidyr)
library(forcats)
library(stringr)
library(R.utils)
library(ggplot2)

#################################################################
##           Clean Vera Incarceration trends data              ##
#################################################################
vera_incarceration_trends <-
  read_csv(
    here(
      "2_visualize_missing_descriptive",
      "input",
      "incarceration_trends_vera.csv.gz"
    )
  ) %>%
  select(
    total_jail_pop_rate, total_jail_adm_rate, total_jail_pretrial_rate,
    total_jail_dis, total_pop_15to64, total_jail_pop_dcrp, total_jail_adm_dcrp,
    total_prison_pop_rate, total_prison_adm_rate, year, fips
  ) %>%
  pivot_longer(
    cols = matches("total"), names_to = "variable", values_to = "values"
  ) %>%
  filter(!is.na(values)) %>%
  mutate(
    full_fips =
      if_else(str_length(fips) == 4, paste0("0", fips), as.character(fips)),
    start_year = year,
    release_year = year
  ) %>%
  select(-fips) %>%
  rename(end_year = year)

##################################################################
##                  Read in county health data                  ##
##################################################################
chrr_data <-
  read_csv(
    here(
      "1_clean_chrr_wphi", "output", "4_dedupe_start_end",
      "longitudinal_late_end_year_min.csv.gz"
    )
  )

full_county_list <-
  read_csv(here("1_clean_chrr_wphi", "output", "county_state_names.csv")) %>%
  transmute(full_fips = paste0(state_fips, county_fips))

#################################################################
##               Drop variables of poor quality.               ##
#################################################################
data_fltr_vars <-
  chrr_data %>%
  filter(
    !(
      variable %in%
        c(
          "violent_crime", "binge_drinking", "primary_care_provider_rate",
          "hospice_use", "college_degrees", "drinking_water_violations",
          "single-parent_households", "air_pollution-particulate_matter_days",
          "air_pollution-ozone_days", "access_to_healthy_foods", "illiteracy",
          "liquor_store_density", "access_to_recreational_facilities",
          "high_housing_costs", "inadequate_social_support", "voter_turnout",
          "fast_food_restaurants", "could_not_see_doctor_due_to_cost",
          "access_to_parks", "drug_poisoning_deaths", "gini_coefficient",
          "children_eligible_for_free_lunch", "drug_overdose_deaths_-_modeled",
          "covid-19_age-adjusted_mortality", "census_participation"
        )
    ),
    stem == "raw_value", race == "all"
  ) %>%
  select(
    -cross_or_longitudinal, -dedupe, -dedupe_start_end_year, -stem, -race
  ) %>%
  bind_rows(vera_incarceration_trends)

#################################################################
##                  Check for missing values.                  ##
#################################################################
# Ensure every variable-year has a row for each county (even if it's missing).
variable_years <-
  data_fltr_vars %>%
  distinct(end_year, variable) %>%
  transmute(var_year = paste0(end_year, "@@@", variable))

full_county_year_var_list <-
  expand_grid(
    full_fips = full_county_list$full_fips,
    temp = variable_years$var_year
  ) %>%
  separate_wider_delim(
    col = temp, names = c("end_year", "variable"), delim = "@@@"
  ) %>%
  mutate(end_year = as.numeric(end_year))

# Graph missing values and time ranges.
data_join <-
  data_fltr_vars %>%
  full_join(full_county_year_var_list, multiple = "all")

missing <-
  data_join %>%
  group_by(variable, end_year) %>%
  summarise(
    nr_obs = n(),
    nr_missing = sum(is.na(values)),
    prcnt_missing = nr_missing / nr_obs
  ) %>%
  group_by(variable) %>%
  mutate(nr_years_reporting = n_distinct(end_year)) %>%
  ungroup() %>%
  mutate(
    nr_years_reporting_group =
      case_when(
        nr_years_reporting <= 8 ~ "Least",
        nr_years_reporting > 8 & nr_years_reporting <= 12 ~ "Medium",
        nr_years_reporting > 12 & nr_years_reporting <= 40 ~ "Medium High",
        nr_years_reporting > 40 ~ "High"
      )
  )

g <-
  ggplot(missing, aes(x = fct_reorder(variable, end_year), y = end_year)) +
  geom_point(aes(size = prcnt_missing)) +
  geom_line(aes(group = variable)) +
  theme_bw() +
  labs(x = "Variable", y = "End year") +
  coord_flip() +
  facet_wrap(~nr_years_reporting_group, scales = "free")

# Save results.
write_csv(
  missing,
  here("2_visualize_missing_descriptive", "output", "1_missing_data_range.csv")
)

ggsave(
  here("2_visualize_missing_descriptive", "output", "1_missing_data_range.png"),
  g,
  width = 16,
  height = 9
)

# Drop observations with a large degree of missing data.
data_drop_missing <-
  data_join %>%
  filter(!(variable %in% c("living_wage"))) %>%
  filter(variable != "mental_health_providers" | end_year != "2013") %>%
  filter(variable != "diabetes_prevalence" | end_year != "2018") %>%
  filter(variable != "high_school_graduation" | end_year != "2008") %>%
  filter(variable != "high_school_graduation" | end_year != "2010") %>%
  filter(variable != "other_primary_care_providers" | end_year != "2013") %>%
  filter(variable != "total_jail_adm_rate" | !(end_year %in% 1970:1977)) %>%
  filter(variable != "total_jail_dis" | !(end_year %in% 1970:1977)) %>%
  filter(variable != "total_prison_adm_rate" | !(end_year %in% 1970:1982)) %>%
  filter(variable != "total_prison_pop_rate" | !(end_year %in% 1970:1982))

write_csv(
  data_drop_missing,
  here("2_visualize_missing_descriptive", "input", "1_missing_data_checked.csv")
)
gzip(
  here(
    "2_visualize_missing_descriptive", "input", "1_missing_data_checked.csv"
  ), 
  overwrite = T
)
