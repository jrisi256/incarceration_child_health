library(here)
library(dplyr)
library(readr)
library(tidyr)
library(stringr)
library(R.utils)

##################################################################
##                         Read in data.                        ##
##################################################################
cross_section <-
  read_csv(
    here(
      "1_clean_chrr_wphi",
      "output",
      "1_harmonize",
      "1b_harmonize_cross_section.csv.gz"
    )
  )

longitudinal <-
  read_csv(
    here(
      "1_clean_chrr_wphi",
      "output",
      "1_harmonize",
      "1c_harmonize_longitudinal.csv.gz"
    )
  ) %>%
  select(-release_year)

year_matching <-
  read_csv(
    here("1_clean_chrr_wphi", "docs", "year_matching.csv"),
    col_types =
      cols_only(
        release_year = "d",
        start_year = "d",
        end_year = "d",
        variable = "c"
      )
  ) %>%
  filter(!is.na(start_year))

year_state_matching <-
  read_csv(
    here("1_clean_chrr_wphi", "docs", "year_state_matching.csv"),
    col_types = cols(release_year = "d", start_year = "d", end_year = "d")
  )

#################################################################
##             Separate out county and state names.            ##
#################################################################
state_county_names <-
  cross_section %>%
  distinct(state_fips, county_fips, full_fips, state_abb, county_name)

one_name <-
  state_county_names %>%
  group_by(full_fips) %>%
  mutate(n = n()) %>%
  filter(n == 1) %>%
  ungroup()

two_name <-
  state_county_names %>%
  group_by(full_fips) %>%
  mutate(n = n()) %>%
  filter(n > 1) %>%
  filter(str_length(county_name) == max(str_length(county_name))) %>%
  mutate(county_name = case_when(
    county_name == "La Salle Parish" ~ "LaSalle Parish",
    county_name == "La Salle County" ~ "LaSalle County",
    T ~ county_name
  )) %>%
  ungroup()

state_county_names_clean <- bind_rows(one_name, two_name) %>% select(-n)

state_county_names_clean_join <-
  longitudinal %>%
  distinct(state_fips, county_fips, full_fips, state_abb, county_name) %>%
  filter(!(full_fips %in% state_county_names_clean$full_fips)) %>%
  bind_rows(state_county_names_clean)

write_csv(
  state_county_names_clean_join,
  file = here("1_clean_chrr_wphi", "output", "county_state_names.csv")
)

cross_section <-
  cross_section %>%
  select(-state_abb, -state_fips, -county_name, -county_fips)

longitudinal <-
  longitudinal %>%
  select(-state_fips, -county_fips, -county_name, -state_abb,)

##################################################################
##         Merge release year with years of measurement.        ##
##################################################################
cross_section <-
  inner_join(
    cross_section,
    select(state_county_names_clean_join, full_fips, state_abb),
    by = "full_fips"
  )

cross_section_year_match <-
  inner_join(cross_section, year_matching, by = c("variable", "release_year"))

cross_section_year_state_match <-
  inner_join(
    cross_section,
    year_state_matching,
    by = c("variable", "release_year", "state_abb")
  )

cross_section_year <-
  bind_rows(cross_section_year_match, cross_section_year_state_match) %>%
  select(-state_abb)

#################################################################
##        Join longitudinal and cross-sectional data           ##
#################################################################
# Keep cross-sectional estimates when longitudinal estimates are missing.
# Keep longitudinal estimates when cross-sectional estimates are missing.
# In cases where they are both are missing, nothing needs to be done.
# In cases where they both match, nothing needs to be done.
joined <-
  cross_section_year %>%
  full_join(
    longitudinal,
    by = c("full_fips", "start_year", "end_year", "variable", "stem", "race")
  ) %>%
  mutate(
    cross_or_longitudinal =
      case_when(
        is.na(values.x) & is.na(values.y) ~ "both missing",
        !is.na(values.x) & is.na(values.y) ~ "longitudinal missing",
        is.na(values.x) & !is.na(values.y) ~ "cross missing",
        near(values.x, values.y) ~ "match",
        !near(values.x, values.y) ~ "no match"
      )
  )

# Keep cross-sectional estimates in cases where they do not match.
cross_joined <-
  joined %>%
  mutate(
    values = 
      case_when(
        cross_or_longitudinal == "both missing" ~ NA_real_,
        cross_or_longitudinal == "match" ~ values.x,
        cross_or_longitudinal == "longitudinal missing" ~ values.x,
        cross_or_longitudinal == "cross missing" ~ values.y,
        cross_or_longitudinal == "no match" ~ values.x
      )
  ) %>%
  select(-values.x, -values.y)

# Keep longitudinal estimates in cases where they do not match.
longitudinal_joined <-
  joined %>%
  mutate(
    values = 
      case_when(
        cross_or_longitudinal == "both missing" ~ NA_real_,
        cross_or_longitudinal == "match" ~ values.x,
        cross_or_longitudinal == "longitudinal missing" ~ values.x,
        cross_or_longitudinal == "cross missing" ~ values.y,
        cross_or_longitudinal == "no match" ~ values.y
      )
  ) %>%
  select(-values.x, -values.y)

#################################################################
##                      Write out results                      ##
#################################################################
if (!dir.exists(here("1_clean_chrr_wphi", "output", "2_joined"))) {
  dir.create(here("1_clean_chrr_wphi", "output", "2_joined"))
}

write_csv(
  cross_joined,
  here("1_clean_chrr_wphi", "output", "2_joined", "2_cross_joined.csv")
)
gzip(
  here("1_clean_chrr_wphi", "output", "2_joined", "2_cross_joined.csv"),
  overwrite = T
)

write_csv(
  longitudinal_joined,
  here("1_clean_chrr_wphi", "output", "2_joined", "2_longitudinal_joined.csv")
)
gzip(
  here("1_clean_chrr_wphi", "output", "2_joined", "2_longitudinal_joined.csv"),
  overwrite = T
)
