library(here)
library(readr)
library(dplyr)
library(purrr)
library(dtplyr)
library(R.utils)

##################################################################
##                         Read in data                         ##
##################################################################
longitudinal <-
  read_csv(
    here("1_clean_chrr_wphi", "output", "2_joined", "2_longitudinal_joined.csv.gz")
  )

cross <-
  read_csv(
    here("1_clean_chrr_wphi", "output", "2_joined", "2_cross_joined.csv.gz")
  )

##################################################################
##                     Fix duplicate values                     ##
##################################################################
dedupe <- function(df) {
  check_dupes <-
    df %>%
    lazy_dt() %>%
    group_by(full_fips, variable, start_year, end_year, stem, race) %>%
    mutate(n_distinct = n_distinct(values), n = n()) %>%
    ungroup() %>%
    filter(!is.na(values) | n_distinct <= 1) %>%
    as_tibble()

  # Only one observation for the given year or year-range.
  one <-
    check_dupes %>%
    filter(n == 1) %>%
    mutate(dedupe = "no duplicate") %>%
    select(-n_distinct, -n)
  
  # Two observations for a given year, but both values are the same. Keep one.
  two_same <-
    check_dupes %>%
    filter(n > 1 & n_distinct == 1) %>%
    distinct(
      full_fips,
      variable,
      stem,
      race,
      start_year,
      end_year,
      .keep_all = T
    ) %>%
    mutate(dedupe = "same value") %>%
    select(-n_distinct, -n)

  # Two observations for a given year, and the values are different.
  # Keep earlier or later value.
  two_different_early <-
    check_dupes %>%
    lazy_dt() %>%
    group_by(full_fips, variable, start_year, end_year, stem, race) %>%
    filter(n_distinct == 2, stem == "raw_value", !any(is.na(values))) %>%
    filter(release_year == min(release_year)) %>%
    ungroup() %>%
    select(-cross_or_longitudinal, -n_distinct, -values, -stem, -n) %>%
    left_join(df, multiple = "all") %>%
    mutate(dedupe = "early") %>%
    as_tibble()
  
  two_different_late <-
    check_dupes %>%
    lazy_dt() %>%
    group_by(full_fips, variable, start_year, end_year, stem, race) %>%
    filter(n_distinct == 2, stem == "raw_value", !any(is.na(values))) %>%
    filter(release_year == max(release_year)) %>%
    ungroup() %>%
    select(-cross_or_longitudinal, -n_distinct, -values, -stem, -n) %>%
    left_join(df, multiple = "all") %>%
    mutate(dedupe = "late") %>%
    as_tibble()
  
  early <- bind_rows(one, two_same, two_different_early)
  late <- bind_rows(one, two_same, two_different_late)
  return(list(early, late))
}

deduped_data <- map(list(longitudinal, cross), dedupe) %>% list_flatten()
names(deduped_data) <-
  c("longitudinal_early", "longitudinal_late", "cross_early", "cross_late")
deduped_data["cross_late"] <- NULL

##################################################################
##                        Write out data                        ##
##################################################################
if (!dir.exists(here("1_clean_chrr_wphi", "output", "3_dedupe"))) {
  dir.create(here("1_clean_chrr_wphi", "output", "3_dedupe"))
}

pwalk(
  list(deduped_data, as.list(names(deduped_data))),
  function(df, name) {
    write_csv(
      df,
      here("1_clean_chrr_wphi", "output", "3_dedupe", paste0(name, ".csv"))
    )
  }
)

walk(
  as.list(names(deduped_data)),
  function(name) {
    gzip(
      here("1_clean_chrr_wphi", "output", "3_dedupe", paste0(name, ".csv")),
      remove = T,
      overwrite = T
    )
  }
)
