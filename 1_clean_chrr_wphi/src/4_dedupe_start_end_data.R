library(here)
library(readr)
library(purrr)
library(dplyr)
library(dtplyr)
library(stringr)
library(R.utils)

##################################################################
##                         Read in data                         ##
##################################################################
names <- list.files(here("1_clean_chrr_wphi", "output", "3_dedupe"))
files <-
  list.files(here("1_clean_chrr_wphi", "output", "3_dedupe"), full.names = T)

deduped_data <- map(as.list(files), read_csv)
names(deduped_data) <- str_replace(names, ".csv.gz", "")

##################################################################
##               Remove duplicate start/end years               ##
##################################################################
dedupe_start_end_year <- function(df, year_select, min_max, name) {
  print(year_select)
  print(min_max)
  print(name)
  
  check_duplicates <-
    df %>%
    lazy_dt() %>%
    distinct(full_fips, variable, start_year, end_year) %>%
    group_by(full_fips, variable, .data[[year_select]]) %>%
    mutate(n = n()) %>%
    ungroup() %>%
    as_tibble()
  
  one <-
    check_duplicates %>%
    filter(n == 1) %>%
    select(-n) %>%
    left_join(df, multiple = "all") %>%
    mutate(dedupe_start_end_year = "no duplicate")
  
  two_diff <-
    check_duplicates %>%
    filter(n > 1) %>%
    mutate(diff = end_year - start_year) %>%
    group_by(full_fips, variable, .data[[year_select]])
  
  if(min_max == "min") {
    two_diff <-
      two_diff %>%
      filter(diff == min(diff)) %>%
      ungroup() %>%
      select(-n, -diff) %>%
      left_join(df, multiple = "all") %>%
      mutate(dedupe_start_end_year = paste0(min_max, " ", year_select))
  } else if(min_max == "max") {
    two_diff <-
      two_diff %>%
      filter(diff == max(diff)) %>%
      ungroup() %>%
      select(-n, -diff) %>%
      left_join(df, multiple = "all") %>%
      mutate(dedupe_start_end_year = paste0(min_max, " ", year_select))
  }
  
  no_dupes <- bind_rows(one, two_diff)
  return(no_dupes)
}

start_end <- c("start_year", "end_year")
min_max <- c("min", "max")

deduped_start_end <-
  pmap(
    list(
      rep(deduped_data, each = 4),
      as.list(rep(start_end, times = 1 * length(deduped_data), each = 2)),
      as.list(rep(min_max, 2 * length(deduped_data))),
      as.list(rep(names(deduped_data), each = 4))
    ),
    dedupe_start_end_year
  ) %>%
  list_flatten()

#################################################################
##                Generate names of data frames                ##
#################################################################
final_names <- c()

for(name in names(deduped_data)) {
  start_end_names <- paste0(name, "_", start_end)
  min_max_names <- c()
  
  for(new_name in start_end_names) {
    min_max_names <-
      append(min_max_names, paste0(new_name, "_", min_max))
  }
  
  final_names <- append(final_names, min_max_names)
}

rm(start_end_names)
rm(name)
rm(new_name)
rm(min_max_names)

names(deduped_start_end) <- final_names
deduped_start_end["cross_early_start_year_min"] <- NULL
deduped_start_end["cross_early_end_year_min"] <- NULL

#################################################################
##                      Write our results                      ##
#################################################################
if (!dir.exists(here("1_clean_chrr_wphi", "output", "4_dedupe_start_end"))) {
  dir.create(here("1_clean_chrr_wphi", "output", "4_dedupe_start_end"))
}

pwalk(
  list(deduped_start_end, as.list(names(deduped_start_end))),
  function(df, name) {
    write_csv(
      df,
      here(
        "1_clean_chrr_wphi", "output", "4_dedupe_start_end", paste0(name, ".csv")
      )
    )
  }
)

walk(
  as.list(names(deduped_start_end)),
  function(name) {
    gzip(
      here(
        "1_clean_chrr_wphi", "output", "4_dedupe_start_end", paste0(name, ".csv")
      ),
      remove = T,
      overwrite = T
    )
  }
)
