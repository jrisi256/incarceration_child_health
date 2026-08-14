library(here)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(dtplyr)
library(R.utils)
library(forcats)
library(ggplot2)
library(ggridges)

#################################################################
##                        Read in data.                        ##
#################################################################
data <-
  read_csv(
    here(
      "2_visualize_missing_descriptive",
      "input",
      "1_missing_data_checked.csv.gz"
    )
  )

#################################################################
##      Drop variables with 0 or 1 outcomes from 2018 on.      ##
#################################################################
vars_availability <-
  data %>%
  group_by(variable) %>%
  summarise(
    n_years = n_distinct(end_year),
    earliest_year = min(end_year),
    latest_year = max(end_year)
  ) %>%
  ungroup()

data_pre_2018 <-
  data %>%
  filter(end_year <= 2018) %>%
  filter(!(variable %in% c("crude_suicide", "suicides", "traffic_volume")))

#################################################################
##      Drop variables with 0 or 1 outcomes from 2016 on.      ##
#################################################################
data_pre_2016 <-
  data %>%
  filter(end_year <= 2016) %>%
  filter(
    !(
      variable %in%
        c("math_scores", "reading_scores", "preventable_hospital_stays_19_24")
    )
  )

#################################################################
##                  Drop irrelevant variables                  ##
#################################################################
data_pre_2016_final <-
  data_pre_2016 %>%
  filter(
    !(
      variable %in%
        c(
          "preventable_hospital_stays_10_18", "diabetes_monitoring",
          "mammography_screening_67_69", "driving_alone_to_work",
          "long_commute_-_driving_alone", "mammography_screening_65_74",
          "flu_vaccinations"
        )
    )
  )

##############################################################################
##  Graph distribution of each variable (pooling across counties and time)  ##
##############################################################################
densitychart <- function(df, col) {
  df <- df %>% filter(variable == col)
  raw_values <- df %>% pull(values)
  boxplot_coord <- max(density(raw_values, na.rm = T)$y) / 2
  
  if(all(is.na(raw_values) | raw_values == 1 | raw_values == 0)) {
    ggplot(df, aes(x = values)) + 
      geom_bar() +
      labs(x = col, y = "Count") +
      theme_bw()
  } else {
    ggplot(df, aes(x = values)) +
      geom_boxplot(aes(y = -boxplot_coord), width = boxplot_coord) +
      geom_density() +
      labs(x = col, y = "Density") +
      theme_bw()
  }
}

vars <- unique(data_pre_2016_final$variable)

pdf(
  here("2_visualize_missing_descriptive", "output", "2_density_plots.pdf"),
  onefile = T
)
map(as.list(vars), densitychart, df = data_pre_2016_final)
dev.off()

###########################################################################
##  Plot changing distributions of variables over time as violin plots.  ##
###########################################################################
pdf(
  here(
    "2_visualize_missing_descriptive", "output", "2_violin_plots_over_time.pdf"
  ),
  onefile = T
)

map(
  as.list(unique(data_pre_2016_final$variable)),
  function(df, col) {
    df <- df %>% filter(variable == col)
    quantiles <- quantile(df$values, probs = seq(0, 1, 0.005), na.rm = T)
    bottom <- quantiles[["2.5%"]]
    top <- quantiles[["97.5%"]]
    
    if(all(is.na(df$values) | df$values == 1 | df$values == 0)) {
      df_summ <-
        df %>%
        count(end_year, values) %>%
        group_by(end_year) %>%
        mutate(prcnt = n / sum(n)) %>% ungroup() %>%
        ungroup() %>%
        filter(!is.na(values) & values != 0)
      
      ggplot(df_summ, aes(x = end_year, y = prcnt)) +
        geom_point() +
        geom_line(aes(group = 1)) +
        labs(x = "End Year", y = col) +
        theme_bw()
    } else {
      ggplot(df, aes(y = values, x = end_year)) +
        geom_violin(aes(group = end_year)) +
        geom_boxplot(aes(group = end_year), width = 0.1, alpha = 0) +
        theme_bw() +
        labs(x = col, y = "End Year") +
        scale_y_continuous(limits = c(bottom, top))
    }
  },
  df = data_pre_2016_final
)

dev.off()

###############################################################################
##  Plot changing distributions of variables over time as ridge line plots.  ##
###############################################################################
pdf(
  here(
    "2_visualize_missing_descriptive", "output", "2_ridge_plots_over_time.pdf"
  ),
  onefile = T
)

map(
  as.list(unique(data_pre_2016_final$variable)),
  function(df, col) {
    df <- df %>% filter(variable == col)
    quantiles <- quantile(df$values, probs = seq(0, 1, 0.005), na.rm = T)
    bottom <- quantiles[["2.5%"]]
    top <- quantiles[["97.5%"]]
    
    if(all(is.na(df$values) | df$values == 1 | df$values == 0)) {
      df_summ <-
        df %>%
        count(end_year, values) %>%
        group_by(end_year) %>%
        mutate(prcnt = n / sum(n)) %>% ungroup() %>%
        ungroup() %>%
        filter(!is.na(values) & values != 0)
      
      ggplot(df_summ, aes(x = end_year, y = prcnt)) +
        geom_point() +
        geom_line(aes(group = 1)) +
        labs(x = "End Year", y = col) +
        theme_bw()
    } else {
      ggplot(df, aes(x = values, y = end_year, group = end_year)) +
        geom_density_ridges(
          rel_min_height = 0.005, quantile_lines = T, quantiles = c(0.25, 0.5, 0.75)
        ) +
        labs(x = col, y = "End Year") +
        theme_ridges() +
        scale_x_continuous(limits = c(bottom, top))
    }
  },
  df = data_pre_2016_final
)

dev.off()

##################################################################
##  Plot distribution of CoVs for within vs. between counties.  ##
##################################################################
cov_within <-
  data_pre_2016_final %>%
  filter(variable != "drinking_water_violations_bin") %>%
  group_by(full_fips, variable) %>%
  summarise(mean = mean(values, na.rm = T), sd = sd(values, na.rm = T)) %>%
  ungroup() %>%
  mutate(cov = sd / mean)

cov_between <-
  data_pre_2016_final %>%
  filter(variable != "drinking_water_violations_bin") %>%
  group_by(end_year, variable) %>%
  summarise(mean = mean(values, na.rm = T), sd = sd(values, na.rm = T)) %>%
  mutate(cov = sd / mean)

pdf(
  here("2_visualize_missing_descriptive", "output", "2_cov_within_between.pdf"),
  onefile = T
)

map(
  as.list(unique(cov_within$variable)),
  function(col, within, between) {
    within <- within %>% filter(variable == col)
    between <- between %>% filter(variable == col)
    
    ggplot(within, aes(x = cov)) +
      geom_boxplot(aes(y = -50), width = 50) +
      geom_histogram(bins = 50) +
      labs(
        x = "Coefficient of Variation",
        y = "Counties",
        title = paste0("CoV within and between counties for ", col)
      ) +
      geom_vline(xintercept = between[["cov"]]) +
      theme_bw()
  },
  within = cov_within,
  between = cov_between
)

dev.off()

#################################################################
##        Compare CoVs for between vs. within counties.        ##
#################################################################
median_cov_within <-
  cov_within %>%
  group_by(variable) %>%
  summarise(median_cov_within = median(cov, na.rm = T)) %>%
  ungroup()

median_cov_between <-
  cov_between %>%
  group_by(variable) %>%
  summarise(median_cov_between = median(cov, na.rm = T)) %>%
  ungroup()

median_cov <- full_join(median_cov_within, median_cov_between, by = "variable")

cov_within_vs_between <-
  ggplot(
    median_cov, aes(x = abs(median_cov_within), y = abs(median_cov_between))
  ) +
  geom_point() +
  theme_bw() +
  labs(
    x = "Median CoV within counties (Collapse years)",
    y = "Median CoV between counties (Collapse counties)",
    title = "Between vs. Within CoV (each data point is a variable)"
  ) +
  geom_abline(intercept = 0, slope = 1) +
  theme(text = element_text(size = 10))

ggsave(
  here(
    "2_visualize_missing_descriptive", "output", "2_cov_within_vs_between.png"
  ),
  cov_within_vs_between,
  height = 5,
  width = 7
)

#################################################################
##     Which variables have the most vs. least within CoV?     ##
#################################################################
rank_vars_cov_within <-
  ggplot(median_cov_within) +
  geom_segment(
    aes(
      x = fct_reorder(variable, abs(median_cov_within)),
      xend = fct_reorder(variable, abs(median_cov_within)),
      y = 0,
      yend = abs(median_cov_within)
    )
  ) +
  geom_point(
    aes(
      x = fct_reorder(variable, abs(median_cov_within)),
      y = abs(median_cov_within)
    )
  ) +
  theme_bw() +
  labs(x = "Variable", y = "Median CoV (Within)") +
  coord_flip()

ggsave(
  here(
    "2_visualize_missing_descriptive", "output", "2_rank_vars_cov_within.png"
  ),
  rank_vars_cov_within,
  height = 12,
  width = 12
)

##################################################################
##                    National-level trends.                    ##
##################################################################
weighted_stddev <- function(values, weights) {
  weighted_mean <- weighted.mean(values, weights)
  numerator <- sum(weights * (values - weighted_mean) ^ 2)
  denominator <- sum(weights) - 1
  return(sqrt(numerator / denominator))
}

population <-
  data_pre_2016_final %>%
  filter(variable == "total_pop_15to64" | variable == "population") %>%
  select(-start_year, -release_year) %>%
  pivot_wider(
    id_cols = c("full_fips", "end_year"),
    names_from = "variable",
    values_from = "values"
  ) %>%
  mutate(
    pop = 
      case_when(
        is.na(total_pop_15to64) & is.na(population) ~ NA_real_,
        is.na(total_pop_15to64) & !is.na(population) ~ population,
        total_pop_15to64 == 0 & population == 0 ~ 0,
        total_pop_15to64 == 0 & population != 0 ~ population,
        T ~ total_pop_15to64
      )
  ) %>%
  select(-population, -total_pop_15to64)

nation_level <-
  data_pre_2016_final %>%
  lazy_dt() %>%
  full_join(population, by = c("full_fips", "end_year")) %>%
  filter(!is.na(values), !is.na(pop), pop != 0) %>%
  group_by(end_year, variable) %>%
  summarise(
    weighted_mean = 
      case_when(
        all(variable != "population") & all(variable != "total_pop_15to64") ~
          weighted.mean(values, pop),
        all(variable == "population" | variable == "total_pop_15to64") ~
          mean(values)
      ),
    weighted_sd = 
      case_when(
        all(variable != "population") & all(variable != "total_pop_15to64") ~
          weighted_stddev(values, pop),
        all(variable == "population" | variable == "total_pop_15to64") ~
          sd(values)
      )
  ) %>%
  ungroup() %>%
  as_tibble()

pdf(
  here("2_visualize_missing_descriptive", "output", "2_national_trends.pdf"),
  onefile = T
)

map(
  as.list(unique(nation_level$variable)),
  function(df, col) {
    df <- df %>% filter(variable == col)
    
    g <-
      ggplot(df, aes(x = end_year, y = weighted_mean)) +
      geom_point() +
      geom_line() +
      theme_bw() +
      labs(
        x = "End Year",
        y = paste0("Weighted mean value each year for ", col),
        title = "National trends (error bars are -/+ 1 SD)"
      )
    
    if(col != "drinking_water_violations_bin") {
      g <-
        g +
        geom_errorbar(
          aes(
            ymin = weighted_mean - weighted_sd,
            ymax = weighted_mean + weighted_sd),
          width = 0.2,
          position = position_dodge(0.9)
        )
    }
    
    return(g)
  },
  df = nation_level
)

dev.off()

#################################################################
##                     State-level trends.                     ##
#################################################################
state_names <-
  read_csv(here("1_clean_chrr_wphi", "output", "county_state_names.csv")) %>%
  select(full_fips, state_abb)

state_level <-
  data_pre_2016_final %>%
  lazy_dt() %>%
  full_join(population, by = c("full_fips", "end_year")) %>%
  full_join(state_names, by = c("full_fips")) %>%
  filter(!is.na(values), !is.na(pop), pop != 0) %>%
  group_by(state_abb, end_year, variable) %>%
  summarise(
    weighted_mean = 
      case_when(
        all(variable != "population") & all(variable != "total_pop_15to64") ~
          weighted.mean(values, pop),
        all(variable == "population" | variable == "total_pop_15to64") ~
          mean(values)
      )
  ) %>%
  ungroup() %>%
  as_tibble()

pdf(
  here("2_visualize_missing_descriptive", "output", "2_state_trends.pdf"),
  onefile = T
)

map(
  as.list(unique(state_level$variable)),
  function(df, col) {
    df <- df %>% filter(variable == col)
    
    ggplot(df, aes(x = end_year, y = weighted_mean)) +
      geom_point(aes(color = state_abb)) +
      geom_line(aes(color = state_abb, group = state_abb)) +
      theme_bw() +
      labs(
        x = "End Year",
        y = paste0("Weighted mean value each year for ", col),
        title = "State trends"
      ) +
      theme(legend.position = "none")
  },
  df = state_level
)

dev.off()

#################################################################
##                  Write out final data set.                  ##
#################################################################
write_csv(
  data_pre_2016_final,
  here("2_visualize_missing_descriptive", "output", "2_vera_chrrwphi_2016.csv")
)
gzip(
  here("2_visualize_missing_descriptive", "output", "2_vera_chrrwphi_2016.csv"),
  remove = T,
  overwrite = T
)
