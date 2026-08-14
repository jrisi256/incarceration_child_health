library(here)
library(dplyr)
library(stringr)
library(ggcorrplot)
dir <- here("3_analyze_end_year", "output")

#################################################################
##                        Read in data.                        ##
#################################################################
data_wide_pca <-
  readRDS(here(dir, "1_data_wide_pca.Rds")) |>
  filter(
    !is.na(PC1_health), !is.na(total_prison_adm_rate),
    end_year >= 2010,
    end_year <= 2016
  )

################################################################################
# Create correlation matrix.
################################################################################
data_corr <-
  data_wide_pca |>
  select(matches("prison_adm_rate")) |>
  rename(
    "0-year lag" = "total_prison_adm_rate",
    "1-year lag" = "total_prison_adm_rate_lag1",
    "2-year lag" = "total_prison_adm_rate_lag2",
    "3-year lag" = "total_prison_adm_rate_lag3",
    "4-year lag" = "total_prison_adm_rate_lag4",
    "5-year lag" = "total_prison_adm_rate_lag5",
    "6-year lag" = "total_prison_adm_rate_lag6",
    "7-year lag" = "total_prison_adm_rate_lag7",
    "8-year lag" = "total_prison_adm_rate_lag8",
    "9-year lag" = "total_prison_adm_rate_lag9",
    "10-year lag" = "total_prison_adm_rate_lag10"
  ) |>
  cor(use = "complete.obs")
  
corr_plot <-
  data_corr |>
  ggcorrplot(
    lab = T,
    title = "Correlation Matrix of Prison Admission Rates"
  ) +
  theme_bw() +
  labs(x = "", y = "")

ggsave(
  here(dir, "figA4_corrMatrix_prison.png"),
  corr_plot,
  height = 9,
  width = 16
)
