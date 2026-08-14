library(here)
library(dplyr)
library(ggplot2)

#################################################################
##                        Read in data.                        ##
#################################################################
final_table <-
  readRDS(here("3_analyze_end_year", "output", "4_prediction_table.Rds")) |>
  mutate(
    main_var =
      case_when(
        main_var == "PC1_disadvantage" ~ "Index of Disadvantage",
        main_var == "homicides" ~ "Homicide Rate",
        main_var == "prcnt_non_hispanic_black" ~ "% Non-Hispanic Black",
        main_var == "total_prison_adm_rate_lag1" ~ "Prison Admission Rate",
        main_var == "total_prison_adm_rate_lag5" ~ "Prison Admission Rate",
        main_var == "total_prison_adm_rate_lag10" ~ "Prison Admission Rate"
      ),
    id =
      case_when(
        id == "adm_lag1" ~ "1-year prison admission lag",
        id == "adm_lag5" ~ "5-year prison admission lag",
        id == "adm_lag10" ~ "10-year prison admission lag"
      ),
    id =
      factor(
        id,
        levels =
          c(
            "1-year prison admission lag",
            "5-year prison admission lag",
            "10-year prison admission lag"
          )
      )
  )

################################################################################
# Graph results.
################################################################################
fig_prediction_intervals <-
  ggplot(final_table, aes(x = main_var, y = mean_pred_diff)) +
  geom_point(size = 4) +
  geom_errorbar(aes(ymin = ci_025, ymax = ci_975), width = 0.35) +
  geom_hline(yintercept = 0) +
  facet_wrap(~id, scale = "free_x", ncol = 1) +
  theme_bw() +
  theme(text = element_text(size = 12)) +
  labs(
    title = "Comparing variable effect size by systematically varying each variable from its minimum to its maximum value",
    x = "Independent variable",
    y = "Predicted change in children's health and well-being by shifting each value from its minimum to its maximum"
  ) +
  theme(
    axis.text = element_text(size = 15),
    axis.title = element_text(size = 15),
    title = element_text(size = 11),
    strip.text = element_text(size = 15)
  )

ggsave(
  here("3_analyze_end_year", "output", "fig3_prediction_intervals.png"),
  fig_prediction_intervals,
  height = 16,
  width = 12
)
