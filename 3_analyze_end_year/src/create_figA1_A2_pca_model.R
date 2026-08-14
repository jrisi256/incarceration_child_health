library(here)
library(purrr)
library(dplyr)
library(ggplot2)

################################################################################
# Read in models.
################################################################################
models <- readRDS(here("3_analyze_end_year", "output", "5_pca_models.Rds"))

################################################################################
# Graphs results.
################################################################################
pca_across_time_graphs <-
  pmap(
    list(models, names(models)),
    function(df, name) {
      name <-
        case_when(
          name == "pca_health" ~ "Index of Children's Health & Well-Being",
          name == "pca_dis" ~ "Index of Neighborhood Disadvantage"
        )
      
      df |>
        ggplot(aes(x = year, y = abs(value))) +
        geom_point(aes(color = terms)) +
        geom_line(aes(color = terms, group = terms)) +
        facet_wrap(~component) +
        theme_bw() +
        labs(
          x = "Year",
          y = "Absolute value of factor loadings",
          title =
            paste0(
              "Variable loadings onto principal components across time: ", name
            ),
          color = "Variables"
        ) +
        theme(
          axis.text = element_text(size = 12),
          axis.title = element_text(size = 12),
          title = element_text(size = 12),
          strip.text = element_text(size = 12),
          legend.text = element_text(size = 12)
        )
    }
  )

pwalk(
  list(pca_across_time_graphs, names(pca_across_time_graphs)),
  function(graph, name) {
    name <-
      case_when(
        name == "pca_health" ~ "figA2_pca_childHealth.png",
        name == "pca_dis" ~ "figA1_pca_disadvantage.png"
      )
    
    ggsave(
      here("3_analyze_end_year", "output", name), graph, height = 6, width = 13
    )
  }
)
