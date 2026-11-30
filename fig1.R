library(tidyverse)
library(patchwork)

eada_long <- read_rds("derived_data/d01_eada_long.rds")

team_counts <- eada_long %>%
  filter(PARTIC > 0) %>%
  group_by(gender, sport) %>%
  summarise(n = n_distinct(unitid), .groups = "drop")

metric_tbl <- eada_long %>%
  group_by(gender, sport) %>%
  summarise(
    `Total revenue`  = sum(REV, na.rm = TRUE),
    `Total expenses` = sum(EXP, na.rm = TRUE),
    `Median operating expense per participant` =
      median(OPEXPPERPART[PARTIC > 0 & OPEXPPERPART > 0], na.rm = TRUE),
    .groups = "drop") %>%
  pivot_longer(-c(gender, sport), names_to = "metric", values_to = "value")

rank_slope <- function(m, subtitle) {
    d <- metric_tbl %>%
      filter(metric == m) %>%
      left_join(team_counts, by = c("gender", "sport")) %>%
      group_by(gender) %>%
      mutate(rank = rank(-value, ties.method = "first")) %>%
      ungroup()
    
  lines <- d %>% select(sport, gender, rank) %>%
    pivot_wider(names_from = gender, values_from = rank)
  
  ggplot() +
    geom_segment(data = lines,
                 aes(x = 1, xend = 2, y = MEN, yend = WOMEN, colour = sport),
                 linewidth = 0.7, alpha = 0.65, show.legend = FALSE) +
    geom_point(data = d,
               aes(x = if_else(gender == "MEN", 1, 2), y = rank, colour = sport),
               size = 2.5, show.legend = FALSE) +
    geom_text(data = filter(d, gender == "MEN"),
              aes(x = 0.92, y = rank,
                  label = paste0(str_wrap(sport, width = 18),
                                 "\n(n=", n, ")")),
              hjust = 1, size = 3.0, lineheight = 0.9) +
    
    geom_text(data = filter(d, gender == "WOMEN"),
              aes(x = 2.08, y = rank,
                  label = paste0(str_wrap(sport, width = 18),
                                 "\n(n=", n, ")")),
              hjust = 0, size = 3.0, lineheight = 0.9) +
    scale_colour_viridis_d(option = "D")+
    scale_y_reverse(breaks = 1:n_distinct(d$sport)) +
    scale_x_continuous(breaks = c(1, 2), labels = c("Men", "Women"), limits = c(-0.2, 3.2)) +
    labs(title = m, subtitle = subtitle, x = NULL, y = "Rank") +
    theme_minimal()
}

fig1 <- (rank_slope("Total revenue", "Ranked by sum across schools") |
           rank_slope("Total expenses", "Ranked by sum across schools") |
           rank_slope("Median operating expense per participant",
                      "Ranked by median across teams")) +
  plot_annotation(title = "Figure 1: How do sports rank across gender?")

fig1
ggsave("figures/eada_ranks.png", fig1, width = 16, height = 5.5, dpi = 300)