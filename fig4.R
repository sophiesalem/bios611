library(tidyverse)

eada_gap <- read_rds("derived_data/d01_eada_gap.rds")

fig4 <- eada_gap %>%
  filter(gap != 0) %>%
  mutate(level = case_when(
    as.character(ClassificationCode) %in% c("1", "2", "3") ~ "Division I",
    as.character(ClassificationCode) %in% c("4", "5") ~ "Division II",
    as.character(ClassificationCode) %in% c("6", "7") ~ "Division III")) %>%
  group_by(sport, level) %>%
  summarise(share = mean(gap > 0), n = n(), .groups = "drop") %>%
  ggplot(aes(level, reorder(sport, share), fill = share)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = paste0(round(100 * share), "%\n(n=", n, ")"))) +
  scale_fill_gradient2(midpoint = 0.5, low = "#0072B2", mid = "white", high = "#D55E00",
                       labels = scales::percent, name = "Women's\nspending higher") +
  labs(x = NULL, y = NULL,
       title = "Figure 4: Share of school-sports where women's spending per athlete is higher") +
  theme_minimal(base_size = 12)

fig4
ggsave("figures/eada_heatmap.png", fig4, width = 12, height = 6, dpi = 300)

