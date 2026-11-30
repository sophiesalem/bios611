library(tidyverse)
library(scales)
eada_gap <- read_rds("derived_data/d01_eada_gap.rds")


gap_plot_df <- eada_gap %>%
  group_by(sport) %>% 
  mutate(sport_lab = paste0(sport, "\n(n=", n(), ")")) %>% ungroup() %>%
  mutate(sport_lab = fct_reorder(sport_lab, gap, median))

fig2 <- ggplot(gap_plot_df, aes(sport_lab, gap, fill = sector_name)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_violin(scale = "width", alpha = 0.6, colour = NA, position = position_dodge(0.9)) +
  stat_summary(aes(group = sector_name), fun = median, geom = "point",
               shape = 21, fill = "white", size = 2.5,
               position = position_dodge(0.9)) +
  scale_x_discrete(guide = guide_axis(n.dodge = 2)) +
  scale_fill_brewer(palette = "Accent")+
  labs(x = NULL, fill = NULL,
       y = "log(women / men) operating expense per participant",
       title = "Figure 2: Within-school gender gap in operating expense per participant",
       subtitle = "White dots are medians") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

fig2
ggsave("figures/eada_violin_opexp.png", fig2, width = 12, height = 6, dpi = 300)

