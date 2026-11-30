library(tidyverse)
library(caret)
library(gbm)
library(patchwork)   
eada_bin <- read_rds("derived_data/d01_eada_bin.rds")
predictors <- c("sport", "ClassificationCode", "region", "state_cd", "sector", "size_z")

# --- 1) Prep ---------------------------------------------------------------
set.seed(1)
train_ids <- sample(unique(eada_bin$unitid), 0.8 * n_distinct(eada_bin$unitid))
train <- eada_bin %>% filter(unitid %in% train_ids)
test  <- eada_bin %>% filter(!unitid %in% train_ids)

# --- 2) Fit GBM (AdaBoost) ---------------------------------------------------
gbm_fit <- gbm(
  formula = reformulate(predictors, response = "women_higher"),
  data = train,
  distribution = "adaboost",       # requires 0/1 target
  n.trees = 3000,
  interaction.depth = 3,
  shrinkage = 0.01,
  bag.fraction = 0.8,
  cv.folds = 5,
  n.cores = 1,   
  train.fraction = 1.0,
  verbose = FALSE
)

best_iter <- gbm.perf(gbm_fit, method = "cv", plot.it = FALSE)

# Variable relative influence
vi_tbl <- as_tibble(summary(gbm_fit, n.trees = best_iter, plotit = FALSE)) %>%
  rename(variable = var, rel_influence = rel.inf) %>%
  arrange(desc(rel_influence))

print(vi_tbl)

# --- ROC curve on held-out test set ------------------------------------------

test <- test %>%
  mutate(
    score = predict(
      gbm_fit,
      newdata = test,
      n.trees = best_iter,
      type = "response"
    ),
    y = women_higher
  )

# Compute ROC curve by sweeping thresholds over unique scores
ths <- test$score %>%
  unique() %>%
  sort(decreasing = TRUE)

ths <- c(Inf, ths, -Inf)


roc_tbl <- map_dfr(ths, function(t) {
  pred <- as.integer(test$score >= t)
  
  tp <- sum(pred == 1 & test$y == 1)
  fp <- sum(pred == 1 & test$y == 0)
  tn <- sum(pred == 0 & test$y == 0)
  fn <- sum(pred == 0 & test$y == 1)
  
  tibble(
    `False Positive Rate` = fp / (fp + tn),
    `True Positive Rate` = tp / (tp + fn),
    threshold = t
  )
})


auc <- with(roc_tbl, {
  ord <- order(`False Positive Rate`)
  
  x <- `False Positive Rate`[ord]
  y <- `True Positive Rate`[ord]
  
  sum(diff(x) * (head(y, -1) + tail(y, -1)) / 2)
})

print(auc)

# Plot ROC curve
p_roc <- ggplot(
  roc_tbl,
  aes(`False Positive Rate`, `True Positive Rate`)
) +
  geom_line(linewidth = 1, colour = "#D55E00") +
  geom_abline(
    slope = 1,
    intercept = 0,
    color = "red",
    linetype = "dashed"
  ) +
  annotate(
    "text",
    x = 0.65,
    y = 0.15,
    label = paste0("AUC = ", round(auc, 3)),
    size = 5
  ) +
  coord_equal() +
  labs(
    title = "ROC",
    x = "False positive rate",
    y = "True positive rate"
  ) +
  theme_minimal(base_size = 12)

p_roc


#ice plot
make_ice_plot <- function(feat, sample_n = 100, grid_n = 50) {
  
  rng <- range(train[[feat]], na.rm = TRUE)
  
  grid_vals <- seq(
    rng[1],
    rng[2],
    length.out = grid_n
  )
  
  base_rows <- train %>%
    slice_sample(n = min(sample_n, nrow(train))) %>%
    mutate(.id = row_number())
  
  grid_tbl <- tibble(!!feat := grid_vals)
  
  newd <- base_rows %>%
    select(all_of(c(predictors, ".id"))) %>%
    select(-all_of(feat)) %>%
    crossing(grid_tbl)
  
  newd$pred <- predict(
    gbm_fit,
    newdata = newd,
    n.trees = best_iter,
    type = "response"
  )
  
  ggplot(
    newd,
    aes(
      x = .data[[feat]],
      y = pred,
      group = .id
    )
  ) +
    geom_line(alpha = 0.25) +
    geom_hline(
      yintercept = 0.5,
      linetype = "dashed",
      colour = "red"
    ) +
    labs(
      title = paste("ICE:", feat),
      x = feat,
      y = "Predicted P(women's spending higher)"
    ) +
    theme_minimal()
}

make_ice_plot("size_z")

fig_ada <- (p_roc | make_ice_plot("size_z")) + plot_annotation(title = "Figure 3: AdaBoost")

fig_ada

ggsave("figures/eada_adaboost.png", fig_ada, width = 12, height = 6, dpi = 300)
