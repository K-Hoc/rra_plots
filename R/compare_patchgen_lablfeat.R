library(tidyverse)
library(patchwork)
library(ggpubr)

setwd("~/edfm/private/Paper_1/2_work/R/")

# compare random vs. mean patch level
random_patch <- list(
  "labels_oos_randompatch_I", "labels_oos_randompatch_II",
  "labels_oos_randompatch_III", "labels_oos_randompatch_IV"
)
mean_patch <- list("labels_oos_meanpatch", "labels_random_meanpatch")

files <- list.files(
  path = "output/analyses",
  pattern = "\\.rds$",
  full.names = TRUE
)

analyses <- lapply(files, readRDS)
names(analyses) <- gsub("\\.rds$", "", basename(files))

cat("Loaded", length(analyses), "analysis objects.\n")

# Calculate mean from the multiple random patch runs
df_comp <- bind_rows(
  lapply(analyses, function(x) {
    x$metrics$summary |> 
      mutate(
        src = x$metadata$src,
        split_method = x$metadata$split_method,
        patch_method = x$metadata$patch_method,
        feature = sub("_.*", "", x$metadata$src)
      )
  })
)
df_res <- df_comp |> filter(src %in% random_patch | src %in% mean_patch)

df_res <- df_res |> group_by(q, lvl, class, patch_method) |>
  summarise(
    across(where(is.numeric), ~mean(.x, na.rm = FALSE)),
    .groups = "drop"
  ) |> 
  filter(lvl == "patch")

# Q1 ####
df_q1 <- df_res |> filter(q == "q1") |> select(1:8)

# Q1 plot #####
q1 <- ggplot(data = df_q1) +
  geom_col(
    aes(
      x = class,
      #y = F1,
      y = Overall_accuracy,
      fill = patch_method
    ),
    position = "dodge"
  ) +
  coord_flip()

# Q2 ####
df_q2 <- df_res |> filter(q == "q2") |> select(1:4, ME, ME_sd, MAE, RMSE)

# Q2 plot #####
q2 <- ggplot(data = df_q2) +
  geom_col(
    aes(
      x = class,
      y = RMSE,
      fill = patch_method
    ),
    position = "dodge"
  ) +
  coord_flip()

# Q3 #####
df_q3 <- df_res |> filter(q == "q3") |> select(1:8, `Balanced Accuracy`) |> na.omit()

# Q3 plot #####
q3 <- ggplot(data = df_q3) +
  geom_col(
    aes(
      x = class,
      #y = F1,
      y = `Balanced Accuracy`,
      fill = patch_method
    ),
    position = "dodge"
  ) +
  coord_flip()


# combine plots ####
figs9_1 <- (q1 / q2 / q3) *
  theme_pubclean() +
  plot_layout(guides = "collect", axes = "collect") +
  plot_annotation(
    tag_levels = "1",
    tag_prefix = "Q",
    title = "Plot to patch aggregation"
  ) &
  theme(legend.position = "bottom") &
  labs(fill = "Patch generation method:")

figs9_1

ggsave(
  filename = "output/supplement/FigS9_patch_generation.png",
  plot = figs9_1,
  scale = 2,
  width = 3.1,
  height = 3
)


# Compare image features with labeled ####
img_features <- list("imgfeat_oos_meanpatch", "imgfeat_random_meanpatch")
img_labels <- list("labels_oos_meanpatch", "labels_random_meanpatch")

df_feat_lab <- df_comp |> filter(src %in% img_features | src %in% img_labels)
df_feat_lab <- df_feat_lab |> group_by(q, lvl, class, feature) |>
  summarise(
    across(where(is.numeric), ~mean(.x, na.rm = FALSE)),
    .groups = "drop"
  )

# Q1 ####
df_q1_featlab <- df_feat_lab |>
  filter(q == "q1") |>
  select(q, lvl, class, feature, Precision, Recall, F1, Overall_accuracy)

p1 <- ggplot(data = df_q1_featlab) +
  geom_col(
    aes(
      x = class,
      #y = F1, #Overall_accuracy,
      y = Overall_accuracy,
      fill = feature
    ),
    position = "dodge"
  ) +
  coord_flip() +
  facet_wrap(~lvl)

# Q2 ####
df_q2_featlab <- df_feat_lab |>
  filter(q == "q2") |>
  select(q, lvl, class, feature, ME, ME_sd, MAE, RMSE)

p2 <- ggplot(data = df_q2_featlab) +
  # geom_hline(aes(yintercept = 0)) +
  geom_col(
  #geom_point(
    aes(
        x = class,
        y = RMSE,
        fill = feature
        # colour = feature
    ),
    position = "dodge"
  ) +
  # geom_errorbar(
  #   aes(
  #     x = class,
  #     ymin = (ME - ME_sd),
  #     ymax = (ME + ME_sd),
  #     colour = feature
  #   ),
  #   width = 0.05
  # ) +
  coord_flip() +
  facet_wrap(~lvl)
p2

# Q3 ####
df_q3_featlab <- df_feat_lab |> 
  filter(q == "q3") |> 
  select(q, lvl, class, feature, Precision, Recall, F1, `Balanced Accuracy`) |> 
  na.omit()

p3 <- ggplot(data = df_q3_featlab) +
  geom_col(
    aes(
      x = class,
      #y = F1,
      #y = `Balanced Accuracy`,
      y = Precision,
      fill = feature
    ),
    position = "dodge"
  ) +
  coord_flip() +
  facet_wrap(~lvl)

figs9_2 <- (p1 / p2 / p3) *
  theme_pubclean() +
  plot_layout(guides = "collect", axes = "collect") +
  plot_annotation(
    tag_levels = "1",
    tag_prefix = "Q",
    title = "Performance using image features vs. image labels"
  ) &
  theme(legend.position = "bottom") &
  labs(fill = "Image information:")

figs9_2

ggsave(
  filename = "output/supplement/FigS10_feat_labs.png",
  plot = figs9_2,
  scale = 2,
  width = 3.1,
  height = 3
)


# Testing against out-of-sample from DNN ####
scenarios <- list(
  "labels_oos_meanpatch", "labels_oosonly_meanpatch", "labels_random_meanpatch"
)
df_resS3 <- df_comp |> filter(src %in% scenarios) |>
  mutate(
    split_method = if_else(
      condition = (src == "labels_oosonly_meanpatch"),
      true = "oos_only",
      false = split_method
    ),
    split_method = if_else(
      condition = (split_method == "oos"),
      true = "mixed",
      false = split_method
    )
  )
df_S3_Q1 <- df_resS3 |>
  filter(q == "q1") |>
  select(q, lvl, class, split_method, Precision, Recall, F1, Overall_accuracy)

# Q1 ####
p1 <- ggplot(data = df_S3_Q1) +
  geom_col(
    aes(
      x = class,
      #y = F1, #Overall_accuracy,
      y = Overall_accuracy,
      fill = split_method
    ),
    position = "dodge"
  ) +
  coord_flip() +
  facet_wrap(~lvl)

# Q2 ####
df_S3_Q2 <- df_resS3 |>
  filter(q == "q2") |>
  select(q, lvl, class, split_method, ME, ME_sd, MAE, RMSE)

p2 <- ggplot(data = df_S3_Q2) +
  geom_col(
    aes(
        x = class,
        y = RMSE,
        fill = split_method
    ),
    position = "dodge"
  ) +
  coord_flip() +
  facet_wrap(~lvl)

df_S3_Q3 <- df_resS3 |> 
  filter(q == "q3" & !is.na(`Balanced Accuracy`)) |> 
  select(q, lvl, class, split_method, Precision, Recall, F1, `Balanced Accuracy`)

p3 <- ggplot(data = df_S3_Q3) +
  geom_col(
    aes(
      x = class,
      #y = F1,
      y = `Balanced Accuracy`,
      fill = split_method
    ),
    position = "dodge"
  ) +
  coord_flip() +
  facet_wrap(~lvl)

# Combine in to one plot ####
fig11 <- (p1 / p2 / p3) *
  theme_pubclean() +
  plot_layout(guides = "collect", axes = "collect") +
  plot_annotation(
    tag_levels = "1",
    tag_prefix = "Q",
    title = "Different sampling strategies."
  ) &
  theme(legend.position = "bottom") &
  labs(fill = "Samplig strat.:")

fig11

ggsave(
  filename = "output/supplement/FigS11_samplingStrats.png",
  plot = fig11,
  scale = 2,
  width = 3.1,
  height = 3
)
