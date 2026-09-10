library(tidyverse)
library(patchwork)
setwd("/home/khoch/edfm/private/Paper_1/2_work/R/output/analyses")

df_ref <- readRDS(file = "labels_random_meanpatch.rds")
df_noref <- readRDS(file = "labels_random_meanpatchnoref.rds")

str(df_ref$predictions$plot)

p1 <- ggplot() +
    theme_bw() +
    geom_abline() +
    geom_point(
        data = df_ref$predictions$plot,
        aes(
            x = severity,
            y = pred_sev
        ),
        colour = "green",
        alpha = 0.5
    ) +
    geom_point(
        data = df_noref$predictions$plot,
        aes(
            x = severity,
            y = pred_sev
        ),
        colour = "red",
        alpha = 0.5
    ) +
    labs(title = "Plot level predictions")

p2 <- ggplot() +
    theme_bw() +
    geom_abline() +
    geom_point(
        data = df_ref$predictions$patch,
        aes(
            x = severity,
            y = pred_sev
        ),
        colour = "green",
        alpha = 0.5
    ) +
    geom_point(
        data = df_noref$predictions$patch,
        aes(
            x = severity,
            y = pred_sev
        ),
        colour = "red",
        alpha = 0.5
    ) +
    labs(title = "Patch level predictions")

p1 + p2
ggsave(
    filename = "tmp_q2.png",
    width = 10,
    height = 5
)


trajectory_cols <- c(
    Reassembly = "#fed976",
    Replacement = "#bd0026",
    Resilience = "#a6bddb",
    Restructuring = "#fd8d3c"
  )
p1 <- make_traj_plot(
    df = df_ref$predictions$plot |> rename(
        PrdTrd = R_dir_pred
    ) |> na.omit(),
    title = "with reference -- Plot lvl"
)

p2 <- make_traj_plot(
    df = df_noref$predictions$plot |> rename(
        PrdTrd = R_dir_pred
    ) |> na.omit(),
    title = "no reference -- plot lvl"
)

p1 / p2

ggsave(
    filename = "tmp_q3_plot.png",
    width = 7,
    height = 10
)


p1_ptch <- make_traj_plot(
    df = df_ref$predictions$patch |> rename(
        PrdTrd = R_dir_pred
    ) |> na.omit(),
    title = "with reference -- Patch lvl"
)
p2_ptch <- make_traj_plot(
    df = df_noref$predictions$patch |> rename(
        PrdTrd = R_dir_pred
    ) |> na.omit(),
    title = "no reference -- Patch lvl"
)

p1_ptch / p2_ptch
ggsave(
    filename = "tmp_q3_patch.png",
    width = 7,
    height = 10
)


summary(df_ref$predictions$patch)
summary(df_noref$predictions$patch)

nrow(df_ref$predictions$patch)
nrow(df_noref$predictions$patch)

df_ref$models$q3
df_noref$models$q3


View(
    df_ref$predictions$patch |> rename(
        PrdTrd = R_dir_pred
    ) |> na.omit() |> select(1:4, PrdTrd)
)

View(
    df_noref$predictions$patch |>rename(
        PrdTrd = R_dir_pred
    ) |> na.omit() |> select(1:4, PrdTrd)
)


res <- analyses[["labels_random_meanpatch"]]
dfplt <- res$predictions$plot
dfptc <- res$predictions$patch

dfplt$TrdMatch <- dfplt$R_direction == dfplt$R_dir_pred
dfptc$TrdMatch <- dfptc$R_direction == dfptc$R_dir_pred

dfplt |>
    filter(manag != "living") |>
    select(species, TrdMatch) |>
    group_by(species) |>
    summarise(pct_true = mean(TrdMatch) * 100, .groups = "drop")

dfptc |>
    filter(manag != "living") |>
    select(species, TrdMatch) |>
    group_by(species) |>
    summarise(pct_true = mean(TrdMatch) * 100, .groups = "drop")
