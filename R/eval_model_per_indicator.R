library(tidyverse)
library(flextable)
library(officer)
setwd("~/edfm/private/Paper_1/2_work")

# The two output trees contain one directory per model and one run directory
# below each model directory.
model_dirs <- c(
  complexity = file.path("output", "complexity"),
  groundcover = file.path("output", "groundcover")
)

ground_truth_files <- c(
  complexity = "~/edfm/private/Paper_1/1_dataRaw/compl_cleaned.csv",
  groundcover = "~/edfm/private/Paper_1/1_dataRaw/paths_and_labels.csv"
)

# These are the held-out groups used to create the test predictions.
oos_triplets <- c("03_spruce", "26_beech", "47_oak", "64_pine")

# Keep the expected column order used by the NumPy prediction arrays.
indicator_columns <- list(
  complexity = c(
    "grade_stand_density", "grade_treespecies", "grade_shrubs",
    "grade_herbs", "grade_grass", "grade_moss", "grade_deadwood",
    "grade_layers", "grade_mixing"
  ),
  groundcover = c(
    "gc_Mature_Trees", "gc_rejuvenation", "gc_shrub_layer", "gc_mosses",
    "gc_ferns", "gc_herb_layer", "gc_grasses", "gc_soil/foliage",
    "gc_rock", "gc_deadwood/stumps"
  )
)

latest_prediction_file <- function(directory) {
  # Select the newest test prediction from a single model directory.
  prediction_files <- list.files(
    directory,
    recursive = TRUE,
    full.names = TRUE,
    pattern = "^tst_.+\\.npy$"
  )
  prediction_files <- prediction_files[!grepl("_gt\\.npy$", prediction_files)]
  if (!length(prediction_files)) {
    return(NA_character_)
  }
  newest <- which.max(file.info(prediction_files)$mtime)
  prediction_files[newest]
}

prediction_files_by_model <- function(directory) {
  # Find one newest test prediction for every model in an indicator tree.
  model_directories <- list.dirs(
    directory,
    recursive = FALSE, full.names = TRUE
  )
  prediction_files <- vapply(
    model_directories,
    latest_prediction_file,
    character(1)
  )
  names(prediction_files) <- basename(model_directories)
  prediction_files[!is.na(prediction_files)]
}

read_npy <- function(file) {
  # Read the simple two-dimensional, little-endian float NumPy files produced
  # by the training pipeline without requiring a Python/R bridge.
  connection <- file(file, "rb")
  on.exit(close(connection), add = TRUE)
  magic <- rawToChar(readBin(connection, "raw", n = 6))
  if (magic != "\x93NUMPY") {
    stop("Unsupported NumPy file: ", file)
  }
  version <- readBin(connection, "raw", n = 2)
  header_size <- if (version[1] == as.raw(1)) {
    readBin(connection, "integer", n = 1, size = 2, endian = "little")
  } else {
    readBin(connection, "integer", n = 1, size = 4, endian = "little")
  }
  header <- rawToChar(readBin(connection, "raw", n = header_size))
  shape_text <- sub(".*'shape': \\(([^)]*)\\).*", "\\1", header)
  shape <- as.integer(strsplit(gsub(" ", "", shape_text), ",")[[1]])
  if (length(shape) != 2 || anyNA(shape)) {
    stop("Unsupported NumPy array shape in ", file)
  }
  dtype <- if (grepl("f8", header)) {
    8
  } else if (grepl("f4", header)) {
    4
  } else {
    stop("Unsupported NumPy data type in ", file)
  }
  values <- readBin(
    connection, "numeric",
    n = prod(shape), size = dtype, endian = "little"
  )
  as.data.frame(t(matrix(values, nrow = shape[1], ncol = shape[2])))
}

load_test_data <- function(prediction_file, indicator) {
  # Pair predictions with the labels from the same held-out groups. The
  # ground-truth NumPy files are not used because they were generated from
  # validation data in the training script.
  prediction <- read_npy(prediction_file)
  columns <- indicator_columns[[indicator]]
  if (ncol(prediction) != length(columns)) {
    stop("Unexpected number of indicators in ", prediction_file)
  }
  names(prediction) <- columns
  truth_source <- read.csv(
    ground_truth_files[[indicator]],
    check.names = FALSE, stringsAsFactors = FALSE
  )
  truth_source <- truth_source[
    grepl(paste(oos_triplets, collapse = "|"), truth_source$image_path),
    columns,
    drop = FALSE
  ]
  if (nrow(prediction) != nrow(truth_source)) {
    stop(
      "No aligned ground truth found for ", prediction_file,
      ": predictions have ", nrow(prediction),
      " rows, while the selected test labels have ", nrow(truth_source),
      " rows. Regenerate the test ground-truth output."
    )
  }
  truth <- truth_source
  names(truth) <- paste0(columns, "_gt")
  cbind(prediction, truth)
}

evaluate <- function(data, indicator, model_name, model_file) {
  # Calculate common error metrics and type-specific metrics for each indicator.
  prediction_names <- indicator_columns[[indicator]]
  return(do.call(rbind, lapply(prediction_names, function(prediction_name) {
    truth_name <- paste0(prediction_name, "_gt")
    truth <- data[[truth_name]]
    prediction <- data[[prediction_name]]
    keep <- complete.cases(truth, prediction)
    truth <- truth[keep]
    prediction <- prediction[keep]

    # Complexity indicators are discrete/ordinal; making sure they are by rounding
    if (indicator == "complexity") {
      truth <- round(truth)
    }

    if (!length(truth)) {
      return(NULL)
    }
    error <- prediction - truth
    mse <- mean(error^2)

    r2 <- if (length(unique(truth)) > 1) {
      1 - sum(error^2) / sum((truth - mean(truth))^2)
    } else {
      NA_real_
    }
    # Mean relative error
    non_zero <- truth != 0
    mre <- if (any(non_zero)) {
      mean(abs(error[non_zero]) / abs(truth[non_zero]))
    } else {
      NA_real_
    }

    # Kullback-Leibler Divergence D_KL(truth || prediction) across observations
    eps <- 1e-12
    t_pos <- pmax(truth, 0)
    p_pos <- pmax(prediction, 0)
    kl_div <- if (sum(t_pos) > 0 && sum(p_pos) > 0) {
      p_dist <- t_pos / sum(t_pos)
      q_dist <- pmax(p_pos / sum(p_pos), eps)
      q_dist <- q_dist / sum(q_dist)
      idx <- p_dist > 0
      sum(p_dist[idx] * log(p_dist[idx] / q_dist[idx]))
    } else {
      NA_real_
    }

    base_metrics <- list(
      indicator = prediction_name,
      metric_type = if (indicator == "complexity") "classification" else "regression",
      n = length(truth),
      RMSE = sqrt(mean(error^2)),
      MSE = mse,
      MAE = mean(abs(error)),
      MRE = mre,
      KL_divergence = kl_div,
      R2 = r2,
      bias = mean(error),
      pearson_r = if (length(unique(truth)) > 1 && length(unique(prediction)) > 1) {
        cor(truth, prediction)
      } else {
        NA_real_
      },
      normalized_RMSE = if (diff(range(truth)) > 0) {
        sqrt(mean(error^2)) / diff(range(truth))
      } else {
        NA_real_
      },
      accuracy = NA_real_,
      balanced_accuracy = NA_real_,
      macro_f1 = NA_real_,
      model = model_name,
      model_file = model_file
    )
    if (indicator == "complexity") {
      # Complexity labels are ordinal classes, so map continuous predictions
      # to the nearest observed class before calculating classification scores.
      classes <- sort(unique(truth))
      prediction_class <- classes[
        max.col(-abs(outer(prediction, classes, "-")), ties.method = "first")
      ]
      truth_factor <- factor(truth, levels = classes)
      prediction_factor <- factor(prediction_class, levels = classes)
      confusion <- table(truth_factor, prediction_factor)
      recall <- diag(confusion) / rowSums(confusion)
      precision <- diag(confusion) / colSums(confusion)
      f1 <- 2 * precision * recall / (precision + recall)
      base_metrics$accuracy <- mean(truth_factor == prediction_factor)
      base_metrics$balanced_accuracy <- mean(recall[is.finite(recall)])
      base_metrics$macro_f1 <- mean(f1[is.finite(f1)])
    }
    data.frame(
      base_metrics,
      check.names = FALSE
    )
  })))
}

results <- do.call(rbind, lapply(names(model_dirs), function(indicator) {
  # Evaluate every available model, rather than only the newest model overall.
  prediction_files <- prediction_files_by_model(model_dirs[[indicator]])
  if (!length(prediction_files)) {
    warning("No test prediction arrays found in ", model_dirs[[indicator]])
    return(NULL)
  }
  do.call(rbind, lapply(names(prediction_files), function(model_name) {
    prediction_file <- prediction_files[[model_name]]
    data <- load_test_data(prediction_file, indicator)
    evaluate(data, indicator, model_name, prediction_file)
  }))
}))
results <- as_tibble(results)
results <- results |> select(-model_file)
results <- unique(results)

# Plotting and table creation
rmse_plot <- ggplot2::ggplot(
  data = results,
  aes(
    x = indicator,
    y = RMSE,
    fill = model
  )
) +
  # ggplot2::geom_point(position = position_dodge(width = 0.25)) +
  ggplot2::geom_col(
    position = "dodge",
    width = 0.75,
    color = "white",
    linewidth = 0.2
  ) +
  ggplot2::coord_flip() +
  ggplot2::facet_wrap(
    ~metric_type,
    scales = "free",
    labeller = as_labeller(c(
      "classification" = "Complexity estimation", # "Classification",
      "regression" = "Groundcover estimation" # "Regression"
    ))
  ) +
  ggplot2::scale_fill_brewer(
    palette = "Paired",
    guide = guide_legend(reverse = TRUE, nrow = 2)
  ) +
  labs(
    x = NULL,
    y = "RMSE",
    fill = "Model"
  ) +
  ggpubr::theme_pubclean(base_size = 16) +
  ggplot2::theme(
    # Legend placement
    legend.position = "top",
    legend.justification = "left",
    legend.title = element_text(face = "bold")
  )


error_plot <- ggplot2::ggplot(
  results,
  ggplot2::aes(x = MAE, y = RMSE, color = model)
) +
  ggplot2::geom_point(size = 2.5, alpha = 0.8) +
  ggplot2::facet_wrap(~metric_type, scales = "free") +
  ggplot2::labs(
    title = "Error profile by model",
    subtitle = "Models closer to the lower-left have smaller errors",
    x = "Mean absolute error (MAE)", y = "Root mean squared error (RMSE)",
    color = "Model"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(legend.position = "bottom")

gc_metrics <- results |>
  dplyr::filter(metric_type == "regression") |>
  dplyr::select(
    Model = model, Indicator = indicator, KL_divergence, MRE, MSE, RMSE
  )
compl_metrics <- results |>
  dplyr::filter(metric_type == "classification") |>
  dplyr::select(
    Model = model, Indicator = indicator, MRE, RMSE, Accuracy = accuracy
  )

# RMSE versus MAE shows whether model errors contain larger outliers.
gc_metrics_table <- flextable::flextable(gc_metrics) |>
  flextable::colformat_double(digits = 3) |>
  flextable::theme_booktabs() |>
  flextable::color(i = seq(2, nrow(gc_metrics), 2), color = "black", part = "body") |>
  flextable::bg(i = seq(2, nrow(gc_metrics), 2), bg = "#f9f9f9", part = "body") |>
  flextable::hline(i = c(10, 20, 30, 40, 50, 60, 70, 80, 90)) |>
  flextable::autofit() |>
  flextable::align(align = "center", part = "all") |>
  flextable::bold(part = "header") |>
  flextable::fit_to_width(max_width = 6.5)
gc_metrics_table

compl_metrics_table <- flextable::flextable(compl_metrics) |>
  flextable::colformat_double(digits = 3) |>
  flextable::theme_booktabs() |>
  flextable::color(i = seq(2, nrow(compl_metrics), 2), color = "black", part = "body") |>
  flextable::bg(i = seq(2, nrow(compl_metrics), 2), bg = "#f9f9f9", part = "body") |>
  flextable::hline(i = c(9, 18, 27, 36, 45, 54, 63, 72, 81)) |>
  flextable::autofit() |>
  flextable::align(align = "center", part = "all") |>
  flextable::bold(part = "header") |>
  flextable::fit_to_width(max_width = 6.5)
compl_metrics_table

## Plots
error_plot
rmse_plot

## Save csv and tables
output_dir <- "output"
write.csv(
  results,
  file.path(output_dir, "model_performance_by_indicator.csv"),
  row.names = FALSE
)
flextable::save_as_docx(
  gc_metrics_table,
  path = file.path(output_dir, "groundcover_indicator_model_perf.docx")
)
flextable::save_as_docx(
  compl_metrics_table,
  path = file.path(output_dir, "complexity_indicator_model_perf.docx")
)
ggsave(
  filename = file.path(output_dir, "rmse_indicators_models.png"),
  plot = rmse_plot,
  width = 12,
  height = 15,
  scale = 1
)
