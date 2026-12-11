# R analyses

The R code combines image-derived indicators with field observations to assess disturbance detection, disturbance severity, and post-disturbance reorganization pathways. The analysis pipeline uses random-forest models and evaluates results at plot and patch levels.

## Before running the analyses

Install R and the packages used by the scripts. Core analysis dependencies include `tidyverse`, `caret`, and `randomForest`; figure and sensitivity scripts also use packages such as `ggpubr`, `patchwork`, `paletteer`, `flextable`, `officer`, and `yardstick`.

The required data and model outputs are not all tracked in this repository. In particular:

- The label-based analysis reads the latest Xception `predictions.csv` files from `../output/groundcover/xception/` and `../output/complexity/xception/`. Generate these using the Python workflow first.
- Field data are loaded from `data_franconia/BA_severity_estimation.csv` and `../../1_dataRaw/out_reorg_full_v3/out_reorg_full.Rdata`.
- The image-feature analysis reads a CSV path currently hard-coded in `support_functions.R`. Update it to point to your image-feature export before using the `imgfeat` configurations.
- `generate_supplement_figures.R` also reads `../output/TableS2_DNNs_holdout_metrics.csv` and `../output/TableS3_DNNs_10fold_results.csv`. Figure S6 additionally requires the groundcover and complexity plausibility-check spreadsheets under `../../1_dataRaw/`.

Several scripts contain machine-specific `setwd()` paths. Update those paths to this repository's `R/` directory before running a script. Check other hard-coded input paths in the script as well; the R workflows are not currently portable without these edits.

## Recommended analysis workflow

1. Prepare the required model predictions and field data described above.
2. Update the working directory and input paths in `analysis.R` and `support_functions.R`.
3. Run the analysis pipeline from the `R/` directory:

   ```bash
   Rscript analysis.R
   ```

   `analysis.R` runs the configured label- and image-feature analyses, then writes one RDS file per configuration and a combined metrics CSV to `R/output/analyses/`. The RDS filenames end in `_ref.rds`.
4. Update the working directory in `generate_supplement_figures.R`, provide the required tables and plausibility spreadsheets, then select an analysis RDS by its exact filename stem. For example:

   ```bash
   ANALYSIS_NAME=labels_random_meanpatch_ref Rscript generate_supplement_figures.R
   ```

   The script writes supplementary Tables S2-S4 and Figures S2-S6 under `R/output/supplement/<analysis_name>/`. Figure S6 is skipped with a warning if its plausibility spreadsheets are missing.
5. To run the groundcover-versus-complexity sensitivity analysis, prepare the Xception predictions and field data, update the paths in `sensitivity_compl_indis.R`, and run it from `R/`. It writes sensitivity metrics and Figures S7-S8 under `R/output/`.

The pipeline uses repeated 10-fold cross-validation and can take time to run. The set of data configurations and model seeds is defined near the top of `analysis.R`.

## Script guide

- `analysis.R` — runs the configured analyses and saves the result objects and combined metrics.
- `analysis_engine.R` — builds datasets, fits the disturbance, severity, and pathway models, and computes metrics.
- `support_functions.R` — loads and combines image predictions/features with field data and provides shared helpers.
- `generate_supplement_figures.R` — builds supplementary tables and figures from a saved analysis object.
- `sensitivity_compl_indis.R` — compares indicator sets and calculates variable importance and out-of-sample metrics.
- `generate_figures.R` and `compare_approaches.R` — additional analysis and figure-generation workflows; review their configured input paths before use.
- `01_Visualize_train_val.Rmd` — explores neural-network training histories and model metrics.
- `02_Analysis.Rmd` and `00_label_plausibility.R` — legacy analysis material; relevant label-plausibility logic is included in `generate_supplement_figures.R`.
- `03_table_figure_creation.R` — creates manuscript tables and Figures 3-4 from intermediate files in `R/output/`.
- `old_code/` — archived or superseded scripts.

The legacy manuscript workflow used `00_label_plausibility.R`, `01_Visualize_train_val.Rmd`, `02_Analysis.Rmd`, and `03_table_figure_creation.R`. For the current standardized analysis and supplement workflow, use `analysis.R` followed by `generate_supplement_figures.R`.
