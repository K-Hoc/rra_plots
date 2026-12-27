# A computer vision-based assessment of post-disturbance forest resilience

This repository contains the code and analysis for assessing forest-plot images after disturbance. Pretrained convolutional neural networks are trained to estimate groundcover indicators and the complexity of the surrounding vegetation. Their predictions are used in downstream analyses of vegetation trajectories and forest resilience.

## Repository contents

- `one_fold_wrapper.py`, `train_one_fold.py`, and `model_zoo.py` — cross-validation and final model training
- `predict.py` and `post_train_predict_script.py` — predictions and export of training and evaluation results
- `1_train_all_models.sh`, `2_run_predictions.sh`, and `3_post_train.sh` — batch orchestration scripts
- `preprocess.py` — image loading, preprocessing, augmentation, and label utilities
- `gather_images.py` and `extract_image_features.py` — image-list generation and handcrafted image-feature extraction
- `notebooks/` — workflow and activation-analysis notebooks
- `R/` — statistical analyses and figure-generation scripts

## Requirements and environment

The supplied Conda environment uses Python 3.11 and includes TensorFlow, Keras, and the project's Python dependencies.

```bash
conda env create -f environment.yml
conda activate rra_plot_3.11
```

`environment.yml` was exported from a particular machine and contains a machine-specific Conda prefix. If Conda tries to use that path, remove the `prefix:` line from the file before creating the environment.

Training benefits from a compatible NVIDIA GPU, but the batch shell scripts are configured for the original machine: they activate a named environment, select a GPU, and change to a fixed project directory. Update those settings before using the scripts elsewhere, or run the Python commands below from the repository root.

## Data

Training scripts expect CSV files with an `image_path` column and label columns whose names begin with `gc` for groundcover or `grade` for vegetation complexity. The training scripts in `1_train_all_models.sh` refer to:

- `../1_dataRaw/paths_and_labels.csv` — groundcover labels
- `../1_dataRaw/compl_cleaned.csv` — complexity labels

Update these paths or supply your own compatible CSV files. Each image path must resolve to an available image. The training wrapper reserves images whose paths contain `03_spruce`, `26_beech`, `47_oak`, or `64_pine` for its held-out test set.

Prediction also requires a newline-separated `matched_images.txt` in the current working directory. Paths in this list should identify the images to predict. `predict.py` uses filenames ending in `P.jpg` for groundcover and filenames not ending in `P.jpg` for complexity. The included `gather_images.py` has example paths and a filename pattern in its `__main__` block; edit those values to fit your data before running it.

## Workflow

### Train a model

Run one model from the repository root. Replace the CSV path with the appropriate label file:

```bash
# Groundcover
python one_fold_wrapper.py --model B0 \
  --csv ../1_dataRaw/paths_and_labels.csv \
  --output output/groundcover --ground True

# Vegetation complexity
python one_fold_wrapper.py --model B0 \
  --csv ../1_dataRaw/compl_cleaned.csv \
  --output output/complexity
```

Available model selectors are `B0`, `B2`, `B4`, `B5`, `B7`, `XCEPTION`, `CNT`, `CNS`, `CNB`, `CNL`, and `CNXL`. Training performs 10-fold cross-validation and then fits a final model. Results are saved under the output directory in a model-specific, timestamped folder.

To run the repository's full set of groundcover and complexity models, first update the paths and environment settings in `1_train_all_models.sh`, then run:

```bash
bash 1_train_all_models.sh
```

### Predict and post-process

After training, identify the timestamped model output directory and ensure `matched_images.txt` is available:

```bash
# Groundcover
python predict.py --model B0 \
  --output output/groundcover/efficientnetb0/<timestamp> \
  --groundcover True

# Complexity
python predict.py --model B0 \
  --output output/complexity/efficientnetb0/<timestamp>
```

Predictions are written to `predictions.csv` in the model output directory. To export training history and saved evaluation arrays, run:

```bash
python post_train_predict_script.py --model B0 \
  --output output/groundcover/efficientnetb0/<timestamp> \
  --groundcover True
```

Omit `--groundcover True` for complexity models. The corresponding batch scripts, `2_run_predictions.sh` and `3_post_train.sh`, use the latest timestamped run for each model and have the same machine-specific path settings as the training script.

### Extract image features (optional)

The feature extractor accepts a CSV containing an `image_path` column or a plain-text image list:

```bash
python extract_image_features.py \
  --input-csv matched_images.txt \
  --output-csv image_features.csv \
  --skip-missing
```

Use `--image-root PATH` to prepend a directory to relative image paths. Features include color statistics, texture, entropy, edge, contour, and shape measures.

### Run the R analyses

The downstream analyses and figure scripts are in `R/`. See [R/ReadMe.md](R/ReadMe.md) for the current recommended R workflow and the roles of the analysis scripts.

## Outputs

Each training run creates a timestamped model directory containing the saved Keras model, training history, cross-validation results, and validation/test prediction arrays. Prediction writes `predictions.csv`; post-processing creates CSV exports and a training-metrics plot in that model directory. Generated model outputs are not included in the repository.

## Citation

If you use this code or its results, cite the associated work:

> Hochholzer, K., Potterf, M., Reuss, M., Seidl, R., & Rammer, W. (2026). A computer vision-based assessment of post-disturbance forests. Ecological Informatics, https://doi.org/10.1016/j.ecoinf.2026.104213

## License and acknowledgements

This repository is released under the Creative Commons Attribution 4.0 International license; see [LICENSE](LICENSE).

The study is part of the [FutureForest.ai](https://future-forest.eu/) project, funded by the German Federal Ministry for the Environment, Climate Action, Nature Conservation and Nuclear Safety (67KI21002A). Thanks to the field teams for image collection and to the collaborators who provided feedback during development.
