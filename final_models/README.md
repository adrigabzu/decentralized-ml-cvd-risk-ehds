# Final country models

The four LightGBM models trained on the common features in Denmark, Finland, France and Norway (`src/04_2_ml_node_train_common_features.R`), in LightGBM text format. All four return the 5-year risk of CVD, P(target = 1), and take sex coded as in the common data model, **0 = male, 1 = female**.

| File | Country |
|---|---|
| `DK_gbt_commonFeat_trainedModel.txt` | Denmark |
| `FI_gbt_commonFeat_trainedModel.txt` | Finland |
| `FR_gbt_commonFeat_trainedModel.txt` | France |
| `NO_gbt_commonFeat_trainedModel.txt` | Norway |

The files contain no disclosive information: node counts are rounded to tens (minimum 10) and node weights and variable ranges are removed. This does not change the predictions.

## Use

The ensemble used in the paper is the mean of the four predicted risks. `src/04_4_ml_node_ensemble.R` applies these files to a local test set, and [`predict_on_new_data/`](../predict_on_new_data/) shows how to use them on new data. The input variables of each model are listed in the `feature_names=` line of its file.

`check_lightgbm_files.py` checks model files before they are shared (encoding, predictions and disclosive content) and can write redacted copies.
