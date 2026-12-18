# Predicting CVD risk on new data

`predict.R` applies the four country models in [`final_models/`](../final_models/) to `example_data.csv` and writes `predictions.csv` with the 5-year risk of CVD from each model and from the ensemble (the mean of the four). It needs only the `lightgbm` R package.

```sh
cd predict_on_new_data
Rscript predict.R
```

`example_data.csv` holds 200 made-up individuals. To use your own data, provide one row per individual with these columns, measured over a 4-year observation period before the start of prediction:

| Column | Content |
|---|---|
| `age` | Age in years at the start of prediction (the models were trained on ages 18 to 85) |
| `sex` | 0 = male, 1 = female |
| `total_meds` | Number of medication dispensings |
| `total_diagnoses` | Number of inpatient diagnosis records |
| ATC codes (`B01A`, `C10A`, ...) | Number of dispensings of each 4-character ATC code |

Each model lists the columns it needs in the first lines of its file (`feature_names=`). `example_data.csv` has every column used by any of the four models.

The models were developed for population-level risk estimation in the four countries. Check calibration in your own data before using the predictions. Individual predictions are an intermediate step: summarise them over groups (for example by age, sex or region) for population-level estimates. They are not meant for assessing individual people or for clinical decisions.
