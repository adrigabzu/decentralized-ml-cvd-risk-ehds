# Decentralised development and evaluation of machine learning models for estimating cardiovascular risk in 23 million individuals using nationwide health registers from four European countries

Analysis code and final models for estimating the 5-year risk of incident cardiovascular disease (CVD) from nationwide health registers in Denmark, Finland, France and Norway. The study was conducted as a pilot use case for the European Health Data Space (EHDS2 pilot). Individual-level data stayed within each country's secure processing environment, and only models and aggregated, disclosure-checked results were shared across borders. The results, figures and tables are reported in the manuscript and its supplementary material; this repository holds the code behind them and the trained models.

## Contributors to this repository

| Surname, name           | Affiliation                                  | ![orcid](https://orcid.org/sites/default/files/images/orcid_16x16.png) ORCID |
| ----------------------- | -------------------------------------------- | ---------------------------------------------------------------------------- |
| Zucco, Adrian Gabriel   | University of Copenhagen, Denmark            | https://orcid.org/0000-0002-9827-1559                                        |
| Forster, Rachel Bedenis | Norwegian Institute of Public Health, Norway | https://orcid.org/0000-0002-7952-3570                                        |
| Rawat, Arti             | University of Bordeaux, France               | https://orcid.org/0000-0001-6597-5720                                        |
| Vuorinen, Anna-Leena    | Tampere University, Finland                  | https://orcid.org/0000-0002-5658-1305                                        |
## Citation

Citation details will be added once the manuscript is available as a preprint.

---
## Study overview

|                        |                                                                                                                                                                     |
| ---------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| **Design**             | Population-based cohort study, with models developed within countries and validated across countries                                                                |
| **Population**         | 23,717,064 individuals aged 18–85 years: Denmark (n=4,189,421), Finland (n=4,145,550), France (n=11,744,558), Norway (n=3,637,535)                                  |
| **Data sources**       | National health registers: demographics (age, sex), inpatient diagnoses (ICD-10) and dispensed medications (ATC)                                                    |
| **Study period**       | 2010–2018 (descriptive statistics and cumulative incidence)                                                                                                         |
| **Observation window** | 2010–2013. Predictors are derived from this period and individuals with prevalent CVD are excluded                                                                  |
| **Prediction window**  | 2014–2018                                                                                                                                                           |
| **Outcome**            | First fatal or non-fatal ischaemic heart disease or stroke, excluding haemorrhagic stroke (ICD-10 I20–I25, I63, I64), with country-specific operational definitions |

The Nordic cohorts cover the full adult populations. The French cohort is a random sample of about 12 million of roughly 36 million eligible people (about one third) in the General Health Insurance Scheme (Régime Général) of the national health data system (SNDS).
## Decentralised analysis framework
1. **Common data model.** Each country converted its national data to a shared format using a modified version of the [Common Data Model Builder](https://github.com/cienciadedatosysalud/cdmb), so the same scripts could run unchanged at every site.
2. **Local execution.** Analysts ran the pipeline inside each country's secure processing environment. Only aggregated estimates, disclosure-checked figures and counts above five individuals left these environments.
3. **Descriptive and statistical analyses.** Cohort characteristics, ICD-10 codes of the outcome, codes recorded before incident CVD, Aalen-Johansen cumulative incidence and cause-specific Cox models for registry-based proxies of traditional risk factors.
4. **Models of increasing complexity**, using a 70/15/15 train/validation/test split within each country: logistic regression on age and sex; logistic regression and gradient boosted decision trees (GBDT, LightGBM) on age, sex and the proxy risk factors; and GBDT on all dispensed medications and inpatient diagnoses. Features with a prevalence below 1% or a Spearman correlation above 0.7 with another feature were removed.
5. **Shared feature set.** The 25 predictors ranked in the top 20% of gain-based importance in all four countries were used to train the final national models.
6. **Cross-country validation and ensemble.** Each national model was shared and evaluated on the test data of every country. The ensemble averages the predicted probabilities of the four national models. These models are in [`final_models/`](final_models/).

Hyperparameters were tuned to minimise the Brier score with racing (ANOVA-based futility analysis). Because of memory constraints, tuning for the full feature sets was done in Denmark and France only, and the Danish parameters were applied in Finland and Norway. Performance was assessed by ROC-AUC, PR-AUC, scaled Brier score and calibration (slope, intercept, R²) overall and by age and sex, with 95% bootstrap confidence intervals from 1000 iterations.

## Predicting CVD risk on new data

The four final country models are in [`final_models/`](final_models/), in LightGBM text format. Each returns the 5-year risk of CVD, and the ensemble used in the paper is the mean of the four risks.

1. Prepare one row per individual with the model variables, measured over the four years before the start of prediction: `age` (18 to 85 years), `sex` (0 = male, 1 = female), `total_meds` (number of medication records), `total_diagnoses` (number of inpatient diagnosis records) and the number of dispensings of each ATC code used by the models. Each model file lists its variables in its first lines (`feature_names=`), and [`predict_on_new_data/example_data.csv`](predict_on_new_data/example_data.csv) shows the format.
2. Point `predict_on_new_data/predict.R` to your file (it reads `example_data.csv` by default) and run it from that folder:

   ```sh
   cd predict_on_new_data
   Rscript predict.R
   ```

   It writes `predictions.csv` with the risk from each country model and from the ensemble. It needs only the `lightgbm` R package.
3. Calibration varied between countries, so check it in your own data before using the predictions. Individual predictions are an intermediate step: summarise them over groups (for example by age, sex or region) for population-level estimates. They are not meant for assessing individual people.

## Repository structure

```
src/                   analysis scripts and shared settings
  config.R             packages and shared settings (country, paths, study dates, seed, cores, disclosure limit)
  _useful_functions.R  functions shared by the model scripts
data/synthetic/        synthetic data in the common data model, for testing the pipeline
data/cdm/              common data model definition and code catalogues
data/feature_labels.csv  descriptions of the ICD-10 and ATC codes used by the models
final_models/          the four final country models and a script to check them before sharing
results/               results exported by each country for the final models, and combined results
predict_on_new_data/   example of using the final models on new data
```

Scripts are named `<step>_<area>_<where>_<content>.R`. The step number gives the order. The area is `data` (cohort and features), `desc` (descriptives), `stats` (incidence and Cox models) or `ml` (machine learning). `node` scripts run inside each country's secure environment on individual-level data and write aggregated results to `outputs/`. `combined` scripts run on the results exported by all countries, stored in `results/<country>/`. The two `synthetic` scripts generate the synthetic data.

## Requirements
The analyses were run in R 4.5.2. `src/config.R` sets up R for this project: it lists every package the scripts use and installs any that are missing, and it holds the settings shared by all scripts (country, data paths, study dates, seed, number of cores and the disclosure limit). Every script sources it, so it is the only file to edit before running the code. The main packages are `tidyverse`, `tidymodels`, `bonsai`, `lightgbm`, `finetune`, `arrow`, `data.table`, `tidytable`, `survival`, `survminer`, `tableone`, `meta`, `patchwork` and `writexl`. The French models were trained and tuned in a Spark-based distributed computing environment because of the cohort size.


## Funding
This work was funded by the European Health and Digital Executive Agency (HaDEA, grant 101079839) through the EHDS2 pilot, together with its national partners: the Danish Health Data Authority, Findata/THL, the Health Data Hub and the Norwegian Directorate of Health. The full list of funders is given in the manuscript. The views and opinions expressed are those of the authors only and do not necessarily reflect those of the European Union or HaDEA. Neither the European Union nor the granting authority can be held responsible for them.

## Data availability
The authors cannot share individual-level data, because national legislation and the data permits limit access to approved researchers working within secure processing environments. Access to the same data can be requested from:

- **Denmark:** Statistics Denmark and the Danish Health Data Authority
- **Finland:** Findata
- **France:** the Health Data Hub, with authorisation from CNIL
- **Norway:** HelseData.no at the Norwegian Institute of Public Health

## ⚠️ Disclaimer & Terms of Use
### Strictly for Public Health and Research
This software and models are provided specifically for use in public health initiatives, academic research and teaching. It is NOT intended for clinical or commercial use. By using, copying, or distributing this software, you agree to the following:
### Permitted Use
- Academic and non-commercial research
- Public health initiatives and policy analysis
- Population-level risk estimation, health surveillance and planning of preventive programmes
### Prohibited Use
The following uses are **explicitly prohibited**:

- Use for clinical decision-making about individual patients, including diagnosis, treatment, referral or screening decisions
- Use by insurance companies, actuarial firms, or any entity to assess, price, deny, or adjust insurance coverage or premiums
- Use for any form of commercial profit or revenue generation
- Use in automated decision-making systems that may discriminate against individuals based on predicted health risk
- Integration into proprietary commercial products or services
### Intended Use
The models were developed for population-level estimation of cardiovascular risk in public health research and planning. They are not a medical device, have not been evaluated for clinical use, and must not be used to make decisions about the diagnosis, treatment or care of individual patients. Predictions are statistical estimates, best interpreted as aggregates over groups. The authors accept no liability for any use of the models outside this scope.
## License
This project is licensed under the [PolyForm Noncommercial License 1.0.0](LICENSE).
