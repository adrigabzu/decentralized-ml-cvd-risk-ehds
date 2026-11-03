# Decentralised machine learning for estimating cardiovascular risk across four European countries

Analysis code and trained models for estimating the 5-year risk of incident cardiovascular disease (CVD) from nationwide health registers in Denmark, Finland, France and Norway. The study was conducted as a pilot use case for the European Health Data Space (EHDS2 pilot). Individual-level data stayed within each country's secure processing environment, and only models and aggregated, disclosure-checked results were shared across borders.

---
## Study overview

|                        |                                                                                                                                                                     |
| ---------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| **Design**             | Population-based cohort study, with models developed within countries and validated across countries                                                                |
| **Population**         | 23,717,064 individuals aged 18–85 years: Denmark (n=4,189,421), Finland (n=4,145,550), France (n=11,744,558), Norway (n=3,637,535)                                  |
| **Data sources**       | National health registers: demographics (age, sex), inpatient diagnoses (ICD-10) and dispensed medications (ATC)                                                    |
| **Observation window** | 2010–2013. Predictors are derived from this period and prevalent CVD is excluded                                                                                    |
| **Prediction window**  | 2014–2018                                                                                                                                                           |
| **Outcome**            | First fatal or non-fatal ischaemic heart disease or stroke, excluding haemorrhagic stroke (ICD-10 I20–I25, I63, I64), with country-specific operational definitions |

The Nordic cohorts cover the full adult populations. The French cohort is a random sample of about one third of eligible people in the General Health Insurance Scheme (Régime Général) of the national health data system (SNDS).
## Decentralised analysis framework
1. **Common data model.** Each country converted its national data to a shared format using a modified version of the [Common Data Model Builder](https://github.com/cienciadedatosysalud/cdmb), so the same scripts could run unchanged at every site.
2. **Local execution.** Analysts ran the pipeline inside each country's secure processing environment. Only aggregated estimates, disclosure-checked figures and counts above five individuals left these environments.
3. **Models of increasing complexity**, using a 70/15/15 train/validation/test split within each country from logistic regression using only age and sex to gradient boosted decision trees using all available dispensed medications and inpatient diagnoses.
4. **Shared feature set.** The 25 predictors ranked in the top 20% of gain-based importance in all four countries were used to train the final national models.
5. **Cross-country validation and ensemble.** Each national model was shared and evaluated on the test data of every country. The ensemble averages the predicted probabilities of the four national models. These models can be found in

Hyperparameters were tuned to minimise the Brier score with racing (ANOVA-based futility analysis). Performance was assessed by ROC-AUC, PR-AUC, scaled Brier score and calibration (slope, intercept, R²) overall and by age and sex, with 95% bootstrap confidence intervals from 1000 iterations.
## Main results
- The 25 shared predictors included age, sex, the total number of unique medications and diagnoses, and dispensed medications for cardiometabolic, inflammatory and mental health conditions.
- The GBDT models outperformed logistic regression on age and sex, with biggest gains in ROC-AUC gains of up to 11.0 percentage points for age groups with the highest disease burden (75–85 years)
- Averaging the national models reduced the loss of discrimination seen when a single-country model was applied in another country. The ensemble's performance in each country's test set:

| | Denmark | Finland | France | Norway |
|---|---|---|---|---|
| ROC-AUC | 0.818 | 0.854 | 0.816 | 0.844 |
| Calibration slope | 0.823 | 1.28 | 0.508 | 1.20 |
Calibration varied between countries, so it should be checked locally before the models are used in a new setting.
## Requirements
The analyses were run in R 4.4.1. The main packages are `tidyverse`, `tidymodels`, `bonsai`, `lightgbm`, `finetune`, `probably`, `glmnet`, `arrow`, `data.table`, `tidytable`, `vip`, `shapviz` and `pmsampsize`. The French models were trained and tuned in a Spark-based distributed computing environment because of the cohort size.
## Data availability
The authors cannot share individual-level data, because national legislation and the data permits limit access to approved researchers working within secure processing environments. Access to the same data can be requested from:

- **Denmark:** Statistics Denmark and the Danish Health Data Authority
- **Finland:** Findata
- **France:** the Health Data Hub, with authorisation from CNIL
- **Norway:** HelseData.no at the Norwegian Institute of Public Health
## Contributors to this repository

| Surname, name           | Affiliation                                  | ![orcid](https://orcid.org/sites/default/files/images/orcid_16x16.png) ORCID |
| ----------------------- | -------------------------------------------- | ---------------------------------------------------------------------------- |
| Zucco, Adrian Gabriel   | University of Copenhagen, Denmark            | https://orcid.org/0000-0002-9827-1559                                        |
| Forster, Rachel Bedenis | Norwegian Institute of Public Health, Norway | https://orcid.org/0000-0002-7952-3570                                        |
| Rawat, Arti             | University of Bordeaux, France               | https://orcid.org/0000-0001-6597-5720                                        |
| Vuorinen, Anna-Leena    | Tampere University, Finland                  | https://orcid.org/0000-0002-5658-1305                                        |
## Citation

Citation details will be added once the manuscript is available as a preprint.
## Funding
This work was funded by the European Health and Digital Executive Agency (HaDEA, grant 101079839) through the EHDS2 pilot, together with its national partners: the Danish Health Data Authority, Findata/THL, the Health Data Hub and the Norwegian Directorate of Health. The full list of funders is given in the manuscript. The views and opinions expressed are those of the authors only and do not necessarily reflect those of the European Union or HaDEA. Neither the European Union nor the granting authority can be held responsible for them.
## ⚠️ Disclaimer & Terms of Use
### Strictly for Public Health and Research
This software and models are provided specifically for use in public health initiatives, academic research, and clinical education. It is NOT intended for commercial applications. By using, copying, or distributing this software, you agree to the following:
### Permitted Use
- Academic and non-commercial research
- Public health initiatives and policy analysis
- Clinical decision support in non-profit or public healthcare settings
### Prohibited Use
The following uses are **explicitly prohibited**:

- Use by insurance companies, actuarial firms, or any entity to assess, price, deny, or adjust insurance coverage or premiums
- Use for any form of commercial profit or revenue generation
- Use in automated decision-making systems that may discriminate against individuals based on predicted health risk
- Integration into proprietary commercial products or services
### Medical Disclaimer
This tool is **not a substitute for professional medical assessment**. Predictions are statistical estimates and should only be interpreted by qualified healthcare professionals in appropriate clinical contexts. The authors accept no liability for clinical decisions made on the basis of this tool. The models were developed for population-level risk estimation, not as a clinical decision-support tool.
## License
This project is licensed under the [PolyForm Noncommercial License 1.0.0](LICENSE).
