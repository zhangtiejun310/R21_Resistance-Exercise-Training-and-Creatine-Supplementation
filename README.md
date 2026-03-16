# R21 Pilot Study Data and Analysis

This repository contains **data and analysis files from a pilot study conducted for an R21 project**.

Data were collected at **two time points**:

* Baseline (pre-intervention)
* Post-intervention

The dataset includes **demographic information, pre-existing medical conditions, and several patient-reported outcome measures**. Several questionnaire subscales require **rescoring according to their scoring guidelines**, including:

* EORTC QLQ-C30
* SarQoL
* IPAQ
* FACT-Cog

Rescored variables are appended to the processed dataset used for analysis.

---

# Repository Structure

## Data Files

* **Data_R21.xlsx**
  Raw data file containing all collected variables.

* **Data Dictionary_11.20.xlsx**
  Data dictionary describing all variables included in the dataset.

* **r21_scored_data.xlsx**
  Processed dataset containing the original data with appended rescored questionnaire subscales.

---

## Analysis Files

* **r21 data analysis.qmd**
  Quarto (`.qmd`) file containing the R code used for data cleaning, scoring, and statistical analysis.

* **r21 data analysis.html**
  Rendered HTML output generated from the Quarto analysis file.

* **Manuscript Table5 and Table6.xlsx**
  Preliminary results used to generate **Table 5 and Table 6** for the manuscript.

---

## SarQoL Scoring Files

These files are used to compute **SarQoL scores** using an R script.

* **20250407_Rscript_SarQoL.r**
  R script used to calculate SarQoL scores.

* **SarQoL on R_explanation.pdf**
  Instructions for running the SarQoL scoring script in R.

* **SarQoL_score.xlsx**
  Excel template for entering SarQoL questionnaire responses.

### Baseline SarQoL Data

* **PRE_SarQoL_score.xlsx**
  Raw SarQoL responses collected at the **baseline time point**.

* **PRE_SarQoL_score_form_full_OUTPUTtest.xlsx**
  Rescored SarQoL dataset generated using
  `20250407_Rscript_SarQoL.r` and `PRE_SarQoL_score.xlsx`.

### Post-Intervention SarQoL Data

* **POST_SarQoL_score.xlsx**
  Raw SarQoL responses collected at the **post-intervention time point**.

* **POST_SarQoL_score_form_full_OUTPUTtest.xlsx**
  Rescored SarQoL dataset generated using
  `20250407_Rscript_SarQoL.r` and `POST_SarQoL_score.xlsx`.

---

## Questionnaire Scoring Guides

These documents contain the official questionnaires and scoring instructions used to compute subscale scores.

### EORTC QLQ-C30

* **EORTC Scoring.pdf** – Scoring manual
* **EORTC_Questionnaire.pdf** – Questionnaire instrument

### FACT-Cog

* **FACT_Cog Scoring.doc** – Scoring guidelines
* **FACT_Cog.doc** – Questionnaire instrument
