# Student Performance & Risk Analysis in R

Team analytical project developed for the **STAT243: Data Analysis and Visualization in R** course at **Kyiv School of Economics (KSE)** (Autumn 2026).

The project examines socioeconomic, behavioral, and institutional factors affecting final student grades (`G3`) across two Portuguese secondary schools (`n = 649` raw records; `n = 633` after cleaning hidden dropouts and data anomalies) to identify key performance drivers and predict at-risk students.

## Tech Stack
* **Language:** R
* **Libraries:** `tidyverse` (`dplyr`, `ggplot2`, `tidyr`), `Metrics`
* **Methods:** Data cleaning, outlier detection (IQR, 3-sigma), exploratory data analysis, stepwise multiple linear regression (`lm`), RMSE evaluation, and risk-factor scoring.

## My Contribution (Andrii Maksymov)
I was responsible for **regression modeling, scenario prediction, and risk scoring (Slides 9–10)**:
* Built stepwise multiple linear regression models (`lm1` → `lm3`) to quantify the net effect of higher-education ambition, study time, mother's education, alcohol consumption, absences, past failures, and school type on final grades (`G3`).
* Evaluated model accuracy via `RMSE`, comparing raw vs. cleaned datasets to quantify the impact of hidden dropouts.
* Built contrasting student profile predictions and designed a **Cumulative Risk Radar** aggregating 4 key risk flags (`failures >= 1`, no higher education plans, workday alcohol `>= 3`, absences `> 6`), demonstrating how failure rates rise from **5.3%** (0 flags) to **52.4%** (3 flags).
* Created publication-ready `ggplot2` visualizations of regression coefficients and cumulative risk tiers.

## Team & Responsibilities
* **Dmytro Polivko** *(Slides 2–4)* — Data cleaning, hidden dropout analysis, absences distribution (`log10` transformation), age outlier checks (IQR vs. 3-sigma), and school social profiling.
* **Tymofii Parfeniuk** *(Slides 5–8)* — Exploratory visualizations: study time vs. mother's education heatmap, workday alcohol impact by gender, extra support class dynamics, and multivariable facet regression plot.
* **Andrii Maksymov** *(Slides 9–10)* — Multiple linear regression (`lm1–lm3`), RMSE comparison, profile predictions, and Cumulative Risk Radar scoring.
* **Volodymyr Lisnichenko** *(Slides 10–11)* — Grade trajectory model (`G1 + G2`), Fitted vs. Actual anomaly detection, and 3-sigma residual diagnostics.

## Repository Contents
* `analysis.R` — complete reproducible R script covering data cleaning, EDA, modeling, and plotting.
* `presentation.pdf` — final team presentation deck with visualizations, key findings, and recommendations.
* `student-por.csv` — source dataset.

## How to Run
1. Clone or download the repository.
2. Open `analysis.R` in RStudio with the repository root set as your working directory.
3. Install required packages (`install.packages(c("tidyverse", "Metrics"))`) and run the script.
