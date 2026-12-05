# NYC 311 Heating Complaints: Demand Forecasting & Resolution Dynamics

An end-to-end statistical modeling pipeline analyzing **340,000+ NYC HPD Heat/Hot Water complaints** merged with Central Park meteorological records (Oct 2025 – May 2026).

## Key Statistical Highlights & Methodology
* **Leakage-Free Temporal Split**: Trained on Oct 2025 – Jan 2026 and strictly evaluated out-of-sample on Feb – May 2026.
* **Overdispersed Count Modeling (NB-GLM + Natural Splines)**: Addressed severe overdispersion (variance-to-mean ratio = 284x), achieving a dispersion ratio ($\text{Deviance}/df$) of **1.09**. Adding multi-scale autoregressive lags (`lag1`, `lag7_mean`, `city_lag1`) reduced out-of-sample MAE from 105.86 to **78.38 (-26.0%)**.
* **Right-Censored Survival Analysis (Kaplan-Meier & Cox PH)**: Properly incorporated ~11,000 unresolved tickets without selection bias (Test **C-index = 0.608**). Quantified that precipitation slows closure rates by **21.7%** ($\text{HR} = 0.783$) and weekend submissions face a **>30%** slowdown.
* **72-Hour SLA Risk Classification**: Built a logistic regression early-warning model achieving an out-of-sample **ROC-AUC of 0.717**.

---

## Visual Findings

### 1. Non-Linear Temperature Threshold (Negative Binomial GLM)
![Temperature Effect](figures/01_temp_nonlinear_effect.png)

### 2. Borough-Level Resolution Dynamics (Kaplan-Meier Survival Curves)
![KM Curves](figures/02_km_survival_curves.png)

### 3. Drivers of Resolution Speed (Cox Proportional Hazards Forest Plot)
![Cox HR](figures/03_cox_hazard_ratios.png)

### 4. Out-of-Sample 72-Hour SLA Prediction (ROC Curve)
![ROC Curve](figures/04_sla_roc_curve.png)
