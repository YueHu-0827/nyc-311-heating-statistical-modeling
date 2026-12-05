library(tidyverse)
install.packages(c("tidyverse", "survival", "MASS","splines","pROC"))
library(tidyverse)
library(survival)
library(MASS)
library(splines)
library(pROC)
daily_df     <- readRDS("shared_data/daily_counts.rds")
complaints   <- readRDS("shared_data/complaints_sample.rds")
daily_clean <- daily_df %>% filter(!is.na(n_lag7_mean))
train_daily <- daily_clean %>% filter(split == "train")
test_daily  <- daily_clean %>% filter(split == "test")
cat("Mean of daily complaints:", mean(train_daily$n_complaints), "\n")
cat("Variance of daily complaints:", var(train_daily$n_complaints), "\n")
nb_model <- glm.nb(
n_complaints ~ ns(temp_mean, df = 3) + precip + borough + dow +
log1p(n_lag1) + log1p(n_lag7_mean) + log1p(city_n_lag1),
data = train_daily
)
summary(nb_model)
test_daily <- test_daily %>%
mutate(
pred_nb = predict(nb_model, newdata = test_daily, type = "response"),
abs_err = abs(n_complaints - pred_nb)
)
cat("Out-of-Sample MAE (Negative Binomial):", mean(test_daily$abs_err), "\n")
cat("Out-of-Sample RMSE:", sqrt(mean((test_daily$n_complaints - test_daily$pred_nb)^2)), "\n")
train_comp <- complaints %>% filter(split == "train")
test_comp  <- complaints %>% filter(split == "test")
km_fit <- survfit(Surv(time_hours, event) ~ borough, data = train_comp)
print(km_fit)
cox_model <- coxph(
Surv(time_hours, event) ~ temp_mean + precip + borough + dow,
data = train_comp
)
summary(cox_model)
c_index_test <- concordance(cox_model, newdata = test_comp)
cat("Out-of-Sample Concordance (C-index):", c_index_test$concordance, "\n")
train_sla <- train_comp %>% filter(!is.na(closed_3d))
test_sla  <- test_comp  %>% filter(!is.na(closed_3d))
sla_logit <- glm(
closed_3d ~ ns(temp_mean, df = 3) + precip + borough + dow,
data = train_sla,
family = binomial(link = "logit")
)
test_sla$pred_prob <- predict(sla_logit, newdata = test_sla, type = "response")
roc_obj <- roc(test_sla$closed_3d, test_sla$pred_prob)
cat("Out-of-Sample ROC-AUC (3-Day SLA Prediction):", auc(roc_obj), "\n")
# =====================================================================
mae_nb    <- mean(abs(test_daily$n_complaints - test_daily$pred_nb))
mae_naive <- mean(abs(test_daily$n_complaints - test_daily$n_lag1))
rmse_nb    <- sqrt(mean((test_daily$n_complaints - test_daily$pred_nb)^2))
rmse_naive <- sqrt(mean((test_daily$n_complaints - test_daily$n_lag1)^2))
mae_reduction  <- (mae_naive - mae_nb) / mae_naive * 100
rmse_reduction <- (rmse_naive - rmse_nb) / rmse_naive * 100
cat(sprintf("Naive Baseline MAE: %.2f | NB-GLM MAE: %.2f (Error decreases: %.1f%%)\n",
mae_naive, mae_nb, mae_reduction))
cat(sprintf("Naive Baseline RMSE: %.2f | NB-GLM RMSE: %.2f (Error decreases: %.1f%%)\n",
rmse_naive, rmse_nb, rmse_reduction))
# Diagnose
nb_weather_only <- glm.nb(
n_complaints ~ ns(temp_mean, df = 3) + ns(temp_min, df = 2) + precip + borough + dow,
data = train_daily
)
nb_full <- glm.nb(
n_complaints ~ ns(temp_mean, df = 3) + ns(temp_min, df = 2) + precip + borough + dow +
log1p(n_lag1) + log1p(n_lag7_mean) + log1p(city_n_lag1),
data = train_daily
)
pred_weather <- predict(nb_weather_only, newdata = test_daily, type = "response")
pred_full    <- predict(nb_full, newdata = test_daily, type = "response")
mae_weather <- mean(abs(test_daily$n_complaints - pred_weather))
mae_full    <- mean(abs(test_daily$n_complaints - pred_full))
cat(sprintf("Before MAE: %.2f\n", mae_weather))
cat(sprintf("After MAE: %.2f (Decrease: %.1f%%)\n",
mae_full, (mae_weather - mae_full) / mae_weather * 100))
test_daily %>%
mutate(
month = format(created_day, "%Y-%m"),
err_nb = abs(n_complaints - pred_full),
err_naive = abs(n_complaints - n_lag1)
) %>%
group_by(month) %>%
summarise(
mean_actual = mean(n_complaints),
MAE_Model   = mean(err_nb),
MAE_Naive   = mean(err_naive)
) %>%
print()
# Statistical Visualizations
install.packages(c("survminer", "broom"))
# =====================================================================
library(tidyverse)
library(survival)
library(survminer)
library(MASS)
library(splines)
library(pROC)
dir.create("figures", showWarnings = FALSE)
daily_df   <- readRDS("shared_data/daily_counts.rds")
complaints <- readRDS("shared_data/complaints_sample.rds")
daily_clean <- daily_df %>% filter(!is.na(n_lag7_mean))
train_daily <- daily_clean %>% filter(split == "train")
test_daily  <- daily_clean %>% filter(split == "test")
train_comp <- complaints %>% filter(split == "train")
test_comp  <- complaints %>% filter(split == "test")
# ---------------------------------------------------------------------
nb_full <- glm.nb(
n_complaints ~ ns(temp_mean, df = 3) + ns(temp_min, df = 2) + precip + borough + dow +
log1p(n_lag1) + log1p(n_lag7_mean) + log1p(city_n_lag1),
data = train_daily
)
#
temp_grid <- tibble(
temp_mean   = seq(15, 70, by = 0.5),
temp_min    = temp_mean - 6,
precip      = 0,
borough     = factor("BRONX", levels = levels(train_daily$borough)),
dow         = factor("Mon",   levels = levels(train_daily$dow)),
n_lag1      = median(train_daily$n_lag1),
n_lag7_mean = median(train_daily$n_lag7_mean),
city_n_lag1 = median(train_daily$city_n_lag1)
)
preds <- predict(nb_full, newdata = temp_grid, type = "link", se.fit = TRUE)
temp_grid <- temp_grid %>%
mutate(
fit   = exp(preds$fit),
lower = exp(preds$fit - 1.96 * preds$se.fit),
upper = exp(preds$fit + 1.96 * preds$se.fit)
)
p1 <- ggplot(temp_grid, aes(x = temp_mean, y = fit)) +
geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#2b5c8f", alpha = 0.2) +
geom_line(color = "#2b5c8f", linewidth = 1.2) +
geom_vline(xintercept = 40, linetype = "dashed", color = "#d95f02") +
annotate("text", x = 41.5, y = max(temp_grid$fit) * 0.85,
label = "Cold Threshold (~40°F)\nComplaints Surge Non-linearly",
hjust = 0, color = "#d95f02", fontface = "bold", size = 3.8) +
labs(
title = "Non-Linear Impact of Temperature on Heating Complaints",
subtitle = "Negative Binomial GLM with Natural Cubic Splines (df = 3) & 95% CI",
x = "Daily Mean Temperature (°F)",
y = "Expected Daily Complaints (Bronx Baseline)"
) +
theme_minimal(base_size = 12) +
theme(plot.title = element_text(face = "bold"))
ggsave("figures/01_temp_nonlinear_effect.png", p1, width = 8, height = 5, dpi = 300)
# ---------------------------------------------------------------------
km_fit <- survfit(Surv(time_hours, event) ~ borough, data = train_comp)
p2 <- ggsurvplot(
km_fit,
data = train_comp,
xlim = c(0, 168),
break.time.by = 24,
conf.int = TRUE,
pval = TRUE,
pval.coord = c(110, 0.85),
surv.median.line = "hv",
palette = "Dark2",
legend.title = "Borough",
legend.labs = c("Bronx", "Brooklyn", "Manhattan", "Queens", "Staten Island"),
title = "Complaint Resolution Dynamics Across NYC Boroughs",
subtitle = "Kaplan-Meier Survival Curves Accounting for Right-Censored Open Tickets",
xlab = "Hours Since Complaint Creation",
ylab = "Proportion of Tickets Still Open"
)
png("figures/02_km_survival_curves.png", width = 2400, height = 1600, res = 300)
print(p2)
dev.off()
# ---------------------------------------------------------------------
cox_model <- coxph(
Surv(time_hours, event) ~ temp_mean + precip + borough + dow,
data = train_comp
)
cox_df <- broom::tidy(cox_model, exponentiate = TRUE, conf.int = TRUE) %>%
mutate(
term = recode(term,
"temp_mean"            = "Mean Temp (+1°F)",
"precip"               = "Precipitation (+1 in)",
"boroughBROOKLYN"      = "Brooklyn (vs Bronx)",
"boroughMANHATTAN"     = "Manhattan (vs Bronx)",
"boroughQUEENS"        = "Queens (vs Bronx)",
"boroughSTATEN ISLAND" = "Staten Island (vs Bronx)",
"dowTue"               = "Tuesday (vs Mon)",
"dowWed"               = "Wednesday (vs Mon)",
"dowThu"               = "Thursday (vs Mon)",
"dowFri"               = "Friday (vs Mon)",
"dowSat"               = "Saturday (vs Mon)",
"dowSun"               = "Sunday (vs Mon)"
),
direction = if_else(estimate > 1, "Faster Resolution (HR > 1)", "Slower Resolution (HR < 1)")
)
p3 <- ggplot(cox_df, aes(x = estimate, y = reorder(term, estimate), color = direction)) +
geom_vline(xintercept = 1, linetype = "dashed", color = "gray40") +
geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.25, linewidth = 0.9) +
geom_point(size = 3) +
scale_color_manual(values = c("Faster Resolution (HR > 1)" = "#1b9e77",
"Slower Resolution (HR < 1)" = "#d95f02")) +
labs(
title = "Drivers of Complaint Resolution Speed (Cox PH Model)",
subtitle = "Hazard Ratios with 95% Confidence Intervals (Test C-index = 0.608)",
x = "Hazard Ratio (HR > 1 indicates faster ticket closure)",
y = NULL,
color = NULL
) +
theme_minimal(base_size = 12) +
theme(plot.title = element_text(face = "bold"), legend.position = "bottom")
ggsave("figures/03_cox_hazard_ratios.png", p3, width = 8.5, height = 5.5, dpi = 300)
# ---------------------------------------------------------------------
train_sla <- train_comp %>% filter(!is.na(closed_3d))
test_sla  <- test_comp  %>% filter(!is.na(closed_3d))
sla_logit <- glm(
closed_3d ~ ns(temp_mean, df = 3) + precip + borough + dow,
data = train_sla,
family = binomial(link = "logit")
)
test_sla$pred_prob <- predict(sla_logit, newdata = test_sla, type = "response")
roc_obj <- roc(test_sla$closed_3d, test_sla$pred_prob)
p4 <- ggroc(roc_obj, color = "#2b5c8f", linewidth = 1.2) +
geom_abline(slope = 1, intercept = 1, linetype = "dashed", color = "gray50") +
annotate("text", x = 0.35, y = 0.25,
label = sprintf("Out-of-Sample AUC = %.3f", auc(roc_obj)),
size = 5, fontface = "bold", color = "#2b5c8f") +
labs(
title = "Out-of-Sample ROC Curve: 72-Hour SLA Resolution Prediction",
subtitle = "Evaluated on Future Test Window (Feb - May 2026)",
x = "Specificity",
y = "Sensitivity"
) +
theme_minimal(base_size = 12) +
theme(plot.title = element_text(face = "bold"))
ggsave("figures/04_sla_roc_curve.png", p4, width = 7, height = 5.5, dpi = 300)
cat("All 4 figures successfully saved to figures/ folder!\n")
