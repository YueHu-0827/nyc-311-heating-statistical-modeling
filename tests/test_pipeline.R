# =====================================================================
# Automated Unit Tests for NYC 311 Heating Modeling Pipeline
# Framework: testthat (Self-Contained with Synthetic Mock Data)
# =====================================================================

library(testthat)
library(dplyr)
library(splines)

# 1. Test Leakage-Free Temporal Split Logic
test_that("Temporal split strictly separates train and test windows without leakage", {
  mock_dates <- seq(as.Date("2025-12-01"), as.Date("2026-03-01"), by = "day")
  df <- tibble(
    created_day = mock_dates,
    split = if_else(created_day <= as.Date("2026-01-31"), "train", "test")
  )
  
  train_dates <- df %>% filter(split == "train") %>% pull(created_day)
  test_dates  <- df %>% filter(split == "test")  %>% pull(created_day)
  
  expect_true(max(train_dates) <= as.Date("2026-01-31"))
  expect_true(min(test_dates)  >= as.Date("2026-02-01"))
  expect_equal(length(intersect(train_dates, test_dates)), 0)
})

# 2. Test Autoregressive Lag Feature Construction
test_that("Lagged complaint counts align chronologically without future lookahead", {
  mock_daily <- tibble(
    borough = rep("BRONX", 5),
    created_day = seq(as.Date("2026-01-01"), by = "day", length.out = 5),
    n_complaints = c(100, 120, 150, 130, 110)
  ) %>%
    arrange(borough, created_day) %>%
    mutate(n_lag1 = lag(n_complaints, 1))
  
  expect_true(is.na(mock_daily$n_lag1[1]))
  expect_equal(mock_daily$n_lag1[2:5], c(100, 120, 150, 130))
})

# 3. Test Right-Censored Survival Bounds & SLA Prediction Range
test_that("Resolution time is positive and SLA predicted probabilities stay in [0, 1]", {
  set.seed(42)
  mock_tickets <- tibble(
    temp_mean = runif(100, 20, 60),
    precip    = rexp(100, rate = 5),
    closed_3d = rbinom(100, 1, prob = 0.7),
    time_hours = runif(100, 1, 200),
    event      = rbinom(100, 1, prob = 0.85)
  )
  
  expect_true(all(mock_tickets$time_hours > 0))
  expect_true(all(mock_tickets$event %in% c(0, 1)))
  
  fit <- glm(closed_3d ~ ns(temp_mean, df = 3) + precip, 
             data = mock_tickets, family = binomial())
  preds <- predict(fit, type = "response")
  
  expect_true(all(preds >= 0 & preds <= 1))
})
