# same exact process, just using 2009-2019 training data instead of 2009-2021
# NO CHECKPOINTS ON THIS FILE
# no tuning takes place, just uses the same hyperparamter values on 2009-2019
library(tidyverse)
library(tidymodels)
library(ranger)
library(embed)
library(arrow)
library(here)


df <- read_parquet(here("data", "cleaned", "final_clean.parquet")) |> 
  filter(!is.na(stopped_sex), !is.na(make), !is.na(street))
split <- initial_time_split(df, prop = mean(df$stop_year <= 2021))
train <- training(split)
test  <- testing(split)


metrics_of_interest <- metric_set(roc_auc, pr_auc, brier_class, accuracy, sens, spec)
wfs <- readRDS(here("data", "model_output", "final_wfs.rds"))


train_pre <- filter(train, stop_year <= 2019)
split_pre <- make_splits(train_pre, test)
folds_pre <- sliding_period(train_pre, index = date_time, period = "year", lookback = Inf, skip = 5)

# J thresholds from the new CV folds
set.seed(500)
thresh_pre <- map_dbl(wfs, \(wf)
  fit_resamples(wf, folds_pre, control = control_resamples(save_pred = TRUE)) |> 
    collect_predictions() |> 
    roc_curve(outcome, .pred_citation) |> 
    slice_max(sensitivity + specificity, n = 1, with_ties = FALSE) |> 
    pull(.threshold))

# final fits + test predictions
set.seed(500)
finals_pre <- map(wfs, \(wf) last_fit(wf, split_pre))

known_pre <- train_pre |> 
  count(officer_id) |> 
  filter(n >= 30, officer_id != "other") |> 
  pull(officer_id)

test_long_pre <- map(finals_pre, collect_predictions) |> 
  list_rbind(names_to = "model") |> 
  mutate(known_officer = split_pre$data$officer_id[.row] %in% known_pre,
         class_youden = if_else(.pred_citation >= thresh_pre[model], "citation", "warning"),
         class_05 = if_else(.pred_citation >= 0.5, "citation", "warning")) |> 
  pivot_longer(c(class_youden, class_05), names_to = "threshold", values_to = "pred_class") |> 
  mutate(pred_class = factor(pred_class, levels = levels(outcome)))

test_metrics_pre <- bind_rows(
  all = test_long_pre,
  known = filter(test_long_pre, known_officer),
  .id = "test_set") |> 
  group_by(test_set, threshold, model) |> 
  metrics_of_interest(truth = outcome, .pred_citation, estimate = pred_class) |> 
  select(-.estimator) |> 
  pivot_wider(names_from = .metric, values_from = .estimate)

test_metrics_pre |> 
  filter(threshold == "class_youden") |> 
  select(-threshold) |> 
  arrange(test_set, desc(roc_auc)) |> 
  kableExtra::kable()

saveRDS(test_metrics_pre, here("data", "model_output", "test_metrics_nocovid.rds"))

saveRDS(extract_workflow(finals_pre$RF), here("data", "model_output", "rf_final_wf_NC.rds"))
saveRDS(extract_workflow(finals_pre$Lasso), here("data", "model_output", "lasso_final_wf_NC.rds"))
