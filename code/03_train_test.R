# training and testing
######### STEP 1 ##########
# even for reruns that skip tuning, run through line 70
# then skip to checkpoint of choice
library(tidyverse)
library(tidymodels)
library(ranger)
library(embed)
library(finetune)
library(future)
library(arrow)
library(here)

# read in
df <- read_parquet(here("data", "cleaned", "final_clean.parquet")) |> 
  filter(!is.na(stopped_sex), !is.na(make), !is.na(street))

# split data by time, 2021 - 2024 is test data
split <- initial_time_split(df, prop = mean(df$stop_year <= 2021))
train <- training(split)
test  <- testing(split)

# main RF recipe: impute median for both age vars other officer and make-model, and target encode street
rf_recipe <- recipe(outcome ~ officer_id + off_assign + month + dow + hour +
                      stopped_sex + stopped_race + stopped_age + veh_age + make_model + street,
                    data = train) |> 
  step_impute_median(stopped_age, veh_age) |> 
  step_other(officer_id, threshold = 30) |> 
  step_other(make_model, threshold = 500) |> 
  step_lencode_mixed(street, outcome = vars(outcome))

# add reference level enforcement, dummying, and normalizing to the RF recipe for GLM models
glm_recipe <- rf_recipe |> 
  step_relevel(stopped_race, ref_level = "white") |> 
  step_relevel(stopped_sex, ref_level = "male") |> 
  step_relevel(off_assign, ref_level = "traffic") |> 
  step_relevel(officer_id, ref_level = "other") |> 
  step_relevel(make_model, ref_level = "other") |> 
  step_dummy(all_nominal_predictors()) |> 
  step_zv(all_predictors()) |> # i think the unknown step from the RF recipe made some columns with all zeros
  step_normalize(all_numeric_predictors())


# time-ordered CV folds
# skip a few years to start training off at a more relevant time
folds <- sliding_period(train, index = date_time, period = "year", lookback = Inf, skip = 5)

# tuning structure for RF
rf_spec <- rand_forest(mtry = tune(), trees = 500, min_n = tune()) |> 
  set_engine("ranger", respect.unordered.factors = "order", num.threads = parallel::detectCores() - 1) |> 
  set_mode("classification")

# tuning structure for logistic, ridge, lasso
log_spec <- logistic_reg(penalty = 0) |> set_engine("glmnet")
ridge_spec <- logistic_reg(penalty = tune(), mixture = 0) |> set_engine("glmnet")
lasso_spec <- logistic_reg(penalty = tune(), mixture = 1) |> set_engine("glmnet")

# final WF objects
wf_rf <- workflow() |> add_model(rf_spec) |> add_recipe(rf_recipe)
wf_log <- workflow() |> add_model(log_spec) |> add_recipe(glm_recipe)
wf_ridge <- workflow() |> add_model(ridge_spec) |> add_recipe(glm_recipe)
wf_lasso <- workflow() |> add_model(lasso_spec) |> add_recipe(glm_recipe)

# define what metrics are of interest for each model
metrics_of_interest <- metric_set(roc_auc, pr_auc, brier_class, accuracy, sens, spec)

# initial tuning grids
rf_grid <- grid_regular(mtry(range = c(2L, 10L)), min_n(range = c(5L, 100L)), levels = 5)
glm_grid <- grid_regular(penalty(range = c(-5, 0)), levels = 30)

##### END OF SETUP ######



####### TUNING ########
# save each out immediately
set.seed(500)
# racing tuning makes it faster since this is a large dataset I need that
rf_tuned <- tune_race_anova(wf_rf, resamples = folds, grid = rf_grid, metrics = metrics_of_interest,
  control = control_race(verbose = TRUE, verbose_elim = TRUE, parallel_over = "resamples"))
saveRDS(rf_tuned, here("data", "model_output", "rf_cv.rds"))

# parallel process the glms to make it run faster
plan(multisession, workers = 7)
ridge_tuned <- tune_grid(wf_ridge, resamples = folds, grid = glm_grid, metrics = metrics_of_interest,
  control = control_grid(verbose = TRUE))
saveRDS(ridge_tuned, here("data", "model_output", "ridge_cv.rds"))

lasso_tuned <- tune_grid(wf_lasso, resamples = folds, grid = glm_grid, metrics = metrics_of_interest,
  control = control_grid(verbose = TRUE))
saveRDS(lasso_tuned, here("data", "model_output", "lasso_cv.rds"))

log_cv <- fit_resamples(wf_log, resamples = folds, metrics = metrics_of_interest)
saveRDS(log_cv, here("data", "model_output", "log_cv.rds"))

plan(sequential)

# since the best RF was at the top of the min N grid, should tune again but increase min_n's range
rf_grid2 <- expand_grid(mtry = c(2L, 4L), min_n = c(150L, 200L, 300L, 500L))

set.seed(500)
plan(sequential)
rf_tuned2 <- tune_race_anova(wf_rf, resamples = folds, grid = rf_grid2, metrics = metrics_of_interest,
  control = control_race(verbose = TRUE, verbose_elim = TRUE, parallel_over = "resamples"))
saveRDS(rf_tuned2, here("data", "model_output", "rf_cv2.rds"))


######## CHECKPOINT 1: START HERE TO SKIP TUNING ########
# run the setup above (libraries through the tuning grids) first, then read in the saved tuning results
rf_tuned <- read_rds(here("data", "model_output", "rf_cv.rds"))
rf_tuned2 <- read_rds(here("data", "model_output", "rf_cv2.rds"))
ridge_tuned <- read_rds(here("data", "model_output", "ridge_cv.rds"))
lasso_tuned <- read_rds(here("data", "model_output", "lasso_cv.rds"))
log_cv <- read_rds(here("data", "model_output", "log_cv.rds"))

# best models
show_best(rf_tuned, metric = "roc_auc", n = 5)
show_best(ridge_tuned, metric = "roc_auc", n = 5)
show_best(lasso_tuned, metric = "roc_auc", n = 5)
collect_metrics(log_cv)


bind_rows(
  collect_metrics(rf_tuned)  |> mutate(run = "original"),
  collect_metrics(rf_tuned2) |> mutate(run = "extended")) |> 
  filter(.metric == "roc_auc", n == 7) |> 
  arrange(desc(mean))
# models are slightly better with the expanded tuning grid

# all metrics for selected models
cv_row <- function(model, picked) {
  collect_metrics(model) |> 
    semi_join(picked, by = ".config") |> 
    select(-.estimator, -n, -std_err, -.config) |> 
    pivot_wider(names_from = .metric, values_from = mean)}

cv_row(rf_tuned, show_best(rf_tuned,  metric = "roc_auc", n = 3))
cv_row(rf_tuned2, show_best(rf_tuned2, metric = "roc_auc", n = 3))
cv_row(ridge_tuned, select_best(ridge_tuned, metric = "roc_auc"))
cv_row(ridge_tuned, select_by_one_std_err(ridge_tuned, desc(penalty), metric = "roc_auc"))
cv_row(lasso_tuned, select_best(lasso_tuned, metric = "roc_auc"))
cv_row(lasso_tuned, select_by_one_std_err(lasso_tuned, desc(penalty), metric = "roc_auc"))
collect_metrics(log_cv)


####### OUT-OF-FOLD AND FINAL FITS ########
# sens/spec arent great, need to tune that for each best model
rf_best <- finalize_workflow(wf_rf, select_best(rf_tuned2, metric = "roc_auc"))
lasso_best <- finalize_workflow(wf_lasso, select_by_one_std_err(lasso_tuned, desc(penalty), metric = "roc_auc"))
ridge_best <- finalize_workflow(wf_ridge, select_by_one_std_err(ridge_tuned, desc(penalty), metric = "roc_auc"))

set.seed(500)
rf_oof <- fit_resamples(rf_best, resamples = folds, metrics = metrics_of_interest,
  control = control_resamples(save_pred = TRUE, parallel_over = "resamples"))

plan(multisession, workers = 7)

log_oof <- fit_resamples(wf_log, resamples = folds, metrics = metrics_of_interest,
  control = control_resamples(save_pred = TRUE, parallel_over = "resamples"))

lasso_oof <- fit_resamples(lasso_best, resamples = folds, metrics = metrics_of_interest,
  control = control_resamples(save_pred = TRUE, parallel_over = "resamples"))

ridge_oof <- fit_resamples(ridge_best, resamples = folds, metrics = metrics_of_interest,
  control = control_resamples(save_pred = TRUE, parallel_over = "resamples"))

plan(sequential)

# save Youden's J for each model
rf_thr_youden <- collect_predictions(rf_oof) |> 
  roc_curve(truth = outcome, .pred_citation) |> 
  mutate(J = sensitivity + specificity - 1) |> 
  slice_max(J, n = 1, with_ties = FALSE) |> 
  pull(.threshold)

log_thr_youden <- collect_predictions(log_oof) |> 
  roc_curve(truth = outcome, .pred_citation) |> 
  mutate(J = sensitivity + specificity - 1) |> 
  slice_max(J, n = 1, with_ties = FALSE) |> 
  pull(.threshold)

lasso_thr_youden <- collect_predictions(lasso_oof) |> 
  roc_curve(truth = outcome, .pred_citation) |> 
  mutate(J = sensitivity + specificity - 1) |> 
  slice_max(J, n = 1, with_ties = FALSE) |> 
  pull(.threshold)

ridge_thr_youden <- collect_predictions(ridge_oof) |> 
  roc_curve(truth = outcome, .pred_citation) |> 
  mutate(J = sensitivity + specificity - 1) |> 
  slice_max(J, n = 1, with_ties = FALSE) |> 
  pull(.threshold)


# final training and test set runs
wfs <- list(RF = rf_best, Ridge = ridge_best, Lasso = lasso_best, Logistic = wf_log)
saveRDS(wfs, here("data", "model_output", "final_wfs.rds"))
thresh <- c(RF = rf_thr_youden, Ridge = ridge_thr_youden, Lasso = lasso_thr_youden, Logistic = log_thr_youden)

plan(sequential)
set.seed(500)
# this runs all the final fits, takes a long time
finals <- map(wfs, \(wf) last_fit(wf, split, metrics = metrics_of_interest))

# officers with >= 30 training stops are known, others in test are new
known_officers <- train |> 
  count(officer_id) |> 
  filter(n >= 30, officer_id != "other") |> 
  pull(officer_id)

# test w youden's J and default thresholds
test_preds <- map(finals, collect_predictions) |> 
  list_rbind(names_to = "model") |> 
  mutate(officer_id = df$officer_id[.row],
         stop_year = df$stop_year[.row],
         known_officer = officer_id %in% known_officers,
         class_youden = factor(if_else(.pred_citation >= thresh[model], "citation", "warning"), levels = levels(outcome)),
         class_05 = factor(if_else(.pred_citation >= 0.5, "citation", "warning"), levels = levels(outcome)))

# save out test predictions, workflows, and J values for all models
saveRDS(test_preds, here("data", "model_output", "test_preds.rds"))
saveRDS(extract_workflow(finals$RF), here("data", "model_output", "rf_final_wf.rds"))
saveRDS(extract_workflow(finals$Lasso), here("data", "model_output", "lasso_final_wf.rds"))

saveRDS(thresh, here("data", "model_output", "thresholds.rds"))


######## CHECKPOINT 2: START HERE TO SKIP THE OUT-OF-FOLD AND FINAL FITS ########
# run the setup above (libraries through the tuning grids) first, then read in the saved test predictions
test_preds <- read_rds(here("data", "model_output", "test_preds.rds"))


# metrics for full test set only known officers, only new officers across J and 0.5 for each model
test_long <- test_preds |> 
  pivot_longer(c(class_youden, class_05), names_to = "threshold", values_to = "pred_class")

test_metrics <- bind_rows(
  all = test_long,
  known = filter(test_long, known_officer),
  .id = "test_set") |> 
  group_by(test_set, threshold, model) |> 
  metrics_of_interest(truth = outcome, .pred_citation, estimate = pred_class) |> 
  select(-.estimator) |> 
  pivot_wider(names_from = .metric, values_from = .estimate)

test_metrics |> 
  filter(threshold == "class_youden") |> 
  select(-threshold) |> 
  arrange(test_set, desc(roc_auc)) |> 
  kableExtra::kable()
saveRDS(test_metrics, here("data", "model_output", "test_metrics.rds"))