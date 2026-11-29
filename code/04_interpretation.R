# model interpretation metric computations
######### STEP 1 ##########
# even for reruns that skip VIP and SHAP value computations, run through line 48
# then skip to checkpoint of choice
# PDP computations are quicker, but still time consuming
# to skip all heavy computations entirely, skip right to 05.R
library(tidyverse)
library(here)
library(vip)
library(iml)
library(fastshap)
library(shapviz)
library(arrow)
library(tidymodels)
library(embed)
select <- dplyr::select

df <- read_parquet(here("data", "cleaned", "final_clean.parquet")) |> 
  filter(!is.na(stopped_sex), !is.na(make), !is.na(street))
split <- initial_time_split(df, prop = mean(df$stop_year <= 2021))
train <- training(split)
test  <- testing(split)


rf_main <- read_rds(here("data", "model_output", "rf_final_wf.rds"))
rf_nc <- read_rds(here("data", "model_output", "rf_final_wf_NC.rds"))
lasso_main <- read_rds(here("data", "model_output", "lasso_final_wf.rds"))
lasso_nc <- read_rds(here("data", "model_output", "lasso_final_wf_NC.rds"))

predictors <- c("officer_id", "off_assign", "month", "dow", "hour", "stopped_sex",
                "stopped_race", "stopped_age", "veh_age", "make_model", "street")
pred_cite <- function(object, newdata) predict(object, new_data = newdata, type = "prob")$.pred_citation

# known officers: >= 30 stops in each model's own training years
known_main <- train |> 
  count(officer_id) |> 
  filter(n >= 30, officer_id != "other") |> 
  pull(officer_id)
known_nc <- train |> 
  filter(stop_year <= 2019) |> 
  count(officer_id) |> 
  filter(n >= 30, officer_id != "other") |> 
  pull(officer_id)

test_known_main <- filter(test, officer_id %in% known_main)
test_known_nc <- filter(test, officer_id %in% known_nc)

##### END OF SETUP ######



# VIPs
set.seed(500)
vi_main_all <- vi_permute(rf_main, train = test, target = "outcome", feature_names = predictors,
  metric = "roc_auc", event_level = "first", pred_wrapper = pred_cite)
saveRDS(vi_main_all, here("data", "interpretations", "main_vi_data.rds"))

set.seed(500)
vi_main_known <- vi_permute(rf_main, train = test_known_main, target = "outcome", feature_names = predictors,
  metric = "roc_auc", event_level = "first", pred_wrapper = pred_cite)
saveRDS(vi_main_known, here("data", "interpretations", "known_vi_data.rds"))

set.seed(500)
vi_nc_all <- vi_permute(rf_nc, train = test, target = "outcome", feature_names = predictors,
  metric = "roc_auc", event_level = "first", pred_wrapper = pred_cite)
saveRDS(vi_nc_all, here("data", "interpretations", "main_vi_data_NC.rds"))

set.seed(500)
vi_nc_known <- vi_permute(rf_nc, train = test_known_nc, target = "outcome", feature_names = predictors,
  metric = "roc_auc", event_level = "first", pred_wrapper = pred_cite)
saveRDS(vi_nc_known, here("data", "interpretations", "known_vi_data_NC.rds"))


# SHAP values, this takes an extremely long time, use the saved out RDS files
set.seed(500)
x_train <- train |> select(all_of(predictors))
x_test <- test |> select(all_of(predictors))

shap_all <- fastshap::explain(rf_main, X = x_train, newdata = x_test, pred_wrapper = pred_cite,
  nsim = 50, adjust = TRUE)
saveRDS(shap_all, here("data", "interpretations", "shap_main.rds"))


######## CHECKPOINT: START HERE TO SKIP THE VIPs AND SHAP COMPUTATION ########
# run the setup above (libraries through test_known_nc) first, then read in the saved VIPs and SHAP values
vi_main_all <- readRDS(here("data", "interpretations", "main_vi_data.rds"))
shap_all <- readRDS(here("data", "interpretations", "shap_main.rds"))
x_test <- test |> select(all_of(predictors))

shapviz_all <- shapviz(shap_all, X = x_test)
saveRDS(shapviz_all, here("data", "interpretations", "shapviz_main.rds"))


# lasso ORs
# number = 12 is the step_normalize step of glm_recipe (after the 5 step_relevel steps),
# flip the sign and un-standardize
# first grab the SD of each coef to facilitate un-normalizing
sds_main <- tidy(extract_recipe(lasso_main), number = 12) |> 
  filter(statistic == "sd") |> 
  select(term = terms, sd = value)
sds_nc <- tidy(extract_recipe(lasso_nc), number = 12) |> 
  filter(statistic == "sd") |> 
  select(term = terms, sd = value)

or_main <- tidy(extract_fit_parsnip(lasso_main)) |> 
  filter(term != "(Intercept)") |> 
  left_join(sds_main, by = "term") |> 
  transmute(term, main = exp(-estimate / sd))
or_nc <- tidy(extract_fit_parsnip(lasso_nc)) |> 
  filter(term != "(Intercept)") |> 
  left_join(sds_nc, by = "term") |> 
  transmute(term, no_covid = exp(-estimate / sd))

lasso_table <- full_join(or_main, or_nc, by = "term")
saveRDS(lasso_table, here("data", "interpretations", "lasso_or_table.rds"))


# PDPs
# ran on 2000 randomly selected test stops to save compute time

# subset to predictors that are feasibly interpretable with a PDP
# that means officer, street, and make_model isn't, too many levels
pdp_features <- vi_main_all |> 
  filter(!Variable %in% c("officer_id", "street", "make_model")) |> 
  slice_max(Importance, n = 3) |> 
  pull(Variable)

# even though there are likely a different top 3 for each model
# this makes more sense for consistency

set.seed(500)
pdp_main_all <- Predictor$new(rf_main, predict.function = pred_cite,
  data = slice_sample(test, n = 2000) |> select(all_of(predictors))) |> 
  FeatureEffects$new(features = pdp_features, method = "pdp")
set.seed(500)
pdp_main_known <- Predictor$new(rf_main, predict.function = pred_cite,
  data = slice_sample(test_known_main, n = 2000) |> select(all_of(predictors))) |> 
  FeatureEffects$new(features = pdp_features, method = "pdp")
set.seed(500)
pdp_nc_all <- Predictor$new(rf_nc, predict.function = pred_cite,
  data = slice_sample(test, n = 2000) |> select(all_of(predictors))) |> 
  FeatureEffects$new(features = pdp_features, method = "pdp")
set.seed(500)
pdp_nc_known <- Predictor$new(rf_nc, predict.function = pred_cite,
  data = slice_sample(test_known_nc, n = 2000) |> select(all_of(predictors))) |> 
  FeatureEffects$new(features = pdp_features, method = "pdp")

pdp_results <- list(main_all = pdp_main_all$results, main_known = pdp_main_known$results,
                    nc_all = pdp_nc_all$results, nc_known = pdp_nc_known$results)
saveRDS(pdp_results, here("data", "interpretations", "pdp_results.rds"))
