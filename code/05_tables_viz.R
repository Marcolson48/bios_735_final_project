library(tidyverse)
library(here)
library(shapviz)
library(tidymodels)
select <- dplyr::select

# formatted names for plots
var_labels <- c(officer_id = "Officer", street = "Street", stopped_age = "Driver age",
                make_model = "Vehicle make/model", veh_age = "Vehicle age", hour = "Hour of day",
                off_assign = "Officer assignment", stopped_sex = "Driver sex",
                stopped_race = "Driver race", month = "Month", dow = "Day of week")

# main model listed first so it gets the solid line / first shape
train_levels <- c("2009-2021", "2009-2019")


# metrics at both thresholds
# roc-auc, pr-auc, sens/spec, brier score
model_metrics <- bind_rows(
  readRDS(here("data", "model_output", "test_metrics.rds")) |> 
    mutate(train = "2009-2021"),
  readRDS(here("data", "model_output", "test_metrics_nocovid.rds")) |> 
    mutate(train = "2009-2019"))

# table 1: main model metrics, all test stops and known officers
model_metrics |> 
  filter(train == "2009-2021") |> 
  select(test_set, threshold, model, roc_auc, pr_auc, brier_class, sens, spec) |> 
  pivot_wider(names_from = threshold, values_from = c(sens, spec)) |> 
  select(test_set, model, roc_auc, pr_auc, brier_class,
         sens_class_05, spec_class_05, sens_class_youden, spec_class_youden) |> 
  mutate(across(where(is.numeric), \(x) round(x, 2)),
         test_set = str_to_title(test_set)) |> 
  arrange(test_set, desc(roc_auc)) |> 
  kableExtra::kable(col.names = c("Test Data", "Model", "ROC AUC", "PR AUC", "Brier",
                                  "Sens (0.5)", "Spec (0.5)", "Sens (Youden)", "Spec (Youden)"))

# same table for the no covid models
model_metrics |> 
  filter(train == "2009-2019") |> 
  select(test_set, threshold, model, roc_auc, pr_auc, brier_class, sens, spec) |> 
  pivot_wider(names_from = threshold, values_from = c(sens, spec)) |> 
  select(test_set, model, roc_auc, pr_auc, brier_class,
         sens_class_05, spec_class_05, sens_class_youden, spec_class_youden) |> 
  mutate(across(where(is.numeric), \(x) round(x, 2)),
         test_set = str_to_title(test_set)) |> 
  arrange(test_set, desc(roc_auc)) |> 
  kableExtra::kable(col.names = c("Test Data", "Model", "ROC AUC", "PR AUC", "Brier",
                                  "Sens (0.5)", "Spec (0.5)", "Sens (Youden)", "Spec (Youden)"))


# lasso ORs
lasso_ors <- readRDS(here("data", "interpretations", "lasso_or_table.rds"))

# everything except the officer and make_model dummies, those have an insane N levels

# ORs for the main lasso model
lasso_ors |> 
  filter(!str_starts(term, "officer_id_|make_model_")) |> 
  select(term, main) |> 
  mutate(across(where(is.numeric), \(x) round(x, 2))) |> 
  arrange(desc(main)) |> 
  kableExtra::kable()

# ORs for the no covid-trained lasso model
lasso_ors |> 
  filter(!str_starts(term, "officer_id_|make_model_")) |> 
  select(term, no_covid) |> 
  mutate(across(where(is.numeric), \(x) round(x, 2))) |> 
  arrange(desc(no_covid)) |> 
  kableExtra::kable()

# descriptives of variation in officer coefs
officer_or <- lasso_ors |> 
  filter(str_starts(term, "officer_id_"))

officer_or |> 
  summarise(n_main = sum(!is.na(main)),
            nonzero_main = sum(main != 1, na.rm = TRUE),
            min = min(main, na.rm = TRUE),
            p25 = quantile(main, 0.25, na.rm = TRUE),
            p75 = quantile(main, 0.75, na.rm = TRUE),
            max = max(main, na.rm = TRUE),
            n_nc = sum(!is.na(no_covid)),
            nonzero_nc = sum(no_covid != 1, na.rm = TRUE),
            min_nc = min(no_covid, na.rm = TRUE),
            p25_nc = quantile(no_covid, 0.25, na.rm = TRUE),
            p75_nc = quantile(no_covid, 0.75, na.rm = TRUE),
            max_nc = max(no_covid, na.rm = TRUE))


# test-set predictions (used by the ROC and PR curves at the end)
preds <- readRDS(here("data", "model_output", "test_preds.rds")) |> 
  mutate(test_set = if_else(known_officer, "Known officers", "New officers"))


# calibration by decile for the lasso and RF, whole test set and known officers
test_preds <- readRDS(here("data", "model_output", "test_preds.rds"))
thresholds <- readRDS(here("data", "model_output", "thresholds.rds"))
youden <- tibble(model = names(thresholds), thr = thresholds) |> 
  filter(model %in% c("Lasso", "RF"))

calib <- bind_rows(`All test stops` = test_preds,
                   `Known officers` = filter(test_preds, known_officer),
                   .id = "test_set") |> 
  filter(model %in% c("Lasso", "RF")) |> 
  group_by(model, test_set) |> 
  mutate(bin = ntile(.pred_citation, 10)) |> 
  group_by(model, test_set, bin) |> 
  summarise(pred = mean(.pred_citation),
            obs = mean(outcome == "citation"),
            .groups = "drop")

fig1 <- ggplot(calib, aes(x = pred, y = obs, color = test_set)) +
  geom_abline(linetype = "dashed", color = "grey60") +
  geom_vline(data = youden, aes(xintercept = thr), linetype = "dotted") +
  geom_line() +
  geom_point() +
  facet_wrap(~model) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  scale_color_manual(values = c("All test stops" = "#1b6ca8", "Known officers" = "#9ecae1")) +
  labs(x = "Mean predicted P(citation), by decile", y = "Observed citation rate", color = NULL) +
  theme_bw() +
  theme(legend.position = "bottom")
fig1
ggsave(here("figures", "fig1_calibration.png"), fig1)


# VIPs for each model operationalization
vi_all <- bind_rows(
  readRDS(here("data", "interpretations", "main_vi_data.rds")) |> 
    mutate(train = "2009-2021", test_set = "All test stops"),
  readRDS(here("data", "interpretations", "known_vi_data.rds")) |> 
    mutate(train = "2009-2021", test_set = "Known officers"),
  readRDS(here("data", "interpretations", "main_vi_data_NC.rds")) |> 
    mutate(train = "2009-2019", test_set = "All test stops"),
  readRDS(here("data", "interpretations", "known_vi_data_NC.rds")) |> 
    mutate(train = "2009-2019", test_set = "Known officers")) |> 
  mutate(Variable = fct_reorder(var_labels[Variable], Importance),
         train = factor(train, train_levels))

vi_all_main <- vi_all |> 
  filter(train == "2009-2021")

fig2 <- ggplot(vi_all_main, aes(x = Importance, y = Variable, fill = test_set)) +
  geom_col(position = position_dodge(width = 0.8, reverse = TRUE), width = 0.75) +
  geom_vline(xintercept = 0, color = "grey40") +
  scale_x_continuous(breaks = c(0, 0.05, 0.10)) +
  scale_fill_manual(values = c("All test stops" = "#1b6ca8", "Known officers" = "#9ecae1")) +
  labs(x = "Drop in test ROC-AUC when permuted", y = NULL, fill = NULL) +
  theme_bw() +
  theme(legend.position = "bottom")

fig2
ggsave(here("figures", "fig2_vip.png"), fig2)


# beeswarm plots
shap_all <- readRDS(here("data", "interpretations", "shapviz_main.rds"))

# categorical rows are colored by level in alphabetical order:
# race: purple = Black, red = other, yellow = white; sex: purple = female, yellow = male
ordered_vars <- c("stopped_age", "veh_age", "hour", "month", "dow",
                  "stopped_race", "stopped_sex")

set.seed(500)
fig3a <- sv_importance(shap_all[, ordered_vars], kind = "beeswarm") +
  scale_y_discrete(labels = var_labels) +
  theme_bw()
fig3a
ggsave(here("figures", "fig3a_shap_ordered.png"), fig3a)

# for make model and officer, top 3, middle 3, and bottom 3 shap plots bc the levels are so high
mm_shap <- tibble(level = get_feature_values(shap_all)$make_model,
                  shap = get_shap_values(shap_all)[, "make_model"])

mm_groups <- mm_shap |> 
  filter(level != "OTHER") |> 
  group_by(level) |> 
  summarise(n = n(), mean_shap = mean(shap)) |> 
  filter(n >= 100) |> 
  arrange(desc(mean_shap)) |> 
  mutate(rank = row_number(),
         group = case_when(rank <= 3 ~ "Top 3",
                           abs(rank - round(n() / 2)) <= 1 ~ "Middle 3",
                           rank > n() - 3 ~ "Bottom 3")) |> 
  filter(!is.na(group))

mm_plot_df <- mm_shap |> 
  inner_join(mm_groups, by = "level") |> 
  mutate(label = paste0(str_replace(level, "_", " "), " (n = ", n, ")"),
         label = fct_reorder(label, shap),
         group = factor(group, c("Top 3", "Middle 3", "Bottom 3")))

fig3c <- ggplot(mm_plot_df, aes(x = shap, y = label)) +
  geom_vline(xintercept = 0, color = "grey50") +
  geom_boxplot(outlier.size = 0.4, outlier.alpha = 0.3, fill = "grey85") +
  facet_grid(group ~ ., scales = "free_y") +
  labs(x = "SHAP value for vehicle make/model (change in predicted P(citation) vs. average stop)", y = NULL) +
  theme_bw() +
  theme(strip.text.y = element_text(angle = 0))
fig3c
ggsave(here("figures", "fig3c_shap_make_model.png"), fig3c)


# now for officers
off_shap <- tibble(level = get_feature_values(shap_all)$officer_id,
                   shap = get_shap_values(shap_all)[, "officer_id"])

off_groups <- off_shap |> 
  group_by(level) |> 
  summarise(n = n(), mean_shap = mean(shap)) |> 
  filter(n >= 30) |> 
  arrange(desc(mean_shap)) |> 
  mutate(rank = row_number(),
         group = case_when(rank <= 3 ~ "Top 3",
                           abs(rank - round(n() / 2)) <= 1 ~ "Middle 3",
                           rank > n() - 3 ~ "Bottom 3")) |> 
  filter(!is.na(group))

off_plot_df <- off_shap |> 
  inner_join(off_groups, by = "level") |> 
  mutate(label = paste0(str_replace(level, "_", " "), " (n = ", n, ")"),
         label = fct_reorder(label, shap),
         group = factor(group, c("Top 3", "Middle 3", "Bottom 3")))

fig3d <- ggplot(off_plot_df, aes(x = shap, y = label)) +
  geom_vline(xintercept = 0, color = "grey50") +
  geom_boxplot(outlier.size = 0.4, outlier.alpha = 0.3, fill = "grey85") +
  facet_grid(group ~ ., scales = "free_y") +
  labs(x = "SHAP value for officer (change in predicted P(citation) vs. average stop)", y = NULL) +
  theme_bw() +
  theme(strip.text.y = element_text(angle = 0),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank())
fig3d
ggsave(here("figures", "fig3d_shap_officer.png"), fig3d)


# now for streets
street_shap <- tibble(level = get_feature_values(shap_all)$street,
                      shap = get_shap_values(shap_all)[, "street"])

street_groups <- street_shap |> 
  group_by(level) |> 
  summarise(n = n(), mean_shap = mean(shap)) |> 
  filter(n >= 100) |> 
  arrange(desc(mean_shap)) |> 
  mutate(rank = row_number(),
         group = case_when(rank <= 3 ~ "Top 3",
                           abs(rank - round(n() / 2)) <= 1 ~ "Middle 3",
                           rank > n() - 3 ~ "Bottom 3")) |> 
  filter(!is.na(group))

street_plot_df <- street_shap |> 
  inner_join(street_groups, by = "level") |> 
  mutate(label = paste0(str_replace(level, "_", " "), " (n = ", n, ")"),
         label = fct_reorder(label, shap),
         group = factor(group, c("Top 3", "Middle 3", "Bottom 3")))

fig3e <- ggplot(street_plot_df, aes(x = shap, y = label)) +
  geom_vline(xintercept = 0, color = "grey50") +
  geom_boxplot(outlier.size = 0.4, outlier.alpha = 0.3, fill = "grey85") +
  facet_grid(group ~ ., scales = "free_y") +
  labs(x = "SHAP value for street (change in predicted P(citation) vs. average stop)", y = NULL) +
  theme_bw() +
  theme(strip.text.y = element_text(angle = 0))
fig3e
ggsave(here("figures", "fig3e_shap_street.png"), fig3e)


# ---- Fig 4: PDPs, four conditions overlaid ----
# pdp_results.rds is a list of 4 sets (main_all, main_known, nc_all, nc_known),
# each a list of 3 data frames (one per feature)
pdp_df <- readRDS(here("data", "interpretations", "pdp_results.rds")) |> 
  list_flatten(name_spec = "{outer}") |> 
  purrr::map(\(d) mutate(d, .borders = as.numeric(as.character(.borders)))) |>   # hour is a factor
  list_rbind(names_to = "set") |> 
  separate(set, into = c("train", "test_set"), sep = "_") |> 
  mutate(train = factor(if_else(train == "main", "2009-2021", "2009-2019"), train_levels),
         test_set = if_else(test_set == "all", "All test stops", "Known officers"),
         .feature = var_labels[.feature])

fig4 <- ggplot(pdp_df, aes(x = .borders, y = .value, color = test_set, linetype = train)) +
  geom_line() +
  facet_wrap(~.feature, scales = "free_x") +
  labs(x = NULL, y = "Average predicted P(citation)",
       color = NULL, linetype = "Training years") +
  theme_bw() +
  theme(legend.position = "bottom")
fig4
ggsave(here("figures", "fig4_pdp.png"), fig4)


# ---- table 2: lasso OR summary (main model, 2009-2021 training) ----
# single-coefficient terms (ages per 10 years, street per unit of encoded log-odds)
single <- lasso_ors |> 
  filter(str_starts(term, "stopped_|veh_age|off_assign_") | term == "street") |> 
  transmute(predictor = case_when(term == "street" ~ "Street",
                                  term == "stopped_age" ~ "Driver age (per 10 yr)",
                                  term == "veh_age" ~ "Vehicle age (per 10 yr)",
                                  term == "stopped_sex_female" ~ "Female (vs male)",
                                  term == "stopped_race_black" ~ "Black (vs white)",
                                  term == "stopped_race_other" ~ "Other race (vs white)",
                                  TRUE ~ paste(str_to_title(str_replace(str_remove(term, "off_assign_"), "^d", "District ")), "(vs traffic unit)")),
            or = if_else(term %in% c("stopped_age", "veh_age"), main^10, main)) |> 
  filter(or != 1)

# many-level and timing predictors: median and range across the levels the lasso kept
multi <- bind_rows(
  lasso_ors |> filter(str_starts(term, "officer_id_")) |> transmute(predictor = "Officer (vs other)", or = main),
  lasso_ors |> filter(str_starts(term, "make_model_")) |> transmute(predictor = "Vehicle make/model (vs other)", or = main),
  lasso_ors |> filter(str_starts(term, "hour_")) |> transmute(predictor = "Hour of day (vs hour 0)", or = main),
  lasso_ors |> filter(str_starts(term, "month_")) |> transmute(predictor = "Month (vs January)", or = main),
  lasso_ors |> filter(str_starts(term, "dow_")) |> transmute(predictor = "Day of week (vs Sunday)", or = main)) |> 
  filter(or != 1) |> 
  summarise(levels = n(),
            range = paste0(sprintf("%.2f", min(or)), " - ", sprintf("%.2f", max(or))),
            or = median(or),
            .by = predictor)

options(knitr.kable.NA = "")
bind_rows(single, multi) |> 
  mutate(or = round(or, 2)) |> 
  select(predictor, or, range, levels) |> 
  kableExtra::kable(col.names = c("Predictor", "OR", "Range", "N. Kept Levels"))

# ---- Appendix: ROC curves by test set ----
roc_df <- bind_rows(preds |> mutate(test_set = "All test stops"), preds) |> 
  filter(test_set != "New officers") |> 
  group_by(test_set, model) |> 
  roc_curve(outcome, .pred_citation)

fig_roc <- ggplot(roc_df, aes(x = 1 - specificity, y = sensitivity, color = model)) +
  geom_abline(linetype = "dashed", color = "grey60") +
  geom_path() +
  facet_wrap(~test_set) +
  coord_equal() +
  labs(color = NULL) +
  theme_bw() +
  theme(legend.position = "bottom")
fig_roc
ggsave(here("figures", "fig5_roc.png"), fig_roc)


# PR-AUC curves
preds_3 <- bind_rows(preds |> mutate(test_set = "All test stops"), preds)

pr_df <- preds_3 |> 
  filter(test_set != "New officers") |> 
  group_by(test_set, model) |> 
  pr_curve(outcome, .pred_citation)

# no-skill line = share of stops that are citations in each test set
pr_baseline <- preds_3 |> 
  filter(model == "RF") |> 
  group_by(test_set) |> 
  summarise(prev = mean(outcome == "citation")) |> 
  filter(test_set != "New officers")


fig_pr <- ggplot(pr_df, aes(x = recall, y = precision, color = model)) +
  geom_hline(data = pr_baseline, aes(yintercept = prev), linetype = "dashed", color = "grey60") +
  geom_path() +
  facet_wrap(~test_set) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0.5, 1)) +
  labs(x = "Recall (sensitivity)", y = "Precision (PPV)", color = NULL) +
  theme_bw() +
  theme(legend.position = "bottom")
fig_pr
ggsave(here("figures", "fig6_pr.png"), fig_pr)
