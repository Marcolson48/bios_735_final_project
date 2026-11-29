# missingness investiations and basic EDA
library(tidyverse)
library(here)
library(arrow)


# read in
df <- read_parquet(here("data", "cleaned", "final_clean.parquet"))

# first need to investigate missingness patterns across those w more than 1% missingness
# N occupants
# YEAR
df |> summarize(
  rows = n(),
  missings = sum(is.na(n_occupants)),
  rate = missings / rows,
  .by = stop_year) |> kableExtra::kable()

# completely missing in 2024, cant really use this

# supervisor ID
df |> summarize(
  rows = n(),
  missings = sum(is.na(supervisor_id)),
  rate = missings / rows,
  .by = stop_year) |> kableExtra::kable()
# huge missingness bump in 2020 onward, cant use

# vehicle model
df |> summarize(
  rows = n(),
  missings = sum(is.na(model)),
  rate = missings / rows,
  .by = stop_year) |> kableExtra::kable()
# bigger missingness in early training years
# relatively stable from 2013 onward, keep


# general outcome dist and then across time vars
df |> summarize(
  n_citations = sum(outcome == "citation"),
  citation_rate = sum(outcome == "citation") / n(),
  n_warnings = sum(outcome == "warning"),
  warning_rate = sum(outcome == "warning") / n()
) |> kableExtra::kable()

# YEAR
df |> summarize(
  prevalence = n() / nrow(df),
  n_citations = sum(outcome == "citation"),
  citation_rate = sum(outcome == "citation") / n(),
  n_warnings = sum(outcome == "warning"),
  warning_rate = sum(outcome == "warning") / n(),
  .by = stop_year
) |> kableExtra::kable()


# MONTH
df |> summarize(
  prevalence = n() / nrow(df),
  n_citations = sum(outcome == "citation"),
  citation_rate = sum(outcome == "citation") / n(),
  n_warnings = sum(outcome == "warning"),
  warning_rate = sum(outcome == "warning") / n(),
  .by = month
) |> kableExtra::kable()

# DOW
df |> summarize(
  prevalence = n() / nrow(df),
  n_citations = sum(outcome == "citation"),
  citation_rate = sum(outcome == "citation") / n(),
  n_warnings = sum(outcome == "warning"),
  warning_rate = sum(outcome == "warning") / n(),
  .by = dow
) |> kableExtra::kable()

# HOUR
df |> summarize(
  prevalence = n() / nrow(df),
  n_citations = sum(outcome == "citation"),
  citation_rate = sum(outcome == "citation") / n(),
  n_warnings = sum(outcome == "warning"),
  warning_rate = sum(outcome == "warning") / n(),
  .by = hour
) |> arrange(hour) |> kableExtra::kable()

# rates of citations and warnings are very stable across time variables


# outcome by each predictor of interest
# STOP REASON
df |> summarize(
  prevalence = n() / nrow(df),
  n_citations = sum(outcome == "citation"),
  citation_rate = sum(outcome == "citation") / n(),
  n_warnings = sum(outcome == "warning"),
  warning_rate = sum(outcome == "warning") / n(),
  .by = stop_reason
) |> kableExtra::kable()
# more citations for traffic violations, more for "other" and "suspect"

# OFFICER ASSIGNMENT
df |> summarize(
  prevalence = n() / nrow(df),
  n_citations = sum(outcome == "citation"),
  citation_rate = sum(outcome == "citation") / n(),
  n_warnings = sum(outcome == "warning"),
  warning_rate = sum(outcome == "warning") / n(),
  .by = off_assign
) |> kableExtra::kable()
# traffic units cite way more, investigations cite way less, makes sense

# N OCCUPANTS
df |> summarize(
  prevalence = n() / nrow(df),
  n_citations = sum(outcome == "citation"),
  citation_rate = sum(outcome == "citation") / n(),
  n_warnings = sum(outcome == "warning"),
  warning_rate = sum(outcome == "warning") / n(),
  .by = c(stop_year, n_occupants)
) |> arrange(n_occupants, stop_year) |> kableExtra::kable()
# this will be collapsed, maybe to 6+, with NAs imputed


# Table 1
stops <- df |> 
  filter(!is.na(stopped_sex), !is.na(make), !is.na(street))

known_main <- stops |> 
  filter(stop_year <= 2021) |> 
  count(officer_id) |> 
  filter(n >= 30, officer_id != "other") |> 
  pull(officer_id)

t1_df <- bind_rows(
  stops |> mutate(group = "Overall (2009-2024)"),
  stops |> mutate(group = if_else(stop_year <= 2021, "Training (2009-2021)", "Test (2022-2024)")),
  stops |> filter(stop_year > 2021, officer_id %in% known_main) |> mutate(group = "Test: known officers")) |> 
  mutate(group = factor(group, c("Overall (2009-2024)", "Training (2009-2021)", "Test (2022-2024)", "Test: known officers")))

num_rows <- t1_df |> 
  group_by(group) |> 
  summarise(stops = n(),
            officers = n_distinct(officer_id),
            streets = n_distinct(street),
            make_models = n_distinct(make_model),
            citation = mean(outcome == "citation"),
            age_mean = mean(stopped_age, na.rm = TRUE),
            age_sd = sd(stopped_age, na.rm = TRUE),
            veh_age_mean = mean(veh_age, na.rm = TRUE),
            veh_age_sd = sd(veh_age, na.rm = TRUE)) |> 
  pivot_longer(-group, names_to = "variable")

cat_long <- t1_df |> 
  pivot_longer(c(stopped_sex, stopped_race, off_assign), names_to = "variable", values_to = "level")

cat_rows <- cat_long |> 
  count(group, variable, level) |> 
  mutate(value = n / sum(n), .by = c(group, variable)) |> 
  filter(!is.na(level)) |> 
  select(-n)

cite_rates <- cat_long |> 
  filter(group == "Overall (2009-2024)", !is.na(level)) |> 
  summarise(citation_prop = mean(outcome == "citation"), .by = c(variable, level))

bind_rows(num_rows, cat_rows) |> 
  pivot_wider(names_from = group, values_from = value, names_sort = TRUE, values_fill = 0) |> 
  left_join(cite_rates, by = c("variable", "level")) |> 
  mutate(across(where(is.numeric), \(x) round(x, 3))) |> 
  kableExtra::kable()
