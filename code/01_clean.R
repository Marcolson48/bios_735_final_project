# initial clean
library(tidyverse)
library(here)
library(arrow)
library(readxl)

############################ initial read in and save out to parquet ############################
# cpd <- read_excel(here("data", "campaign_zero_contact_cards.xlsx"))
# write_parquet(cpd, here("data", "cleaned", "cz_contact_cards_raw.parquet"))
#################################################################################################


# read in the parquet version of the exact xlsx for ease of loading
df <- read_parquet(here("data", "cleaned", "cz_contact_cards_raw.parquet")) |> 
  janitor::clean_names()

# make all NULL and N/A character entries actual NAs
df <- df |> 
  mutate(across(where(is.character), \(x) if_else(x == "NULL" | x == "N/A", NA, x)))


#### FILTER ####
# subset data down to the sample of interest
df <- df |> # 665407
  filter(state == "OH" | is.na(state)) |> # 665399
  filter(reporttypecid %in% c("CONTACT CARD", "CC - CONTACT CARD", "SCONTACT CARD")) |>  # 606233
  filter(contacttypecid %in% c("MOTOR VEHICLE", "1 - MOTOR VEHICLE") | is.na(contacttypecid)) |> # 563035
  filter(!(legalbasisforsearchcid %in% c("7 - INCIDENT TO ARREST", "INCIDENT TO ARREST"))) |>  # 491396
  filter(legalbasisforsearchcid %in% c("NO SEARCH", "N", "NON", "NO", "NONE") | is.na(legalbasisforsearchcid)) |>  # 397760
  # the search filter includes NAs because they dominate, if search is NA, it is assumed to be no
  filter(contrabandcid %in% c("NONE", "1 - NONE") | is.na(contrabandcid)) |>  # 395292
  filter(actiontakencid %in% c("CITATION TRAFFIC", "WARNING")) |>  # 285930
  filter(seqno1 == "0") |> # 270587 
  filter(fieldsubjectcid %in% c("DRIVER", "200 - DRIVER")) |> # 267284
  filter(forceusedyesnocid %in% c("NO", "NO1") | is.na(forceusedyesnocid)) |> # 266938
  select(instanceid, actiontakencid, stopreasoncid, interviewdate, record_dt, location,
    personnel, personnelid, officerassignment,
    supervisor, supervisorid, supervisorassignment, 
    vehicleyear, vehiclemake, vehiclemodel, numberofoccupants,
    sex, race, age, friskduration)


#### CLEAN ####
# stop reason
df |> count(stopreasoncid, sort = T)
# this shows that traffic/equipment violations are dominant
# ~10k NAs give just as much info as "other", so make NAs other
df <- df |> 
  mutate(stop_reason = case_when(
    stopreasoncid == "TRAFFIC" ~ "traffic",
    stopreasoncid == "EQUIPMENT VIOLATION" ~ "equipment",
    stopreasoncid %in% c("SUSPECT/VEHICLE", "SUSPECT / VEHICLE", "SUSPECT VEHICLE", "SUSPECT", "VEHICLE") ~ "suspect",
    stopreasoncid %in% c("OFFENSE", "TERROR", "STOLEN VEHICLE", "SEARCH WARRANT") ~ "crime",
    TRUE ~ "other"
  ))


# friskduration
# stops that included a frisk means the individual is already outside the car
# I am going to clean this to be an indicator, i dont believe that some frisks lasted 15 minutes
# but, frisks imply a different level of discretion, so i plan to drop frisk = YES later
df <- df |> 
  mutate(frisk = case_when(
      friskduration %in% c("0", "00", "NO", "N", "NONE", "NA",
        "O", "0 MINS", "0 MIN", "0-", "NON") ~ "no",
      is.na(friskduration) ~ "no",
      TRUE ~ "yes"
  ))


# date column
df <- df |> 
  mutate(date_time = mdy_hms(interviewdate),
        .before = interviewdate)

# make year, month, DOW, hour variables for ease of investigation and for temporal predictions
df <- df |> 
  mutate(stop_year = year(date_time),
        month = month(date_time),
        dow = wday(date_time, label = TRUE),
        hour = hour(date_time),
        .before = interviewdate)


# clean and finalize the outcome
df <- df |> 
  mutate(outcome = if_else(actiontakencid == "CITATION TRAFFIC", "citation", "warning"),
        outcome = factor(outcome, levels = c("citation", "warning")),
        .before = instanceid)


# clean and finalize messy predictors
# AGE
df |> filter(nchar(age) >= 3) |> count(age, sort = TRUE) |> print(n = 55)
# this looks like if its 5, 7, or 8 digits, its a birthdate and age can be calculated
df |> filter(nchar(age) == 1) |> count(age, sort = TRUE) |> print(n = 55)
# anything with 1 character to NA, i dont think any <10 year olds drive
df |> filter(nchar(age) == 2) |> count(age, sort = TRUE) |> print(n = 101)
# any 0X entries, any 10s, 11s, 12s, 13s, leave 14s because this is permit age

df <- df |> 
  mutate(stop_date = as_date(date_time),
    age_len = nchar(age),
    # 5 = MDDYY, 7 = MDDYYYY, 8 = MMDDYYYY
    bday = case_when(
      age_len == 5 ~ as.Date(str_pad(age, 6, pad = "0"), format = "%m%d%y"),
      age_len %in% 7:8 ~ as.Date(str_pad(age, 8, pad = "0"), format = "%m%d%Y")),
    # 2-digit years become 20XX, move birth years after the stop back 100 years
    bday = if_else(bday > stop_date, bday - years(100), bday),
    age_clean = case_when(
      age_len == 2 ~ as.numeric(age),
      !is.na(bday) ~ floor(time_length(interval(bday, stop_date), "years")),
      TRUE ~ NA_real_),
    # 0X and 10-13 turned to NA
    age_clean = if_else(age_clean < 14, NA_real_, age_clean)) |> 
  select(-age_len, -stop_date, -bday) |> 
  mutate(stopped_age = age_clean) |> 
  select(-age_clean)


# SEX
df |> count(sex)
# keep known male or female, drop businesses, NAs, and unknowns
df <- df |> 
  mutate(stopped_sex = case_when(sex == "FEMALE" ~ "female",
        sex %in% c("M - MALE", "MALE") ~ "male",
        TRUE ~ NA))


# RACE
df |> count(race, sort = TRUE)
# because of the extremely sparse levels aside from black and white, turn into three levels
# this also accomodates the "unknown" entries
df <- df |> 
  mutate(stopped_race = case_when(
    race == "BLACK" ~ "black",
    race == "WHITE" ~ "white",
    TRUE ~ "other"
  ))


# OCCUPANTS IN CAR
df |> count(numberofoccupants)
# 0 and 9+ get turned to NA, thinking about the max N people who can fit in a full sized minivan
df <- df |> 
  mutate(n_occupants = as.numeric(numberofoccupants),
        n_occupants = if_else(n_occupants == 0 | n_occupants > 8, NA, n_occupants))


# OFFICER
df |> count(personnel, sort = T)
df |> count(personnelid, sort = T)
# i think badge number might be the best bet here? it gives the smallest N levels
df <- df |> 
  mutate(officer_id = as.character(parse_number(personnel)))


# OFFFICER ASSIGNMENT
df |> count(officerassignment, sort = T) |> print(n = 70)
# district, traffic are highest N. canine and investigation are also important
# all others can be other
df <- df |> 
  mutate(off_assign = case_when(
    officerassignment == "TRAFFIC UNIT" ~ "traffic",
    officerassignment == "DISTRICT 1" ~ "d1",
    officerassignment == "DISTRICT 2" ~ "d2",
    officerassignment == "DISTRICT 3" ~ "d3",
    officerassignment == "DISTRICT 4" ~ "d4",
    officerassignment == "DISTRICT 5" ~ "d5",
    officerassignment == "CANINE SQUAD" ~ "canine",
    str_detect(officerassignment, "INVESTIGATIVE U") ~ "investigation",
    TRUE ~ "other"
  ))


# SUPERVISOR
# identical procedure to officer
df <- df |> 
  mutate(supervisor_id = as.character(parse_number(supervisor)))

# 15 rows without a supervisor badge number
# but that'll be fixed by othering low count supervisors in pre-processing


# factor conversions
# make missing officer "other"
# sort by time for temporal split
df <- df |> 
  mutate(month = factor(month, ordered = FALSE),
         dow = factor(dow, ordered = FALSE),
         hour = factor(hour),
         officer_id = replace_na(officer_id, "other")) |> 
  arrange(date_time)


# subset to only cols that will be used in the model
df <- df |> 
  select(outcome, stop_reason,
    officer_id, off_assign, supervisor_id,
    date_time, stop_year, month, dow, hour, frisk, 
    n_occupants, stopped_sex, stopped_race, stopped_age, 
    location, vehicleyear, vehiclemake, vehiclemodel)

# location and vehicle vars still need to be cleaned, separate script
# still need to do other-ing process, that'll happen in pre-processing
write_parquet(df, here("data", "cleaned", "initial_clean.parquet"))
