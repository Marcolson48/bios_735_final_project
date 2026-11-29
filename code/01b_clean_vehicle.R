# cleaning specifically for the dense N level categorical vars
# vehicle and street
library(tidyverse)
library(here)
library(arrow)
library(stringdist)

df <- read_parquet(here("data", "cleaned", "initial_clean.parquet"))

train_years <- 2009:2021

###### VEHICLE VARS
### year
df |> count(vehicleyear, sort = TRUE) |> print(n = 450)
# messy, some dont make any sense, some have two digits, some are full license numbers
# parse first 4 numbers from each entry except for those with 5 digits
# looks like those are extra zeros ex: 20004 -> 2004
# for entries with two numbers, add a "20" to beginning if between 00 and 26
# add a "19" if between 27 and 99
# then convert to number
df <- df |> 
  mutate(
    # strip backticks and backslashes: "2007`", "20`12", "\\1998"
    veh_year = str_remove_all(vehicleyear, "[`\\\\]"),
    # year + make: "2007 CHRY", "2018FORD", "04 MAZD" -> keep the leading year
    veh_year = if_else(str_detect(veh_year, "^[0-9]{4}\\s*[A-Z]|^[0-9]{2}\\s+[A-Z]"),
                       str_extract(veh_year, "^[0-9]{4}|^[0-9]{2}"), veh_year),
    # dashes and plus signs -> 0
    veh_year = str_replace_all(veh_year, "[-+]", "0"),
    veh_year = case_when(
      str_detect(veh_year, "^[0-9]{1,2}/[0-9]{4}$")    ~ str_extract(veh_year, "[0-9]{4}$"),
      str_detect(veh_year, "^(0[0-9]|1[0-9]|2[0-6])$") ~ paste0("20", veh_year),
      str_detect(veh_year, "^(2[7-9]|[3-9][0-9])$")    ~ paste0("19", veh_year),
      TRUE ~ veh_year
    )
  )

df <- df |> 
  mutate(
    # VINs, plate numbers, 3-digit values, text -> NA
    veh_year = as.numeric(if_else(str_detect(veh_year, "^[0-9]{4}$"), veh_year, NA_character_)),
    # implausible years -> NA
    veh_year = if_else(veh_year < 1950 | veh_year > stop_year + 1, NA_real_, veh_year)
  )


### make
df |> count(vehiclemake, sort = TRUE) |> print(n = 1000)
# this is an insanely dense variable with lots of typos

# ---- 1. dictionary: standard make code -> known correct spellings ----
make_dict <- list(
  CHEV = c("CHEV", "CHEVY", "CHEVROLET", "CHVY"),
  FORD = c("FORD"),
  TOYO = c("TOYO", "TOYOTA", "TOYT"),
  HOND = c("HOND", "HONDA"),
  NISS = c("NISS", "NISSAN", "DATSUN"),
  DODG = c("DODG", "DODGE"),
  HYUN = c("HYUN", "HYUNDAI"),
  CHRY = c("CHRY", "CHRYSLER", "CHRYS"),
  PONT = c("PONT", "PONTIAC"),
  BUIC = c("BUIC", "BUICK"),
  KIA  = c("KIA", "KIAMOTORS"),
  JEEP = c("JEEP"),
  MAZD = c("MAZD", "MAZDA"),
  MERC = c("MERC", "MERCURY"),
  MERZ = c("MERZ", "MERCEDES", "MERCEDESBENZ", "BENZ"),
  CADI = c("CADI", "CADILLAC"),
  VOLK = c("VOLK", "VOLKSWAGEN", "VOLKSWAGON", "VW"),
  ACUR = c("ACUR", "ACURA"),
  LEXU = c("LEXU", "LEXUS", "LEXS"),
  GMC  = c("GMC"),
  SATU = c("SATU", "SATURN", "STRN"),
  BMW  = c("BMW"),
  OLDS = c("OLDS", "OLDSMOBILE"),
  INFI = c("INFI", "INFINITI", "INFINITY"),
  MITS = c("MITS", "MITSUBISHI"),
  SUBA = c("SUBA", "SUBARU"),
  LINC = c("LINC", "LINCOLN"),
  VOLV = c("VOLV", "VOLVO"),
  AUDI = c("AUDI"),
  PLYM = c("PLYM", "PLYMOUTH"),
  SUZU = c("SUZU", "SUZUKI"),
  SAAB = c("SAAB"),
  SCIO = c("SCIO", "SCION"),
  LAND = c("LAND", "LANDROVER", "RANGEROVER", "LNDR"),
  JAGU = c("JAGU", "JAGUAR"),
  MINI = c("MINI", "MINICOOPER"),
  ISUZ = c("ISUZ", "ISUZU"),
  GEO  = c("GEO"),
  PORS = c("PORS", "PORSCHE"),
  HUMM = c("HUMM", "HUMMER"),
  TESL = c("TESL", "TESLA"),
  FIAT = c("FIAT"),
  RAM  = c("RAM"),
  EAGL = c("EAGL", "EAGLE"),
  GENESIS = c("GENESIS"),
  MASE = c("MASE", "MASERATI"),
  SMAR = c("SMAR", "SMART"),
  DAEW = c("DAEW", "DAEWOO"),
  ALFA = c("ALFA", "ALFAROMEO"),
  BENT = c("BENT", "BENTLEY"),
  FERR = c("FERR", "FERRARI"),
  LAMB = c("LAMB", "LAMBORGHINI"),
  LOTU = c("LOTUS"),
  AMC  = c("AMC"),
  COMMERCIAL = c("MACK", "KENW", "KENWORTH", "PTRB", "PETERBILT", "FRHT", "FREIGHTLINER", "INTL",
                 "INTERNATIONAL", "STER", "STERLING", "WESTERNSTAR", "HINO", "WHITEGMC", "GILLIG",
                 "AUTOCAR", "BLUEBIRD", "PREVOST", "CATERPILLAR", "KOMATSU"),
  MOTORCYCLE = c("HARL", "HARLEY", "HARLEYDAVIDSON", "YAMA", "YAMAHA", "KAWA", "KAWASAKI", "DUCATI",
                 "TRIUMPH", "VICTORY", "INDIAN", "KTM", "BUELL", "VESPA", "PIAGGIO", "POLARIS",
                 "SCOOTER", "MOPED", "MOTORCYCLE", "MOTORBIKE", "DIRTBIKE", "TOMOS", "KYMCO", "ROKETA",
                 "CANAM", "CFMOTO", "TAOTAO", "PUCH", "BAJA")
)
dict <- tibble(code = rep(names(make_dict), lengths(make_dict)), spelling = unlist(make_dict))

# ---- 2. exact matches checked first: short codes, fixes for fuzzy mistakes, ambiguous -> OTHER ----
make_exact <- c(
  # short abbreviations / typos
  CHV = "CHEV", CHEY = "CHEV", CHRV = "CHEV", CJEV = "CHEV", CGEV = "CHEV",
  TOY = "TOYO", TOYA = "TOYO", TOTO = "TOYO", TOTOTA = "TOYO",
  HON = "HOND", HIND = "HOND", HINDA = "HOND", NIS = "NISS", MISS = "NISS",
  HUND = "HYUN", HYD = "HYUN", HYAN = "HYUN", HYYN = "HYUN",
  FPRD = "FORD", FIRD = "FORD", FOED = "FORD", DORD = "FORD", FOPD = "FORD", FOCU = "FORD",
  MUST = "FORD",
  DPDG = "DODG", DIDG = "DODG",
  ACCU = "ACUR", ACC = "ACUR",
  BMV = "BMW", BWM = "BMW", BNW = "BMW",
  CAD = "CADI", CADDY = "CADI", MAZ = "MAZD", HAZDA = "MAZD", NAZDA = "MAZD", MAXD = "MAZD",
  SAT = "SATU", SUB = "SUBA", SABU = "SUBA", SUBURU = "SUBA",
  INF = "INFI", IFIN = "INFI", INIFINITI = "INFI", LEX = "LEXU", JAG = "JAGU", JAQU = "JAGU",
  IZUZ = "ISUZ", ISSU = "ISUZ", IZU = "ISUZ", IZUS = "ISUZ", MITZU = "MITS",
  MNNI = "MINI", MURC = "MERC", CURY = "MERC", LROV = "LAND", RANG = "LAND",
  MERCE = "MERZ", MERE = "MERZ", MERV = "MERZ", MERBENZ = "MERZ", MERCBENZ = "MERZ",
  GENERALMOTORSCORP = "GMC", GENE = "GENESIS",
  # models written in the make field
  CUTL = "OLDS", IMPA = "CHEV", CAMA = "CHEV", YUKO = "GMC", CAMR = "TOYO", CAMY = "TOYO", AVAL = "TOYO",
  ALUR = "BUIC",
  # commercial
  KW = "COMMERCIAL", PETE = "COMMERCIAL", PETR = "COMMERCIAL", PBT = "COMMERCIAL", IHC = "COMMERCIAL",
  STLG = "COMMERCIAL", STRL = "COMMERCIAL", STRG = "COMMERCIAL", WEST = "COMMERCIAL", WST = "COMMERCIAL",
  WSTR = "COMMERCIAL", MCI = "COMMERCIAL", UD = "COMMERCIAL", IC = "COMMERCIAL", BLBD = "COMMERCIAL",
  FREI = "COMMERCIAL", FRIG = "COMMERCIAL", FRIE = "COMMERCIAL", FRTL = "COMMERCIAL", FRGT = "COMMERCIAL",
  FTL = "COMMERCIAL", FRET = "COMMERCIAL", WHGM = "COMMERCIAL", WHITT = "COMMERCIAL", INTER = "COMMERCIAL",
  GROV = "COMMERCIAL", GROVE = "COMMERCIAL", CAT = "COMMERCIAL", KOMA = "COMMERCIAL",
  # motorcycle
  HD = "MOTORCYCLE", JMST = "MOTORCYCLE", SYM = "MOTORCYCLE",
  # ambiguous -> OTHER (stops fuzzy matching from guessing)
  MER = "OTHER", CHY = "OTHER", STR = "OTHER", STRA = "OTHER", AUTO = "OTHER", BLUE = "OTHER",
  MINIPASSENGERCAR = "OTHER"
)

# ---- 3. model names written in the make field (matched at the start of the string) ----
make_models <- c(
  MUSTANG = "FORD", FOCUS = "FORD", FUSION = "FORD", TAURUS = "FORD", EXPLORER = "FORD", CROWNVIC = "FORD",
  CAMRY = "TOYO", COROLLA = "TOYO", AVALON = "TOYO", ACCORD = "HOND", CIVIC = "HOND",
  IMPALA = "CHEV", MALIBU = "CHEV", TAHOE = "CHEV", MONTECARLO = "CHEV", CAVALIER = "CHEV", CAMARO = "CHEV",
  YUKON = "GMC", ELANTRA = "HYUN", SONATA = "HYUN", ALTIMA = "NISS", MAXIMA = "NISS",
  CUTLASS = "OLDS", ALERO = "OLDS", LESABRE = "BUIC", GRANDMARQUIS = "MERC"
)

# ---- matching function ----
prefixes <- c(setNames(dict$code, dict$spelling)[nchar(dict$spelling) >= 3], make_models)
prefixes <- prefixes[order(-nchar(names(prefixes)))]   # longest first, so MERCEDES is tried before MERC

match_make <- function(x) {
  # (a) exact fixes from make_exact
  out <- unname(make_exact[x])
  # (a2) Mercedes misspellings start with MERC like Mercury, so catch them first
  out <- if_else(is.na(out) & str_detect(x, "^MERC[EAD]"), "MERZ", out)
  # (b) exact correct spelling
  out <- coalesce(out, dict$code[match(x, dict$spelling)])
  # (c) starts with a brand or model name: FORDFUSION, CHEVMALIBU, MACKTRUCKSINC
  pre <- map_chr(x, \(s) {
    hit <- which(startsWith(s, names(prefixes)))[1]
    if (is.na(hit)) NA_character_ else prefixes[[hit]]
  })
  out <- coalesce(out, pre)
  # (d) fuzzy: closest known spelling
  out <- coalesce(out, dict$code[amatch(x, dict$spelling, method = "jw", p = 0.1, maxDist = 0.12)])
  # anything still unmatched -> OTHER
  coalesce(out, "OTHER")
}

# ---- apply once per unique raw value, then join back ----
make_lookup <- df |> 
  distinct(vehiclemake) |> 
  mutate(
    clean = str_remove_all(toupper(vehiclemake), "[^A-Z]"),
    make  = if_else(is.na(clean) | clean %in% c("", "UNK", "UNKN", "UNKNOWN"), NA_character_, match_make(clean))
  )

df <- df |> left_join(make_lookup |> select(vehiclemake, make), by = "vehiclemake")

df |> count(make, sort = TRUE) |> print(n = 58)


### model
df |> count(vehiclemodel, sort = TRUE) |> print(n = 1000)
# i don't thing sorting through all ~8000 vehicle models is a good use of time
# and i doubt they will add much to the model
# each make gets a top 3 (maybe top 5 depending on the brand?) and then other for all others in that brand
anchor_min <- 200   # a model code needs this many stops (within its make) to count as a known model

# real (rarer) models the fuzzy step must NOT merge into a similar common one -- add to this as you review
model_keep <- tribble(
  ~make,  ~model,
  "DODG", "NITR",   # Nitro, not Intrepid
  "MERC", "MONT",   # Montego/Monterey, not Mountaineer
  "FORD", "EXPO"    # ambiguous Explorer/Expedition -- leave alone
)

skip_makes <- c("COMMERCIAL", "MOTORCYCLE", "OTHER")

# strip a leading brand name from the model field ("HONDAACCORD" -> "ACCORD"), using dict from the make step
brand_sp <- dict |> filter(nchar(spelling) >= 3) |> arrange(desc(nchar(spelling)))
strip_brand <- function(full, mk) {
  for (s in brand_sp$spelling[brand_sp$code == mk])
    if (startsWith(full, s) && nchar(full) > nchar(s)) return(substring(full, nchar(s) + 1))
  full
}

model_df <- df |> 
  filter(!is.na(make), !make %in% skip_makes) |> 
  mutate(full = str_remove_all(toupper(vehiclemodel), "[^A-Z0-9]")) |> 
  filter(!is.na(full), !full %in% c("", "NA", "UNK", "UNKN", "UNKNOWN"))

# one row per make + raw model spelling, ALL years (every spelling gets mapped)
pairs <- model_df |> 
  count(make, full) |> 
  mutate(full2 = map2_chr(full, make, strip_brand),
         code  = str_sub(full2, 1, 4))

# same, TRAINING years only -- used to decide which models are "known"
pairs_train <- model_df |> 
  filter(stop_year %in% train_years) |> 
  count(make, full) |> 
  mutate(full2 = map2_chr(full, make, strip_brand),
         code  = str_sub(full2, 1, 4))

# known models per make, from training years (counts only -- no outcomes used)
anchors <- pairs_train |> summarise(n = sum(n), .by = c(make, code)) |> filter(n >= anchor_min)
anchor_sp <- pairs_train |> 
  semi_join(anchors, by = c("make", "code")) |> 
  slice_max(n, n = 5, with_ties = FALSE, by = c(make, code)) |> 
  select(make, code, sp = full2) |> 
  bind_rows(anchors |> transmute(make, code, sp = code)) |> 
  distinct()

match_model <- function(mk, s) {
  a <- anchor_sp[anchor_sp$make == mk, ]
  if (!nrow(a) || nchar(s) < 3) return(NA_character_)
  # rule A: truncated name -- s is the start of exactly one known model (LUM -> LUMINA, RAV -> RAV4)
  pre <- unique(a$code[startsWith(a$sp, s) & nchar(a$sp) > nchar(s)])
  if (length(pre) == 1) return(pre)
  if (length(pre) > 1) return(NA_character_)
  # rule B: letters-only misspelling (no digits, 4+ letters), close by Jaro-Winkler, one clear winner
  if (str_detect(s, "[0-9]") || nchar(s) < 4) return(NA_character_)
  a <- a[!str_detect(a$code, "[0-9]"), ]
  if (!nrow(a)) return(NA_character_)
  sc <- tibble(code = a$code, jw = stringdist(s, a$sp, method = "jw", p = 0.1)) |> 
    summarise(jw = min(jw), .by = code) |> arrange(jw)
  if (sc$jw[1] > 0.10) return(NA_character_)
  if (nrow(sc) > 1 && sc$jw[2] - sc$jw[1] < 0.05) return(NA_character_)
  sc$code[1]
}

model_map <- pairs |> 
  mutate(
    known = paste(make, code) %in% paste(anchors$make, anchors$code),
    keep  = paste(make, code) %in% paste(model_keep$make, model_keep$model),
    fuzzy = if_else(known | keep, NA_character_, map2_chr(make, full2, match_model)),
    model = coalesce(fuzzy, code)
  ) |> 
  select(make, full, model, n, fuzzy)

df <- df |> 
  mutate(full = str_remove_all(toupper(vehiclemodel), "[^A-Z0-9]")) |> 
  left_join(model_map |> select(make, full, model), by = c("make", "full")) |> 
  select(-full)

model_map |> filter(!is.na(fuzzy)) |> arrange(desc(n)) |> print(n = 150)

# these look pretty good


# LOCATION
# the location variables are already in 100-block form
# the highway entries at by mile marker so they have decimals
# drop 100-status alltogether, just go by street to reduce levels

df |> count(location, sort = TRUE) |> print(n = 100)
top1000 <- df |> count(location, sort = TRUE) |> slice_head(n = 1000)

sum(top1000$n)
# even if we did top 1000 levels, it'd only cover 84k rows, need a different strategy

suffix_fix <- c(AVENUE = "AV", AVE = "AV", STREET = "ST", STR = "ST", ROAD = "RD", DRIVE = "DR",
                PARKWAY = "PKWY", PKY = "PKWY", PY = "PKWY", BOULEVARD = "BLVD", BV = "BLVD",
                LANE = "LN", TERRACE = "TER", PLACE = "PL", COURT = "CT", CIRCLE = "CIR",
                HIGHWAY = "HWY", PIKE = "PK")
ordinal_fix <- c(FIRST = "1ST", SECOND = "2ND", THIRD = "3RD", FOURTH = "4TH", FIFTH = "5TH",
                 SIXTH = "6TH", SEVENTH = "7TH", EIGHTH = "8TH", NINTH = "9TH", TENTH = "10TH",
                 ELEVENTH = "11TH", TWELFTH = "12TH")
direction_fix <- c(EAST = "E", WEST = "W", NORTH = "N", SOUTH = "S")
highway_rx <- "\\b(I|INTERSTATE|SR|US) ?-? ?([0-9]{2,3})"

street_from_address <- function(x) {
  s <- str_squish(str_remove_all(toupper(x), "[.,]"))
  # missing space after a direction: W6TH -> W 6TH
  s <- str_replace(s, "^([NSEW])([0-9])", "\\1 \\2")
  hwy <- str_match(s, highway_rx)   # column 2 = route type, column 3 = route number
  s <- if_else(
    !is.na(hwy[, 1]),
    # highways: keep just the route, e.g. "N I71 AT 4-0 MM" / "5.5 NB I71" / "EB INTERSTATE 275 @ 72-8 MM" -> "I71"
    paste0(if_else(hwy[, 2] == "INTERSTATE", "I", hwy[, 2]), hwy[, 3]),
    # everything else: drop the house number (incl. "123A" or "1200-1300"),
    # then keep only the first street of an intersection
    s |> str_remove("^[0-9]+[A-Z]?( ?- ?[0-9]+)? ") |> str_remove(" ?(@|&|/| AT ).*$")
  )
  # spelled-out ordinals anywhere: SIXTH -> 6TH
  s <- str_replace_all(s, "\\b[A-Z]+\\b", \(w) coalesce(unname(ordinal_fix[w]), w))
  # spelled-out direction, first word only (so NORTH BEND RD is left alone): WEST 8TH ST -> W 8TH ST
  s <- str_replace(s, "^(EAST|WEST|NORTH|SOUTH)\\b", \(w) unname(direction_fix[w]))
  # Martin Luther King Dr variants -> MLK
  s <- str_replace(s, "\\b(MARTIN LUTHER KING( JR)?|MARTIN L KING|M L KING|ML KING|MLK JR)\\b", "MLK")
  # standardize the street type (last word), but only when there is a name before it
  s <- if_else(
    str_count(s, "\\S+") >= 2 & !str_detect(s, "^(N|S|E|W) \\S+$"),
    str_replace(s, "\\b([A-Z]+)$", \(w) coalesce(unname(suffix_fix[w]), w)),
    s
  )
  # nothing left but a number, or empty -> NA
  if_else(s == "" | str_detect(s, "^[0-9]+$"), NA_character_, s)
}

df <- df |> mutate(street = street_from_address(location))

# fill in a missing street type ("COLUMBIA" -> "COLUMBIA PKWY", "RIVER" -> "RIVER RD")
# using the most common full version of the same name
types <- unique(suffix_fix)
full_names <- df |> 
  filter(!is.na(street), str_detect(street, paste0(" (", paste(types, collapse = "|"), ")$"))) |> 
  mutate(base = str_remove(street, " \\S+$")) |> 
  count(base, street) |> 
  slice_max(n, n = 1, by = base, with_ties = FALSE) |> 
  select(base, full = street)

df <- df |> 
  left_join(full_names, by = c("street" = "base")) |> 
  mutate(street = coalesce(full, street)) |> 
  select(-full)



df |> count(make, sort = TRUE)
df |> count(model, sort = TRUE)
df |> count(veh_year, sort = TRUE)


# subset to only columns of interest then save out, this is the final cleaned data
df <- df |> 
  select(outcome, stop_reason, officer_id, off_assign,
    supervisor_id, date_time, stop_year, month, dow, hour, frisk,
    n_occupants, stopped_sex, stopped_race, stopped_age,
    veh_year, make, model, street)

# remove stop years that are outside the range of interest
# there are some stops with implausible years, drop those (only a few)
df <- df |> 
  filter(stop_year >= 2009 & stop_year <= 2024)

# vehicle age and make-model
df <- df |> 
  mutate(veh_age = stop_year - veh_year,
         make_model = case_when(
           make %in% c("COMMERCIAL", "MOTORCYCLE", "OTHER") ~ make,
           is.na(model) ~ "OTHER",
           TRUE ~ paste(make, model, sep = "_")))

write_parquet(df, here("data", "cleaned", "final_clean.parquet"))
