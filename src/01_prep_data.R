library(ipumsr)
library(tidyverse)
library(readxl)
library(haven)

# acs data
ddi <- read_ipums_ddi("data/raw/usa_00001.xml")
acs <- read_ipums_micro(ddi)

acs |>
  count(YEAR, SAMPLE, name = "observations") |>
  mutate(sample_name = haven::as_factor(SAMPLE)) |>
  print(n = Inf)

# keep only relevant vars
acs <- acs |>
  select(
    YEAR,
    STATEFIP,
    PERWT,
    AGE,
    SEX,
    RACE,
    HISPAN,
    EDUCD,
    GQ
  ) |>
  filter(between(YEAR, 2005, 2021))

gc()


# population counts
population <- acs |>
  mutate(
    age_group = case_when(
      is.na(AGE) ~ NA_character_,
      AGE < 18 ~ "Under 18",
      AGE < 20 ~ "18-19",
      AGE < 25 ~ "20-24",
      AGE < 40 ~ "25-39",
      AGE < 65 ~ "40-64",
      TRUE ~ "65+"
    )
  ) |>
  group_by(
    YEAR,
    STATEFIP,
    age_group,
    SEX,
    RACE,
    HISPAN,
    EDUCD,
    GQ
  ) |>
  summarise(
    population = sum(PERWT, na.rm = TRUE),
    .groups = "drop"
  )

# just confirming those pop counts
population |>
  group_by(YEAR) |>
  summarise(
    total_population = sum(population)
  ) |>
  print(n = Inf)


# save processed pop data
saveRDS(
  population,
  "data/processed/population.rds"
)

# importing prison admissions data!
education_raw <- read_excel(
  "data/raw/prison_admissions_education.xlsx",
  skip = 1,
  col_types = "text"
)

race_raw <- read_excel(
  "data/raw/prison_admissions_race.xlsx",
  skip = 1,
  col_types = "text"
)

total_raw <- read_excel(
  "data/raw/prison_admissions_total.xlsx",
  skip = 11,
  n_max = 54,
  col_names = c(
    "jurisdiction",
    "state",
    as.character(1978:2021)
  ),
  col_types = "text"
)

#cleaning
admissions_education <- education_raw |>
  rename(
    state = State,
    education = `Highest Level of Education of Inmate`
  ) |>
  fill(state) |>
  pivot_longer(
    cols = matches("^\\d{4}$"),
    names_to = "year",
    values_to = "admissions_raw"
  ) |>
  mutate(
    year = as.integer(year),
    admissions = parse_number(
      admissions_raw,
      na = c("*", "NA", "")
    ),
    suppressed = admissions_raw == "*"
  )

admissions_race <- race_raw |>
  rename(
    state = State,
    race = `Race/Hispanic Ethnicity of Inmate`
  ) |>
  fill(state) |>
  pivot_longer(
    cols = matches("^\\d{4}$"),
    names_to = "year",
    values_to = "admissions_raw"
  ) |>
  mutate(
    year = as.integer(year),
    admissions = parse_number(
      admissions_raw,
      na = c("*", "NA", "")
    ),
    suppressed = admissions_raw == "*"
  )

admissions_total <- total_raw |>
  filter(!is.na(state)) |>
  mutate(
    state = str_remove(state, "/.*$"),
    state = str_to_upper(state)
  ) |>
  select(-jurisdiction) |>
  pivot_longer(
    cols = matches("^\\d{4}$"),
    names_to = "year",
    values_to = "admissions_raw"
  ) |>
  mutate(
    year = as.integer(year),
    admissions = parse_number(
      admissions_raw,
      na = c("/", "--", "NA", "")
    )
  )

# looking at data coverage
education_coverage <- admissions_education |>
  filter(
    education %in%
      c(
        "Any college",
        "HS diploma/GED",
        "<HS diploma/GED"
      )
  ) |>
  group_by(state, year) |>
  summarise(
    education_complete = n_distinct(education) == 3 &
      all(!is.na(admissions)),
    education_admissions = sum(admissions),
    .groups = "drop"
  )

race_coverage <- admissions_race |>
  filter(
    race %in%
      c(
        "White, non-Hispanic",
        "Black, non-Hispanic"
      )
  ) |>
  group_by(state, year) |>
  summarise(
    race_complete = n_distinct(race) == 2 &
      all(!is.na(admissions)),
    .groups = "drop"
  )

# seeing what info we've got
state_year_quality <- admissions_total |>
  filter(between(year, 1991, 2021)) |>
  transmute(
    state,
    year,
    total_admissions = admissions
  ) |>
  left_join(
    education_coverage,
    by = c("state", "year")
  ) |>
  left_join(
    race_coverage,
    by = c("state", "year")
  ) |>
  mutate(
    education_complete = coalesce(
      education_complete,
      FALSE
    ),
    race_complete = coalesce(
      race_complete,
      FALSE
    ),
    education_coverage_ratio = if_else(
      total_admissions > 0,
      education_admissions / total_admissions,
      NA_real_
    ),
    both_complete = education_complete & race_complete
  )

state_year_quality |>
  group_by(year) |>
  summarise(
    states_education = sum(education_complete),
    states_race = sum(race_complete),
    states_both = sum(both_complete),

    states_coverage_80 = sum(
      both_complete &
        between(education_coverage_ratio, 0.8, 1.2),
      na.rm = TRUE
    ),

    states_coverage_90 = sum(
      both_complete &
        between(education_coverage_ratio, 0.9, 1.1),
      na.rm = TRUE
    ),

    .groups = "drop"
  ) |>
  print(n = Inf)

# need to construct comparable categories across two sources
population_harmonized <- population |>
  filter(
    age_group != "Under 18",
    GQ != 3
  ) |>
  mutate(
    state = str_to_upper(
      as.character(haven::as_factor(STATEFIP))
    ),
    year = YEAR,
    race = case_when(
      RACE == 1 & HISPAN == 0 ~ "White, non-Hispanic",
      RACE == 2 & HISPAN == 0 ~ "Black, non-Hispanic",
      TRUE ~ NA_character_
    ),
    education = case_when(
      between(as.integer(EDUCD), 2, 64) ~ "No college",
      between(as.integer(EDUCD), 65, 116) ~ "Any college",
      TRUE ~ NA_character_
    )
  )

# population denoms... education includes all racial groups bc admissions data doesn't provide race/education counts
population_race <- population_harmonized |>
  filter(!is.na(race)) |>
  group_by(state, year, race) |>
  summarise(
    population = sum(population),
    .groups = "drop"
  )

population_education <- population_harmonized |>
  filter(!is.na(education)) |>
  group_by(state, year, education) |>
  summarise(
    population = sum(population),
    .groups = "drop"
  )

# make admissiions cateogires comparable
admissions_education_binary <- admissions_education |>
  filter(
    education %in%
      c(
        "Any college",
        "HS diploma/GED",
        "<HS diploma/GED"
      )
  ) |>
  mutate(
    education = if_else(
      education == "Any college",
      "Any college",
      "No college"
    )
  ) |>
  group_by(state, year, education) |>
  summarise(
    admissions = sum(admissions),
    .groups = "drop"
  )

admissions_race_binary <- admissions_race |>
  filter(
    race %in%
      c(
        "White, non-Hispanic",
        "Black, non-Hispanic"
      )
  ) |>
  select(state, year, race, admissions)

# jurisdiction coverage
setdiff(
  population_race$state,
  admissions_race_binary$state
)

setdiff(
  population_education$state,
  admissions_education_binary$state
)

# group specific admissions rates
rates_race <- population_race |>
  left_join(
    admissions_race_binary,
    by = c("state", "year", "race"),
    relationship = "one-to-one"
  ) |>
  mutate(
    admission_rate = admissions / population * 100000
  )

rates_education <- population_education |>
  left_join(
    admissions_education_binary,
    by = c("state", "year", "education"),
    relationship = "one-to-one"
  ) |>
  mutate(
    admission_rate = admissions / population * 100000
  )

# racial inequality
inequality_race <- rates_race |>
  mutate(
    group = case_when(
      race == "Black, non-Hispanic" ~ "black",
      race == "White, non-Hispanic" ~ "white"
    )
  ) |>
  select(state, year, group, admission_rate) |>
  pivot_wider(
    names_from = group,
    values_from = admission_rate,
    names_prefix = "rate_"
  ) |>
  mutate(
    race_ratio = if_else(
      rate_white > 0,
      rate_black / rate_white,
      NA_real_
    )
  )

# educational inequality
inequality_education <- rates_education |>
  mutate(
    group = case_when(
      education == "No college" ~ "no_college",
      education == "Any college" ~ "college"
    )
  ) |>
  select(state, year, group, admission_rate) |>
  pivot_wider(
    names_from = group,
    values_from = admission_rate,
    names_prefix = "rate_"
  ) |>
  mutate(
    education_ratio = if_else(
      rate_college > 0,
      rate_no_college / rate_college,
      NA_real_
    )
  )

# state-year dat
state_year_inequality <- inequality_race |>
  left_join(
    inequality_education,
    by = c("state", "year")
  ) |>
  left_join(
    state_year_quality,
    by = c("state", "year")
  )

# narrowing in on best outputs
state_year_inequality <- state_year_inequality |>
  mutate(
    race_usable = coalesce(race_complete, FALSE) &
      is.finite(race_ratio),

    education_usable = coalesce(education_complete, FALSE) &
      is.finite(education_ratio),

    education_usable_80 = education_usable &
      coalesce(
        between(education_coverage_ratio, 0.80, 1.20),
        FALSE
      ),

    education_usable_90 = education_usable &
      coalesce(
        between(education_coverage_ratio, 0.90, 1.10),
        FALSE
      ),

    both_usable_80 = race_usable & education_usable_80,

    both_usable_90 = race_usable & education_usable_90
  )

# save
saveRDS(
  state_year_inequality,
  "data/processed/state_year_inequality.rds"
)

saveRDS(
  rates_race,
  "data/processed/rates_race.rds"
)

saveRDS(
  rates_education,
  "data/processed/rates_education.rds"
)

# ncrp data
ncrp <- read_dta(
  "data/raw/ncrp_admissions.dta",
  col_select = all_of(c(
    "STATE",
    "RPTYEAR",
    "ADMITYR",
    "RACE",
    "EDUCATION",
    "SEX",
    "AGEADMIT",
    "ADMTYPE",
    "OFFGENERAL",
    "OFFDETAIL",
    "SENTLGTH"
  ))
)

# looking at what we've got
ncrp_annual_quality <- ncrp |>
  group_by(RPTYEAR) |>
  summarise(
    admissions = n(),
    states = n_distinct(STATE),
    race_coverage = mean(RACE %in% 1:4),
    education_coverage = mean(EDUCATION %in% 1:3),
    joint_coverage = mean(
      RACE %in% 1:4 & EDUCATION %in% 1:3
    ),
    offense_coverage = mean(OFFGENERAL %in% 1:5),
    age_coverage = mean(AGEADMIT %in% 1:5),
    .groups = "drop"
  )

print(ncrp_annual_quality, n = Inf)

# state-year quality again
ncrp_state_year_quality <- ncrp |>
  group_by(STATE, RPTYEAR) |>
  summarise(
    admissions = n(),

    race_coverage = mean(RACE %in% 1:4),

    education_coverage = mean(EDUCATION %in% 1:3),

    joint_coverage = mean(
      RACE %in% 1:4 & EDUCATION %in% 1:3
    ),

    offense_coverage = mean(OFFGENERAL %in% 1:5),

    age_coverage = mean(AGEADMIT %in% 1:5),

    white_admissions = sum(RACE %in% 1),

    black_admissions = sum(RACE %in% 2),

    white_education_coverage = if_else(
      white_admissions > 0,
      sum(RACE %in% 1 & EDUCATION %in% 1:3) /
        white_admissions,
      NA_real_
    ),

    black_education_coverage = if_else(
      black_admissions > 0,
      sum(RACE %in% 2 & EDUCATION %in% 1:3) /
        black_admissions,
      NA_real_
    ),

    .groups = "drop"
  ) |>
  mutate(
    state = str_to_upper(
      as.character(haven::as_factor(STATE))
    ),
    year = as.integer(RPTYEAR)
  ) |>
  select(state, year, everything(), -STATE, -RPTYEAR)

# num of states meeting data converage we'd like
ncrp_quality_by_year <- ncrp_state_year_quality |>
  group_by(year) |>
  summarise(
    states_reporting = n(),

    states_race_90 = sum(
      race_coverage >= 0.90
    ),

    states_education_80 = sum(
      education_coverage >= 0.80
    ),

    states_joint_80 = sum(
      joint_coverage >= 0.80
    ),

    states_both_races_80 = sum(
      white_education_coverage >= 0.80 &
        black_education_coverage >= 0.80,
      na.rm = TRUE
    ),

    states_high_quality = sum(
      race_coverage >= 0.90 &
        white_education_coverage >= 0.80 &
        black_education_coverage >= 0.80,
      na.rm = TRUE
    ),

    .groups = "drop"
  )

print(ncrp_quality_by_year, n = Inf)

# consistency of reporting across states
ncrp_quality_by_state <- ncrp_state_year_quality |>
  filter(between(year, 2005, 2021)) |>
  group_by(state) |>
  summarise(
    years_reporting = n(),

    median_race_coverage = median(race_coverage),

    median_education_coverage = median(education_coverage),

    median_joint_coverage = median(joint_coverage),

    years_high_quality = sum(
      race_coverage >= 0.90 &
        white_education_coverage >= 0.80 &
        black_education_coverage >= 0.80,
      na.rm = TRUE
    ),

    .groups = "drop"
  ) |>
  arrange(desc(years_high_quality))

print(ncrp_quality_by_state, n = Inf)

# look at ncrp admission counts
ncrp_year_check <- ncrp |>
  group_by(RPTYEAR) |>
  summarise(
    records = n(),
    known_admission_year = sum(ADMITYR %in% 1991:2021),
    same_year = sum(
      ADMITYR == RPTYEAR,
      na.rm = TRUE
    ),
    agreement = same_year / known_admission_year,
    .groups = "drop"
  )

print(ncrp_year_check, n = Inf)

# admissions by state and year
ncrp_admissions_counts <- ncrp |>
  group_by(STATE, RPTYEAR) |>
  summarise(
    ncrp_total = n(),

    ncrp_new_commitments = sum(
      ADMTYPE %in% 1
    ),

    ncrp_parole_returns = sum(
      ADMTYPE %in% 2
    ),

    ncrp_approx_sentenced = sum(
      ADMTYPE %in% c(1, 2) & SENTLGTH %in% 1:6
    ),

    .groups = "drop"
  ) |>
  mutate(
    state = str_to_upper(
      as.character(haven::as_factor(STATE))
    ),
    year = as.integer(RPTYEAR)
  ) |>
  select(-STATE, -RPTYEAR)

# compare and summarize
nps_totals <- readRDS(
  "data/processed/state_year_inequality.rds"
) |>
  select(state, year, total_admissions)

ncrp_vs_nps <- nps_totals |>
  left_join(
    ncrp_admissions_counts,
    by = c("state", "year")
  ) |>
  mutate(
    raw_ratio = if_else(
      total_admissions > 0,
      ncrp_total / total_admissions,
      NA_real_
    ),

    approximate_ratio = if_else(
      total_admissions > 0,
      ncrp_approx_sentenced / total_admissions,
      NA_real_
    )
  )

ncrp_vs_nps |>
  group_by(year) |>
  summarise(
    states_matched = sum(is.finite(raw_ratio)),

    median_raw_ratio = median(
      raw_ratio,
      na.rm = TRUE
    ),

    median_approximate_ratio = median(
      approximate_ratio,
      na.rm = TRUE
    ),

    .groups = "drop"
  ) |>
  print(n = Inf)

# data quality diagnostics
ncrp_state_year_flags <- ncrp_state_year_quality |>
  left_join(
    ncrp_vs_nps |>
      select(state, year, total_admissions, raw_ratio),
    by = c("state", "year")
  ) |>
  mutate(
    nps_screen = coalesce(
      between(raw_ratio, 0.80, 1.20),
      FALSE
    ),

    race_screen = race_coverage >= 0.90,

    joint_screen = race_screen &
      coalesce(white_education_coverage >= 0.80, FALSE) &
      coalesce(black_education_coverage >= 0.80, FALSE),

    offense_screen = offense_coverage >= 0.95
  )

# joint admissions counts
ncrp_cells <- ncrp |>
  count(
    STATE,
    RPTYEAR,
    RACE,
    EDUCATION,
    OFFGENERAL,
    OFFDETAIL,
    ADMTYPE,
    AGEADMIT,
    SEX,
    SENTLGTH,
    name = "admissions"
  ) |>
  transmute(
    state = str_to_upper(
      as.character(haven::as_factor(STATE))
    ),

    year = as.integer(RPTYEAR),

    race = case_when(
      RACE == 1 ~ "White, non-Hispanic",
      RACE == 2 ~ "Black, non-Hispanic",
      RACE == 3 ~ "Hispanic, any race",
      RACE == 4 ~ "Other race(s), non-Hispanic",
      TRUE ~ "Unknown"
    ),

    education = case_when(
      EDUCATION == 1 ~ "<HS diploma/GED",
      EDUCATION == 2 ~ "HS diploma/GED",
      EDUCATION == 3 ~ "Any college",
      TRUE ~ "Unknown"
    ),

    offense = case_when(
      OFFGENERAL == 1 ~ "Violent",
      OFFGENERAL == 2 ~ "Property",
      OFFGENERAL == 3 ~ "Drugs",
      OFFGENERAL == 4 ~ "Public order",
      OFFGENERAL == 5 ~ "Other",
      TRUE ~ "Unknown"
    ),

    offense_detail = as.integer(OFFDETAIL),
    admission_type = as.integer(ADMTYPE),
    age = as.integer(AGEADMIT),
    sex = as.integer(SEX),
    sentence_length = as.integer(SENTLGTH),

    admissions
  )

# joint population counts
population <- readRDS("data/processed/population.rds")

population_joint <- population |>
  filter(
    age_group != "Under 18",
    GQ != 3
  ) |>
  mutate(
    state = str_to_upper(
      as.character(haven::as_factor(STATEFIP))
    ),

    year = YEAR,

    race = case_when(
      HISPAN %in% 1:4 ~ "Hispanic, any race",
      HISPAN == 0 & RACE == 1 ~ "White, non-Hispanic",
      HISPAN == 0 & RACE == 2 ~ "Black, non-Hispanic",
      HISPAN == 0 & RACE %in% 3:9 ~
        "Other race(s), non-Hispanic",
      TRUE ~ "Unknown"
    ),

    education = case_when(
      between(as.integer(EDUCD), 2, 61) ~
        "<HS diploma/GED",
      between(as.integer(EDUCD), 62, 64) ~
        "HS diploma/GED",
      between(as.integer(EDUCD), 65, 116) ~
        "Any college",
      TRUE ~ "Unknown"
    )
  ) |>
  group_by(state, year, race, education) |>
  summarise(
    population = sum(population),
    .groups = "drop"
  )

# adjusted admissions counts
ncrp_adjusted <- ncrp_cells |>
  filter(between(year, 2005, 2021)) |>
  group_by(state, year, offense, race, education) |>
  summarise(
    admissions = sum(admissions),
    .groups = "drop"
  ) |>

  # Adjust for missing race
  group_by(state, year, offense) |>
  mutate(
    race_reporting = sum(
      admissions[race != "Unknown"]
    ) /
      sum(admissions),

    admissions_race_adjusted = if_else(
      race != "Unknown" & race_reporting > 0,
      admissions / race_reporting,
      NA_real_
    )
  ) |>

  # Adjust for missing education within racial groups
  group_by(state, year, offense, race) |>
  mutate(
    education_reporting = sum(
      admissions[education != "Unknown"]
    ) /
      sum(admissions),

    admissions_joint_adjusted = if_else(
      race != "Unknown" &
        education != "Unknown" &
        race_reporting > 0 &
        education_reporting > 0,

      admissions_race_adjusted / education_reporting,

      NA_real_
    )
  ) |>
  ungroup()

# just validating
ncrp_adjustment_check <- ncrp_adjusted |>
  group_by(state, year) |>
  summarise(
    original_admissions = sum(admissions),

    race_allocated = sum(
      admissions_race_adjusted,
      na.rm = TRUE
    ),

    joint_allocated = sum(
      admissions_joint_adjusted,
      na.rm = TRUE
    ),

    race_allocation_ratio = race_allocated / original_admissions,

    joint_allocation_ratio = joint_allocated / original_admissions,

    .groups = "drop"
  )

# and save
saveRDS(
  ncrp_cells,
  "data/processed/ncrp_cells.rds"
)

saveRDS(
  population_joint,
  "data/processed/population_joint.rds"
)

saveRDS(
  ncrp_state_year_flags,
  "data/processed/ncrp_state_year_flags.rds"
)

saveRDS(
  ncrp_adjusted,
  "data/processed/ncrp_adjusted.rds"
)

# national education distribution and reference cutoff
target_races <- c(
  "Black, non-Hispanic",
  "White, non-Hispanic"
)

education_levels <- c(
  "<HS diploma/GED",
  "HS diploma/GED",
  "Any college"
)

education_distribution <- population_joint |>
  filter(
    race %in% target_races,
    education %in% education_levels
  ) |>
  group_by(year, race, education) |>
  summarise(
    population = sum(population),
    .groups = "drop"
  ) |>
  mutate(
    education_order = match(education, education_levels)
  ) |>
  group_by(year, race) |>
  arrange(education_order, .by_group = TRUE) |>
  mutate(
    share = population / sum(population),
    upper = cumsum(share),
    lower = upper - share
  ) |>
  ungroup()

reference_cutoffs <- education_distribution |>
  filter(
    year == 2019,
    education == "HS diploma/GED"
  ) |>
  transmute(
    race,
    cutoff = upper
  )

# education standardization weights
rank_weights <- education_distribution |>
  left_join(reference_cutoffs, by = "race") |>
  mutate(
    weight_lower = pmin(
      1,
      pmax(0, (cutoff - lower) / share)
    ),
    weight_higher = 1 - weight_lower
  ) |>
  select(
    year,
    race,
    education,
    weight_lower,
    weight_higher
  )

# population and admission counts
eligible_state_years <- ncrp_state_year_flags |>
  left_join(
    ncrp_adjustment_check |>
      select(state, year, joint_allocation_ratio),
    by = c("state", "year")
  ) |>
  filter(
    between(year, 2005, 2021),
    joint_screen,
    joint_allocation_ratio >= 0.99
  ) |>
  select(state, year, nps_screen, offense_screen)

joint_admission_counts <- ncrp_adjusted |>
  filter(
    race %in% target_races,
    education %in% education_levels,
    is.finite(admissions_joint_adjusted)
  ) |>
  group_by(state, year, race, education) |>
  summarise(
    admissions = sum(admissions_joint_adjusted),
    .groups = "drop"
  )

joint_rate_base <- eligible_state_years |>
  cross_join(
    expand_grid(
      race = target_races,
      education = education_levels
    )
  ) |>
  left_join(
    population_joint,
    by = c("state", "year", "race", "education")
  ) |>
  left_join(
    joint_admission_counts,
    by = c("state", "year", "race", "education")
  ) |>
  mutate(
    admissions = coalesce(admissions, 0)
  ) |>
  group_by(state, year) |>
  mutate(
    population_complete = all(
      !is.na(population) & population > 0
    )
  ) |>
  ungroup()

# standardized and unstandardized admission rates
rates_education_rank <- joint_rate_base |>
  filter(population_complete) |>
  left_join(
    rank_weights,
    by = c("year", "race", "education")
  ) |>
  mutate(
    unstandardized = as.numeric(
      education != "Any college"
    ),
    standardized = weight_lower
  ) |>
  pivot_longer(
    cols = c(unstandardized, standardized),
    names_to = "method",
    values_to = "lower"
  ) |>
  mutate(
    higher = 1 - lower
  ) |>
  pivot_longer(
    cols = c(lower, higher),
    names_to = "rank_group",
    values_to = "weight"
  ) |>
  group_by(
    state,
    year,
    race,
    method,
    rank_group,
    nps_screen,
    offense_screen
  ) |>
  summarise(
    admissions = sum(admissions * weight),
    population = sum(population * weight),
    .groups = "drop"
  ) |>
  mutate(
    admission_rate = if_else(
      population > 0,
      admissions / population * 100000,
      NA_real_
    )
  )

# education inequality ratios
education_inequality <- rates_education_rank |>
  select(
    state,
    year,
    race,
    method,
    rank_group,
    admission_rate,
    nps_screen,
    offense_screen
  ) |>
  pivot_wider(
    names_from = rank_group,
    values_from = admission_rate,
    names_prefix = "rate_"
  ) |>
  mutate(
    education_ratio = if_else(
      rate_higher > 0,
      rate_lower / rate_higher,
      NA_real_
    )
  )

# save
saveRDS(
  rates_education_rank,
  "data/processed/rates_education_rank.rds"
)

saveRDS(
  education_inequality,
  "data/processed/education_inequality.rds"
)

saveRDS(
  rank_weights,
  "data/processed/rank_weights.rds"
)
