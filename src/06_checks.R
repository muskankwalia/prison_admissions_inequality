library(tidyverse)

# reconstrucing the admissions dataset
ncrp_cells <- readRDS(
  "data/processed/ncrp_cells.rds"
) |>
  filter(year %in% c(2006, 2019))

type_quality <- ncrp_cells |>
  group_by(state, year) |>
  summarise(
    type_coverage = sum(admissions[admission_type %in% c(1, 2, 3)]) /
      sum(admissions),
    .groups = "drop"
  )

new_court <- ncrp_cells |>
  filter(admission_type == 1) |>
  group_by(state, year, offense, race, education) |>
  summarise(
    admissions = sum(admissions),
    .groups = "drop"
  )

# redo missing race-adjusted
new_court_adjusted <- new_court |>
  group_by(state, year, offense) |>
  mutate(
    race_reporting = sum(admissions[race != "Unknown"]) /
      sum(admissions),

    admissions_race_adjusted = case_when(
      race == "Unknown" ~ 0,
      race_reporting > 0 ~ admissions / race_reporting,
      TRUE ~ NA_real_
    )
  ) |>
  ungroup()

# reporting quality for new court committments
new_court_quality <- new_court_adjusted |>
  group_by(state, year) |>
  summarise(
    total_admissions = sum(admissions),

    race_coverage = sum(admissions[race != "Unknown"]) /
      total_admissions,

    allocation_ratio = sum(admissions_race_adjusted, na.rm = TRUE) /
      total_admissions,

    .groups = "drop"
  ) |>
  left_join(
    type_quality,
    by = c("state", "year")
  ) |>
  mutate(
    eligible = race_coverage >= 0.90 &
      allocation_ratio >= 0.99 &
      type_coverage >= 0.95
  )

# compare admissions definitions
race_only_rates <- readRDS(
  "data/processed/race_only_rates.rds"
)

race_samples <- readRDS(
  "data/processed/race_samples.rds"
)

new_court_rates <- new_court_adjusted |>
  filter(
    race %in%
      c(
        "Black, non-Hispanic",
        "White, non-Hispanic"
      )
  ) |>
  group_by(state, year, race) |>
  summarise(
    admissions = sum(
      admissions_race_adjusted,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  inner_join(
    race_only_rates |>
      select(state, year, race, population),
    by = c("state", "year", "race")
  ) |>
  inner_join(
    new_court_quality |>
      select(state, year, eligible),
    by = c("state", "year")
  ) |>
  filter(
    eligible,
    admissions > 0,
    population > 0
  )

new_court_states <- new_court_rates |>
  filter(
    state %in% race_samples$endpoints_2006_2019
  ) |>
  group_by(state) |>
  summarise(
    n_groups = n_distinct(year, race),
    .groups = "drop"
  ) |>
  filter(n_groups == 4) |>
  pull(state)

length(new_court_states)

# compare definitions of prison admissions
admission_scope_comparison <- bind_rows(
  race_only_rates |>
    filter(
      state %in% new_court_states,
      year %in% c(2006, 2019)
    ) |>
    mutate(scope = "All admissions"),

  new_court_rates |>
    filter(state %in% new_court_states) |>
    mutate(scope = "New court commitments")
) |>
  group_by(scope, year, race) |>
  summarise(
    admissions = sum(admissions),
    population = sum(population),
    rate = admissions / population * 100000,
    .groups = "drop"
  ) |>
  mutate(
    race = if_else(
      race == "Black, non-Hispanic",
      "Black",
      "White"
    )
  ) |>
  select(scope, year, race, rate) |>
  pivot_wider(
    names_from = race,
    values_from = rate
  ) |>
  mutate(
    race_ratio = Black / White
  )

print(admission_scope_comparison, n = Inf)

# adjust for missing education
new_court_joint <- new_court_adjusted |>
  group_by(state, year, offense, race) |>
  mutate(
    education_reporting = sum(admissions[education != "Unknown"]) /
      sum(admissions),

    admissions_joint_adjusted = case_when(
      race == "Unknown" ~ 0,
      education == "Unknown" ~ 0,
      education_reporting > 0 ~
        admissions_race_adjusted / education_reporting,
      TRUE ~ NA_real_
    )
  ) |>
  ungroup()

# find state/years we can use
new_court_joint_quality <- new_court_joint |>
  filter(
    race %in%
      c(
        "Black, non-Hispanic",
        "White, non-Hispanic"
      )
  ) |>
  group_by(state, year, race) |>
  summarise(
    education_coverage = sum(admissions[education != "Unknown"]) /
      sum(admissions),

    allocation_ratio = sum(admissions_joint_adjusted, na.rm = TRUE) /
      sum(admissions_race_adjusted, na.rm = TRUE),

    .groups = "drop"
  ) |>
  group_by(state, year) |>
  summarise(
    joint_eligible = n_distinct(race) == 2 &
      all(education_coverage >= 0.80) &
      all(allocation_ratio >= 0.99),

    .groups = "drop"
  ) |>
  inner_join(
    new_court_quality |>
      select(state, year, eligible),
    by = c("state", "year")
  ) |>
  filter(eligible, joint_eligible)

# recreate weights
population_joint <- readRDS(
  "data/processed/population_joint.rds"
)

education_order <- c(
  "<HS diploma/GED",
  "HS diploma/GED",
  "Any college"
)

reference_cutoffs <- population_joint |>
  filter(
    year == 2019,
    race %in%
      c(
        "Black, non-Hispanic",
        "White, non-Hispanic"
      )
  ) |>
  group_by(race) |>
  summarise(
    cutoff = sum(population[education != "Any college"]) /
      sum(population),

    .groups = "drop"
  )

rank_weights_06 <- population_joint |>
  filter(
    year %in% c(2006, 2019),
    race %in% reference_cutoffs$race
  ) |>
  group_by(year, race, education) |>
  summarise(
    population = sum(population),
    .groups = "drop"
  ) |>
  mutate(
    education_position = match(
      education,
      education_order
    )
  ) |>
  group_by(year, race) |>
  arrange(education_position, .by_group = TRUE) |>
  mutate(
    share = population / sum(population),
    cumulative_lower = cumsum(share) - share
  ) |>
  ungroup() |>
  left_join(reference_cutoffs, by = "race") |>
  mutate(
    standardized = pmax(
      0,
      pmin(1, (cutoff - cumulative_lower) / share)
    ),

    unstandardized = as.numeric(
      education != "Any college"
    )
  ) |>
  select(
    year,
    race,
    education,
    standardized,
    unstandardized
  ) |>
  pivot_longer(
    cols = c(standardized, unstandardized),
    names_to = "method",
    values_to = "lower"
  ) |>
  mutate(higher = 1 - lower) |>
  pivot_longer(
    cols = c(lower, higher),
    names_to = "rank_group",
    values_to = "weight"
  )

# new court committment rates
new_court_joint_counts <- new_court_joint |>
  filter(
    race %in% reference_cutoffs$race,
    education %in% education_order
  ) |>
  group_by(state, year, race, education) |>
  summarise(
    admissions = sum(
      admissions_joint_adjusted,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

new_court_joint_rates <- population_joint |>
  filter(
    year %in% c(2006, 2019),
    race %in% reference_cutoffs$race,
    state %in% analytical_samples$endpoints_2006_2019
  ) |>
  semi_join(
    new_court_joint_quality,
    by = c("state", "year")
  ) |>
  left_join(
    new_court_joint_counts,
    by = c("state", "year", "race", "education")
  ) |>
  mutate(admissions = replace_na(admissions, 0)) |>
  inner_join(
    rank_weights_06,
    by = c("year", "race", "education"),
    relationship = "many-to-many"
  ) |>
  group_by(state, year, race, method, rank_group) |>
  summarise(
    admissions = sum(admissions * weight),
    population = sum(population * weight),
    .groups = "drop"
  ) |>
  mutate(
    admission_rate = 100000 * admissions / population
  )

# compare admission defintions
new_court_joint_states <- new_court_joint_rates |>
  group_by(state) |>
  summarise(
    n_groups = n_distinct(
      year,
      race,
      method,
      rank_group
    ),
    valid_rates = all(
      is.finite(admission_rate) &
        admission_rate > 0
    ),
    .groups = "drop"
  ) |>
  filter(n_groups == 16, valid_rates) |>
  pull(state)

rates_education_rank <- readRDS(
  "data/processed/rates_education_rank.rds"
)

joint_scope_pooled <- bind_rows(
  rates_education_rank |>
    filter(
      state %in% new_court_joint_states,
      year %in% c(2006, 2019)
    ) |>
    mutate(scope = "All admissions"),

  new_court_joint_rates |>
    filter(state %in% new_court_joint_states) |>
    mutate(scope = "New court commitments")
) |>
  group_by(scope, year, race, method, rank_group) |>
  summarise(
    rate = 100000 * sum(admissions) / sum(population),
    .groups = "drop"
  )

joint_scope_comparison <- joint_scope_pooled |>
  pivot_wider(
    names_from = rank_group,
    values_from = rate
  ) |>
  mutate(education_ratio = lower / higher) |>
  select(scope, race, method, year, education_ratio) |>
  pivot_wider(
    names_from = year,
    values_from = education_ratio,
    names_prefix = "ratio_"
  ) |>
  mutate(
    percent_change = 100 * (ratio_2019 / ratio_2006 - 1)
  )

print(new_court_joint_states)

print(
  joint_scope_comparison,
  n = Inf,
  width = Inf
)


# racial inequality conditional on educational rank for the same 10 states
racial_scope_comparison <- joint_scope_pooled |>
  mutate(
    race = case_when(
      race == "Black, non-Hispanic" ~ "Black",
      race == "White, non-Hispanic" ~ "White"
    )
  ) |>
  pivot_wider(
    names_from = race,
    values_from = rate
  ) |>
  mutate(
    race_ratio = Black / White
  ) |>
  select(
    scope,
    method,
    rank_group,
    year,
    race_ratio
  ) |>
  pivot_wider(
    names_from = year,
    values_from = race_ratio,
    names_prefix = "ratio_"
  ) |>
  mutate(
    percent_change = 100 * (ratio_2019 / ratio_2006 - 1)
  ) |>
  arrange(method, rank_group, scope)

print(
  racial_scope_comparison,
  n = Inf,
  width = Inf
)

# NCRP–NPS reporting discrepancies

#eligible states
state_year_flags <- readRDS(
  "data/processed/ncrp_state_year_flags.rds"
)

nps_eligible_states <- state_year_flags |>
  filter(
    year %in% c(2006, 2019),
    nps_screen == TRUE
  ) |>
  group_by(state) |>
  summarise(
    years = n_distinct(year),
    .groups = "drop"
  ) |>
  filter(years == 2) |>
  pull(state)

race_nps_states <- intersect(
  race_samples$endpoints_2006_2019,
  nps_eligible_states
)

joint_nps_states <- intersect(
  analytical_samples$endpoints_2006_2019,
  nps_eligible_states
)

print(race_nps_states)
print(joint_nps_states)

length(race_nps_states)
length(joint_nps_states)

# overall inequality
race_nps_comparison <- bind_rows(
  race_only_rates |>
    filter(
      state %in% race_samples$endpoints_2006_2019
    ) |>
    mutate(sample = "Primary"),

  race_only_rates |>
    filter(state %in% race_nps_states) |>
    mutate(sample = "NPS screen")
) |>
  filter(year %in% c(2006, 2019)) |>
  group_by(sample, year, race) |>
  summarise(
    n_states = n_distinct(state),
    rate = 100000 * sum(admissions) / sum(population),
    .groups = "drop"
  ) |>
  mutate(
    race = if_else(
      race == "Black, non-Hispanic",
      "Black",
      "White"
    )
  ) |>
  pivot_wider(
    names_from = race,
    values_from = rate
  ) |>
  mutate(ratio = Black / White) |>
  select(sample, n_states, year, ratio) |>
  pivot_wider(
    names_from = year,
    values_from = ratio,
    names_prefix = "ratio_"
  ) |>
  mutate(
    percent_change = 100 * (ratio_2019 / ratio_2006 - 1)
  )

print(race_nps_comparison, width = Inf)

# joint inequality
joint_nps_pooled <- bind_rows(
  rates_education_rank |>
    filter(
      state %in% analytical_samples$endpoints_2006_2019
    ) |>
    mutate(sample = "Primary"),

  rates_education_rank |>
    filter(state %in% joint_nps_states) |>
    mutate(sample = "NPS screen")
) |>
  filter(year %in% c(2006, 2019)) |>
  group_by(sample, year, method, race, rank_group) |>
  summarise(
    n_states = n_distinct(state),
    rate = 100000 * sum(admissions) / sum(population),
    .groups = "drop"
  ) |>
  mutate(
    race = if_else(
      race == "Black, non-Hispanic",
      "Black",
      "White"
    )
  )

joint_nps_comparison <- bind_rows(
  joint_nps_pooled |>
    pivot_wider(
      names_from = rank_group,
      values_from = rate
    ) |>
    mutate(
      ratio = lower / higher,
      comparison = paste("Educational inequality —", race)
    ) |>
    select(sample, n_states, method, year, comparison, ratio),

  joint_nps_pooled |>
    pivot_wider(
      names_from = race,
      values_from = rate
    ) |>
    mutate(
      ratio = Black / White,
      comparison = paste("Racial inequality —", rank_group)
    ) |>
    select(sample, n_states, method, year, comparison, ratio)
) |>
  pivot_wider(
    names_from = year,
    values_from = ratio,
    names_prefix = "ratio_"
  ) |>
  mutate(
    percent_change = 100 * (ratio_2019 / ratio_2006 - 1)
  ) |>
  arrange(method, comparison, sample)

print(joint_nps_comparison, n = Inf, width = Inf)

# checking different reference year cutoffs
reference_years <- c(2006, 2010, 2015, 2019)

reference_cutoffs_sensitivity <- population_joint |>
  filter(
    year %in% reference_years,
    race %in%
      c(
        "Black, non-Hispanic",
        "White, non-Hispanic"
      )
  ) |>
  group_by(year, race) |>
  summarise(
    cutoff = sum(population[education != "Any college"]) /
      sum(population),

    .groups = "drop"
  ) |>
  rename(reference_year = year)

print(reference_cutoffs_sensitivity, n = Inf)

# weights for each year
reference_weights <- population_joint |>
  filter(
    year %in% c(2006, 2019),
    race %in% reference_cutoffs_sensitivity$race
  ) |>
  group_by(year, race, education) |>
  summarise(
    population = sum(population),
    .groups = "drop"
  ) |>
  mutate(
    education_position = match(
      education,
      education_order
    )
  ) |>
  group_by(year, race) |>
  arrange(education_position, .by_group = TRUE) |>
  mutate(
    share = population / sum(population),
    cumulative_lower = cumsum(share) - share
  ) |>
  ungroup() |>
  inner_join(
    reference_cutoffs_sensitivity,
    by = "race",
    relationship = "many-to-many"
  ) |>
  mutate(
    lower = pmax(
      0,
      pmin(1, (cutoff - cumulative_lower) / share)
    ),
    higher = 1 - lower
  ) |>
  select(
    year,
    race,
    education,
    reference_year,
    lower,
    higher
  ) |>
  pivot_longer(
    cols = c(lower, higher),
    names_to = "rank_group",
    values_to = "weight"
  )

# recalculate standardized admissions rates
ncrp_adjusted <- readRDS(
  "data/processed/ncrp_adjusted.rds"
)

reference_counts <- ncrp_adjusted |>
  filter(
    state %in% analytical_samples$endpoints_2006_2019,
    year %in% c(2006, 2019),
    race %in% reference_cutoffs_sensitivity$race,
    education %in% education_order
  ) |>
  group_by(state, year, race, education) |>
  summarise(
    admissions = sum(
      admissions_joint_adjusted,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

reference_rates <- population_joint |>
  filter(
    state %in% analytical_samples$endpoints_2006_2019,
    year %in% c(2006, 2019),
    race %in% reference_cutoffs_sensitivity$race,
    education %in% education_order
  ) |>
  left_join(
    reference_counts,
    by = c("state", "year", "race", "education")
  ) |>
  mutate(
    admissions = replace_na(admissions, 0)
  ) |>
  inner_join(
    reference_weights,
    by = c("year", "race", "education"),
    relationship = "many-to-many"
  ) |>
  group_by(
    reference_year,
    year,
    race,
    rank_group
  ) |>
  summarise(
    admissions = sum(admissions * weight),
    population = sum(population * weight),
    rate = 100000 * admissions / population,
    .groups = "drop"
  )

# compare inequlaity across reference years
reference_comparison <- bind_rows(
  reference_rates |>
    select(reference_year, year, race, rank_group, rate) |>
    pivot_wider(
      names_from = rank_group,
      values_from = rate
    ) |>
    mutate(
      ratio = lower / higher,
      comparison = paste("Educational inequality —", race)
    ) |>
    select(reference_year, year, comparison, ratio),

  reference_rates |>
    mutate(
      race = if_else(
        race == "Black, non-Hispanic",
        "Black",
        "White"
      )
    ) |>
    select(reference_year, year, race, rank_group, rate) |>
    pivot_wider(
      names_from = race,
      values_from = rate
    ) |>
    mutate(
      ratio = Black / White,
      comparison = paste("Racial inequality —", rank_group)
    ) |>
    select(reference_year, year, comparison, ratio)
) |>
  pivot_wider(
    names_from = year,
    values_from = ratio,
    names_prefix = "ratio_"
  ) |>
  mutate(
    percent_change = 100 * (ratio_2019 / ratio_2006 - 1)
  ) |>
  arrange(comparison, reference_year)

print(reference_comparison, n = Inf, width = Inf)

# within state changes
reference_state_rates <- population_joint |>
  filter(
    state %in% analytical_samples$endpoints_2006_2019,
    year %in% c(2006, 2019),
    race %in% reference_cutoffs_sensitivity$race,
    education %in% education_order
  ) |>
  left_join(
    reference_counts,
    by = c("state", "year", "race", "education")
  ) |>
  mutate(
    admissions = replace_na(admissions, 0)
  ) |>
  inner_join(
    reference_weights,
    by = c("year", "race", "education"),
    relationship = "many-to-many"
  ) |>
  group_by(
    state,
    reference_year,
    year,
    race,
    rank_group
  ) |>
  summarise(
    admissions = sum(admissions * weight),
    population = sum(population * weight),
    rate = 100000 * admissions / population,
    .groups = "drop"
  )

# decomposition inputs
reference_inputs <- bind_rows(
  reference_state_rates |>
    mutate(
      comparison = paste("Educational inequality —", race),
      side = if_else(rank_group == "lower", "num", "den")
    ),

  reference_state_rates |>
    mutate(
      comparison = paste("Racial inequality —", rank_group),
      side = if_else(
        race == "Black, non-Hispanic",
        "num",
        "den"
      )
    )
) |>
  select(
    state,
    reference_year,
    year,
    comparison,
    side,
    admissions,
    population,
    rate
  ) |>
  pivot_wider(
    names_from = side,
    values_from = c(admissions, population, rate),
    names_glue = "{.value}_{side}"
  )

reference_decomposition <- reference_inputs |>
  group_by(reference_year, comparison) |>
  group_modify(
    \(.x, .y) {
      decompose_change(
        .x,
        start_year = 2006,
        end_year = 2019,
        intensity_type = "geometric"
      )
    }
  ) |>
  ungroup()

reference_decomposition |>
  select(
    reference_year,
    comparison,
    total_change,
    within_state,
    uneven_decarceration,
    population_geography
  ) |>
  arrange(comparison, reference_year) |>
  print(n = Inf, width = Inf)

# restricting population by age to 25+
ncrp_cells <- readRDS(
  "data/processed/ncrp_cells.rds"
)

age_quality <- ncrp_cells |>
  filter(year %in% c(2006, 2019)) |>
  group_by(state, year) |>
  summarise(
    age_coverage = sum(admissions[age %in% 1:5]) /
      sum(admissions),

    .groups = "drop"
  )

ncrp_25plus <- ncrp_cells |>
  filter(
    year %in% c(2006, 2019),
    age %in% 2:5
  ) |>
  group_by(state, year, offense, race, education) |>
  summarise(
    admissions = sum(admissions),
    .groups = "drop"
  )

population <- readRDS(
  "data/processed/population.rds"
)

population |>
  group_by(age_group) |>
  summarise(
    population = sum(population),
    .groups = "drop"
  ) |>
  print(n = Inf)

age_quality |>
  filter(
    state %in% analytical_samples$endpoints_2006_2019
  ) |>
  print(n = Inf)

state_fips_lookup <- tibble(
  STATEFIP = c(
    1,
    2,
    4,
    5,
    6,
    8,
    9,
    10,
    11,
    12,
    13,
    15,
    16,
    17,
    18,
    19,
    20,
    21,
    22,
    23,
    24,
    25,
    26,
    27,
    28,
    29,
    30,
    31,
    32,
    33,
    34,
    35,
    36,
    37,
    38,
    39,
    40,
    41,
    42,
    44,
    45,
    46,
    47,
    48,
    49,
    50,
    51,
    53,
    54,
    55,
    56
  ),
  state = c(
    toupper(state.name[1:8]),
    "DISTRICT OF COLUMBIA",
    toupper(state.name[9:50])
  )
)

population_age_base <- population |>
  filter(
    YEAR %in% c(2006, 2019),
    age_group != "Under 18",
    GQ != 3,
    HISPAN == 0,
    RACE %in% c(1, 2),
    EDUCD %in% 2:116
  ) |>
  transmute(
    STATEFIP = as.integer(STATEFIP),
    year = as.integer(YEAR),
    age_group,

    race = case_when(
      RACE == 1 ~ "White, non-Hispanic",
      RACE == 2 ~ "Black, non-Hispanic"
    ),

    education = case_when(
      EDUCD <= 61 ~ "<HS diploma/GED",
      EDUCD <= 64 ~ "HS diploma/GED",
      EDUCD >= 65 ~ "Any college"
    ),

    population
  ) |>
  inner_join(state_fips_lookup, by = "STATEFIP")

population_25plus <- population_age_base |>
  filter(
    age_group %in% c("25-39", "40-64", "65+")
  ) |>
  group_by(state, year, race, education) |>
  summarise(
    population = sum(population),
    .groups = "drop"
  )

# recalculate missing adjustments
age25_adjusted <- ncrp_25plus |>
  group_by(state, year, offense) |>
  mutate(
    race_reporting = sum(admissions[race != "Unknown"]) /
      sum(admissions),

    admissions_race_adjusted = case_when(
      race == "Unknown" ~ 0,
      race_reporting > 0 ~ admissions / race_reporting,
      TRUE ~ NA_real_
    )
  ) |>
  group_by(state, year, offense, race) |>
  mutate(
    education_reporting = sum(admissions[education != "Unknown"]) /
      sum(admissions),

    admissions_joint_adjusted = case_when(
      race == "Unknown" ~ 0,
      education == "Unknown" ~ 0,
      education_reporting > 0 ~
        admissions_race_adjusted / education_reporting,
      TRUE ~ NA_real_
    )
  ) |>
  ungroup()

# reporting quality checks
age25_race_quality <- age25_adjusted |>
  group_by(state, year) |>
  summarise(
    race_coverage = sum(admissions[race != "Unknown"]) /
      sum(admissions),

    allocation_ratio = sum(admissions_race_adjusted, na.rm = TRUE) /
      sum(admissions),

    .groups = "drop"
  ) |>
  filter(
    race_coverage >= 0.90,
    allocation_ratio >= 0.99
  ) |>
  semi_join(
    age_quality |> filter(age_coverage >= 0.95),
    by = c("state", "year")
  )

age25_joint_quality <- age25_adjusted |>
  filter(
    race %in%
      c(
        "Black, non-Hispanic",
        "White, non-Hispanic"
      )
  ) |>
  group_by(state, year, race) |>
  summarise(
    education_coverage = sum(admissions[education != "Unknown"]) /
      sum(admissions),

    allocation_ratio = sum(admissions_joint_adjusted, na.rm = TRUE) /
      sum(admissions_race_adjusted, na.rm = TRUE),

    .groups = "drop"
  ) |>
  filter(
    education_coverage >= 0.80,
    allocation_ratio >= 0.99
  ) |>
  group_by(state, year) |>
  summarise(
    n_races = n_distinct(race),
    .groups = "drop"
  ) |>
  filter(n_races == 2) |>
  semi_join(
    age25_race_quality,
    by = c("state", "year")
  )

#standardardize education
age25_cutoffs <- population_25plus |>
  filter(year == 2019) |>
  group_by(race) |>
  summarise(
    cutoff = sum(population[education != "Any college"]) /
      sum(population),

    .groups = "drop"
  )

age25_weights <- population_25plus |>
  group_by(year, race, education) |>
  summarise(
    population = sum(population),
    .groups = "drop"
  ) |>
  mutate(
    education_position = match(
      education,
      education_order
    )
  ) |>
  group_by(year, race) |>
  arrange(education_position, .by_group = TRUE) |>
  mutate(
    share = population / sum(population),
    cumulative_lower = cumsum(share) - share
  ) |>
  ungroup() |>
  left_join(age25_cutoffs, by = "race") |>
  mutate(
    standardized = pmax(
      0,
      pmin(1, (cutoff - cumulative_lower) / share)
    ),

    unstandardized = as.numeric(
      education != "Any college"
    )
  ) |>
  select(
    year,
    race,
    education,
    standardized,
    unstandardized
  ) |>
  pivot_longer(
    cols = c(standardized, unstandardized),
    names_to = "method",
    values_to = "lower"
  ) |>
  mutate(higher = 1 - lower) |>
  pivot_longer(
    cols = c(lower, higher),
    names_to = "rank_group",
    values_to = "weight"
  )

# find admission rates
age25_counts <- age25_adjusted |>
  filter(
    race %in% age25_cutoffs$race,
    education %in% education_order
  ) |>
  group_by(state, year, race, education) |>
  summarise(
    admissions = sum(
      admissions_joint_adjusted,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

age25_rates <- population_25plus |>
  filter(
    state %in% analytical_samples$endpoints_2006_2019
  ) |>
  semi_join(
    age25_joint_quality,
    by = c("state", "year")
  ) |>
  left_join(
    age25_counts,
    by = c("state", "year", "race", "education")
  ) |>
  mutate(admissions = replace_na(admissions, 0)) |>
  inner_join(
    age25_weights,
    by = c("year", "race", "education"),
    relationship = "many-to-many"
  ) |>
  group_by(state, year, race, method, rank_group) |>
  summarise(
    admissions = sum(admissions * weight),
    population = sum(population * weight),
    .groups = "drop"
  ) |>
  mutate(
    admission_rate = 100000 * admissions / population
  )

age25_states <- age25_rates |>
  group_by(state) |>
  summarise(
    n_groups = n_distinct(
      year,
      race,
      method,
      rank_group
    ),
    valid_rates = all(
      is.finite(admission_rate) &
        admission_rate > 0
    ),
    .groups = "drop"
  ) |>
  filter(n_groups == 16, valid_rates) |>
  pull(state)

# compare inequality trends
age_comparison_pooled <- bind_rows(
  rates_education_rank |>
    filter(
      state %in% age25_states,
      year %in% c(2006, 2019)
    ) |>
    mutate(age_scope = "18+"),

  age25_rates |>
    filter(state %in% age25_states) |>
    mutate(age_scope = "25+")
) |>
  group_by(age_scope, year, race, method, rank_group) |>
  summarise(
    rate = 100000 * sum(admissions) / sum(population),
    .groups = "drop"
  ) |>
  mutate(
    race = if_else(
      race == "Black, non-Hispanic",
      "Black",
      "White"
    )
  )

age_comparison <- bind_rows(
  age_comparison_pooled |>
    pivot_wider(
      names_from = rank_group,
      values_from = rate
    ) |>
    mutate(
      ratio = lower / higher,
      comparison = paste("Educational inequality —", race)
    ) |>
    select(age_scope, year, method, comparison, ratio),

  age_comparison_pooled |>
    pivot_wider(
      names_from = race,
      values_from = rate
    ) |>
    mutate(
      ratio = Black / White,
      comparison = paste("Racial inequality —", rank_group)
    ) |>
    select(age_scope, year, method, comparison, ratio)
) |>
  pivot_wider(
    names_from = year,
    values_from = ratio,
    names_prefix = "ratio_"
  ) |>
  mutate(
    percent_change = 100 * (ratio_2019 / ratio_2006 - 1)
  ) |>
  arrange(method, comparison, age_scope)

print(age25_states)
print(age25_cutoffs)

print(age_comparison, n = Inf, width = Inf)
