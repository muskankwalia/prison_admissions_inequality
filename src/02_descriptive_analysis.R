library(tidyverse)

rates <- readRDS(
  "data/processed/rates_education_rank.rds"
)

# filter to main years
analysis_years <- 2006:2019

balanced_states <- rates |>
  filter(year %in% analysis_years) |>
  distinct(state, year) |>
  count(state, name = "years_available") |>
  filter(years_available == length(analysis_years)) |>
  pull(state)

initial_balanced_states <- balanced_states

# excluding North Carolina because of a suspected
# discontinuity in educational reporting from 2014

balanced_states <- setdiff(
  initial_balanced_states,
  "NORTH CAROLINA"
)

balanced_states

# pooled admissions rates
pooled_rates <- rates |>
  filter(
    state %in% balanced_states,
    year %in% analysis_years
  ) |>
  group_by(year, race, method, rank_group) |>
  summarise(
    admissions = sum(admissions),
    population = sum(population),
    .groups = "drop"
  ) |>
  mutate(
    admission_rate = admissions / population * 100000
  )

# viz
pooled_rates |>
  mutate(
    race_short = if_else(
      race == "Black, non-Hispanic",
      "Black",
      "White"
    )
  ) |>
  ggplot(
    aes(
      x = year,
      y = admission_rate,
      color = race_short,
      linetype = rank_group
    )
  ) +
  geom_line(linewidth = 1) +
  facet_wrap(~method) +
  scale_color_manual(
    values = c("Black" = "#2166AC", "White" = "#B2182B")
  ) +
  labs(
    title = "Trends in prison admission rates",
    subtitle = "Balanced panel of states, 2006–2019",
    x = NULL,
    y = "Admissions per 100,000 residents",
    color = "Race",
    linetype = "Educational group"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

# pooled educational inequality within racial groups
pooled_education_inequality <- pooled_rates |>
  mutate(
    rank_group = if_else(
      rank_group %in% c("low", "lower"),
      "lower",
      "higher"
    )
  ) |>
  select(year, race, method, rank_group, admission_rate) |>
  pivot_wider(
    names_from = rank_group,
    values_from = admission_rate
  ) |>
  mutate(
    inequality_ratio = lower / higher,
    comparison = case_when(
      race == "Black, non-Hispanic" ~ "Educational inequality — Black",
      race == "White, non-Hispanic" ~ "Educational inequality — White"
    )
  ) |>
  select(year, method, comparison, inequality_ratio)

# pooled racial inequality within education groups
pooled_race_inequality <- pooled_rates |>
  mutate(
    race = if_else(
      race == "Black, non-Hispanic",
      "black",
      "white"
    )
  ) |>
  select(year, race, method, rank_group, admission_rate) |>
  pivot_wider(
    names_from = race,
    values_from = admission_rate
  ) |>
  mutate(
    inequality_ratio = black / white,
    comparison = if_else(
      rank_group %in% c("low", "lower"),
      "Racial inequality — Lower education",
      "Racial inequality — Higher education"
    )
  ) |>
  select(year, method, comparison, inequality_ratio)

# viz
pooled_inequality <- bind_rows(
  pooled_education_inequality,
  pooled_race_inequality
)

pooled_inequality |>
  ggplot(
    aes(
      x = year,
      y = inequality_ratio,
      color = method
    )
  ) +
  geom_line(linewidth = 1) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "grey60"
  ) +
  facet_wrap(~comparison, ncol = 2) +
  scale_y_log10() +
  scale_color_manual(
    values = c(
      standardized = "#2166AC",
      unstandardized = "#999999"
    )
  ) +
  labs(
    title = "Changing racial and educational inequality",
    subtitle = "Eight-state balanced panel, 2006–2019",
    x = NULL,
    y = "Admission rate ratio (log scale)",
    color = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

# how much did inequality change from 2006-2019
pooled_inequality |>
  filter(year %in% c(2006, 2019)) |>
  pivot_wider(
    names_from = year,
    names_prefix = "ratio_",
    values_from = inequality_ratio
  ) |>
  mutate(
    absolute_change = ratio_2019 - ratio_2006,
    percent_change = (ratio_2019 / ratio_2006 - 1) * 100
  ) |>
  print(n = Inf, width = Inf)

# state level inequality
state_rates <- rates |>
  filter(
    state %in% balanced_states,
    year %in% analysis_years
  ) |>
  mutate(
    rank_group = if_else(
      rank_group %in% c("low", "lower"),
      "lower",
      "higher"
    )
  )

state_education_inequality <- state_rates |>
  select(
    state,
    year,
    race,
    method,
    rank_group,
    admission_rate
  ) |>
  pivot_wider(
    names_from = rank_group,
    values_from = admission_rate
  ) |>
  mutate(
    inequality_ratio = lower / higher,

    comparison = case_when(
      race == "Black, non-Hispanic" ~
        "Educational inequality — Black",
      race == "White, non-Hispanic" ~
        "Educational inequality — White"
    )
  ) |>
  select(
    state,
    year,
    method,
    comparison,
    inequality_ratio
  )

state_race_inequality <- state_rates |>
  mutate(
    race = if_else(
      race == "Black, non-Hispanic",
      "black",
      "white"
    )
  ) |>
  select(
    state,
    year,
    race,
    method,
    rank_group,
    admission_rate
  ) |>
  pivot_wider(
    names_from = race,
    values_from = admission_rate
  ) |>
  mutate(
    inequality_ratio = black / white,

    comparison = if_else(
      rank_group == "lower",
      "Racial inequality — Lower education",
      "Racial inequality — Higher education"
    )
  ) |>
  select(
    state,
    year,
    method,
    comparison,
    inequality_ratio
  )

state_inequality <- bind_rows(
  state_education_inequality,
  state_race_inequality
)

# viz
state_inequality |>
  filter(
    method == "standardized",
    is.finite(inequality_ratio),
    inequality_ratio > 0
  ) |>
  ggplot(
    aes(
      x = year,
      y = inequality_ratio,
      color = state
    )
  ) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~comparison, ncol = 2) +
  scale_y_log10() +
  labs(
    title = "Geographic variation in changing inequality",
    subtitle = "Standardized admission rates, 2006–2019",
    x = NULL,
    y = "Admission rate ratio (log scale)",
    color = "State"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

# state level changes
state_inequality_changes <- state_inequality |>
  filter(
    method == "standardized",
    year %in% c(2006, 2019)
  ) |>
  pivot_wider(
    names_from = year,
    names_prefix = "ratio_",
    values_from = inequality_ratio
  ) |>
  mutate(
    percent_change = (ratio_2019 / ratio_2006 - 1) * 100,

    log_change = log(ratio_2019) - log(ratio_2006)
  )

# viz of which states experienced largest changes
state_inequality_changes |>
  filter(is.finite(log_change)) |>
  ggplot(
    aes(
      x = log_change,
      y = state,
      fill = log_change > 0
    )
  ) +
  geom_col() +
  geom_vline(
    xintercept = 0,
    color = "grey40"
  ) +
  facet_wrap(~comparison, ncol = 2) +
  scale_fill_manual(
    values = c(
      "FALSE" = "#2166AC",
      "TRUE" = "#B2182B"
    ),
    guide = "none"
  ) +
  labs(
    title = "Changes in inequality by state",
    subtitle = "2006–2019, standardized estimates",
    x = "Change in log admission rate ratio",
    y = NULL
  ) +
  theme_minimal()

# some things looked odd so want to check educational reporting consistency
education_category_check <- readRDS(
  "data/processed/ncrp_adjusted.rds"
) |>
  filter(
    state %in% balanced_states,
    year %in% analysis_years
  ) |>
  group_by(state, year) |>
  summarise(
    total_admissions = sum(admissions),
    college_admissions = sum(
      admissions[education == "Any college"]
    ),
    unknown_education = sum(
      admissions[education == "Unknown"]
    ),
    college_share = college_admissions / total_admissions,
    missing_share = unknown_education / total_admissions,
    .groups = "drop"
  )

ggplot(
  education_category_check,
  aes(x = year, y = college_share)
) +
  geom_line(color = "steelblue", linewidth = 0.9) +
  geom_point(size = 1.5) +
  facet_wrap(~state) +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    title = "Educational composition of prison admissions",
    subtitle = "Checking consistency of educational reporting",
    x = NULL,
    y = "Proportion with any college"
  ) +
  theme_minimal()

# expand sample

eligible_state_years <- readRDS(
  "data/processed/rates_education_rank.rds"
) |>
  filter(
    method == "standardized",
    year %in% 2006:2019,
    race %in%
      c(
        "Black, non-Hispanic",
        "White, non-Hispanic"
      ),
    !(state == "NORTH CAROLINA" & year >= 2014)
  ) |>
  group_by(state, year) |>
  summarise(
    groups = n_distinct(race, rank_group),
    valid_rates = all(
      is.finite(admissions) &
        is.finite(population) &
        admissions > 0 &
        population > 0
    ),
    .groups = "drop"
  ) |>
  filter(
    groups == 4,
    valid_rates
  )

# selecting eligible states
get_eligible_states <- function(required_years) {
  eligible_state_years |>
    filter(year %in% required_years) |>
    group_by(state) |>
    summarise(
      years_available = n_distinct(year),
      .groups = "drop"
    ) |>
    filter(
      years_available == length(required_years)
    ) |>
    pull(state)
}

analytical_samples <- list(
  balanced_2006_2019 = get_eligible_states(2006:2019),

  endpoints_2006_2019 = get_eligible_states(
    c(2006, 2019)
  ),

  balanced_2010_2019 = get_eligible_states(2010:2019),

  endpoints_2010_2019 = get_eligible_states(
    c(2010, 2019)
  )
)

analytical_samples

# summarize
sample_summary <- tibble(
  sample = names(analytical_samples),
  n_states = lengths(analytical_samples),
  states = map_chr(
    analytical_samples,
    \(x) paste(x, collapse = ", ")
  )
)

print(sample_summary, width = Inf)

additional_states <- setdiff(
  unique(unlist(analytical_samples)),
  balanced_states
)

additional_education_check <- readRDS(
  "data/processed/ncrp_adjusted.rds"
) |>
  filter(
    state %in% additional_states,
    year %in% 2006:2019,
    race %in%
      c(
        "Black, non-Hispanic",
        "White, non-Hispanic"
      )
  ) |>
  group_by(state, year, race) |>
  summarise(
    total_admissions = sum(admissions),

    college_admissions = sum(
      admissions[education == "Any college"]
    ),

    unknown_education = sum(
      admissions[education == "Unknown"]
    ),

    college_share = college_admissions / total_admissions,

    education_coverage = 1 - unknown_education / total_admissions,

    .groups = "drop"
  )

ggplot(
  additional_education_check,
  aes(x = year, y = college_share, color = race)
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.5) +
  facet_wrap(~state) +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  labs(
    title = "Educational reporting in additional states",
    x = NULL,
    y = "Proportion of admissions with any college",
    color = "Race"
  ) +
  theme_minimal()

# sensitivity samples excluding states with sparse college-educated admission counts

analytical_samples$endpoints_2006_2019_sensitivity <-
  setdiff(
    analytical_samples$endpoints_2006_2019,
    "WYOMING"
  )

analytical_samples$endpoints_2010_2019_sensitivity <-
  setdiff(
    analytical_samples$endpoints_2010_2019,
    c("WYOMING", "NORTH DAKOTA")
  )

saveRDS(
  analytical_samples,
  "data/processed/analytical_samples.rds"
)

# -------------------------------------------------------------------------
# race only

ncrp_adj <- readRDS(
  "data/processed/ncrp_adjusted.rds"
)

race_flags <- readRDS(
  "data/processed/ncrp_state_year_flags.rds"
) |>
  select(state, year, race_screen)

race_allocation_check <- ncrp_adj |>
  group_by(state, year) |>
  summarise(
    original_admissions = sum(admissions),

    allocated_admissions = sum(
      admissions_race_adjusted,
      na.rm = TRUE
    ),

    allocation_ratio = allocated_admissions / original_admissions,

    .groups = "drop"
  )

# population denoms
population_race_only <- readRDS(
  "data/processed/population_joint.rds"
) |>
  filter(
    race %in%
      c(
        "Black, non-Hispanic",
        "White, non-Hispanic"
      )
  ) |>
  group_by(state, year, race) |>
  summarise(
    population = sum(population),
    .groups = "drop"
  )

# admission rates
race_only_rates <- ncrp_adj |>
  filter(
    year %in% 2006:2019,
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
    population_race_only,
    by = c("state", "year", "race")
  ) |>
  inner_join(
    race_flags,
    by = c("state", "year")
  ) |>
  inner_join(
    race_allocation_check |>
      select(state, year, allocation_ratio),
    by = c("state", "year")
  ) |>
  filter(
    race_screen == TRUE,
    allocation_ratio >= 0.99,
    admissions > 0,
    population > 0
  ) |>
  mutate(
    admission_rate = admissions / population * 100000
  )

# broader sample
eligible_race_years <- race_only_rates |>
  group_by(state, year) |>
  summarise(
    racial_groups = n_distinct(race),
    .groups = "drop"
  ) |>
  filter(racial_groups == 2)

get_race_states <- function(required_years) {
  eligible_race_years |>
    filter(year %in% required_years) |>
    count(state, name = "years_available") |>
    filter(years_available == length(required_years)) |>
    pull(state)
}

race_samples <- list(
  balanced_2006_2019 = get_race_states(2006:2019),

  endpoints_2006_2019 = get_race_states(
    c(2006, 2019)
  ),

  balanced_2010_2019 = get_race_states(2010:2019),

  endpoints_2010_2019 = get_race_states(
    c(2010, 2019)
  )
)

lengths(race_samples)

# racial inequality in this larger sample
race_only_pooled <- race_only_rates |>
  filter(
    state %in% race_samples$balanced_2006_2019
  ) |>
  group_by(year, race) |>
  summarise(
    admissions = sum(admissions),
    population = sum(population),
    admission_rate = admissions / population * 100000,
    .groups = "drop"
  ) |>
  mutate(
    race = if_else(
      race == "Black, non-Hispanic",
      "Black",
      "White"
    )
  ) |>
  select(year, race, admission_rate) |>
  pivot_wider(
    names_from = race,
    values_from = admission_rate
  ) |>
  mutate(
    race_ratio = Black / White
  )

print(race_only_pooled, n = Inf)

# viz
ggplot(
  race_only_pooled,
  aes(x = year, y = race_ratio)
) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue") +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "grey60"
  ) +
  labs(
    title = "Changing racial inequality in prison admissions",
    subtitle = "25-jurisdiction balanced panel, 2006–2019",
    x = NULL,
    y = "Black–White admission rate ratio"
  ) +
  theme_minimal()

# save
saveRDS(
  race_only_rates,
  "data/processed/race_only_rates.rds"
)

saveRDS(
  race_samples,
  "data/processed/race_samples.rds"
)
