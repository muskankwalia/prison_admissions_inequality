library(tidyverse)

ncrp_adj <- readRDS(
  "data/processed/ncrp_adjusted.rds"
)

race_only_rates <- readRDS(
  "data/processed/race_only_rates.rds"
)

race_samples <- readRDS(
  "data/processed/race_samples.rds"
)

state_year_flags <- readRDS(
  "data/processed/ncrp_state_year_flags.rds"
)

offense_balanced_states <- state_year_flags |>
  filter(
    state %in% race_samples$balanced_2006_2019,
    year %in% 2006:2019,
    offense_screen == TRUE
  ) |>
  count(state, name = "years_available") |>
  filter(years_available == 14) |>
  pull(state)

# admission rate by offense
offense_counts <- ncrp_adj |>
  filter(
    state %in% offense_balanced_states,
    year %in% 2006:2019,
    race %in%
      c(
        "Black, non-Hispanic",
        "White, non-Hispanic"
      )
  ) |>
  group_by(state, year, race, offense) |>
  summarise(
    admissions = sum(
      admissions_race_adjusted,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

# pop denominators
offense_categories <- c(
  "Violent",
  "Property",
  "Drugs",
  "Public order",
  "Other",
  "Unknown"
)

offense_rates <- race_only_rates |>
  filter(
    state %in% offense_balanced_states,
    year %in% 2006:2019
  ) |>
  select(
    state,
    year,
    race,
    population,
    total_admissions = admissions
  ) |>
  cross_join(
    tibble(offense = offense_categories)
  ) |>
  left_join(
    offense_counts,
    by = c("state", "year", "race", "offense")
  ) |>
  mutate(
    admissions = coalesce(admissions, 0),
    admission_rate = admissions / population * 100000
  )

# pooled admission rate for each offense and racial group
offense_pooled <- offense_rates |>
  group_by(year, race, offense) |>
  summarise(
    admissions = sum(admissions),
    population = sum(population),
    admission_rate = admissions / population * 100000,
    .groups = "drop"
  )

# viz
ggplot(
  offense_pooled |>
    filter(offense != "Unknown"),
  aes(
    x = year,
    y = admission_rate,
    color = race
  )
) +
  geom_line(linewidth = 1) +
  facet_wrap(~offense) +
  labs(
    title = "Prison admission rates by race and offense",
    subtitle = "21-jurisdiction balanced panel, 2006–2019",
    x = NULL,
    y = "Admissions per 100,000 residents",
    color = "Race"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

# decompose
offense_endpoints <- offense_pooled |>
  filter(year %in% c(2006, 2019)) |>
  select(race, offense, year, admission_rate) |>
  pivot_wider(
    names_from = year,
    values_from = admission_rate,
    names_prefix = "rate_"
  ) |>
  group_by(race) |>
  mutate(
    total_start = sum(rate_2006),
    total_end = sum(rate_2019),

    log_mean = if_else(
      near(total_start, total_end),
      total_start,
      (total_end - total_start) /
        (log(total_end) - log(total_start))
    ),

    contribution = (rate_2019 - rate_2006) / log_mean
  ) |>
  ungroup()

# each offense's contribution to changing inequality
offense_decomposition <- offense_endpoints |>
  mutate(
    race = if_else(
      race == "Black, non-Hispanic",
      "Black",
      "White"
    )
  ) |>
  select(offense, race, contribution) |>
  pivot_wider(
    names_from = race,
    values_from = contribution
  ) |>
  mutate(
    net_contribution = Black - White,

    total_change = sum(net_contribution),

    percent_contribution = 100 * net_contribution / total_change
  ) |>
  arrange(net_contribution)

print(offense_decomposition, n = Inf, width = Inf)

# state level contributions to changes in drug inequality
drug_state_contributions <- offense_rates |>
  filter(
    offense == "Drugs",
    year %in% c(2006, 2019)
  ) |>
  group_by(year, race) |>
  mutate(
    population_weight = population / sum(population)
  ) |>
  ungroup() |>
  select(
    state,
    race,
    year,
    admission_rate,
    population_weight
  ) |>
  pivot_wider(
    names_from = year,
    values_from = c(admission_rate, population_weight),
    names_prefix = "y"
  ) |>
  left_join(
    offense_endpoints |>
      distinct(race, log_mean),
    by = "race"
  ) |>
  mutate(
    rate_effect = (admission_rate_y2019 - admission_rate_y2006) *
      (population_weight_y2019 + population_weight_y2006) /
      (2 * log_mean),

    population_effect = (population_weight_y2019 - population_weight_y2006) *
      (admission_rate_y2019 + admission_rate_y2006) /
      (2 * log_mean),

    direction = if_else(
      race == "Black, non-Hispanic",
      1,
      -1
    )
  ) |>
  group_by(state) |>
  summarise(
    rate_effect = sum(direction * rate_effect),
    population_effect = sum(direction * population_effect),
    .groups = "drop"
  ) |>
  mutate(
    net_contribution = rate_effect + population_effect,

    percent_contribution = 100 * net_contribution / sum(net_contribution)
  ) |>
  arrange(net_contribution)

print(drug_state_contributions, n = Inf, width = Inf)

# viz
ggplot(
  drug_state_contributions,
  aes(
    x = reorder(state, -net_contribution),
    y = net_contribution,
    fill = net_contribution < 0
  )
) +
  geom_col() +
  geom_hline(yintercept = 0) +
  coord_flip() +
  scale_fill_manual(
    values = c("TRUE" = "steelblue", "FALSE" = "firebrick"),
    guide = "none"
  ) +
  labs(
    title = "State contributions to changing drug-related racial inequality",
    subtitle = "21-jurisdiction sample, 2006–2019",
    x = NULL,
    y = "Contribution to change in log rate ratio"
  ) +
  theme_minimal()

# offense and education
analytical_samples <- readRDS(
  "data/processed/analytical_samples.rds"
)

education_offense_states <- state_year_flags |>
  filter(
    state %in% analytical_samples$endpoints_2006_2019,
    year %in% c(2006, 2019),
    offense_screen == TRUE
  ) |>
  count(state) |>
  filter(n == 2) |>
  pull(state)

# recreate the weights
pop_joint <- readRDS(
  "data/processed/population_joint.rds"
) |>
  filter(
    race %in%
      c(
        "Black, non-Hispanic",
        "White, non-Hispanic"
      )
  )

education_order <- c(
  "<HS diploma/GED",
  "HS diploma/GED",
  "Any college"
)

rank_weights_04 <- pop_joint |>
  group_by(year, race, education) |>
  summarise(
    population = sum(population),
    .groups = "drop"
  ) |>
  mutate(
    education_order = match(
      education,
      education_order
    )
  ) |>
  arrange(year, race, education_order) |>
  group_by(year, race) |>
  mutate(
    share = population / sum(population),
    upper = cumsum(share),
    lower = upper - share
  ) |>
  ungroup()

reference_cutoffs <- rank_weights_04 |>
  filter(
    year == 2019,
    education == "HS diploma/GED"
  ) |>
  select(race, cutoff = upper)

rank_weights_04 <- rank_weights_04 |>
  left_join(reference_cutoffs, by = "race") |>
  mutate(
    standardized_weight = pmin(
      1,
      pmax(0, (cutoff - lower) / share)
    ),

    unstandardized_weight = as.numeric(
      education != "Any college"
    )
  ) |>
  select(
    year,
    race,
    education,
    standardized_weight,
    unstandardized_weight
  )

# combine admissions and pop data
joint_offense_counts <- ncrp_adj |>
  filter(
    state %in% education_offense_states,
    year %in% c(2006, 2019),
    education %in% education_order,
    race %in%
      c(
        "Black, non-Hispanic",
        "White, non-Hispanic"
      )
  ) |>
  group_by(state, year, race, education, offense) |>
  summarise(
    admissions = sum(
      admissions_joint_adjusted,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

joint_offense_base <- pop_joint |>
  filter(
    state %in% education_offense_states,
    year %in% c(2006, 2019)
  ) |>
  left_join(
    rank_weights_04,
    by = c("year", "race", "education")
  ) |>
  cross_join(
    tibble(offense = offense_categories)
  ) |>
  left_join(
    joint_offense_counts,
    by = c(
      "state",
      "year",
      "race",
      "education",
      "offense"
    )
  ) |>
  mutate(
    admissions = coalesce(admissions, 0)
  )

# get rates
education_offense_pooled <- bind_rows(
  joint_offense_base |>
    mutate(
      method = "standardized",
      lower = standardized_weight
    ),

  joint_offense_base |>
    mutate(
      method = "unstandardized",
      lower = unstandardized_weight
    )
) |>
  mutate(higher = 1 - lower) |>
  pivot_longer(
    cols = c(lower, higher),
    names_to = "rank_group",
    values_to = "rank_weight"
  ) |>
  mutate(
    admissions = admissions * rank_weight,
    population = population * rank_weight
  ) |>
  group_by(method, year, race, rank_group, offense) |>
  summarise(
    admissions = sum(admissions),
    population = sum(population),
    admission_rate = admissions / population * 100000,
    .groups = "drop"
  )

# decompose inequality by offense
education_offense_decomposition <-
  education_offense_pooled |>
  select(
    method,
    race,
    rank_group,
    offense,
    year,
    admission_rate
  ) |>
  pivot_wider(
    names_from = year,
    values_from = admission_rate,
    names_prefix = "rate_"
  ) |>
  group_by(method, race, rank_group) |>
  mutate(
    total_start = sum(rate_2006),
    total_end = sum(rate_2019),

    log_mean = if_else(
      near(total_start, total_end),
      total_start,
      (total_end - total_start) /
        (log(total_end) - log(total_start))
    ),

    contribution = (rate_2019 - rate_2006) / log_mean
  ) |>
  ungroup() |>
  select(
    method,
    race,
    offense,
    rank_group,
    contribution
  ) |>
  pivot_wider(
    names_from = rank_group,
    values_from = contribution
  ) |>
  group_by(method, race) |>
  mutate(
    net_contribution = lower - higher,

    total_change = sum(net_contribution),

    percent_contribution = 100 * net_contribution / total_change
  ) |>
  ungroup()

education_offense_decomposition |>
  filter(offense == "Drugs") |>
  print(n = Inf, width = Inf)
