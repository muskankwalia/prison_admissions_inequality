library(tidyverse)

policy_dates <- tribble(
  ~state           , ~policy_year ,
  "TEXAS"          ,         2007 ,
  "NEW YORK"       ,         2009 ,
  "ILLINOIS"       ,         2010 ,
  "CALIFORNIA"     ,         2011 ,
  "NORTH CAROLINA" ,         2011
)

focus_states <- policy_dates$state

drug_cells <- readRDS(
  "data/processed/ncrp_cells.rds"
) |>
  filter(
    state %in% focus_states,
    year %in% 2006:2019,
    offense == "Drugs"
  ) |>
  mutate(
    admission_category = case_when(
      admission_type == 1 ~ "New court commitment",
      admission_type == 2 ~ "Parole return",
      admission_type == 3 ~ "Other",
      TRUE ~ "Unknown"
    )
  )

# reporting coverage
drug_type_quality <- drug_cells |>
  group_by(state, year) |>
  summarise(
    total_admissions = sum(admissions),

    race_coverage = sum(admissions[race != "Unknown"]) /
      total_admissions,

    type_coverage = sum(admissions[admission_category != "Unknown"]) /
      total_admissions,

    .groups = "drop"
  )

drug_type_quality |>
  group_by(state) |>
  summarise(
    min_race_coverage = min(race_coverage),
    min_type_coverage = min(type_coverage),
    median_type_coverage = median(type_coverage),
    .groups = "drop"
  )

# admission rates by admission types
drug_type_counts <- drug_cells |>
  filter(
    race %in%
      c(
        "Black, non-Hispanic",
        "White, non-Hispanic"
      )
  ) |>
  group_by(state, year, race, admission_category) |>
  summarise(
    admissions = sum(admissions),
    .groups = "drop"
  ) |>
  left_join(
    drug_type_quality |>
      select(state, year, race_coverage),
    by = c("state", "year")
  ) |>
  mutate(
    adjusted_admissions = admissions / race_coverage
  )

population_focus <- readRDS(
  "data/processed/population_joint.rds"
) |>
  filter(
    state %in% focus_states,
    year %in% 2006:2019,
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

drug_type_rates <- population_focus |>
  cross_join(
    tibble(
      admission_category = c(
        "New court commitment",
        "Parole return",
        "Other",
        "Unknown"
      )
    )
  ) |>
  left_join(
    drug_type_counts,
    by = c(
      "state",
      "year",
      "race",
      "admission_category"
    )
  ) |>
  mutate(
    adjusted_admissions = coalesce(adjusted_admissions, 0),

    admission_rate = adjusted_admissions / population * 100000
  )

# viz
ggplot(
  drug_type_rates |>
    filter(
      admission_category %in%
        c(
          "New court commitment",
          "Parole return"
        )
    ),
  aes(
    x = year,
    y = admission_rate,
    color = race
  )
) +
  geom_line(linewidth = 0.9) +
  geom_vline(
    data = policy_dates,
    aes(xintercept = policy_year),
    linetype = "dashed",
    color = "grey40"
  ) +
  facet_grid(
    state ~ admission_category,
    scales = "free_y"
  ) +
  labs(
    title = "Drug-related prison admissions around state reforms",
    subtitle = "Dashed lines indicate selected policy reform years",
    x = NULL,
    y = "Admissions per 100,000 residents",
    color = "Race"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

# change
drug_type_change <- drug_type_rates |>
  filter(year %in% c(2006, 2019)) |>
  select(
    state,
    race,
    admission_category,
    year,
    admission_rate
  ) |>
  pivot_wider(
    names_from = year,
    values_from = admission_rate,
    names_prefix = "rate_"
  ) |>
  mutate(
    change = rate_2019 - rate_2006
  ) |>
  group_by(state, race) |>
  mutate(
    total_change = sum(change),

    percent_contribution = if_else(
      near(total_change, 0),
      NA_real_,
      100 * change / total_change
    )
  ) |>
  ungroup()

drug_type_change |>
  filter(race == "Black, non-Hispanic") |>
  print(n = Inf, width = Inf)

# viz
ggplot(
  drug_type_change,
  aes(
    x = admission_category,
    y = change,
    fill = race
  )
) +
  geom_col(position = "dodge") +
  geom_hline(yintercept = 0) +
  coord_flip() +
  facet_wrap(~state) +
  labs(
    title = "Changing drug-related prison admissions",
    subtitle = "By race and admission type, 2006–2019",
    x = NULL,
    y = "Change in admissions per 100,000 residents",
    fill = "Race"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")
