library(tidyverse)

race_only_rates <- readRDS(
  "data/processed/race_only_rates.rds"
)

race_samples <- readRDS(
  "data/processed/race_samples.rds"
)

race_inputs <- race_only_rates |>
  mutate(
    group = if_else(
      race == "Black, non-Hispanic",
      "num",
      "den"
    )
  ) |>
  select(state, year, group, admissions, population) |>
  pivot_wider(
    names_from = group,
    values_from = c(admissions, population)
  ) |>
  mutate(
    rate_num = admissions_num / population_num * 100000,
    rate_den = admissions_den / population_den * 100000
  )

glimpse(race_inputs)

# decomposition function
decompose_change <- function(
  data,
  start_year,
  end_year,
  intensity_type = c("geometric", "arithmetic")
) {
  intensity_type <- match.arg(intensity_type)

  # Separate the two time periods

  early <- data |>
    filter(year == start_year) |>
    arrange(state)

  late <- data |>
    filter(year == end_year) |>
    arrange(state)

  # Verify identical jurisdictions and valid rates

  stopifnot(
    nrow(early) > 0,
    identical(early$state, late$state),
    !anyDuplicated(early$state),
    all(is.finite(early$rate_num)),
    all(is.finite(early$rate_den)),
    all(is.finite(late$rate_num)),
    all(is.finite(late$rate_den)),
    all(early$rate_num > 0),
    all(early$rate_den > 0),
    all(late$rate_num > 0),
    all(late$rate_den > 0)
  )

  # Construct decomposition components

  get_components <- function(d) {
    list(
      inequality = log(d$rate_num / d$rate_den),

      intensity = if (intensity_type == "geometric") {
        sqrt(d$rate_num * d$rate_den)
      } else {
        (d$rate_num + d$rate_den) / 2
      },

      weight_num = d$population_num / sum(d$population_num),

      weight_den = d$population_den / sum(d$population_den)
    )
  }

  a <- get_components(early)
  b <- get_components(late)

  # Evaluate counterfactual scenarios

  evaluate <- function(switched) {
    q <- if (switched[1]) b$inequality else a$inequality

    m <- if (switched[2]) b$intensity else a$intensity

    w_num <- if (switched[3]) b$weight_num else a$weight_num

    w_den <- if (switched[3]) b$weight_den else a$weight_den

    if (intensity_type == "geometric") {
      relative_num <- exp(q / 2)
      relative_den <- exp(-q / 2)
    } else {
      relative_num <- 2 * plogis(q)
      relative_den <- 2 * plogis(-q)
    }

    log(
      sum(w_num * m * relative_num) /
        sum(w_den * m * relative_den)
    )
  }

  # All six possible orders

  orders <- list(
    c(1, 2, 3),
    c(1, 3, 2),
    c(2, 1, 3),
    c(2, 3, 1),
    c(3, 1, 2),
    c(3, 2, 1)
  )

  contributions <- numeric(3)

  # Shapley decomposition

  for (order in orders) {
    switched <- rep(FALSE, 3)

    for (j in order) {
      before <- evaluate(switched)

      switched[j] <- TRUE

      after <- evaluate(switched)

      contributions[j] <- contributions[j] +
        (after - before) / length(orders)
    }
  }

  # Calculate total change

  log_start <- evaluate(rep(FALSE, 3))
  log_end <- evaluate(rep(TRUE, 3))

  total_change <- log_end - log_start

  # Return results

  tibble(
    n_jurisdictions = nrow(early),
    start_year = start_year,
    end_year = end_year,

    ratio_start = exp(log_start),
    ratio_end = exp(log_end),

    total_change = total_change,

    within_state = contributions[1],
    uneven_decarceration = contributions[2],
    population_geography = contributions[3],

    residual = total_change - sum(contributions)
  )
}

# running decomp on four race only samples
race_decomposition <- imap(
  race_samples,
  \(states, sample_name) {
    start_year <- if (str_detect(sample_name, "2006")) 2006 else 2010

    race_inputs |>
      filter(state %in% states) |>
      decompose_change(
        start_year = start_year,
        end_year = 2019
      ) |>
      mutate(
        sample = sample_name,
        .before = 1
      )
  }
) |>
  bind_rows()

# percentage of total observed change
race_decomposition <- race_decomposition |>
  mutate(
    within_pct = 100 * within_state / total_change,

    decarceration_pct = 100 * uneven_decarceration / total_change,

    geography_pct = 100 * population_geography / total_change
  )

print(race_decomposition, n = Inf, width = Inf)

# joint race education data
analytical_samples <- readRDS(
  "data/processed/analytical_samples.rds"
)

joint_rates <- readRDS(
  "data/processed/rates_education_rank.rds"
) |>
  filter(
    year %in% 2006:2019,
    race %in%
      c(
        "Black, non-Hispanic",
        "White, non-Hispanic"
      )
  ) |>
  mutate(
    rank_group = case_when(
      rank_group %in% c("low", "lower") ~ "lower",
      rank_group %in% c("high", "higher") ~ "higher"
    )
  )

# four comparisons
joint_inputs <- bind_rows(
  joint_rates |>
    filter(race == "Black, non-Hispanic") |>
    mutate(
      comparison = "Educational inequality — Black",
      group = if_else(
        rank_group == "lower",
        "num",
        "den"
      )
    ),

  joint_rates |>
    filter(race == "White, non-Hispanic") |>
    mutate(
      comparison = "Educational inequality — White",
      group = if_else(
        rank_group == "lower",
        "num",
        "den"
      )
    ),

  joint_rates |>
    filter(rank_group == "higher") |>
    mutate(
      comparison = "Racial inequality — Higher education",
      group = if_else(
        race == "Black, non-Hispanic",
        "num",
        "den"
      )
    ),

  joint_rates |>
    filter(rank_group == "lower") |>
    mutate(
      comparison = "Racial inequality — Lower education",
      group = if_else(
        race == "Black, non-Hispanic",
        "num",
        "den"
      )
    )
) |>
  select(
    state,
    year,
    method,
    comparison,
    group,
    admissions,
    population
  ) |>
  pivot_wider(
    names_from = group,
    values_from = c(admissions, population)
  ) |>
  mutate(
    rate_num = admissions_num / population_num * 100000,
    rate_den = admissions_den / population_den * 100000
  )

joint_decomposition <- imap(
  analytical_samples,
  \(states, sample_name) {
    start_year <- if (str_detect(sample_name, "2006")) 2006 else 2010

    joint_inputs |>
      filter(
        state %in% states,
        year %in% c(start_year, 2019)
      ) |>
      group_by(method, comparison) |>
      group_modify(
        \(.x, .y) {
          decompose_change(
            .x,
            start_year = start_year,
            end_year = 2019
          )
        }
      ) |>
      ungroup() |>
      mutate(
        sample = sample_name,
        .before = 1
      )
  }
) |>
  bind_rows() |>
  mutate(
    within_pct = 100 * within_state / total_change,

    decarceration_pct = 100 * uneven_decarceration / total_change,

    geography_pct = 100 * population_geography / total_change
  )

# standardized vs unstandardized
joint_decomposition |>
  filter(sample == "endpoints_2006_2019") |>
  select(
    method,
    comparison,
    ratio_start,
    ratio_end,
    total_change,
    within_state,
    uneven_decarceration,
    population_geography
  ) |>
  print(n = Inf, width = Inf)

# viz
joint_decomposition_plot <- joint_decomposition |>
  filter(sample == "endpoints_2006_2019") |>
  select(
    method,
    comparison,
    within_state,
    uneven_decarceration,
    population_geography
  ) |>
  pivot_longer(
    cols = c(
      within_state,
      uneven_decarceration,
      population_geography
    ),
    names_to = "component",
    values_to = "contribution"
  ) |>
  mutate(
    component = recode(
      component,
      within_state = "Within-state inequality",
      uneven_decarceration = "Uneven decarceration",
      population_geography = "Population geography"
    )
  )

ggplot(
  joint_decomposition_plot,
  aes(
    x = component,
    y = contribution,
    fill = method
  )
) +
  geom_col(position = "dodge") +
  geom_hline(yintercept = 0, color = "grey40") +
  coord_flip() +
  facet_wrap(
    ~comparison,
    ncol = 2,
    labeller = labeller(
      comparison = label_wrap_gen(width = 25)
    )
  ) +
  labs(
    title = "Decomposing changing admission inequality",
    subtitle = "11-jurisdiction sample, 2006–2019",
    x = NULL,
    y = "Contribution to change in log rate ratio",
    fill = "Method"
  ) +
  theme_minimal()


#--------------------------------------------------------------------
# alternative analysis
race_arithmetic <- imap(
  race_samples,
  \(states, sample_name) {
    start_year <- if (str_detect(sample_name, "2006")) 2006 else 2010

    race_inputs |>
      filter(state %in% states) |>
      decompose_change(
        start_year = start_year,
        end_year = 2019,
        intensity_type = "arithmetic"
      ) |>
      mutate(sample = sample_name, .before = 1)
  }
) |>
  bind_rows()

joint_arithmetic <- imap(
  analytical_samples,
  \(states, sample_name) {
    start_year <- if (str_detect(sample_name, "2006")) 2006 else 2010

    joint_inputs |>
      filter(
        state %in% states,
        year %in% c(start_year, 2019)
      ) |>
      group_by(method, comparison) |>
      group_modify(
        \(.x, .y) {
          decompose_change(
            .x,
            start_year = start_year,
            end_year = 2019,
            intensity_type = "arithmetic"
          )
        }
      ) |>
      ungroup() |>
      mutate(sample = sample_name, .before = 1)
  }
) |>
  bind_rows()

joint_intensity_comparison <- bind_rows(
  joint_decomposition |>
    mutate(intensity_type = "geometric"),

  joint_arithmetic |>
    mutate(intensity_type = "arithmetic")
) |>
  mutate(
    within_pct = 100 * within_state / total_change,

    decarceration_pct = 100 * uneven_decarceration / total_change,

    geography_pct = 100 * population_geography / total_change
  )

joint_intensity_comparison |>
  filter(
    sample == "endpoints_2006_2019",
    method == "standardized"
  ) |>
  select(
    comparison,
    intensity_type,
    within_pct,
    decarceration_pct,
    geography_pct,
    residual
  ) |>
  arrange(comparison, intensity_type) |>
  print(n = Inf, width = Inf)
