library(tidyverse)
library(lubridate)
library(scales)

# Load pedestrian-level dataset

pedestrians <- readRDS(
  "data/processed/pedestrians_combined.rds"
)

# Restrict analysis to the study period

pedestrians <- pedestrians |>
  filter(
    matched_crash,
    between(year, 2016, 2025)
  )

# Create subset with known ages

pedestrians_known_age <- pedestrians |>
  filter(!is.na(age_final))

cat("Total pedestrians:", nrow(pedestrians), "\n")

cat(
  "Pedestrians with known ages:",
  nrow(pedestrians_known_age), "\n"
)

# Overall age summary

overall_age_summary <- pedestrians_known_age |>
  summarise(
    total_pedestrians = n(),
    mean_age = mean(age_final),
    median_age = median(age_final),
    sd_age = sd(age_final),
    minimum_age = min(age_final),
    maximum_age = max(age_final),
    under_18 = sum(age_final < 18),
    pct_under_18 = 100 * mean(age_final < 18)
  )

print(overall_age_summary, width = Inf)

# Overall age group distribution

overall_age_groups <- pedestrians_known_age |>
  count(age_group, name = "n_pedestrians") |>
  mutate(
    percentage = 100 * n_pedestrians /
      sum(n_pedestrians)
  )

print(overall_age_groups, n = Inf)

# Monthly pedestrian counts by age group

monthly_age_groups <- pedestrians_known_age |>
  count(
    month,
    month_name,
    age_group,
    name = "n_pedestrians"
  ) |>
  group_by(month) |>
  mutate(
    total_known_age = sum(n_pedestrians),
    percentage = 100 * n_pedestrians /
      total_known_age
  ) |>
  ungroup() |>
  arrange(month, age_group)

print(monthly_age_groups, n = Inf)

# Compare age composition in October and other months

october_age_groups <- pedestrians_known_age |>
  count(
    october,
    age_group,
    name = "n_pedestrians"
  ) |>
  group_by(october) |>
  mutate(
    percentage = 100 * n_pedestrians /
      sum(n_pedestrians)
  ) |>
  ungroup()

print(october_age_groups, n = Inf)

# Compare Halloween and other October dates by age group

halloween_age_groups <- pedestrians_known_age |>
  filter(october) |>
  count(
    halloween,
    age_group,
    name = "n_pedestrians"
  ) |>
  complete(
    halloween,
    age_group,
    fill = list(n_pedestrians = 0)
  ) |>
  group_by(halloween) |>
  mutate(
    percentage = 100 * n_pedestrians /
      sum(n_pedestrians),

    n_days = if_else(halloween, 10, 300),

    avg_daily_pedestrians = n_pedestrians / n_days
  ) |>
  ungroup()

print(halloween_age_groups, n = Inf, width = Inf)

# Calculate Halloween differences by age group

halloween_age_comparison <- halloween_age_groups |>
  mutate(
    period = if_else(
      halloween,
      "halloween",
      "other_october"
    )
  ) |>
  select(
    age_group,
    period,
    avg_daily_pedestrians
  ) |>
  pivot_wider(
    names_from = period,
    values_from = avg_daily_pedestrians
  ) |>
  mutate(
    absolute_difference =
      halloween - other_october,

    percent_difference = if_else(
      other_october > 0,
      100 * absolute_difference / other_october,
      NA_real_
    )
  )

print(halloween_age_comparison, n = Inf, width = Inf)

# Save

write_csv(
  overall_age_summary,
  "outputs/tables/pedestrian-overall-age-summary.csv"
)

write_csv(
  overall_age_groups,
  "outputs/tables/pedestrian-overall-age-groups.csv"
)

write_csv(
  monthly_age_groups,
  "outputs/tables/pedestrian-monthly-age-groups.csv"
)

write_csv(
  october_age_groups,
  "outputs/tables/pedestrian-october-age-groups.csv"
)

write_csv(
  halloween_age_groups,
  "outputs/tables/pedestrian-halloween-age-groups.csv"
)

write_csv(
  halloween_age_comparison,
  "outputs/tables/pedestrian-halloween-age-comparison.csv"
)

# Compare children and adults on Halloween

halloween_child_adult <- pedestrians_known_age |>
  filter(october) |>
  mutate(
    age_category = if_else(
      age_final < 18,
      "Under 18",
      "18 and older"
    )
  ) |>
  count(
    halloween,
    age_category,
    name = "n_pedestrians"
  ) |>
  group_by(halloween) |>
  mutate(
    percentage = 100 * n_pedestrians /
      sum(n_pedestrians),
    n_days = if_else(halloween, 10, 300),
    avg_daily_pedestrians = n_pedestrians / n_days
  ) |>
  ungroup()

print(halloween_child_adult, n = Inf, width = Inf)

write_csv(
  halloween_child_adult,
  "outputs/tables/pedestrian-halloween-child-adult.csv"
)
