library(tidyverse)
library(lubridate)

# Load processed datasets

parties <- readRDS(
  "data/processed/parties_combined.rds"
)

injured <- readRDS(
  "data/processed/injured_combined.rds"
)

crashes <- readRDS(
  "data/processed/crashes_combined.rds"
) |>
  as_tibble()

# Extract pedestrian parties

pedestrian_parties <- parties |>
  filter(PartyType == "Pedestrian")

# Extract injured pedestrian records

pedestrian_injured <- injured |>
  filter(InjuredPersonType == "Pedestrian")

cat(
  "Pedestrian party records:",
  nrow(pedestrian_parties), "\n"
)

cat(
  "Injured pedestrian records:",
  nrow(pedestrian_injured), "\n"
)

# Check pedestrian party identifiers

pedestrian_parties |>
  summarise(
    total_records = n(),
    unique_party_ids = n_distinct(PartyId),
    unique_collision_ids = n_distinct(CollisionId),
    unique_join_keys = n_distinct(
      CollisionId,
      PartyNumber
    ),
    missing_party_number = sum(
      is.na(PartyNumber) | PartyNumber == ""
    )
  ) |>
  print(width = Inf)

# Identify repeated pedestrian party keys

party_duplicate_keys <- pedestrian_parties |>
  count(
    CollisionId,
    PartyNumber,
    name = "n_records"
  ) |>
  filter(n_records > 1)

cat(
  "Repeated pedestrian party keys:",
  nrow(party_duplicate_keys), "\n"
)

print(head(party_duplicate_keys, 20))

# Identify ambiguous injured pedestrian keys

injured_duplicate_keys <- pedestrian_injured |>
  count(
    CollisionId,
    PartyNumber,
    name = "n_records"
  ) |>
  filter(n_records > 1)

# Retain only unambiguous records for matching

pedestrian_injured_unique <- pedestrian_injured |>
  anti_join(
    injured_duplicate_keys,
    by = c("CollisionId", "PartyNumber")
  )

cat(
  "Ambiguous injured pedestrian keys:",
  nrow(injured_duplicate_keys), "\n"
)

cat(
  "Injured pedestrian records available for matching:",
  nrow(pedestrian_injured_unique), "\n"
)

# Define matching variables

join_keys <- c("CollisionId", "PartyNumber")

# Identify pedestrian parties with unique injured matches

matched_parties <- pedestrian_parties |>
  semi_join(
    pedestrian_injured_unique,
    by = join_keys
  )

# Identify pedestrian parties with ambiguous injured matches

ambiguous_parties <- pedestrian_parties |>
  semi_join(
    injured_duplicate_keys,
    by = join_keys
  )

# Identify pedestrian parties without any injured match

unmatched_parties <- pedestrian_parties |>
  anti_join(
    pedestrian_injured,
    by = join_keys
  )

# Identify injured pedestrian records without pedestrian party matches

unmatched_injured <- pedestrian_injured_unique |>
  anti_join(
    pedestrian_parties,
    by = join_keys
  )

# Summarise matching results

matching_summary <- tibble(
  total_pedestrian_parties = nrow(pedestrian_parties),
  matched_parties = nrow(matched_parties),
  ambiguous_parties = nrow(ambiguous_parties),
  unmatched_parties = nrow(unmatched_parties),
  unmatched_injured = nrow(unmatched_injured)
) |>
  mutate(
    pct_matched = 100 * matched_parties /
      total_pedestrian_parties
  )

print(matching_summary, width = Inf)

# Examine annual matching success

matching_by_year <- pedestrian_parties |>
  mutate(
    match_status = case_when(
      PartyId %in% matched_parties$PartyId ~ "Matched",
      PartyId %in% ambiguous_parties$PartyId ~ "Ambiguous",
      TRUE ~ "Unmatched"
    )
  ) |>
  group_by(source_year) |>
  summarise(
    total_pedestrians = n(),
    matched = sum(match_status == "Matched"),
    ambiguous = sum(match_status == "Ambiguous"),
    unmatched = sum(match_status == "Unmatched"),
    pct_matched = 100 * matched / total_pedestrians,
    .groups = "drop"
  )

print(matching_by_year, n = Inf, width = Inf)

# Examine crash dataset structure

print(names(crashes))

cat(
  "Total crash records:",
  nrow(crashes), "\n"
)

# Examine unmatched injured pedestrians

unmatched_injured |>
  select(
    source_year,
    CollisionId,
    PartyNumber,
    StatedAge,
    ExtentOfInjuryCode
  ) |>
  print(n = Inf, width = Inf)

# Prepare injured pedestrian information for joining

injured_for_join <- pedestrian_injured_unique |>
  transmute(
    CollisionId,
    PartyNumber,
    injured_id = InjuredWitPassId,
    injured_source_year = source_year,
    age_injured_raw = StatedAge,
    gender_injured = `Gender Desc`,
    race_injured = `Race Desc`,
    injury_code = ExtentOfInjuryCode
  )

# Rename demographic variables from Parties

parties_for_join <- pedestrian_parties |>
  rename(
    age_parties_raw = StatedAge,
    gender_parties = GenderDescription,
    race_parties = RaceDesc
  )

# Join pedestrian information

pedestrians <- parties_for_join |>
  left_join(
    injured_for_join,
    by = c("CollisionId", "PartyNumber"),
    relationship = "one-to-one",
    na_matches = "never"
  )

cat(
  "Pedestrian records after joining:",
  nrow(pedestrians), "\n"
)

stopifnot(
  nrow(pedestrians) == nrow(pedestrian_parties)
)

pedestrians <- pedestrians |>
  mutate(
    match_status = case_when(
      PartyId %in% ambiguous_parties$PartyId ~ "Ambiguous",
      !is.na(injured_id) ~ "Matched",
      TRUE ~ "Unmatched"
    )
  )

pedestrians |>
  count(match_status) |>
  print()

pedestrians |>
  filter(match_status == "Matched") |>
  summarise(
    matched_records = n(),
    year_mismatches = sum(
      source_year != injured_source_year
    )
  ) |>
  print()

# Convert recorded ages to numeric

pedestrians <- pedestrians |>
  mutate(
    age_parties = suppressWarnings(
      as.numeric(age_parties_raw)
    ),
    age_injured = suppressWarnings(
      as.numeric(age_injured_raw)
    )
  ) |>
  mutate(
    age_parties = if_else(
      between(age_parties, 0, 120),
      age_parties,
      NA_real_
    ),
    age_injured = if_else(
      between(age_injured, 0, 120),
      age_injured,
      NA_real_
    )
  )

pedestrians <- pedestrians |>
  mutate(
    age_status = case_when(
      is.na(age_parties) & is.na(age_injured) ~
        "Both missing",
      !is.na(age_parties) & is.na(age_injured) ~
        "Parties only",
      is.na(age_parties) & !is.na(age_injured) ~
        "Injured only",
      age_parties == age_injured ~
        "Both agree",
      TRUE ~ "Age conflict"
    )
  )

age_comparison <- pedestrians |>
  count(age_status, name = "n_pedestrians") |>
  mutate(
    percentage = 100 * n_pedestrians /
      sum(n_pedestrians)
  )

print(age_comparison, width = Inf)
# Examine conflicting age values

age_conflicts <- pedestrians |>
  filter(age_status == "Age conflict") |>
  mutate(
    age_difference = age_injured - age_parties,
    absolute_difference = abs(age_difference)
  )

cat(
  "Pedestrians with conflicting ages:",
  nrow(age_conflicts), "\n"
)

age_conflicts |>
  select(
    source_year,
    CollisionId,
    PartyNumber,
    age_parties,
    age_injured,
    age_difference,
    gender_parties,
    gender_injured
  ) |>
  print(n = 30, width = Inf)

age_conflicts |>
  count(absolute_difference, sort = TRUE) |>
  print(n = Inf)

# Summarise

age_conflicts |>
  summarise(
    total_conflicts = n(),
    difference_one_year = sum(
      absolute_difference == 1
    ),
    difference_two_years = sum(
      absolute_difference == 2
    ),
    difference_over_two_years = sum(
      absolute_difference > 2
    ),
    difference_over_ten_years = sum(
      absolute_difference > 10
    )
  ) |>
  print(width = Inf)
# potential age recovery

age_recovery_summary <- pedestrians |>
  summarise(
    total_pedestrians = n(),
    original_known_age = sum(
      !is.na(age_parties)
    ),
    original_missing_age = sum(
      is.na(age_parties)
    ),
    recovered_age = sum(
      age_status == "Injured only"
    ),
    potential_known_age = sum(
      age_status %in% c(
        "Parties only",
        "Injured only",
        "Both agree"
      )
    ),
    conflicting_age = sum(
      age_status == "Age conflict"
    ),
    remaining_missing_age = sum(
      age_status == "Both missing"
    )
  ) |>
  mutate(
    original_pct_missing =
      100 * original_missing_age / total_pedestrians,
    potential_pct_usable =
      100 * potential_known_age / total_pedestrians,
    remaining_pct_missing =
      100 * remaining_missing_age / total_pedestrians,
    unresolved_pct =
      100 * (remaining_missing_age + conflicting_age) /
      total_pedestrians
  )

print(age_recovery_summary, width = Inf)
# age recovery across years
age_recovery_by_year <- pedestrians |>
  group_by(source_year) |>
  summarise(
    total_pedestrians = n(),
    original_missing = sum(
      is.na(age_parties)
    ),
    recovered_age = sum(
      age_status == "Injured only"
    ),
    remaining_missing = sum(
      age_status == "Both missing"
    ),
    conflicting_age = sum(
      age_status == "Age conflict"
    ),
    .groups = "drop"
  ) |>
  mutate(
    original_pct_missing =
      100 * original_missing / total_pedestrians,
    remaining_pct_missing =
      100 * remaining_missing / total_pedestrians,
    unresolved_pct =
      100 * (remaining_missing + conflicting_age) /
      total_pedestrians
  )

print(age_recovery_by_year, n = Inf, width = Inf)
# Validate crash identifiers
crashes |>
  summarise(
    total_crashes = n(),
    unique_collision_ids = n_distinct(
      collision_id,
      na.rm = TRUE
    ),
    missing_collision_ids = sum(
      is.na(collision_id) |
        as.character(collision_id) == ""
    ),
    missing_crash_dates = sum(
      is.na(crash_date)
    ),
    missing_crash_times = sum(
      is.na(crash_date_time)
    )
  ) |>
  print(width = Inf)

crash_duplicate_keys <- crashes |>
  count(collision_id, name = "n_records") |>
  filter(n_records > 1)

cat(
  "Repeated crash identifiers:",
  nrow(crash_duplicate_keys), "\n"
)

print(head(crash_duplicate_keys, 20))
# Prepare crash identifiers for matching

crash_keys <- crashes |>
  transmute(
    CollisionId = as.character(collision_id)
  ) |>
  filter(
    !is.na(CollisionId),
    CollisionId != ""
  ) |>
  distinct()

# Identify pedestrians without matching crash records

pedestrians_without_crash <- pedestrians |>
  anti_join(
    crash_keys,
    by = "CollisionId"
  )

cat(
  "Pedestrians without matching crash records:",
  nrow(pedestrians_without_crash), "\n"
)

pedestrians_without_crash |>
  count(source_year) |>
  print(n = Inf)

# Examine whether one-year discrepancies tend to occur in a particular direction

age_conflicts |>
  filter(absolute_difference == 1) |>
  count(
    source_year,
    age_difference
  ) |>
  print(n = Inf, width = Inf)

# Examine demographic agreement between matched records

pedestrians |>
  filter(
    match_status == "Matched",
    !is.na(gender_parties),
    !is.na(gender_injured)
  ) |>
  group_by(age_status) |>
  summarise(
    comparable_records = n(),
    gender_agreement = sum(
      gender_parties == gender_injured
    ),
    gender_disagreement = sum(
      gender_parties != gender_injured
    ),
    pct_agreement = 100 * gender_agreement /
      comparable_records,
    .groups = "drop"
  ) |>
  print(n = Inf, width = Inf)

# Select final pedestrian ages using documented rules

pedestrians <- pedestrians |>
  mutate(
    age_conflict = age_status == "Age conflict",

    age_difference = age_injured - age_parties,

    absolute_age_difference = abs(age_difference),

    age_final = case_when(
      age_status == "Both agree" ~ age_injured,

      age_status == "Injured only" ~ age_injured,

      age_status == "Parties only" ~ age_parties,

      age_status == "Age conflict" &
        absolute_age_difference == 1 ~ age_injured,

      TRUE ~ NA_real_
    ),

    age_source = case_when(
      age_status == "Both agree" ~ "Both agree",

      age_status == "Injured only" ~ "Injured",

      age_status == "Parties only" ~ "Parties",

      age_status == "Age conflict" &
        absolute_age_difference == 1 ~
        "Injured - minor conflict",

      age_status == "Age conflict" ~
        "Unresolved conflict",

      TRUE ~ "Missing"
    )
  )

# Summarise final age sources

final_age_sources <- pedestrians |>
  count(age_source, name = "n_pedestrians") |>
  mutate(
    percentage = 100 * n_pedestrians /
      sum(n_pedestrians)
  )

print(final_age_sources, width = Inf)

# Calculate final age completeness

final_age_summary <- pedestrians |>
  summarise(
    total_pedestrians = n(),
    known_age = sum(!is.na(age_final)),
    missing_age = sum(is.na(age_final)),
    pct_known_age = 100 * mean(!is.na(age_final)),
    pct_missing_age = 100 * mean(is.na(age_final))
  )

print(final_age_summary, width = Inf)

# Compare final age completeness across years

final_age_by_year <- pedestrians |>
  group_by(source_year) |>
  summarise(
    total_pedestrians = n(),
    original_missing = sum(is.na(age_parties)),
    final_missing = sum(is.na(age_final)),
    original_pct_missing =
      100 * mean(is.na(age_parties)),
    final_pct_missing =
      100 * mean(is.na(age_final)),
    .groups = "drop"
  )

print(final_age_by_year, n = Inf, width = Inf)

# Define pedestrian age groups

pedestrians <- pedestrians |>
  mutate(
    age_group = cut(
      age_final,
      breaks = c(0, 5, 13, 18, 25, 45, 65, Inf),
      labels = c(
        "0-4",
        "5-12",
        "13-17",
        "18-24",
        "25-44",
        "45-64",
        "65+"
      ),
      right = FALSE
    )
  )
# Examine pedestrian age distribution

pedestrians |>
  count(age_group, name = "n_pedestrians") |>
  mutate(
    percentage = 100 * n_pedestrians /
      sum(n_pedestrians)
  ) |>
  print(n = Inf, width = Inf)

# Prepare crash-level information for joining

crashes_for_join <- crashes |>
  transmute(
    CollisionId = as.character(collision_id),
    crash_source_year = source_year,
    crash_date,
    crash_date_time,
    year,
    month,
    month_name,
    city_name,
    county_code,
    collision_type_description,
    motor_vehicle_involved_with_desc,
    number_injured,
    number_killed,
    lighting_description,
    weather_1,
    weather_2,
    latitude,
    longitude,
    matched_crash = TRUE
  )

# Attach crash-level information to pedestrian records

pedestrians <- pedestrians |>
  left_join(
    crashes_for_join,
    by = "CollisionId",
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  mutate(
    matched_crash = coalesce(matched_crash, FALSE)
  )

stopifnot(
  nrow(pedestrians) == nrow(pedestrian_parties)
)

stopifnot(
  n_distinct(pedestrians$PartyId) == nrow(pedestrians)
)
# Validate pedestrian-to-crash matching

crash_matching_summary <- pedestrians |>
  summarise(
    total_pedestrians = n(),
    matched_crashes = sum(matched_crash),
    unmatched_crashes = sum(!matched_crash),
    pct_matched = 100 * mean(matched_crash),

    known_age_and_date = sum(
      !is.na(age_final) & !is.na(crash_date)
    )
  )

print(crash_matching_summary, width = Inf)
# Check year agreement across datasets

pedestrians |>
  filter(matched_crash) |>
  summarise(
    source_year_mismatches = sum(
      source_year != crash_source_year,
      na.rm = TRUE
    ),

    crash_year_mismatches = sum(
      source_year != year,
      na.rm = TRUE
    )
  ) |>
  print(width = Inf)
# Create temporal variables for pedestrian analysis

pedestrians <- pedestrians |>
  mutate(
    day = day(crash_date),

    weekday = wday(
      crash_date,
      label = TRUE,
      abbr = TRUE
    ),

    hour = hour(crash_date_time),

    october = month == 10,

    halloween = month == 10 & day == 31,

    time_period = case_when(
      is.na(hour) ~ NA_character_,
      hour >= 18 | hour < 6 ~ "Nighttime",
      TRUE ~ "Daytime"
    ),

    under_18 = age_final < 18
  )
pedestrians |>
  count(october, halloween) |>
  print()

pedestrians |>
  count(time_period) |>
  print()

pedestrians |>
  count(lighting_description, sort = TRUE) |>
  print(n = Inf)

# match historical and newer injury classifications

pedestrians <- pedestrians |>
  mutate(
    injury_severity = case_when(
      injury_code == "Fatal" ~ "Fatal",

      injury_code %in% c(
        "SevereInactive",
        "SuspectSerious"
      ) ~ "Serious",

      injury_code %in% c(
        "OtherVisibleInactive",
        "SuspectMinor"
      ) ~ "Minor",

      injury_code %in% c(
        "ComplaintOfPainInactive",
        "PossibleInjury"
      ) ~ "Possible",

      TRUE ~ NA_character_
    ),

    injury_severity = factor(
      injury_severity,
      levels = c(
        "Possible",
        "Minor",
        "Serious",
        "Fatal"
      ),
      ordered = TRUE
    )
  )
pedestrians |>
  count(injury_code, injury_severity) |>
  print(n = Inf, width = Inf)

pedestrians |>
  count(match_status, injury_severity) |>
  print(n = Inf, width = Inf)
# Examine age missingness by month

age_missing_by_month <- pedestrians |>
  filter(
    matched_crash,
    between(year, 2016, 2025)
  ) |>
  group_by(month, month_name) |>
  summarise(
    total_pedestrians = n(),
    known_age = sum(!is.na(age_final)),
    missing_age = sum(is.na(age_final)),
    pct_missing_age = 100 * mean(is.na(age_final)),
    .groups = "drop"
  ) |>
  arrange(month)

print(age_missing_by_month, n = Inf, width = Inf)
# Examine age missingness on Halloween

age_missing_halloween <- pedestrians |>
  filter(
    matched_crash,
    between(year, 2016, 2025),
    october
  ) |>
  group_by(halloween) |>
  summarise(
    total_pedestrians = n(),
    known_age = sum(!is.na(age_final)),
    missing_age = sum(is.na(age_final)),
    pct_missing_age = 100 * mean(is.na(age_final)),
    .groups = "drop"
  )

print(age_missing_halloween, width = Inf)

# Save pedestrian matching and age recovery summaries

write_csv(
  matching_summary,
  "outputs/tables/pedestrian-matching-summary.csv"
)

write_csv(
  matching_by_year,
  "outputs/tables/pedestrian-matching-by-year.csv"
)

write_csv(
  age_comparison,
  "outputs/tables/pedestrian-age-comparison.csv"
)

write_csv(
  age_recovery_by_year,
  "outputs/tables/pedestrian-age-recovery-by-year.csv"
)

write_csv(
  final_age_sources,
  "outputs/tables/pedestrian-final-age-sources.csv"
)

write_csv(
  final_age_summary,
  "outputs/tables/pedestrian-final-age-summary.csv"
)

write_csv(
  final_age_by_year,
  "outputs/tables/pedestrian-final-age-by-year.csv"
)

# Save final pedestrian-level dataset

saveRDS(
  pedestrians,
  "data/processed/pedestrians_combined.rds"
)

# Save final validation summaries

write_csv(
  crash_matching_summary,
  "outputs/tables/pedestrian-crash-matching.csv"
)

write_csv(
  age_missing_by_month,
  "outputs/tables/pedestrian-age-missing-by-month.csv"
)

write_csv(
  age_missing_halloween,
  "outputs/tables/pedestrian-age-missing-halloween.csv"
)
