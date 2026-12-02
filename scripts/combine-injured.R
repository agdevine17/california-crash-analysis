library(tidyverse)

injured_files <- list.files(
  "data/raw/injuredwitnesspassengers",
  pattern = "\\.csv$",
  full.names = TRUE
)

print(injured_files)
print(length(injured_files))

# column names across years

injured_columns <- map(
  injured_files,
  function(file) {
    names(
      read_csv(
        file,
        n_max = 0,
        show_col_types = FALSE
      )
    )
  }
)

names(injured_columns) <- basename(injured_files)

# Number of columns in each dataset

print(map_int(injured_columns, length))

# Columns present in every year

common_columns <- reduce(
  injured_columns,
  intersect
)

print(common_columns)

# Identify inconsistent columns

different_columns <- map(
  injured_columns,
  function(cols) {
    setdiff(cols, common_columns)
  }
)

print(different_columns)

# Select relevant columns

selected_columns <- c(
  "CollisionId",
  "InjuredWitPassId",
  "PartyNumber",
  "StatedAge",
  "Gender Desc",
  "Race Desc",
  "IsWitnessOnly",
  "IsPassengerOnly",
  "ExtentOfInjuryCode",
  "InjuredPersonType",
  "SafetyEquipmentDescription"
)

# Import and combine annual datasets

injured <- map_dfr(
  injured_files,
  function(file) {
    read_csv(
      file,
      col_select = all_of(selected_columns),
      col_types = cols(.default = col_character()),
      show_col_types = FALSE
    ) |>
      mutate(
        source_year = as.integer(
          str_extract(basename(file), "\\d{4}")
        )
      )
  }
)

# Check combined dataset

glimpse(injured)

cat("Total records:", nrow(injured), "\n")
# Check annual record counts

injured |>
  count(source_year, name = "total_records") |>
  print(n = Inf)
# Examine types of individuals

injured |>
  count(InjuredPersonType, sort = TRUE) |>
  print(n = Inf)
# identifiers

injured |>
  summarise(
    total_records = n(),
    missing_individual_id = sum(
      is.na(InjuredWitPassId) | InjuredWitPassId == ""
    ),
    missing_collision_id = sum(
      is.na(CollisionId) | CollisionId == ""
    ),
    missing_party_number = sum(
      is.na(PartyNumber) | PartyNumber == ""
    ),
    unique_individual_ids = n_distinct(
      InjuredWitPassId,
      na.rm = TRUE
    ),
    unique_collision_ids = n_distinct(
      CollisionId,
      na.rm = TRUE
    )
  ) |>
  print(width = Inf)
# Examine recorded ages

injured |>
  count(StatedAge, sort = TRUE) |>
  print(n = Inf)

injured |>
  filter(
    !is.na(StatedAge),
    StatedAge != "",
    is.na(suppressWarnings(as.numeric(StatedAge)))
  ) |>
  count(StatedAge, sort = TRUE) |>
  print(n = Inf)
# age distribution

injured |>
  mutate(
    age_numeric = suppressWarnings(
      as.numeric(StatedAge)
    )
  ) |>
  summarise(
    minimum_age = min(age_numeric, na.rm = TRUE),
    maximum_age = max(age_numeric, na.rm = TRUE),
    mean_age = mean(age_numeric, na.rm = TRUE),
    median_age = median(age_numeric, na.rm = TRUE),
    missing_age = sum(is.na(age_numeric)),
    pct_missing_age = 100 * mean(is.na(age_numeric))
  ) |>
  print(width = Inf)
# Missing age information by person type

age_missing_by_type <- injured |>
  mutate(
    age_numeric = suppressWarnings(
      as.numeric(StatedAge)
    )
  ) |>
  group_by(InjuredPersonType) |>
  summarise(
    total_records = n(),
    known_age = sum(!is.na(age_numeric)),
    missing_age = sum(is.na(age_numeric)),
    pct_missing_age = 100 * mean(is.na(age_numeric)),
    .groups = "drop"
  )

print(age_missing_by_type, n = Inf, width = Inf)
# Missing age information by year and person type

age_missing_by_year <- injured |>
  mutate(
    age_numeric = suppressWarnings(
      as.numeric(StatedAge)
    )
  ) |>
  group_by(source_year, InjuredPersonType) |>
  summarise(
    total_records = n(),
    known_age = sum(!is.na(age_numeric)),
    missing_age = sum(is.na(age_numeric)),
    pct_missing_age = 100 * mean(is.na(age_numeric)),
    .groups = "drop"
  )

print(age_missing_by_year, n = Inf, width = Inf)

# Examine pedestrian age completeness by year

pedestrian_age_missing <- age_missing_by_year |>
  filter(InjuredPersonType == "Pedestrian")

print(pedestrian_age_missing, n = Inf, width = Inf)
# Distribution of recorded pedestrian ages

injured |>
  filter(InjuredPersonType == "Pedestrian") |>
  count(StatedAge, sort = TRUE) |>
  print(n = Inf)


injured |>
  filter(InjuredPersonType == "Pedestrian") |>
  mutate(
    age_numeric = suppressWarnings(
      as.numeric(StatedAge)
    )
  ) |>
  filter(age_numeric > 120 | age_numeric < 0) |>
  count(source_year, age_numeric, sort = TRUE) |>
  print(n = Inf)

# Examine injury severity classifications

injured |>
  count(ExtentOfInjuryCode, sort = TRUE) |>
  print(n = Inf)

# pedestrian-specific

injured |>
  filter(InjuredPersonType == "Pedestrian") |>
  count(ExtentOfInjuryCode, sort = TRUE) |>
  print(n = Inf)

injured |>
  filter(InjuredPersonType == "Pedestrian") |>
  count(source_year, ExtentOfInjuryCode) |>
  print(n = Inf, width = Inf)

# Determine whether age completeness differs by severity

injured |>
  filter(InjuredPersonType == "Pedestrian") |>
  mutate(
    age_numeric = suppressWarnings(
      as.numeric(StatedAge)
    )
  ) |>
  group_by(ExtentOfInjuryCode) |>
  summarise(
    total_pedestrians = n(),
    known_age = sum(!is.na(age_numeric)),
    missing_age = sum(is.na(age_numeric)),
    pct_missing_age = 100 * mean(is.na(age_numeric)),
    .groups = "drop"
  ) |>
  print(n = Inf, width = Inf)

# witness and passenger classifications

injured |>
  count(
    IsWitnessOnly,
    IsPassengerOnly,
    sort = TRUE
  ) |>
  print(n = Inf)

injured |>
  filter(InjuredPersonType == "Pedestrian") |>
  count(
    IsWitnessOnly,
    IsPassengerOnly,
    sort = TRUE
  ) |>
  print(n = Inf)

# Check pedestrian records with missing party numbers

injured |>
  filter(InjuredPersonType == "Pedestrian") |>
  summarise(
    total_pedestrians = n(),
    missing_party_number = sum(
      is.na(PartyNumber) | PartyNumber == ""
    )
  ) |>
  print(width = Inf)
# Identify repeated pedestrian join keys

pedestrian_duplicate_keys <- injured |>
  filter(
    InjuredPersonType == "Pedestrian",
    !is.na(CollisionId),
    !is.na(PartyNumber),
    PartyNumber != ""
  ) |>
  count(CollisionId, PartyNumber, name = "n_records") |>
  filter(n_records > 1)

cat(
  "Repeated pedestrian join keys:",
  nrow(pedestrian_duplicate_keys),
  "\n"
)

print(head(pedestrian_duplicate_keys, 20))

pedestrian_duplicate_keys |>
  summarise(
    duplicate_keys = n(),
    records_with_duplicate_keys = sum(n_records),
    additional_records = sum(n_records - 1)
  ) |>
  print(width = Inf)

# Check whether collision IDs appear in multiple years

collision_year_check <- injured |>
  distinct(CollisionId, source_year) |>
  count(CollisionId, name = "n_years") |>
  filter(n_years > 1)

cat(
  "Collision IDs appearing in multiple years:",
  nrow(collision_year_check),
  "\n"
)

print(head(collision_year_check))

# Extract pedestrian records with repeated join keys

pedestrian_duplicates <- injured |>
  filter(InjuredPersonType == "Pedestrian") |>
  semi_join(
    pedestrian_duplicate_keys,
    by = c("CollisionId", "PartyNumber")
  ) |>
  arrange(CollisionId, PartyNumber)

pedestrian_duplicates |>
  select(
    source_year,
    CollisionId,
    PartyNumber,
    InjuredWitPassId,
    StatedAge,
    `Gender Desc`,
    `Race Desc`,
    ExtentOfInjuryCode
  ) |>
  print(n = 40, width = Inf)

# Repeated pedestrian records by year

pedestrian_duplicates |>
  group_by(source_year) |>
  summarise(
    repeated_keys = n_distinct(
      CollisionId,
      PartyNumber
    ),
    total_records = n(),
    additional_records = total_records - repeated_keys,
    .groups = "drop"
  ) |>
  print(n = Inf, width = Inf)

# Examine whether repeated records contain conflicting information

duplicate_comparison <- pedestrian_duplicates |>
  group_by(CollisionId, PartyNumber) |>
  summarise(
    source_year = first(source_year),
    n_records = n(),
    distinct_ages = n_distinct(
      StatedAge,
      na.rm = TRUE
    ),
    distinct_genders = n_distinct(
      `Gender Desc`,
      na.rm = TRUE
    ),
    distinct_races = n_distinct(
      `Race Desc`,
      na.rm = TRUE
    ),
    distinct_severities = n_distinct(
      ExtentOfInjuryCode,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

print(duplicate_comparison, n = Inf, width = Inf)

# Summarize conflicting information

duplicate_comparison |>
  summarise(
    total_duplicate_keys = n(),
    conflicting_age = sum(
      distinct_ages > 1
    ),
    conflicting_gender = sum(
      distinct_genders > 1
    ),
    conflicting_race = sum(
      distinct_races > 1
    ),
    conflicting_severity = sum(
      distinct_severities > 1
    ),
    any_conflict = sum(
      distinct_ages > 1 |
        distinct_genders > 1 |
        distinct_races > 1 |
        distinct_severities > 1
    )
  ) |>
  print(width = Inf)

# Save combined injured person dataset

saveRDS(
  injured,
  "data/processed/injured_combined.rds"
)

# Save age missingness summaries

write_csv(
  age_missing_by_type,
  "outputs/tables/injured-age-missing-by-type.csv"
)

write_csv(
  age_missing_by_year,
  "outputs/tables/injured-age-missing-by-year.csv"
)

write_csv(
  pedestrian_age_missing,
  "outputs/tables/injured-pedestrian-age-missing.csv"
)
