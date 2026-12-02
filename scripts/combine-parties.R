library(tidyverse)

party_files <- list.files(
  "data/raw/parties",
  pattern = "\\.csv$",
  full.names = TRUE
)

party_columns <- map(
  party_files,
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

names(party_columns) <- basename(party_files)

# Number of columns in each file
print(map_int(party_columns, length))

# Columns present in every year
common_columns <- reduce(
  party_columns,
  intersect
)

print(common_columns)

# Columns that are not consistent across all years
different_columns <- map(
  party_columns,
  function(cols) {
    setdiff(cols, common_columns)
  }
)

print(different_columns)

# Select relevant columns

selected_columns <- c(
  "PartyId",
  "CollisionId",
  "PartyNumber",
  "PartyType",
  "StatedAge",
  "GenderDescription",
  "RaceDesc",
  "IsAtFault",
  "IsHitAndRun",
  "SpeedLimit",
  "SobrietyDrugPhysicalDescription1",
  "SobrietyDrugPhysicalDescription2"
)

# Import and combine annual party datasets

parties <- map_dfr(
  party_files,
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

glimpse(parties)

cat("Total party records:", nrow(parties), "\n")

# Number of party records by year

parties |>
  count(source_year, name = "total_parties") |>
  print(n = Inf)

# Examine party types

parties |>
  count(PartyType, sort = TRUE) |>
  print(n = Inf)

parties |>
  summarise(
    total_records = n(),

    missing_party_id = sum(
      is.na(PartyId) | PartyId == ""
    ),

    missing_collision_id = sum(
      is.na(CollisionId) | CollisionId == ""
    ),

    unique_party_ids = n_distinct(
      PartyId,
      na.rm = TRUE
    ),

    unique_collision_ids = n_distinct(
      CollisionId,
      na.rm = TRUE
    )
  ) |>
  print(width = Inf)

# Examine original age values

parties |>
  count(StatedAge, sort = TRUE) |>
  print(n = Inf)

parties |>
  filter(
    !is.na(StatedAge),
    StatedAge != "",
    is.na(suppressWarnings(as.numeric(StatedAge)))
  ) |>
  count(StatedAge, sort = TRUE) |>
  print(n = Inf)

parties |>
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

# Missing age information by party type

age_missing_by_type <- parties |>
  mutate(
    age_numeric = suppressWarnings(
      as.numeric(StatedAge)
    )
  ) |>
  group_by(PartyType) |>
  summarise(
    total_parties = n(),
    known_age = sum(!is.na(age_numeric)),
    missing_age = sum(is.na(age_numeric)),
    pct_missing_age = 100 * mean(is.na(age_numeric)),
    .groups = "drop"
  )

print(age_missing_by_type, n = Inf, width = Inf)
# Missing age information by year and party type

age_missing_by_year <- parties |>
  mutate(
    age_numeric = suppressWarnings(
      as.numeric(StatedAge)
    )
  ) |>
  group_by(source_year, PartyType) |>
  summarise(
    total_parties = n(),
    known_age = sum(!is.na(age_numeric)),
    missing_age = sum(is.na(age_numeric)),
    pct_missing_age = 100 * mean(is.na(age_numeric)),
    .groups = "drop"
  )

print(age_missing_by_year, n = Inf, width = Inf)

# Examine age distribution among pedestrians

parties |>
  filter(PartyType == "Pedestrian") |>
  count(StatedAge, sort = TRUE) |>
  print(n = Inf)
# Examine potentially invalid pedestrian ages

parties |>
  filter(PartyType == "Pedestrian") |>
  mutate(
    age_numeric = as.numeric(StatedAge)
  ) |>
  filter(age_numeric > 120 | age_numeric < 0) |>
  count(
    source_year,
    age_numeric,
    sort = TRUE
  ) |>
  print(n = Inf)
# Check whether collision IDs appear in multiple years

collision_year_check <- parties |>
  distinct(CollisionId, source_year) |>
  count(CollisionId, name = "n_years") |>
  filter(n_years > 1)

cat(
  "Collision IDs appearing in multiple years:",
  nrow(collision_year_check),
  "\n"
)

print(head(collision_year_check))

# Save combined party dataset

saveRDS(
  parties,
  "data/processed/parties_combined.rds"
)
write_csv(
  age_missing_by_type,
  "outputs/tables/party-age-missing-by-type.csv"
)

write_csv(
  age_missing_by_year,
  "outputs/tables/party-age-missing-by-year.csv"
)
