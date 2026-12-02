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
