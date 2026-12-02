library(tidyverse)
library(lubridate)
library(scales)

pedestrians <- readRDS(
  "data/processed/pedestrians_combined.rds"
) |>
  filter(
    matched_crash,
    between(year, 2016, 2025),
    !is.na(age_final)
  )

# Overall age distribution

p1 <- ggplot(pedestrians, aes(x = age_final)) +
  geom_histogram(
    binwidth = 1,
    boundary = -0.5,
    fill = "steelblue",
    color = "white",
    linewidth = 0.1
  ) +
  scale_x_continuous(
    breaks = seq(0, 120, 10)
  ) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Age Distribution of Pedestrians Involved in Crashes",
    subtitle = "California, 2016-2025",
    x = "Age",
    y = "Number of Pedestrians",
    caption = "Source: California Highway Patrol CCRS"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  "outputs/pedestrian-age-distribution.png",
  plot = p1,
  width = 10,
  height = 6,
  dpi = 300
)

monthly_age_groups <- read_csv(
  "outputs/tables/pedestrian-monthly-age-groups.csv",
  show_col_types = FALSE
) |>
  mutate(
    age_group = factor(
      age_group,
      levels = c(
        "0-4", "5-12", "13-17", "18-24",
        "25-44", "45-64", "65+"
      )
    )
  )

p2 <- ggplot(
  monthly_age_groups,
  aes(x = month, y = n_pedestrians)
) +
  geom_line(
    color = "steelblue",
    linewidth = 1
  ) +
  geom_point(
    color = "steelblue",
    size = 2
  ) +
  geom_point(
    data = filter(monthly_age_groups, month == 10),
    color = "darkorange",
    size = 3
  ) +
  facet_wrap(
    ~ age_group,
    scales = "free_y",
    ncol = 3
  ) +
  scale_x_continuous(
    breaks = 1:12,
    labels = month.abb
  ) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Monthly Pedestrian Involvements by Age Group",
    subtitle = "California, 2016-2025",
    x = "Month",
    y = "Number of Pedestrians",
    caption = "Source: California Highway Patrol CCRS"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    panel.grid.minor = element_blank(),
    strip.text = element_text(face = "bold")
  )

ggsave(
  "outputs/pedestrian-monthly-age-groups.png",
  plot = p2,
  width = 13,
  height = 9,
  dpi = 300
)

halloween_age_groups <- read_csv(
  "outputs/tables/pedestrian-halloween-age-groups.csv",
  show_col_types = FALSE
) |>
  mutate(
    age_group = factor(
      age_group,
      levels = c(
        "0-4", "5-12", "13-17", "18-24",
        "25-44", "45-64", "65+"
      )
    ),
    period = factor(
      if_else(
        halloween,
        "Halloween",
        "Other October Days"
      ),
      levels = c("Other October Days", "Halloween")
    )
  )

p3 <- ggplot(
  halloween_age_groups,
  aes(
    x = age_group,
    y = avg_daily_pedestrians,
    fill = period
  )
) +
  geom_col(
    position = position_dodge(width = 0.85),
    width = 0.8
  ) +
  geom_text(
    aes(label = sprintf("%.1f", avg_daily_pedestrians)),
    position = position_dodge(width = 0.85),
    vjust = -0.5,
    size = 3.5
  ) +
  scale_fill_manual(
    values = c(
      "Other October Days" = "steelblue",
      "Halloween" = "darkorange"
    ),
    name = NULL
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Average Daily Pedestrian Involvements by Age Group",
    subtitle = "Halloween vs. Other October Days, 2016-2025",
    x = "Age Group",
    y = "Average Number of Pedestrians per Day",
    caption = "Source: California Highway Patrol CCRS"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    panel.grid.major.x = element_blank()
  )

ggsave(
  "outputs/pedestrian-halloween-age-groups.png",
  plot = p3,
  width = 11,
  height = 6,
  dpi = 300
)

halloween_age_comparison <- read_csv(
  "outputs/tables/pedestrian-halloween-age-comparison.csv",
  show_col_types = FALSE
) |>
  mutate(
    age_group = factor(
      age_group,
      levels = c(
        "0-4", "5-12", "13-17", "18-24",
        "25-44", "45-64", "65+"
      )
    ),
    age_category = if_else(
      age_group %in% c("0-4", "5-12", "13-17"),
      "Under 18",
      "18 and older"
    )
  )

p4 <- ggplot(
  halloween_age_comparison,
  aes(
    x = age_group,
    y = percent_difference,
    fill = age_category
  )
) +
  geom_col(width = 0.7) +
  geom_text(
    aes(
      label = sprintf("+%.1f%%", percent_difference)
    ),
    vjust = -0.5,
    size = 4
  ) +
  scale_fill_manual(
    values = c(
      "Under 18" = "darkorange",
      "18 and older" = "steelblue"
    ),
    name = NULL
  ) +
  scale_y_continuous(
    labels = label_number(suffix = "%"),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Increase in Pedestrian Involvements on Halloween by Age",
    subtitle = "Compared with the average of other October days, 2016-2025",
    x = "Age Group",
    y = "Percentage Increase",
    caption = "Source: California Highway Patrol CCRS"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    panel.grid.major.x = element_blank()
  )

ggsave(
  "outputs/pedestrian-halloween-age-percent-increase.png",
  plot = p4,
  width = 11,
  height = 6,
  dpi = 300
)

# Compare children and adults on Halloween

halloween_child_adult <- read_csv(
  "outputs/tables/pedestrian-halloween-child-adult.csv",
  show_col_types = FALSE
) |>
  mutate(
    age_category = factor(
      age_category,
      levels = c("Under 18", "18 and older")
    ),
    period = factor(
      if_else(
        halloween,
        "Halloween",
        "Other October Days"
      ),
      levels = c("Other October Days", "Halloween")
    )
  )

p5 <- ggplot(
  halloween_child_adult,
  aes(
    x = age_category,
    y = avg_daily_pedestrians,
    fill = period
  )
) +
  geom_col(
    position = position_dodge(width = 0.85),
    width = 0.8
  ) +
  geom_text(
    aes(label = sprintf("%.1f", avg_daily_pedestrians)),
    position = position_dodge(width = 0.85),
    vjust = -0.5,
    size = 4
  ) +
  scale_fill_manual(
    values = c(
      "Other October Days" = "steelblue",
      "Halloween" = "darkorange"
    ),
    name = NULL
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Pedestrian Involvements Among Children and Adults",
    subtitle = "Halloween vs. Other October Days, 2016-2025",
    x = "Age Category",
    y = "Average Number of Pedestrians per Day",
    caption = "Source: California Highway Patrol CCRS"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    panel.grid.major.x = element_blank()
  )

ggsave(
  "outputs/pedestrian-halloween-child-adult.png",
  plot = p5,
  width = 9,
  height = 6,
  dpi = 300
)

# Halloween percentage difference by age group, compared with matching weekdays in October

halloween_age_weekday_summary <- read_csv(
  "outputs/tables/pedestrian-halloween-age-weekday-summary.csv",
  show_col_types = FALSE
) |>
  mutate(
    age_group = factor(
      age_group,
      levels = c(
        "0-4", "5-12", "13-17", "18-24",
        "25-44", "45-64", "65+"
      )
    ),
    age_category = if_else(
      age_group %in% c("0-4", "5-12", "13-17"),
      "Under 18",
      "18 and older"
    )
  )

p6 <- ggplot(
  halloween_age_weekday_summary,
  aes(
    x = age_group,
    y = percent_difference,
    fill = age_category
  )
) +
  geom_col(width = 0.7) +
  geom_text(
    aes(
      label = sprintf("%+.1f%%", percent_difference)
    ),
    vjust = -0.5,
    size = 4
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "gray50"
  ) +
  scale_fill_manual(
    values = c(
      "Under 18" = "darkorange",
      "18 and older" = "steelblue"
    ),
    breaks = c("Under 18", "18 and older"),
    name = NULL
  ) +
  scale_y_continuous(
    labels = label_number(suffix = "%"),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Halloween Increase in Pedestrian Involvements by Age",
    subtitle = "Compared with matching weekdays in October, 2016-2025",
    x = "Age Group",
    y = "Percentage Difference",
    caption = "Source: California Highway Patrol CCRS"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    panel.grid.major.x = element_blank()
  )

ggsave(
  "outputs/pedestrian-halloween-age-weekday-percent-increase.png",
  plot = p6,
  width = 11,
  height = 6,
  dpi = 300
)
