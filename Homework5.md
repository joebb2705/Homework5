```r
required_packages <- c("tidyverse", "lubridate")
missing_packages <- required_packages[
  !required_packages %in% rownames(installed.packages())
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

library(tidyverse)
library(lubridate)

# directory and homicide-data.csv is inside the data folder.
data_file <- file.path("data", "homicide-data.csv")
figure_folder <- "figures"
figure_file <- file.path(
  figure_folder,
  "baltimore_monthly_homicides.png"
)

if (!file.exists(data_file)) {
  stop(
    paste0(
      "The data file was not found at: ",
      data_file,
      "\nMove homicide-data.csv into the data folder and run the code again."
    )
  )
}

# Create the figures folder if it does not already exist.
if (!dir.exists(figure_folder)) {
  dir.create(figure_folder, recursive = TRUE)
}

homicides_raw <- read_csv(
  file = data_file,
  locale = locale(encoding = "Latin1"),
  show_col_types = FALSE
)

glimpse(homicides_raw)

required_columns <- c(
  "reported_date",
  "city",
  "state"
)

missing_columns <- setdiff(
  required_columns,
  names(homicides_raw)
)

if (length(missing_columns) > 0) {
  stop(
    paste(
      "The dataset is missing these required columns:",
      paste(missing_columns, collapse = ", ")
    )
  )
}

#city labels
homicides_clean <- homicides_raw %>%
  mutate(
    # Convert the numeric YYYYMMDD field into an R Date.
    reported_date = ymd(as.character(reported_date)),

    # Combine city and state for easier filtering.
    city_state = paste(city, state, sep = ", ")
  )

# Check whether any dates failed to convert.
failed_dates <- sum(is.na(homicides_clean$reported_date))
cat("Dates that could not be converted:", failed_dates, "\n")

#filter to Baltimore
baltimore_homicides <- homicides_clean %>%
  filter(
    city == "Baltimore",
    state == "MD",
    !is.na(reported_date)
  )

# Stop if the Baltimore filter unexpectedly produces no rows.
if (nrow(baltimore_homicides) == 0) {
  stop("No Baltimore, MD records were found in the dataset.")
}

cat(
  "Baltimore homicide records:",
  nrow(baltimore_homicides),
  "\n"
)

#monthly homicide counts
baltimore_monthly <- baltimore_homicides %>%
  mutate(
    # Convert every date to the first day of its month.
    month_date = floor_date(
      reported_date,
      unit = "month"
    )
  ) %>%
  count(
    month_date,
    name = "monthly_homicides"
  ) %>%
  # Include any months with zero recorded homicides.
  complete(
    month_date = seq.Date(
      from = min(month_date),
      to = max(month_date),
      by = "month"
    ),
    fill = list(monthly_homicides = 0)
  ) %>%
  arrange(month_date)
#colder vs warmer months
baltimore_monthly <- baltimore_monthly %>%
  mutate(
    month_number = month(month_date),

    # November through April are colder months.
    # May through October are warmer months.
    season = case_when(
      month_number %in% c(11, 12, 1, 2, 3, 4) ~ "Winter",
      month_number %in% c(5, 6, 7, 8, 9, 10) ~ "Summer"
    ),

    # Set the order used in the graph legend.
    season = factor(
      season,
      levels = c("Summer", "Winter")
    )
  )

# Freddie Gray was arrested on April 12, 2015.
freddie_gray_arrest <- as.Date("2015-04-12")

#plot
baltimore_plot <- ggplot(
  data = baltimore_monthly,
  mapping = aes(
    x = month_date,
    y = monthly_homicides
  )
) +
  # Draw one bar for each month and color bars by season.
  geom_col(
    mapping = aes(fill = season),
    width = 25,
    color = "gray35",
    linewidth = 0.25
  ) +

  # Add a smooth line to show seasonal and long-term trends.
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    span = 0.12,
    se = FALSE,
    color = "#1F5BFF",
    linewidth = 1.15
  ) +

 # Add the dashed red reference line.
  geom_vline(
    xintercept = as.numeric(freddie_gray_arrest),
    color = "#FF3030",
    linetype = "dashed",
    linewidth = 0.9
  ) +

  # Add the two-line reference label to the left of the line.
  annotate(
    geom = "text",
    x = as.Date("2015-03-15"),
    y = 44,
    label = "Arrest of\nFreddie Gray",
    color = "white",
    size = 3.8,
    hjust = 1,
    vjust = 0
  ) +

  # Match the gray warmer-month and blue colder-month bars.
  scale_fill_manual(
    name = NULL,
    values = c(
      "Summer" = "#CECECE",
      "Winter" = "#9DD0E1"
    ),
    breaks = c("Summer", "Winter"),
    labels = c("Summer", "Winter")
  ) +

 # Format the horizontal date axis.
  scale_x_date(
    breaks = seq.Date(
      from = as.Date("2008-01-01"),
      to = as.Date("2018-01-01"),
      by = "2 years"
    ),
    date_labels = "%Y",
    limits = as.Date(c("2007-01-01", "2018-06-30")),
    expand = expansion(mult = c(0, 0))
  ) +

  # Format the vertical count axis.
  scale_y_continuous(
    breaks = seq(0, 40, by = 10),
    limits = c(0, 47),
    expand = expansion(mult = c(0, 0))
  ) +

  # Add the graph title and axis labels.
  labs(
    title = "Homicides in Baltimore, MD",
    x = "Date",
    y = "Monthly homicides"
  ) +

 # Use a gray background to resemble the assigned graph.
  theme_gray(base_size = 11) +

  # Make final visual adjustments.
  theme(
    plot.title = element_text(
      size = 14,
      face = "plain",
      hjust = 0
    ),
    axis.title = element_text(color = "black"),
    axis.text = element_text(color = "gray25"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.key.height = grid::unit(0.55, "cm"),
    legend.key.width = grid::unit(0.55, "cm"),
    legend.margin = margin(t = 8)
  ) +

  # Keep the legend symbols consistent with the graph bars.
  guides(
    fill = guide_legend(
      override.aes = list(
        color = "gray35",
        linewidth = 0.25
      )
    )
  )

print(baltimore_plot)
ggsave(
  filename = figure_file,
  plot = baltimore_plot,
  width = 9,
  height = 3.2,
  units = "in",
  dpi = 300,
  bg = "white"
)

cat("Graph saved to:", figure_file, "\n")

#summaryinfo
monthly_summary <- baltimore_monthly %>%
  summarise(
    first_month = min(month_date),
    last_month = max(month_date),
    total_homicides = sum(monthly_homicides),
    mean_per_month = mean(monthly_homicides),
    median_per_month = median(monthly_homicides),
    minimum_per_month = min(monthly_homicides),
    maximum_per_month = max(monthly_homicides)
  )

print(monthly_summary)
monthly_output_file <- file.path(
  figure_folder,
  "baltimore_monthly_homicides.csv"
)

write_csv(
  baltimore_monthly,
  monthly_output_file
)

cat("Monthly data saved to:", monthly_output_file, "\n")
