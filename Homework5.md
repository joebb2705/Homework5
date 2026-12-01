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
