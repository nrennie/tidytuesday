# Load packages -----------------------------------------------------------

library(tidyverse)


# Load data ---------------------------------------------------------------

tuesdata <- tidytuesdayR::tt_load("2026-12-15")
clean_table <- tuesdata$clean_table


# Data wrangling ----------------------------------------------------------

# (exclude groups from all analyses)
num_groups <- clean_table |> 
  filter(gender == "Group, idea or object") |> 
  nrow()

# gender 
gender_data <- clean_table |>
  filter_out(gender == "Group, idea or object") |> 
  rename(category = gender) |>
  count(category) |>
  mutate(variable = "Gender", .before = 1)

# age (approximated by subtracting year of birth from year of award)
age_data <- clean_table |>
  filter_out(gender == "Group, idea or object") |> 
  mutate(born = case_when(
    str_detect(lifetime, "–") ~ as.numeric(str_extract(lifetime, "^[^–]+")),
    str_detect(lifetime, "Born") ~ parse_number(lifetime),
    TRUE ~ NA
  ), .after = 4) |>
  mutate(age = year - born, .after = 5) |>
  mutate(category = case_when(
    age < 30 ~ "Under 30",
    age >= 30 & age < 40 ~ "30s",
    age >= 40 & age < 50 ~ "40s",
    age >= 50 & age < 60 ~ "50s",
    age >= 60 & age < 70 ~ "60s",
    age >= 70 ~ "70 and over",
    TRUE ~ NA
  )) |>
  mutate(category = factor(category),
         category = fct_relevel(category, "Under 30", after = 0)) |> 
  count(category) |>
  mutate(variable = "Age", .before = 1) 

# president
president_data <- clean_table |>
  filter_out(gender == "Group, idea or object") |> 
  mutate(
    category = str_detect(
      name,
      c(presidential$name, "Roosevelt", "Truman", "Biden") |>
        str_flatten("|")
    ),
    .after = 1
  ) |> 
count(category) |>
  mutate(variable = "US President", .before = 1)

plot_data <- gender_data |> 
  rbind(age_data) |> 
  rbind(president_data)


# Write CSV ---------------------------------------------------------------

readr::write_csv(
  plot_data,
  file.path("2026", "2026-12-15", "data.csv")
)
