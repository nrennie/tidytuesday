# Load packages -----------------------------------------------------------

library(tidyverse)


# Load data ---------------------------------------------------------------

tuesdata <- tidytuesdayR::tt_load("2026-12-15")
clean_table <- tuesdata$clean_table


# Data wrangling ----------------------------------------------------------

# How many non-individuals?
num_groups <- clean_table |> 
  filter(gender == "Group, idea or object") |> 
  nrow()

set.seed(20261215)
plot_data <- clean_table |>
  filter_out(gender == "Group, idea or object") |> 
  # age
  mutate(born = case_when(
    str_detect(lifetime, "–") ~ as.numeric(str_extract(lifetime, "^[^–]+")),
    str_detect(lifetime, "Born") ~ parse_number(lifetime),
    TRUE ~ NA
  ), .after = 4) |>
  mutate(age = year - born, .after = 5) |>
  mutate(Age = case_when(
    age < 30 ~ "Under 30",
    age >= 30 & age < 40 ~ "30s",
    age >= 40 & age < 50 ~ "40s",
    age >= 50 & age < 60 ~ "50s",
    age >= 60 & age < 70 ~ "60s",
    age >= 70 ~ "70 and over",
    TRUE ~ NA
  )) |> 
  # president
  mutate(
    President = if_else(
      str_detect(
        name,
        c(presidential$name, "Roosevelt", "Truman", "Biden") |>
          str_flatten("|")
      ),
      "U.S. President",
      "Never U.S. President"
    )
  ) |> 
  # gender
  rename(Gender = gender) |> 
  select(Gender, Age, President) |> 
  mutate(id = row_number(),
         letter = sample(c(letters, LETTERS), n(), replace = TRUE)) |> 
  pivot_longer(
    -c(letter, id), names_to = "variable", values_to = "category"
  ) |> 
  select(variable, category, letter, id) |> 
  mutate(category = factor(category),
         category = fct_relevel(category, "Under 30", after = 0)) |> 
  arrange(variable, category) |> 
  mutate(category = as.character(category))


# Write CSV ---------------------------------------------------------------

readr::write_csv(
  plot_data,
  file.path("2026", "2026-12-15", "data/data.csv")
)
