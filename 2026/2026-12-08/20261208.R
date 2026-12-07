# Load packages -----------------------------------------------------------

library(tidyverse)
library(showtext)
library(ggtext)
library(nrBrand)
library(glue)
library(ggview)
library(geojsonio)
library(sf)
library(emojifont)
library(ggnewscale)


# Load data ---------------------------------------------------------------

tuesdata <- tidytuesdayR::tt_load("2026-12-08")
shelter_lifesaving <- tuesdata$shelter_lifesaving

# Download the hexagons here: https://team.carto.com/u/andrew/tables/andrew.us_states_hexgrid/public/map.
us <- geojson_read("2026/2026-12-08/data/us_states_hexgrid.geojson", what = "sp")


# Load fonts --------------------------------------------------------------

font_add_google("Oswald")
font_add_google("Nunito")
showtext_auto()
showtext_opts(dpi = 300)
title_font <- "Oswald"
body_font <- "Nunito"


# Define colours and fonts-------------------------------------------------

bg_col <- "#F2F4F8"
text_col <- "#151C28"
highlight_col <- "#28502E"


# Data wrangling ----------------------------------------------------------

state_data <- shelter_lifesaving |>
  select(state, no_kill_statewide) |>
  mutate(state_code = usefunc::US_name_to_abb(state))

plot_data <- us |>
  st_as_sf() |>
  st_transform(crs = 3857) |>
  left_join(state_data, by = c("iso3166_2" = "state_code"))

text_data <- plot_data |>
  mutate(geometry = st_centroid(geometry)) |>
  mutate(
    x = st_coordinates(geometry)[, 1],
    y = st_coordinates(geometry)[, 2]
  ) |> 
  st_drop_geometry() |> 
  mutate(text = fontawesome("fa-paw")) |> 
  as_tibble()

state_true <- state_data |>
  filter(no_kill_statewide) |>
  pull(state) |>
  str_flatten_comma(last = ", and ")


# Define text -------------------------------------------------------------

social <- nrBrand::social_caption(
  bg_colour = bg_col,
  icon_colour = highlight_col,
  font_colour = text_col,
  font_family = body_font
)
title <- "Only 4 US states have achieved 'no-kill' status"
st <- glue("To be considered 'no-kill', an animal shelter must achieve and maintain a 90% save rate in aggregate over the course of a 12-month period. In {state_true}, <span style='color:{highlight_col};'>**every shelter saved at least 90%**</span> of the dogs and cats in their care in 2025. In every other state, some shelters killed more than 10% of the animals surrendered to them.")
cap <- source_caption(source = "Best Friends Animal Society. 2025. DOI: 10.5281/zenodo.24297213.", graphic = social)


# Plot --------------------------------------------------------------------

ggplot() +
  geom_sf(
    data = plot_data,
    colour = bg_col,
    fill = bg_col,
    linewidth = 0.8
  ) +
  geom_text(
    data = text_data,
    mapping = aes(x = x, y = y, label = text, colour = no_kill_statewide),
    family = "fontawesome-webfont",
    size = 12
  ) +
  scale_colour_manual(
    values = c("TRUE" = highlight_col, "FALSE" = "#B8B8B8")
  ) +
  new_scale_colour() +
  geom_text(
    data = text_data,
    mapping = aes(x = x, y = y, label = iso3166_2, colour = no_kill_statewide),
    vjust = 2,
    size = 3.5,
    fontface = "bold"
  ) +
  scale_colour_manual(
    values = c("TRUE" = colorTools::blackOrWhite(highlight_col),
               "FALSE" = colorTools::blackOrWhite("#B8B8B8"))
  ) +
  labs(
    title = title,
    subtitle = st,
    caption = cap
  ) +
  coord_sf(clip = "off") +
  theme_void(base_size = 11, base_family = body_font) +
  theme(
    plot.margin = margin(5, 10, 5, 10),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.background = element_rect(fill = bg_col, colour = bg_col),
    panel.background = element_rect(fill = bg_col, colour = bg_col),
    plot.title = element_textbox_simple(
      colour = text_col,
      hjust = 0,
      halign = 0,
      margin = margin(b = 5, t = 5),
      family = title_font,
      face = "bold",
      size = rel(1.5)
    ),
    plot.subtitle = element_textbox_simple(
      colour = text_col,
      hjust = 0,
      halign = 0,
      margin = margin(b = -5, t = 0),
      family = body_font
    ),
    plot.caption = element_textbox_simple(
      colour = text_col,
      hjust = 0,
      halign = 0,
      margin = margin(b = 0, t = 10),
      family = body_font
    ),
    panel.grid.minor = element_blank(),
    legend.position = "none"
  ) +
  canvas(
    width = 7, height = 5.6,
    units = "in", bg = bg_col,
    dpi = 300
  ) -> p


# Save --------------------------------------------------------------------

save_ggplot(
  plot = p,
  file = file.path("2026", "2026-12-08", paste0("20261208", ".png"))
)
