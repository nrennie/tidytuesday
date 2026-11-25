# Load packages -----------------------------------------------------------

library(tidyverse)
library(showtext)
library(ggtext)
library(nrBrand)
library(glue)
library(ggview)
library(rnaturalearth)
library(patchwork)
library(magick)


# Load data ---------------------------------------------------------------

tuesdata <- tidytuesdayR::tt_load("2026-11-24")
locations <- tuesdata$locations
production_locations <- tuesdata$production_locations
productions <- tuesdata$productions

uk <- ne_countries(
  country = "united kingdom", scale = 50L
)


# Load fonts --------------------------------------------------------------

font_add_google("Martian Mono", "Martian")
showtext_auto()
showtext_opts(dpi = 300)
title_font <- "Martian"
body_font <- "Martian"


# Define colours and fonts-------------------------------------------------

bg_col <- "#F2F4F8"
text_col <- "#151C28"
highlight_col <- "#7F055F"


# Data wrangling ----------------------------------------------------------

plot_data <- locations |>
  filter(country_code == "GB") |>
  left_join(production_locations, by = "location_id") |>
  left_join(productions, by = "production_id") |>
  filter(kind == "film", year >= 1900) |>
  select(name, latitude, longitude, year, title, n_locations) |>
  arrange(year) |>
  mutate(perc = 1 / n_locations) |>
  filter(longitude > -40, latitude > 49.5) |> 
  mutate(decade = floor(year / 10)*10) |> 
  mutate(decade = paste0(decade, "s"))

all_london_perc <- plot_data |> 
  mutate(london = name == "London") |> 
  group_by(title) |> 
  summarise(london = any(london)) |> 
  ungroup() |> 
  mutate(tot = n(),
         n = sum(london)) |> 
  select(n, tot) |> 
  distinct() |> 
  mutate(perc = 100 * n / tot) |> 
  pull(perc) |> 
  round()


# Define text -------------------------------------------------------------

social <- nrBrand::social_caption(
  bg_colour = bg_col,
  icon_colour = text_col,
  font_colour = text_col,
  font_family = body_font,
  mastodon = NA,
  linkedin = NA,
  bluesky = NA
)

st <- glue("<span style='font-size:11pt;'>Of films that were at least partially filmed in the United Kingdom, since 1900, {all_london_perc}% of these had at least one filming location in London.</span><br><br><br>")

cap <- source_caption(
  source = "Wikidata | moviescenemap.com", graphic = social,
  note = "Each circle represents a filming location for a specific film. A smaller circle means it is one of many filming locations."
)
cap_txt <- paste0("<span style='font-size:8pt;'>", cap, "</span>")


# Plot function -----------------------------------------------------------

make_map <- function(choose_decade = "all") {
  
  if (choose_decade != "all") {
    map_data <- filter(plot_data, decade == choose_decade)
  } else {
    map_data <- plot_data
  }
  
  london_perc <- map_data |> 
    mutate(london = name == "London") |> 
    group_by(title) |> 
    summarise(london = any(london)) |> 
    ungroup() |> 
    mutate(tot = n(),
           n = sum(london)) |> 
    select(n, tot) |> 
    distinct() |> 
    mutate(perc = 100 * n / tot) |> 
    pull(perc) |> 
    round()
  
  title <- glue("<span style='font-family:{title_font}; font-size:20pt;'>{london_perc}% of {choose_decade} UK films shot in London</span><br><br>")
  
  txt <- paste0(
    title, st, cap_txt
  )
  
  ## Film plot ---------------------------------------------------------------
  
  strip_plot <- # plot background film strip
    ggplot() +
    annotate(
      geom = "rect",
      xmin = 0,
      xmax = 3,
      ymin = 1,
      ymax = 2,
      fill = text_col,
      colour = text_col
    ) +
    # white boxes at top and bottom
    geom_rect(
      data = data.frame(
        xmin = seq(0, 2, by = 0.1), xmax = seq(0.07, 2.1, by = 0.1),
        ymin = rep(1.96, times = length(seq(0, 2, by = 0.1))),
        ymax = rep(1.92, times = length(seq(0, 2, by = 0.1)))
      ),
      mapping = aes(
        xmin = xmin, ymin = ymin,
        xmax = xmax, ymax = ymax
      ),
      fill = bg_col,
      colour = bg_col
    ) +
    geom_rect(
      data = data.frame(
        xmin = seq(0, 2, by = 0.1), xmax = seq(0.07, 2.1, by = 0.1),
        ymin = rep(1.04, times = length(seq(0, 2, by = 0.1))),
        ymax = rep(1.08, times = length(seq(0, 2, by = 0.1)))
      ),
      mapping = aes(
        xmin = xmin, ymin = ymin,
        xmax = xmax, ymax = ymax
      ),
      fill = bg_col,
      colour = bg_col
    ) +
    # main white boxes
    geom_rect(
      data = data.frame(
        xmin = c(-0.03, 0.2, 1.82),
        xmax = c(0.15, 1.77, 2),
        ymin = rep(1.13, times = 3),
        ymax = rep(1.88, times = 3)
      ),
      mapping = aes(
        xmin = xmin, ymin = ymin,
        xmax = xmax, ymax = ymax
      ),
      fill = bg_col,
      colour = bg_col
    ) +
    labs(tag = txt) +
    scale_x_continuous(limits = c(-0.03, 2)) +
    scale_y_continuous(limits = c(1.0, 2)) +
    coord_cartesian(expand = FALSE) +
    theme_void() +
    theme(
      plot.margin = margin(0, 0, 0, 0),
      plot.background = element_rect(fill = text_col, colour = text_col),
      panel.background = element_rect(fill = text_col, colour = text_col),
      plot.tag = element_textbox_simple(
        colour = text_col,
        hjust = 0,
        halign = 0,
        margin = margin(b = 0, t = 10),
        family = body_font,
        width = 0.38,
        size = rel(0.8)
      ),
      plot.tag.position = c(0.14, 0.5)
    ) 
  
  
  ## Plot --------------------------------------------------------------------
  
  data_plot <- ggplot() +
    geom_sf(
      data = uk,
      colour = text_col,
      alpha = 0.1,
      fill = text_col
    ) +
    geom_point(
      data = map_data,
      mapping = aes(x = longitude, y = latitude, size = perc),
      alpha = 0.5,
      colour = highlight_col
    ) +
    scale_size(range = c(0.5, 2), limits = range(plot_data$perc)) +
    coord_sf(expand = FALSE, clip = "off") +
    theme_void(base_size = 10, base_family = body_font) +
    theme(
      legend.position = "none"
    ) 
  
  ## Join --------------------------------------------------------------------
  
  g <- (strip_plot + 
     inset_element(data_plot, 0.45, 0.15, 0.9, 0.85, align_to = "plot") &
     theme(plot.margin = margin(0, 0, 0, 0))) 
  return(g)
  
}


# Create plots ------------------------------------------------------------

make_map("all") +
  canvas(
    width = 7, height = 5,
    units = "in", bg = bg_col,
    dpi = 300
  ) -> p


# Save --------------------------------------------------------------------

save_ggplot(
  plot = p,
  file = file.path("2026", "2026-11-24", paste0("20261124", ".png"))
)


# Animate -----------------------------------------------------------------

all_decades <- c(unique(plot_data$decade), "all")
for (i in all_decades) {
  p <- make_map(i) +
    canvas(
      width = 7, height = 5,
      units = "in", bg = bg_col,
      dpi = 300
    )
  save_ggplot(
    plot = p,
    file = file.path("2026", "2026-11-24", "anim", paste0(i, ".png"))
  )
}

# Gif ---------------------------------------------------------------------

frames <- lapply(sprintf("2026/2026-11-24/anim/%s.png", all_decades), image_read)
gif_frames <- list()
n_morph <- 5
n_hold <- 10 
for (i in 1:(length(frames) - 1)) {
  hold <- rep(list(frames[[i]]), n_hold)
  morphed <- image_morph(c(frames[[i]], frames[[i+1]]), frames = n_morph)
  gif_frames <- c(gif_frames, hold, as.list(morphed))
}
gif_frames <- c(gif_frames, rep(list(frames[[length(frames)]]), n_hold*2))
gif_animated <- image_animate(image_join(gif_frames), fps = 20, optimize = TRUE)
image_write(gif_animated, file.path("2026", "2026-11-24", paste0("20261124", ".gif")))

unlink("2026/2026-11-24/anim/", recursive = TRUE)

