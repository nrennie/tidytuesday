# Load packages -----------------------------------------------------------

library(tidyverse)
library(showtext)
library(ggtext)
library(nrBrand)
library(glue)
library(grid)
library(ggview)


# Load data ---------------------------------------------------------------

tuesdata <- tidytuesdayR::tt_load("2026-12-22")
treasure <- tuesdata$treasure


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
highlight_col <- "#952039"


# Data wrangling ----------------------------------------------------------

plot_data <- treasure |>
  group_by(Country, Year) |>
  summarise(n = sum(n, na.rm = TRUE)) |>
  ungroup() |>
  mutate(
    Year = factor(Year, levels = 1998:2025)
  ) |>
  complete(Country, Year, fill = list(n = NA)) |>
  mutate(Year = as.numeric(as.character(Year)))

country_levels <- plot_data |>
  group_by(Country) |>
  summarise(n = sum(n, na.rm = TRUE)) |>
  arrange(-n) |>
  pull(Country)

plot_data$Country <- factor(plot_data$Country, levels = country_levels)


# Define text -------------------------------------------------------------

social <- nrBrand::social_caption(
  bg_colour = bg_col,
  icon_colour = highlight_col,
  font_colour = text_col,
  font_family = body_font
)
title <- "Increase in number of treasure finds"
st <- "Number of reported treasure finds."
cap <- source_caption(
  source = "Treasure and portable antiquities statistics. Department for Digital, Culture, Media & Sport and British Museum.",
  graphic = social,
  note = "Figures for 2025 are provisional."
)

striped <- list(grid::pattern(
  grob = grid::segmentsGrob(
    x0 = c(-1, -1, 0),
    x1 = c(1, 2, 2),
    y0 = c(0, -1, -1),
    y1 = c(2, 2, 1),
    gp = grid::gpar(col = "grey80", lwd = 2),
    vp = grid::viewport(
      width = grid::unit(2, "mm"),
      height = grid::unit(2, "mm")
    )
  ),
  width = grid::unit(2, "mm"),
  height = grid::unit(2, "mm"),
  extend = "repeat"
))


# Plot --------------------------------------------------------------------

ggplot() +
  # Confirmed data
  geom_area(
    data = filter(plot_data, Year <= 2008),
    mapping = aes(x = Year, y = n),
    fill = highlight_col,
    alpha = 0.4
  ) +
  geom_area(
    data = filter(plot_data, Year >= 2012, Year <= 2024),
    mapping = aes(x = Year, y = n),
    fill = highlight_col,
    alpha = 0.4
  ) +
  geom_line(
    data = filter(plot_data, Year <= 2024),
    mapping = aes(x = Year, y = n),
    colour = highlight_col,
    linewidth = 1
  ) +
  # Provisional
  geom_area(
    data = filter(plot_data, Year >= 2024),
    mapping = aes(x = Year, y = n),
    fill = highlight_col,
    alpha = 0.2
  ) +
  geom_line(
    data = filter(plot_data, Year >= 2024),
    mapping = aes(x = Year, y = n),
    colour = highlight_col,
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_point(
    data = filter(plot_data, Year == 2025),
    mapping = aes(x = Year, y = n),
    colour = highlight_col,
    size = 2.5
  ) +
  # Annotations
  geom_rect(
    data.frame(
      xmin = 2008, xmax = 2012,
      ymin = 0, ymax = Inf
    ),
    mapping = aes(
      xmin = xmin, ymin = ymin,
      xmax = xmax, ymax = ymax,
      fill = "Data are unavailable for 2009, 2010, and 2011."
    )
  ) +
  scale_fill_manual(
    values = striped
  ) +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    x = NULL, y = NULL,
    title = title,
    subtitle = st,
    caption = cap
  ) +
  facet_wrap(~Country, scales = "free_y", ncol = 1, axes = "all") +
  coord_cartesian(expand = FALSE, clip = "off") +
  theme_minimal(base_size = 10, base_family = body_font) +
  theme(
    legend.position = c(-0.1, -0.07),
    legend.justification = "left",
    legend.title = element_blank(),
    legend.text = element_text(colour = text_col, vjust = 0),
    plot.margin = margin(5, 15, 5, 5),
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
      margin = margin(b = 5, t = 0),
      family = body_font
    ),
    plot.caption = element_textbox_simple(
      colour = text_col,
      hjust = 0,
      halign = 0,
      margin = margin(b = 0, t = 25),
      family = body_font
    ),
    strip.text = element_textbox_simple(
      face = "bold",
      family = title_font,
      margin = margin(t = 10, b = 5, l = -25),
      size = rel(0.9)
    ),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(colour = alpha(text_col, 0.2), linewidth = 0.2),
    axis.ticks.x = element_line(colour = alpha(text_col, 0.4)),
    strip.clip = "off"
  ) +
  canvas(
    width = 5, height = 7,
    units = "in", bg = bg_col,
    dpi = 300
  ) -> p


# Save --------------------------------------------------------------------

save_ggplot(
  plot = p,
  file = file.path("2026", "2026-12-22", paste0("20261222", ".png"))
)


# V1 ----------------------------------------------------------------------

ggplot() +
  geom_area(
    data = plot_data,
    mapping = aes(x = Year, y = n),
    alpha = 0.4
  ) +
  geom_line(
    data = plot_data,
    mapping = aes(x = Year, y = n)
  ) +
  facet_wrap(~Country) +
  canvas(
    width = 5, height = 7,
    units = "in", bg = bg_col,
    dpi = 300
  ) -> p

save_ggplot(
  plot = p,
  file = file.path("2026", "2026-12-22", paste0("20261222_v1", ".png"))
)

