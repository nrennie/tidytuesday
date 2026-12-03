# Load packages -----------------------------------------------------------

library(tidyverse)
library(showtext)
library(ggtext)
library(nrBrand)
library(glue)
library(ggview)
library(ggstream)


# Load data ---------------------------------------------------------------

tuesdata <- tidytuesdayR::tt_load("2026-12-01")
catholic_miracles <- tuesdata$catholic_miracles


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
highlight_col <- "#7F055F"


# Data wrangling ----------------------------------------------------------

plot_data <- catholic_miracles |>
  filter(category == "Marian Apparition") |>
  select(year, century, approval_status) |>
  mutate(
    approval = str_extract(approval_status, "^[^()]+"),
    approval = str_trim(approval),
    approval = if_else(
      approval %in% c("Approved", "No decision", "Negative decision"),
      approval,
      case_when(
        is.na(approval) ~ "Unknown",
        str_detect(str_to_lower(approval), "no deciion|no decision") ~ "No decision",
        str_detect(str_to_lower(approval), "negative") ~ "Negative decision",
        str_detect(str_to_lower(approval), "established as not supernatural|not established as supernatural") ~ "Negative decision",
        str_detect(str_to_lower(approval), "approved for faith expression|approval of faith expression|approved the devotion for faith expression") ~ "Other",
        str_detect(str_to_lower(approval), "no recognition of supernaturality") ~ "Other",
        str_detect(str_to_lower(approval), "approved|approval") ~ "Approved",
        TRUE ~ "Other"
      )
    )
  ) |>
  mutate(decade = 10 * floor(year / 10)) |>
  count(century, approval) |>
  group_by(century) |>
  mutate(total = sum(n)) |>
  ungroup() |>
  mutate(perc = 100 * n / total)


# Define text -------------------------------------------------------------

social <- nrBrand::social_caption(
  bg_colour = bg_col,
  icon_colour = text_col,
  font_colour = text_col,
  font_family = body_font
)
title <- "Very few Marian apparitions approved since 1900"
st <- "A Marian apparition is a reported appearance of the Virgin Mary (the mother of Jesus) to one or more people, which believers understand as a supernatural manifestation. Multiple datasets record both approved events and rejected or uninvestigated claims, giving information about the Catholic Church's discernment process and how it has changed.<br><br><span style='color:#666666;'>Approval rate</span>"
cap <- source_caption(
  source = "MiracleHunter.com | Carlo Acutis Eucharistic Miracles Exhibition | Official Lourdes Sanctuary.", graphic = social,
  note = "Since the Vatican introduced revised norms for discerning alleged supernatural phenomena in May 2024, even a bishop's *Nihil obstat* does not automatically mean the Church has declared an apparition or miracle to be supernatural. The Church no longer makes a positive declaration that an alleged supernatural phenomenon is genuinely supernatural."
)


# Plot --------------------------------------------------------------------

ggplot() +
  geom_stream(
    data = plot_data,
    mapping = aes(x = (century-1) * 100, y = perc, fill = approval),
    colour = bg_col,
    linewidth = 0.5,
    type = "proportional"
  ) +
  geom_vline(
    xintercept = c(1898),
    colour = text_col
  ) +
  geom_text(
    data = data.frame(x = rep(-100, 6),
                      y = seq(0, 100, by = 20)),
    mapping = aes(x = x, y = y/100, label = paste0(y, "%")),
    family = body_font
  ) +
  geom_text(
    data = data.frame(x = rep(2025, 4),
                      y = c(1, 0.93, 0.6, 0.03),
                      label = c("Approved", "Negative\ndecision", "No\ndecision", "Other")),
    mapping = aes(x = x, y = y, label = label, colour = label),
    hjust = 0,
    size = 4,
    fontface = "bold",
    lineheight = 0.8
  ) +
  geom_textbox(
    data = data.frame(
      x = c(50, 1000, 1785),
      y = c(0.8, 0.2, 0.65),
      label = c("Many early claims examined retrospectively", "Fewer documented apparitions. Perhaps only confirmed records survived?", "In 1898, the Holy Office issues decree prohibiting Spiritualism"),
      hjust = c(0, 0.5, 1)
    ),
    mapping = aes(x = x, y = y, label = label, hjust = hjust, halign = hjust),
    family = body_font,
    colour = bg_col,
    vjust = 0,
    valign = 0,
    size = 4.5,
    box.colour = "transparent",
    fill = alpha(text_col, 0.1),
    maxwidth = 0.33
  ) +
  scale_fill_manual(
    values = c(
      "Approved" = "#117733", "Negative decision" = "#CC6677",
      "Approved for\nfaith expression" = "#C4AB31",
      "No decision" = "grey60", "Other" = "grey80"
    )
  ) +
  scale_colour_manual(
    values = c(
      "Approved" = "#117733", "Negative\ndecision" = "#B83D52",
      "Approved for\nfaith expression" = "#C4AB31",
      "No\ndecision" = "grey20", "Other" = "grey40"
    )
  ) +
  labs(
    title = title,
    subtitle = st,
    caption = cap
  ) +
  scale_x_continuous(breaks = c(500, 1000, 1500, 2000),
                     limits = c(-170, 2300),
                     expand = expansion(mult = c(0, 0.1), add = c(0, NA))) +
  scale_y_continuous(expand = expansion(0, 0)) +
  theme_void(base_size = 11, base_family = body_font) +
  coord_cartesian(clip = "off") +
  theme(
    legend.position = "none",
    plot.margin = margin(5, 5, 5, 5),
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
      margin = margin(b = 10, t = 0),
      family = body_font
    ),
    plot.caption = element_textbox_simple(
      colour = text_col,
      hjust = 0,
      halign = 0,
      margin = margin(b = 0, t = 10),
      family = body_font
    ),
    strip.text = element_textbox_simple(
      face = "bold",
      margin = margin(t = 10),
      size = rel(0.9)
    ),
    axis.text.x = element_text(family = body_font),
    axis.ticks.x.bottom = element_line(colour = text_col),
    panel.grid.minor = element_blank()
  ) +
  canvas(
    width = 7, height = 7,
    units = "in", bg = bg_col,
    dpi = 300
  ) -> p


# Save --------------------------------------------------------------------

save_ggplot(
  plot = p,
  file = file.path("2026", "2026-12-01", paste0("20261201", ".png"))
)
