# *************************************************************************** #
# TidyTuesday 2026 · Week 48: Documented Catholic Miracles
# Exploration: Which countries and centuries have the most documented miracles, and why?
# Author: Njoki Njuki
# *************************************************************************** #

pacman::p_load(tidyverse, ggtext, showtext, ragg, glue)

font_add_google("Cinzel", "cinzel", regular.wt = 500, bold.wt = 700)
font_add_google("Nunito", "nunito", regular.wt = 500, bold.wt = 800)
showtext_auto(); showtext_opts(dpi = 200)
HEAD <- "cinzel"; FONT <- "nunito"

BG <- "#16131F"; INK <- "#F3EBDD"; MUTED <- "#A9A3BC"; EMPTY <- "#211D2D"
pt <- function(x) x / .pt

m <- readr::read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-01/catholic_miracles.csv"
) |>
  mutate(year_ok = !is.na(year) & year >= 100)   # years < 100 look like parsing errors

# ---- 1. WHICH: country totals and the busiest country-century cells ----------
m |> count(country, sort = TRUE) |> print(n = 20)

cc <- m |>
  filter(year_ok, !is.na(country)) |>
  mutate(century = pmax(century, 10))            # lump the 10th century and earlier together

cc |> count(country, century, sort = TRUE) |> print(n = 20)

# ---- 2. WHY (hints only): which miracle types drive each top country? -----
top_n_countries <- 15
top <- cc |> count(country, sort = TRUE) |> slice_head(n = top_n_countries)

cc |>
  filter(country %in% top$country) |>
  count(country, category) |>
  group_by(country) |>
  mutate(share = round(n / sum(n) * 100)) |>
  arrange(country, desc(n)) |>
  print(n = Inf)

# ...and in each country's busiest century
cc |>
  filter(country %in% top$country) |>
  count(country, century, category) |>
  group_by(country, century) |>
  mutate(cell_total = sum(n)) |>
  group_by(country) |>
  filter(cell_total == max(cell_total)) |>
  arrange(desc(cell_total), country, desc(n)) |>
  print(n = Inf)

# ---- 3. Heatmap: top countries x century -----------------------------------
ord <- function(c) {
  suf <- case_when(c %% 100 %in% 11:13 ~ "th", c %% 10 == 1 ~ "st",
                   c %% 10 == 2 ~ "nd", c %% 10 == 3 ~ "rd", TRUE ~ "th")
  if_else(c == 10, "≤10th", paste0(c, suf))
}

heat <- cc |>
  filter(country %in% top$country) |>
  count(country, century) |>
  complete(country, century = 10:21, fill = list(n = 0)) |>
  left_join(rename(top, total = n), by = "country") |>
  mutate(country = fct_reorder(country, total))

totals <- distinct(heat, country, total)

p <- ggplot(heat, aes(century, country)) +
  geom_tile(aes(fill = if_else(n == 0, NA_real_, n)), colour = BG, linewidth = 1.2) +
  geom_text(aes(label = if_else(n > 0, as.character(n), ""),
                colour = if_else(n > 40, BG, INK)),
            family = FONT, size = pt(8.5)) +
  geom_text(data = totals, aes(x = 21.9, y = country, label = scales::comma(total)),
            hjust = 0, family = HEAD, fontface = "bold", size = pt(10), colour = INK) +
  scale_fill_gradientn(colours = c("#3A3150", "#7A5A3A", "#C68F2E", "#E3B23C", "#F7DF9A"),
                       trans = "sqrt", na.value = EMPTY, guide = "none") +
  scale_colour_identity() +
  scale_x_continuous(breaks = 10:21, labels = ord, position = "top",
                     expand = expansion(add = c(0.6, 1.6))) +
  coord_cartesian(clip = "off") +
  labs(
    title = glue("<span style='font-size:14pt;color:#E3B23C;'>Where and when</span><br><br>",
                 "<span style='font-size:26pt;color:{INK};'>**Documented miracles by country and century**</span>"),
    subtitle = glue("The {top_n_countries} countries with the most dated claims, all six categories combined. ",
                    "Brighter = more claims. Totals on the right.<br>",
                    "Claims with a missing or implausible year (below 100) are left out."),
    caption = "#TidyTuesday 2026 · Week 48  |  Data: Tony Galvan (Golden Dome Data Science), from MiracleHunter.com, the Carlo Acutis Eucharistic Miracles Exhibition and the Lourdes Medical Bureau  |  Graphic: Njoki Njuki",
    x = NULL, y = NULL
  ) +
  theme_minimal(base_family = FONT) +
  theme(
    plot.background  = element_rect(fill = BG, colour = NA),
    panel.grid       = element_blank(),
    axis.text.x.top  = element_text(colour = MUTED, size = 10),
    axis.text.y      = element_text(colour = INK, size = 11, family = HEAD, face = "bold"),
    plot.title.position = "plot",
    plot.title       = element_markdown(family = HEAD, lineheight = 0.6, margin = margin(b = 10)),
    plot.subtitle    = element_markdown(colour = MUTED, size = 11.5, lineheight = 1.4, margin = margin(b = 18)),
    plot.caption     = element_text(colour = MUTED, size = 8, hjust = 0, margin = margin(t = 16)),
    plot.caption.position = "plot",
    plot.margin      = margin(30, 50, 20, 30)
  )

ggsave("wk48-miracles_country_century.png", p, device = ragg::agg_png,
       width = 14, height = 10, units = "in", dpi = 200, bg = BG)
