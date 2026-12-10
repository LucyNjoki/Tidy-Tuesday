# *************************************************************************** #
# TidyTuesday 2026 Contribution
# Week 49: Shelter lifesaving by state in 2025
# Author: Njoki Njuki
# Date: 10.12.2026 (updated after a roast-my-chart review)
# *************************************************************************** #

# intro ----
# Data: "Shelter Lifesaving by State, 2025", compiled by Moe Kahok (Wagopedia)
# from Best Friends Animal Society releases. CC BY 4.0.
# https://github.com/rfordatascience/tidytuesday/blob/main/data/2026/2026-12-08/readme.md

# Load libraries ----
pacman::p_load(
  here,      # Builds file paths from the project folder
  rio,       # Imports and exports data in many formats
  skimr,     # Quick summary of each variable in the data
  tidyverse, # Data wrangling (dplyr, tidyr) and plotting (ggplot2)
  patchwork, # Combines several ggplots into one figure
  ggtext,    # Styled text (bold, colour, line breaks) in titles and labels
  ragg,      # High-quality PNG output with system fonts
  showtext,  # Loads Google Fonts (Fredoka, Nunito)
  tidylog    # Prints what each dplyr/tidyr step did (rows removed, joined, etc.)
)

# Import data ----
d <- readr::read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-08/shelter_lifesaving.csv"
) |>
  mutate(
    upper = as.logical(gap_is_upper_bound),
    nokill = as.logical(no_kill_statewide),
    ab = if_else(state == "District of Columbia", "DC",
                 state.abb[match(state, state.name)]
    )
  )

# (col, row) tile grid, row 0 at the top
grid <- tribble(
  ~ab, ~col, ~row,
  "AK", 0, 0, "ME", 11, 0, "VT", 10, 1, "NH", 11, 1,
  "WA", 1, 2, "ID", 2, 2, "MT", 3, 2, "ND", 4, 2, "MN", 5, 2, "IL", 6, 2, "WI", 7, 2, "MI", 8, 2, "NY", 9, 2, "RI", 10, 2, "MA", 11, 2,
  "OR", 1, 3, "NV", 2, 3, "WY", 3, 3, "SD", 4, 3, "IA", 5, 3, "IN", 6, 3, "OH", 7, 3, "PA", 8, 3, "NJ", 9, 3, "CT", 10, 3,
  "CA", 1, 4, "UT", 2, 4, "CO", 3, 4, "NE", 4, 4, "MO", 5, 4, "KY", 6, 4, "WV", 7, 4, "VA", 8, 4, "MD", 9, 4, "DE", 10, 4,
  "AZ", 2, 5, "NM", 3, 5, "KS", 4, 5, "AR", 5, 5, "TN", 6, 5, "NC", 7, 5, "SC", 8, 5, "DC", 9, 5,
  "OK", 4, 6, "LA", 5, 6, "MS", 6, 6, "AL", 7, 6, "GA", 8, 6,
  "HI", 0, 7, "TX", 4, 7, "FL", 9, 7
)

# palette: burgundy, light blush -> deep wine (log scale, 50 to 80k) --------
BG <- "#FBF7F3"
INK <- "#1F1A1B"
MUTED <- "#6E6264"
GRIDC <- "#EADFDF"
ACCENT <- "#8E2141"
GOOD <- "#2E7D5B"
GOOD_BG <- "#E3F0E8"
seq_cols <- c("#F2D7DA", "#E0A1AC", "#C25A70", "#8E2141", "#4E0B22")
gap_col <- function(g) {
  scales::gradient_n_pal(seq_cols)(
    scales::rescale(log10(pmax(g, 50)), from = log10(c(50, 80000)))
  )
}

# fonts: Fredoka (rounded, playful) for headlines + Nunito (rounded, readable) for text
font_add_google("Fredoka", "fredoka", regular.wt = 500, bold.wt = 700)
font_add_google("Nunito", "nunito", regular.wt = 500, bold.wt = 800)
showtext_auto()
showtext_opts(dpi = 200) # must match ggsave dpi
HEAD <- "fredoka"
FONT <- "nunito"
pt <- function(x) x / .pt # font size in points -> ggplot text size
lw <- function(x) x / 2.13 # line width in points -> ggplot linewidth
gmax <- max(d$gap)

# share of the national gap held by the South (US Census South region: 16 states + D.C.)
south <- c("TX", "OK", "AR", "LA", "MS", "AL", "TN", "KY", "WV",
           "VA", "MD", "DE", "DC", "NC", "SC", "GA", "FL")
south_pct <- round(sum(d$gap[d$ab %in% south]) / sum(d$gap) * 100)

# paw-print icon, drawn as polygons (no icon fonts or extra packages) ----
# one paw = a big pad + four toes; ~0.9 x 0.85 units at s = 1
paw_poly <- function(x, y, s = 1, id = "paw") {
  ell <- function(cx, cy, rx, ry, n = 40) {
    t <- seq(0, 2 * pi, length.out = n)
    tibble(px = cx + rx * cos(t), py = cy + ry * sin(t))
  }
  bind_rows(
    ell(0.00, -0.12, 0.30, 0.25), # pad
    ell(-0.34, 0.16, 0.11, 0.14), # toes
    ell(-0.13, 0.33, 0.11, 0.14),
    ell(0.13, 0.33, 0.11, 0.14),
    ell(0.34, 0.16, 0.11, 0.14),
    .id = "part"
  ) |>
    mutate(px = x + px * s, 
           py = y + py * s, 
           group = paste(id, part, sep = "_"))
}

# tiles ----
tiles <- d |>
  left_join(grid, by = "ab") |>
  mutate(
    cx = col, cy = -row, # flip so row 0 is on top
    side = pmax(0.92 * sqrt(gap / gmax), 0.035),
    big = side > 0.5 & !nokill,
    fill = gap_col(gap),
    sq_ymin = cy - 0.46, sq_ymax = cy - 0.46 + side,
    val = case_when(
      upper ~ "<50",
      gap >= 1000 ~ sprintf("%.1fk", gap / 1000),
      TRUE ~ scales::comma(gap)
    ),
    lab_y = if_else(big, sq_ymax - 0.17, cy + 0.30),
    val_y = if_else(big, lab_y - 0.20, cy + 0.12)
  )

ok <- filter(tiles, nokill)
gapd <- filter(tiles, !nokill)

# a small green paw inside each no-kill tile
ok_paws <- pmap_dfr(
  list(ok$cx, ok$cy, ok$ab),
  \(x, y, id) paw_poly(x, y - 0.06, s = 0.30, id = id)
)

# size key, in the empty space right of DC and GA (clear of the Florida tile)
key <- tibble(v = c(5000, 20000, 80000)) |>
  mutate(
    s = 0.92 * sqrt(v / gmax),
    xmin = 10.2 + cumsum(lag(s + 0.15, default = 0)),
    xmax = xmin + s, ymin = -6.3, ymax = -6.3 + s,
    fill = gap_col(v), lab = paste0(v / 1000, "k")
  )

# a faint paw-print trail walking across the empty space above the map
paw_rot <- function(x, y, s, id, angle = 0) {
  a <- angle * pi / 180
  paw_poly(0, 0, s, id) |>
    mutate(rx = px * cos(a) - py * sin(a),
           ry = px * sin(a) + py * cos(a),
           px = x + rx, py = y + ry)
}

trail <- tibble(i = 1:14) |>
  mutate(x = 0.2 + i * 0.85,
         y = 0.9 + if_else(i %% 2 == 0, 0.25, 0),   # left-right footsteps
         alpha = 0.04 + i * 0.015)                  # fades in as it walks

trail_shapes <- pmap_dfr(list(trail$x, trail$y, trail$i, trail$alpha),
                         \(x, y, i, a) paw_rot(x, y, 0.32, paste0("t", i), angle = -80) |>
                           mutate(alpha = a))

# tile map -------
p_map <- ggplot() +
  geom_polygon(data = trail_shapes, aes(px, py, group = group, alpha = alpha),
               fill = ACCENT) +
  scale_alpha_identity() +
  # empty cell outlines
  geom_tile(
    data = tiles, aes(cx, cy), width = 0.92, height = 0.92,
    fill = NA, colour = GRIDC, linewidth = lw(1.2)
  ) +
  # no-kill states: green tile, abbreviation, paw, label
  geom_tile(
    data = ok, aes(cx, cy), width = 0.92, height = 0.92,
    fill = GOOD_BG, colour = GOOD, linewidth = lw(1.8)
  ) +
  geom_text(
    data = ok, aes(cx, cy + 0.25, label = ab), family = HEAD,
    fontface = "bold", size = pt(11), colour = GOOD
  ) +
  geom_polygon(data = ok_paws, aes(px, py, group = group), fill = GOOD) +
  geom_text(
    data = ok, aes(cx, cy - 0.34), label = "no-kill", family = FONT,
    size = pt(8.5), colour = GOOD
  ) +
  # gap squares, anchored to the bottom of each cell
  geom_rect(data = gapd, aes(
    xmin = cx - side / 2, xmax = cx + side / 2,
    ymin = sq_ymin, ymax = sq_ymax, fill = fill
  )) +
  geom_text(
    data = gapd, aes(cx, lab_y,
                     label = ab,
                     colour = if_else(big, "white", INK),
                     size = if_else(big, pt(12), pt(10.5))
    ),
    family = HEAD, fontface = "bold"
  ) +
  geom_text(
    data = gapd, aes(cx, val_y,
                     label = val,
                     colour = if_else(big, "white", MUTED),
                     size = if_else(big, pt(10), pt(9))
    ),
    family = FONT
  ) +
  # "Why Texas?" note, in the empty space between AK and ME
  annotate("text",
           x = 1.0, y = 0.32, label = "Why Texas?", hjust = 0, vjust = 1,
           family = HEAD, fontface = "bold", size = pt(13), colour = ACCENT
  ) +
  annotate("text",
           x = 1.0, y = -0.05, hjust = 0, vjust = 1, lineheight = 1.25,
           label = paste0(
             "It has the biggest gap of any state, about 20% of the\n",
             "US total. Its 77% save rate is the lowest of the five\n",
             "states that publish one. Southern states together\n",
             "hold about ", south_pct, "% of the national gap."
           ),
           family = FONT, size = pt(10.5), colour = MUTED
  ) +
  # key
  annotate("text",
           x = 10.2, y = -5.15, label = "Square area = gap", hjust = 0,
           family = FONT, fontface = "bold", size = pt(9.5), colour = MUTED
  ) +
  geom_rect(data = key, aes(xmin = xmin, 
                            xmax = xmax, 
                            ymin = ymin, 
                            ymax = ymax, 
                            fill = fill)) +
  geom_text(
    data = key, aes((xmin + xmax) / 2, -6.52, label = lab),
    family = FONT, size = pt(10), colour = MUTED
  ) +
  scale_fill_identity() +
  scale_colour_identity() +
  scale_size_identity() +
  coord_equal(xlim = c(-0.6, 12.1), 
              ylim = c(-8.0, 0.6), 
              expand = FALSE, 
              clip = "off") +
  theme_void()

# Texas vs the 36 smallest, as paw pictograms (1 paw = 1,000 animals) ------
tx <- d$gap[d$ab == "TX"]
rest_total <- d |>
  slice_min(gap, n = 36, with_ties = FALSE) |>
  pull(gap) |>
  sum()

PER_ROW <- 6
paws <- bind_rows(
  tibble(i = seq_len(round(tx / 1000)) - 1, grp = "tx"),
  tibble(i = seq_len(round(rest_total / 1000)) - 1, grp = "rest")
) |>
  mutate(
    x = i %% PER_ROW + if_else(grp == "rest", PER_ROW + 2, 0),
    y = i %/% PER_ROW,
    id = paste(grp, i)
  )

paw_shapes <- pmap_dfr(
  list(paws$x, paws$y, paws$id, paws$grp),
  \(x, y, id, g) paw_poly(x, y, s = 0.88, id = id) |> mutate(grp = g)
)

col_x <- c(tx = (PER_ROW - 1) / 2, rest = (PER_ROW - 1) / 2 + PER_ROW + 2)
top_row <- paws |>
  group_by(grp) |>
  summarise(top = max(y))

(p_paws <- ggplot() +
    geom_polygon(
      data = paw_shapes,
      aes(px, py,
          group = group,
          fill = if_else(grp == "tx", gap_col(tx), "#C25A70")
      )
    ) +
    annotate("segment",
             x = -0.6, xend = 2 * PER_ROW + 1.6, y = -0.6, yend = -0.6,
             colour = INK, linewidth = lw(1)
    ) +
    annotate("text",
             x = col_x[["tx"]], y = top_row$top[top_row$grp == "tx"] + 0.8,
             label = scales::comma(tx), vjust = 0,
             family = HEAD, fontface = "bold", size = pt(15), colour = INK
    ) +
    annotate("text",
             x = col_x[["rest"]], y = top_row$top[top_row$grp == "rest"] + 0.8,
             label = scales::comma(rest_total), vjust = 0,
             family = HEAD, fontface = "bold", size = pt(15), colour = INK
    ) +
    annotate("text",
             x = col_x[["tx"]], y = -1.1, label = "Texas", vjust = 1,
             family = FONT, size = pt(11), colour = INK
    ) +
    annotate("text",
             x = col_x[["rest"]], y = -1.1,
             label = "35 states + D.C.\nwith the smallest gaps", vjust = 1, lineheight = 1.1,
             family = FONT, size = pt(11), colour = INK
    ) +
    annotate("text",
             x = -0.8, y = 17.0, label = "Animals needed to reach a 90% save rate",
             hjust = 0, vjust = 1, family = HEAD, fontface = "bold", size = pt(14), colour = INK
    ) +
    annotate("text",
             x = -0.8, y = 16.0, label = "Each paw = 1,000 dogs and cats",
             hjust = 0, vjust = 1, family = FONT, size = pt(10), colour = MUTED
    ) +
    scale_fill_identity() +
    coord_equal(
      xlim = c(-0.8, 2 * PER_ROW + 1.8), ylim = c(-2.4, 17.2),
      expand = FALSE, clip = "off"
    ) +
    theme_void(base_family = FONT) +
    theme(plot.margin = margin(0, 10, 0, 30)))

# Combine everything ------
title_md <- paste0(
  "<span style='font-size:15pt;color:", ACCENT, ";'>**US animal shelters, 2025**</span><br><br>",
  "<span style='font-size:30pt;color:", INK, ";'>**Texas has the biggest no-kill gap in the US**</span>"
)
subtitle_txt <- paste0(
  "The 'no-kill gap' is how many more dogs and cats a state's shelters would have needed to save in 2025 to reach a 90% save rate.\n",
  "Each square's area shows that state's gap. Nationally, the gap is about 395,000 animals, and just three states (TX, CA, NC) hold 43% of it."
)
caption_txt <- paste0(
  "#TidyTuesday 2026 · Week 49  |  Data: Shelter Lifesaving by State, 2025 (Moe Kahok / Wagopedia, ",
  "from Best Friends Animal Society), CC BY 4.0  |  ID, MT, ND, WY reported as a gap under 50  |  Graphic: Njoki Njuki"
)

(final <- p_map + p_paws +
    plot_layout(widths = c(0.62, 0.30)) +
    plot_annotation(
      title = title_md, 
      subtitle = subtitle_txt, 
      caption = caption_txt,
      theme = theme(
        plot.background = element_rect(fill = BG, colour = NA),
        plot.title = element_markdown(family = HEAD, 
                                      lineheight = 0.6, 
                                      margin = margin(b = 14)),
        plot.subtitle = element_text(
          family = FONT, size = 12.5, colour = MUTED,
          lineheight = 1.4, margin = margin(b = 15)
        ),
        plot.caption = element_text(
          family = FONT, size = 9, colour = MUTED, hjust = 0,
          margin = margin(t = 10)
        ),
        plot.margin = margin(35, 35, 25, 35)
      )
    ) &
    theme(plot.background = element_rect(fill = BG, colour = NA))
)

ggsave("wk49-shelter_gap_tidytuesday.png", final,
       device = ragg::agg_png,
       width = 16, height = 10.2, units = "in", dpi = 200, bg = BG   # was 10.6; back up if the map shrinks
)