# *************************************************************************** #
# TidyTuesday 2026 Contribution
# Week 48: Documented Catholic Miracles
# Author: Njoki Njuki
# Date: 08.12.2026
# *************************************************************************** #

# intro ----
# Data: 1,990 documented Catholic miracles in six categories, curated by
# Tony Galvan (Golden Dome Data Science) from MiracleHunter.com, the Carlo Acutis
# Eucharistic Miracles Exhibition and the Lourdes Medical Bureau.
# https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-12-01
#
# Story: only Marian apparitions carry real, varied Church rulings
# (the other categories list one status for every row), so approval is shown
# for apparitions only. The other five get a "when did they happen" strip.
#
# Data notes found while exploring:
# - ~500 rows have a year below 100 (445 apparitions in the "1st century").
#   These look like year-parsing errors in the source, so they are treated as unknown.
# - approval_status for apparitions is free text (100+ wordings); it is grouped below.

# Load libraries ----
pacman::p_load(
  tidyverse,
  patchwork,
  ggtext,    # markdown text
  showtext,  # Google Fonts
  ragg,
  glue
)

# fonts: Cinzel (inscription-style capitals) for headlines + Nunito for text
font_add_google("Cinzel", "cinzel", regular.wt = 500, bold.wt = 700)
font_add_google("Nunito", "nunito", regular.wt = 500, bold.wt = 800)
showtext_auto()
showtext_opts(dpi = 200)   # must match ggsave dpi
HEAD <- "cinzel"
FONT <- "nunito"

# palette (dark, candle-lit) ----
BG    <- "#16131F"
INK   <- "#F3EBDD"
MUTED <- "#A9A3BC"
GRIDC <- "#2A2638"
GOLD  <- "#E3B23C"   # approved
RUST  <- "#C4553D"   # rejected
SLATE <- "#6A6684"   # no decision / other
LILAC <- "#8D88A8"   # other categories (no approval colouring)
pt <- function(x) x / .pt

# Import & clean ----
m <- readr::read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-01/catholic_miracles.csv"
) |>
  mutate(
    year_ok = !is.na(year) & year >= 100,          # years < 100 look like parsing errors
    ruling = case_when(
      str_detect(approval_status, regex("^\\s*approv|nihil obstat|worthy of belief|recogni[sz]ed by", ignore_case = TRUE)) &
        !str_detect(approval_status, regex("not approved|negative", ignore_case = TRUE)) ~ "Approved",
      str_detect(approval_status, regex("negative|not approved|not supernatural|not established|non constat|constat de non|condemn|reject|false|hoax",
                                        ignore_case = TRUE)) ~ "Rejected",
      TRUE ~ "No decision / other"
    ),
    ruling = factor(ruling, levels = c("No decision / other", "Rejected", "Approved"))  # approved sits at the base
  )

# CHECK THIS: how the free-text rulings were grouped (look at the "Rejected" and "other" ones)
m |>
  filter(category == "Marian Apparition") |>
  count(ruling, approval_status, sort = TRUE) |>
  print(n = 60)

# CHECK THIS too: post-1950 apparitions not counted as approved. Any real approvals here?
m |>
  filter(category == "Marian Apparition", year_ok, year >= 1950, ruling != "Approved") |>
  count(approval_status, sort = TRUE) |>
  print(n = 50)

app <- m |> filter(category == "Marian Apparition", year_ok)

START <- 1000
CUT   <- 1950

# headline numbers (apparitions with a usable year) ----
pre  <- app |> filter(year <  CUT)
post <- app |> filter(year >= CUT)
pct_pre  <- round(mean(pre$ruling  == "Approved") * 100)
pct_post <- round(mean(post$ruling == "Approved") * 100)

headline <- if (pct_post < pct_pre / 2) {
  "Fewer Marian apparitions get approved after 1950"
} else {
  "How the Church has ruled on visions of Mary"
}

# main panel: apparitions per decade, by ruling ----
app_dec <- app |>
  filter(year >= START, year <= 2029) |>
  mutate(decade = floor(year / 10) * 10) |>
  count(decade, ruling)

peak <- app_dec |> group_by(decade) |> summarise(total = sum(n)) |> slice_max(total, n = 1, with_ties = FALSE)
ymax <- peak$total

p_main <- ggplot(app_dec, aes(decade + 5, n, fill = ruling)) +
  geom_col(width = 8.5) +
  geom_vline(xintercept = CUT, colour = MUTED, linewidth = 0.4, linetype = "22") +
  annotate("text", x = CUT - 4, y = ymax * 0.55, label = CUT, hjust = 1, vjust = 1,
           family = FONT, size = pt(9.5), colour = MUTED) +
  annotate("text", x = peak$decade + 1, y = ymax * 1.06, label = glue("{peak$decade}s: {ymax} claims"),
           hjust = 1, vjust = 0.5, family = FONT, size = pt(9.5), colour = INK) +
  # before / after callout, in the empty top-left
  geom_richtext(data = tibble(x = START + 20, y = ymax * 0.72), aes(x, y), inherit.aes = FALSE,
           hjust = 0, vjust = 1,
           fill = NA, label.colour = NA, family = FONT, colour = MUTED, size = pt(12), lineheight = 1.5,
           label = glue(
             "Before {CUT}: <span style='color:{GOLD};font-size:22pt;font-family:{HEAD};'>**{pct_pre}%**</span> approved ",
             "<span style='font-size:10pt;'>({scales::comma(nrow(pre))} claims)</span><br>",
             "Since {CUT}: <span style='color:{GOLD};font-size:22pt;font-family:{HEAD};'>**{pct_post}%**</span> approved ",
             "<span style='font-size:10pt;'>({scales::comma(nrow(post))} claims)</span>"
           )) +
  scale_fill_manual(values = c("Approved" = GOLD, "Rejected" = RUST, "No decision / other" = SLATE)) +
  scale_x_continuous(breaks = seq(START, 2000, by = 100), labels = \(x) paste0(x, "s"),
                     limits = c(START, 2030), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12)), position = "right") +
  labs(x = NULL, y = NULL,
       tag = glue("<span style='font-family:{HEAD};font-size:14pt;color:{INK};'>**Marian apparitions**</span><br>",
                  "<span style='font-size:9.5pt;color:{MUTED};'>claims per decade</span>")) +
  theme_minimal(base_family = FONT) +
  theme(
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(colour = GRIDC, linewidth = 0.3),
    panel.grid.major.y = element_line(colour = GRIDC, linewidth = 0.3),
    axis.text.x = element_blank(),
    axis.text.y = element_text(colour = MUTED, size = 9),
    plot.tag = element_markdown(hjust = 0, lineheight = 1.3),
    plot.tag.position = c(0.005, 0.97)
  )

# strip: the other five categories, timing only ----
others <- m |>
  filter(category != "Marian Apparition", year_ok, year >= START, year <= 2029) |>
  mutate(decade = floor(year / 10) * 10)

other_lanes <- others |>
  count(category, name = "n_cat") |>
  arrange(desc(n_cat)) |>
  mutate(lane = glue("<span style='font-family:{HEAD};font-size:11pt;color:{INK};'>**{category}**</span>",
                     "<span style='font-size:9pt;color:{MUTED};'>&nbsp;&nbsp;·&nbsp;&nbsp;{n_cat}</span>"),
         lane = factor(lane, levels = lane))

p_strip <- others |>
  count(category, decade) |>
  left_join(other_lanes, by = "category") |>
  ggplot(aes(decade + 5, n)) +
  geom_col(width = 8.5, fill = LILAC) +
  facet_grid(lane ~ ., scales = "free_y", switch = "y") +
  scale_x_continuous(breaks = seq(START, 2000, by = 100), labels = \(x) paste0(x, "s"),
                     limits = c(START, 2030), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_family = FONT) +
  theme(
    panel.grid = element_blank(),
    panel.grid.major.x = element_line(colour = GRIDC, linewidth = 0.3),
    panel.spacing.y = unit(6, "pt"),
    axis.text.y = element_blank(),
    axis.text.x = element_text(colour = MUTED, size = 10, margin = margin(t = 6)),
    strip.placement = "outside",
    strip.text.y.left = element_markdown(angle = 0, hjust = 0, margin = margin(r = 10))
  )

# assemble ----
n_bad_year <- sum(!m$year_ok)
n_early    <- sum(m$year_ok & m$year < START)

title_md <- glue(
  "<span style='font-size:14pt;color:{GOLD};'>A thousand years of the miraculous</span><br><br>",
  "<span style='font-size:30pt;color:{INK};'>**{headline}**</span>"
)
subtitle_md <- glue(
  "Claimed apparitions of the Virgin Mary per decade, coloured by the Church's ruling: ",
  "<span style='color:{GOLD};'>**approved**</span>, <span style='color:{RUST};'>**rejected**</span> or ",
  "<span style='color:#B9B5CC;'>**no decision / other**</span>.<br>",
  "The other five categories have no comparable rulings in the data, so for them only the timing is shown."
)
caption_txt <- glue(
  "#TidyTuesday 2026 · Week 48  |  Data: Tony Galvan (Golden Dome Data Science), from MiracleHunter.com, ",
  "the Carlo Acutis Eucharistic Miracles Exhibition and the Lourdes Medical Bureau\n",
  "Not shown: {n_bad_year} claims with a missing or implausible year (below 100), {n_early} claims before {START}. ",
  "Each lower lane has its own scale.  |  Graphic: Njoki Njuki"
)

final <- p_main / p_strip +
  plot_layout(heights = c(1.25, 1)) +
  plot_annotation(
    title = title_md, subtitle = subtitle_md, caption = caption_txt,
    theme = theme(
      plot.title    = element_markdown(family = HEAD, lineheight = 0.6, margin = margin(b = 12)),
      plot.subtitle = element_markdown(family = FONT, colour = MUTED, size = 12, lineheight = 1.4,
                                       margin = margin(b = 20)),
      plot.caption  = element_text(family = FONT, colour = MUTED, size = 8.5, hjust = 0,
                                   lineheight = 1.4, margin = margin(t = 16)),
      plot.margin   = margin(35, 40, 25, 35)
    )
  ) &
  theme(plot.background  = element_rect(fill = BG, colour = NA),
        panel.background = element_rect(fill = BG, colour = NA))

ggsave("wk48-miracles.png", final, device = ragg::agg_png,
       width = 16, height = 11, units = "in", dpi = 200, bg = BG)
