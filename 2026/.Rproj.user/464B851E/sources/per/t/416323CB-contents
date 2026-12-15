# *************************************************************************** #
# TidyTuesday 2026 Contribution
# Week 50: Time magazine Person of the Year
# Author: Njoki Njuki
# Date: 15.12.2026 (updated after a roast-my-chart review)
# *************************************************************************** #

# intro ----
# Data: every Time Person of the Year since 1927, from Wikipedia,
# curated for TidyTuesday by Gabriela Palomo-Munoz.
# https://github.com/rfordatascience/tidytuesday/blob/main/data/2026/2026-12-15/readme.md
#
# Question: How many women have been named POTY compared to men,
# and in which fields? (field worked out from the `notes` column)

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
  glue,      # Builds text from data, e.g. the headline numbers
  tidylog    # Prints what each dplyr/tidyr step did (rows removed, joined, etc.)
)

# Import data ----
poty <- readr::read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-15/clean_table.csv"
)

# 1. Explore ----
# A note on the gender column:
# - Wikipedia has no gender field; the curator added "Man", "Woman" or
#   "Group, idea or object" by hand, based on how each person is publicly known.
# - These are labels given by someone else, not how each person describes
#   themselves, and a binary Man/Woman split may not fit everyone.
# - I keep the labels exactly as they are in the data so the work can be
#   reproduced, and I use them only to count picks, not to say anything about
#   anyone's identity.
# - Groups that include women (e.g. groups of activists or workers) are left
#   as groups, so the number of women is a lower bound.
# The gender column was added by hand, so look at it first
poty |> count(gender)

# Read every woman's notes yourself: there are only a few, so check them by eye
women <- poty |> filter(gender == "Woman")
women |> select(year, name, notes) |> print(n = Inf, width = Inf)

# Groups can include women (e.g. groups of activists or workers): worth a look
poty |> filter(str_detect(gender, "Group")) |> select(year, name) |> print(n = Inf)

# 2. Field from the notes ----
# First pass with keywords, checked in order (activism first, so a climate
# activist who "challenged world leaders" isn't labelled as politics)
women <- women |>
  mutate(field = case_when(
    str_detect(notes, regex("activis|climate|campaign|protest|rights|advoca", ignore_case = TRUE)) ~ "Activism",
    str_detect(notes, regex("queen|king|monarch|royal|abdicat|duchess", ignore_case = TRUE)) ~ "Royalty",
    str_detect(notes, regex("president|prime minister|chancellor|minister|politic|first lady|leader|government", ignore_case = TRUE)) ~ "Politics",
    str_detect(notes, regex("singer|music|actress|entertain|tour|film|artist|album", ignore_case = TRUE)) ~ "Entertainment",
    str_detect(notes, regex("ceo|business|company|entrepreneur|founder|tech", ignore_case = TRUE)) ~ "Business",
    str_detect(notes, regex("scien|doctor|medic|research", ignore_case = TRUE)) ~ "Science",
    TRUE ~ "Check by hand"
  ))

women |> select(year, name, field) |> print(n = Inf)

# CHECK THIS: keywords can misfire. After reading the notes above, fix any field
# by hand here, e.g.  tribble(~year, ~field_fixed, 1936, "Royalty")
fixes <- tribble(
  ~year, ~field_fixed,
  1937,  "Politics",   # named jointly with her husband, China's leader Chiang Kai-shek
  1936,  "Society"     # not royal herself; change after reading her notes if needed
)
women <- women |>
  left_join(fixes, by = "year") |>
  mutate(field = coalesce(field_fixed, field)) |>
  select(-field_fixed)

women |> count(field, sort = TRUE)

# 3. Plot: a timeline, one square per year ----
# my colours: burgundy, red violet, deep pink, black
BG      <- "#FBF7F3"
INK     <- "#111111"
MUTED   <- "#6E6264"
MAN     <- "#D9D2D4"
GROUP   <- "#EFE9EA"
WOMAN   <- "#C71585"   # red violet
BURG    <- "#800020"   # burgundy

font_add_google("Fredoka", "fredoka", regular.wt = 500, bold.wt = 700)
font_add_google("Nunito",  "nunito",  regular.wt = 500, bold.wt = 800)
showtext_auto()
showtext_opts(dpi = 200)   # must match ggsave dpi
HEAD <- "fredoka"
FONT <- "nunito"
pt <- function(x) x / .pt

# one square per year; a year with more than one row (e.g. a joint pick)
# counts as a woman's year if any of its picks is a woman
years <- poty |>
  group_by(year) |>
  summarise(kind = case_when(
    any(gender == "Woman", na.rm = TRUE) ~ "Woman",
    any(gender == "Man",   na.rm = TRUE) ~ "Man",
    TRUE                                 ~ "Group, idea or object"
  ))

# label positions set by hand so the close years (2015-2023) don't collide
# level = height above (+) or below (-) the strip; lab_x = where the label sits;
# hj = 0.5 centred, 1 right-aligned. A new woman in the data needs a row here too.
place <- tribble(
  ~year, ~level, ~lab_x, ~hj,
  1936,   1.7,   1936,  0.5,
  1937,  -1.7,   1937,  0.5,
  1952,   1.7,   1952,  0.5,
  1986,  -1.7,   1986,  0.5,
  2015,   1.7,   2011,  1,     # shifted left, right-aligned
  2019,  -1.7,   2017,  1,     # shifted left, right-aligned
  2020,   3.0,   2020,  0.5,   # higher, so its line passes Merkel's label
  2023,  -3.0,   2023,  0.5    # lower, so its line passes Thunberg's label
)

labs_w <- women |>
  arrange(year) |>
  left_join(place, by = "year") |>
  mutate(lab = glue("**{name}**<br>{year} · {field}"))

n_women <- nrow(women)

# the longest stretch with no woman, and how many came in the last decade
wy       <- sort(unique(women$year))
g        <- which.max(diff(wy))
gap      <- wy[g + 1] - wy[g] - 1
n_recent <- sum(women$year >= 2015)
n_men   <- sum(poty$gender == "Man", na.rm = TRUE)
n_group <- sum(!poty$gender %in% c("Man", "Woman"), na.rm = TRUE)
span    <- glue("{min(poty$year)}-{max(poty$year)}")

(p <- ggplot() +
  # leader lines from each woman's square to her label
  geom_segment(data = labs_w,
               aes(x = year, xend = lab_x, y = sign(level) * 0.55, yend = level * 0.8),
               colour = WOMAN, linewidth = 0.4) +
  # one square per year: women and men filled, groups drawn as outlines
  geom_tile(data = filter(years, kind != "Group, idea or object"),
            aes(year, 0, fill = kind), width = 0.85, height = 1) +
  geom_tile(data = filter(years, kind == "Group, idea or object"),
            aes(year, 0), width = 0.78, height = 0.93,
            fill = BG, colour = "#B9AFB2", linewidth = 0.4) +
  # the longest gap with no woman
  annotate("segment", x = wy[g] + 1.5, xend = wy[g + 1] - 1.5, y = 0.75, yend = 0.75,
           colour = WOMAN, linewidth = 0.3) +
  annotate("text", x = (wy[g] + wy[g + 1]) / 2, y = 0.95, vjust = 0,
           label = glue("{gap} years without a woman"),
           family = FONT, size = pt(10.5), colour = WOMAN) +
  geom_richtext(data = labs_w,
                aes(lab_x, level, label = lab, hjust = hj,
                    vjust = if_else(level > 0, 0, 1)),
                family = FONT, size = pt(12), colour = INK, lineheight = 1.15,
                fill = NA, label.colour = NA) +
  # decade labels under the strip
  annotate("text", x = seq(1930, 2020, by = 10), y = -0.85, label = seq(1930, 2020, by = 10),
           family = FONT, size = pt(10.5), colour = MUTED) +
  scale_fill_manual(values = c("Woman" = WOMAN, "Man" = MAN, "Group, idea or object" = GROUP),
                    breaks = c("Woman", "Man", "Group, idea or object")) +
  scale_y_continuous(limits = c(-4.2, 4.2)) +
  labs(
    title = glue(
      "<span style='font-size:14pt;color:{BURG};'>Time Person of the Year, {span}</span><br><br>",
      "<span style='font-size:28pt;color:{INK};'>**{n_women} women in {nrow(poty)} picks**</span>"
    ),
    subtitle = glue(
      "Each square is one year. Women are shown in <span style='color:{WOMAN};'>**pink**</span> ",
      "(in 1937 and 2020 they shared the title with a man). Men are shown in grey, and groups, ideas or objects as outlines.<br>",
      "{n_men} picks were men and {n_group} were groups. {n_recent} of the {n_women} women came in the last decade. ",
      "Each woman's field comes from the reason Time gave for choosing her."
    ),
    caption = glue(
      "#TidyTuesday 2026 · Week 50  |  Data: Wikipedia, curated by Gabriela Palomo-Munoz  |  Graphic: Njoki Njuki\n",
      "Gender labels were added by the dataset's curator and are used as published; groups that include women are counted as groups."
    ),
    fill = NULL, x = NULL, y = NULL
  ) +
  theme_void(base_family = FONT) +
  theme(
    plot.background   = element_rect(fill = BG, colour = NA),
    legend.position   = "none",   # colours are explained in the subtitle
    plot.title.position = "plot",
    plot.title        = element_markdown(family = HEAD, lineheight = 0.6, margin = margin(b = 10)),
    plot.subtitle     = element_markdown(colour = MUTED, size = 12, lineheight = 1.4, margin = margin(b = 10)),
    plot.caption      = element_text(colour = MUTED, size = 9.5, hjust = 0, lineheight = 1.4,
                                     margin = margin(t = 10)),
    plot.caption.position = "plot",
    plot.margin       = margin(30, 40, 20, 40)
  ))

ggsave("wk50-poty_women.png", p, device = ragg::agg_png,
       width = 14, height = 7, units = "in", dpi = 200, bg = BG)
