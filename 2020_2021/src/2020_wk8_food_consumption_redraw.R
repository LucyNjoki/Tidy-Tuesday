# *************************************************************************** #
# TidyTuesday 2020 Week 8: Food consumption and CO2 emissions (REDRAW, 2026)
# Author: Njoki Njuki
# Date: 18.12.2026
# *************************************************************************** #

# intro ----
# My 2020 chart, roasted with "Roast my chart" by Yan Holtz and Conor Healy
# (https://www.data-to-viz.com/ai-skills/roast-my-chart), then redrawn.
# Fixes: a title that states the finding, units on the values, horizontal bars
# so long names fit, sorted bars, one highlight colour instead of a rainbow,
# rounded numbers and a source line.
# Data: nu3 food carbon footprint index, contributed by Kasia Kulma
# https://github.com/rfordatascience/tidytuesday/tree/main/data/2020/2020-02-18

# Load libraries ----
pacman::p_load(
  here,      # Builds file paths from the project folder
  tidyverse, # Data wrangling and plotting
  ggtext,    # Styled text in titles
  showtext,  # Google Fonts
  scales     # Percent formatting
)

font_add_google("Lora", "lora")
font_add_google("DM Sans", "dmsans")
showtext_auto()
showtext_opts(dpi = 300)   # must match ggsave dpi

BURG  <- "#7A1233"
GREY  <- "#D9CDD2"
INK   <- "#1F1A1E"
MUTED <- "#6B5E66"

# Import data ----
food <- readr::read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2020/2020-02-18/food_consumption.csv"
)

# Wrangle ----
# Kenya has one row per food, so these are values, not averages
kenya <- food |>
  filter(country == "Kenya") |>
  mutate(
    food_category = recode(
      food_category,
      "Milk - inc. cheese"        = "Milk (incl. cheese)",
      "Nuts inc. Peanut Butter"   = "Nuts (incl. peanut butter)",
      "Wheat and Wheat Products"  = "Wheat",
      "Lamb & Goat"               = "Lamb & goat"
    ),
    share     = co2_emmission / sum(co2_emmission),
    highlight = food_category == "Beef",
    label     = if_else(co2_emmission < 1, "<1", comma(co2_emmission, accuracy = 1)),
    food_category = fct_reorder(food_category, co2_emmission)
  )

beef_share <- kenya |> filter(highlight) |> pull(share)

# CHECK THIS: should print 11 rows, Beef ~294 and ~55% share
print(kenya |> arrange(desc(co2_emmission)) |> select(food_category, co2_emmission, share))

# Plot ----
p <- ggplot(kenya, aes(x = co2_emmission, y = food_category, fill = highlight)) +
  geom_col(width = 0.68) +
  geom_text(
    aes(label = label, colour = highlight),
    hjust = 0, nudge_x = 4, size = 4, family = "dmsans"
  ) +
  scale_fill_manual(values = c(`TRUE` = BURG, `FALSE` = GREY), guide = "none") +
  scale_colour_manual(values = c(`TRUE` = BURG, `FALSE` = MUTED), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(
    title    = "Beef makes up over half of the CO2 from Kenya's diet",
    subtitle = glue::glue(
      "CO2 from each food, in kg per person per year. ",
      "Beef alone is {percent(beef_share, accuracy = 1)} of the total."
    ),
    caption  = "Data: nu3 food carbon footprint index, contributed by Kasia Kulma via TidyTuesday (2020, week 8) | Redrawn in 2026 by Njoki Njuki",
    x = NULL, y = NULL
  ) +
  theme_minimal(base_family = "dmsans", base_size = 13) +
  theme(
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.title    = element_text(family = "lora", face = "bold", size = 20, colour = INK),
    plot.subtitle = element_text(colour = MUTED, margin = margin(b = 14)),
    plot.caption  = element_text(colour = MUTED, size = 9, hjust = 0, margin = margin(t = 12)),
    axis.text.x   = element_blank(),
    axis.text.y   = element_text(colour = INK, size = 12),
    panel.grid    = element_blank(),
    axis.line.y   = element_line(colour = "#BBBBBB"),
    plot.background = element_rect(fill = "white", colour = NA),
    plot.margin   = margin(20, 24, 14, 20)
  )

p

# Save ----
ggsave(
  here::here("output", "2020_wk8_food_consumption_redraw.png"),
  p, width = 9, height = 6.2, dpi = 300, bg = "white"
)
