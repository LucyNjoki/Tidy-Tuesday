# TidyTuesday 2020-06-09: Contributions by African-Americans over time
# Author: Lucy Njoki

# Packages ------
library(tidyverse)
library(extrafont)

# Load data ---------------------------------------------------------------
firsts <- readr::read_csv("https://raw.githubusercontent.com/rfordatascience/tidytuesday/master/data/2020/2020-06-09/firsts.csv")

head(firsts)

# Explore data ------------------------------------------------------------
glimpse(firsts)

# missing values per column
sapply(firsts, function(x) sum(is.na(x)))

# convert category to a factor
firsts <- firsts %>%
  mutate(category = as.factor(category))

# Shared theme ------------------------------------------------------------
firsts_theme <- theme(
  axis.line     = element_line(linewidth = 0.5, colour = "black"),
  plot.title    = element_text(family = "Calibri", size = rel(1.2),
                               face = "bold", hjust = 0.5),
  plot.subtitle = element_text(family = "Calibri", size = rel(1.2), hjust = 0.5),
  axis.title.x  = element_text(family = "Calibri", size = rel(1.0), hjust = 0.5),
  axis.title.y  = element_text(family = "Calibri", size = rel(1.0), hjust = 0.5)
)

# # Plot 1: distribution of achievements ------------------------------------
# p1 <- firsts %>%
#   count(category, sort = TRUE) %>%
#   mutate(category = fct_reorder(category, n)) %>%
#   ggplot(aes(x = n, y = category)) +
#   geom_col(width = 0.6, fill = "darkgreen") +
#   geom_text(aes(label = n), size = 4, hjust = -0.1) +
#   labs(caption = "plot:@lucy_njokinjuki",
#        title = "Distribution of achievements of African-Americans",
#        x = "Count", y = "Category") +
#   firsts_theme
# 
# p1

# Plot 2: distribution of achievements over time --------------------------
p2 <- ggplot(firsts, aes(x = year, fill = category)) +
  geom_histogram(binwidth = 10, boundary = 0) +
  facet_wrap(~ category, ncol = 2, scales = "free_y") +
  labs(caption = "plot:@lucy_njokinjuki",
       title = "Distribution of achievements of African-Americans over time",
       x = "Year", y = "Count") +
  firsts_theme +
  theme(strip.text = element_text(family = "Calibri", 
                                  face = "bold"),
        legend.position = "none")

p2
# Save
ggsave(here::here("output", "2020_wk24_African-Americans_achiev.png"), p2,
       width = 9, height = 5, dpi = 300,
       bg = "white")

