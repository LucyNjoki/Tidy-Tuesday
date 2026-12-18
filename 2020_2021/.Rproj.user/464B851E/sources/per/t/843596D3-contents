
# TidyTuesday 2020-06-16: Black slavery (US Census)
# Author: Lucy Njoki

# Packages ----
library(tidyverse)
library(extrafont)
library(patchwork)

options(scipen = 999) # prevent scientific numbers in the plot

# Load data -----
census <- readr::read_csv("https://raw.githubusercontent.com/rfordatascience/tidytuesday/master/data/2020/2020-06-16/census.csv")

head(census)
names(census)

# Explore data ----
glimpse(census)

# missing values per column
sapply(census, function(x) sum(is.na(x)))

# Summarise ----
cens_black <- census %>%
  group_by(year) %>%
  summarise(mean_free   = round(mean(black_free, na.rm = TRUE), 0),
            mean_slaves = round(mean(black_slaves, na.rm = TRUE), 0))

# Shared theme -----
census_theme <- theme(
  axis.line     = element_line(linewidth = 0.5, colour = "black"),
  plot.title    = element_text(family = "Calibri", size = rel(1.2),
                               face = "bold", hjust = 0.5),
  plot.subtitle = element_text(family = "Calibri", size = rel(1.2), hjust = 0.5),
  axis.title.x  = element_text(family = "Calibri", size = rel(1.0), hjust = 0.5),
  axis.title.y  = element_text(family = "Calibri", size = rel(1.0), hjust = 0.5)
)

# Plots ----
p1 <- ggplot(cens_black, aes(x = year, y = mean_free)) +
  geom_col(fill = "darkblue") +
  geom_text(aes(label = mean_free), size = 4, vjust = -0.25) +
  labs(caption = "plot:@lucy_njokinjuki",
       title = "Average number of free black population, 1790 - 1870",
       x = "Year", y = "Average") +
  census_theme

p2 <- ggplot(cens_black, aes(x = year, y = mean_slaves)) +
  geom_col(fill = "darkred") +
  geom_text(aes(label = mean_slaves), size = 4, vjust = -0.25) +
  labs(caption = "plot:@lucy_njokinjuki",
       title = "Average number of enslaved black population, 1790 - 1870",
       x = "Year", y = "Average") +
  census_theme

p1 + p2

# Save 
ggsave(here::here("output", "2020_wk25_census_black_population.png"),
       width = 12, height = 5, dpi = 300)
