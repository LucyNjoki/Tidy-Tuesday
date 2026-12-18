
# TidyTuesday 2020-05-05: Animal Crossing (villagers and user reviews)
# Author: Lucy Njoki

# Packages ------
library(tidyverse)
library(ggthemes)
library(extrafont)
library(tidytext)

extrafont::loadfonts(device = "win")

# Villagers data --------
villagers <- readr::read_csv("https://raw.githubusercontent.com/rfordatascience/tidytuesday/master/data/2020/2020-05-05/villagers.csv")

head(villagers, 10)

# explore
glimpse(villagers)
names(villagers)
sapply(villagers, function(x) sum(is.na(x)))

# convert to factors and drop the song column
new_data <- villagers %>%
  mutate(across(c(gender, species, personality, phrase), as.factor)) %>%
  select(-song)

head(new_data)

table(new_data$personality, new_data$gender)

# Personality by gender ---------------------------------------------------
theme_set(theme_tufte())

persn <- new_data %>%
  count(gender, personality, name = "Count") %>%
  group_by(gender) %>%
  mutate(Percent = round(Count * 100 / sum(Count), 2)) %>%
  ungroup()

persn

p1 <- ggplot(persn, aes(x = gender, y = Percent, fill = personality)) +
  geom_col(position = position_dodge(width = 0.6), width = 0.6) +
  coord_flip()+
  geom_text(aes(label = paste0(Percent, "%")),
            position = position_dodge(width = 0.6),
            vjust = 1.2, size = 2.3, colour = "black", hjust = 0.5) +
  labs(x = "Gender", y = "Percent",
       title = "Distribution of Personalities of the Villagers by Gender") +
  scale_fill_brewer(palette = "Set1") +
  theme(plot.title  = element_text(family = "Calibri Light", size = rel(1.2), hjust = 0.5),
        axis.line   = element_line(colour = "black", linewidth = 0.5),
        axis.text.x = element_text(family = "Calibri Light", size = rel(1.0), hjust = 0.5),
        axis.text.y = element_text(family = "Calibri Light", size = rel(1.0), hjust = 0.5))

p1

ggsave(here::here("output", "2020_wk19_animal_crossing.png"), 
       p1,
       width = 9, height = 5, dpi = 300,
       bg = "white")