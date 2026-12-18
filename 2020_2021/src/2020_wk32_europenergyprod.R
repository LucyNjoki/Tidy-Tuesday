#******************************************************************************
#Purpose: TidyTuesday - European energy 
#Date: 8/6/2020
#Author: LNN
#******************************************************************************

#clearing the evironment
rm(list = ls(all = TRUE))
# to install ggdark pkg, use pak::pak("nsgrantham/ggdark")
# install_github() depreciated

#package load
suppressPackageStartupMessages({
  library(tidyverse)
  library(gganimate)
  library(ggdark)
  library(extrafont)
  library(fcuk)
  library(gifski)
  library(RColorBrewer)
})

#get the data
energy_types <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/master/data/2020/2020-08-04/energy_types.csv')

#explore data
energy_types %>%
  glimpse() %>%
  names

#merging columns
new_data <- energy_types %>%
  gather("year", "EnergyProduction", "2016", "2017", "2018")

#checking missing values
sapply(new_data, function(x)sum(is.na(x)))

new_data$year <- as.integer(new_data$year)

#remove nas
new_data2 <- new_data %>%
  filter(country_name != "NA")

sapply(new_data2, function(x)sum(is.na(x)))

#reorder country name
new_data3 <- new_data2 %>%
  mutate(country_name = fct_reorder(country_name, desc(EnergyProduction), .fun='sum'))

#plot
file_renderer(dir = ".", prefix = "gganim_plot", overwrite = FALSE)

# setwd("D:\\NJUKI\\Personal Projects\\Training\\R Training\\Tidyverse_Tuesday_Challenges\\European-Energy")

dark_classic <- theme_classic() +
  theme(
    plot.background  = element_rect(fill = "black", colour = NA),
    panel.background = element_rect(fill = "black", colour = NA),
    legend.background = element_rect(fill = "black", colour = NA),
    legend.key       = element_rect(fill = "black", colour = NA),
    text             = element_text(colour = "white"),
    axis.text        = element_text(colour = "grey85"),
    axis.line        = element_line(colour = "grey60"),
    axis.ticks       = element_line(colour = "grey60")
  )

(p1 <- ggplot(new_data3, aes(x = EnergyProduction, y = country_name, fill = type)) +
  geom_col(position = "stack") +
  labs(x = "Energy Production", y = NULL,
       title = "Energy Production by Country in the European Region",
       subtitle = "Year: {round(frame_time)}") +
  transition_time(year) +
  dark_classic)

options(scipen = 999) #turn off the scientific numbers

#save the plot
anim <- animate(p1, renderer = gifski_renderer(),
                width = 900, height = 700, res = 110,
                fps = 10, end_pause = 15)

anim_save(here("output", "2020_wk32_EuropeEnergyProductionPlot.gif"), animation = anim)
