
# Library
library(tidyverse)
library(ggrepel)
library(ggtext)
library(ggplot2)
library(readxl)
library(ggeasy)

# Read in Data
Duck_Data <- read_excel("~/Documents/School/Junior Year/Fall24/Exploratory Cloud/Duck Infographic/Duck Data.xlsx")

# Clean
Duck_Data$State <- as.factor(Duck_Data$State)

Mallard <- Duck_Data[,c(1:3)]
Teal <- Duck_Data[,c(1,2,4)]
AllDuck <- Duck_Data[,c(1,2,5)]


# Mallard Plot
Mallard <- Mallard %>%
  group_by(State) %>%
  mutate(
    name_lab = if_else(Year == 2021, State, NA_character_)
  )


library(showtext)
font_add_google("Lato")
showtext_auto()

theme_set(theme_minimal(base_family = "Lato"))

theme_update(
  # Remove the grid lines that come with ggplot2 plots by default
  panel.grid = element_blank(),
  # Remove legend
  legend.position = "none",
  axis.title = element_blank(),
  axis.text = element_blank(),
  axis.ticks = element_blank(),
  panel.background = element_rect(fill = "transparent", color = NA), # Make panel background transparent
  plot.background = element_rect(fill = "transparent", color = NA)
)

plt <- ggplot(
  # The ggplot object has associated the data for the highlighted countries
  Mallard
) + 
  geom_line(
    aes(x = Year, y = Mallard.Harvested, color = State),
    size = 1.5
  ) +
  scale_color_manual(values = c("SD" = "springgreen4", "MN" = "orange"))

plt <- plt + 
  geom_text_repel(
    aes(color = State, label = name_lab, x = Year, y = Mallard.Harvested),
    family = "Lato",
    fontface = "bold",
    size = 8,
    direction = "y",
    xlim = c(2020.8, NA),
    hjust = 0,
    segment.size = .7,
    segment.alpha = .5,
    segment.linetype = "dotted",
    box.padding = .4,
    segment.curvature = -0.1,
    segment.ncp = 3,
    segment.angle = 20
  ) +
  ## coordinate system + scales
  coord_cartesian(
    clip = "off",
    ylim = c(0,350000)
  ) +
  scale_x_continuous(
    expand = c(0, 0),
    limits = c(1999, 2023.5), 
    breaks = seq(2000, 2020, by = 5)
  ) +
  scale_y_continuous(
    expand = c(0, 0),
    breaks = seq(0,350000, by = 50000)
  )
plt + theme(aspect.ratio = 1.2)

# Teal Plot
Teal <- Teal %>%
  group_by(State) %>%
  mutate(
    name_lab = if_else(Year == 2021, State, NA_character_)
  )
  
plt2 <- ggplot(
  # The ggplot object has associated the data for the highlighted countries
  Teal
) + 
  geom_line(
    aes(x = Year, y = Teal.Harvested, color = State),
    size = 1.5
  ) +
  scale_color_manual(values = c("SD" = "springgreen4", "MN" = "tomato3"))

plt2 <- plt2 + 
  geom_text_repel(
    aes(color = State, label = name_lab, x = Year, y = Teal.Harvested),
    family = "Lato",
    fontface = "bold",
    size = 8,
    direction = "y",
    xlim = c(2020.8, NA),
    hjust = 0,
    segment.size = .7,
    segment.alpha = .5,
    segment.linetype = "dotted",
    box.padding = .4,
    segment.curvature = -0.1,
    segment.ncp = 3,
    segment.angle = 20
  ) +
  ## coordinate system + scales
  coord_cartesian(
    clip = "off",
    ylim = c(0,125000)
  ) +
  scale_x_continuous(
    expand = c(0, 0),
    limits = c(1999, 2023.5), 
    breaks = seq(2000, 2020, by = 5)
  ) +
  scale_y_continuous(
    expand = c(0, 0),
    breaks = seq(0,125000, by = 25000)
  )
plt2 + theme(aspect.ratio = 1.2)


