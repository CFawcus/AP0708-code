#load libraries 
library(patchwork)
library(ggplot2)
library(readxl)
library(tidyverse)
library(tidyr)
library(dplyr)

#plot 1
data <- read_excel("~/Desktop/AP0708/PosNeg graph data.xlsx")

# Create pivot table
pivot_table <- data %>%
  filter(Impact %in% c(-1, 1)) %>%    
  group_by(Protein, Impact) %>%
  tally(name = "Count") %>%
  pivot_wider(names_from = Impact, values_from = Count, values_fill = 0)

#data transformation
data2 <- pivot_table

colnames(data2) <- c("Protein", "Positive", "Negative")

data3 <- data2 %>%
  pivot_longer(cols = c(Positive, Negative), names_to = "Impact", values_to = "Value")

#Graph building
plot1 <- ggplot(data3, aes(x = Protein, y = Value, fill = Impact)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "A",
       x = "Protein",
       y = "Amount of mutations") +
  theme(panel.grid = element_blank()) +
  theme(plot.title = element_text(
    hjust = 0.5,
    face = "bold")) +
  theme(
    legend.title = element_text(
      face = "bold",
      hjust = 0.5
    ))

#plot 2
# data
AGD <- read_excel("~/Desktop/AP0708/affect graph data.xlsx")

# mutate data
AGD2 <- AGD %>%
  group_by(Protein, `Key Vocab`) %>%
  summarise(Count = n(), .groups = 'drop')

# plot combine
plot2 <- ggplot(AGD2, aes(x = Protein, y = Count, fill = `Key Vocab`)) +
  geom_bar(stat = "identity", position = position_dodge()) +
  scale_fill_manual(values = c(
    "Increased Drug resistance" = "#3cb043",
    "Increased Growth/Life cycle" = "#b0fc38",
    "Increased Immune escape" = "#3a5311",
    "Increased Infectivity" = "#3ded97",
    "Increased Replication" = "#32612d",
    "Increased Virulence" = "#b2d3c2",
    "Unknown/No Outcome" = "#757c88",
    "Increased Attenuation" = "#74b72e",
    "Decreased Drug resistance" = "#c71585",
    "Decreased Growth/Life cycle" = "#8806ce",
    "Decreased Immune escape" = "#6a5acd",
    "Decreased Infectivity" = "#ff00ff",
    "Decreased Replication" = "#702963",
    "Decreased Virulence" = "#6600ff"
  )) +
  scale_y_continuous(limits = c(0, 22), breaks = seq(0, 22, by = 2)) +
  labs(
    title = "B",
    x = "Protein",
    y = "Affect of mutation",
    fill = "Key Vocab"
  ) +
  theme_grey() +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5, face = "bold")) +
  theme(
    legend.title = element_text(
      face = "bold",
      hjust = 0.5
    )
  )

(plot1 / plot2) +
  plot_annotation(title = "Positive or Negative effect and Key Vocab", 
                  theme = theme(
                    plot.title = element_text(hjust = 0.5, face = "bold")))
                  
