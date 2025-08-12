#load libraries
library(patchwork)
library(ggplot2)
library(readxl)
library(tidyverse)
library(tidyr)
library(dplyr)

#plot 1 
#data
study_type_data <- read_excel("~/Desktop/AP0708/study type data.xlsx")

#data transformation
STD <- study_type_data %>%
  pivot_longer(c('Theoretical', 'SBA', 'MBA', 'Cell line', 'Animal', 'Human', 'NC'), names_to = "Study_type", values_to = "Studies")

#totals
totals <- STD %>%
  group_by(Protein) %>%
  summarise(Total = sum(Studies))

#graph building
plot1 <- ggplot(data = STD, aes(x = Protein, y = Studies, fill = Study_type)) +
  geom_bar(stat="identity") +
  scale_y_continuous(limits = c(0, 60), breaks = seq(0, 60, by = 10)) +
  geom_text(data = totals, aes(x = Protein, y = Total, label = Total),
            vjust = -0.3, inherit.aes = FALSE) +
  labs(fill = "Study type") +
  labs(title = "A") +
  theme(plot.title = element_text(
    hjust = 0,
    face = "bold")) +
  theme(panel.grid = element_blank()) +
  theme(
    legend.title = element_text(
      face = "bold",
      hjust = 0.5
    )
  )

#plot 2 
#data
data <- data.frame(
  Group = rep(c("E", "C", "prM", "NS1", "NS2A", "NS2B", "NS3", "NS4A", "NS4B", "NS5"), each = 2),
  Status = rep(c("Accepted", "Rejected"), times = 10),
  Count = c(55, 205, 3, 5, 7, 78, 22, 76, 7, 26, 5, 46, 24, 80, 7, 15, 13, 39, 15, 72))

# Normalise
data_normalised <- data %>%
  group_by(Group) %>%
  mutate(Percent = Count / sum(Count))

# Pie cooking
plot2 <- ggplot(data_normalised, aes(x = "", y = Percent, fill = Status)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  facet_wrap(~ Group) +
  theme_void() +
  labs(title = "B") +
  theme(plot.title = element_text(
    hjust = 0,
    face = "bold")) +
  theme(strip.text = element_text(face = "bold")) + 
  labs(fill = "Decision") +
  theme(
    legend.title = element_text(
      face = "bold",
      hjust = 0.5
    )
  )

(plot1 / plot2) +
  plot_annotation(title = "Acceptance rate and Study type of papers", 
                  theme = theme(
                    plot.title = element_text(hjust = 0.5, face = "bold")))



