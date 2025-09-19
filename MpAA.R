#load libraries 
library(patchwork)
library(ggplot2)
library(readxl)
library(tidyverse)
library(tidyr)
library(dplyr)

#load data
MpAA <- read_excel("~/Desktop/AP0708/MpAA.xlsx")

ggplot(data = MpAA, aes(Protein, MpAA)) +
  geom_bar(stat = "identity") +
  labs(title = "Mutations per Amino Acid (MpAA) for each protein",
       x = "Protein",
       y = "MpAA") +
  theme(panel.grid = element_blank()) +
  theme(plot.title = element_text(
    hjust = 0.5,
    face = "bold")) +
  theme(
    legend.title = element_text(
      face = "bold",
      hjust = 0.5
    ))