# Course: EDF 6436 - Theory of Measurement

# Assignment: Classical Test Theory
# Author: Nguyet Hoang | hoangt@ufl.edu

# Set up R
library(tidyverse)
library(conflicted)
conflict_prefer("filter", "dplyr")
library(psych)
library(truncnorm)
library(CTT)
knitr::opts_chunk$set(echo = FALSE)
library(scales)
conflicts_prefer(psych::alpha)

# Read data
data <- read.csv("data/ToMassignment1data.csv", sep = ";", header = TRUE)
view(data)

# Inter-Item Correlation Matrix
inter_item_matrix <- cor(data, use = "pairwise.complete.obs")
inter_item_matrix_rounded <- round(inter_item_matrix, 2)
View(inter_item_matrix_rounded)

# Item Statistics
alpha_data <- alpha(data)

r_drop <- alpha_data$item.stats$r.drop
alpha_if_dropped <- alpha_data$alpha.drop$raw_alpha
item_difficulty <- alpha_data$item.stats$mean
item_statistics <- data.frame(
  item_difficulty = number(item_difficulty, accuracy = 0.01),
  r_drop = number(r_drop, accuracy = 0.001),
  alpha_if_dropped = number(alpha_if_dropped, accuracy = 0.001))
view(item_statistics)

# Cronbach's alpha
cronbach_alpha <- alpha_data$total$raw_alpha
print(paste("Cronbach's alpha:", number(cronbach_alpha, accuracy = 0.001)))

# Odd-Even Split-Half Reliability
# Group the items by their column numbers
odd_items <- seq(1, 20, by = 2)
even_items <- seq(2, 20, by = 2)
# Calculate the total score for odd and even items
score_odd <- rowSums(data[, odd_items], na.rm = TRUE)
score_even <- rowSums(data[, even_items], na.rm = TRUE)
# Calculate the correlation between the odd and even total scores
r_half <- cor(score_odd, score_even, use = "complete.obs")
# Apply the Spearman-Brown prophecy formula to estimate the reliability of the full test
r_full <- (2 * r_half) / (1 + r_half)
print(paste("Split-Half Reliability (Spearman-Brown corrected):", number(r_full, accuracy = 0.001)))

# Standard Error of Measurement (SEM)
alpha_val <- alpha_data$total$raw_alpha
total_scores <- rowSums(data, na.rm = TRUE)
sd_total <- sd(total_scores, na.rm = TRUE)
sem_val <- sd_total * sqrt(1 - alpha_val)
print(paste("Standard Error of Measurement (SEM):", number(sem_val, accuracy = 0.001)))
