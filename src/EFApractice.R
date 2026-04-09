# Course: EDF 6436 - Theory of Measurement
# Assignment: EFA
# Author: Nguyet Hoang | hoangt@ufl.edu

# Set up R
library(tidyverse)
library(conflicted)
conflict_prefer("filter", "dplyr")
library(psych)
library(scales)
library(GPArotation)

# Read data
data <- read.csv("data/ToMassignment1data.csv", sep = ";", header = TRUE)
view(data)

# Univariate descriptives
describe(data)

# Step 1: Extract factors - report unrotated number of factors
# 1.1. Using principal components method for factor extraction
pc_result <- fa.parallel(data, fa = "pc")
pc_actual_eigenvalues <- pc_result$pc.values
pc_simulated_eigenvalues <- pc_result$pc.sim
pc_eigenvalues_table <- data.frame(
  Component = 1:length(pc_actual_eigenvalues),
  Actual_Eigenvalue = pc_actual_eigenvalues,
  Simulated_Eigenvalue = pc_simulated_eigenvalues
)
pc_eigenvalues_table
# With the principal components method, it suggests that the number of factors = 2
# 1.2. Using common factors model for factor extraction
cf_result <- fa.parallel(data, fa = "fa")
cf_result
cf_actual_eigenvalues <- cf_result$fa.values
cf_simulated_eigenvalues <- cf_result$fa.sim
cf_eigenvalues_table <- data.frame(
  Factor = 1:length(cf_actual_eigenvalues),
  Actual_Eigenvalue = cf_actual_eigenvalues,
  Simulated_Eigenvalue = cf_simulated_eigenvalues
)
cf_eigenvalues_table
# With the common factors model, it suggests that the number of factors = 5

# Step 2: Rotating the factors
# 2.1. Orthogonal rotation (Varimax)
ortho_result <- fa(data, nfactors = 2, rotate = "varimax")
print(ortho_result, cut = 0.4)

# 2.2. Oblique rotation (Oblimin)
oblique_result <- fa(data, nfactors = 5, rotate = "oblimin")
print(oblique_result, cut = 0.4)
