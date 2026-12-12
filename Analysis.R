# =============================================================================
# 7COM1079 Team Research and Development Project - Group 61
# Dataset: Tour de France winners, 1903 to 2023
# Research question: Is there a correlation between the year of the
# Tour de France and its overall race length (km)?
# Packages: tidyverse and base R only (as required by the brief)
# =============================================================================

# ---- 1. Load packages -------------------------------------------------------
library(tidyverse)

# ---- 2. Load the three original data files ----------------------------------
# File 1: winner profile (country, team, race length, age, body measurements)
winners_profile <- read_csv("Tour_Winners_data_1.csv", show_col_types = FALSE)

# File 2: winners' results before that Tour
winners_pre_tour <- read_csv("Tour_Winners_data_2.csv", show_col_types = FALSE)

# File 3: winners' career titles
winners_titles <- read_csv("Tour_Winners_data_3.csv", show_col_types = FALSE)

# Check that each file loaded with the expected number of rows and columns
cat("File 1 (profile):  ", nrow(winners_profile), "rows,", ncol(winners_profile), "columns\n")
cat("File 2 (pre-tour): ", nrow(winners_pre_tour), "rows,", ncol(winners_pre_tour), "columns\n")
cat("File 3 (titles):   ", nrow(winners_titles), "rows,", ncol(winners_titles), "columns\n")
