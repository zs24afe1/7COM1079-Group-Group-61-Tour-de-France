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

# ---- 3. Merge the three files into one dataset ------------------------------
# Each file has one row per Tour, identified by Year and Tour_No.
# The Winner column is kept from file 1 only, to avoid duplicate columns.
tour_winners <- winners_profile %>%
  left_join(select(winners_pre_tour, -Winner), by = c("Year", "Tour_No")) %>%
  left_join(select(winners_titles, -Winner), by = c("Year", "Tour_No"))

# Check the merge: still one row per Tour (110 rows) and no duplicated Tours
stopifnot(nrow(tour_winners) == 110, !any(duplicated(tour_winners$Tour_No)))
cat("Merged dataset:    ", nrow(tour_winners), "rows,", ncol(tour_winners), "columns\n")
