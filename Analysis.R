# =============================================================================
# 7COM1079 Team Research and Development Project - Group 61
# Dataset: Tour de France winners, 1903 to 2023
# Research question: Is there a correlation between the year of the
# Tour de France and its overall race length (km)?
# Packages: tidyverse and base R only (as required by the brief)
#
# Run from the project folder with:  Rscript Analysis.R > Rscript.log 2>&1
#
# Steps: load and merge the three data files -> clean -> check and save the
# dataset -> descriptive statistics -> scatter plot and histogram ->
# normality check -> correlation test and decision on H0.
#
# Outputs: Tour_Winners_clean.csv, scatter_plot.png,
#          histogram_race_length.png and (via the command above) Rscript.log
# =============================================================================

# ---- 1. Load packages and set the significance level ------------------------
# Start-up messages and "built under R version" warnings are hidden so that
# Rscript.log shows only the analysis output.
suppressWarnings(suppressPackageStartupMessages(library(tidyverse)))

# Significance level used for the normality checks and the correlation test
alpha <- 0.05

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

# ---- 4. Clean column names and text fields ----------------------------------
# read_csv() already removes spaces at the start and end of text values.
# Remaining issues: spaces inside some column names, two spellings of the
# same country, a misspelt country and a lower-case surname.
tour_winners <- tour_winners %>%
  rename_with(~ str_remove_all(.x, " ")) %>%       # e.g. "NAT _TT_wins" -> "NAT_TT_wins"
  rename(race_length_km = `Tour_overall_length_(km)`) %>%
  mutate(
    Country = recode(Country,
                     "USA"    = "United States",  # 7 rows used "USA"
                     "Dnmark" = "Denmark"),       # spelling error (1996)
    Winner  = recode(Winner, "Lance armstrong" = "Lance Armstrong")
  )

cat("Countries after cleaning:", n_distinct(tour_winners$Country), "\n")

# ---- 5. Check race length and report missing values -------------------------
# read_csv() reads race length as a number; the 1907 value stored as
# "\t4,488" in the file is read correctly as 4488 km.
# Check that race length is numeric, complete and in a realistic range.
stopifnot(is.numeric(tour_winners$race_length_km),
          !anyNA(tour_winners$race_length_km),
          all(between(tour_winners$race_length_km, 2000, 6000)))
cat("Race length (km): min", min(tour_winners$race_length_km),
    "| max", max(tour_winners$race_length_km), "\n")

# Count missing values in each column that has any (used in report 3.3 and 6.3)
missing_values <- colSums(is.na(tour_winners))
cat("Missing values per column:\n")
print(missing_values[missing_values > 0])

# ---- 6. Save the cleaned dataset --------------------------------------------
# One merged, cleaned file for the Canvas submission (the brief asks for the
# dataset file to be submitted with the report).
write_csv(tour_winners, "Tour_Winners_clean.csv", na = "")
cat("Saved Tour_Winners_clean.csv:", nrow(tour_winners), "rows,", ncol(tour_winners), "columns\n")

# ---- 7. Descriptive statistics for the two variables in the RQ --------------
# Year of the Tour and overall race length (km); used in report 3.2 and 3.3.
descriptive_stats <- tour_winners %>%
  pivot_longer(c(Year, race_length_km), names_to = "variable") %>%
  group_by(variable) %>%
  summarise(n      = n(),
            mean   = round(mean(value), 1),
            median = median(value),
            sd     = round(sd(value), 1),
            min    = min(value),
            max    = max(value))
cat("Descriptive statistics:\n")
print(descriptive_stats)

# ---- 8. Main plot: scatter plot of year against race length -----------------
# A scatter plot shows the relationship between two numeric variables,
# which suits a correlation research question. One point per Tour.
scatter_plot <- ggplot(tour_winners, aes(x = Year, y = race_length_km)) +
  geom_point(aes(colour = "Tour de France (one per year)"), size = 2) +
  # Straight trend line to show the overall direction of the relationship
  geom_smooth(aes(colour = "Linear trend line"), method = "lm", formula = y ~ x,
              se = FALSE, linewidth = 1) +
  scale_colour_manual(name   = NULL,
                      values = c("Tour de France (one per year)" = "steelblue",
                                 "Linear trend line"             = "firebrick")) +
  # Show points only for the Tours and a line only for the trend in the legend
  guides(colour = guide_legend(override.aes = list(shape    = c(NA, 16),
                                                   linetype = c("solid", "blank")))) +
  # Axes extend beyond the data (1903-2023, 2428-5745 km)
  scale_x_continuous(limits = c(1900, 2030), breaks = seq(1900, 2030, by = 10)) +
  scale_y_continuous(limits = c(2000, 6000), breaks = seq(2000, 6000, by = 500)) +
  labs(title    = "Overall race length of the Tour de France by year, 1903-2023",
       subtitle = "Each point is one Tour; no race was held in 1915-1918 or 1940-1946",
       x        = "Year of the Tour",
       y        = "Overall race length (km)") +
  theme_bw() +
  theme(legend.position = "bottom")

# ---- 9. Supplementary plot: histogram of race length ------------------------
# Shows the distribution of race length, which helps decide whether a
# normality-based (Pearson) or rank-based (Spearman) correlation test fits.
# Bins of 250 km, starting at 2000 km.
race_length_binwidth <- 250
race_length_mean <- mean(tour_winners$race_length_km)
race_length_sd   <- sd(tour_winners$race_length_km)
n_tours          <- nrow(tour_winners)

histogram_plot <- ggplot(tour_winners, aes(x = race_length_km)) +
  geom_histogram(aes(fill = "Number of Tours"), binwidth = race_length_binwidth,
                 boundary = 2000, colour = "white") +
  # Normal (bell) curve with the same mean and SD as the data, scaled from
  # density to counts (n x bin width) so it matches the height of the bars
  stat_function(aes(colour = "Normal distribution curve"),
                fun = function(x) dnorm(x, race_length_mean, race_length_sd) *
                                  n_tours * race_length_binwidth,
                linewidth = 1) +
  scale_fill_manual(name = NULL, values = c("Number of Tours" = "steelblue")) +
  scale_colour_manual(name = NULL, values = c("Normal distribution curve" = "firebrick")) +
  scale_x_continuous(limits = c(2000, 6000), breaks = seq(2000, 6000, by = 500)) +
  labs(title    = "Distribution of Tour de France overall race length, 1903-2023",
       subtitle = paste0("Bins of ", race_length_binwidth, " km; n = ", n_tours,
                         " Tours; normal curve: mean = ", round(race_length_mean),
                         " km, SD = ", round(race_length_sd), " km"),
       x        = "Overall race length (km)",
       y        = "Number of Tours") +
  theme_bw() +
  theme(legend.position = "bottom")

# ---- 10. Save both plots for the report -------------------------------------
# The report uses these R-generated images (not screenshots), as required.
ggsave("scatter_plot.png", scatter_plot, width = 8, height = 5.5, dpi = 300)
ggsave("histogram_race_length.png", histogram_plot, width = 8, height = 5.5, dpi = 300)
cat("Saved scatter_plot.png and histogram_race_length.png\n")

# ---- 11. Check normality to choose the correlation test ---------------------
# Pearson's correlation assumes both variables are approximately normally
# distributed; if either is not, Spearman's rank correlation is used instead.
# Shapiro-Wilk test (base R): p < alpha (0.05) means the data are not normal.
shapiro_year   <- shapiro.test(tour_winners$Year)
shapiro_length <- shapiro.test(tour_winners$race_length_km)
cat("Shapiro-Wilk test, Year:           W =", round(shapiro_year$statistic, 3),
    ", p =", signif(shapiro_year$p.value, 3), "\n")
cat("Shapiro-Wilk test, race length km: W =", round(shapiro_length$statistic, 3),
    ", p =", signif(shapiro_length$p.value, 3), "\n")

correlation_method <- if (shapiro_year$p.value < alpha || shapiro_length$p.value < alpha) {
  "spearman"
} else {
  "pearson"
}
cat("Chosen correlation test:", correlation_method, "\n")

# ---- 12. Correlation test: year vs overall race length ----------------------
# H0: there is no correlation between the year of the Tour and its race length.
# H1: there is a correlation between the year of the Tour and its race length.
# exact = FALSE: some race lengths are tied, so an exact Spearman p-value
# cannot be computed and the normal approximation is used.
correlation_result <- cor.test(tour_winners$Year, tour_winners$race_length_km,
                               method = correlation_method, exact = FALSE)
print(correlation_result)

# Decision: reject H0 if the p-value is below the significance level
cat("Decision at alpha =", paste0(alpha, ":"),
    if (correlation_result$p.value < alpha) "reject H0" else "do not reject H0", "\n")
