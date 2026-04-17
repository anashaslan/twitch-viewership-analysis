# ==============================================================================
# RO1 Section 4.1: Prepare the RO1 Dataset
# Research Objective 1: Identify Popular Games on Twitch
# Purpose: Extract monthly Top-20, compute consistency & intensity metrics
# Author: Anas bin Mohd Haslan
# Date: 23 November 2025
# ==============================================================================

# Load required packages
library(tidyverse)
library(readxl)
library(lubridate)

# ==============================================================================
# STEP 1: Load and Prepare the Dataset
# ==============================================================================

cat("=== STEP 1: Loading Twitch Dataset ===\n")

# Read the raw dataset
twitch_raw <- read_excel("~/Documents/Anas_Master/FinalYearProject/dataset/twitch_dataset.xlsx", sheet = "Dataset (Raw)")

cat(sprintf("Loaded %d records from %d-%02d to %d-%02d\n",
            nrow(twitch_raw),
            min(twitch_raw$Year), min(twitch_raw$Month),
            max(twitch_raw$Year), max(10)))

# Create proper date variable (month_dt) if MonthYear is not already a date
# Since you have MonthYear column, we'll use it and create a backup month_dt
twitch_prepared <- twitch_raw %>%
  mutate(
    # Create month_dt as proper date object
    month_dt = as.Date(MonthYear),
    # Also create a year-month string for grouping
    year_month = format(month_dt, "%Y-%m")
  ) %>%
  # Ensure data types are correct
  mutate(
    Rank = as.integer(Rank),
    Game = as.character(Game),
    Year = as.integer(Year),
    Month = as.integer(Month),
    Hours_watched = as.numeric(Hours_watched)
  )

cat("Created month_dt variable and verified data types.\n")

# ==============================================================================
# STEP 2: Filter to Time Window (Use All Available Data per Option B)
# ==============================================================================

cat("\n=== STEP 2: Time Window Filtering ===\n")

# Use all available data from Jan 2016 onwards
min_date <- as.Date("2016-01-01")
max_date <- max(twitch_prepared$month_dt, na.rm = TRUE)

twitch_filtered <- twitch_prepared %>%
  filter(month_dt >= min_date & month_dt <= max_date)

cat(sprintf("Time window: %s to %s\n", 
            format(min_date, "%B %Y"),
            format(max_date, "%B %Y")))
cat(sprintf("Total months: %d\n", 
            n_distinct(twitch_filtered$year_month)))
cat(sprintf("Total records: %d\n", nrow(twitch_filtered)))

# ==============================================================================
# STEP 3: Verify Game-Month Panel Structure
# ==============================================================================

cat("\n=== STEP 3: Panel Structure Verification ===\n")

panel_check <- twitch_filtered %>%
  group_by(year_month, month_dt) %>%
  summarise(
    n_games = n(),
    rank_min = min(Rank),
    rank_max = max(Rank),
    .groups = "drop"
  )

cat(sprintf("Games per month - Min: %d, Median: %d, Max: %d\n",
            min(panel_check$n_games),
            median(panel_check$n_games),
            max(panel_check$n_games)))

# Check for any duplicate Game-Month-Rank combinations
duplicates <- twitch_filtered %>%
  group_by(Game, year_month, Rank) %>%
  filter(n() > 1)

if(nrow(duplicates) > 0) {
  cat(sprintf("*** WARNING: %d duplicate Game-Month-Rank found ***\n", 
              nrow(duplicates)))
} else {
  cat("Panel structure verified. No duplicates detected.\n")
}

# ==============================================================================
# STEP 4: Extract Monthly Top-20 Games (Core RO1 Subset)
# ==============================================================================

cat("\n=== STEP 4: Extracting Monthly Top-20 Games ===\n")
Top = 200
# Filter to Rank <= 20 for each month
top20_monthly <- twitch_filtered %>%
  filter(Rank <= Top) %>%
  select(Game, year_month, month_dt, Year, Month, Rank, 
         Hours_watched, Hours_streamed, Peak_viewers, 
         Avg_viewers, Streamers) %>%
  arrange(year_month, Rank)

cat(sprintf("Total Top-200 records: %d\n", nrow(top20_monthly)))
cat(sprintf("Expected records (months x 20): %d\n", 
            n_distinct(twitch_filtered$year_month) * Top))
cat(sprintf("Unique games in Top-20: %d\n", 
            n_distinct(top20_monthly$Game)))

# Quick preview of first month Top-20
cat("\nFirst month Top-20 preview:\n")
first_month <- top20_monthly %>%
  filter(year_month == min(year_month)) %>%
  select(Rank, Game, Hours_watched, Avg_viewers)
print(first_month, n = Top)

# ==============================================================================
# STEP 5: Save Intermediate Dataset
# ==============================================================================

cat("\n=== STEP 5: Saving Intermediate Files ===\n")

# Save the monthly Top-20 dataset
write_csv(top20_monthly, "RO1_Top20_monthly.csv")
cat("Saved: RO1_Top20_monthly.csv\n")

# Also save the full filtered dataset for reference
write_csv(twitch_filtered, "RO1_full_filtered_data.csv")
cat("Saved: RO1_full_filtered_data.csv\n")

# ==============================================================================
# STEP 6: Descriptive Statistics of Top-20 Pool
# ==============================================================================

cat("\n=== STEP 6: Descriptive Statistics ===\n")

# Overall Top-20 summary
top20_summary <- top20_monthly %>%
  summarise(
    total_records = n(),
    unique_games = n_distinct(Game),
    total_months = n_distinct(year_month),
    mean_hours_watched = mean(Hours_watched, na.rm = TRUE),
    median_hours_watched = median(Hours_watched, na.rm = TRUE),
    sd_hours_watched = sd(Hours_watched, na.rm = TRUE),
    min_hours_watched = min(Hours_watched, na.rm = TRUE),
    max_hours_watched = max(Hours_watched, na.rm = TRUE)
  )

cat("\nTop-20 Pool Summary Statistics:\n")
print(top20_summary)

# How many times does each game appear in Top-20?
game_frequency <- top20_monthly %>%
  group_by(Game) %>%
  summarise(
    months_in_top20 = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(months_in_top20))

cat("\nTop 10 Most Frequent Games in Top-200:\n")
print(game_frequency, n = Top)

cat("\nDistribution of Top-20 Appearances:\n")
appearance_dist <- game_frequency %>%
  summarise(
    min_appearances = min(months_in_top20),
    q25_appearances = quantile(months_in_top20, 0.25),
    median_appearances = median(months_in_top20),
    q75_appearances = quantile(months_in_top20, 0.75),
    max_appearances = max(months_in_top20),
    games_appearing_once = sum(months_in_top20 == 1),
    games_appearing_12plus = sum(months_in_top20 >= 12),
    games_appearing_24plus = sum(months_in_top20 >= 24),
    games_appearing_48plus = sum(months_in_top20 >= 48)
  )
print(appearance_dist)

# ==============================================================================
# STEP 7: Temporal Overview - Top-20 by Year
# ==============================================================================

cat("\n=== STEP 7: Temporal Breakdown ===\n")

yearly_top20 <- top20_monthly %>%
  group_by(Year) %>%
  summarise(
    months_recorded = n_distinct(month_dt),
    unique_games = n_distinct(Game),
    total_hours_watched = sum(Hours_watched, na.rm = TRUE),
    avg_hours_per_game = mean(Hours_watched, na.rm = TRUE),
    .groups = "drop"
  )
cat("\nTop-20 Games by Year:\n")
print(yearly_top20)

# ==============================================================================
# COMPLETION MESSAGE
# ==============================================================================

cat("\n" , rep("=", 80), "\n", sep = "")
cat("RO1 SECTION 4.1 COMPLETE\n")
cat(rep("=", 80), "\n", sep = "")
cat("\nSummary of Outputs:\n")
cat("1. top20_monthly dataframe - Monthly Top-20 games (in memory)\n")
cat("2. RO1_Top20_monthly.csv - Saved CSV for traceability\n")
cat("3. RO1_full_filtered_data.csv - Full filtered dataset for reference\n")
cat("\nNext Step: Proceed to RO1 Section 4.2 to compute game-level metrics.\n")
cat(rep("=", 80), "\n", sep = "")