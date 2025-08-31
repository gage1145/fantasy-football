if (!requireNamespace("nflverse", quietly = TRUE)) install.packages("nflverse")
if (!requireNamespace("dplyr", quietly = TRUE)) install.packages("dplyr")
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")
library(nflverse)
library(dplyr)
library(ggplot2)



# 1. Load Player Stats ----------------------------------------------------



stats <- nflreadr::load_player_stats(seasons = 2024)



# 2. Apply Custom Scoring -------------------------------------------------



scored <- stats %>%
  mutate(
    fantasy_points = 
      passing_yards * 0.04 +
      passing_tds   * 4 +
      interceptions * -2 +
      
      rushing_yards * 0.1 +
      rushing_tds   * 6 +
      rushing_2pt_conversions * 6 +
      rushing_fumbles_lost * -2 +
      
      receptions    * 1 +
      
      receiving_yards * 0.1 +
      receiving_tds * 6 +
      receiving_2pt_conversions * 2 +
      receiving_fumbles_lost * -2 +
    
      special_teams_tds * 6 +
      sack_fumbles_lost * -2
  )



# 3. Summarize by Player --------------------------------------------------



summary <- scored %>%
  group_by(season, player_name, position, recent_team) %>%
  summarise(
    games = n(),
    total_fp = sum(fantasy_points, na.rm = TRUE),
    fp_per_game = mean(fantasy_points, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(games > 5) %>%   # filter out small samples (adjust as needed)
  arrange(desc(fp_per_game))



# 4. Compute VORP ---------------------------------------------------------



# Define replacement levels for 14-team league:
replacement_slots <- list(
  QB = 14,  # 1 starter per team
  RB = 28,  # 2 starters per team
  WR = 28,  # 2 starters per team
  TE = 14   # 1 starter per team
  # FLEX ignored for replacement since it's filled by best available
)

# Get replacement FP/game for each position
replacement_values <- summary %>%
  filter(position %in% names(replacement_slots)) %>%
  group_by(position) %>%
  slice_max(order_by = fp_per_game, n = replacement_slots[.$position][[1]], with_ties = TRUE) %>%
  summarise(replacement_fp = min(fp_per_game), .groups = "drop")

# Add VORP
rankings <- summary %>%
  left_join(replacement_values, by = "position") %>%
  mutate(VORP = fp_per_game - replacement_fp) %>%
  arrange(desc(VORP))


# 5. Tiering and Visualization
rankings %>%
  group_by(position) %>%
  filter(position != "FB") %>%
  mutate(
    tier = ntile(desc(VORP), 5)  # five tiers
  ) %>%
  ggplot(aes(x = VORP, fill = factor(tier))) +
  geom_histogram(bins = 15) +
  facet_wrap(~position, scales = "free_x") +
  theme_minimal() +
  labs(fill = "Tier")

rankings %>%
  filter(position != "FB") %>%
  ggplot(aes(x=position, y=VORP)) +
  geom_boxplot()



# 5. Output Draft Rankings ------------------------------------------------



# Top 10 overall
print(head(rankings, 10))

# Top 10 by position
rankings %>% filter(position == "RB") %>% head(10)
rankings %>% filter(position == "WR") %>% head(10)
rankings %>% filter(position == "QB") %>% head(10)
rankings %>% filter(position == "TE") %>% head(10)

# Save to CSV for draft cheat sheet
write.csv(rankings, "rankings.csv", row.names = FALSE)

message("✅ Draft rankings saved as draft_rankings_custom.csv")

