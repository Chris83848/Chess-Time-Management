library(ggplot2)
library(dplyr)

# -------------------------------
# 1. IDEAL LINE SETUP
# -------------------------------

slope <- -55 / 40
intercept <- 60

ideal_moves <- 0:60
ideal_time_raw <- intercept + slope * ideal_moves
ideal_time <- ifelse(ideal_time_raw > 0, ideal_time_raw, 0)
ideal_df <- data.frame(move = ideal_moves, time = ideal_time)

# -------------------------------
# 2. FUNCTION TO ADD A GAME
# -------------------------------

add_game <- function(times, name) {
  data.frame(
    move = 0:(length(times)-1),
    time = times,
    type = name
  )
}

# -------------------------------
# 3. ADD YOUR GAMES HERE
# -------------------------------

# Game 1 (example)
game1_times <- c(
  60, 59, 59, 59, 59, 57, 55, 52, 51, 48, 46, 36, 34, 23, 19, 15, 14
)

game1_df <- add_game(game1_times, "Game 1")

# Game 2 (example)
game2_times <- c(
  60, 60, 60, 59, 59, 59, 59, 59, 58, 55, 52, 50, 39, 36, 35, 27, 24, 22, 19, 17, 15, 
  9, 9, 8, 6, 4, 4, 3, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
)

game2_df <- add_game(game2_times, "Game 2")

game3_times <- c(
  60, 60, 59, 59, 59, 59, 59, 57, 57, 49, 40, 34, 20, 18, 16, 15, 13, 12, 12, 12, 10, 
  9, 8, 8, 6, 6, 6, 4, 4, 4, 3, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2
)

game3_df <- add_game(game3_times, "Game 3")

game4_times <- c(
  60, 60, 60, 60, 59, 59, 59, 58, 58, 56, 56, 45, 39, 36, 36, 31, 29, 29, 24, 20, 18, 
  16, 15, 7, 6, 5, 5, 4, 4, 4, 2
)

game4_df <- add_game(game4_times, "Game 4")

game5_times <- c(
  60, 60, 60, 60, 60, 59, 59, 59, 58, 57, 57, 57, 54, 50, 50, 45, 38, 37, 35, 32, 16, 10, 
  7, 5, 4, 3, 1, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
)

game5_df <- add_game(game5_times, "Game 5")

game6_times <- c(
  60, 60, 60, 60, 60, 60, 60, 59, 58, 58, 52, 51, 51, 45, 42, 35, 35, 31, 28, 21, 18, 13, 
  13, 6, 5, 5, 5, 4, 3, 2, 2, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 
  0, 0
)

game6_df <- add_game(game6_times, "Game 6")

game7_times <- c(
  60, 60, 60, 59, 59, 59, 59, 59, 57, 57, 52, 51, 46, 40, 31, 23, 23, 18, 18, 18, 17, 16, 16, 
  11, 10, 8, 8, 7, 7, 5, 5, 5, 4, 4, 3, 3, 3, 3, 3, 2, 2, 2, 2, 1, 1, 1, 1, 1, 1, 1, 1, 1
)

game7_df <- add_game(game7_times, "Game 7")

game8_times <- c(
  60, 59, 59, 58, 58, 56, 56, 55, 48, 45, 45, 37, 37, 31, 29, 26, 26, 23, 21, 19, 17, 13, 13, 
  10, 9, 8, 4, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
)

game8_df <- add_game(game8_times, "Game 8")

game9_times <- c(
  60, 60, 60, 59, 59, 59, 59, 59, 59, 58, 55, 54, 50, 48, 45, 44, 40, 35, 31, 23, 20, 19, 
  16, 15, 15, 14, 14, 13, 11, 10, 9, 7, 6, 6, 3, 2, 2, 2, 2, 1, 1, 1, 1, 0, 0, 0, 0, 0, 0, 
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
)

game9_df <- add_game(game9_times, "Game 9")

game10_times <- c(
  60, 60, 59, 59, 59, 59, 58, 56, 55, 54, 51, 47, 45, 31, 30, 22, 22, 17, 16, 11, 11, 9, 6, 
  5, 3, 3, 2, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
)

game10_df <- add_game(game10_times, "Game 10")

game11_times <- c(
  60, 59, 58, 58, 58, 57, 57, 56, 55, 53, 51, 49, 46, 44, 42, 41, 40, 36, 34, 34, 21, 16, 
  16, 16, 16, 7, 5, 2, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 
  0, 0, 0, 0, 0, 0
)

game11_df <- add_game(game11_times, "Game 11")

game12_times <- c(
  60, 60, 60, 60, 59, 59, 59, 59, 59, 58, 56, 50, 40, 33, 25, 23, 21, 16, 10, 8, 7, 6, 5, 
  5, 3, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
)

game12_df <- add_game(game12_times, "Game 12")

# -------------------------------
# 4. COMBINE ALL DATA
# -------------------------------

plot_df <- bind_rows(
  game1_df,
  game2_df,
  game3_df,
  game4_df,
  game5_df,
  game6_df,
  game7_df,
  game8_df,
  game9_df,
  game10_df,
  game11_df,
  game12_df
)

# -------------------------------
# 5. MAP GAMES TO OUTCOMES
# -------------------------------

outcome_map <- c(
  "Game 1"  = "Draw",
  "Game 2"  = "Draw",
  "Game 3"  = "Win",
  "Game 4"  = "Draw",
  "Game 5"  = "Win",
  "Game 6"  = "Loss",
  "Game 7"  = "Win",
  "Game 8"  = "Loss",
  "Game 9"  = "Win",
  "Game 10" = "Win",
  "Game 11" = "Loss",
  "Game 12" = "Draw"
)

plot_df <- plot_df %>%
  mutate(outcome = outcome_map[type])

# -------------------------------
# 6. FILTER WHICH LINES TO SHOW
# -------------------------------

plot_df_filtered <- plot_df %>%
  filter(type %in% c("Game 1", "Game 2", "Game 3", "Game 4", "Game 5", "Game 6", "Game 7",
                     "Game 8", "Game 9", "Game 10", "Game 11", "Game 12"))

# -------------------------------
# 7. CUSTOM COLORS (by outcome, not by game)
# -------------------------------

outcome_colors <- c(
  "Win"  = "green",
  "Draw" = "blue",
  "Loss" = "red"
)

# -------------------------------
# 8. PLOT
# -------------------------------

ggplot() +
  
  # Ideal line (background)
  geom_line(data = ideal_df,
            aes(x = move, y = time),
            color = "black",
            size = 1,
            alpha = 0.25) +
  
  # Game lines (foreground), grouped by game but colored by outcome
  geom_line(data = plot_df_filtered,
            aes(x = move, y = time, color = outcome, group = type),
            size = 1.3) +
  
  scale_color_manual(values = outcome_colors) +
  
  scale_x_continuous(
    breaks = seq(0, max(plot_df$move), by = 5),
    limits = c(0, 80)
  ) +
  
  scale_y_continuous(
    breaks = seq(0, 60, by = 10),
    limits = c(0, 60)
  ) +
  
  labs(
    title = "Summer 2026 Tournaments Time Management Breakdown",
    x = "Move Number",
    y = "Minutes Left",
    color = "Result"
  ) +
  
  theme_minimal(base_size = 14)