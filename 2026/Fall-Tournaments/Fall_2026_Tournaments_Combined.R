library(ggplot2)
library(dplyr)

# -------------------------------
# 1. IDEAL LINE SETUP
# -------------------------------

slope <- -95 / 40
intercept <- 100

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
  90, 90, 90, 90, 88, 87, 86, 86, 85, 78, 75, 70, 63, 51, 47, 44, 39, 39, 30, 27, 26, 24, 
  21, 20, 3, 1, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
)

game1_df <- add_game(game1_times, "Game 1")

# Game 2 (example)
game2_times <- c(
  90, 90, 90, 90, 90, 89, 87, 87, 86, 79, 78, 76, 75, 74, 62, 60, 60, 57, 57, 57, 50, 47, 
  42, 41, 40, 32, 29, 29, 28, 20, 20, 16, 15, 13, 12, 11, 9, 8, 7, 4, 4, 3, 2, 2, 1, 0, 0, 
  0, 0, 0, 0, 0, 0, 0, 0, 0
)

game2_df <- add_game(game2_times, "Game 2")

game3_times <- c(
  90, 90, 90, 90, 90, 90, 89, 85, 85, 83, 83, 83, 76, 55, 50, 50, 49, 47, 44, 36, 32, 24, 
  21, 21, 19, 19, 17, 17, 17, 17, 16, 16, 15, 13, 13, 13
)

game3_df <- add_game(game3_times, "Game 3")

game4_times <- c(
  90, 90, 90, 90, 90, 90, 90, 90, 81, 78, 73, 64, 63, 61, 59, 57, 47, 46, 46, 42, 42, 41, 
  33, 14, 9, 6, 6, 5, 3, 2, 2, 1, 1, 1, 0, 0, 0
)

game4_df <- add_game(game4_times, "Game 4")

game5_times <- c(
  90, 90, 90, 90, 88, 87, 87, 87, 86, 82, 81, 79, 69, 63, 62, 54, 51, 42, 40, 39
)

game5_df <- add_game(game5_times, "Game 5")

game6_times <- c(
  100, 100, 100, 99, 99, 99, 99, 99, 99, 99, 98, 98, 97, 94, 81, 75, 70, 62, 55, 37, 30, 
  21, 19, 18, 10, 7, 4, 4, 2, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 
  0, 0, 0, 0, 0, 0
)

game6_df <- add_game(game6_times, "Game 6")

game7_times <- c(
  100, 100, 100, 100, 99, 99, 98, 96, 92, 91, 90, 88, 86, 78, 77, 75, 72, 68, 65, 62, 57, 
  56, 52, 50, 45, 44, 40, 35, 34, 33, 33, 26, 18, 17, 17, 11, 9, 7, 2, 0, 0, 0, 0, 0, 0
)

game7_df <- add_game(game7_times, "Game 7")

game8_times <- c(
  100, 100, 100, 100, 100, 100, 99, 99, 98, 93, 87, 78, 64, 55, 42, 40, 36, 34, 29, 29, 
  27, 24, 17, 14, 14, 12, 11, 3, 3, 1
)

game8_df <- add_game(game8_times, "Game 8")

game9_times <- c(
  100, 100, 100, 100, 100, 99, 95, 91, 89, 85, 82, 79, 77, 63, 54, 50, 47, 43, 42, 39, 
  24, 22, 20, 19, 12, 5, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
)

game9_df <- add_game(game9_times, "Game 9")

game10_times <- c(
  100, 100, 100, 100, 100, 99, 98, 97, 97, 97, 94, 91, 88, 80, 74, 55, 52, 45, 36, 30, 
  24, 19, 12, 12, 11, 9, 8, 8, 8, 5, 4, 3, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0
)

game10_df <- add_game(game10_times, "Game 10")

game11_times <- c(
  100, 100, 100, 100, 100, 100, 98, 97, 97, 95, 89, 84, 80, 77, 71, 62, 51, 47, 46, 45, 
  45
)

game11_df <- add_game(game11_times, "Game 11")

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
  game11_df
)

# -------------------------------
# 5. MAP GAMES TO OUTCOMES
# -------------------------------

outcome_map <- c(
  "Game 1"  = "Win",
  "Game 2"  = "Win",
  "Game 3"  = "Win",
  "Game 4"  = "Draw",
  "Game 5"  = "Draw",
  "Game 6"  = "Loss",
  "Game 7"  = "Draw",
  "Game 8"  = "Draw",
  "Game 9"  = "Loss",
  "Game 10" = "Win",
  "Game 11" = "Draw"
)

plot_df <- plot_df %>%
  mutate(outcome = outcome_map[type])

# -------------------------------
# 6. FILTER WHICH LINES TO SHOW
# -------------------------------

plot_df_filtered <- plot_df %>%
  filter(type %in% c("Game 1", "Game 2", "Game 3", "Game 4", "Game 5", "Game 6", "Game 7",
                     "Game 8", "Game 9", "Game 10", "Game 11"))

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
    limits = c(0, 83)
  ) +
  
  scale_y_continuous(
    breaks = seq(0, 100, by = 10),
    limits = c(0, 100)
  ) +
  
  labs(
    title = "Fall 2026 Tournaments Time Management Breakdown",
    x = "Move Number",
    y = "Minutes Left",
    color = "Result"
  ) +
  
  theme_minimal(base_size = 14)