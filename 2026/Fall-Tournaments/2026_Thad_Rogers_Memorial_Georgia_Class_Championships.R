library(ggplot2)
library(dplyr)

# -------------------------------
# 1. IDEAL LINE SETUP
# -------------------------------

slope <- -85 / 40
intercept <- 90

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

# -------------------------------
# 4. COMBINE ALL DATA
# -------------------------------

plot_df <- bind_rows(
  game1_df,
  game2_df,
  game3_df,
  game4_df,
  game5_df
)

# -------------------------------
# 5. FILTER WHICH LINES TO SHOW
# -------------------------------

plot_df_filtered <- plot_df %>%
  filter(type %in% c("Ideal", "Game 1", "Game 2", "Game 3", "Game 4", "Game 5"))

# To hide a game, just remove it:
# filter(type %in% c("Ideal", "Game 1"))

# -------------------------------
# 6. CUSTOM COLORS
# -------------------------------

custom_colors <- c(
  "Ideal" = "black",
  "Game 1" = "green",
  "Game 2" = "lightgreen",
  "Game 3" = "darkgreen",
  "Game 4" = "blue",
  "Game 5" = "skyblue"
)

# -------------------------------
# 7. PLOT
# -------------------------------

ggplot() +
  
  # Ideal line (background)
  geom_line(data = ideal_df,
            aes(x = move, y = time),
            color = "black",
            size = 1,
            alpha = 0.25) +
  
  # Game lines (foreground)
  geom_line(data = plot_df_filtered %>% filter(type != "Ideal"),
            aes(x = move, y = time, color = type),
            size = 1.3) +
  
  scale_color_manual(values = custom_colors) +
  
  scale_x_continuous(
    breaks = seq(0, max(plot_df$move), by = 5),
    limits = c(0, 65)
  ) +
  
  scale_y_continuous(
    breaks = seq(0, 90, by = 10),
    limits = c(0, 90)
  ) +
  
  labs(
    title = "2026 Thad Rogers Memorial Georgia Class Championships Tournament Time Management Breakdown",
    x = "Move Number",
    y = "Minutes Left",
    color = "Game"
  ) +
  
  theme_minimal(base_size = 14)