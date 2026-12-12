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
  100, 100, 100, 99, 99, 99, 99, 99, 99, 99, 98, 98, 97, 94, 81, 75, 70, 62, 55, 37, 30, 
  21, 19, 18, 10, 7, 4, 4, 2, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 
  0, 0, 0, 0, 0, 0
)

game1_df <- add_game(game1_times, "Game 1")

# Game 2 (example)
game2_times <- c(
  100, 100, 100, 100, 99, 99, 98, 96, 92, 91, 90, 88, 86, 78, 77, 75, 72, 68, 65, 62, 57, 
  56, 52, 50, 45, 44, 40, 35, 34, 33, 33, 26, 18, 17, 17, 11, 9, 7, 2, 0, 0, 0, 0, 0, 0
)

game2_df <- add_game(game2_times, "Game 2")

game3_times <- c(
  100, 100, 100, 100, 100, 100, 99, 99, 98, 93, 87, 78, 64, 55, 42, 40, 36, 34, 29, 29, 
  27, 24, 17, 14, 14, 12, 11, 3, 3, 1
)

game3_df <- add_game(game3_times, "Game 3")

game4_times <- c(
  100, 100, 100, 100, 100, 99, 95, 91, 89, 85, 82, 79, 77, 63, 54, 50, 47, 43, 42, 39, 
  24, 22, 20, 19, 12, 5, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
)

game4_df <- add_game(game4_times, "Game 4")

game5_times <- c(
  100, 100, 100, 100, 100, 99, 98, 97, 97, 97, 94, 91, 88, 80, 74, 55, 52, 45, 36, 30, 
  24, 19, 12, 12, 11, 9, 8, 8, 8, 5, 4, 3, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0
)

game5_df <- add_game(game5_times, "Game 5")

game6_times <- c(
  100, 100, 100, 100, 100, 100, 98, 97, 97, 95, 89, 84, 80, 77, 71, 62, 51, 47, 46, 45, 
  45
)

game6_df <- add_game(game6_times, "Game 6")

# -------------------------------
# 4. COMBINE ALL DATA
# -------------------------------

plot_df <- bind_rows(
  game1_df,
  game2_df,
  game3_df,
  game4_df,
  game5_df,
  game6_df
)

# -------------------------------
# 5. FILTER WHICH LINES TO SHOW
# -------------------------------

plot_df_filtered <- plot_df %>%
  filter(type %in% c("Ideal", "Game 1", "Game 2", "Game 3", "Game 4", "Game 5", "Game 6"))

# To hide a game, just remove it:
# filter(type %in% c("Ideal", "Game 1"))

# -------------------------------
# 6. CUSTOM COLORS
# -------------------------------

custom_colors <- c(
  "Ideal" = "black",
  "Game 1" = "red",
  "Game 2" = "blue",
  "Game 3" = "lightblue",
  "Game 4" = "darkred",
  "Game 5" = "green",
  "Game 6" = "darkblue"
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
    limits = c(0, 82)
  ) +
  
  scale_y_continuous(
    breaks = seq(0, 100, by = 10),
    limits = c(0, 100)
  ) +
  
  labs(
    title = "2026 North Carolina Open Tournament Time Management Breakdown",
    x = "Move Number",
    y = "Minutes Left",
    color = "Game"
  ) +
  
  theme_minimal(base_size = 14)