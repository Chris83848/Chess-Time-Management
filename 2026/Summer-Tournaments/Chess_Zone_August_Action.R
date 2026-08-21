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
  60, 60, 60, 60, 60, 59, 59, 59, 58, 57, 57, 57, 54, 50, 50, 45, 38, 37, 35, 32, 16, 10, 
  7, 5, 4, 3, 1, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
)

game1_df <- add_game(game1_times, "Game 1")

# Game 2 (example)
game2_times <- c(
  60, 60, 60, 60, 60, 60, 60, 59, 58, 58, 52, 51, 51, 45, 42, 35, 35, 31, 28, 21, 18, 13, 
  13, 6, 5, 5, 5, 4, 3, 2, 2, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 
  0, 0
)

game2_df <- add_game(game2_times, "Game 2")

game3_times <- c(
  60, 60, 60, 59, 59, 59, 59, 59, 57, 57, 52, 51, 46, 40, 31, 23, 23, 18, 18, 18, 17, 16, 16, 
  11, 10, 8, 8, 7, 7, 5, 5, 5, 4, 4, 3, 3, 3, 3, 3, 2, 2, 2, 2, 1, 1, 1, 1, 1, 1, 1, 1, 1
)

game3_df <- add_game(game3_times, "Game 3")

game4_times <- c(
  60, 59, 59, 58, 58, 56, 56, 55, 48, 45, 45, 37, 37, 31, 29, 26, 26, 23, 21, 19, 17, 13, 13, 
  10, 9, 8, 4, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 
  0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
)

game4_df <- add_game(game4_times, "Game 4")

# -------------------------------
# 4. COMBINE ALL DATA
# -------------------------------

plot_df <- bind_rows(
  game1_df,
  game2_df,
  game3_df,
  game4_df,
)

# -------------------------------
# 5. FILTER WHICH LINES TO SHOW
# -------------------------------

plot_df_filtered <- plot_df %>%
  filter(type %in% c("Ideal", "Game 1", "Game 2", "Game 3", "Game 4"))

# To hide a game, just remove it:
# filter(type %in% c("Ideal", "Game 1"))

# -------------------------------
# 6. CUSTOM COLORS
# -------------------------------

custom_colors <- c(
  "Ideal" = "black",
  "Game 1" = "green",
  "Game 2" = "red",
  "Game 3" = "lightgreen",
  "Game 4" = "darkred"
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
  
  # Change x-axis
  scale_x_continuous(
    breaks = seq(0, max(plot_df$move), by = 5),
    limits = c(0, 80)
  ) +
  
  scale_y_continuous(
    breaks = seq(0, 60, by = 10),
    limits = c(0, 60)
  ) +
  
  labs(
    title = "Chess Zone August Action Tournament Time Management Breakdown",
    x = "Move Number",
    y = "Minutes Left",
    color = "Game"
  ) +
  
  theme_minimal(base_size = 14)