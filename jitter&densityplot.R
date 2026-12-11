head(music_data)
library(ggplot2)
library(dplyr)

filtered_data <- music_data %>%
  filter(music_genre %in% c("Rap", "Classical"))
ggplot(filtered_data, aes(x = music_genre,
                          y = popularity,
                          color = music_genre)) +
  geom_jitter(width = 0.2, height = 0, alpha = 0.3) +
  labs(
    title = "Popularity of Rap and Classical Music",
    x = "Music Genre",
    y = "Popularity Score",
    color = "Music Genre"
  ) +
  theme_minimal()
ggplot(filtered_data, aes(x = popularity,
                          fill = music_genre)) +
  geom_density(alpha = 0.5) +
  labs(
    title = "Popularity Distribution of Rap and Classical Music",
    x = "Popularity Score",
    y = "Probability Density",
    fill = "Music Genre"
  ) +
  theme_minimal()