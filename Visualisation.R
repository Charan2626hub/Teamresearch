
library(tidyverse)
music <- read.csv("music_genre.csv", stringsAsFactors = FALSE)

data <- music %>%
  filter(music_genre %in% c("Rap", "Classical"))

theme_set(theme_minimal(base_size = 13))
cols <- c("Rap" = "steelblue", "Classical" = "darkorange")

# ---- 3. Summary statistics ------------------------------------------
summary_stats <- data %>%
  group_by(music_genre) %>%
  summarise(n          = n(),
            mean_pop   = mean(popularity),
            sd_pop     = sd(popularity),
            se_pop     = sd_pop / sqrt(n),
            ci_lower   = mean_pop - 1.96 * se_pop,
            ci_upper   = mean_pop + 1.96 * se_pop)
print(summary_stats)

# =====================================================================
# GRAPH 1: Bar chart - mean popularity (with 95% confidence interval)
# =====================================================================
g1 <- ggplot(summary_stats, aes(x = music_genre, y = mean_pop, fill = music_genre)) +
  geom_col(width = 0.5) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), width = 0.15) +
  geom_text(aes(label = round(mean_pop, 1)), vjust = -1.2) +
  scale_fill_manual(values = cols) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(title    = "Mean Popularity: Rap vs Classical",
       subtitle = "Error bars = 95% confidence interval (n = 5,000 tracks per genre)",
       x = "Music genre",
       y = "Mean popularity (score, 0-100)") +
  theme(legend.position = "none")

print(g1)
ggsave("graph1_bar_mean_popularity.png", g1, width = 7, height = 5, dpi = 300)

# =====================================================================
# GRAPH 2: Histogram - distribution of popularity for each genre
# =====================================================================
g2 <- ggplot(data, aes(x = popularity, fill = music_genre)) +
  geom_histogram(binwidth = 5, colour = "white") +
  facet_wrap(~ music_genre, ncol = 1) +
  scale_fill_manual(values = cols) +
  labs(title = "Distribution of Popularity: Rap vs Classical",
       x = "Popularity (score, 0-100)",
       y = "Number of tracks (count)") +
  theme(legend.position = "none")

print(g2)
ggsave("graph2_histogram_popularity.png", g2, width = 7, height = 6, dpi = 300)

# =====================================================================
# GRAPH 3: Boxplot - popularity spread and median for each genre
# =====================================================================
g3 <- ggplot(data, aes(x = music_genre, y = popularity, fill = music_genre)) +
  geom_boxplot(width = 0.5, outlier.alpha = 0.3) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "white") +
  scale_fill_manual(values = cols) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(title    = "Popularity Spread: Rap vs Classical",
       subtitle = "Line = median; white diamond = mean",
       x = "Music genre",
       y = "Popularity (score, 0-100)") +
  theme(legend.position = "none")

print(g3)
ggsave("graph3_boxplot_popularity.png", g3, width = 7, height = 5, dpi = 300)

