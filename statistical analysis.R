music <- read.csv("music_genre.csv", stringsAsFactors = FALSE)
data <- subset(music, music_genre %in% c("Rap", "Classical"))
data$popularity <- as.numeric(data$popularity)
data <- subset(data, !is.na(popularity))
data$music_genre <- factor(data$music_genre, levels = c("Rap", "Classical"))

print(aggregate(popularity ~ music_genre, data = data, FUN = function(x) {
  c(n = length(x), mean = mean(x), sd = sd(x), median = median(x), iqr = IQR(x))
}))

print(var.test(popularity ~ music_genre, data = data))
print(t.test(popularity ~ music_genre, data = data, alternative = "two.sided", var.equal = FALSE))
print(wilcox.test(popularity ~ music_genre, data = data, alternative = "two.sided"))

rap <- data$popularity[data$music_genre == "Rap"]
cls <- data$popularity[data$music_genre == "Classical"]
s_pooled <- sqrt(((length(rap) - 1) * var(rap) + (length(cls) - 1) * var(cls)) / (length(rap) + length(cls) - 2))
cat("Cohen's d:", (mean(rap) - mean(cls)) / s_pooled, "\n")