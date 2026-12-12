# Import the dataset
music_data <- read.csv(file.choose())

# Extract popularity scores for Rap and Classical music
rap <- na.omit(music_data$popularity[
  music_data$music_genre %in% "Rap"])

classical <- na.omit(music_data$popularity[
  music_data$music_genre %in% "Classical"])

# Calculate sample sizes
length(rap)
length(classical)

# Calculate mean popularity
mean(rap)
mean(classical)


# Perform Mann-Whitney U test
mann_whitney <- wilcox.test(
  rap,
  classical,
  alternative = "two.sided",
  paired = FALSE,
  exact = FALSE,
  correct = TRUE
)

# Display test results
print(mann_whitney)

# Extract p-value
p_value <- mann_whitney$p.value

# Decision based on significance level
if (p_value < 0.05) {
  print("Reject the null hypothesis")
} else {
  print("Fail to reject the null hypothesis")
}

mann_whitney <- wilcox.test(rap, classical, alternative = "two.sided", exact = FALSE)

print(mann_whitney)
mann_whitney$p.value