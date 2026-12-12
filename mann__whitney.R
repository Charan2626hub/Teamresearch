
music_data <- read.csv(file.choose())


rap <- na.omit(music_data$popularity[
  music_data$music_genre %in% "Rap"])

classical <- na.omit(music_data$popularity[
  music_data$music_genre %in% "Classical"])


length(rap)
length(classical)


mean(rap)
mean(classical)



mann_whitney <- wilcox.test(
  rap,
  classical,
  alternative = "two.sided",
  paired = FALSE,
  exact = FALSE,
  correct = TRUE
)

print(mann_whitney)

p_value <- mann_whitney$p.value

if (p_value < 0.05) {
  print("Reject the null hypothesis")
} else {
  print("Fail to reject the null hypothesis")
}

mann_whitney <- wilcox.test(rap, classical, alternative = "two.sided", exact = FALSE)

print(mann_whitney)
mann_whitney$p.value