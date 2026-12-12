
music_data <- read.csv(file.choose())


rap <- na.omit(music_data$popularity[
  music_data$music_genre %in% "Rap"])

classical <- na.omit(music_data$popularity[
  music_data$music_genre %in% "Classical"])


length(rap)
length(classical)

mean(rap)
mean(classical)


set.seed(123)


observed_diff <- mean(rap) - mean(classical)


combined <- c(rap, classical)


n_rap <- length(rap)


n_permutations <- 9999


permutation_diff <- replicate(n_permutations, {
  
  shuffled <- sample(combined)
  
  group1 <- shuffled[1:n_rap]
  
  group2 <- shuffled[(n_rap + 1):length(combined)]
  
  mean(group1) - mean(group2)
})


p_value <- (sum(abs(permutation_diff) >=
                  abs(observed_diff)) + 1) /
  (n_permutations + 1)


cat("Observed mean difference:", observed_diff, "\n")
cat("Permutation p-value:", p_value, "\n")


if (p_value < 0.05) {
  print("Reject the null hypothesis")
} else {
  print("Fail to reject the null hypothesis")
}