# The following function implements the probability mass function
# of the generative process claimed by the researcher

PMF_generative_process_researcher_claim <- function(k){
  probability_value <- ((10^k)*(exp(-10)))/factorial(k)
  return(probability_value)
}

Generative_process_researcher_claim <- function(n=1){
  infection_rate <- rpois(n,10)
  return(infection_rate)
}

# 4.1
ans1 <- PMF_generative_process_researcher_claim(100)
print(paste("P(100 infections):", ans1))

# 4.2
probabilities <- PMF_generative_process_researcher_claim(5:15)
ans2 <- sum(probabilities)
print(paste("P(infection between 5 and 15):", ans2))

# 4.3 
print("sample space = {0, 1, 2, 3, ... , n}, where n = total population")

# 4.4
k_values <- 0:35
probs <- PMF_generative_process_researcher_claim(k_values)

plot(k_values, probs, 
     type = "l", 
     main = "PMF of Infections (Researcher's Claim)", 
     xlab = "Number of Infections (k)", 
     ylab = "Probability",
     lwd = 2,
     col = "blue",
     ylim = c(0, 0.20)
)

points(k_values, probs, pch = 19, col = "blue")

# 4.5
observed <- c(18, 20, 23, 25, 22, 30, 11, 10, 23, 12)

plot(k_values, probs, 
     type = "l", 
     main = "PMF of Infections (Researcher's Claim)", 
     xlab = "Number of Infections (k)", 
     ylab = "Probability",
     lwd = 2,
     col = "blue",
     ylim = c(0, 0.20)
)

points(k_values, probs, pch = 19, col = "blue")

hist(observed, 
     freq = FALSE,
     col = "orange",
     add = TRUE,
     breaks = seq(0, 40, 1))

legend("topright", 
       legend = c("Researcher Claim", "Observed Data"), 
       col = c("blue", "orange"), 
       lty = c(1, 1), 
       lwd = c(2, 10))

# 4.6.1 
predictions_1 <- Generative_process_researcher_claim(n = 5)
cat("First 5 predictions:", predictions_1, "\n")

# 4.6.2
predictions_2 <- Generative_process_researcher_claim(n = 5)
# This prints the label, then the numbers, then a new line
cat("Next 5 predictions:", predictions_2, "\n")

are_same <- all(predictions_1 == predictions_2)
print(paste("Are the predictions the same?", are_same))
