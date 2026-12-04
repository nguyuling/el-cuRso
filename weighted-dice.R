roll <- function() {
  die <- 1:6
  probs <- c(1/8, 1/8, 1/8, 1/8, 1/8, 3/8)
  dice <- sample(die, size = 2, replace = TRUE, prob = probs)
  sum(dice)
}

rolls <- replicate(10000, roll())
qplot(rolls, binwidth = 1)

die <- 1:6
prob <- c("1" = 1/8, "2" = 1/8, "3" = 1/8, "4" = 1/8, "5" = 1/8, "6" = 3/8)

rolls <- expand.grid(die, die)
rolls$Sum <- rolls$Var1 + rolls$Var2
rolls$Prob1 <- prob[rolls$Var1]
rolls$Prob2 <- prob[rolls$Var2]
rolls$Prob <- rolls$Prob1 * rolls$Prob2
rolls