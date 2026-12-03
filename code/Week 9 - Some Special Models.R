#Week 9 - Some special models
library(MASS)

# 1. Load data and create the ordered factor: Loss < Draw < Win
matches <- read.csv("ashford_matches.csv")
matches$outcome <- factor(
  ifelse(matches$goals_scored > matches$goals_conceded, "Win",
         ifelse(matches$goals_scored == matches$goals_conceded, "Draw", "Loss")),
  levels = c("Loss", "Draw", "Win"),
  ordered = TRUE
)
matches$home_away <- factor(matches$home_away) # Reference level: "Away"

# 2. Fit the Proportional Odds model
polr.fit <- polr(outcome ~ home_away + opponent_rank, data = matches, Hess = TRUE)
summary(polr.fit)

# 3. Get Odds Ratios and p-values
exp(coef(polr.fit))
ctable <- coef(summary(polr.fit))
p_vals <- pnorm(abs(ctable[, "t value"]), lower.tail = FALSE) * 2
cbind(ctable, "p value" = p_vals)

# 4. Predicted probabilities for Home vs Away against an average opponent (rank 12)
new_data <- data.frame(home_away = c("Away", "Home"), opponent_rank = c(12, 12))
cbind(new_data, round(predict(polr.fit, newdata = new_data, type = "probs"), 3))