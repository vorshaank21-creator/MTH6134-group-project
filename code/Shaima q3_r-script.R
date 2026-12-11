ashford_matches <- read.csv("C:/Users/jmohs/Downloads/ashford_matches.csv")
head(ashford_matches)
str(ashford_matches)
#summarising goals scored ~ to understand the distribution of our response variables
summary(ashford_matches$goals_scored)

# Compare goals at home and away ~ comparing averge number of gaols to see whether there is an initial pattern
aggregate(goals_scored ~ home_away, data = ashford_matches, mean)

# check how goals vary with opponent rank
aggregate(goals_scored ~ opponent_rank, data= ashford_matches, mean)

#plot goals scored against opponent rank
plot(ashford_matches$opponent_rank,
     ashford_matches$goals_scored,
     xlab = "Opponent rank",
     ylab = "Goals scored",
     main = "Goals scored against opponent rank")
# plot shows Ashfors goals vary across opponent ranks, but there is not an obvious simple realtionship in the plot.

# Initial poisson regression model
poisson_model <- glm(goals_scored ~ home_away + opponent_rank,
                     data = ashford_matches,
                     family = poisson)
summary(poisson_model)

# check the models dispersion 
# dispersion statistic
sum(residuals(poisson_model, type = "pearson")^2) / 
  df.residual(poisson_model)

poisson_interaction <- glm(goals_scored ~ home_away * opponent_rank,
                               data = ashford_matches,
                               family = poisson)
summary(poisson_interaction)

# compare the two models to determine whether including the interaction improves the fit
anova(poisson_model, poisson_interaction, test = "Chisq")

#compare overall model fit
null_model <- glm(goals_scored ~ 1,
                  data = ashford_matches,
                  family = poisson)
     
anova(null_model, poisson_model, poisson_interaction,
      test = "Chisq")
AIC(null_model, poisson_model, poisson_interaction)


#interpretation: ratw ratios with 95% CIs
exp(cbind(Estimate=coef(poisson_model),
          confint(poisson_model)))


#check model diagnostics 
plot(fitted(poisson_model),
     residuals(poisson_model, type= "deviance"),
     xlab = "Fitted", ylab = "Deviance residuals")
abline(h=0, lty=2)

plot(cooks.distance(poisson_model),type = "h",
     ylab="Cooks distance")
poisson_no8 <- update(poisson_model, data=ashford_matches[-8,])
summary(poisson_no8)

#predicted goals at home and away 
newd <- expand.grid(opponent_rank = 1:24, home_away = c("Home", "Away"))
newd$pred <- predict(poisson_model, newd, type = "response")

plot(goals_scored ~ opponent_rank, data = ashford_matches,
     col = ifelse(ashford_matches$home_away == "Home", "blue", "red"),
     pch = 19,
     xlab = "Opponent rank (1 = strongest)", ylab = "Goals scored",
     main = "Goals scored by opponent rank: home vs away")
lines(pred ~ opponent_rank, data = subset(newd, home_away == "Home"),
      col = "blue", lwd = 2)
lines(pred ~ opponent_rank, data = subset(newd, home_away == "Away"),
      col = "red", lwd = 2, lty = 2)
legend("topleft", c("Home", "Away"), col = c("blue", "red"),
       pch = 19, lty = 1:2, lwd = 2)


