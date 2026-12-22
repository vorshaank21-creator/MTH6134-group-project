ashford_matches <- read.csv("ashford_matches.csv")
head(ashford_matches)
str(ashford_matches)
#summarising goals scored ~ to understand the distribution of our response variables
summary(ashford_matches$goals_scored)

# Compare goals at home and away ~ comparing averge number of gaols to see whether there is an initial pattern
aggregate(goals_scored ~ home_away, data = ashford_matches, mean)

sum(ashford_matches$goals_scored)                                   
nrow(ashford_matches)                                                
aggregate(goals_scored ~ home_away, ashford_matches, var)           
aggregate(goals_scored == 0 ~ home_away, ashford_matches, mean) 
ashford_no8 <- subset(ashford_matches, !(home_away == "Home" & goals_scored == 8))
nrow(ashford_no8)
home_no8 <- ashford_no8$goals_scored[ashford_no8$home_away == "Home"]
mean(home_no8); var(home_no8)                                       

# check how goals vary with opponent rank
aggregate(goals_scored ~ opponent_rank, data= ashford_matches, mean)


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

drop1(poisson_model, test = "Chisq")                                 
pchisq(deviance(poisson_model), df.residual(poisson_model), lower.tail = FALSE)  
round(fitted(poisson_model), 2)                                      


#interpretation: ratw ratios with 95% CIs
exp(cbind(Estimate=coef(poisson_model),
          confint(poisson_model)))

exp(15 * confint(poisson_model)["opponent_rank", ])                  
exp(15 * coef(poisson_model)["opponent_rank"])                       
exp(cbind(Estimate = coef(poisson_interaction), confint(poisson_interaction)))  

#check model diagnostics 
plot(fitted(poisson_model),
     residuals(poisson_model, type= "deviance"),
     xlab = "Fitted", ylab = "Deviance residuals")
abline(h=0, lty=2)

plot(cooks.distance(poisson_model),type = "h",
     ylab="Cooks distance")
poisson_no8 <- update(poisson_model, data = ashford_no8)
summary(poisson_no8)

max(cooks.distance(poisson_model))                                  
exp(cbind(Estimate = coef(poisson_no8), confint(poisson_no8)))       
exp(15 * confint(poisson_no8)["opponent_rank", ])                    

#predicted goals at home and away 
newd <- expand.grid(opponent_rank = 1:24, home_away = c("Home", "Away"))
newd$pred <- predict(poisson_model, newd, type = "response")
newd[newd$opponent_rank %in% c(1, 5, 20, 24), ]

plot(goals_scored ~ opponent_rank, data = ashford_matches,
     col = ifelse(ashford_matches$home_away == "Home", "blue", "red"),
     pch = 19,
     xlab = "Opponent rank (1 = strongest)", ylab = "Goals scored")
pdf("q3_goals_plot.pdf", width = 7, height = 4.5)
plot(goals_scored ~ opponent_rank, data = ashford_matches,
     col = ifelse(ashford_matches$home_away == "Home", "blue", "red"),
     pch = 19, las = 1, cex.axis = 1.3, cex.lab = 1.3,
     xlab = "Opponent rank (1 = strongest)", ylab = "Goals scored")
lines(pred ~ opponent_rank, data = subset(newd, home_away == "Home"),
      col = "blue", lwd = 2)
lines(pred ~ opponent_rank, data = subset(newd, home_away == "Away"),
      col = "red", lwd = 2, lty = 2)
legend("topleft", c("Home", "Away"), col = c("blue", "red"),
       pch = 19, lty = 1:2, lwd = 2)
dev.off()

r <- rstandard(poisson_model, type = "deviance")
par(mfrow = c(1, 2))
plot(fitted(poisson_model), r, xlab = "Fitted values", ylab = "Std. deviance residuals"); abline(h = 0, lty = 2)
qqnorm(r); qqline(r)
par(mfrow = c(1, 1))
