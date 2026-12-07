#Week 10 - GLLMs
library(lme4)

# 1. Load data
players <- read.csv("league_players.csv")
players$team <- factor(players$team)

# Inspect column names to confirm your exact predictors
str(players)

# 2. Fit a Random-Intercept Binomial GLMM (replace predictors with your actual columns)
# Example: modelling binary injury status with player covariates + random intercept for team
glmm_ri <- glmer(injured ~ age + minutes_played + (1 | team),
                 family = binomial,
                 data = players)
summary(glmm_ri)

# 3. Extract team-level BLUPs (random intercepts on the log-odds scale)
ranef(glmm_ri)$team

# 4. Test if a random slope (e.g. effect of minutes_played varying by team) is needed
glmm_rs <- glmer(injured ~ age + minutes_played + (minutes_played | team),
                 family = binomial,
                 data = players)
anova(glmm_ri, glmm_rs)

# 5. Diagnostics: Residuals vs Fitted & QQ-plot of Random Effects
plot(fitted(glmm_ri), residuals(glmm_ri, type = "pearson"),
     xlab = "Fitted values", ylab = "Pearson residuals")
abline(h = 0, lty = 2)

qqnorm(ranef(glmm_ri)$team[, "(Intercept)"], main = "QQ-Plot: Team Random Intercepts")
qqline(ranef(glmm_ri)$team[, "(Intercept)"])
