#QUESTION 1 STATS MODELLING II GROUP PROJECT
#Question: Which Player characteristics predict injury?

#Set working directory to the folder containing league_players.csv before running
#Load the data
players <- read.csv("league_players.csv")

str(players)
summary(players)
players$position <- factor(players$position)

#Display the first 6 values (To test they've been loaded correctly)
head(players)

# Create age groups so we can see how injury rates change with age.
# Intervals are (16,22], (22,28], (28,36], so the groups are
# 17-22, 23-28 and 29-36. Edit the breaks if you prefer other cut-offs.
players$age_group <- cut(players$age,
                         breaks = c(16, 22, 28, 36),
                         labels = c("17-22", "23-28", "29-36"))

# ---- 1. NUMERICAL SUMMARIES (for the Data paragraph) -------
nrow(players)                 # number of players (620)
mean(players$injured)         # overall injury rate (about 0.185)
summary(players[, c("age", "bmi", "minutes_played",
                    "training_load", "prev_injuries")])
sum(players$injured)

# Count of players in each age group and in each previous-injury category.
# Check these are not too small before trusting the rates below.
table(players$age_group)
table(players$prev_injuries)

# ---- 2. HELPER FUNCTION: injury rate with a 95% CI ---------
# Takes a 0/1 vector and returns the proportion injured, the sample size,
# and a 95% Wilson confidence interval (prop.test gives this directly).
rate_ci <- function(x) {
  n  <- length(x)
  k  <- sum(x)
  ci <- prop.test(k, n, correct = FALSE)$conf.int
  c(rate = k / n, n = n, lower = ci[1], upper = ci[2])
}

# ---- 3. INJURY RATE BY AGE GROUP ---------------------------
# tapply applies rate_ci to the injured column within each age group.
# do.call(rbind, ...) turns the resulting list into a matrix.
age_tab <- do.call(rbind, tapply(players$injured, players$age_group, rate_ci))
age_tab

# ---- 4. INJURY RATE BY NUMBER OF PREVIOUS INJURIES ---------
prev_tab <- do.call(rbind, tapply(players$injured, players$prev_injuries, rate_ci))
prev_tab

# ---- 5. INJURY RATE BY TRAINING LOAD, SPLIT BY AGE GROUP ---
# Rate for every combination of age group and training load.
# This is the plot that shows why the model contains age:training_load.
rate_by_load <- tapply(players$injured,
                       list(players$training_load, players$age_group),
                       mean)
n_by_load <- table(players$training_load, players$age_group)

rate_by_load   # rows = training load, columns = age group
n_by_load      # sample sizes: cells with fewer than about 10 players are unreliable

# ---- 6. THE FIGURE: THREE PANELS ---------------------------
# par(mfrow = c(1, 3)) puts three plots side by side.
# mar sets the margins (bottom, left, top, right).
par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))

# --- Panel A: injury rate by age group, with 95% CIs ---
mid <- barplot(age_tab[, "rate"],
               ylim = c(0, 0.45),
               xlab = "Age group (years)",
               ylab = "Proportion injured",
               main = "A: Injury rate by age",
               col = "grey80")
# Vertical lines showing the confidence interval for each bar
arrows(mid, age_tab[, "lower"], mid, age_tab[, "upper"],
       angle = 90, code = 3, length = 0.05)
# Write the sample size above each bar
text(mid, age_tab[, "upper"] + 0.02, paste0("n=", age_tab[, "n"]), cex = 0.8)

# --- Panel B: injury rate by previous injuries, with 95% CIs ---
mid <- barplot(prev_tab[, "rate"],
               ylim = c(0, max(prev_tab[, "upper"]) + 0.1),
               xlab = "Number of previous injuries",
               ylab = "Proportion injured",
               main = "B: Injury rate by prev injuries",
               col = "grey80")
arrows(mid, prev_tab[, "lower"], mid, prev_tab[, "upper"],
       angle = 90, code = 3, length = 0.05)
text(mid, prev_tab[, "upper"] + 0.02, paste0("n=", prev_tab[, "n"]), cex = 1.0)

# --- Panel C: injury rate by training load, one line per age group ---
cols <- c("black", "blue", "red")
matplot(1:5, rate_by_load,
        type = "b",            # lines and points
        pch = 16, lty = 1, col = cols,
        xlab = "Training load",
        ylab = "Proportion injured",
        ylim = c(0, 0.7),
        main = "C: Injury rate by training load")
legend("topleft", legend = colnames(rate_by_load),
       col = cols, lty = 1, pch = 16, title = "Age group", bty = "n")

# Reset the plotting layout to a single panel
par(mfrow = c(1, 1))


formula_main <- injured ~ age + bmi + minutes_played +
  training_load + prev_injuries + position

fit_logit   <- glm(formula_main, data = players,
                   family = binomial(link = "logit"))

summary(fit_logit)

fit_age_load  <- update(fit_logit, . ~ . + age:training_load)
fit_prev_load <- update(fit_logit, . ~ . + prev_injuries:training_load)
fit_pos_load  <- update(fit_logit, . ~ . + position:training_load)

anova(fit_logit, fit_age_load,  test = "Chisq")
anova(fit_logit, fit_prev_load, test = "Chisq")
anova(fit_logit, fit_pos_load,  test = "Chisq")

AIC(fit_logit, fit_age_load, fit_prev_load, fit_pos_load)


fit_full <- glm(
  injured ~ age + bmi + minutes_played + training_load +
    prev_injuries + position +
    age:training_load + prev_injuries:training_load +
    position:training_load,
  data = players,
  family = binomial(link = "logit")
)

drop1(fit_full, test = "Chisq")

# Remove one term, refit, then re-run drop1 on the smaller model
# Remove training_load:position
fit_step2 <- update(fit_full, . ~ . - training_load:position)
drop1(fit_step2, test = "Chisq")

# Remove minutes_played
fit_step3 <- update(fit_step2, . ~ . - minutes_played)
drop1(fit_step3, test = "Chisq")

#Remove BMI
fit_step4 <- update(fit_step3, . ~ . - bmi)
drop1(fit_step4, test = "Chisq")

#Remove position
fit_step5 <- update(fit_step4, . ~ . - position)
drop1(fit_step5, test = "Chisq")

#Remove training_load:prev_injuries
fit_step6 <- update(fit_step5, . ~ . - training_load:prev_injuries)
drop1(fit_step6, test = "Chisq")

# AIC with and without previous injuries x training load (difference about 1.5)
AIC(fit_step5, fit_step6)

# ---- FINAL MODEL: centre age and training load at their means ----
# Centring makes the main effects describe an average player.
age_mean  <- mean(players$age)             # 25.06452
load_mean <- mean(players$training_load)   # 3.201613

players$age_centered           <- players$age - age_mean
players$training_load_centered <- players$training_load - load_mean

# Refit the final model with the centred variables
fit_final_centered <- glm(
  injured ~ age_centered + training_load_centered + prev_injuries +
    age_centered:training_load_centered,
  data = players,
  family = binomial(link = "logit")
)
summary(fit_final_centered)   # check: residual deviance 525.30, AIC 535.3

# ---- Odds ratios with 95% profile-likelihood confidence intervals ----
exp(cbind(OR = coef(fit_final_centered), confint(fit_final_centered)))

# ---- Training-load odds ratio at specific ages ----
# Re-centre age at each chosen value and refit. The training_load_centered row
# of each fit is then the effect of one extra unit of load at that age.
for (a in c(20, 25, 30, 35)) {
  players$age_at <- players$age - a
  fit_a <- glm(injured ~ age_at + training_load_centered + prev_injuries +
                 age_at:training_load_centered,
               data = players, family = binomial(link = "logit"))
  ci <- confint(fit_a)["training_load_centered", ]   # profile-likelihood 95% CI
  cat("Age", a, ": OR =", round(exp(coef(fit_a)["training_load_centered"]), 2),
      " 95% CI (", round(exp(ci[1]), 2), ",", round(exp(ci[2]), 2), ")\n")
}

# ---- Predicted injury risk: age 35, no previous injuries, load 3 vs 4 ----
newdat <- data.frame(
  age_centered = 35 - age_mean,
  training_load_centered = c(3, 4) - load_mean,
  prev_injuries = 0
)
round(predict(fit_final_centered, newdata = newdat, type = "response"), 2)

# Predicted injury probability for every player from the final model
players$fitted_risk <- fitted(fit_final_centered)

# Split players into 10 groups of similar size, ordered by predicted risk
players$risk_decile <- cut(players$fitted_risk,
                           breaks = quantile(players$fitted_risk, probs = seq(0, 1, 0.1)),
                           include.lowest = TRUE)

# Mean predicted vs observed injury rate in each group
calib <- data.frame(
  predicted = tapply(players$fitted_risk, players$risk_decile, mean),
  observed  = tapply(players$injured,     players$risk_decile, mean),
  n         = as.numeric(table(players$risk_decile))
)
calib
calib$observed*calib$n
calib$predicted*calib$n
# Points near the dashed line mean predictions match what happened
plot(calib$predicted, calib$observed, pch = 16, xlim = c(0, 0.7), ylim = c(0, 0.7),
     xlab = "Mean predicted risk", ylab = "Observed injury rate")
abline(0, 1, lty = 2)


#COOKS DISTANCE
cd <- cooks.distance(fit_final_centered)

# Plot each player's Cook's distance; the dashed line is the 4/n rule of thumb
plot(cd, type = "h", xlab = "Player (row number)", ylab = "Cook's distance")
abline(h = 4 / nrow(players), lty = 2)

max(cd)                              # the largest value
head(sort(cd, decreasing = TRUE))    # the six largest
players[which.max(cd), ]             # the most influential player

# Sensitivity check: refit without the five most influential players
top <- order(cd, decreasing = TRUE)[1:5]
fit_drop <- update(fit_final_centered, data = players[-top, ])
summary(fit_drop)   # do the coefficients and p-values change materially?

# (a) training_load as a factor: a separate effect for each level, each interacting with age
fit_factor <- glm(injured ~ age_centered * factor(training_load) + prev_injuries,
                  data = players, family = binomial(link = "logit"))

# (b) Add a quadratic term for age, and one for training load
fit_quadage  <- update(fit_final_centered, . ~ . + I(age_centered^2))
fit_quadload <- update(fit_final_centered, . ~ . + I(training_load_centered^2))

# Likelihood-ratio tests: does each extension improve on the final model?
anova(fit_final_centered, fit_factor,   test = "Chisq")
anova(fit_final_centered, fit_quadage,  test = "Chisq")
anova(fit_final_centered, fit_quadload, test = "Chisq")

# AIC: lower is better (the final model is 535.3)
AIC(fit_final_centered, fit_factor, fit_quadage, fit_quadload)