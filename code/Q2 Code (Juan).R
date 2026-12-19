# =====================================================================
# Question 2: Do injury rates differ between teams once players are
# accounted for?
# Reproduces every number and both figures in the Question 2 report.
# Set the working directory to the folder containing league_players.csv.
# =====================================================================

# ---- 0. PACKAGES AND SETUP -------------------------------------------
# lme4 fits the random-intercept model (section 7). Install once with:
#   install.packages("lme4")
library(lme4)

players <- read.csv("league_players.csv")
players$team     <- factor(players$team)           # team as a categorical variable
players$position <- factor(players$position)       # DEF is the reference level

# Centre age and training load at their sample means
players$age_c  <- players$age - mean(players$age)
players$load_c <- players$training_load - mean(players$training_load)
round(c(mean_age = mean(players$age), mean_load = mean(players$training_load)), 1)  # 25.1, 3.2

str(players)                                       # check variable types
nrow(players)                                      # number of players (620)
nlevels(players$team)                              # number of teams (24)

overall <- mean(players$injured)                   # overall injury rate (0.185)
sum(players$injured); round(100 * overall, 1)     # 115 injured players, 18.5%
n_team  <- as.numeric(table(players$team))         # players per team (in the order of levels(team))
range(n_team)                                      # smallest and largest team (24 and 28)
mean(n_team)                                       # about 25 players per team (25.8)

# Model for the players' characteristics (the adjustment model; selected in section 4)
f_players <- injured ~ age_c * load_c + prev_injuries

# ---- 1. INJURY RATE BY TEAM (EXPLORATORY) ----------------------------
team_tab <- data.frame(
  team    = levels(players$team),
  injured = as.numeric(tapply(players$injured, players$team, sum)),  # injuries per team
  n       = n_team
)
team_tab$rate <- team_tab$injured / team_tab$n                       # injury rate per team

# 95% Wilson interval for each team's rate (prop.test without continuity correction)
ci <- t(mapply(function(k, n) prop.test(k, n, correct = FALSE)$conf.int,
               team_tab$injured, team_tab$n))
team_tab$lower <- ci[, 1]
team_tab$upper <- ci[, 2]
team_tab <- team_tab[order(team_tab$rate), ]       # sort from lowest to highest rate
team_tab      # Moorfield FC 8.3% (2/24), Grantwick FC 44.4% (12/27), Ashford United 16.0% (4/25)

# Which intervals exclude the overall rate? (only Grantwick FC)
team_tab$team[team_tab$lower > overall | team_tab$upper < overall]

# ---- 2. DO TEAMS DIFFER IN THE PLAYERS THEY HAVE? --------------------
player_vars <- c("age", "training_load", "prev_injuries")

# Average of each characteristic within each team
team_means <- aggregate(players[player_vars], by = list(team = players$team), FUN = mean)
team_means
round(range(team_means$training_load), 1)          # training load team means 2.7 to 3.7
team_means[team_means$team == "Grantwick FC", ]    # age 26.1, training load 3.6

# One-way ANOVA of each characteristic on team
for (v in player_vars) {
  p <- anova(lm(reformulate("team", v), data = players))[["Pr(>F)"]][1]
  cat(v, ": p =", round(p, 3), "\n")               # age 0.392, load 0.009, prev 0.874
}

# ---- 3. UNADJUSTED: DO RATES DIFFER BETWEEN TEAMS? -------------------
# Likelihood-ratio test (change in deviance) of injured ~ team against injured ~ 1
fit_null      <- glm(injured ~ 1,    data = players, family = binomial(link = "logit"))
fit_team_only <- glm(injured ~ team, data = players, family = binomial(link = "logit"))
anova(fit_null, fit_team_only, test = "Chisq")     # 24.1 on 23 df, p = 0.40

# ---- 4. ADJUSTED: DOES TEAM ADD ANYTHING TO THE PLAYER MODEL? --------
fit_players <- glm(f_players, data = players, family = binomial(link = "logit"))
summary(fit_players)        # residual deviance 525.30 on 615 df, AIC 535.3

# Selection of the player terms: do BMI, minutes played and position add anything?
fit_full <- update(fit_players, . ~ . + bmi + minutes_played + position)
anova(fit_players, fit_full, test = "Chisq")       # 2.58 on 5 df, p = 0.76
AIC(fit_full, fit_players)                         # 542.7 with them, 535.3 without
drop1(fit_players, test = "Chisq")                 # age x load 14.0 (p < 0.001); prev 32.7 (p < 0.001)

fit_adj <- update(fit_players, . ~ . + team)
anova(fit_players, fit_adj, test = "Chisq")        # 21.2 on 23 df, p = 0.57
AIC(fit_players, fit_adj)                          # 535.3 without team, 560.1 with team

# Do the players' effects change once team is in the model?
# Odds ratios with 95% profile-likelihood CIs
or_ci <- function(fit, terms) {
  round(exp(cbind(OR = coef(fit), confint(fit)))[terms, , drop = FALSE], 2)
}
pl_terms <- c("age_c", "load_c", "prev_injuries", "age_c:load_c")
cbind(or_ci(fit_players, pl_terms), or_ci(fit_adj, pl_terms))
# previous injuries: 1.69 (1.41, 2.03) without team, 1.73 (1.43, 2.09) with team

# ---- 5. INDIVIDUAL TEAMS: OBSERVED VS EXPECTED INJURIES --------------
team_checks <- function(d) {
  d$team <- droplevels(d$team)                     # drop any team with no players left
  n_t <- as.numeric(table(d$team))
  p0  <- mean(d$injured)                           # overall rate within these players

  fit <- glm(f_players, data = d, family = binomial(link = "logit"))   # players-only model
  d$expected <- fitted(fit)                        # each player's predicted injury probability

  oe <- data.frame(
    team     = levels(d$team),
    n        = n_t,
    observed = as.numeric(tapply(d$injured,  d$team, sum)),
    expected = as.numeric(tapply(d$expected, d$team, sum)),   # adjusted expectation
    variance = as.numeric(tapply(d$expected * (1 - d$expected), d$team, sum))
  )
  oe$expected_raw <- n_t * p0                      # raw expectation: same rate for every team
  oe$variance_raw <- n_t * p0 * (1 - p0)

  oe$z     <- (oe$observed - oe$expected)     / sqrt(oe$variance)       # adjusted residual
  oe$z_raw <- (oe$observed - oe$expected_raw) / sqrt(oe$variance_raw)   # raw residual
  # p-values multiplied by the number of teams (Bonferroni), since we look at all 24
  oe$p_bonf     <- pmin(1, 2 * pnorm(-abs(oe$z))     * nrow(oe))
  oe$p_bonf_raw <- pmin(1, 2 * pnorm(-abs(oe$z_raw)) * nrow(oe))
  oe
}

oe <- team_checks(players)

# Teams ordered by adjusted residual; the largest z is the most unusual team
oe[order(oe$z), c("team", "n", "observed", "expected", "z", "p_bonf",
                  "expected_raw", "z_raw", "p_bonf_raw")]
# Grantwick FC: 12 observed; 5.0 expected raw (Bonferroni p = 0.013), 7.3 adjusted (p = 0.47)
# Ashford United: 4 observed, 4.1 expected

# Share of Grantwick's excess explained by its players: (7.3 - 5.0) / (12 - 5.0), about a third
g <- oe[oe$team == "Grantwick FC", ]
(g$expected - g$expected_raw) / (g$observed - g$expected_raw)

# Odds ratios of Grantwick FC and Ashford United against all other teams, 95% profile CIs
players$grantwick <- as.integer(players$team == "Grantwick FC")
players$ashford   <- as.integer(players$team == "Ashford United")
or_ci(glm(injured ~ grantwick, data = players, family = binomial), "grantwick")  # 3.81 (1.70, 8.36)
or_ci(glm(update(f_players, . ~ . + grantwick), data = players,
          family = binomial), "grantwick")                                     # 2.94 (1.18, 7.13)
or_ci(glm(update(f_players, . ~ . + ashford), data = players,
          family = binomial), "ashford")                                       # 0.98 (0.27, 2.77)

# ---- 6. MODEL FIT ------------------------------------------------------
# Hosmer-Lemeshow test: residual deviance is not valid for ungrouped binary data,
# so players are grouped into deciles of fitted risk
hl_test <- function(y, p, g = 10) {
  grp <- cut(p, breaks = quantile(p, probs = seq(0, 1, length.out = g + 1)),
             include.lowest = TRUE)
  obs <- tapply(y, grp, sum)                 # observed injuries per decile
  ex  <- tapply(p, grp, sum)                 # expected injuries per decile
  n   <- tapply(y, grp, length)              # players per decile
  stat <- sum((obs - ex)^2 / (ex * (1 - ex / n)))
  list(table     = cbind(n = n, observed = obs, expected = ex),
       statistic = stat, df = g - 2,
       p_value   = pchisq(stat, g - 2, lower.tail = FALSE))
}
hl <- hl_test(players$injured, fitted(fit_players))
hl            # 23.6 on 8 df, p = 0.003; lowest decile 9 observed against 3.5 expected

# Is the linear form adequate? Compare with quadratic terms
fit_flex <- update(fit_players, . ~ . + I(age_c^2) + I(load_c^2) + I(prev_injuries^2))
anova(fit_players, fit_flex, test = "Chisq")       # 1.29 on 3 df, p = 0.73

# Influence: any player with undue effect on the fit?
round(max(cooks.distance(fit_players)), 3)         # 0.035

# Team-level fit: do team totals match the player model?
X2 <- sum(oe$z^2)
c(X2 = X2, df = nrow(oe) - 1, p = pchisq(X2, nrow(oe) - 1, lower.tail = FALSE))  # 20.7, 23, 0.60

# ---- 7. RANDOM-INTERCEPT MODEL (GLMM): HOW MUCH DO TEAMS VARY? -------
fit_glmm <- glmer(injured ~ age_c * load_c + prev_injuries + (1 | team),
                  data = players, family = binomial, nAGQ = 10)
VarCorr(fit_glmm)                 # between-team SD estimated as 0 (singular fit: on the boundary)
sig_ci <- confint(fit_glmm, parm = ".sig01", method = "profile")
sig_ci                            # 95% CI for the SD: 0 to 0.46
exp(sig_ci[2])                    # 1.58: odds ratio for a team 1 SD above average, at most

# ---- 8. SENSITIVITY: REPEAT WITHOUT GRANTWICK FC ----------------------
pl_ng <- droplevels(players[players$team != "Grantwick FC", ])
fit_ng <- glm(f_players, data = pl_ng, family = binomial)
anova(fit_ng, update(fit_ng, . ~ . + team), test = "Chisq")   # p = 0.81

# ---- 9. FIGURES ---------------------------------------------------------
hl_team <- c("Ashford United", "Grantwick FC")     # teams highlighted in red

# Figure 1 (Exploratory data analysis): team injury rates with 95% Wilson CIs
make_fig1 <- function() {
  par(mar = c(3.6, 7.2, 0.5, 0.6), mgp = c(2.2, 0.7, 0))
  y   <- seq_len(nrow(team_tab))
  col <- ifelse(team_tab$team %in% hl_team, "firebrick", "black")
  plot(team_tab$rate, y, xlim = c(0, 0.65), pch = 16, cex = 0.8, col = col, yaxt = "n",
       xlab = "Injury rate (95% Wilson CI)", ylab = "")
  segments(team_tab$lower, y, team_tab$upper, y, col = col)   # the confidence intervals
  axis(2, at = y, labels = team_tab$team, las = 1, cex.axis = 0.66, tick = FALSE)
  abline(v = overall, lty = 2, col = "grey40")                # overall rate
  par(mar = c(5, 4, 4, 2) + 0.1, mgp = c(3, 1, 0))            # reset
}

# Figure 2 (Results): (A) observed vs expected injuries, (B) Q-Q plot of team residuals
make_fig2 <- function() {
  par(mfrow = c(1, 2), mar = c(3.6, 3.6, 1.8, 0.6), mgp = c(2.2, 0.7, 0))
  plot(oe$expected, oe$observed, pch = 16, cex = 0.8, xlim = c(1.5, 8), ylim = c(1, 13),
       col = ifelse(oe$team %in% hl_team, "firebrick", "black"),
       xlab = "Expected injuries (player model)", ylab = "Observed injuries",
       main = "A: Observed vs expected", cex.main = 0.95, font.main = 1)
  abline(0, 1, lty = 2, col = "grey40")              # dashed line: observed = expected
  lab <- oe$team %in% hl_team
  text(oe$expected[lab], oe$observed[lab], oe$team[lab], pos = 2, cex = 0.75, col = "firebrick")
  qq <- qqnorm(oe$z, plot.it = FALSE)
  plot(qq, pch = 16, cex = 0.8, col = ifelse(oe$team %in% hl_team, "firebrick", "black"),
       xlab = "Normal quantiles", ylab = "Standardised team residual",
       main = "B: Q-Q plot of team residuals", cex.main = 0.95, font.main = 1)
  qqline(oe$z, lty = 2, col = "grey40")
  par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1, mgp = c(3, 1, 0))   # reset
}

make_fig1(); make_fig2()                             # view on screen
pdf("Q2_figure1.pdf", width = 3.6, height = 3.4); make_fig1(); dev.off()   # files used in the report
pdf("Q2_figure2.pdf", width = 6.4, height = 3.0); make_fig2(); dev.off()

# ---- 10. REPRODUCIBILITY ----------------------------------------------
sessionInfo()
