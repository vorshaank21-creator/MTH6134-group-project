#Week 6&8 Contingency Tables
#2 way contingency table and X^2 test of independence 
matches <- read.csv("ashford_matches.csv")

# Create categorical variables
matches$outcome <- factor(
  ifelse(matches$goals_scored > matches$goals_conceded, "Win",
         ifelse(matches$goals_scored == matches$goals_conceded, "Draw", "Loss")),
  levels = c("Loss", "Draw", "Win")
)
matches$won <- factor(ifelse(matches$outcome == "Win", "Yes", "No"))
matches$home_away <- factor(matches$home_away)

# 2-way table with marginal totals
tab_2way <- table(HomeAway = matches$home_away, Outcome = matches$outcome)
addmargins(tab_2way)

# Chi-squared test of independence (df = (2-1)*(3-1) = 2)
chi_res <- chisq.test(tab_2way)
chi_res
chi_res$expected   # Check expected counts e_ij

#Logistic v Log-Linear Equivalence & Odds Ratio
# 1. Manual Odds Ratio from 2x2 table
tab_2x2 <- table(home_away = matches$home_away, won = matches$won)
tab_2x2
or_manual <- (tab_2x2["Home", "Yes"] * tab_2x2["Away", "No"]) /
  (tab_2x2["Home", "No"]  * tab_2x2["Away", "Yes"])
or_manual

# 2. Logistic GLM
logit_fit <- glm(won ~ home_away, family = binomial, data = matches)
exp(coef(logit_fit)["home_awayHome"])

# 3. Saturated Poisson Log-Linear GLM
tab_df <- as.data.frame(tab_2x2)
poiss_fit <- glm(Freq ~ home_away * won, family = poisson, data = tab_df)
exp(coef(poiss_fit)["home_awayHome:wonYes"])

#3-way table, partial v marginal tables & collapsibility 
matches$opp_tier <- factor(ifelse(matches$opponent_rank <= 12, "TopHalf", "BottomHalf"))

# Partial tables (Home/Away vs Won, split by Opponent Tier)
tab_3way_m <- table(HomeAway = matches$home_away, Won = matches$won, OppTier = matches$opp_tier)
tab_3way_m

# Fit saturated 3-way log-linear model & test backward selection
df_3way_m <- as.data.frame(tab_3way_m)
m_sat <- glm(Freq ~ HomeAway * Won * OppTier, family = poisson, data = df_3way_m)
drop1(m_sat, test = "Chisq")

# Drop 3-way interaction (assuming p > 0.05) and test 2-way interactions
m_2way <- update(m_sat, . ~ . - HomeAway:Won:OppTier)
drop1(m_2way, test = "Chisq")

#Exploring league players - 3-way log linear and graphical models
players <- read.csv("league_players.csv")

# Inspect columns first to verify exact names
str(players)

# Build 3 categorical variables (adjust 'training_load' if named differently)
players$high_load <- factor(
  ifelse(players$training_load >= median(players$training_load, na.rm = TRUE), "High", "Low")
)
players$injured_fac <- factor(ifelse(players$injured == 1, "Yes", "No"))
players$position <- factor(players$position)

# 1. View partial tables and marginal table
tab_3way_p <- table(Position = players$position, HighLoad = players$high_load, Injured = players$injured_fac)
tab_3way_p
margin.table(tab_3way_p, c(1, 3)) # Marginal table: Position vs Injured

# 2. Saturated 3-way log-linear model
df_3way_p <- as.data.frame(tab_3way_p)
p_sat <- glm(Freq ~ Position * HighLoad * Injured, family = poisson, data = df_3way_p)

# 3. Stepwise backward selection via LRT (drop1)
drop1(p_sat, test = "Chisq")

# If 3-way term has p > 0.05, drop it and test all 2-way terms:
p_2way <- update(p_sat, . ~ . - Position:HighLoad:Injured)
drop1(p_2way, test = "Chisq")

# 4. Check goodness-of-fit of your final model (Residual Deviance vs Chi-sq df)
1 - pchisq(p_2way$deviance, df = p_2way$df.residual)
summary(p_2way)