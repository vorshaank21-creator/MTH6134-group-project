# Decision notes
Record each analytical decision: what we decided, when, and why.

## Choice of questions

- **Decision:** injury factors, team differences, home advantage
- **When:** 13 November 2026
- **Alternatives considered:**
  - Goals conceded (same model structure): not chosen because it would largely repeat the method in Q3, showing less range.
  - Injury risk by position and training load: not chosen because it only looks at two characteristics, which gave limited scope to show our statistical analysis.
- **Reason:** they relate to decisions the club faces (injury prevention, comparing with other clubs, judging home and away results). Q2 builds on Q1, and together they use both datasets and both binary and count data.
- **Who was involved:** Juan, Shaima

## Q1 model

- **Decision:** Binomial logistic regression using age, training load, previous injuries, and an age × training load interaction. 
- **When:** 23rd November 2026
- **Alternatives considered:**
  - A fuller model including BMI, minutes played, position, and interactions between training load and both position and previous injuries.
- **Reason:** Injury is a binary outcome, so logistic regression was appropriate. Backward selection using likelihood-ratio tests removed terms that did not provide sufficient additional explanatory value. The age × training load interaction was retained because the association between training load and injury differed significantly with age (p < 0.001). Previous injuries also remained important (p < 0.001). The simpler model was preferred because it retained the main associations without unnecessary complexity.
- **Who was involved:** Juan, Vorshaan, Shaima


## Q2 model
- **Decision:** Compare injury rates between teams before and after adjusting for player characteristics using logistic regression. A random-intercept model was also fitted to investigate variation between teams.
- **When:**  8th December 2026
- **Alternatives considered:**
  - Comparing raw team injury rates without adjusting for player characteristics, and including team effects alongside the player-level model selected in Q1.
- **Reason:** Differences in injury rates could reflect differences in the players rather than the teams themselves. Adding team effects did not significantly improve model fit before adjustment (p = 0.40) or after adjustment (p = 0.57). The random-intercept model also estimated no additional between-team variation. The simpler player-level model was therefore preferred, although individual teams were examined for unusual injury rates.
- **Who was involved:** Juan, Vorshaan, Adam


## Q3 model

- **Decision:** Poisson regression with venue and opponent rank
- **When:** 4 December 2026
- **Alternatives considered:** letting home advantage change with opponent strength (interaction), and letting the effect of rank be curved (quadratic term). Neither significantly improved the model at the 5% level.
- **Reason:** goals are counts, so we used Poisson regression. The interaction (p = 0.55) raised AIC, so we removed it. We kept rank linear (quadratic p = 0.063), although AIC slightly favoured the quadratic. We kept the 8–0 win because it was a genuine result, but reported results with and without it since it had a large influence.
- **Who was involved:** Shaima, Adam, Vorshaan





## [Date] – [Short title]
**Decision:** 
**Alternatives considered:** 
**Reason:** 
**Who was involved:**
