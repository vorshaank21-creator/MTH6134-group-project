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

To be added.

## Q2 model

To be added.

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
