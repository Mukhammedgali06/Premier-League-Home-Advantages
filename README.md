# Did Premier League home teams score less without fans?

*Group project: SDS 207 Bayesian Statistics · R · team: Tomiris, Dilnaz, Bexultan, Khamza and Aidarbek Mukhammedgali*

**Code:** [`home_advantage_analysis.R`](home_advantage_analysis.R) · **Data:** [`data/premier_league_2018-2022.csv`](data/premier_league_2018-2022.csv)

## Question

Home teams usually score more, and the crowd is the usual explanation. In the 2020–21 English Premier League season almost every match was played in an empty stadium because of COVID, and fans came back in 2021–22. This gives a rare natural comparison: **did home teams score fewer goals per match in the season without fans?**

## Data

- **Source:** [football-data.co.uk](https://www.football-data.co.uk/englandm.php), free public CSV files of match results.
- **One row** = one league match.
- **Size:** 1,140 matches (380 per season × 3 seasons) and 10 variables: season, date, home and away team, home goals, away goals, result, crowd status, season role and a flag for clubs that played in both compared seasons. No missing values.
- **Seasons:** 2020–21 (no crowd: 326 empty games and 54 games with 2,000–10,000 fans allowed), 2021–22 (full crowds), and 2018–19, the last full season before COVID, used only to set the prior.

## Method

- **Model:** home goals in a match follow a **Poisson** distribution with an average rate λ, one rate per season. The prior for λ is a **Gamma** distribution, so the posterior is also Gamma and can be computed exactly, with no MCMC needed.
- **Priors:** both are centred on 2018–19 (1.57 home goals per match). The main prior is worth 38 matches, the weak one 1 match. The same prior is used for both seasons, so it does not favour either answer.
- **Answer:** the posterior probability P(λ no crowd < λ crowd | data) and a 95% credible interval for the difference δ, computed from 100,000 simulated draws.
- **Checks:** a weak prior, removing the 54 limited-crowd games, using only the 17 clubs present in both seasons, an adjustment for overdispersion, and posterior predictive checks.

## Main result

Home teams scored **1.37** goals per match without fans and **1.52** with fans back. There is a **96% posterior probability** that home scoring was lower without crowds: about 0.15 fewer goals per match (95% credible interval −0.02 to 0.31), roughly 10% less. The probability stays between 0.87 and 0.97 in every robustness check, so the drop is likely real, but its size is uncertain and the comparison cannot prove that the crowd caused it.

![Posterior distributions of home scoring with and without crowds](figures/fig2_posterior.png)

*(a) The posteriors for the two seasons barely overlap. (c) Almost all of the posterior for the difference δ is above 0.*

## What I learned

A conjugate Bayesian model is simple, but checking it matters as much as fitting it: the posterior predictive check showed that goals vary more than a Poisson model allows, and the "same clubs only" check showed that part of the gap may come from which teams were in the league. The next step would be a hierarchical model with team strength.

## My contribution

[Replace with 1–2 sentences on what you did, e.g. "I wrote the R analysis and the robustness checks and presented the results slides."]

## How to run

```bash
Rscript home_advantage_analysis.R    # base R only; figures go to figures/
```
