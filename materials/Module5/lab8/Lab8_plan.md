### Lab 8 (Bonus): Small samples, big swings — Bayes vs. maximum likelihood

**Lecture anchor:** Lecture 34

## Lesson Plan (50 minutes)

- 3 min Icebreaker: would you bet on a .400 hitter staying at .400?
- 4 min Getting started: batting averages, the Binomial model for hits, and the Beta-Binomial update rule from Lecture 34
- 6 min Question 1: a rookie goes 0 for 12; the MLE is 0 and the Wald CI collapses to [0, 0]; identify the failed success-failure condition
- 7 min Question 2: update a flat prior and a league-informed prior (centered at .265, worth k = 100 at-bats) for the same rookie; compare all three estimates
- 4 min Question 3: load the Efron & Morris 1970 data, compute each player's MLE from 45 at-bats, and commit to predictions
- 8 min Question 4: compute posterior means for all 18 players and show the posterior mean is a weighted average of the MLE and the league average
- 8 min Question 5: "open the envelope," compare average miss for MLE vs. Bayes, draw the shrinkage plot, discuss why shrinkage doesn't change the ranking
- 6 min Question 6: sweep the prior strength k and find that both too-weak and too-strong priors do worse
- 4 min Question 7 and closing: a biased estimator beat the unbiased MVUE from Lecture 32; bias vs. variability; Stein's paradox; debate

The worksheet is pair work throughout. Instructors rotate through pairs for three check-ins (after Q2, after Q5, and at the end) and initial each box. Pairs turn in as much as they finish; collect it at the door.

- Check-in 1 (after Q2)
  - Check: p̂ = 0, SE = 0, Wald CI = [0, 0]; n·p̂ = 0, so the success-failure condition (≥ 10) fails. Flat prior → Beta(1, 13), posterior mean ≈ 0.071, 95% credible interval ≈ (0.002, 0.247). League prior Beta(26.5, 73.5) puts its middle 95% at ≈ (0.184, 0.355), which is a sensible range for MLB hitters. Posterior Beta(26.5, 85.5), mean ≈ 0.237, 95% credible interval ≈ (0.163, 0.319)
  - Ask: Why does SE = 0 make the interval useless rather than "very precise"? What is the flat prior assuming about MLB hitters? Why did the league-prior estimate drop from .265 to .237 but not anywhere near 0? Is it "cheating" to use what we know about other players?
- Check-in 2 (after Q5)
  - Check: league_avg ≈ 0.2654; a ≈ 26.5, b ≈ 73.5; w = 45 / 145 ≈ 0.31. Clemente .400 → .307 (moves down); Munson .178 → .238 (moves up). Average miss: MLE ≈ 0.055, Bayes ≈ 0.028, league average for everyone ≈ 0.028. Bayes is closer for 16 of 18 players (the exceptions are Ron Swoboda and Ellie Rodriguez)
  - Rest-of-season leaders: Clemente .346, Munson .316 (2nd!), George Scott .303. Munson is 17th of 18 under both the MLE and Bayes
  - Ask: Why does w come out the same for every player? (Everyone has 45 at-bats.) Why can't shrinkage change the ranking here? (With equal n, every estimate is pulled by the same fraction, so order is preserved.) Why did Swoboda and Rodriguez get worse? (Their early averages were already close to or above where they finished, so pulling up moved them away.) Which is more surprising: Bayes beating the MLE, or "ignore the data and guess .265" beating the MLE?
- Check-in 3 (end)
  - Check: average miss by k: 0 → 0.055, 50 → 0.032, 100 → 0.028, 300 → 0.026 (about the minimum), 1000 → 0.027, 5000 → 0.028. As k → ∞, every estimate becomes the league average (average miss ≈ 0.028)
  - Look for: small k trusts noisy 45-at-bat samples (high variability); large k ignores real differences between players (high bias). Final response should say shrinkage adds bias but cuts variability by more
  - Ask: In Lecture 32, p̂ was unbiased and had the smallest standard error among unbiased estimators. So how did it lose? Would Bayes still win by this much if each player had 450 at-bats? Is the "league average" prior really a prior if we computed it from these same 18 players?

## Before lab

- Print `Lab8_worksheet.pdf`, one per student
- Post `Lab8.R`, `baseball_1970.csv`, and the worksheet PDF to Blackboard
- Set up the Gradescope item for the Worksheet
- Remind students to keep `baseball_1970.csv` and `Lab8.R` in the same folder

## Notes

- Why the shrinkage works so well here: the 18 early averages have SD ≈ 0.070, but binomial noise alone with n = 45 and p ≈ 0.265 gives SE ≈ 0.066. Almost all the spread in the early averages is luck, not skill, so heavy shrinkage helps. The rest-of-season averages have SD ≈ 0.038. This is a good answer for students who ask "how would you choose k without peeking?" (Method of moments on these data gives k ≈ 376, close to the best k in Q6.)
- Q2 uses the rounded value 0.265 for the league average; Q4 computes 0.2654 from the data. Using the same data to build the prior is "empirical Bayes"; it's worth acknowledging if students raise it in the Q7 debate.
- `rest_avg` is itself an estimate, not the true p. Max Alvis had only 70 more at-bats and Luis Alvarado 138, so their "truth" is noisy. The optional challenge asks students to notice this.
- Optional challenge answers: 17 of 18 Wald CIs and 17 of 18 credible intervals contain `rest_avg`; average width ≈ 0.254 (Wald) vs. ≈ 0.143 (credible). Same hit rate, much narrower intervals.
- Keep the Bayesian vs. frequentist framing balanced: the fun fact on Stein's paradox makes the point that frequentists also discovered shrinkage (James–Stein), starting from the idea of total squared error instead of a prior.
- Data source: Efron, B. and Morris, C. (1975). Data Analysis Using Stein's Estimator and Its Generalizations. *JASA* 70:311–319. Taken from the `EfronMorris` data set in the R package `pscl`. The package's `league` column was dropped because it contains errors (e.g., Billy Williams is listed as AL; he played for the Cubs) and the lab doesn't use it.
- After lab: collect the Lab 8 in-lab activity submission and remind students about the Project 2 resubmission.

---
