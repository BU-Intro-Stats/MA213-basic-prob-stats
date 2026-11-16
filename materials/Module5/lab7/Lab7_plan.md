### Lab 7: Bayesian updating and statistical evidence

**Lecture anchor:** Lecture 31

## Lesson Plan (50 minutes)

- 5 min Getting started: review prior, likelihood, evidence, and posterior using Bayes' rule
- 7 min Question 1: calculate the posterior probability for a positive diagnostic test and interpret it in context
- 6 min Question 2: rebuild the diagnostic-test result with a count table and compare the two explanations
- 9 min Question 3: use a grid approximation to update a flat prior after observing 8 heads in 10 coin flips
- 7 min Question 4: summarize the posterior with a posterior mean and 90% credible interval
- 7 min Question 5: change the prior and discuss how prior beliefs affect the posterior
- 6 min Question 6: increase the amount of data and examine why the prior has less influence
- 3 min Question 7 and closing: revisit the 80/100 coin (p̂ and confidence interval vs. posterior and credible intervals); reflect on what each approach treats as random and the role of the prior

The worksheet is pair work throughout. Instructors rotate through pairs for three check-ins (after Q2, after Q5, and at the end) and initial each box. Pairs turn in as much as they finish; collect it at the door.

- Check-in 1 (after Q2)
  - Check: posterior ≈ 0.162. Count table: has condition 200 (190 positive, 10 negative); no condition 9,800 (980 positive, 8,820 negative); totals 1,170 positive, 8,830 negative. 190 / 1,170 ≈ 0.162. Q2 code: no_condition <- N * (1 - prior_condition) (or N - has_condition); false_positive <- no_condition * (1 - specificity); positive_total <- true_positive + false_positive
  - Ask: Why isn't the answer 95%? (95% is P(+ | condition); the question asks for P(condition | +), and false positives from the large healthy group outnumber true positives about 5 to 1.) What would happen to the posterior if the condition affected 20% of the population?
- Check-in 2 (after Q5)
  - Check: Q3 Bayes' rule table (answers in Notes below; the evidence row is the one most likely to be wrong or blank). Most plausible value 0.80; posterior mean ≈ 0.75; 90% credible interval (0.53, 0.92). Q5: flat-prior posterior mean ≈ 0.75; prior near 0.5 gives posterior mean ≈ 0.56 (mode 0.56)
  - Ask: Why is the posterior mean below the most plausible value? (The posterior is skewed left because p can't go above 1.) Why is the interval so wide? (Only 10 flips.) What does "90% credible" mean in words? Why did the prior near 0.5 pull the posterior mean so far from 0.80? (Beta(20, 20) is worth about 40 flips of prior information, versus only 10 real flips.) Is that prior "wrong"?
- Check-in 3 (end)
  - Check: (a) (0.73, 0.87); (b) 90, p; (c) p is fixed; "the data" or "the interval" is random (both are correct); (d) flat prior (0.73, 0.86); (e) prior near 0.5 (0.65, 0.77); (f) the data and the prior (either order), 90, p; (g) p is random, the data is fixed. "10" is a distractor
  - Ask: For (c), if a pair chose one of "the data" or "the interval," ask why the other also works. (The interval is random because it is computed from random data.) Compare (c) with (g): which one is fixed and which is random in each approach? Are the confidence interval and the flat-prior credible interval saying the same thing?
  - Look for: the final response should name a strength and weakness of each approach. Not depending on a prior makes frequentist results less subjective but means they can't use real prior information; Bayesian results can use prior information but depend on the prior chosen

## Before lab

- Print `Lab7_worksheet.pdf`, one per student
- Post `Lab7.R` and the worksheet PDF to Blackboard
- Set up the Blackboard item for the Tutorial 7 hash and confirm that it is open
- Set up the Gradescope item for the Worksheet
- Check Tutorial 7 hash submissions and remind students that Tutorial 7 is the pre-lab for today
- No external data file is needed; all examples are generated in the worksheet and starter script

## Notes

- Keep the four Bayesian terms distinct: the prior describes beliefs before the new data, the likelihood describes how compatible the data are with each parameter value, and the posterior combines both.
- In Question 1, emphasize base-rate information. Sensitivity is not the same as the probability that a positive test is correct.
- The count table in Question 2 is an audience-friendly version of the same Bayes calculation; ask students to explain the denominator as all positive tests.
- In Questions 3–4, the grid approximation treats the posterior values as a discrete distribution and normalizes them to sum to 1.
- Question 3 Bayes'-rule table: prior = prior_condition (and 1 - prior_condition) / prior; likelihood = p_positive_given_condition and p_positive_given_no_condition / likelihood; total probability of the evidence = p_positive / sum(posterior) in the normalizing line, i.e. sum(likelihood * prior); posterior = posterior_condition / posterior. The evidence row is the hardest: point out that dividing by it is what makes the posterior sum to 1, just as dividing by p_positive did in Question 1.
- In Question 5, students should describe how a skeptical prior changes the posterior without claiming that the prior is automatically wrong.
- Question 6 demonstrates that more data can reduce—but does not conceptually erase—the influence of a prior.
- Question 7 ties the lab to Lectures 31–32. p̂ = 0.80 and the 90% confidence interval (0.73, 0.87) nearly match the flat-prior posterior mean (0.79) and 90% credible interval (0.73, 0.86), but the interpretations differ: p is fixed and the interval is random for the frequentist; p is random given the data for the Bayesian. The prior near 0.5 moves the credible interval to (0.65, 0.77), while the confidence interval has no prior to change.
- After lab: collect the Lab 7 in-lab activity submission and remind students about the Project 2 writeup.

---
