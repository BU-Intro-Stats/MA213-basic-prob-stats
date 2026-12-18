### Lab 4: Probability rules and expectation/variance rules

**Lecture anchor:** Lecture 11

## Lesson Plan (50 minutes)

- 5 min Getting started: load `dplyr`/`ggplot2`, simulate fair and weighted die rolls, and compare observed proportions with the true probabilities
- 10 min Question 1: play Game A, record outcomes, and compare short-run averages with a partner
- 8 min Question 2: use the outcome and probability table to calculate the expected value of Game A
- 12 min Question 3: visualize the law of large numbers and compare the variability of averages from 100 versus 1,000 games
- 10 min Question 4: calculate and interpret the variance and standard deviation of Game A
- 5 min Closing: compare answers across pairs; point students to Tutorial 5, which picks up the probability rules, Game B, and independence

The worksheet is pair work throughout. Instructors rotate through pairs for three check-ins (after Q2, after Q3, and after Q4) and initial each box. Pairs turn in as much as they finish; collect it at the door.

- Check-in 1 (after Q2)
  - Check: the Q1 table is filled in, with averages that wander for 10 games and settle near 0.17 by 10000. Probabilities are 1/6 and 5/6, `sum(probs)` is 1, and E(X) = 6(1/6) + (-1)(5/6) = 1/6, about 0.17.
  - Ask: At which row did you and your partner start to agree, and why? Why is E(X) not one of the possible winnings? If E(X) is positive, does that mean you win every time? Why did you have to check `sum(probs)` first?
- Check-in 2 (after Q3)
  - Check: the cumulative average jumps around early (1.1 after 10 games, -0.23 after 100 with seed 213) and settles near the dashed line by a few thousand games. With 100 games per repetition, the 500 averages have mean about 0.17 and SD about 0.27; with 1000 games, mean about 0.17 and SD about 0.08.
  - Ask: Why does the plot jump so much on the left? What does one bar of the 3b histogram represent? Which number in the table changed, the mean or the SD? Going from 100 to 1000 games is 10 times as many; did the SD shrink by a factor of 10?
- Check-in 3 (after Q4)
  - Check: theoretical E(X) about 0.167, Var(X) about 6.81, SD about 2.61; simulated (seed 213) mean about 0.163, var about 6.79, SD about 2.61. Both variance formulas agree. The interpretation says a typical game is off from the average by a couple of dollars, much more than the 17 cents expected profit.
  - Ask: Why is the SD so much bigger than E(X)? Would you play Game A once? 1000 times? Why do we square the deviations instead of just averaging them?

## Before lab

- Print `Lab4_worksheet.pdf`, one per student
- Post `Lab4.R` and the worksheet PDF to Blackboard
- Set up the Blackboard item for the Tutorial 4 hash and confirm that it is open
- Set up the Gradescope item for the Worksheet
- Check Tutorial 4 hash submissions and remind students that Tutorial 4 is the pre-lab for today
- Assign pairs with `group_divider.py` if the class list is available
- Have `install.packages(c("dplyr", "ggplot2"))` ready to project

## Notes

- Students should simulate first and introduce formulas only after they have a numerical pattern to explain.
- Do not set a seed for Game A: different partner results are useful evidence that short-run averages vary.
- Use `set.seed()` from Question 3 onward so the submitted graphs and numerical results are reproducible.
- Emphasize the difference between expected value (long-run center) and variance (how much outcomes or averages spread out).
- The probability rules (events as TRUE/FALSE vectors, addition and multiplication rules), Game B, and the shared-die independence example used to be Questions 5-7 of this lab. They are now in Tutorial 5, due before Lab 5.
- After lab: collect the Lab 4 in-lab activity submission.

---
