### Lab 2: Data transformation and interpretation

**Lecture anchor:** Lecture 3

## Lesson Plan (50 minutes)

- 5 min Getting started: `library(dplyr)`, read both CSVs, `head()` and `str()`
  - triage anyone whose `library(dplyr)` fails before they fall behind
- 5 min Icebreaker: partner intros, then guess a popular name from your birth year
- 5 min Question 1: name the observational unit for each data set
- 10 min Questions 2-3 (baby names): filter to one year, pull the top 5, track one name over time
- 12 min Question 4 (baby names): run the rivalry pipeline and interpret it, then split it into one step per verb (`filter()` -> `mutate()` -> `group_by()` -> `summarize()`), recording rows and the observational unit after each step
- 10 min Question 5 (cars): `mutate()` the transmission label, then build the contingency table with `table()`
- 3 min Wrap-up: closing reflection

The worksheet is pair work throughout. Instructors rotate through pairs for three check-ins (after Q3, after Q4, and after Q5) and initial each box. Pairs turn in as much as they finish; collect it at the door.

- Check-in 1 (after Q3)
  - Check: the top 5 lists match their year (1999: Jacob, Michael, Matthew, Joshua, Nicholas; Emily, Hannah, Alexis, Sarah, Samantha). The Q3 filter uses `|` across `female` and `male`. "Emma" appears 45 times and peaks at rank 1 in 2008.
  - Ask: Why `|` and not `&` in the Q3 filter? Why is averaging ranks misleading? What does it mean when a name disappears from the data for some years?
- Check-in 2 (after Q4)
  - Check: the claim matches `rivalry` (Emma vs. Olivia: Emma best rank 1 in 45 years, Olivia best rank 1 in 22 years). Each step is one line of the pipeline. The step table shows the same row count through filter, mutate, and group_by (67 for Emma vs. Olivia), then 2 after summarize. One row goes from one rank in one year (holding a male and a female name) to one name.
  - Ask: What did `group_by()` change if not the rows (the "Groups:" header)? Why does `summarize()` need it? What would `summarize()` give without `group_by()`? Why do the two names need to be the same sex? (A row holds one boy's and one girl's name, so a mixed pair can share a row and get counted only once.)
- Check-in 3 (after Q5)
  - Check: variable table has `mpg`, `hp`, `wt` numerical and `am` categorical; `cyl` is treated as categorical here (three groups), though it is a count. Transmission x cylinder is automatic 3/4/12 and manual 8/3/2 across 4/6/8 cylinders. The claim is about joint counts.
  - Ask: Why isn't `am` numerical even though R stores it as a number? Which margin are you comparing? Is "8-cylinder automatic" the most common car, or the most common combination? Why did you need `mutate()` before building the table?

## Before lab

- Print `Lab2_worksheet.pdf`, one per student
- Post `baby_names.csv`, `mtcars.csv`, and `Lab2.R` to Blackboard
- Set up the Blackboard item for the Tutorial 2 hash and confirm that it is open
- Set up the Gradescope item for the Worksheet
- Check Tutorial 2 hash submissions and chase anyone missing; Tutorial 2 is the pre-lab for today
- Have `install.packages("dplyr")` ready to project

## Notes

- `dplyr` is the time sink this week, the way the R install was in Lab 1. Anyone who skipped Tutorial 2 will not have it. Send them `install.packages("dplyr")` immediately and keep moving; do not debug one machine while the room waits.
- `Lab2.R` is a starter, not a key. Most blocks are commented out with `________` blanks to fill in, so students cannot run it end to end until they complete each question.
- `read.csv("mtcars.csv")` turns the unnamed first column of car names into `X`, so `cars` has 12 columns, not 11. Same surprise as Lab 1's `sleep.csv`.
- Expected answers:
  - `baby_names` is 2820 x 4, covering 1880-2020; `cars` is 32 x 12.
  - Q2, top 5 in 1999 (the starter's `my_year`): male Jacob, Michael, Matthew, Joshua, Nicholas; female Emily, Hannah, Alexis, Sarah, Samantha.
  - Q3, "Emma" appears 45 times and peaks at rank 1 in 2008.
  - Q4, Emma vs. Olivia: Emma best rank 1 in 45 years, Olivia best rank 1 in 22 years; 67 rows through steps 1-3, then 2.
  - Q5, transmission x cylinder: automatic 3/4/12 and manual 8/3/2 across 4/6/8 cylinders.
- Watch for students reading the contingency table as "most common car" rather than a joint count. Push them to say which margin they are comparing.
- After lab: Tutorial 3 hash is due before Lab 3, which it serves as the pre-lab for.

---
