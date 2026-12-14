### Lab 3: Data visualization and interpretation

**Lecture anchor:** Lecture 6

## Lesson Plan (50 minutes)

- 5 min Getting started: load `dplyr`/`ggplot2`/`tidyr`, read both CSVs, `head()` and `str()`
  - triage failed `library()` calls immediately
- 5 min Icebreaker and Question 1: classify variables, name the observational unit for each data set
- 10 min Question 2: average solar radiation by month, then a bar plot from the summary table
- 8 min Question 3: scatter plot of temperature against solar radiation, and what the shape shows
- 8 min Question 4: build the air-quality categories with `mutate()` and `case_when()`, then `count()`
- 10 min Questions 5-6: Titanic survival by class, first as counts, then as proportions
- 4 min Closing: which claim the evidence actually supports

The worksheet is pair work throughout. Instructors rotate through pairs for four check-ins (after Q2, after Q4, after Q6, and after Q8) and initial each box. Pairs turn in as much as they finish; collect it at the door.

- Check-in 1 (after Q2)
  - Check: the summary table has five months with means 181.30, 190.17, 216.48, 171.86, 167.43 (months 5-9); July is highest. The bar plot uses `factor(Month)` on the x axis.
  - Ask: What happened before you added `na.rm = TRUE`, and why? How many missing `Solar.R` values are there (7)? Why `factor(Month)` instead of `Month`? Why `geom_col()` here rather than `geom_bar()`?
- Check-in 2 (after Q4)
  - Check: Q3 describes a weak positive association in context (146 complete cases, r = 0.276), not a strong one. For Q4: `filter()` drops rows with missing `Ozone` or `Wind` (116 rows left); `ifelse()` labels a day "High" if its ozone is above the median (31.5) and "Low" otherwise; `case_when()` is needed because there are more than two categories, and it uses the first condition that is TRUE. `wind_level` is categorical (ordinal).
  - Ask: Would you call the Q3 relationship strong? Why does the order of the `case_when()` conditions matter? What would happen if `Wind < 24` came first? Why is the median taken after `filter()`?
- Check-in 3 (after Q6)
  - Check: survival counts are 1st 203, 2nd 118, 3rd 178, Crew 212, so Crew has the highest count; survival proportions are 1st 62.5%, 2nd 41.4%, 3rd 25.2%, Crew 24.0%, so 1st class has the highest rate. The claim cites the proportion plot.
  - Ask: Why do the two plots rank the classes differently? Which plot answers "which class was most likely to survive"? Which group is biggest, and how does that affect the counts?
- Check-in 4 (after Q8)
  - Check: by sex, males have the higher survival count (367 vs. 344) but females the much higher rate (73.2% vs. 21.2%), the same count-versus-rate trap as Q5-6. By age, adults have far more survivors (654 vs. 57) but children the higher rate (52.3% vs. 31.3%). In the mosaic plot, survival is highest for 1st-class women (97.2%) and lowest for 2nd-class men (14.0%); the class pattern is steep for women (97% / 88% / 46% for 1st / 2nd / 3rd) and much flatter for men (34% / 14% / 17%), so class and sex interact.
  - Ask: Did you compare counts or proportions for sex and age, and which one answers the question? Is the sex difference or the age difference larger? What does the width of a column in the mosaic plot represent? Did "women and children first" apply equally in every class?

## Before lab

- Print `Lab3_worksheet.pdf`, one per student
- Post `airquality.csv`, `Titanic.csv`, and `Lab3.R` to Blackboard
- Set up the Blackboard item for the Tutorial 3 hash and confirm that it is open
- Set up the Gradescope item for the Worksheet
- Check Tutorial 3 hash submissions and chase anyone missing; Tutorial 3 is the pre-lab for today
- Assign pairs with `group_divider.py` (reads `Class_list.csv`, writes `group_pairs.pdf`)
- Have `install.packages(c("ggplot2", "tidyr"))` ready to project

## Notes

- Three packages are needed today, not just `dplyr`. Students who have never installed `ggplot2` will lose the first ten minutes to it, so get the install command up on screen before anyone asks.
- Both files are read with `row.names = 1`. Leaving that out adds a stray `X` column of row numbers and breaks nothing visibly, so students may not notice; it is worth calling out once.
- `NA` handling is the real lesson in Question 2. `Ozone` has 37 missing values and `Solar.R` has 7, so `mean(Solar.R)` returns `NA` without `na.rm = TRUE`. Let them hit it before explaining.
- Expected answers:
  - `air` is 153 x 6; `titanic` is 2201 x 4.
  - Q2, mean solar radiation by month: 181.30, 190.17, 216.48, 171.86, 167.43 for months 5-9. July (month 7) is the highest.
  - Q3, 146 complete cases with a weak positive association, r = 0.276. Expect students to overstate this; the plot is a cloud, not a line.
  - Q4, the median ozone is 31.5, so "High" means above that. The largest cells are Gentle breeze (27 High, 34 Low) and Moderate breeze (7 High, 18 Low).
  - Q5, survival counts by class: 1st 203, 2nd 118, 3rd 178, Crew 212. **Crew has the highest count.**
  - Q6, survival proportions within class: 1st 62.5%, 2nd 41.4%, 3rd 25.2%, Crew 24.0%. **1st class has the highest rate.**
  - Q7, survival by sex: Female 344 of 470 (73.2%), Male 367 of 1731 (21.2%). By age: Child 57 of 109 (52.3%), Adult 654 of 2092 (31.3%).
  - Q8, survival rate by sex and class: Female 1st 97.2%, 2nd 87.7%, 3rd 45.9%, Crew 87.0%; Male 1st 34.4%, 2nd 14.0%, 3rd 17.3%, Crew 22.3%.
- Questions 5 and 6 are the point of the lab. The class with the most survivors (Crew) is not the class most likely to survive (1st), because the groups are different sizes. If a pair gets only one of the two, they have missed the lesson; send them back to compare the two plots.
- After lab: Lab 3 in-lab activity submission. Project 1 launches next session.

---
