# Deliverable 3: Project 2 Written Report

*Complete this document as a group in Google Docs. Submit one report per group, along with your revised R code and data file. Due Thursday, Nov 19 at 9:00 PM.*

**How to use this template:** The sections match your Deliverables 1 and 2. Start from your Deliverable 2 content, revise it based on the feedback you received, and rewrite it as a report: full paragraphs, not bullet points or fill-in prompts. **Delete all of the italic guidance text** (including this paragraph) before you submit.

*Length: approximately 5–10 pages (12-point font, single-spaced), including figures, tables, and references. The page count is flexible.*

---

# [Project Title]

[Group member names]

---

## 1. Introduction

*Write 2–4 paragraphs that:*

- *Explain the context of your topic and why it is interesting.*
- *Introduce the data set: where it comes from (cite it), what one row represents, and how many rows you used.*
- *State the population of interest and describe how the sample was collected: is it a random sample from that population? If not, explain how this limits your conclusions.*
- *Define the variables of interest, and say which are categorical and which are numerical.*
- *Describe any data cleaning you did (missing values, recoding, removed rows).*
- *State your categorical and numerical research questions.*

---

## 2. Categorical Data Analysis

### 2.1 Research Question and Variables

*Restate the categorical research question and describe the variable(s) used.*

### 2.2 Exploratory Data Analysis

*Include at least one summary table (frequency or contingency table) and at least one labeled figure (e.g., bar plot or pie chart). Number and title them (e.g., "Table 1", "Figure 1"), refer to each one in your text, and describe what it shows.*

### 2.3 Hypothesis Test

*Name the test you used and explain why it fits your question. Then:*

- *State the null and alternative hypotheses, in words and in symbols.*
- *State each condition for inference and show that it is met.*
- *Report the test statistic (with degrees of freedom, if applicable) and the p-value.*

### 2.4 Conclusion

*State whether you reject the null hypothesis at your significance level, and interpret the result in the context of your data and research question.*

---

## 3. Numerical Data Analysis

### 3.1 Research Question and Variables

*Restate the numerical research question and describe the variable(s) used.*

### 3.2 Exploratory Data Analysis

*Include at least one summary statistics table (e.g., n, mean, median, sd, IQR) and at least one labeled figure (e.g., histogram, boxplot, bar plot, or scatterplot). Number and title them, refer to each one in your text, and describe the shape, center, spread, and any unusual values.*

### 3.3 Hypothesis Test

*Name the test you used and explain why it fits your question. Then:*

- *State the null and alternative hypotheses, in words and in symbols.*
- *State each condition for inference and show that it is met.*
- *Report the test statistic (with degrees of freedom) and the p-value.*

### 3.4 Conclusion

*State whether you reject the null hypothesis at your significance level, and interpret the result in the context of your data and research question.*

---

## 4. Conclusion

*Write 1–2 paragraphs that:*

- *Summarize the key findings from both analyses.*
- *Discuss limitations (e.g., how the data were collected, borderline conditions, why the results are not causal).*
- *Suggest future analyses or applications.*

---

## 5. References

*List the data source and every other source you used, in a consistent citation format.*

1.

---

## Appendix: Roles and Contributions

*Briefly describe what each group member contributed across the project.*

| Group member | Contributions |
|---|---|
|  |  |
|  |  |
|  |  |
|  |  |

---

## R Code and Data Submission

*(Delete this section from your report; it is a reminder of what else to submit.)*

- Your **revised R code** as a `.R` or `.Rmd` file, updated based on Deliverable 2 feedback. It should be well-commented, run from start to finish without errors, and produce every table, figure, test statistic, and p-value in the report.
- Your **data file**, if it is needed to run your code.
- The same function rules apply as in Deliverable 2: no functions that directly perform hypothesis tests (e.g., `t.test()`, `chisq.test()`, `prop.test()`); `aov()`, `anova()`, or `lm()` are allowed for ANOVA.

---

## Submission Checklist

*(Delete this section from your report.)* Before submitting, check your report against P2_Rubric.pdf:

- [ ] Introduction: motivation, cited data source, population and sampling, variables of interest, research questions
- [ ] Categorical: research question and variables, summary table, labeled figure, hypotheses, conditions, test statistic and p-value, conclusion in context
- [ ] Numerical: research question and variables, summary statistics table, labeled figure, hypotheses, conditions, test statistic and p-value, conclusion in context
- [ ] Conclusion with key findings, limitations, and future work
- [ ] All tables and figures are numbered, titled, labeled, and referred to in the text
- [ ] References for the data and any other sources
- [ ] Roles and contributions appendix
- [ ] All italic guidance text deleted
- [ ] Revised R code (and data file, if needed) submitted, and the code runs from start to finish
