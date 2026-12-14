############################################################
# MA 213 - Lab 2 Starter Code
# Data Detective Agency: Baby Names and Cars
#
# This file is intentionally a starter, not a solution key. Some lines
# are commented out because you need to fill in the missing pieces first.
# 
# Tip: you can comment/uncomment lines in RStudio with 
# Ctrl+Shift+C (Windows) or Cmd+Shift+C (Mac).
############################################################

library(dplyr)

############################################################
# Getting Started. Open the Case Files
############################################################

baby_names <- read.csv("baby_names.csv")
cars <- read.csv("mtcars.csv")

head(baby_names)
head(cars)

str(baby_names)
str(cars)

# Discuss:
# - What is one row in baby_names?
# - What is one row in cars?
# - Which variables are categorical? Which are numerical?


############################################################
# Question 1. Identify the Observational Units
############################################################

# Use the activity handout to identify what one row of each data set represents.
# No code is required here, but head() and str() above should help.


############################################################
# Question 2. Investigate a Baby Name Year
############################################################

# Choose a year your group wants to investigate.
my_year <- 1999

# Fill in the variable name inside filter(), then uncomment.
# baby_year <- baby_names %>%
#   filter(________ == my_year)
#
# head(baby_year)


# Find the top 5 male and top 5 female names in your chosen year.

# top5_male <- baby_year %>%
#   filter(________ <= 5) %>%
#   select(rank, ________)
#
# top5_female <- baby_year %>%
#   filter(________ <= 5) %>%
#   select(rank, ________)
#
# top5_male
# top5_female

# Interpretation:
# In your chosen year, what were the top names?
# Which variables in this question are categorical? Which are numerical?


############################################################
# Question 3. Track One Name Over Time
############################################################

# Pick one name from your top 5 list.
chosen_name <- "Emma"

# name_history <- baby_names %>%
#   filter(female == __________ | male == __________) %>%
#   select(year, rank, male, female)
#
# head(name_history)
# tail(name_history)

# Optional hint: summarize the best rank this name ever had.
# best_rank <- name_history %>%
#   summarize(best_rank = min(________))
#
# best_rank

# Interpretation:
# Was the name climbing, falling, or coming back over time?


############################################################
# Question 4. Build a Pipeline One Step at a Time
############################################################

# Pick two names of the SAME sex (two girls' names or two boys' names).
# name1 <- "________"
# name2 <- "________"
#
# rivalry <- baby_names %>%
#   filter(female == name1 | female == name2 | male == name1 | male == name2) %>%
#   mutate(tracked_name = ifelse(female %in% c(name1, name2), female, male)) %>%
#   group_by(tracked_name) %>%
#   summarize(best_rank = min(________), years_in_data = n())
# rivalry

# Interpretation:
# Which name has been in the data longer? Which reached the better rank?


# Now split the pipeline into four steps, one verb per step.
# After each step, use head() and nrow() to look at the result.

# step1 <- baby_names %>% ________
# step2 <- step1 %>% ________
# step3 <- step2 %>% ________
# step4 <- step3 %>% ________

# After each step: how many rows are there, and what does one row represent?
# group_by() does not change the number of rows. Print step3 (not head(step3)):
# what did it change?

############################################################
# Question 5. Build a Contingency Table
############################################################

# First, make the transmission code readable.
# Hint: am = 0 means automatic; am = 1 means manual.

# cars2 <- cars %>%
#   mutate(transmission = ifelse(____ == 0, "automatic", "manual"))
#
# head(cars2)


# Build a contingency table for transmission type and cylinder group.

# transmission_cyl_table <- table(cars2$________, cars2$________)
# transmission_cyl_table

# Interpretation:
# Which transmission/cylinder combinations are most common?
# Which combinations are rare or missing?


############################################################
# Closing Arguments
############################################################

# Final reflection:
# 1. What was one categorical question you answered?
# 2. What was one numerical question you answered?
# 3. What did your contingency table help you see?
# 4. Where did filter() help?
# 5. Where did mutate() help?
# 6. Where did summarize() help?
