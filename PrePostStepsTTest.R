# Use pre and post step data from Cohorts 1 and 2 of SMASh for Week 1 Project for RR.  # nolint: line_length_linter.

# Import data set that contains studyID and mean of pre and post intervention steps. # nolint: line_length_linter.
install.packages("readxl")
library(readxl)

stepdata <- read_excel("/Users/jemmakim/Desktop/StepDataforR.xlsx")

# Run actual t_test.
t_test_results <- t.test(stepdata$post_mean, stepdata$pre_mean, paired = TRUE)
t_test_results

# Check normality assumptions of the data.

differences <- stepdata$post_mean - stepdata$pre_mean
shapiro.test(differences)

# Normality assumptions passed due to p=.5301, OK to stick with paired t-test.

# Visualize individual level changes using boxplot.
install.packages("ggplot2")
install.packages("tidyr")
install.packages("dplyr")
library(ggplot2)
library(tidyr)
library(dplyr)

longdata <- pivot_longer(stepdata, cols = c(post_mean, pre_mean),
                         names_to = "time", values_to = "steps")

ggplot(longdata, aes(x = time, y = steps, group = studyID)) +
  geom_line(color = "gray70", alpha = 0.7) +
  geom_point(size = 3, aes(color = time)) +
  labs(title = "Individual Changes in Steps per Day",
       x = "", y = "Average Steps per Day") +
  theme(legend.position = "none")
