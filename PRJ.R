library(tidyverse)

employee <- read.csv("Employee.csv")

# Create contingency table
table(employee$Gender, employee$LeaveOrNot)

# Calculate attrition proportions
attrition <- employee %>%
  group_by(Gender) %>%
  summarise(
    Total = n(),
    Left = sum(LeaveOrNot == 1),
    Proportion = Left / Total,
    Percentage = Proportion * 100
  )

print(attrition)

# Create bar chart
ggplot(attrition,
       aes(x = Gender, y = Percentage,
           fill = Gender)) +
  geom_col() +
  labs(
    title = "Employee Attrition by Gender",
    x = "Gender",
    y = "Employees who left (%)"
  ) +
  theme_minimal()



