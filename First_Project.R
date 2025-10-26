library(tidyverse)
library(readr)
employee_data <- read_csv("R employ.csv")
# Explore the data structure
glimpse(employee_data)

# Clean the Monthly Income column
employee_data <- employee_data %>%
  mutate(`Monthly Income` = as.numeric(gsub("\\$", "", `Monthly Income`)))
# Check the cleaned data
glimpse(employee_data)
# Basic scatterplot: Age vs Tax
ggplot(data = employee_data) + 
  geom_point(mapping = aes(x = Age, y = Tax)) +
  labs(title = "Age vs Tax", x = "Age", y = "Tax")
# Scatterplot with color by Gender
ggplot(data = employee_data) + 
  geom_point(mapping = aes(x = Age, y = Tax, color = Gender)) +
  labs(title = "Age vs Tax by Gender", x = "Age", y = "Tax")
# Scatterplot with size by Monthly Income
ggplot(data = employee_data) + 
  geom_point(mapping = aes(x = Age, y = Tax, size = `Monthly Income`)) +
  labs(title = "Age vs Tax (Size = Monthly Income)", x = "Age", y = "Tax")
# Multiple aesthetics: color by Gender, shape by Marital Status
ggplot(data = employee_data) + 
  geom_point(mapping = aes(x = Age, y = Tax, color = Gender, shape = `Marital Status`)) +
  labs(title = "Age vs Tax by Gender and Marital Status")
# Color by Satisfaction level
ggplot(data = employee_data) + 
  geom_point(mapping = aes(x = Age, y = Tax, color = Satisfaction)) +
  labs(title = "Age vs Tax by Satisfaction Level")
# Facet by Gender
ggplot(data = employee_data) + 
  geom_point(mapping = aes(x = Age, y = Tax)) + 
  facet_wrap(~ Gender) +
  labs(title = "Age vs Tax by Gender")
# Facet by Marital Status
ggplot(data = employee_data) + 
  geom_point(mapping = aes(x = Age, y = Tax)) + 
  facet_wrap(~ `Marital Status`) +
  labs(title = "Age vs Tax by Marital Status")
# Facet grid: Gender vs Marital Status
ggplot(data = employee_data) + 
  geom_point(mapping = aes(x = Age, y = Tax)) + 
  facet_grid(Gender ~ `Marital Status`) +
  labs(title = "Age vs Tax by Gender and Marital Status")
# Smooth line for Age vs Tax
ggplot(data = employee_data) + 
  geom_smooth(mapping = aes(x = Age, y = Tax)) +
  labs(title = "Smooth Trend: Age vs Tax")
# Points with smooth line
ggplot(data = employee_data) + 
  geom_point(mapping = aes(x = Age, y = Tax)) + 
  geom_smooth(mapping = aes(x = Age, y = Tax)) +
  labs(title = "Age vs Tax with Trend Line")
# Boxplot of Tax by Gender
ggplot(data = employee_data) + 
  geom_boxplot(mapping = aes(x = Gender, y = Tax)) +
  labs(title = "Tax Distribution by Gender")
# Boxplot of Tax by Satisfaction
ggplot(data = employee_data) + 
  geom_boxplot(mapping = aes(x = Satisfaction, y = Tax)) +
  labs(title = "Tax Distribution by Satisfaction Level")
# Bar chart of Gender distribution
ggplot(data = employee_data) + 
  geom_bar(mapping = aes(x = Gender)) +
  labs(title = "Gender Distribution")
# Stacked bar chart: Gender by Marital Status
ggplot(data = employee_data) + 
  geom_bar(mapping = aes(x = Gender, fill = `Marital Status`)) +
  labs(title = "Gender Distribution by Marital Status")
# Dodged bar chart
ggplot(data = employee_data) + 
  geom_bar(mapping = aes(x = Gender, fill = `Marital Status`), position = "dodge") +
  labs(title = "Gender and Marital Status Distribution")
# Histogram of Age
ggplot(data = employee_data) + 
  geom_histogram(mapping = aes(x = Age), bins = 10) +
  labs(title = "Age Distribution")
# Color preference by Gender
ggplot(data = employee_data) + 
  geom_bar(mapping = aes(x = `Coler Intersting`, fill = Gender), position = "dodge") +
  labs(title = "Color Preference by Gender") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
# Monthly Income vs Age by Perfume Usage
ggplot(data = employee_data) + 
  geom_point(mapping = aes(x = Age, y = `Monthly Income`, color = `Do customers use perfume`)) +
  labs(title = "Monthly Income vs Age by Perfume Usage")
# Height distribution by Gender
ggplot(data = employee_data) + 
  geom_boxplot(mapping = aes(x = Gender, y = Height)) +
  labs(title = "Height Distribution by Gender")
# Horizontal boxplot
ggplot(data = employee_data) + 
  geom_boxplot(mapping = aes(x = Satisfaction, y = Tax)) +
  coord_flip() +
  labs(title = "Tax by Satisfaction Level (Horizontal)")
# Fixed coordinate ratio for Height vs Monthly Income
ggplot(data = employee_data) + 
  geom_point(mapping = aes(x = Height, y = `Monthly Income`)) +
  coord_fixed(ratio = 0.1) +
  labs(title = "Height vs Monthly Income")
# Mean Tax by Satisfaction level
ggplot(data = employee_data) + 
  stat_summary(
    mapping = aes(x = Satisfaction, y = Tax),
    fun = mean, fun.min = min, fun.max = max
  ) +
  labs(title = "Tax Statistics by Satisfaction Level")

