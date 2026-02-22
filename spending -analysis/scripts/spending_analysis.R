#Loads libray adn imports dataset
library(tidyverse)
data <- read.csv("data/transactions.csv")
head(data)

#Creates new category variable depending on merchant description
data <- data %>%
  mutate(category = case_when(
    str_detect(description, "Walmart|Target|Amazon") ~ "Shopping",
    str_detect(description, "McDonalds|Restaurant") ~ "Food",
    str_detect(description, "Gas") ~ "Transportation",
    str_detect(description, "Netflix") ~ "Entertainment",
    str_detect(description, "Paycheck") ~ "Income",
    TRUE ~ "Other"
  ))
head(data)

#Converts date column to the proper format and extracts month
data <- data %>%
  mutate(
    date = as.Date(date),
    month = format(date, "%Y-%m")
  )
head(data)

#Summarize total amount by month and category
monthly_summary <- data %>%
  group_by(month, category) %>%
  summarise(
    total_amount = sum(amount),
    .groups = "drop"
  )
monthly_summary

#Summarize total spending/month
monthly_totals <- data %>%
  group_by(month) %>%
  summarise(
    total_spent = sum(amount),
    .groups = "drop"
  )
monthly_totals

#Creates a bar chart that shows spending by category
library(ggplot2)
ggplot(monthly_totals, aes(x = month, y = total_spent)) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Total Spending Per Month",
    x = "Month",
    y = "Total Amount"
  )

#Calculate total spending by category
category_totals <- data %>%
  group_by(category) %>%
  summarise(
    total_spent = sum(amount),
    .groups = "drop"
  )
category_totals

#Makes bar chart that shows spending by category
ggplot(category_totals, aes(x = category, y = total_spent, fill = category)) +
  geom_col() +
  labs(
    title = "Spending by Category",
    x = "Category",
    y = "Total Amount"
  ) +
  theme_minimal()

#Makes an output folder ONLY IF one doesn't already exist.
dir.create("output", showWarnings = FALSE)

#Exports cleaned dtaa and summary tables into CSV
write.csv(data, "output/clean_data.csv", row.names = FALSE)
write.csv(monthly_totals, "output/monthly_totals.csv", row.names = FALSE)
write.csv(category_totals, "output/category_totals.csv", row.names = FALSE)

#Save monthly/category charts as image files
p_month <- ggplot(monthly_totals, aes(x = month, y = total_spent)) +
  geom_col() +
  labs(title = "Total Spending Per Month", x = "Month", y = "Total Amount")
p_cat <- ggplot(category_totals, aes(x = category, y = total_spent, fill = category)) +
  geom_col() +
  labs(title = "Spending by Category", x = "Category", y = "Total Amount") +
  theme_minimal()
ggsave("output/monthly_spending.png", plot = p_month, width = 8, height = 5)
ggsave("output/category_spending.png", plot = p_cat, width = 8, height = 5)

#Identify the top merchants where the most money was spent
top_merchants <- data %>%
  filter(amount < 0) %>%
  group_by(description) %>%
  summarise(total_spent = sum(amount), .groups = "drop") %>%
  arrange(total_spent) %>%
  head(10)
top_merchants
write.csv(top_merchants, "output/top_merchants.csv", row.names = FALSE)

#Calculate avg spending stats per category
avg_by_category <- data %>%
  group_by(category) %>%
  summarise(
    avg_amount = mean(amount),
    sd_amount = sd(amount),
    n = n(),
    .groups = "drop"
  )
avg_by_category
write.csv(avg_by_category, "output/avg_by_category.csv", row.names = FALSE)

#Create and save the chart showing top merchats by spending
p_top <- ggplot(top_merchants, aes(x = reorder(description, total_spent), y = total_spent)) +
  geom_col() +
  coord_flip() +
  labs(title = "Top 10 Merchants by Spending", x = "Merchant", y = "Total Spent")
ggsave("output/top_merchants.png", plot = p_top, width = 9, height = 6)

#Summarize spending bby month and category then export
monthly_by_category <- data %>%
  group_by(month, category) %>%
  summarise(total_spent = sum(amount), .groups = "drop")
monthly_by_category
write.csv(monthly_by_category, "output/monthly_by_category.csv", row.names = FALSE)