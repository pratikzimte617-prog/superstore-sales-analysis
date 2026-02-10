# Load libraries
library(tidyverse)
library(lubridate)

# Load Dataset (Assuming you downloaded 'train.csv' from Kaggle Superstore)
# df <- read.csv("train.csv") 

# --- FOR DEMO: Generating Sample Structure ---
df <- data.frame(
  Category = rep(c("Furniture", "Office Supplies", "Technology"), each=100),
  Sales = c(runif(100, 100, 500), runif(100, 10, 100), runif(100, 200, 1000)),
  Profit = c(runif(100, -50, 50), runif(100, 5, 30), runif(100, 50, 200)),
  Order_Date = seq(as.Date('2023-01-01'), by='days', length.out=300)
)

# 1. Data Cleaning: Convert dates and handle negative profits
df$Order_Date <- as.Date(df$Order_Date)

# 2. Analysis: Profitability by Category
category_analysis <- df %>%
  group_by(Category) %>%
  summarise(Total_Sales = sum(Sales),
            Total_Profit = sum(Profit),
            Margin = (Total_Profit / Total_Sales) * 100)

# 3. Visualization: Sales vs Profit
ggplot(category_analysis, aes(x = Category, y = Total_Sales, fill = Category)) +
  geom_bar(stat = "identity", alpha = 0.8) +
  geom_line(aes(y = Total_Profit * 5, group = 1), color = "red", size = 1) + # Scaled profit line
  scale_y_continuous(sec.axis = sec_axis(~./5, name = "Total Profit")) +
  theme_minimal() +
  labs(title = "Sales vs. Profitability by Category",
       subtitle = "Red line indicates total profit performance",
       y = "Total Sales")
