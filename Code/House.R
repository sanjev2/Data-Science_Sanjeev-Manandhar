library(tidyverse)
library(dplyr)
library(stringr)
library(readr)
library(lubridate)
library(ggplot2)
library(scales)
library(fmsb)

house = read_csv('C:/Users/Sanjeev/OneDrive/Desktop/Sanjeev Manandhar 230315/Cleaned Data/HousePrices_clean.csv')


average_price <- house %>% 
  group_by(County, Year) %>% 
  summarise(Avg_Price = mean(Price))

house_price_south = house %>% 
  filter(County=="SOUTH YORKSHIRE") %>% 
  group_by(District)

house_price_west = house %>% 
  filter(County=="WEST YORKSHIRE") %>% 
  group_by(District)

avg_p_2024 <- house %>%
  filter(Year == "2024") %>% 
  group_by(District) %>% 
  summarise(Avg_Price_2024 = mean(Price))

#Line Graph: Average Prices   
ggplot(average_price, aes(x = Year, y = Avg_Price, color = County, group = County)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = c("SOUTH YORKSHIRE" = "red", "WEST YORKSHIRE" = "blue")) +
  scale_y_continuous(
    breaks = seq(0, max(average_price$Avg_Price), by = 10000),
    labels = comma
  ) +
  labs(
    title = "Average House Prices of South and West Yorkshire (2021–2024)",
    x = "Year",
    y = "Average Price",
    color = "County"
  ) +
  theme_minimal(base_size = 13) +  # Base text size
  theme(
    plot.title = element_text(size = 16, face = "bold", color = "black", margin = margin(b = 10)),
    axis.title.x = element_text(size = 13, margin = margin(t = 10), color = "black"),
    axis.title.y = element_text(size = 13, margin = margin(r = 10), color = "black"),
    axis.text = element_text(size = 11, color = "black"),
    legend.title = element_text(size = 12, face = "bold", color = "black"),
    legend.text = element_text(size = 11, color = "black")
  )

# Bar chart: Average Prices 
ggplot(avg_p_2024, aes(x = District, y = Avg_Price_2024, fill = District)) +
  geom_bar(stat = "identity") +
  labs(
    title = "Average House Prices by South and West Yorkshire (2024)",
    x = "District",
    y = "Average Price"
  ) +
  scale_y_continuous(
    breaks = seq(0, max(avg_p_2024$Avg_Price_2024) * 1.1, by = 50000),
    labels = comma
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 16, color = "darkblue", margin = margin(b = 10)),
    axis.title = element_text(size = 14, color = "black", margin = margin(t = 10)),
    axis.text = element_text(size = 12, color = "black"),
    legend.position = "none"
  )

# Boxplot: South Yorkshire
ggplot(house_price_south, aes(x = District, y = Price, fill = District)) +
  geom_boxplot(outlier.size = 1) +
  labs(
    title = "Distribution of House Prices Across South Yorkshire Districts (2021–2025)",
    x = "District",
    y = "Price"
  ) +
  scale_y_continuous(
    breaks = seq(0, max(house_price_south$Price, na.rm = TRUE), by = 50000),
    labels = comma
  ) +
  coord_cartesian(ylim = c(
    quantile(house_price_south$Price, 0.05, na.rm = TRUE),
    quantile(house_price_south$Price, 0.95, na.rm = TRUE)
  )) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, color = "darkgreen", margin = margin(b = 10)),
    axis.title = element_text(size = 14, color = "black", margin = margin(t = 10)),
    axis.text.x = element_text(size = 12, angle = 45, hjust = 1, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  )

# Boxplot: West Yorkshire
ggplot(house_price_west, aes(x = District, y = Price, fill = District)) +
  geom_boxplot(outlier.size = 1) +
  labs(
    title = "Distribution of House Prices Across West Yorkshire Districts (2021–2025)",
    x = "District",
    y = "Price"
  ) +
  scale_y_continuous(
    breaks = seq(0, max(house_price_south$Price, na.rm = TRUE), by = 50000),
    labels = comma
  ) +
  coord_cartesian(ylim = c(
    quantile(house_price_south$Price, 0.05, na.rm = TRUE),
    quantile(house_price_south$Price, 0.95, na.rm = TRUE)
  )) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, color = "darkred", margin = margin(b = 10)),
    axis.title = element_text(size = 14, color = "black", margin = margin(t = 10)),
    axis.text.x = element_text(size = 12, angle = 45, hjust = 1, color = "black"),
    axis.text.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  )