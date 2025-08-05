library(tidyverse)
library(dplyr)
library(stringr)
library(readr)
library(lubridate)

school = read_csv("C:/Users/Sanjeev/OneDrive/Desktop/Sanjeev Manandhar 230315/Cleaned Data/School_clean.csv")

south_yorkshire <- school %>%
  filter(County == "SOUTH YORKSHIRE") %>% 
  group_by(District)

west_yorkshire <- school %>%
  filter(County == "WEST YORKSHIRE") %>% 
  group_by(District)

district_scores <- school %>%
  group_by(District) %>%
  summarise(avg_score = mean(ATT8SCR, na.rm = TRUE)) 

# Boxplot: South Yorkshire Attainment 8 Scores
ggplot(south_yorkshire, aes(x = District, y = ATT8SCR)) +
  geom_boxplot(fill = "red", color = "darkblue") +
  labs(
    title = "Boxplot of Attainment 8 Scores Across South Yorkshire Districts",
    x = "District",
    y = "Attainment 8 Score"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, color = "darkblue", margin = margin(b = 10)),
    axis.title = element_text(size = 14, color = "black", margin = margin(t = 10)),
    axis.text = element_text(size = 12, color = "black")
  )

# Boxplot: West Yorkshire Attainment 8 Scores
ggplot(west_yorkshire, aes(x = District, y = ATT8SCR)) +
  geom_boxplot(fill = "blue", color = "pink") +
  labs(
    title = "Boxplot of Attainment 8 Scores Across West Yorkshire Districts",
    x = "District",
    y = "Attainment 8 Score"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, color = "purple", margin = margin(b = 10)),
    axis.title = element_text(size = 14, color = "black", margin = margin(t = 10)),
    axis.text = element_text(size = 12, color = "black")
  )



# Create horizontal bar chart
ggplot(district_scores, aes(x = reorder(District, avg_score), y = avg_score, fill = District)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = round(avg_score, 1)), hjust = -0.1, size = 4, color = "black") +
  coord_flip() +
  labs(
    title = "Average Attainment 8 Score per District – 2024",
    x = "District",
    y = "Average Attainment 8 Score"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, color = "darkblue", margin = margin(b = 10)),
    axis.title = element_text(size = 14, color = "black"),
    axis.text = element_text(size = 12, color = "black")
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)))
