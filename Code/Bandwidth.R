library(tidyverse)
library(dplyr)
library(stringr)
library(readr)
library(lubridate)
library(ggplot2)
library(scales)
library(fmsb)


band = read_csv("C:/Users/Sanjeev/OneDrive/Desktop/Sanjeev Manandhar 230315/Cleaned Data/Band_clean.csv")


bandwidth_south = band %>% 
  filter(County=="SOUTH YORKSHIRE") %>% 
  group_by(District)

bandwidth_south <- bandwidth_south %>%
  mutate(`Avg_download` = as.numeric(`Avg_download`))


town_bandwidth_south <- bandwidth_south %>% 
  drop_na(`Avg_download`) %>% 
  group_by(Town) %>%
  summarise(`Average_download` = mean(`Avg_download`, na.rm = TRUE))


bandwidth_west = band %>% 
  filter(County=="WEST YORKSHIRE") %>% 
  group_by(District)

bandwidth_west <- bandwidth_west %>%
  mutate(`Avg_download` = as.numeric(`Avg_download`))


# Grouped data for towns in West Yorkshire
town_bandwidth_west <- bandwidth_west %>% 
  drop_na(`Avg_download`) %>% 
  group_by(Town) %>%
  summarise(`Average_download` = mean(`Avg_download`, na.rm = TRUE))

# South Yorkshire District Boxplot
ggplot(bandwidth_south, aes(x = District, y = `Avg_download`, fill = District)) +
  geom_boxplot(outlier.size = 1) +
  labs(
    title = "Average Internet Download Speed of South Yorkshire Districts",
    x = "District",
    y = "Speed (Mbps)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, color = "darkblue", margin = margin(b = 10)),
    axis.title = element_text(size = 14, color = "black", margin = margin(t = 10)),
    axis.text.x = element_text(size = 12, color = "black", angle = 45, hjust = 1),
    axis.text.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  )

# West Yorkshire District Boxplot
ggplot(bandwidth_west, aes(x = District, y = `Avg_download`, fill = District)) +
  geom_boxplot(outlier.size = 1) +
  labs(
    title = "Average Internet Download Speed of West Yorkshire Districts",
    x = "District",
    y = "Speed (Mbps)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, color = "darkgreen", margin = margin(b = 10)),
    axis.title = element_text(size = 14, color = "black", margin = margin(t = 10)),
    axis.text.x = element_text(size = 12, color = "black", angle = 45, hjust = 1),
    axis.text.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  )

# South Yorkshire Town Bar Chart
ggplot(town_bandwidth_south, aes(x = Town, y = `Average_download`, fill = Town)) +
  geom_bar(stat = "identity") +
  labs(
    title = "Average Internet Download Speed of South Yorkshire Towns",
    x = "Town",
    y = "Avg Download Speed (Mbps)"
  ) +
  scale_y_continuous(labels = label_number(accuracy = 0.1)) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 16, color = "darkblue", margin = margin(b = 10)),
    axis.title = element_text(size = 14, color = "black", margin = margin(t = 10)),
    axis.text.x = element_text(size = 12, color = "black", angle = 45, hjust = 1),
    axis.text.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  )

# West Yorkshire Town Bar Chart
ggplot(town_bandwidth_west, aes(x = Town, y = `Average_download`, fill = Town)) +
  geom_bar(stat = "identity") +
  labs(
    title = "Average Internet Download Speed of West Yorkshire Towns",
    x = "Town",
    y = "Avg Download Speed (Mbps)"
  ) +
  scale_y_continuous(labels = label_number(accuracy = 0.1)) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 16, color = "darkgreen", margin = margin(b = 10)),
    axis.title = element_text(size = 14, color = "black", margin = margin(t = 10)),
    axis.text.x = element_text(size = 12, color = "black", angle = 45, hjust = 1),
    axis.text.y = element_text(size = 12, color = "black"),
    legend.position = "none"
  )