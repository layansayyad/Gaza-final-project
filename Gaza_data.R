# add packages
library(tidyverse)
# Gaza data link 
Gaza_casualties_data <- read_csv("https://data.techforpalestine.org/api/v2/casualties_daily.csv")
names(Gaza_casualties_data)
glimpse(Gaza_casualties_data)
View(Gaza_casualties_data)
# this tells us the earliest and latest reported data 
range(Gaza_casualties_data$report_date)
# This tells us how many missing values in each column
colSums(is.na(Gaza_casualties_data))
Gaza_clean <- Gaza_casualties_data |>
  select(report_date, report_source, ext_killed_children_cum, ext_injured_cum, ext_killed_cum, ext_killed_women_cum, ext_med_killed_cum, ext_press_killed_cum, killed_cum, injured_cum)|>
  filter(report_date >= as.Date ("2023-10-07"), report_date <= as.Date ("2026-11-22")) |>
  arrange(report_date)
glimpse(Gaza_clean)

#Line graph of reported deaths and injuries 
ggplot(Gaza_clean, aes(x= report_date)) + geom_line(aes(y = killed_cum, color = "Deaths")) + geom_line(aes(y = injured_cum, color = "Injuries")) +
 scale_color_viridis_d(end = 0.8)+
  labs(
    title = "Reported Deaths and Injuries in Gaza", 
    subtitle = "October 2023 - November 2026",
    x = "Date",
    y = "Cumulative reported casualties",
    color = "Category",
    caption = "Source: Tech for Palestine"
  )+
  theme_minimal() +
  theme(
  plot.caption = element_text(hjust = 0),
   axis.title = element_text(face = "bold"))

ggplot(Gaza_clean, aes(x = report_date)) + geom_line (aes(y= ext_killed_children_cum, color = "Children")) + geom_line (aes ( y = ext_killed_women_cum, color = "Women")) +
scale_color_viridis_d(end = 0.8)+
labs(
 title= "Reported Deaths of Women and Children in Gaza ",
 subtitle = "October 2023 - November 2026",
x = "Date",
y = "Cumulative reported deaths",
color = "Category",
 caption = "Source: Tech for Palestine. Lastest reported values carried forward when updates are unavailable. "
) +
   theme_minimal() +
  theme(
  plot.caption = element_text(hjust = 0),
   axis.title = element_text(face = "bold"))
# Data from OCHA
Gaza_demographics <- tibble(
  Category = c("Men", "Women", "Children", "Elderly"),
  Deaths = c(34078, 10983, 21283, 5100)
)
ggplot(Gaza_demographics, aes(x = reorder(Category , -Deaths), y = Deaths))+ geom_col(fill = viridisLite::viridis(5)[3])+ 
  labs(
    title = "Identified Deaths in Gaza by Demographic Group",
    subtitle = "As of December 31, 2025",
    x = "Demographic group",
    y = "Identified Deaths",
   caption = "Source: UN OCHA, September 2, 2026"
  ) + theme_minimal() + 
  theme(
    plot.caption = element_text(hjust = 0),
axis.title = element_text(face = "bold"))

write_csv(Gaza_clean, "Gaza_clean.csv")
write_csv(Gaza_demographics, "Gaza_demographics.csv")