# Install packages
install.packages(c("tidyverse", "lubridate", "skimr", "janitor", "ggplot2"))
install.packages("corrplot")

# Load libraries
library(tidyverse)
library(lubridate)
library(skimr)
library(janitor)
library(ggplot2)
library(corrplot)

# set global options
options(
  scipen = 999,
  digits = 6,
  max.print = 1e6,
  tibble.width = Inf,
  tibble.print_max = Inf,
  width = 120
)
# Import and read the csv file containing the uber dataset into R and store it as an object called Uber.
uber <- read.csv("~/Uber/raw_datasets/Uber.csv")

# Clean the column names of the uber dataset
uber_clean <- clean_names(uber)

#inspect data
names(uber_clean)
head(uber_clean)
tail(uber_clean)
str(uber_clean)
glimpse(uber_clean)
summary(uber_clean)

#detailed summary
skim(uber_clean)

## Variable Identification
# catalog variables
numeric_cols <- c("pickups","spd","vsb","temp","dewp","slp","pcp01","pcp06","pcp24","sd")
categorical_cols <- c("borough","hday")

## Replace missing Categorical variables with Unknown
# Categorical missing → "Unknown"
uber_clean[categorical_cols] <- lapply(uber_clean[categorical_cols], 
                                       function(x) ifelse(is.na(x), "Unknown", x))

# Replace missing numerical variables with the meadian
uber_clean[numeric_cols] <- lapply(uber_clean[numeric_cols], 
                                   function(x) ifelse(is.na(x), median(x, na.rm = TRUE), x))
# Engineer new variables
uber_clean <- uber_clean %>%
  mutate(
    pickup_dt = ymd_hms(pickup_dt),
    hour = hour(pickup_dt),
    weekday = wday(pickup_dt, label = TRUE),
    month = month(pickup_dt, label = TRUE)
  )

uber_clean <- uber_clean %>%
  mutate(
    precipitation_total = pcp01 + pcp06 + pcp24,
    temp_feel = temp - ((100 - vsb) * 0.05),  # proxy discomfort metric
    is_weekend = ifelse(weekday %in% c("Sat","Sun"), 1, 0)
  )
    
#Correlation matrix
numeric_varb <- uber%>%
  select(where(is.numeric))

str(numeric_varb)
cor_matrix <- cor(
  numeric_varb,
  use = "pairwise.complete.obs",
  method = "pearson"
)
print(round(cor_matrix, 2))

#Correlation plot
corrplot(
  cor_matrix,
  method = "color",
  type = "upper",
  order = "hclust",
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45,
  number.cex = 0.7,
  diag = FALSE
)

# Average pickups by hour
pickups_by_hour <- uber_clean %>%
  group_by(hour) %>%
  summarize(avg_pickups = mean(pickups))

ggplot(pickups_by_hour, aes(x = hour, y = avg_pickups, group = 1)) +
  geom_line(color = "skyblue") +
  geom_point(color = "skyblue", size = 2) +
  labs(title = "Average Pickups by Hour of Day", x = "Hour of Day", y = "Average Pickups")

# Total pickups by month

# Total pickups by month
pickups_by_month <- uber_clean %>%
  group_by(month) %>%
  summarize(total_pickups = sum(pickups, na.rm = TRUE))

# Ensure months are in chronological order
pickups_by_month$month <- factor(
  pickups_by_month$month,
  levels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun")
)

ggplot(pickups_by_month,
       aes(x = month, y = total_pickups, group = 1)) +
  geom_line(color = "steelblue", linewidth = 1.2) +
  geom_point(color = "steelblue", size = 3) +
  labs(
    title = "Total Pickups by Month",
    x = "Month",
    y = "Total Pickups"
  ) +
  theme_minimal()


# Total Pickups by Day


# Total pickups by weekday
pickups_by_weekday <- uber_clean %>%
  group_by(weekday) %>%
  summarize(total_pickups = sum(pickups, na.rm = TRUE))

# Ensure weekdays are in the correct order
pickups_by_weekday$weekday <- factor(
  pickups_by_weekday$weekday,
  levels = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
)

ggplot(pickups_by_weekday,
       aes(x = weekday, y = total_pickups, group = 1)) +
  geom_line(color = "steelblue", linewidth = 1.2) +
  geom_point(color = "steelblue", size = 3) +
  labs(
    title = "Total Pickups by Weekday",
    x = "Weekday",
    y = "Total Pickups"
  ) +
  theme_minimal()


The bar chart displays total pickups ordered from lowest to highest, revealing a steady increase in demand as the week progresses. Monday experiences the lowest volume of pickups, staying under 1,750,000, followed by a slight increase on Tuesday and Wednesday, which exhibit nearly identical mid-week plateau levels. Interestingly, Sunday occupies the exact middle position of the data, seeing higher demand than the early workweek but falling short of the late-week surge. Demand ramps up significantly on Thursday and Friday, ultimately peaking on Saturday, which records the highest volume of total pickups at nearly 2,500,000.

# Total Pickups by Borough (Geographical)

# Total pickups by area (borough)
pickups_by_borough <- uber_clean %>%
  group_by(borough) %>%
  summarize(total_pickups = sum(pickups, na.rm = TRUE))

ggplot(pickups_by_borough, aes(x = reorder(borough, total_pickups), y = total_pickups)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  labs(
    title = "Total Pickups by Area",
    x = "Area",
    y = "Total Pickups"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


Manhattan overwhelmingly dominates the data with over 10 million total ride pickups, vastly outperforming all other locations combined. Brooklyn and Queens follow as distant second and third choices, registering roughly 2.3 million and 1.3 million pickups respectively. The remaining categories—the Bronx, Staten Island, Unknown, and EWR—show minimal to near-zero activity on this scale, with the Bronx sitting well under 250,000 trips. Overall, the chart demonstrates a massive concentration of ride-hailing demand centered almost entirely within a single borough.

# Total Pickups by Temperature

ggplot(uber_clean, aes(x = temp, y = pickups)) +
  stat_summary_bin(
    fun = "sum",
    binwidth = 5,
    geom = "bar",
    aes(fill = after_stat(x)),
    color = "white"
  ) +
  scale_fill_viridis_c() +
  labs(
    title = "Total Pickups by Temperature",
    x = "Temperature (Fahrenheit)",
    y = "Total Pickups",
    fill = "Temperature"
  )

# Total Pickups by Dew point

ggplot(uber_clean, aes(x = dewp, y = pickups)) +
  stat_summary_bin(
    fun = "sum",
    binwidth = 5,
    geom = "bar",
    aes(fill = after_stat(x)),
    color = "skyblue"
  ) +
  scale_fill_viridis_c() +
  labs(
    title = "Total Pickups by Dew point",
    x = "Dew point(dewp) -Fahrenheit",
    y = "Total Pickups",
    fill = "Temperature"
  )


# Total Pickups by SPd(windspeed)

# Total pickups by windspeed
pickups_by_spd <- uber_clean %>%
  group_by(spd) %>%
  summarize(totalpickups = sum(pickups))



ggplot(pickups_by_spd, aes(x = spd, y = totalpickups, group = 1)) +
  geom_line(color = "skyblue") +
  geom_point(color = "skyblue", size = 2) +
  labs(title = "Total Pickups by SPd(windspeed)", x = "Spd(Wind speed)", y = "Total Pickups")

# Total Pickups by vsb(Visibility in miles)

# Total pickups by visibility
pickups_by_vsb <- uber_clean %>%
  group_by(vsb) %>%
  summarize(totalpickups = sum(pickups))

#rm(pickups_by_vsb)
ggplot(pickups_by_vsb, aes(x = vsb, y = totalpickups, group = 1)) +
  geom_line(color = "skyblue") +
  geom_point(color = "skyblue", size = 2) +
  labs(title = "Total Pickups by vsb(Visibility in miles)", x = " vsb(Visibility in Miles)", y = "Total Pickups")


# Pickups on Dry vs. Rainy Hours

# Boxplot for pickups by 1-hour precipitation
ggplot(uber_clean, aes(x = as.factor(pcp01 > 0), y = pickups)) +
  geom_boxplot(fill = c("lightgrey", "lightblue")) +
  labs(title = "Pickups on Dry vs. Rainy Hours", x = "Precipitation (FALSE = No Rain / TRUE = Rain)", y = "Pickups")



# Pickups: Holiday vs. Non-Holiday (Special Events)

barplot(table(uber_clean$hday),
        main = "Holiday vs Non-Holiday Trips",
        xlab = "Holiday (Y/N)",
        ylab = "Frequency",
        col = c("grey", "skyblue"))


manhattan_data <- uber_clean %>%
  filter(borough == "Manhattan")


# Hourly Pickup Patterns in Manhattan
manhattan_data %>%
  group_by(hour, rain = pcp01 > 0) %>%
  summarise(avg_pickups = mean(pickups, na.rm = TRUE)) %>%
  ggplot(aes(hour, avg_pickups, color = rain)) +
  geom_line(size = 1.2) +
  labs(
    title = "Manhattan Pickups by Hour: Rainy vs Dry Conditions",
    x = "Hour of Day",
    y = "Average Pickups"
  )


# Weekday vs Weekend Analysis for Manhattan

summary_day <- manhattan_data %>%
  group_by(is_weekend, rain = pcp01 > 0) %>%
  summarise(
    avg_pickups = mean(pickups, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(summary_day,
       aes(x = factor(is_weekend,
                      levels = c(0, 1),
                      labels = c("Weekday", "Weekend")),
           y = avg_pickups,
           fill = factor(rain))) +
  geom_col(position = "dodge") +
  labs(
    title = "Average Manhattan Pickups by Day Type and Rain Condition",
    x = "Day Type",
    y = "Average Pickups",
    fill = "Rain"
  ) +
  theme_minimal()



# Rain Intensity Analysis for Manhattan


#Create Rain Categories
manhattan_data <- manhattan_data %>%
  mutate(
    rain_level = case_when(
      pcp01 == 0 ~ "No Rain",
      pcp01 <= 1 ~ "Light Rain",
      pcp01 <= 5 ~ "Moderate Rain",
      TRUE ~ "Heavy Rain"
    )
  )

#box plot for comparison
ggplot(manhattan_data,
       aes(x = rain_level,
           y = pickups,
           fill = rain_level)) +
  geom_boxplot() + scale_fill_manual(values = c(
    "Light Rain" = "#00B0C0",
    "No Rain" = "#F07060"
  )) +
  labs(
    title = "Manhattan Pickups by Rainfall Intensity",
    x = "Rainfall Category",
    y = "Pickups"
  ) +
  theme_minimal()

# Average Pickups Bar Plot for Manhattan
rain_summary <- manhattan_data %>%
  group_by(rain_level) %>%
  summarise(avg_pickups = mean(pickups, na.rm = TRUE))

ggplot(rain_summary,
       aes(rain_level,
           avg_pickups,
           fill = rain_level)) +
  geom_col() +
  labs(
    title = "Average Manhattan Pickups by Rainfall Intensity",
    x = "Rainfall Category",
    y = "Average Pickups"
  ) +
  theme_minimal()

# Temperature and Pickups in Manhattan


#Create temperature groups
manhattan_data <- manhattan_data %>%
  mutate(
    temp_group = cut(
      temp,
      breaks = c(-Inf, 40, 50, 60, 70, 80, Inf),
      labels = c("<40°F", "40-50°F", "50-60°F",
                 "60-70°F", "70-80°F", ">80°F")
    )
  )
# Calculate average pickups
temp_summary <- manhattan_data %>%
  group_by(temp_group) %>%
  summarise(
    avg_pickups = mean(pickups, na.rm = TRUE),
    .groups = "drop"
  )
# plot
ggplot(temp_summary,
       aes(x = temp_group,
           y = avg_pickups,
           fill = temp_group)) +
  geom_col() +
  labs(
    title = "Average Manhattan Pickups by Temperature Range",
    x = "Temperature Range(Fahrenheit)",
    y = "Average Pickups"
  ) +
  theme_minimal() +
  guides(fill = "none")



# Monthly Trends in Manhattan
monthly_summary <- manhattan_data %>%
  group_by(month, rain = pcp01 > 0) %>%
  summarise(avg_pickups = mean(pickups, na.rm = TRUE),
            .groups = "drop")

ggplot(monthly_summary,
       aes(x = month,
           y = avg_pickups,
           color = as.factor(rain),
           group = rain)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  labs(
    title = "Monthly Manhattan Pickups: Rainy vs Dry Conditions",
    x = "Month",
    y = "Average Pickups",
    color = "Rain"
  ) +
  theme_minimal()