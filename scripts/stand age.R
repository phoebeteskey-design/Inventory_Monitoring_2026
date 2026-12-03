library(readr)
library(dplyr)

saguaro <- read_csv("data_raw/saguaro.csv")

saguaro <- saguaro %>%
  mutate(
    Age_yr = case_when(
      `Ht(meters)` >= 0   & `Ht(meters)` < 0.5 ~ 15,
      `Ht(meters)` >= 0.5 & `Ht(meters)` < 1   ~ 25,
      `Ht(meters)` >= 1   & `Ht(meters)` < 2   ~ 40,
      `Ht(meters)` >= 2   & `Ht(meters)` < 3   ~ 55,
      `Ht(meters)` >= 3   & `Ht(meters)` < 4   ~ 70,
      `Ht(meters)` >= 4   & `Ht(meters)` < 5   ~ 80,
      `Ht(meters)` >= 5   & `Ht(meters)` < 6   ~ 90,
      `Ht(meters)` >= 6   & `Ht(meters)` < 7   ~ 100,
      `Ht(meters)` >= 7   & `Ht(meters)` < 8   ~ 110,
      `Ht(meters)` >= 8   & `Ht(meters)` < 9   ~ 120,
      `Ht(meters)` >= 9   & `Ht(meters)` < 10  ~ 135,
      `Ht(meters)` >= 10                       ~ 150,
      TRUE                                     ~ NA_real_
    )
  )

head(saguaro)
write_csv(saguaro, "saguaro_with_age.csv")

library(tidyverse)

ggplot(saguaro, aes(x = Age_yr)) +
  geom_histogram(bins = 10) +
  labs(x = "Age", y = "Count", title = "Counts of saguaro by age")
  theme_minimal()

saguaro2 <- read_csv("data_raw/saguaro_with_age.csv")

ggplot(saguaro2, aes(x = Age)) +
  geom_histogram(bins = 10) + 
  labs(x = "Age", y = "Count", title = "Counts of saguaro by age")+
  theme_minimal()

height_counts <- saguaro %>%
  count(Age_yr, name = "count")

print(height_counts)

slope <- read_csv("data_raw/aspect slope.csv")

ggplot(slope, aes(x = `Ht(meters)`, y = `slope (deg)`))+
  geom_point()+
  geom_smooth(method = "lm")

ggplot(slope, aes(x = `Aspect`, y = `Ht(meters)`))+
  geom_boxplot()+
  geom_jitter(alpha = 0.5, width = 0.1)
