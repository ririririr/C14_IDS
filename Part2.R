library(tidyverse)
library(countrycode)
library(dplyr)
library(ggplot2)

employment <- read.csv("/Users/t/Documents/GitHub/C14_IDS/datasets/youth-not-in-education-employment-training.csv")

continents <- read.csv("/Users/t/Documents/GitHub/C14_IDS/datasets/continents-according-to-our-world-in-data.csv")

#combine both of these csv files so i can group by continent

combined <- employment %>% left_join(continents %>% select(Code,Continent), by = 'Code')

# tidying data
combined <- rename(combined,Youth_Unemployment_Share = 'Share.of.youth.not.in.education..employment.or.training..total....of.youth.population.')
continent_employment <- combined

#now grouping to find min year of data for each continent so we can compare

mean_Share_Per_Year<- continent_employment %>% filter(!is.na(Continent)) %>% group_by(Continent,Year) %>% summarise(mean_share = mean(Youth_Unemployment_Share))

mean_Share_Per_Year$mean_share <- as.numeric(mean_Share_Per_Year$mean_share)

SA_EUR <- mean_Share_Per_Year %>% filter(Year >=2010) %>% filter(Year <= 2020) %>% ggplot(aes(x = Year, y = mean_share, colour = Continent)) +
  geom_point() +
  geom_line() +
  facet_wrap(~Continent) +
  labs(Title = 'Change in NEET rate over time', x = 'Year', y= 'NEET rate as a %')
SA_EUR

neet_changes <- mean_Share_Per_Year %>% filter(Year >=2010) %>% filter(Year <= 2020) %>%
  mutate(period = if_else(Year <= 2015, "early", "late")) %>%
  group_by(Continent, period) %>%
  summarise(period_mean = mean(mean_share, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = period, values_from = period_mean) %>%
  mutate(pct_change = (late - early) / early * 100)

neet_changes

neet_bar <- ggplot(neet_changes, aes(x = reorder(Continent, pct_change), y = pct_change, fill = pct_change > 0)) +
  geom_col() +
  geom_hline(yintercept = 0) +
  geom_text(aes(label = sprintf("%+.1f%%", pct_change),
                vjust = if_else(pct_change > 0, -0.4, 1.2))) +
  scale_fill_manual(values = c("TRUE" = "firebrick", "FALSE" = "steelblue"), guide = "none") +
  labs(title = "% change in mean youth NEET rate, 2010–15 to 2016–20",
       x = NULL, y = "% change")

neet_bar


