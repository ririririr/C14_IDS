library(tidyverse)

data_dir <- "datasets"
graph_dir <- "graphs"

employment <- read.csv(file.path(
  data_dir, "youth-not-in-education-employment-training.csv"
))
continents <- read.csv(file.path(
  data_dir, "continents-according-to-our-world-in-data.csv"
))

#extra csv for avg enrollment in secondary school
#Gross enrolment ratio = (number of students enrolled in secondary school, of any age) ÷ (population of the official secondary-school age group) × 100
enrollment <- read.csv(file.path(
  data_dir, "secondary-school-enrollment-worldbank.csv"
), skip = 4)

#combine both of these csv files so i can group by continent

combined <- employment %>% left_join(continents %>% select(Code,Continent), by = 'Code')

# tidying data
combined <- rename(combined,Youth_Unemployment_Share = 'Share.of.youth.not.in.education..employment.or.training..total....of.youth.population.')
continent_employment <- combined

#now grouping to find min year of data for each continent so we can compare

mean_Share_Per_Year<- continent_employment %>% filter(!is.na(Continent)) %>% group_by(Continent,Year) %>% summarise(mean_share = mean(Youth_Unemployment_Share))

mean_Share_Per_Year$mean_share <- as.numeric(mean_Share_Per_Year$mean_share)

#This is the mean NEET rate for all years from 2010 to 2020 as we want to see the changes of the NEET rates before and after the UN implemented target in 2015 so 5 years before and 5 years after
SA_EUR <- mean_Share_Per_Year %>% filter(Year >=2010) %>% filter(Year <= 2020) %>% ggplot(aes(x = Year, y = mean_share, colour = Continent)) +
  geom_point() +
  geom_line() +
  facet_wrap(~Continent) +
  labs(Title = 'Change in NEET rate over time', x = 'Year', y= 'NEET rate as a %')
ggsave(file.path(graph_dir, "part2-neet-trend-by-continent-2010-2020.png"),
       plot = SA_EUR, width = 10, height = 6, dpi = 300)


# Graphing changes in a bar chart sing ggplot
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

ggsave(file.path(graph_dir,
                 "part2-neet-period-change-2010-2015-vs-2016-2020.png"),
       plot = neet_bar, width = 10, height = 6, dpi = 300)

#finding  enrolment avg for years 2016 to 2020 as i want to plot a scatter plot of enrollment rates compared to NEET rates in the diffrent continents

#enrollment rate average
enrol_avg <- enrollment %>%
  select(Code = Country.Code,X2016,X2017,X2018,X2019,X2020) %>%. # from these years in the data
  pivot_longer(-Code, names_to = "Year", values_to = "enrolment_rate") %>%
  group_by(Code) %>%
  summarise(enrolment_rate = mean(enrolment_rate, na.rm = TRUE))

  #neet rate average aklready found previously so just need to filter from these years
neet_avg <- combined %>% filter(Year >=2016, Year <=2020) %>%
  group_by(Code,Continent) %>%
  summarise(neet_rate = mean(Youth_Unemployment_Share))

#Joining two data points so i can plot the data
enrol_neet <- neet_avg %>%
  inner_join(enrol_avg, by = "Code") %>%
  filter(!is.na(enrolment_rate))

#using ggplot to plot data in a scatter plot
enrol_scatter <- ggplot(enrol_neet, aes(x = enrolment_rate, y = neet_rate)) +
  geom_point(aes(colour = Continent)) +
  geom_smooth(method = "lm", se = FALSE, colour = "blue") +
  labs(title = "Secondary School Enrolment vs NEET (2018-2020)",
       x = "Secondary school enrolment (% gross)",
       y = "NEET rate (%)",
       colour = "Continent") +
  theme_minimal()
ggsave(file.path(graph_dir, "part2-secondary-school-enrollment-vs-neet.png"),
       plot = enrol_scatter, width = 10, height = 6, dpi = 300)


