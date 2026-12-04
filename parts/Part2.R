library(tidyverse)
library(countrycode)
library(dplyr)
library(ggplot2)

employment <- read.csv(file.choose())

continents <- read.csv(file.choose())

#combine both of these csv files so i can group by continent

combined <- employment %>% left_join(continents %>% select(Code,Continent), by = 'Code')

# tidying data
combined <- rename(combined,Youth_Unemployment_Share = 'Share.of.youth.not.in.education..employment.or.training..total....of.youth.population.')
continent_employment <- combined

#now grouping to find min year of data for each continent so we can compare

mean_Share_Per_Year<- continent_employment %>% filter(!is.na(Continent)) %>% group_by(Continent,Year) %>% summarise(mean_share = mean(Youth_Unemployment_Share))

mean_Share_Per_Year$mean_share <- as.numeric(mean_Share_Per_Year$mean_share)

SA_EUR <- mean_Share_Per_Year %>% ggplot(aes(x = Year, y = mean_share, colour = Continent)) +
  geom_point() +
  geom_line() +
  facet_wrap(~Continent) +
  labs(Title = 'Change in NEET rate over time', x = 'Year', y= 'NEET rate as a %')
SA_EUR


