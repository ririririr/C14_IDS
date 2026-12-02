library(tidyverse)
library(countrycode)
library(dplyr)

employment <- read.csv('youth-not-in-education-employment-training.csv')

employment <- filter(employment,Code != '') #getting rid of empty entities

# data is not grouped by collum so i will use the countrycode package to get each country and assigned continent and then group the countries by continent
employment <- employment %>% mutate(continent = countrycode(Code, origin = 'iso3c',destination = 'continent',
                                                            custom_match = c('OWID_KOS' = 'Europe')))

#as this package groups south america and north america together i will need to extract the south and north amercicas sepratly
#using the following:

employment$continent[employment$continent %in% 'Americas'] <- 'North America'
employment$continent[countrycode(employment$Code, 'iso3c','region23',warn = FALSE) %in% 'South America'] <- 'South America'
employment <- rename(employment,Youth_Unemployment_Share = 'Share.of.youth.not.in.education..employment.or.training..total....of.youth.population.')
continent_employment <- employment

#now grouping to find min year of data for each continent so we can compare

mean_Share_Per_Year<- continent_employment %>% group_by(continent,Year) %>% summarise(mean(Youth_Unemployment_Share))
