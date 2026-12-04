root <- if (dir.exists("datasets")) "." else ".."
data_dir <- file.path(root, "datasets")

# Read GDP per capita and continent data.
gdp_pc <- read.csv(file.path(data_dir, "gdp-per-capita-worldbank.csv"))
continents <- read.csv(file.path(
  data_dir, "continents-according-to-our-world-in-data.csv"
))
names(gdp_pc) <- c("country", "code", "year", "gdp_per_capita")

# Calculate annual GDP per capita growth for 2010–2020.
current <- subset(gdp_pc, year %in% 2010:2020)
previous <- subset(gdp_pc, year %in% 2009:2019,
                   select = c("code", "year", "gdp_per_capita"))
previous$year <- previous$year + 1
names(previous)[3] <- "previous_gdp_per_capita"
growth <- merge(current, previous, by = c("code", "year"))
growth$growth_rate <- 100 * (
  growth$gdp_per_capita / growth$previous_gdp_per_capita - 1
)
growth <- subset(growth, !is.na(growth_rate) &
                   previous_gdp_per_capita > 0)

# Keep the six inhabited continents.
growth <- merge(growth, continents[, c("Code", "Continent")],
                by.x = "code", by.y = "Code")
growth$continent <- growth$Continent
growth <- subset(growth, continent %in% c(
  "Africa", "Asia", "Europe", "North America", "Oceania", "South America"
))

# Use one average growth value per country with at least 9 years of data.
country_averages <- do.call(rbind, lapply(split(growth, growth$code), function(d) {
  data.frame(
    country = d$country[1],
    continent = d$continent[1],
    years_available = nrow(d),
    average_growth = mean(d$growth_rate)
  )
}))
country_averages <- subset(country_averages, years_available >= 9)

# Test whether country-average growth distributions differ by continent.
print(kruskal.test(average_growth ~ continent, data = country_averages))
