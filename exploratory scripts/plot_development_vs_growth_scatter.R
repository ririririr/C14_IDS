library(ggplot2)

root <- if (dir.exists("datasets")) "." else ".."
data_dir <- file.path(root, "datasets")
graph_dir <- file.path(root, "graphs")
dir.create(graph_dir, showWarnings = FALSE)

# Read GDP per capita and continent data.
gdp_pc <- read.csv(file.path(data_dir, "gdp-per-capita-worldbank.csv"))
continents <- read.csv(file.path(
  data_dir, "continents-according-to-our-world-in-data.csv"
))
names(gdp_pc) <- c("country", "code", "year", "gdp_per_capita")

# Calculate annual GDP per capita growth for 2011–2020.
current <- subset(gdp_pc, year %in% 2011:2020)
previous <- subset(gdp_pc, year %in% 2010:2019,
                   select = c("code", "year", "gdp_per_capita"))
previous$year <- previous$year + 1
names(previous)[3] <- "previous_gdp_per_capita"
growth <- merge(current, previous, by = c("code", "year"))
growth$growth_rate <- 100 * (
  growth$gdp_per_capita / growth$previous_gdp_per_capita - 1
)
growth <- subset(growth, !is.na(growth_rate) &
                   previous_gdp_per_capita > 0)

# Add continent and average growth once per country.
growth <- merge(growth, continents[, c("Code", "Continent")],
                by.x = "code", by.y = "Code")
growth$continent <- growth$Continent
growth <- subset(growth, continent %in% c(
  "Africa", "Asia", "Europe", "North America", "Oceania", "South America"
))
country_averages <- do.call(rbind, lapply(split(growth, growth$code), function(d) {
  data.frame(
    country = d$country[1],
    code = d$code[1],
    continent = d$continent[1],
    years_available = nrow(d),
    average_growth = mean(d$growth_rate)
  )
}))

# Add 2010 GDP per capita and use the same sample rule as the regression.
baseline <- subset(gdp_pc, year == 2010,
                   select = c("code", "gdp_per_capita"))
names(baseline)[2] <- "gdp_per_capita_2010"
country_averages <- merge(country_averages, baseline, by = "code")
country_averages <- subset(country_averages,
                           years_available >= 9 &
                             !is.na(gdp_per_capita_2010) &
                             gdp_per_capita_2010 > 0)

# Plot each country's average growth against its 2010 development level.
p <- ggplot(country_averages,
            aes(gdp_per_capita_2010, average_growth, color = continent)) +
  geom_hline(yintercept = 0, color = "grey55", linewidth = 0.4) +
  geom_point(size = 2.4, alpha = 0.8) +
  scale_x_log10(labels = scales::label_dollar(accuracy = 1)) +
  scale_color_manual(values = c(
    "Africa" = "#176B87", "Asia" = "#E07A28", "Europe" = "#568B3F",
    "North America" = "#8B6BB1", "Oceania" = "#D1A52C",
    "South America" = "#C75B5B"
  )) +
  labs(
    title = "Initial GDP per capita and subsequent growth",
    subtitle = "One point per country; 2010 GDP per capita vs. average annual growth, 2011–2020",
    x = "GDP per capita in 2010 (constant 2017 PPP dollars; log scale)",
    y = "Average annual GDP per capita growth (%)",
    color = "Continent",
    caption = "Includes countries with at least 9 of 10 annual growth observations."
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", plot.caption = element_text(hjust = 0))

ggsave(file.path(graph_dir, "development-vs-gdp-per-capita-growth-2011-2020.png"),
       p, width = 7.5, height = 7.5, dpi = 300)
