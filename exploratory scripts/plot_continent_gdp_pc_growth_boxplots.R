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

# Match each year's GDP per capita with the previous year's value.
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

# Add continent names and keep the six inhabited continents.
growth <- merge(growth, continents[, c("Code", "Continent")],
                by.x = "code", by.y = "Code")
growth$continent <- growth$Continent
continent_order <- c("Africa", "Asia", "Europe", "North America",
                      "Oceania", "South America")
growth <- subset(growth, continent %in% continent_order)

# Calculate one average growth value per country, requiring 9 of 11 years.
country_averages <- do.call(rbind, lapply(split(growth, growth$code), function(d) {
  data.frame(
    country = d$country[1],
    code = d$code[1],
    continent = d$continent[1],
    years_available = nrow(d),
    average_growth = mean(d$growth_rate)
  )
}))
country_averages <- subset(country_averages, years_available >= 9)

# Show the number of countries represented in each box plot.
country_counts <- table(factor(country_averages$continent,
                               levels = continent_order))
continent_labels <- paste0(continent_order, "\n(n=", country_counts, ")")
names(continent_labels) <- continent_order
country_averages$continent <- factor(country_averages$continent,
                                     levels = continent_order)

p <- ggplot(country_averages, aes(continent, average_growth,
                                  fill = continent)) +
  geom_hline(yintercept = 0, color = "grey55", linewidth = 0.4) +
  geom_boxplot(width = 0.68, outlier.size = 1.5, show.legend = FALSE) +
  scale_x_discrete(labels = continent_labels) +
  scale_fill_manual(values = c(
    "Africa" = "#176B87", "Asia" = "#E07A28", "Europe" = "#568B3F",
    "North America" = "#8B6BB1", "Oceania" = "#D1A52C",
    "South America" = "#C75B5B"
  )) +
  labs(
    title = "Country-average GDP per capita growth by continent",
    subtitle = "Annual growth rates averaged over 2010–2020; countries need at least 9 years of data",
    x = NULL,
    y = "Average annual GDP per capita growth (%)",
    caption = "Each box represents one observation per country. Growth is calculated from GDP per capita in constant 2017 PPP dollars."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(size = 10),
    plot.caption = element_text(hjust = 0)
  )

ggsave(file.path(graph_dir, "continent-gdp-per-capita-growth-boxplots-2010-2020.png"),
       p, width = 11, height = 6.5, dpi = 300)

print(country_counts)
