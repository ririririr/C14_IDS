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
    code = d$code[1],
    continent = d$continent[1],
    years_available = nrow(d),
    average_growth = mean(d$growth_rate)
  )
}))

# Add 2010 GDP per capita and keep the regression sample.
baseline <- subset(gdp_pc, year == 2010,
                   select = c("code", "gdp_per_capita"))
names(baseline)[2] <- "gdp_per_capita_2010"
country_averages <- merge(country_averages, baseline, by = "code")
country_averages <- subset(country_averages,
                           years_available >= 9 &
                             !is.na(gdp_per_capita_2010) &
                             gdp_per_capita_2010 > 0)

# Create continent indicators, omitting Asia as the reference category.
predictors <- data.frame(
  log_gdp_per_capita_2010 = log(country_averages$gdp_per_capita_2010),
  Africa = as.integer(country_averages$continent == "Africa"),
  Europe = as.integer(country_averages$continent == "Europe"),
  North_America = as.integer(country_averages$continent == "North America"),
  Oceania = as.integer(country_averages$continent == "Oceania"),
  South_America = as.integer(country_averages$continent == "South America")
)
correlations <- cor(predictors)
correlation_data <- as.data.frame(as.table(correlations))
names(correlation_data) <- c("variable_1", "variable_2", "correlation")

labels <- c(
  log_gdp_per_capita_2010 = "Log GDP per capita (2010)",
  Africa = "Africa", Europe = "Europe", North_America = "North America",
  Oceania = "Oceania", South_America = "South America"
)
variable_order <- names(labels)
correlation_data$variable_1 <- factor(
  correlation_data$variable_1, levels = variable_order
)
correlation_data$variable_2 <- factor(
  correlation_data$variable_2, levels = rev(variable_order)
)

p <- ggplot(correlation_data,
            aes(variable_1, variable_2, fill = correlation)) +
  geom_tile(color = "white", linewidth = 0.7) +
  geom_text(aes(label = sprintf("%.2f", correlation)), size = 4) +
  scale_fill_gradient2(
    low = "#2166AC", mid = "white", high = "#B2182B",
    midpoint = 0, limits = c(-1, 1), name = "Correlation"
  ) +
  scale_x_discrete(labels = labels) +
  scale_y_discrete(labels = labels) +
  coord_fixed() +
  labs(
    title = "Correlation among regression predictors",
    subtitle = "Continent indicators use Asia as the reference category",
    x = NULL, y = NULL,
    caption = paste("Pearson correlations; one row per country (n =",
                    nrow(country_averages), ").")
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(angle = 35, hjust = 1),
    plot.caption = element_text(hjust = 0)
  )

ggsave(file.path(graph_dir, "predictor-correlation-heatmap-asia-reference.png"),
       p, width = 8, height = 7, dpi = 300)
