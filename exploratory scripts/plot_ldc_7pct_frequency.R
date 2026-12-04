library(ggplot2)

# structural set up, ignore this
root <- if (dir.exists("datasets")) "." else ".."
data_dir <- file.path(root, "datasets")
graph_dir <- file.path(root, "graphs")
dir.create(graph_dir, showWarnings = FALSE)

# reading the additional csv file
panel <- read.csv(file.path(data_dir, "ldc-growth-analysis-2010-2020.csv"))
period <- 2010:2020

# Keep countries classified as LDCs in every year of the period.
ldc_codes <- unique(panel$code[panel$is_ldc == "Yes" & panel$year %in% period])
always_ldc <- ldc_codes[vapply(ldc_codes, function(code) {
  years <- panel$year[panel$code == code & panel$is_ldc == "Yes"]
  all(period %in% years)
}, logical(1))]

# Count each country's available years and years at or above 7% growth.
country_counts <- do.call(rbind, lapply(always_ldc, function(code) {
  country <- panel[panel$code == code & panel$year %in% period, ]
  available <- !is.na(country$total_gdp_growth_percent)
  data.frame(
    country = country$country[1],
    years_available = sum(available),
    years_meeting_target = sum(country$total_gdp_growth_percent[available] >= 7)
  )
}))

# Keep countries with growth data for at least 10 of the 11 years.
country_counts <- subset(country_counts, years_available >= 10)
cat("Countries included:", nrow(country_counts), "\n")
print(country_counts[order(-country_counts$years_meeting_target, country_counts$country), ])

# Plot how many qualifying countries met the target in each number of years.
p <- ggplot(country_counts, aes(x = years_meeting_target)) +
  geom_histogram(binwidth = 1, boundary = -0.5, fill = "#176B87",
                 color = "white") +
  scale_x_continuous(breaks = 0:11, limits = c(-0.5, 11.5)) +
  labs(
    title = "How often LDCs met the 7% GDP growth target",
    subtitle = "Countries classified as LDCs throughout 2010–2020; at least 10 years of data",
    x = "Number of years with GDP growth at or above 7% (out of 11)",
    y = "Number of countries"
  ) +
  theme_minimal(base_size = 12)

# save the file
ggsave(file.path(graph_dir, "ldc-7pct-target-frequency-2010-2020.png"),
       p, width = 10, height = 6, dpi = 300)
