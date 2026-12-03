# Growth in four countries that graduated from LDC status, 2010-2020.
library(ggplot2)

root <- if (dir.exists("datasets")) "." else ".."
data_dir <- file.path(root, "datasets")
graph_dir <- file.path(root, "graphs")
dir.create(graph_dir, showWarnings = FALSE)

codes <- c("MDV", "WSM", "GNQ", "VUT")
ldc <- read.csv(file.path(data_dir, "ldc-growth-analysis-2010-2020.csv"))
countries <- subset(ldc, code %in% codes & year %in% 2010:2020)

# Calculate annual per-capita growth from the supplied GDP-per-capita levels.
value <- "GDP per capita, PPP (constant 2017 international $)"
levels <- read.csv(file.path(data_dir, "gdp-per-capita-worldbank.csv"),
                   check.names = FALSE)
levels <- subset(levels, Code %in% codes & Year %in% 2009:2020)
levels <- levels[order(levels$Code, levels$Year), ]
pc_growth <- do.call(rbind, lapply(split(levels, levels$Code), function(d) {
  growth <- diff(d[[value]]) / head(d[[value]], -1) * 100
  growth[diff(d$Year) != 1] <- NA_real_
  data.frame(year = tail(d$Year, -1), code = tail(d$Code, -1),
             per_capita_growth = growth)
}))
countries <- merge(countries, pc_growth, by = c("year", "code"), all.x = TRUE)

plot_data <- rbind(
  data.frame(year = countries$year, country = countries$country,
             measure = "Total GDP", growth = countries$total_gdp_growth_percent),
  data.frame(year = countries$year, country = countries$country,
             measure = "GDP per capita", growth = countries$per_capita_growth)
)
plot_data$country <- factor(plot_data$country,
  levels = c("Maldives", "Samoa", "Equatorial Guinea", "Vanuatu"))

p <- ggplot(plot_data, aes(year, growth, color = measure, group = measure)) +
  geom_hline(yintercept = 7, color = "firebrick", linetype = "dashed") +
  geom_line(linewidth = 0.9, na.rm = TRUE) +
  geom_point(size = 1.8, na.rm = TRUE) +
  facet_wrap(~country, ncol = 2) +
  scale_color_manual(values = c("Total GDP" = "#176B87",
                                "GDP per capita" = "#E07A28")) +
  scale_x_continuous(breaks = 2010:2020) +
  labs(title = "Growth in four countries that graduated from LDC status",
       subtitle = "Annual growth, 2010-2020", x = "Year", y = "Growth (%)",
       color = NULL,
       caption = "Dashed line: 7% target for total GDP growth.") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(graph_dir, "graduated-ldcs-growth-2010-2020.png"),
       p, width = 11, height = 8, dpi = 300)
