# Plot the share of LDCs reaching the 7% annual GDP-growth target.
library(ggplot2)

root <- if (dir.exists("datasets")) "." else ".."
data_file <- file.path(root, "datasets", "ldc-growth-analysis-2010-2020.csv")
graph_dir <- file.path(root, "graphs")
dir.create(graph_dir, showWarnings = FALSE)

ldc <- read.csv(data_file)
ldc <- subset(ldc, is_ldc == "Yes" & year %in% 2010:2020)

results <- do.call(rbind, lapply(2010:2020, function(y) {
  growth <- ldc$total_gdp_growth_percent[ldc$year == y]
  growth <- growth[!is.na(growth)]
  data.frame(
    year = y,
    proportion = if (length(growth)) mean(growth >= 7) else NA_real_,
    countries_with_data = length(growth)
  )
}))

p <- ggplot(results, aes(year, proportion)) +
  geom_line(color = "#176B87", linewidth = 1) +
  geom_point(color = "#176B87", size = 2.5) +
  scale_x_continuous(breaks = 2010:2020) +
  scale_y_continuous(limits = c(0, 1), labels = function(x) paste0(x * 100, "%")) +
  labs(title = "LDCs meeting the 7% GDP-growth target",
       subtitle = "Share of LDCs with annual GDP growth of at least 7%, 2010-2020",
       x = "Year", y = "Proportion of LDCs", 
       caption = "Each year's proportion uses LDCs with available GDP-growth data; coverage varies by year.") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(graph_dir, "ldc-share-meeting-7pct-2010-2020.png"),
       p, width = 10, height = 6, dpi = 300)
