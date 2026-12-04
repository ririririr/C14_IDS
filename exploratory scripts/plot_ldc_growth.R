
library(ggplot2)


# ignore these lines, they are for setting up the file structure
root <- if (dir.exists("datasets")) "." else ".."
data_dir <- file.path(root, "datasets")
graph_dir <- file.path(root, "graphs")
dir.create(graph_dir, showWarnings = FALSE)



# reading 1) The additional 4th csv 2) the csv containing which continent each country belongs to
panel <- read.csv(file.path(data_dir, "ldc-growth-analysis-2010-2020.csv"))
continents <- read.csv(file.path(
  data_dir, "continents-according-to-our-world-in-data.csv"
))


# Using data from the 4th csv, we filter out the non-LDCs by leaving only those with "Yes" in their is_ldc column
ldc <- subset(panel, is_ldc == "Yes" & year %in% 2010:2020)

# print "ldc" to see that all non-LDCs are filtered out
#ldc

# we used the country code column to "match" each country in "ldc" with the continent it belongs to. 
#This is more accurate than matching using the country name, since names can formated slightly differently causing mismatches.
#This step gives the ldc variable a new column, the continent it belongs to
ldc <- merge(ldc, continents[, c("Code", "Continent")],
             by.x = "code", by.y = "Code", all.x = TRUE)

# print "ldc" to see that we check the outcome of the merge between the continent and the ldc dataframes
#ldc

# creates the three groups: for Africa, Asian, and All LDCs. This prepares us for graphing the 3 seperate line graphs
groups <- list(
  "Africa LDCs" = subset(ldc, Continent == "Africa"),
  "Asia LDCs" = subset(ldc, Continent == "Asia"),
  "All LDCs" = ldc
)

# defines a function that will be used in the next section to calculate the WEIGHED average growth rate for 
# each group that has been created above: African LDCs, Asian LDCs, and All LDCs
weighted_growth <- function(group, target_year) {
  current <- group[group$year == target_year,
                   c("code", "total_gdp_growth_percent")]
  previous <- panel[panel$year == target_year - 1,
                    c("code", "gdp_constant_2015_usd")]
  names(previous)[2] <- "previous_gdp"
  current <- merge(current, previous, by = "code")
  usable <- !is.na(current$total_gdp_growth_percent) &
    !is.na(current$previous_gdp) & current$previous_gdp > 0
  if (!any(usable)) return(NA_real_)
  weighted.mean(current$total_gdp_growth_percent[usable], current$previous_gdp[usable])
}

# calculates the weighed average using the weighed_growth function designed above for every year between 2010 and 2020
plot_data <- do.call(rbind, lapply(names(groups), function(label) {
  d <- groups[[label]]
  do.call(rbind, lapply(2010:2020, function(y) {
    data.frame(year = y, average_growth = weighted_growth(d, y), group = label)
  }))
}))

# creates the line plot based on the plot_data generated above.
p <- ggplot(plot_data, aes(year, average_growth, color = group, group = group)) +
  geom_hline(yintercept = 7, color = "firebrick", linetype = "dashed") +
  annotate("text", x = 2020, y = 7, label = "7% UN target",
           color = "firebrick", hjust = 1.05, vjust = -0.6) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.3) +
  scale_color_manual(values = c("Africa LDCs" = "#176B87",
                                "Asia LDCs" = "#E07A28",
                                "All LDCs" = "#568B3F")) +
  scale_x_continuous(breaks = 2010:2020) +
  labs(title = "GDP-weighted total GDP growth in LDCs",
       subtitle = "Weighted by previous-year GDP, 2010-2020",
       x = "Year", y = "Average GDP growth (%)", color = NULL,
       caption = "GDP weights are previous-year GDP in constant 2015 US dollars. The 7% target applies to total GDP growth.") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", axis.text.x = element_text(angle = 45, hjust = 1))

# saves the graph as an image in the graphs folder of the repo
ggsave(file.path(graph_dir, "ldc-average-growth-rates-2010-2020.png"),
       p, width = 10, height = 6, dpi = 300)
