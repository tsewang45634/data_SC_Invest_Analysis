library(DBI)
library(RSQLite)
library(dplyr)
library(ggplot2)

db_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/norfolk_suffolk.db"
chart_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/Charts/07_Crime_BoxPlot_Burglary_2025.png"

county_palette = c("Norfolk" = "#0B6E4F", "Suffolk" = "#8E44AD")

con = dbConnect(SQLite(), db_path)

chosen_crime = "Burglary"
chosen_year = 2025

crime_monthly = dbGetQuery(con, sprintf("
  SELECT    strftime('%%Y-%%m', c.crime_date) AS year_month,
    l.county_id,
    cn.county_name,
    COUNT(*) AS crime_count
  FROM fact_crime c
  JOIN dim_lsoa l ON c.lsoa_code = l.lsoa_code
  JOIN dim_county cn ON l.county_id = cn.county_id
  WHERE c.crime_type = '%s'
    AND c.year = %d
  GROUP BY year_month, l.county_id, cn.county_name
", chosen_crime, chosen_year))

dbDisconnect(con)

cat("\n============================\n")
cat("CRIME TYPE :", chosen_crime, "| YEAR :", chosen_year, "\n")
cat("============================\n")
cat("\nMonthly crime-count rows retrieved : ", nrow(crime_monthly))
print(crime_monthly)

raincloud = ggplot(crime_monthly, aes(x = county_name, y = crime_count, fill = county_name, color = county_name)) +
  geom_violin(alpha = 0.25, color = NA, width = 0.9, trim = FALSE) +
  geom_boxplot(width = 0.15, fill = "white", outlier.shape = NA, linewidth = 0.7) +
  geom_jitter(width = 0.05, size = 2.4, alpha = 0.6) +
  scale_fill_manual(values = county_palette) +
  scale_color_manual(values = county_palette) +
  labs(
    title = paste0(chosen_crime, " - Monthly Counts, ", chosen_year),
    subtitle = "Violin shows density, box shows quartiles, points show individual LSOA-months",
    x = NULL,
    y = "Crimes Recorded Per Month"
  ) +
  theme_light(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey35"),
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

print(raincloud)

dir.create("C:/Users/Tsewang/Desktop/Data_Sc_T/Charts", showWarnings = FALSE, recursive = TRUE)

ggsave(
  chart_path,
  plot = raincloud,
  width = 7.5,
  height = 6,
  dpi = 300
)

cat("\nChart saved to :", chart_path, "\n")
