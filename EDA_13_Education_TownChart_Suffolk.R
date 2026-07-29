library(DBI)
library(RSQLite)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggrepel)

db_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/norfolk_suffolk.db"
chart_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/Charts/13_Education_TownChart_Suffolk.png"

con = dbConnect(SQLite(), db_path)

education_suffolk = dbGetQuery(con, "
  SELECT e.academic_year, e.att8_score, e.total_pupils, s.town
  FROM fact_education e
  JOIN dim_school s ON e.estab = s.estab
  JOIN dim_county c ON s.county_id = c.county_id
  WHERE c.county_name = 'Suffolk'    AND e.att8_score IS NOT NULL
")

dbDisconnect(con)

cat("\nAcademic years available for Suffolk : ")
print(sort(unique(education_suffolk$academic_year)))

cat("\nSuffolk rows with valid Attainment 8 score : ", nrow(education_suffolk))

education_suffolk = education_suffolk %>%
  filter(!is.na(town), town != "")

top_towns = education_suffolk %>%
  group_by(town) %>%
  summarise(total_pupils = sum(total_pupils, na.rm = TRUE), .groups = "drop") %>%
  slice_max(total_pupils, n = 8, with_ties = FALSE) %>%
  pull(town)

cat("\nTowns retained (top 8 by total pupils) :\n")
print(top_towns)

town_year_avg = education_suffolk %>%
  filter(town %in% top_towns) %>%
  group_by(town, academic_year) %>%
  summarise(avg_att8 = mean(att8_score, na.rm = TRUE), .groups = "drop") %>%
  complete(town, academic_year) %>%
  arrange(town, academic_year)

cat("\n============================\n")
cat("SUFFOLK AVERAGE ATTAINMENT 8 SCORE BY TOWN AND YEAR (TOP 8 TOWNS)\n")
cat("============================\n")
print(town_year_avg, n = 40)

end_labels = town_year_avg %>%
  filter(academic_year == max(academic_year), !is.na(avg_att8))

line_chart = ggplot(town_year_avg, aes(x = academic_year, y = avg_att8, color = town, group = town)) +
  geom_line(linewidth = 1, na.rm = TRUE) +
  geom_point(size = 2.2, na.rm = TRUE) +
  geom_text_repel(
    data = end_labels,
    aes(label = town),
    size = 3, nudge_x = 0.3, direction = "y", segment.size = 0.3,
    show.legend = FALSE
  ) +
  scale_color_viridis_d(option = "plasma") +
  labs(
    title = "Suffolk Attainment 8 Score by Town, 2021-2025",
    subtitle = "Top 8 towns by total pupil count",
    x = NULL,
    y = "Average Attainment 8 Score"
  ) +
  theme_light(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey35"),
    legend.position = "none",
    panel.grid.minor = element_blank()
  )

print(line_chart)

dir.create("C:/Users/Tsewang/Desktop/Data_Sc_T/Charts", showWarnings = FALSE, recursive = TRUE)

ggsave(
  chart_path,
  plot = line_chart,
  width = 10,
  height = 6.5,
  dpi = 300
)

cat("\nChart saved to :", chart_path, "\n")
