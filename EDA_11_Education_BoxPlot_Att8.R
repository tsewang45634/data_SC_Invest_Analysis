library(DBI)
library(RSQLite)
library(dplyr)
library(ggplot2)

db_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/norfolk_suffolk.db"
chart_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/Charts/11_Education_BoxPlot_Att8.png"

county_palette = c("NORFOLK" = "#0B6E4F", "SUFFOLK" = "#8E44AD")

con = dbConnect(SQLite(), db_path)
education = dbGetQuery(con, "
  SELECT e.estab, e.academic_year, e.att8_score, s.school_name, s.town, c.county_name
  FROM fact_education e
  JOIN dim_school s ON e.estab = s.estab
  JOIN dim_county c ON s.county_id = c.county_id
  WHERE e.att8_score IS NOT NULL
")

dbDisconnect(con)

cat("\nAcademic years available : ")
print(sort(unique(education$academic_year)))

chosen_years = c("2022-2023", "2023-2024", "2024-2025")

education = education %>%
  filter(academic_year %in% chosen_years) %>%
  mutate(county_name = toupper(county_name))

cat("\nRows with valid Attainment 8 score, chosen years : ", nrow(education))

att8_stats = education %>%
  group_by(county_name) %>%
  summarise(
    mean_att8 = mean(att8_score, na.rm = TRUE),
    median_att8 = median(att8_score, na.rm = TRUE),
    sd_att8 = sd(att8_score, na.rm = TRUE),
    n_records = n(),
    .groups = "drop"
  )

cat("\n============================\n")
cat("ATTAINMENT 8 SCORE DISTRIBUTION,", paste(chosen_years, collapse = " / "), "\n")
cat("============================\n")
print(att8_stats)

box_plot = ggplot(education, aes(x = county_name, y = att8_score)) +
  geom_violin(aes(fill = county_name), alpha = 0.3, color = NA) +
  geom_boxplot(aes(color = county_name), width = 0.2, fill = "white", outlier.alpha = 0.4, linewidth = 0.8) +
  scale_fill_manual(values = county_palette) +
  scale_color_manual(values = county_palette) +
  labs(
    title = "Attainment 8 Score Comparison, Norfolk vs Suffolk",
    subtitle = paste0("Academic years ", chosen_years[1], " to ", chosen_years[length(chosen_years)]),
    x = NULL,
    y = "Attainment 8 Score"
  ) +
  theme_light(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey35"),
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

print(box_plot)

dir.create("C:/Users/Tsewang/Desktop/Data_Sc_T/Charts", showWarnings = FALSE, recursive = TRUE)

ggsave(
  chart_path,
  plot = box_plot,
  width = 7.5,
  height = 6,
  dpi = 300
)

cat("\nChart saved to :", chart_path, "\n")
