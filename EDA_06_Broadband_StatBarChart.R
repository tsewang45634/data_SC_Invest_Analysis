library(DBI)
library(RSQLite)
library(dplyr)
library(tidyr)
library(ggplot2)

db_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/norfolk_suffolk.db"
chart_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/Charts/06_Broadband_StatBarChart.png"

county_palette = c("Norfolk" = "#0B6E4F", "Suffolk" = "#8E44AD")

con = dbConnect(SQLite(), db_path)
broadband = dbGetQuery(con, "
  SELECT bb.avg_speed, bb.max_speed, c.county_name
  FROM fact_broadband bb
  JOIN dim_county c ON bb.county_id = c.county_id
")

dbDisconnect(con)

speed_stats = broadband %>%
  group_by(county_name) %>%
  summarise(
    `Average Speed` = mean(avg_speed, na.rm = TRUE),
    `Maximum Speed` = mean(max_speed, na.rm = TRUE),
    .groups = "drop"
  )

cat("\n============================\n")
cat("BROADBAND SPEED SUMMARY BY COUNTY\n")
cat("============================\n")
print(speed_stats)

dumbbell_chart = ggplot(speed_stats, aes(y = county_name)) +
  geom_segment(
    aes(x = `Average Speed`, xend = `Maximum Speed`, yend = county_name, color = county_name),
    linewidth = 2.2, alpha = 0.5
  ) +
  geom_point(aes(x = `Average Speed`, color = county_name), size = 6) +
  geom_point(aes(x = `Maximum Speed`, color = county_name), size = 6, shape = 17) +
  geom_text(
    aes(x = `Average Speed`, label = paste0(round(`Average Speed`, 1), " Mbit/s")),
    vjust = 2.1, size = 3.4, fontface = "bold"
  ) +
  geom_text(
    aes(x = `Maximum Speed`, label = paste0(round(`Maximum Speed`, 1), " Mbit/s")),
    vjust = -1.4, size = 3.4, fontface = "bold"
  ) +
  scale_color_manual(values = county_palette) +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  labs(
    title = "Average vs Maximum Download Speed by County",
    subtitle = "Circle = mean of average speed, triangle = mean of maximum speed",
    x = "Download Speed (Mbit/s)",
    y = NULL
  ) +
  theme_light(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey35"),
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(face = "bold", size = 13)
  )

print(dumbbell_chart)

dir.create("C:/Users/Tsewang/Desktop/Data_Sc_T/Charts", showWarnings = FALSE, recursive = TRUE)

ggsave(
  chart_path,
  plot = dumbbell_chart,
  width = 8,
  height = 4.5,
  dpi = 300
)

cat("\nChart saved to :", chart_path, "\n")
