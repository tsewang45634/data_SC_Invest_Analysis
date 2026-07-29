library(DBI)
library(RSQLite)
library(dplyr)
library(ggplot2)
library(scales)

db_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/norfolk_suffolk.db"
chart_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/Charts/02_HousePrice_BarChart.png"

county_palette = c("Norfolk" = "#0B6E4F", "Suffolk" = "#8E44AD")
con = dbConnect(SQLite(), db_path)

house_price = dbGetQuery(con, "
  SELECT hp.price, hp.year, c.county_name
  FROM fact_house_price hp
  JOIN dim_district d ON hp.district_id = d.district_id
  JOIN dim_county c ON d.county_id = c.county_id
")

dbDisconnect(con)

cat("\nYears available in house price data : ")
print(sort(unique(house_price$year)))

house_price_full_years = house_price %>%
  filter(year <= 2025)

avg_price = house_price_full_years %>%
  group_by(county_name) %>%
  summarise(
    avg_price = mean(price, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>%
  arrange(avg_price)

cat("\n============================\n")
cat("AVERAGE HOUSE PRICE BY COUNTY (2021-2025)\n")
cat("============================\n")
print(avg_price)

avg_price = avg_price %>%
  mutate(county_name = factor(county_name, levels = county_name))

bar_chart = ggplot(avg_price, aes(x = avg_price, y = county_name, color = county_name)) +
  geom_segment(aes(x = 0, xend = avg_price, yend = county_name), linewidth = 2.5) +
  geom_point(size = 9) +
  geom_text(
    aes(label = label_currency(prefix = "£", big.mark = ",")(round(avg_price))),
    color = "white",
    size = 3.4,
    fontface = "bold"
  ) +
  scale_x_continuous(
    labels = label_currency(prefix = "£", scale = 1e-3, suffix = "k"),
    expand = expansion(mult = c(0, 0.12))
  ) +
  scale_color_manual(values = county_palette) +
  labs(
    title = "Average House Price by County",
    subtitle = "Combined average across 2021-2025 (full calendar years)",
    x = "Average Price",
    y = NULL
  ) +
  theme_light(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey35"),
    legend.position = "none",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 13, face = "bold")
  )

print(bar_chart)

dir.create("C:/Users/Tsewang/Desktop/Data_Sc_T/Charts", showWarnings = FALSE, recursive = TRUE)

ggsave(
  chart_path,
  plot = bar_chart,
  width = 8,
  height = 4.5,
  dpi = 300
)

cat("\nChart saved to :", chart_path, "\n")
