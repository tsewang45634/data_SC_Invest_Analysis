library(DBI)
library(RSQLite)
library(dplyr)
library(ggplot2)
library(scales)

db_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/norfolk_suffolk.db"
chart_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/Charts/03_HousePrice_LineChart.png"

county_palette = c("Norfolk" = "#0B6E4F", "Suffolk" = "#8E44AD")

con = dbConnect(SQLite(), db_path)

house_price = dbGetQuery(con, "
  SELECT hp.price, hp.year, c.county_name
  FROM fact_house_price hp  JOIN dim_district d ON hp.district_id = d.district_id
  JOIN dim_county c ON d.county_id = c.county_id
")

dbDisconnect(con)

cat("\nYears available in house price data : ")
print(sort(unique(house_price$year)))

yearly_stats = house_price %>%
  filter(year >= 2021, year <= 2025) %>%
  group_by(county_name, year) %>%
  summarise(
    avg_price = mean(price, na.rm = TRUE),
    se_price = sd(price, na.rm = TRUE) / sqrt(n()),
    n = n(),
    .groups = "drop"
  ) %>%
  mutate(
    lower = avg_price - 1.96 * se_price,
    upper = avg_price + 1.96 * se_price
  ) %>%
  arrange(county_name, year)

cat("\n============================\n")
cat("AVERAGE HOUSE PRICE BY YEAR (2021-2025)\n")
cat("============================\n")
print(yearly_stats %>% select(county_name, year, avg_price, n))

line_chart = ggplot(yearly_stats, aes(x = year, y = avg_price, color = county_name, fill = county_name)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.15, color = NA) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 3.5, shape = 21, color = "white", stroke = 1.1) +
  geom_text(
    aes(label = label_currency(prefix = "£", scale = 1e-3, suffix = "k")(round(avg_price, -2))),
    vjust = -1.3,
    size = 3.2,
    show.legend = FALSE,
    fontface = "bold"
  ) +
  scale_x_continuous(breaks = unique(yearly_stats$year)) +
  scale_y_continuous(
    labels = label_currency(prefix = "£", scale = 1e-3, suffix = "k"),
    expand = expansion(mult = c(0.05, 0.15))
  ) +
  scale_color_manual(values = county_palette) +
  scale_fill_manual(values = county_palette) +
  labs(
    title = "Average House Price Trend, 2021-2025",
    subtitle = "Shaded band shows 95% confidence interval around the yearly mean",
    x = NULL,
    y = "Average Price",
    color = "County",
    fill = "County"
  ) +
  theme_light(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey35"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

print(line_chart)

dir.create("C:/Users/Tsewang/Desktop/Data_Sc_T/Charts", showWarnings = FALSE, recursive = TRUE)

ggsave(
  chart_path,
  plot = line_chart,
  width = 8.5,
  height = 6,
  dpi = 300
)

cat("\nChart saved to :", chart_path, "\n")
