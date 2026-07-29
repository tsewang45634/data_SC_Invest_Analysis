library(DBI)
library(RSQLite)
library(dplyr)
library(ggplot2)
library(scales)

db_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/norfolk_suffolk.db"
chart_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/Charts/01_HousePrice_BoxPlot.png"

county_palette = c("Norfolk" = "#0B6E4F", "Suffolk" = "#8E44AD")

con = dbConnect(SQLite(), db_path)

chosen_year = 2023
house_price = dbGetQuery(con, "
  SELECT hp.price, hp.year, d.county_id, c.county_name
  FROM fact_house_price hp
  JOIN dim_district d ON hp.district_id = d.district_id
  JOIN dim_county c ON d.county_id = c.county_id
")

dbDisconnect(con)

cat("\nYears available in house price data : ")
print(sort(unique(house_price$year)))

house_price_year = house_price %>%
  filter(year == chosen_year)

cat("\nRows used for chosen year", chosen_year, ": ", nrow(house_price_year))

plot_data = house_price_year %>%
  group_by(county_name) %>%
  filter(price > 0, price < quantile(price, 0.98, na.rm = TRUE)) %>%
  ungroup()

price_stats = plot_data %>%
  group_by(county_name) %>%
  summarise(
    mean_price = mean(price, na.rm = TRUE),
    median_price = median(price, na.rm = TRUE),
    sd_price = sd(price, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

cat("\n============================\n")
cat("HOUSE PRICE DISTRIBUTION -", chosen_year, "\n")
cat("============================\n")
print(price_stats)

label_data = price_stats %>%
  mutate(
    y_pos = max(plot_data$price) * 0.97,
    stat_label = sprintf(
      "Mean £%s\nMedian £%s\nSD £%s\nn = %d",
      comma(round(mean_price)),
      comma(round(median_price)),
      comma(round(sd_price)),
      n
    )
  )

box_plot = ggplot(plot_data, aes(x = county_name, y = price)) +
  geom_violin(aes(fill = county_name), alpha = 0.35, color = NA, trim = TRUE) +
  geom_boxplot(aes(color = county_name), width = 0.18, outlier.shape = 1,
               outlier.alpha = 0.4, fill = "white", linewidth = 0.8) +
  geom_label(
    data = label_data,
    aes(x = county_name, y = y_pos, label = stat_label),
    size = 3.1, fill = "grey98", label.size = 0.3, lineheight = 0.95
  ) +
  scale_y_continuous(labels = label_currency(prefix = "£", scale = 1e-3, suffix = "k")) +
  scale_fill_manual(values = county_palette) +
  scale_color_manual(values = county_palette) +
  labs(
    title = paste("House Price Distribution,", chosen_year),
    subtitle = "Violin shows full spread, boxplot shows quartiles (top 2% trimmed)",
    x = NULL,
    y = "Sale Price"
  ) +
  theme_light(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0),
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
  width = 8,
  height = 6.5,
  dpi = 300
)

cat("\nChart saved to :", chart_path, "\n")
