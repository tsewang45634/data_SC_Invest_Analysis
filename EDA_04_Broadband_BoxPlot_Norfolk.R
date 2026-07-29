library(DBI)
library(RSQLite)
library(dplyr)
library(stringr)
library(ggplot2)
library(forcats)

db_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/norfolk_suffolk.db"
lookup_script = "C:/Users/Tsewang/Desktop/Data_Sc_T/Analysis/00_Postcode_Town_Lookup.R"
chart_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/Charts/04_Broadband_BoxPlot_Norfolk.png"

source(lookup_script)

con = dbConnect(SQLite(), db_path)

broadband = dbGetQuery(con, "  SELECT bb.postcode, bb.avg_speed, c.county_name
  FROM fact_broadband bb
  JOIN dim_county c ON bb.county_id = c.county_id
  WHERE c.county_name = 'Norfolk'
")

dbDisconnect(con)

cat("\nNorfolk broadband rows : ", nrow(broadband))

broadband = broadband %>%
  mutate(district = str_extract(str_to_upper(postcode), "^[A-Z]{1,2}[0-9]{1,2}")) %>%
  left_join(postcode_town_lookup %>% select(district, town), by = "district") %>%
  filter(!is.na(town))

cat("\nRows matched to a Norfolk town : ", nrow(broadband))

town_counts = broadband %>%
  count(town, sort = TRUE) %>%
  filter(n >= 15)

cat("\nNorfolk towns retained (min 15 postcodes each) : ", nrow(town_counts))

plot_data = broadband %>%
  filter(town %in% town_counts$town) %>%
  mutate(town = fct_reorder(town, avg_speed, .fun = median, .desc = TRUE))

n_towns = n_distinct(plot_data$town)

box_plot = ggplot(plot_data, aes(x = town, y = avg_speed, fill = town)) +
  geom_boxplot(outlier.alpha = 0.35, width = 0.65, linewidth = 0.4, show.legend = FALSE) +
  scale_fill_viridis_d(option = "viridis", direction = -1) +
  labs(
    title = "Download Speed by Town, Norfolk",
    subtitle = paste0("Postcodes mapped to their post-town (", n_towns, " towns, min 15 postcodes each)"),
    x = NULL,
    y = "Average Download Speed (Mbit/s)"
  ) +
  theme_light(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey35", size = 9.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

print(box_plot)

dir.create("C:/Users/Tsewang/Desktop/Data_Sc_T/Charts", showWarnings = FALSE, recursive = TRUE)

ggsave(
  chart_path,
  plot = box_plot,
  width = 11,
  height = 7,
  dpi = 300
)

cat("\nChart saved to :", chart_path, "\n")
