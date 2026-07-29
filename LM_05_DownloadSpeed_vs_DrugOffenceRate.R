library(DBI)
library(RSQLite)
library(dplyr)
library(stringr)
library(ggplot2)
library(scales)
library(ggrepel)

db_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/norfolk_suffolk.db"
lookup_script = "C:/Users/Tsewang/Desktop/Data_Sc_T/Analysis/00_Postcode_Town_Lookup.R"
chart_path = "C:/Users/Tsewang/Desktop/Data_Sc_T/Charts/LM_05_DownloadSpeed_vs_DrugOffenceRate.png"

county_palette = c("Norfolk" = "#0B6E4F", "Suffolk" = "#8E44AD")

source(lookup_script)

con = dbConnect(SQLite(), db_path)
cat("\n============================\n")
cat("STEP 1: DRUG OFFENCE RATE BY DISTRICT\n")
cat("============================\n")

drug_crime = dbGetQuery(con, "
  SELECT c.lsoa_code, l.lsoa_name, cn.county_name
  FROM fact_crime c
  JOIN dim_lsoa l ON c.lsoa_code = l.lsoa_code
  JOIN dim_county cn ON l.county_id = cn.county_id
  WHERE c.crime_type = 'Drugs'
    AND c.in_boundary = 1
")

population_by_lsoa = dbGetQuery(con, "SELECT lsoa_code, population FROM fact_population")

drug_by_district = drug_crime %>%
  mutate(district_name = str_trim(str_remove(lsoa_name, "\\s+[A-Za-z0-9]+$"))) %>%
  count(district_name, county_name, lsoa_code, name = "drug_count") %>%
  left_join(population_by_lsoa, by = "lsoa_code") %>%
  filter(!is.na(population), population > 0) %>%
  group_by(district_name, county_name) %>%
  summarise(
    total_drug_offences = sum(drug_count),
    total_population = sum(population),
    .groups = "drop"
  ) %>%
  mutate(drug_rate_per_100k = (total_drug_offences / total_population) * 100000)

cat("\nDrug offence rate calculated for", nrow(drug_by_district), "districts\n")
print(drug_by_district %>% select(district_name, county_name, drug_rate_per_100k))

cat("\n============================\n")
cat("STEP 2: AVERAGE DOWNLOAD SPEED BY DISTRICT, VIA TOWN-TO-DISTRICT BRIDGE\n")
cat("============================\n")
cat("\nEach postcode is mapped to a town, and each town is mapped to its\n")
cat("administrative district using a verified town-to-district lookup. This\n")
cat("gives a genuine district-level download speed average rather than\n")
cat("reusing a single county-wide figure across every district.\n")

broadband_raw = dbGetQuery(con, "
  SELECT bb.postcode, bb.avg_speed, cn.county_name
  FROM fact_broadband bb
  JOIN dim_county cn ON bb.county_id = cn.county_id
")

dbDisconnect(con)

extract_district_code = function(postcode) {
  str_extract(str_to_upper(postcode), "^[A-Z]{1,2}[0-9]{1,2}")
}

broadband = broadband_raw %>%
  mutate(district = extract_district_code(postcode)) %>%
  left_join(postcode_town_lookup %>% select(district, town), by = "district") %>%
  left_join(town_district_lookup, by = "town")

cat("\nBroadband rows matched to a district via town bridge : ",
    sum(!is.na(broadband$district_name)), "of", nrow(broadband), "\n")

district_broadband = broadband %>%
  filter(!is.na(district_name)) %>%
  group_by(district_name, county_name) %>%
  summarise(
    avg_download_speed = mean(avg_speed, na.rm = TRUE),
    n_postcodes = n(),
    .groups = "drop"
  )

cat("\n")
print(district_broadband)

model_data = drug_by_district %>%
  inner_join(district_broadband, by = c("district_name", "county_name"))

cat("\n============================\n")
cat("DOWNLOAD SPEED vs DRUG OFFENCE RATE - DISTRICT LEVEL MODEL DATA\n")
cat("============================\n")
print(model_data %>% select(district_name, county_name, avg_download_speed, drug_rate_per_100k, n_postcodes))

cat("\nDistricts used in model : ", nrow(model_data))

lm_model = lm(avg_download_speed ~ drug_rate_per_100k, data = model_data)

cat("\n============================\n")
cat("LINEAR MODEL SUMMARY\n")
cat("============================\n")
print(summary(lm_model))

r_squared = summary(lm_model)$r.squared
p_value = summary(lm_model)$coefficients[2, 4]
slope = coef(lm_model)[2]
intercept = coef(lm_model)[1]

cat("\nR-squared : ", round(r_squared, 4))
cat("\nP-value (slope) : ", format.pval(p_value, digits = 4))
cat("\nSlope : ", round(slope, 6), "\n")

equation_label = sprintf(
  "y = %.1f + %.5fx\nR-sq = %.3f, p = %s",
  intercept, slope, r_squared, format.pval(p_value, digits = 3)
)

scatter_plot = ggplot(model_data, aes(x = drug_rate_per_100k, y = avg_download_speed)) +
  geom_smooth(method = "lm", se = TRUE, color = "grey30", fill = "grey80", linewidth = 0.8, linetype = "dashed") +
  geom_point(aes(color = county_name, size = n_postcodes), alpha = 0.85) +
  geom_text_repel(aes(label = district_name), size = 2.8, max.overlaps = 15) +
  annotate(
    "label", x = -Inf, y = Inf, label = equation_label,
    hjust = -0.05, vjust = 1.2, size = 3.3, fill = "grey98", label.size = 0.3
  ) +
  scale_color_manual(values = county_palette) +
  scale_size_continuous(range = c(2, 6), name = "Postcodes\nin district") +
  labs(
    title = "Average Download Speed vs Drug Offence Rate",
    subtitle = sprintf("District-level (n = %d districts, via town-to-district bridge)", nrow(model_data)),
    x = "Drug Offence Rate per 100,000 People",
    y = "Average Download Speed (Mbit/s)",
    color = "County"
  ) +
  theme_light(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "grey35"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

print(scatter_plot)

dir.create("C:/Users/Tsewang/Desktop/Data_Sc_T/Charts", showWarnings = FALSE, recursive = TRUE)

ggsave(
  chart_path,
  plot = scatter_plot,
  width = 8.5,
  height = 6.5,
  dpi = 300
)

cat("\nChart saved to :", chart_path, "\n")
