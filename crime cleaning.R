library(readr)
library(dplyr)
library(stringr)
library(purrr)

crime_folder = "D:/Data_Science/Dataset/Crime"
output_folder = "C:/Users/Tsewang/Desktop/Data_Sc_T"
dir.create(output_folder, showWarnings = FALSE, recursive = TRUE)

all_crime_files = list.files(crime_folder, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)

county_from_path = function(path) {
  lower_path = str_to_lower(path)
  case_when(
    str_detect(lower_path, "norfolk") ~ "Norfolk",
    str_detect(lower_path, "suffolk") ~ "Suffolk",
    TRUE ~ NA_character_
  )
}

read_one_crime_file = function(path) {
  df = read_csv(path, show_col_types = FALSE)
  df$source_county = county_from_path(path)
  df
}

crime_raw = map_dfr(all_crime_files, read_one_crime_file)
crime_raw = filter(crime_raw, !is.na(source_county))

resolved_outcomes = c(
  "Offender given a caution",
  "Offender sent to prison",
  "Offender given community sentence",
  "Offender fined",
  "Offender given suspended prison sentence",
  "Offender ordered to pay compensation",
  "Offender given conditional discharge",
  "Offender deprived of property",
  "Offender given a drugs possession warning",
  "Court result unavailable"
)

district_from_lsoa = function(lsoa_name) {
  str_trim(str_remove(lsoa_name, "\\s+[0-9A-Za-z]+$"))
}

crime_stage1 = crime_raw %>%
  transmute(
    crime_month_raw = Month,
    reported_by = str_squish(`Reported by`),
    police_force = str_squish(`Falls within`),
    lsoa_code = str_to_upper(str_trim(`LSOA code`)),
    lsoa_name = str_squish(`LSOA name`),
    district = district_from_lsoa(lsoa_name),    crime_type = str_squish(`Crime type`),
    outcome_raw = `Last outcome category`,    county = source_county
  )

crime_stage2 = crime_stage1 %>%
  mutate(
    crime_date = as.Date(paste0(crime_month_raw, "-01"), format = "%Y-%m-%d"),
    year = as.integer(format(crime_date, "%Y")),
    crime_type = str_to_title(crime_type),
    outcome_status = case_when(
      is.na(outcome_raw) ~ "Under Investigation",
      outcome_raw %in% resolved_outcomes ~ "Resolved",
      TRUE ~ "Unresolved"
    )
  )

crime_clean = crime_stage2 %>%
  filter(
    !is.na(crime_date),
    lsoa_code != "",
    lsoa_name != "",
    crime_type != ""
  ) %>%
  select(
    crime_date, year, county, district, lsoa_code, lsoa_name,
    crime_type, outcome_status, police_force
  ) %>%
  distinct()

norfolk_clean = filter(crime_clean, county == "Norfolk")
suffolk_clean = filter(crime_clean, county == "Suffolk")

cat("\nNorfolk rows:", nrow(norfolk_clean), "\n")
cat("Suffolk rows:", nrow(suffolk_clean), "\n")

cat("\nOutcome status breakdown\n")
print(table(crime_clean$county, crime_clean$outcome_status))

write_csv(norfolk_clean, file.path(output_folder, "Norfolk_Clean.csv"))
write_csv(suffolk_clean, file.path(output_folder, "Suffolk_Clean.csv"))
write_csv(crime_clean, file.path(output_folder, "Crime_Clean_Combined.csv"))
