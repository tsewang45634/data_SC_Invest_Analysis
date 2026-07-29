library(data.table)
library(stringr)

raw_path = "D:/Data_Science/Dataset/Broadband/201805_fixed_pc_performance_r03.csv"
broadband_dt = fread(raw_path, showProgress = FALSE)

setnames(
  broadband_dt,
  old = c("postcode", "Average download speed (Mbit/s)", "Maximum download speed (Mbit/s)"),
  new = c("postcode_raw", "avg_speed", "max_speed")
)

broadband_dt = broadband_dt[, .(postcode_raw, avg_speed, max_speed)]

broadband_dt[, postcode_raw := str_squish(str_to_upper(postcode_raw))]
broadband_dt[, postcode_district := str_extract(postcode_raw, "^[A-Z]{1,2}[0-9]{1,2}")]
broadband_dt[, avg_speed := suppressWarnings(as.numeric(avg_speed))]
broadband_dt[, max_speed := suppressWarnings(as.numeric(max_speed))]

county_lookup = data.table(
  area_prefix = c("NR", "IP"),
  county = c("Norfolk", "Suffolk")
)

broadband_dt[, area_prefix := str_extract(postcode_district, "^[A-Z]{1,2}")]
broadband_dt = county_lookup[broadband_dt, on = "area_prefix"]

broadband_dt = broadband_dt[!is.na(county) & !is.na(avg_speed) & !is.na(max_speed) & postcode_raw != ""]
broadband_dt = unique(broadband_dt, by = c("postcode_raw", "avg_speed", "max_speed"))

speed_bounds = broadband_dt[, .(
  q1 = quantile(avg_speed, 0.25, na.rm = TRUE),
  q3 = quantile(avg_speed, 0.75, na.rm = TRUE)
), by = county]
speed_bounds[, iqr := q3 - q1]
speed_bounds[, lower := q1 - 1.5 * iqr]
speed_bounds[, upper := q3 + 1.5 * iqr]

broadband_dt = speed_bounds[broadband_dt, on = "county"]
broadband_dt[, is_outlier := avg_speed < lower | avg_speed > upper]

broadband_clean = broadband_dt[, .(
  postcode = postcode_raw,
  postcode_district,
  county,
  avg_speed,
  max_speed,
  is_outlier
)]

cat("\nRows kept:", nrow(broadband_clean), "\n")
cat("Outlier rows flagged:", sum(broadband_clean$is_outlier), "\n")

county_summary = broadband_clean[, .(
  mean_speed = round(mean(avg_speed), 2),
  median_speed = round(median(avg_speed), 2),
  sd_speed = round(sd(avg_speed), 2),
  n = .N
), by = county]
print(county_summary)

fwrite(broadband_clean, "C:/Users/Tsewang/Desktop/Data_Sc_T/Broadband_Clean.csv")
