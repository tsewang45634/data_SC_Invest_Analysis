library(data.table)
library(stringr)

pp_dir = "D:/Data_Science/Dataset/HousePrices"
pp_files = list.files(pp_dir, pattern = "^pp-20(21|22|23|24|25|26)\\.csv$", full.names = TRUE)

col_names_pp = c(
  "transaction_id", "price", "date", "postcode", "property_type",
  "old_new", "duration", "paon", "saon", "street", "locality",
  "town", "district", "county", "category", "record_status"
)

house_price_dt = rbindlist(
  lapply(pp_files, function(f) fread(f, header = FALSE, col.names = col_names_pp)),
  use.names = TRUE
)

house_price_dt = house_price_dt[, .(date, postcode, locality, town, district, county, price)]

house_price_dt[, date := as.Date(date)]
house_price_dt[, year := as.integer(format(date, "%Y"))]
house_price_dt[, postcode := str_squish(str_to_upper(postcode))]
house_price_dt[, town := str_to_title(str_squish(town))]
house_price_dt[, district := str_to_title(str_squish(district))]
house_price_dt[, county := str_to_title(str_squish(county))]
house_price_dt[, locality := str_to_title(str_squish(locality))]
house_price_dt[, price := suppressWarnings(as.numeric(price))]

house_price_dt = house_price_dt[county %in% c("Norfolk", "Suffolk")]
house_price_dt = house_price_dt[
  !is.na(postcode) & postcode != "" & !is.na(price) & !is.na(year) & !is.na(district)
]
house_price_dt = unique(house_price_dt)

price_bounds = house_price_dt[, .(
  q1 = quantile(price, 0.25),
  q3 = quantile(price, 0.75)
), by = county]
price_bounds[, iqr := q3 - q1]
price_bounds[, lower := pmax(0, q1 - 1.5 * iqr)]
price_bounds[, upper := q3 + 1.5 * iqr]

house_price_dt = price_bounds[house_price_dt, on = "county"]
house_price_trimmed = house_price_dt[price >= lower & price <= upper]

house_price_trimmed[, price_band := cut(
  price,
  breaks = c(-Inf, 150000, 250000, 350000, 500000, Inf),
  labels = c("Under 150k", "150k-250k", "250k-350k", "350k-500k", "Over 500k")
)]

house_price_clean = house_price_trimmed[, .(
  date, year, postcode, locality, town, district, county, price, price_band
)]

cat("\nRows before trimming:", nrow(house_price_dt), "\n")
cat("Rows after IQR trimming:", nrow(house_price_clean), "\n")

cat("\nRows per year\n")
print(house_price_clean[, .N, by = .(county, year)][order(county, year)])

cat("\nRows per price band\n")
print(house_price_clean[, .N, by = .(county, price_band)][order(county, price_band)])

fwrite(house_price_clean, "C:/Users/Tsewang/Desktop/Data_Sc_T/house_price_clean.csv")
