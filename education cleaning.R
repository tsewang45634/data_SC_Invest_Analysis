library(readr)
library(dplyr)
library(stringr)
library(purrr)

norfolk_dir = "D:/Data_Science/Dataset/Education/Norfolk"
suffolk_dir = "D:/Data_Science/Dataset/Education/Suffolk"

county_dirs = list(Norfolk = norfolk_dir, Suffolk = suffolk_dir)

column_dictionary = list(
  rectype = c("RECTYPE"),
  lea_code = c("LEA"),
  estab = c("ESTAB"),
  school_name = c("SCHNAME"),
  town = c("TOWN"),
  postcode = c("PCODE"),
  total_pupils = c("TOTPUPS"),
  att8_score = c("ATT8SCR", "AVG_ATT8", "ATT8SCR_ALL")
)

resolve_column = function(available_names, candidates) {
  hit = candidates[candidates %in% available_names]
  if (length(hit) == 0) return(NA_character_)
  hit[1]
}

load_single_year_file = function(file_path, county_label) {
  academic_year = str_extract(basename(file_path), "^[0-9]{4}-[0-9]{4}")

  raw = read_csv(file_path, show_col_types = FALSE, col_types = cols(.default = col_character()))
  available = names(raw)

  resolved_names = map_chr(column_dictionary, ~resolve_column(available, .x))

  out = tibble(.rows = nrow(raw))
  for (target_col in names(resolved_names)) {
    src_col = resolved_names[[target_col]]
    out[[target_col]] = if (is.na(src_col)) NA_character_ else raw[[src_col]]
  }

  out$county = county_label
  out$academic_year = academic_year
  out
}

collect_county_years = function(county_label, dir_path) {
  lea_tag = if (county_label == "Norfolk") "926" else "935"
  pattern = paste0("^[0-9]{4}-[0-9]{4}_", lea_tag, "_ks4final\\.csv$")
  files = list.files(dir_path, pattern = pattern, full.names = TRUE)
  map_dfr(files, load_single_year_file, county_label = county_label)
}

education_stacked = map2_dfr(names(county_dirs), county_dirs, collect_county_years)

if (any(is.na(education_stacked$academic_year))) {
  stop("academic_year missing for one or more source files")
}

grade_band = function(score) {
  case_when(
    is.na(score) ~ NA_character_,
    score >= 60 ~ "High",
    score >= 45 ~ "Mid",
    TRUE ~ "Low"
  )
}

education_clean = education_stacked %>%
  mutate(
    school_name = str_trim(school_name),
    town = str_trim(town),
    postcode = str_trim(postcode),
    att8_score = na_if(att8_score, "NE"),
    att8_score = na_if(att8_score, "SUPP"),
    att8_score = suppressWarnings(as.numeric(att8_score)),
    total_pupils = na_if(total_pupils, "NEW"),
    total_pupils = na_if(total_pupils, "SUPP"),
    total_pupils = suppressWarnings(as.numeric(total_pupils)),
    attainment_band = grade_band(att8_score)
  ) %>%
  filter(
    rectype %in% c("1", "2"),
    !is.na(school_name),
    school_name != "",
    !is.na(town),
    town != ""
  ) %>%
  select(-rectype) %>%
  group_by(estab, county, academic_year) %>%
  slice(1) %>%
  ungroup()

cat("\nRows:", nrow(education_clean), "\n")
cat("Rows per county per year\n")
print(table(education_clean$county, education_clean$academic_year))

cat("\nAttainment band counts\n")
print(table(education_clean$attainment_band))

dir.create("C:/Users/Tsewang/Desktop/Data_Sc_T", showWarnings = FALSE, recursive = TRUE)

write_csv(education_clean, "C:/Users/Tsewang/Desktop/Data_Sc_T/education_clean.csv")
