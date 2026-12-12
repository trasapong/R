# =============================================================================
# prepare_pm_data.R -- instructor script (students do NOT need to run this)
#
# Turns the raw Chiang Mai PM2.5 file downloaded from Open Government Data
# of Thailand into a clean, tidy CSV used in class from Week 3 on.
# Students will write this kind of code themselves in Weeks 7-8
# (strings, factors, dates, missing values).
#
# Source: "ค่าฝุ่น PM 2.5", Chiang Mai Provincial Office (data.go.th,
#         dataset 69_18; original data from GISTDA). Licence: Open Data Common.
#   https://chiangmai.gdcatalog.go.th/dataset/f84d0596-41a3-430b-b292-dad44664d0f5
#
# Input : data/cm_pm25_raw.csv    (the file exactly as downloaded)
# Output: data/cm_pm25_clean.csv  (one row per area per day, Jan-May)
# =============================================================================

library(tidyverse)

raw <- read_csv("data/cm_pm25_raw.csv")
# read_csv() already removes the BOM at the start of the file and the
# spaces around the numbers (" 26.0 ").

# --- 1. English column names ---------------------------------------------------
pm <- raw |>
  rename(
    item     = `รายการสถิติ`,
    year_be  = `ปี`,
    month_th = `เดือน`,
    day      = `วัน`,
    area     = `พื้นที่`,
    pm25     = `ค่า`,
    unit     = `หน่วย`
  )

# We drop the columns item and unit in step 6, because every row has the
# same value ("ค่าฝุ่น PM 2.5", micrograms per cubic metre). Check that this
# is still true before we drop them: if a new file ever mixes in PM10 or
# another unit, stop here instead of mixing them silently.
stopifnot(n_distinct(pm$item) == 1, n_distinct(pm$unit) == 1)

# --- 2. Fix 29 February 2020 ----------------------------------------------------
# 2020 (B.E. 2563) is a leap year, but February 2563 has only 28 rows per area
# and March 2563 has 32: the March block starts with an extra "day 29" row.
# We assume this first "29 March" row is really 29 February.
# (Assumption based on the pattern in the file, not confirmed by the source.)
pm <- pm |>
  mutate(
    is_mar29_2563 = year_be == 2563 & month_th == "มีนาคม" & day == 29,
    is_feb29 = is_mar29_2563 & cumsum(is_mar29_2563) == 1,   # first one only
    .by = area
  ) |>
  mutate(month_th = if_else(is_feb29, "กุมภาพันธ์", month_th))

# --- 3. Real dates ---------------------------------------------------------------
thai_months <- c("มกราคม", "กุมภาพันธ์", "มีนาคม", "เมษายน", "พฤษภาคม",
                 "มิถุนายน", "กรกฎาคม", "สิงหาคม", "กันยายน",
                 "ตุลาคม", "พฤศจิกายน", "ธันวาคม")

pm <- pm |>
  mutate(
    year  = year_be - 543,                      # Buddhist Era -> CE
    month = match(month_th, thai_months),       # Thai month name -> 1..12
    date  = make_date(year, month, day)
  )
stopifnot(!anyNA(pm$month), !anyNA(pm$date))

# --- 4. Split the area into sub-district and district ---------------------------
# "ต.ช้างเผือก อ.เมือง" -> tambon "ช้างเผือก", amphoe "เมือง"
pm <- pm |>
  separate_wider_regex(
    area,
    patterns = c("ต\\.", tambon = ".+?", "\\s+อ\\.", amphoe = ".+"),
    cols_remove = FALSE
  )

# Short English ids, easier to type and safe as column names
area_ids <- tribble(
  ~tambon,      ~area_id,
  "ช้างเผือก",   "chang_phueak",
  "ศรีภูมิ",      "si_phum",
  "สุเทพ",       "suthep",
  "ช่างเคิ่ง",     "chang_khoeng",
  "แม่นะ",       "mae_na",
  "เมืองนะ",     "mueang_na",
  "หางดง",      "hang_dong"
)
pm <- pm |> left_join(area_ids, by = "tambon")
stopifnot(!anyNA(pm$area_id))
# Note: in Chiang Dao the file has "แม่นะ" in 2565 only and "เมืองนะ" from
# 2566. The source does not say why. They are two different sub-districts,
# so they measure different places: we keep them as two areas and do not
# join them into one series.

# --- 5. Check: one row per area per day --------------------------------------------
dups <- pm |> count(area_id, date) |> filter(n > 1)
stopifnot(nrow(dups) == 0)

# --- 6. Keep the useful columns and save ------------------------------------------
pm_clean <- pm |>
  select(date, year, month, day, area_id, tambon, amphoe, pm25) |>
  arrange(area_id, date)

write_excel_csv(pm_clean, "data/cm_pm25_clean.csv")   # UTF-8 with BOM, so Excel shows Thai

# Quick summary for the instructor
pm_clean |>
  summarize(days_with_value = sum(!is.na(pm25)), .by = c(area_id, year)) |>
  pivot_wider(names_from = year, values_from = days_with_value) |>
  print()
