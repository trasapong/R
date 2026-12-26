# =============================================================================
# R for Data Analysis -- Week 5: SOLUTIONS to the TRY exercises
# For the instructor. Line numbers refer to week05_communication_numbers.R
# (version from Claude without the Quarto part, 571 lines).
#
# This file runs on its own: the setup below makes the same objects as
# week05_communication_numbers.R. Numbers in the comments come from
# running the code on data/cm_pm25_clean.csv (2019-2025).
# =============================================================================

library(tidyverse)

pm <- read_csv("data/cm_pm25_clean.csv") |>
  filter(year <= 2025)

pm24 <- pm |>
  filter(year == 2024)

level_colors <- c(
  "very good"               = "deepskyblue",
  "good"                    = "green3",
  "moderate"                = "yellow",
  "starts to affect health" = "orange",
  "affects health"          = "red"
)


# -----------------------------------------------------------------------------
# TRY 1 (line 86, section 1.1): the Chang Khoeng plot with a finding
# -----------------------------------------------------------------------------
chang_khoeng24 <- pm24 |>
  filter(area_id == "chang_khoeng")

# Count first, then write the title:
chang_khoeng24 |>
  filter(month %in% c(3, 4)) |>
  summarize(
    n_days  = sum(!is.na(pm25)),
    n_above = sum(pm25 > 37.5, na.rm = TRUE)
  )
# 49 of 59 measured days (2 days have no value).

ggplot(chang_khoeng24, aes(x = date, y = pm25)) +
  geom_line() +
  geom_hline(yintercept = 37.5, color = "red") +
  labs(
    x = NULL,
    y = "PM2.5 (µg/m³)",
    title = "Chang Khoeng: above the Thai standard on 49 of 59 days in March-April 2024",
    subtitle = "Daily PM2.5, red line = 24-hour standard (37.5 µg/m³)",
    caption = "Data: Chiang Mai Provincial Office (data.go.th)"
  )
# Discussion: "59 measured days" is more honest than "61 days". The
# title must not hide the missing days (Week 4 section 2.3).


# -----------------------------------------------------------------------------
# TRY 2 (line 170, section 1.3): legend on top, new x axis name
# -----------------------------------------------------------------------------
pm24_levels <- pm24 |>
  mutate(
    level = cut(
      pm25,
      breaks = c(0, 15, 25, 37.5, 75, Inf),
      labels = names(level_colors)
    )
  ) |>
  filter(!is.na(level))

ggplot(pm24_levels, aes(y = area_id, fill = level)) +
  geom_bar(position = "fill") +
  scale_fill_manual(values = level_colors) +
  scale_x_continuous(labels = scales::label_percent()) +
  labs(x = "Share of days in 2024", y = NULL, fill = "Air quality") +
  theme(legend.position = "top")


# -----------------------------------------------------------------------------
# TRY 3 (line 199, section 1.5): one plot for the project report
# -----------------------------------------------------------------------------
# Open answer. One good example: the median by month, one line per area.
p_monthly <- pm24 |>
  summarize(median = median(pm25, na.rm = TRUE), .by = c(area_id, month)) |>
  ggplot(aes(x = month, y = median, color = area_id)) +
  geom_line() +
  geom_point() +
  geom_hline(yintercept = 37.5, linetype = "dashed") +
  scale_x_continuous(breaks = 1:5, labels = month.abb[1:5]) +
  labs(
    x = NULL,
    y = "Median PM2.5 (µg/m³)",
    color = "Area",
    title = "In 2024, the typical day was above the standard only in March and April",
    subtitle = "Median of daily PM2.5 by month; dashed line = Thai standard (37.5 µg/m³)",
    caption = "Data: Chiang Mai Provincial Office (data.go.th)"
  )
p_monthly
ggsave("pm_monthly_2024.png", plot = p_monthly, width = 8, height = 5)
# Check list for grading their plot: (1) title states a finding,
# (2) axis names with units, (3) caption with the source, (4) the
# plot really shows what the title says.


# -----------------------------------------------------------------------------
# TRY 4 (line 266, section 2.3): Si Phum or Chang Phueak, above 75
# -----------------------------------------------------------------------------
pm24 |>
  filter(area_id %in% c("si_phum", "chang_phueak"), pm25 > 75) |>
  nrow()
# 67 rows (Chang Phueak 35, Si Phum 32).
# The comma in filter() means AND. The same with &:
#   filter((area_id == "si_phum" | area_id == "chang_phueak") & pm25 > 75)
# The brackets are needed: & is done before |.
# Common mistake: area_id == "si_phum" | "chang_phueak" (an error:
# | needs TRUE/FALSE on both sides, and "chang_phueak" is text).


# -----------------------------------------------------------------------------
# TRY 5 (line 293, section 2.4): share of days that "affects health"
# -----------------------------------------------------------------------------
pm24 |>
  summarize(prop_red = mean(pm25 > 75, na.rm = TRUE), .by = area_id) |>
  arrange(desc(prop_red))
# Mueang Na 23.2%, then Chang Phueak 23.0% (almost the same),
# Si Phum 21.2%. Chang Khoeng is the lowest: 10.7%.


# -----------------------------------------------------------------------------
# TRY 6 (line 356, section 2.6): season with case_when()
# -----------------------------------------------------------------------------
pm_season <- pm |>
  mutate(
    season = case_when(
      month %in% c(1, 2) ~ "cool",
      month %in% c(3, 4) ~ "burning",
      month == 5         ~ "rain"
    )
  )

pm_season |>
  summarize(median = median(pm25, na.rm = TRUE), .by = season)
# cool 30, burning 55.9, rain 19 (all years, all areas).
# Note: no .default is needed: every month 1-5 has a line. A month
# outside 1-5 would get NA, which is what we want for an unknown case.
# NA in pm25 is not a problem here: the conditions use month, not pm25.


# -----------------------------------------------------------------------------
# TRY 7 (line 493, section 3.6): the worst day in the most areas
# -----------------------------------------------------------------------------
pm24 |>
  mutate(rank = min_rank(desc(pm25)), .by = area_id) |>
  filter(rank == 1) |>
  count(date, sort = TRUE)
# 7 April 2024: the worst day of the year in 4 of the 6 areas.
# (29 March for Hang Dong, 6 April for Mueang Na.)


# -----------------------------------------------------------------------------
# TRY 8 (line 538, section 3.8): the longest run above 75
# -----------------------------------------------------------------------------
pm24 |>
  arrange(area_id, date) |>
  mutate(
    red = pm25 > 75,
    run = consecutive_id(red),
    .by = area_id
  ) |>
  filter(red) |>
  summarize(start = min(date), end = max(date), days = n(),
            .by = c(area_id, run)) |>
  slice_max(days, n = 1, by = area_id) |>
  arrange(desc(days))
# Hang Dong: 16 days in a row (26 March to 10 April). Then Mueang Na 15,
# Chang Phueak 13.
# Discussion point: in EVERY area, the longest red run ends on the same
# day, 10 April 2024. The air cleared over the whole province at once:
# a regional event (weather), not a local one.


# -----------------------------------------------------------------------------
# TRY 9 (line 569, section 3.9): median and 95% quantile by year
# -----------------------------------------------------------------------------
pm |>
  summarize(
    median = median(pm25, na.rm = TRUE),
    q95    = quantile(pm25, 0.95, na.rm = TRUE),
    .by = year
  ) |>
  arrange(year)
# 2023 is the worst on BOTH: median 48, q95 176.
# But the order of the other years is not the same: 2020 has a higher
# median than 2024 (45 vs 34.8), but 2024 has worse bad days
# (q95 120 vs 108). "Which year was worse?" depends on the question:
# the typical day, or the worst days.
