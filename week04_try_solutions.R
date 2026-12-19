# =============================================================================
# R for Data Analysis -- Week 4: SOLUTIONS to the TRY exercises
# For the instructor. Line numbers refer to week04_layers_eda.R
# (version from Claude with sections 2.3 and 2.7, 615 lines).
#
# This file runs on its own: the setup below makes the same objects as
# week04_layers_eda.R. Numbers in the comments come from running the code
# on data/cm_pm25_clean.csv (2019-2025).
# =============================================================================

library(tidyverse)
library(broom)

pm <- read_csv("data/cm_pm25_clean.csv") |>
  filter(year <= 2025)

pm24 <- pm |>
  filter(year == 2024) |>
  mutate(
    level = cut(
      pm25,
      breaks = c(0, 15, 25, 37.5, 75, Inf),
      labels = c("very good", "good", "moderate",
                 "starts to affect health", "affects health")
    )
  )
pm24_levels <- pm24 |> filter(!is.na(level))
siphum24 <- pm24 |> filter(area_id == "si_phum")

level_colors <- c(
  "very good"               = "deepskyblue",
  "good"                    = "green3",
  "moderate"                = "yellow",
  "starts to affect health" = "orange",
  "affects health"          = "red"
)
bands <- tribble(
  ~level,                     ~low, ~high,
  "very good",                   0,    15,
  "good",                       15,    25,
  "moderate",                   25,  37.5,
  "starts to affect health",  37.5,    75,
  "affects health",             75,   250
) |>
  mutate(level = factor(level, levels = level))


# -----------------------------------------------------------------------------
# TRY 1 (line 86, section 1.1): size = pm25
# -----------------------------------------------------------------------------
ggplot(pm24, aes(x = date, y = pm25, size = pm25)) +
  geom_point()
# Answer: Not useful. pm25 is already on the y axis, so size repeats the
# same information. The big points on bad days overlap and the plot gets
# messy. Each aesthetic should show a DIFFERENT variable, e.g. a column
# that x and y do not show:
ggplot(pm24, aes(x = date, y = pm25, color = area_id)) +
  geom_point()


# -----------------------------------------------------------------------------
# TRY 2 (line 134, section 1.2): add geom_smooth() to the Si Phum plot
# -----------------------------------------------------------------------------
ggplot(siphum24, aes(x = date, y = pm25)) +
  geom_line() +
  geom_smooth()
# Answer: The daily line goes up and down a lot from day to day. The
# smooth line shows the overall trend of the season: low in January,
# rising through February-March, highest around late March-April, and
# falling fast in May (the rainy season starts).
# (The message "using method = 'loess'" just says how the line is made.)


# -----------------------------------------------------------------------------
# TRY 3 (line 158, section 1.3): facets in one column
# -----------------------------------------------------------------------------
ggplot(pm24, aes(x = date, y = pm25)) +
  geom_line() +
  facet_wrap(~ area_id, ncol = 1)
# Answer: One column is easier for comparing WHEN things happen: every
# panel has the same date axis lined up vertically, so you can read the
# same date straight down. The default grid (3 per row) is better for
# comparing HOW HIGH the values are, because the y axes sit side by side
# and the panels are taller.


# -----------------------------------------------------------------------------
# TRY 4 (line 233, section 1.5): position = "dodge"
# -----------------------------------------------------------------------------
ggplot(pm24_levels, aes(y = area_id, fill = level)) +
  geom_bar(position = "dodge") +
  scale_fill_manual(values = level_colors)
# Answer:
#   "fill"  answers: what SHARE of days was at each level in each area?
#           Good for comparing areas (all bars are 100%).
#   "dodge" answers: how MANY days was each level in each area?
#           Good for reading counts, e.g. Chang Phueak and Mueang Na had
#           35 days at "affects health", Chang Khoeng only 16.
#   The areas have almost the same number of measured days (149-152),
#   so here both give a similar picture. When group sizes differ a lot,
#   "fill" is the fairer comparison.


# -----------------------------------------------------------------------------
# TRY 5 (line 271, section 1.6): the band plot for Chang Khoeng
# -----------------------------------------------------------------------------
changkhoeng24 <- pm24 |>
  filter(area_id == "chang_khoeng")

ggplot() +
  geom_rect(
    data = bands,
    aes(xmin = min(changkhoeng24$date), xmax = max(changkhoeng24$date),
        ymin = low, ymax = high, fill = level),
    alpha = 0.3
  ) +
  geom_line(data = changkhoeng24, aes(x = date, y = pm25)) +
  scale_fill_manual(values = level_colors)
# Answer: same code, new data. Compared with Si Phum, Mae Chaem has more
# days in the blue/green bands and fewer in the red band (16 vs 32 days).


# -----------------------------------------------------------------------------
# TRY 6 (line 317, section 2.1): one histogram per month
# -----------------------------------------------------------------------------
ggplot(pm, aes(x = pm25)) +
  geom_histogram(binwidth = 5) +
  facet_wrap(~ month)
# Answer: March and April look different: the values spread far to the
# right (median 59 and 52, highest days above 300). January and May are
# narrow and low (median 26 and 19). May is lowest: the rains begin.
# Medians from:
pm |>
  summarize(median = median(pm25, na.rm = TRUE), .by = month) |>
  arrange(month)


# -----------------------------------------------------------------------------
# TRY 7 (line 355, section 2.2): most days above 150
# -----------------------------------------------------------------------------
pm |>
  filter(pm25 > 150) |>
  count(area_id, month, sort = TRUE)
# Answer: Mueang Na (Chiang Dao) in April: 27 days above 150
# (all years together). Mueang Na has 43 such days in total, far more
# than any other area. Most of them are in 2023:
pm |>
  filter(pm25 > 150) |>
  count(year)
# 2023: 70 of the 103 days above 150.


# -----------------------------------------------------------------------------
# TRY 8 (line 399, section 2.3): most missing days
# -----------------------------------------------------------------------------
pm |>
  summarize(n_missing = sum(is.na(pm25)), .by = area_id) |>
  arrange(desc(n_missing))
# Answer: Suthep (77 days), then Chang Khoeng (58).
# Careful: areas are measured for different numbers of years (Hang Dong
# and Mueang Na from 2023 only), so the proportion is fairer:
pm |>
  summarize(prop_missing = mean(is.na(pm25)), .by = area_id) |>
  arrange(desc(prop_missing))
# Mueang Na moves up: 32 of 454 days (7%), close to Suthep (77 of 1028).


# -----------------------------------------------------------------------------
# TRY 9 (line 448, section 2.4): boxplot by month, all years, facet by year
# -----------------------------------------------------------------------------
ggplot(pm, aes(x = factor(month), y = pm25)) +
  geom_boxplot() +
  facet_wrap(~ year)
# Answer: Not every year the same. By median, March is the worst month in
# 2019, 2020, 2021, 2022 and 2025; April is the worst in 2023 and 2024.
# Check with numbers:
pm |>
  summarize(median = median(pm25, na.rm = TRUE), .by = c(year, month)) |>
  slice_max(median, n = 1, by = year)


# -----------------------------------------------------------------------------
# TRY 10 (line 480, section 2.5): proportion instead of count
# -----------------------------------------------------------------------------
pm |>
  summarize(
    prop_above = mean(pm25 > 37.5, na.rm = TRUE),
    .by = c(year, month)
  ) |>
  ggplot(aes(x = factor(month), y = factor(year), fill = prop_above)) +
  geom_tile()
# Answer: Yes. With counts, 2023-2024 look much worse than 2019-2021,
# partly because they have 6 areas instead of 4. With proportions the
# early years come up: March 2021 has the highest proportion of all
# (99% of measured days above 37.5), although its count (119 days) is
# lower than March 2023 (170 days, 98%).


# -----------------------------------------------------------------------------
# TRY 11 (line 541, section 2.6): the most similar pair of areas
# -----------------------------------------------------------------------------
pm24_wide <- pm24 |>
  pivot_wider(id_cols = date, names_from = area_id, values_from = pm25)

cor(pm24_wide$chang_phueak, pm24_wide$si_phum, use = "complete.obs")
# 0.982

# All pairs at once (not taught yet, for the instructor):
pm24_wide |>
  select(!date) |>
  cor(use = "pairwise.complete.obs") |>
  round(3)
# Answer: Chang Phueak and Si Phum are the most similar (0.982): both are
# in Mueang Chiang Mai, close to each other. The least similar pair is
# Chang Khoeng (Mae Chaem) and Hang Dong (Hot), 0.831 -- still high,
# because the whole province shares the same haze season.


# -----------------------------------------------------------------------------
# TRY 12 (line 607, section 2.7): residuals by area
# -----------------------------------------------------------------------------
pm_log <- pm |>
  filter(!is.na(pm25)) |>
  mutate(log_pm25 = log(pm25))
pm_aug <- augment(lm(log_pm25 ~ factor(month), data = pm_log), data = pm_log) |>
  mutate(.resid = exp(.resid))

ggplot(pm_aug, aes(x = .resid, y = fct_reorder(area_id, .resid, median))) +
  geom_boxplot() +
  geom_vline(xintercept = 1, color = "red")

pm_aug |>
  summarize(median_resid = median(.resid), .by = area_id) |>
  arrange(desc(median_resid))
# Answer: Chang Phueak (1.16 = 16% above a normal day for that month)
# and Hang Dong (1.13). Mae Na is lowest (0.80).
# Discussion point: Mae Na has data only for 2022, a clean year, and Hang
# Dong only from 2023 (2023 was the worst year). So this model mixes the area effect
# with the YEAR effect. A better model takes out month AND year:
#   lm(log_pm25 ~ factor(month) + factor(year), data = pm_log)
# This is a question for Week 12 (Model I).
