# =============================================================================
# R for Data Analysis -- Week 5
# Communication (plots for other people) + Logical vectors + Numbers
# Reading: R4DS 2e Ch 11 (Communication), Ch 12 (Logical vectors),
#          Ch 13 (Numbers)
#
# HOW TO USE THIS FILE
#   * Open your r-course project first, then open this file from the
#     Files pane.
#   * Put the cursor on a line and press Ctrl+Enter (Cmd+Enter on Mac)
#     to run that line or the whole statement it belongs to.
#   * Run the file top to bottom. Later sections need objects from
#     earlier sections.
#   * Lines marked "TRY:" are small exercises. Edit the code and run it.
#   * Lines marked "THEORY:" are where we stop and discuss the concept.
# =============================================================================


# -----------------------------------------------------------------------------
# 0. Setup
# -----------------------------------------------------------------------------

library(tidyverse)
library(nycflights13)   # from Week 2: flights

pm <- read_csv("data/cm_pm25_clean.csv") |>
  filter(year <= 2025)

pm24 <- pm |>
  filter(year == 2024)

# Thailand's PM2.5 levels and their official colors (from Week 4)
level_colors <- c(
  "very good"               = "deepskyblue",
  "good"                    = "green3",
  "moderate"                = "yellow",
  "starts to affect health" = "orange",
  "affects health"          = "red"
)


# -----------------------------------------------------------------------------
# PART 1. Communication: plots for other people (R4DS Ch 11)
# -----------------------------------------------------------------------------
# THEORY: In Weeks 3-4 we made plots for OURSELVES, to explore fast.
#   A plot for OTHER people (your project report) must explain itself:
#   a clear title, axis names with units, and the source of the data.
#   Today: only what you need for the project. The rest of Ch 11
#   (annotations, themes, layout) you can read when you need it.


# --- 1.1 Labels -----------------------------------------------------------------------
#   https://r4ds.hadley.nz/communication.html#labels
# In the book: the mpg plot, now with labels.
ggplot(mpg, aes(x = displ, y = hwy)) +
  geom_point(aes(color = class)) +
  geom_smooth(se = FALSE) +
  labs(
    x = "Engine displacement (L)",
    y = "Highway fuel economy (mpg)",
    color = "Car type",
    title = "Fuel efficiency generally decreases with engine size",
    subtitle = "Two seaters (sports cars) are an exception because of their light weight",
    caption = "Data from fueleconomy.gov"
  )

# THEORY: The TITLE says the main finding, not what the axes are.
#   Bad:  "PM2.5 by date"            (the reader can see that)
#   Good: "PM2.5 was above the standard on most days of March-April"

# Real data: Si Phum in 2024.
si_phum24 <- pm24 |>
  filter(area_id == "si_phum")

ggplot(si_phum24, aes(x = date, y = pm25)) +
  geom_line() +
  geom_hline(yintercept = 37.5, color = "red") +
  labs(
    x = NULL,                                   # a date needs no axis name
    y = "PM2.5 (µg/m³)",
    title = "Si Phum: above the Thai standard on 59 of 61 days in March-April 2024",
    subtitle = "Daily PM2.5, red line = 24-hour standard (37.5 µg/m³)",
    caption = "Data: Chiang Mai Provincial Office (data.go.th)"
  )

# TRY: Make the same plot for chang_khoeng (Mae Chaem). Count the days
#      above 37.5 in March-April first, then write a title with the
#      finding.


# --- 1.2 Annotations (only one example) -----------------------------------------------
#   https://r4ds.hadley.nz/communication.html#annotations
# annotate() adds ONE piece of text (or a line, an arrow) that is not
# from the data. Here: name the red line, so we need no subtitle for it.
ggplot(si_phum24, aes(x = date, y = pm25)) +
  geom_line() +
  geom_hline(yintercept = 37.5, color = "red") +
  annotate(
    geom = "text", x = as.Date("2024-01-05"), y = 45,
    label = "Thai standard 37.5", color = "red", hjust = 0
  ) +
  labs(x = NULL, y = "PM2.5 (µg/m³)")
# hjust = 0: the text starts at x (0 = left, 0.5 = center, 1 = right).
# The book also shows labels for many points (geom_text(), and the
# ggrepel package so that labels do not overlap). Read it when needed.


# --- 1.3 Scales -----------------------------------------------------------------------
#   https://r4ds.hadley.nz/communication.html#scales
# A scale controls how the data becomes the axis or the legend.

# (a) Axis labels: percent. First a table: the share of days above the
#     standard each year. (mean() of TRUE/FALSE: see Part 2.4.)
above_by_year <- pm |>
  summarize(prop_above = mean(pm25 > 37.5, na.rm = TRUE), .by = year)
above_by_year

ggplot(above_by_year, aes(x = year, y = prop_above)) +
  geom_col()
# 0.6 is hard to read. Show it as 60%:
ggplot(above_by_year, aes(x = year, y = prop_above)) +
  geom_col() +
  scale_x_continuous(breaks = 2019:2025) +             # every year on the axis
  scale_y_continuous(labels = scales::label_percent()) +
  labs(x = NULL, y = "Days above 37.5 µg/m³")
# scales:: means "the function label_percent() from the scales package".
# The scales package comes with ggplot2; we use it without library().

# (b) Dates: show the month names.
ggplot(si_phum24, aes(x = date, y = pm25)) +
  geom_line() +
  scale_x_date(date_breaks = "1 month", date_labels = "%b")
# %b = short month name. More about dates in Week 8.

# (c) Log scale. In the book: diamonds. Compare with Week 4 section 2.7,
#     where we used log() inside mutate().
ggplot(diamonds, aes(x = carat, y = price)) +
  geom_bin2d()
ggplot(diamonds, aes(x = carat, y = price)) +
  geom_bin2d() +
  scale_x_log10() +
  scale_y_log10()
# Same picture as log() in mutate(), but the axes keep the REAL numbers
# (1, 2, 5 carat; $1000, $10000), so they are easier to read.

# (d) Colors and the legend.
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
  scale_fill_manual(values = level_colors) +             # our own colors
  scale_x_continuous(labels = scales::label_percent()) +
  labs(x = "Share of days", y = NULL, fill = "Air quality") +
  theme(legend.position = "bottom")                     # legend below

# For colors without a meaning (just groups), use a ready-made palette.
# All the palettes: Figure 11.1 in section 11.4.4.
ggplot(mpg, aes(x = displ, y = hwy, color = drv)) +
  geom_point() +
  scale_color_brewer(palette = "Set1")

# TRY: In the level plot above, change legend.position to "top",
#      and the x axis name to "Share of days in 2024".


# --- 1.4 Themes (only to know) --------------------------------------------------------
#   https://r4ds.hadley.nz/communication.html#sec-themes
# A theme changes everything that is NOT data: background, grid, fonts.
# The 8 built-in themes: Figure 11.2.
ggplot(si_phum24, aes(x = date, y = pm25)) +
  geom_line() +
  theme_bw()

# Try also: theme_minimal(), theme_classic().
# Section 11.6 (Layout): the patchwork package puts several plots in one
# figure (p1 + p2). Read it when you need it in your project.


# --- 1.5 Saving a plot ------------------------------------------------------------------
# In a Quarto report the plot goes into the document by itself.
# To use a plot somewhere else (slides, Word), save it as a file:
p <- ggplot(above_by_year, aes(x = year, y = prop_above)) +
  geom_col() +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(x = NULL, y = "Days above 37.5 µg/m³")

ggsave("pm_days_above.png", plot = p, width = 8, height = 5)
# width and height are in inches. Look in the Files pane: the png is
# in your project folder.

# TRY: Make ONE plot for your project report from the PM2.5 data: a
#      title with a finding, axis names with units, and a caption with
#      the source. Save it with ggsave().


# -----------------------------------------------------------------------------
# PART 2. Logical vectors (R4DS Ch 12)
# -----------------------------------------------------------------------------
# TRUE, FALSE and NA. We used them since Week 2 (filter). Today: the
# traps, and how to COUNT with them.


# --- 2.1 Floating point comparison ------------------------------------------------------
#   https://r4ds.hadley.nz/logicals.html#sec-fp-comparison
x <- c(1 / 49 * 49, sqrt(2)^2)
x
x == c(1, 2)          # FALSE FALSE ?!

print(x, digits = 16) # the computer stores numbers with tiny errors
near(x, c(1, 2))      # TRUE TRUE: "equal, up to a tiny error"

# THEORY: Never use == with numbers that come from a calculation.
#   Use near(). (== is fine for whole numbers like year == 2024.)


# --- 2.2 Missing values in comparisons --------------------------------------------------
#   https://r4ds.hadley.nz/logicals.html#sec-na-comparison
NA > 5
10 == NA
NA == NA              # NA, not TRUE!

# THEORY: NA means "unknown". Is an unknown number equal to another
#   unknown number? We do not know, so the answer is NA.

# The trap: this finds NOTHING, even though 8 days in 2024 have no value.
pm24 |>
  filter(pm25 == NA)

# Use is.na():
pm24 |>
  filter(is.na(pm25))


# --- 2.3 Boolean algebra -----------------------------------------------------------------
#   https://r4ds.hadley.nz/logicals.html#boolean-algebra
#   Figure 12.1 (& | ! xor): https://r4ds.hadley.nz/logicals.html#fig-bool-ops
# & = and, | = or, ! = not.

# The trap: "March or April"
pm24 |>
  filter(month == 3 | 4) |>
  nrow()
pm24 |>
  nrow()
# Both 912: we got ALL the rows! R reads it as (month == 3) | 4, and 4
# counts as TRUE. So every row is TRUE.

# Right:
pm24 |>
  filter(month == 3 | month == 4) |>
  nrow()

# Shorter, with %in%:
pm24 |>
  filter(month %in% c(3, 4)) |>
  nrow()

# TRY: Keep the rows of 2024 from Si Phum or Chang Phueak where pm25 is
#      above 75. How many rows? (Use %in% and a comma or &.)


# --- 2.4 Summaries of logical vectors ---------------------------------------------------
#   https://r4ds.hadley.nz/logicals.html#sec-logical-summaries
# any(): at least one TRUE?  all(): every value TRUE?
pm24 |>
  summarize(
    any_red      = any(pm25 > 75, na.rm = TRUE),   # any day "affects health"?
    all_measured = all(!is.na(pm25)),              # no day missing?
    .by = area_id
  )

# The most useful trick: TRUE counts as 1, FALSE as 0.
#   sum()  of TRUE/FALSE = HOW MANY are TRUE
#   mean() of TRUE/FALSE = WHAT SHARE is TRUE
pm |>
  summarize(
    n_above    = sum(pm25 > 37.5, na.rm = TRUE),
    prop_above = mean(pm25 > 37.5, na.rm = TRUE),
    .by = year
  )
# THEORY: n_above is higher in 2023-2025 partly because there are MORE
#   areas (6 instead of 4). The share (prop_above) is fair to compare.
#   2022 and 2025: only about 27% of days above.

# TRY: For each area in 2024, the share of days that "affects health"
#      (above 75). Which area has the highest share?


# --- 2.5 if_else() -----------------------------------------------------------------------
#   https://r4ds.hadley.nz/logicals.html#if_else
# One condition, two answers.
pm24 |>
  mutate(status = if_else(pm25 > 37.5, "above", "below")) |>
  count(status)
# The 8 days with NA get NA: good! We do not know if they were above.

# The missing argument gives NA its own answer:
pm24 |>
  mutate(status = if_else(pm25 > 37.5, "above", "below", missing = "no data")) |>
  count(status)


# --- 2.6 case_when() ---------------------------------------------------------------------
#   https://r4ds.hadley.nz/logicals.html#case_when
# Many conditions. In Week 4 we used cut() for the levels. Now with
# case_when(): each line is "condition ~ answer".
pm_levels <- pm |>
  mutate(
    level = case_when(
      pm25 <= 15   ~ "very good",
      pm25 <= 25   ~ "good",
      pm25 <= 37.5 ~ "moderate",
      pm25 <= 75   ~ "starts to affect health",
      .default     = "affects health"
    )
  )

# THEORY: case_when() checks the conditions FROM THE TOP and stops at the
#   first TRUE. So the line "pm25 <= 25" only sees days above 15. The
#   order of the lines matters.

# Now check the days with NA:
pm_levels |>
  filter(is.na(pm25)) |>
  count(level)
# A BUG: all the days with no measurement are "affects health"! For NA,
# every condition is NA (not TRUE), so they all fall to .default.

# Fix: deal with NA in the first line.
pm_levels <- pm |>
  mutate(
    level = case_when(
      is.na(pm25)  ~ NA,
      pm25 <= 15   ~ "very good",
      pm25 <= 25   ~ "good",
      pm25 <= 37.5 ~ "moderate",
      pm25 <= 75   ~ "starts to affect health",
      .default     = "affects health"
    )
  )
pm_levels |>
  filter(is.na(pm25)) |>
  count(level)

# THEORY: .default catches EVERYTHING that is left, also NA. Always ask:
#   "What happens to NA here?" (More about missing values in Week 7.)

# TRY: With case_when(), make a column season: "cool" for January and
#      February, "burning" for March and April, "rain" for May.
#      Then the median PM2.5 by season.


# -----------------------------------------------------------------------------
# PART 3. Numbers (R4DS Ch 13)
# -----------------------------------------------------------------------------


# --- 3.1 Counts ----------------------------------------------------------------------------
#   https://r4ds.hadley.nz/numbers.html#sec-counts
pm |>
  count(area_id, sort = TRUE)

# n_distinct(): how many different values?
pm |>
  summarize(
    n_areas   = n_distinct(area_id),
    n_missing = sum(is.na(pm25)),
    .by = year
  )
# This explains Part 2.4: 4 areas until 2021, 6 from 2023.


# --- 3.2 Minimum and maximum: min() vs pmin() ----------------------------------------------
#   https://r4ds.hadley.nz/numbers.html#minimum-and-maximum
# In the book:
df <- tribble(
  ~x, ~y,
  1,  3,
  5,  2,
  7,  NA,
)
df |>
  mutate(
    min = pmin(x, y, na.rm = TRUE),   # p = "parallel": row by row
    max = pmax(x, y, na.rm = TRUE)
  )
df |>
  summarize(
    min = min(x, y, na.rm = TRUE),    # ONE number for all rows
    max = max(x, y, na.rm = TRUE)
  )

# Real data: HOW MUCH above the standard? A day at 40 is a little above,
# a day at 150 is far above. Below the standard counts as 0, not negative:
pm24 |>
  mutate(excess = pmax(pm25 - 37.5, 0)) |>
  summarize(total_excess = sum(excess, na.rm = TRUE), .by = area_id) |>
  arrange(desc(total_excess))
# THEORY: Counting days above (Part 2.4) treats 40 and 150 the same.
#   The total excess also measures HOW BAD. Chang Phueak has the most
#   days above (78), but Mueang Na, with fewer days (69), has by far the
#   largest excess: its bad days are much worse. Two measures, two
#   different "worst areas".


# --- 3.3 Modular arithmetic: %/% and %% ------------------------------------------------------
#   https://r4ds.hadley.nz/numbers.html#modular-arithmetic
17 %/% 5      # integer division: 3
17 %% 5       # remainder: 2

# In the book: sched_dep_time 1530 means 15:30. Split it:
flights |>
  mutate(
    hour   = sched_dep_time %/% 100,
    minute = sched_dep_time %% 100,
    .keep = "used"
  )

# Figure 13.1: the share of cancelled flights by hour.
#   https://r4ds.hadley.nz/numbers.html#fig-prop-cancelled
flights |>
  group_by(hour = sched_dep_time %/% 100) |>
  summarize(prop_cancelled = mean(is.na(dep_time)), n = n()) |>
  filter(hour > 1) |>
  ggplot(aes(x = hour, y = prop_cancelled)) +
  geom_line(color = "grey50") +
  geom_point(aes(size = n))
# The same answer as the frequency polygons in Week 4 section 2.4, but
# much clearer: cancellations rise during the day. A good plot for
# other people is often a SUMMARY first, then a plot.


# --- 3.4 Rounding ---------------------------------------------------------------------------
#   https://r4ds.hadley.nz/numbers.html#sec-rounding
round(123.456)          # 123
round(123.456, 1)       # 123.5
round(123.456, -1)      # 120: to the nearest 10
round(c(0.5, 1.5, 2.5)) # 0 2 2 ?! "round half to even"
# Round only for the READER, at the end. Never round before you compute.


# --- 3.5 Cumulative aggregates --------------------------------------------------------------
#   https://r4ds.hadley.nz/numbers.html#sec-cumulative-and-rolling-aggregates
cumsum(1:5)             # 1 3 6 10 15: a running total

# Real data: the running count of days above the standard in 2024.
pm24_bad <- pm24 |>
  arrange(area_id, date) |>
  mutate(
    above = replace_na(pm25 > 37.5, FALSE),   # NA counts as "not above"
    bad_so_far = cumsum(above),
    .by = area_id
  )

ggplot(pm24_bad, aes(x = date, y = bad_so_far, color = area_id)) +
  geom_line() +
  labs(x = NULL, y = "Days above 37.5 so far (2024)", color = "Area")

# THEORY: The lines are flat in January (clean), steep in March-April
#   (almost every day bad), and flat again in May. A cumulative plot
#   shows WHEN things happen.

# On which date did each area reach its 30th bad day?
pm24_bad |>
  filter(bad_so_far == 30) |>
  slice_head(n = 1, by = area_id) |>
  select(area_id, date)


# --- 3.6 Ranks ------------------------------------------------------------------------------
#   https://r4ds.hadley.nz/numbers.html#ranks
x <- c(1, 2, 2, 3, 4, NA)
min_rank(x)             # ties get the same rank: 1 2 2 4 5 NA
min_rank(desc(x))       # biggest first

# Real data: the 3 worst days of 2024 in each area.
pm24 |>
  mutate(rank = min_rank(desc(pm25)), .by = area_id) |>
  filter(rank <= 3) |>
  arrange(area_id, rank) |>
  select(area_id, date, pm25, rank)
# Look at the dates: 7 April 2024 is in the top 3 of ALL six areas.
# Chang Khoeng has two days with rank 2 (a tie), and no rank 3.

# TRY: Which day of 2024 was the worst in the most areas (rank 1)?
#      Use count() on the result.


# --- 3.7 Offsets: lag() and lead() --------------------------------------------------------
#   https://r4ds.hadley.nz/numbers.html#offsets
x <- c(2, 5, 11, 11, 19, 35)
lag(x)                  # the value BEFORE: NA 2 5 11 11 19
x - lag(x)              # the change from the value before

# Real data: how much did PM2.5 change from yesterday?
pm24_change <- pm24 |>
  arrange(area_id, date) |>              # 1. the order must be by date
  mutate(change = pm25 - lag(pm25), .by = area_id)   # 2. within each area

pm24_change |>
  slice_max(change, n = 3) |>
  select(date, area_id, pm25, change)
# THEORY: Two things to get right: ARRANGE by date first (lag() takes the
#   row before, whatever it is), and .by = area_id (the first day of
#   Si Phum must not use the last day of Mueang Na as "yesterday").
#   15 March 2024: three areas jumped by 65-80 in one day.


# --- 3.8 Consecutive identifiers: runs of bad days ----------------------------------------
#   https://r4ds.hadley.nz/numbers.html#consecutive-identifiers
# consecutive_id() gives a new number each time the value changes:
x <- c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE)
consecutive_id(x)       # 1 1 2 3 3 3

# Real data: the longest run of days in a row above the standard.
pm24 |>
  arrange(area_id, date) |>
  mutate(
    above = pm25 > 37.5,
    run   = consecutive_id(above),
    .by = area_id
  ) |>
  filter(above) |>
  summarize(start = min(date), end = max(date), days = n(),
            .by = c(area_id, run)) |>
  slice_max(days, n = 1, by = area_id)
# Chang Phueak: 48 days in a row, from late March to 9 May.
# Suthep has two runs of the same length (17 days): slice_max() keeps ties.

# TRY: Do the same for "affects health" (above 75). Which area had the
#      longest run, and how many days?


# --- 3.9 Numeric summaries ------------------------------------------------------------------
#   https://r4ds.hadley.nz/numbers.html#numeric-summaries
# Center: mean or median?
pm |>
  summarize(
    mean   = mean(pm25, na.rm = TRUE),
    median = median(pm25, na.rm = TRUE),
    .by = area_id
  )
# THEORY: The mean is always higher than the median here (book: Figure
#   13.2, the same for flight delays). PM2.5 is skewed to the right: a
#   few very bad days pull the mean up. Mueang Na: mean 61, median 36.
#   "A typical day" = median. "The total dose" = mean.
#   https://r4ds.hadley.nz/numbers.html#fig-mean-vs-median

# Quantiles and spread
pm24 |>
  summarize(
    q95 = quantile(pm25, 0.95, na.rm = TRUE),   # 5% of days are worse than this
    iqr = IQR(pm25, na.rm = TRUE),              # the height of the boxplot box
    sd  = sd(pm25, na.rm = TRUE),
    .by = area_id
  )
# THEORY: q95 tells about the WORST days, which matter most for health.
#   IQR is the spread of the middle 50% (Week 4, boxplots). sd is pulled
#   up by the extreme days, like the mean.

# TRY: For each year (all areas together), the median and the 95%
#      quantile. In which year were the worst days worst? Is it the same
#      year as the worst median?
