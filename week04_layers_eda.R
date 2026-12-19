# =============================================================================
# R for Data Analysis -- Week 4
# Layers of ggplot2 + Exploratory data analysis (EDA)
# Reading: R4DS 2e Ch 9 (Layers), Ch 10 (Exploratory data analysis)
#
# HOW TO USE THIS FILE
#   * Open your r-course project first, then open this file from the
#     Files pane (see Part 1 of Week 3).
#   * Put the cursor on a line and press Ctrl+Enter (Cmd+Enter on Mac)
#     to run that line or the whole statement it belongs to.
#   * Run the file top to bottom. Later sections need objects from
#     earlier sections.
#   * Lines marked "TRY:" are small exercises. Edit the code and run it.
#   * Lines marked "THEORY:" are where we stop and discuss the concept.
#   * As in Week 3, each idea starts with a small example from the book,
#     then we use it on real data: PM2.5 in Chiang Mai.
# =============================================================================


# -----------------------------------------------------------------------------
# 0. Setup
# -----------------------------------------------------------------------------

library(tidyverse)     # ggplot2 is part of it

# The clean PM2.5 file from Week 3. It is already in data/ if you did the
# Week 3 live coding. If not, download it first:
#   download.file(
#     "https://raw.githubusercontent.com/trasapong/R/main/data/cm_pm25_clean.csv",
#     destfile = "data/cm_pm25_clean.csv", mode = "wb"
#   )
pm <- read_csv("data/cm_pm25_clean.csv")
pm

# 2026 has only January-February so far. Keep the full years only.
pm <- pm |>
  filter(year <= 2025)

pm24 <- pm |>
  filter(year == 2024)

# Two datasets from the book that come with ggplot2:
mpg            # 234 cars: engine size (displ), highway mpg (hwy), class, ...
diamonds       # about 54,000 diamonds: carat, cut, color, price, ...


# -----------------------------------------------------------------------------
# PART 1. Layers (R4DS Ch 9)
# -----------------------------------------------------------------------------

# THEORY: In Week 1 we made plots with ggplot() + geom_point().
#   Today we see that every plot is built from the same parts (layers):
#     data + aesthetic mappings (aes) + geom + stat + position
#     + coordinate system + facets
#   You add the parts with "+". Change one part, get a different plot.


# --- 1.1 Aesthetic mappings ---------------------------------------------------
# An aesthetic is a visual property: x, y, color, shape, size, alpha.
# A MAPPING connects a column to an aesthetic, inside aes().
ggplot(mpg, aes(x = displ, y = hwy, color = class)) +
  geom_point()

ggplot(mpg, aes(x = displ, y = hwy, shape = class)) +
  geom_point()
# Read the warning: only 6 shapes at a time, so suv has no points.
# Figure 9.1 shows all the shapes R has:
#   https://r4ds.hadley.nz/layers.html#fig-shapes

# THEORY: Inside aes() = "depends on the data".
#   Outside aes() = "the same for every point" (a constant).
ggplot(mpg, aes(x = displ, y = hwy)) +
  geom_point(color = "blue")             # all points blue

ggplot(mpg, aes(x = displ, y = hwy)) +
  geom_point(aes(color = "blue"))        # a common mistake: why red?
# "blue" inside aes() is treated as DATA: a column whose every value is
# the text "blue". ggplot gives that one value the first default color.

# Real data: one line per area, in one plot.
ggplot(pm24, aes(x = date, y = pm25, color = area_id)) +
  geom_line()
# Six colored lines on top of each other: hard to read. Facets (1.3)
# fix this.

# TRY: Map size = pm25 in a geom_point() plot of pm24 (x = date,
#      y = pm25). Is it useful? Why is the same information shown twice?


# --- 1.2 Geometric objects (geoms) ----------------------------------------------
# Plots in the book (section 9.3): https://r4ds.hadley.nz/layers.html#sec-geometric-objects
# The same data, two geoms: points, or a smooth line through them.
ggplot(mpg, aes(x = displ, y = hwy)) +
  geom_point()

ggplot(mpg, aes(x = displ, y = hwy)) +
  geom_smooth()

# THEORY: Layers stack. Mappings in ggplot() are GLOBAL: every layer uses
#   them. Mappings inside a geom are LOCAL: only that layer uses them.
ggplot(mpg, aes(x = displ, y = hwy)) +
  geom_point(aes(color = class)) +       # color only for the points
  geom_smooth()                          # one line for all cars

# A layer can even use its OWN data. Highlight two-seater cars:
ggplot(mpg, aes(x = displ, y = hwy)) +
  geom_point() +
  geom_point(
    data = mpg |> filter(class == "2seater"),
    color = "red"
  )

# Real data: highlight the days with PM2.5 above 75 ("red" level of
# Thailand's air quality index) at Si Phum.
siphum24 <- pm24 |>
  filter(area_id == "si_phum")

ggplot(siphum24, aes(x = date, y = pm25)) +
  geom_line() +
  geom_point(
    data = siphum24 |> filter(pm25 > 75),
    color = "red"
  )

# Some geoms look at ONE variable, to show its distribution:
ggplot(siphum24, aes(x = pm25)) +
  geom_histogram(binwidth = 5)
# The warning "Removed 1 rows containing non-finite values": one day has
# no measurement (NA). ggplot drops it and tells you. Read it, then go on.

ggplot(siphum24, aes(x = pm25)) +
  geom_density()

# TRY: Add geom_smooth() to the Si Phum line plot. What does the smooth
#      line show that the daily line does not?


# --- 1.3 Facets ---------------------------------------------------------------------
# Plots in the book (section 9.4): https://r4ds.hadley.nz/layers.html#facets
# Facets split one plot into small plots, one per group.
ggplot(mpg, aes(x = displ, y = hwy)) +
  geom_point() +
  facet_wrap(~ cyl)                      # one panel per number of cylinders

ggplot(mpg, aes(x = displ, y = hwy)) +
  geom_point() +
  facet_grid(drv ~ cyl)                  # rows: drv, columns: cyl

# Real data: the six lines from 1.1, one panel per area.
ggplot(pm24, aes(x = date, y = pm25)) +
  geom_line() +
  facet_wrap(~ area_id)

# THEORY: Facets share the same axes, so you can compare panels.
#   scales = "free_y" gives each panel its own y axis: good to see each
#   shape, but you can no longer compare the heights by eye.

# TRY: Facet the 2024 plot by area with facet_wrap(~ area_id, ncol = 1).
#      Which layout is easier to compare: in a row, or in a column?


# --- 1.4 Statistical transformations (stats) ---------------------------------------
# Some geoms compute something before they draw.
# geom_bar() COUNTS the rows in each group -- the count is not in the data.
ggplot(diamonds, aes(x = cut)) +
  geom_bar()
# How it works, step by step: Figure 9.2
#   https://r4ds.hadley.nz/layers.html#fig-vis-stat-bar

# If you have already counted, use geom_col(): bar height = a column.
diamonds |>
  count(cut) |>
  ggplot(aes(x = cut, y = n)) +
  geom_col()

# Real data: put each day into an air quality level.
# The breaks are Thailand's PM2.5 levels (micrograms per cubic metre):
#   0-15 very good, 15-25 good, 25-37.5 moderate,
#   37.5-75 starts to affect health, above 75 affects health.
# cut() turns numbers into groups (more about factors in Week 7).
pm24 <- pm24 |>
  mutate(
    level = cut(
      pm25,
      breaks = c(0, 15, 25, 37.5, 75, Inf),
      labels = c("very good", "good", "moderate",
                 "starts to affect health", "affects health")
    )
  )
pm24 |> count(level)

ggplot(pm24, aes(y = level)) +             # y: long labels are easier to read
  geom_bar()
# NA is the days with no measurement.


# --- 1.5 Position adjustments -------------------------------------------------------
# Plots in the book (section 9.6): https://r4ds.hadley.nz/layers.html#position-adjustments
# Map fill to a second variable: the bars are STACKED.
ggplot(mpg, aes(x = drv, fill = class)) +
  geom_bar()

ggplot(mpg, aes(x = drv, fill = class)) +
  geom_bar(position = "fill")            # every bar to 100%: proportions

ggplot(mpg, aes(x = drv, fill = class)) +
  geom_bar(position = "dodge")           # side by side

# Real data: how many days at each level, per area?
pm24_levels <- pm24 |>
  filter(!is.na(level))

ggplot(pm24_levels, aes(y = area_id, fill = level)) +
  geom_bar(position = "fill")

# The official colors make this much easier to read
# (scale_fill_manual() is part of Week 5, Communication):
level_colors <- c(
  "very good"               = "deepskyblue",
  "good"                    = "green3",
  "moderate"                = "yellow",
  "starts to affect health" = "orange",
  "affects health"          = "red"
)
ggplot(pm24_levels, aes(y = area_id, fill = level)) +
  geom_bar(position = "fill") +
  scale_fill_manual(values = level_colors)

# Overplotting: many points on the same spot look like one point.
ggplot(mpg, aes(x = displ, y = hwy)) +
  geom_point(position = "jitter")        # move each point a little

# TRY: Make the same level plot with position = "dodge". Which question
#      does each version answer best: "fill" or "dodge"?


# --- 1.6 Putting layers together ----------------------------------------------------
# THEORY: The layered grammar of graphics. Every ggplot is:
#     ggplot(data = <DATA>) +
#       <GEOM>(mapping = aes(<MAPPINGS>), stat = <STAT>, position = <POSITION>) +
#       <COORDINATE_FUNCTION> +
#       <FACET_FUNCTION>
#   Section 9.8 and Figure 9.3:
#   https://r4ds.hadley.nz/layers.html#fig-visualization-grammar

# Each layer can have its own data and mapping. Here: colored bands for
# the air quality levels (layer 1), then the PM2.5 line on top (layer 2).
bands <- tribble(
  ~level,                     ~low, ~high,
  "very good",                   0,    15,
  "good",                       15,    25,
  "moderate",                   25,  37.5,
  "starts to affect health",  37.5,    75,
  "affects health",             75,   250
) |>
  mutate(level = factor(level, levels = level))   # keep this order in the legend

ggplot() +
  geom_rect(
    data = bands,
    aes(xmin = min(siphum24$date), xmax = max(siphum24$date),
        ymin = low, ymax = high, fill = level),
    alpha = 0.3
  ) +
  geom_line(data = siphum24, aes(x = date, y = pm25)) +
  scale_fill_manual(values = level_colors)

# THEORY: The ORDER of layers matters: later layers are drawn on top.
#   Swap the two layers and the line disappears behind the bands.

# TRY: Make the same plot for chang_khoeng (Mae Chaem).


# -----------------------------------------------------------------------------
# PART 2. Exploratory data analysis (R4DS Ch 10)
# -----------------------------------------------------------------------------

# THEORY: EDA is a cycle, not a fixed recipe:
#   1. Ask a question about the data.
#   2. Answer it with a plot or a summary.
#   3. Use what you learn to ask a better question.
#   Two kinds of questions are always useful:
#     VARIATION: how do the values of ONE variable vary?
#     COVARIATION: how do TWO variables vary together?


# --- 2.1 Variation: typical values -----------------------------------------------
ggplot(diamonds, aes(x = carat)) +
  geom_histogram(binwidth = 0.5)

smaller <- diamonds |>
  filter(carat < 3)

ggplot(smaller, aes(x = carat)) +
  geom_histogram(binwidth = 0.01)
# Smaller bins show peaks at whole and "nice" carats (1, 1.5, 2).
# Questions: why? Why more diamonds just ABOVE these values than below?
#   https://r4ds.hadley.nz/EDA.html#typical-values

# Real data: all days, all areas, 2019-2025.
ggplot(pm, aes(x = pm25)) +
  geom_histogram(binwidth = 5)

# THEORY: The binwidth changes the story. Try 1, 5 and 25.
#   Too narrow: noise. Too wide: you lose the shape.

# Questions to ask from this histogram:
#   - What is a "typical" day? (where is the peak?)
#   - Why is it skewed to the right? (a few very bad days)
pm |>
  summarize(
    median = median(pm25, na.rm = TRUE),
    mean   = mean(pm25, na.rm = TRUE)
  )
# The mean is above the median because of the long right tail.

# TRY: Make one histogram per month with facet_wrap(~ month).
#      Which month looks different from the others?


# --- 2.2 Unusual values ----------------------------------------------------------
# In the book: the y (width) of diamonds. The histogram looks like one bar.
ggplot(diamonds, aes(x = y)) +
  geom_histogram(binwidth = 0.5)

# Zoom in on the y axis to see the rare values:
ggplot(diamonds, aes(x = y)) +
  geom_histogram(binwidth = 0.5) +
  coord_cartesian(ylim = c(0, 50))

diamonds |>
  filter(y < 3 | y > 20) |>
  select(price, x, y, z)
# A diamond with width 0 mm? Or 58.9 mm (bigger than a coin) for $12,210?
# These are data errors.
#   https://r4ds.hadley.nz/EDA.html#unusual-values

# THEORY: coord_cartesian(ylim = ...) ZOOMS: all data is still used.
#   ylim(...) alone REMOVES the data outside the limits first, so bars
#   can change or disappear. For zooming, use coord_cartesian().

# Real data: the highest days.
pm |>
  slice_max(pm25, n = 5)

ggplot(pm, aes(x = pm25)) +
  geom_histogram(binwidth = 5) +
  coord_cartesian(ylim = c(0, 30))
# THEORY: Unusual is not the same as wrong.
#   The diamond widths are impossible, so they are errors.
#   PM2.5 above 300 at Mueang Na in 2023 is possible: a very bad haze
#   season. Check before you remove anything. What to do with real
#   errors: next section.

# TRY: Which area and which month have the most days above 150?


# --- 2.3 Missing values -------------------------------------------------------------
#   https://r4ds.hadley.nz/EDA.html#sec-missing-values
# The diamond widths are errors. Do NOT delete the whole row (the other
# columns of that diamond are fine). Change only the bad value to NA:
diamonds2 <- diamonds |>
  mutate(y = if_else(y < 3 | y > 20, NA, y))

diamonds2 |>
  filter(is.na(y))

ggplot(diamonds2, aes(x = x, y = y)) +
  geom_point()
# Read the warning: ggplot2 tells you that it removed the 9 rows with NA.
# To hide the warning (only when you know why), use geom_point(na.rm = TRUE).

# Missing values can tell a story too. In the book: cancelled flights
# have no dep_time. Are they scheduled at different times of the day?
library(nycflights13)
flights |>
  mutate(
    cancelled = is.na(dep_time),
    sched_hour = sched_dep_time %/% 100,
    sched_min = sched_dep_time %% 100,
    sched_dep_time = sched_hour + (sched_min / 60)
  ) |>
  ggplot(aes(x = sched_dep_time)) +
  geom_freqpoly(aes(color = cancelled), binwidth = 1 / 4)
# Hard to compare: there are many more flights than cancelled flights.
# We fix this in section 2.4 (after_stat(density)).

# Real data: the PM2.5 file has missing days (Week 3). In which months?
pm |>
  filter(is.na(pm25)) |>
  ggplot(aes(x = factor(month))) +
  geom_bar()

# THEORY: The missing days are not spread evenly: most are in May,
#   and May is the cleanest month. If an area misses many May days, its
#   average looks WORSE than it really is. Before you compare groups,
#   check where the NAs are. How to fill them in (imputation): Week 7.

# TRY: Which area has the most missing days? Count is.na(pm25) by area_id.


# --- 2.4 Covariation: a categorical and a numerical variable ---------------------
# In the book: price by cut. One frequency polygon (a histogram drawn as
# a line) per cut:
ggplot(diamonds, aes(x = price)) +
  geom_freqpoly(aes(color = cut), binwidth = 500, linewidth = 0.75)
# The "Ideal" line is the highest only because there are MORE ideal
# diamonds. To compare the SHAPES, put the density on the y axis: the
# area under each line is 1, whatever the size of the group.
ggplot(diamonds, aes(x = price, y = after_stat(density))) +
  geom_freqpoly(aes(color = cut), binwidth = 500, linewidth = 0.75)

# The cancelled flights from 2.3, now comparable:
flights |>
  mutate(
    cancelled = is.na(dep_time),
    sched_dep_time = sched_dep_time %/% 100 + (sched_dep_time %% 100) / 60
  ) |>
  ggplot(aes(x = sched_dep_time, y = after_stat(density))) +
  geom_freqpoly(aes(color = cancelled), binwidth = 1 / 4)
# Cancelled flights are more often in the late afternoon and evening.

# In the book: highway mpg by car class.
ggplot(mpg, aes(x = class, y = hwy)) +
  geom_boxplot()

# The classes are in alphabetical order. Order them by the median:
ggplot(mpg, aes(x = fct_reorder(class, hwy, median), y = hwy)) +
  geom_boxplot()
# Long labels? Put the categories on the y axis:
ggplot(mpg, aes(x = hwy, y = fct_reorder(class, hwy, median))) +
  geom_boxplot()
#   https://r4ds.hadley.nz/EDA.html#sec-cat-num

# THEORY: How to read a boxplot:
#   the box is the middle 50% of the values (from the 25th to the 75th
#   percentile), the line in the box is the median, and the points are
#   unusual values (more than 1.5 box-lengths from the box).

# Real data: PM2.5 by area (2024).
ggplot(pm24, aes(x = pm25, y = fct_reorder(area_id, pm25, median, .na_rm = TRUE))) +
  geom_boxplot()

# And by month: month is a number, so make it a category first.
ggplot(pm24, aes(x = factor(month), y = pm25)) +
  geom_boxplot()

# TRY: Make the plot by month for ALL years (use pm, not pm24), and
#      facet by year. Is March or April the worst month every year?


# --- 2.5 Covariation: two categorical variables ---------------------------------
# In the book: diamonds by cut and color. The quick way: geom_count()
# draws a bigger point where there are more diamonds.
ggplot(diamonds, aes(x = cut, y = color)) +
  geom_count()

# Count first, then a tile plot: the color is easier to read than size.
diamonds |>
  count(color, cut) |>
  ggplot(aes(x = color, y = cut, fill = n)) +
  geom_tile()
#   https://r4ds.hadley.nz/EDA.html#two-categorical-variables

# Real data: how many days above the standard (37.5), by year and month?
# All areas together. One tile = one year-month.
pm |>
  summarize(
    days_above = sum(pm25 > 37.5, na.rm = TRUE),
    .by = c(year, month)
  ) |>
  ggplot(aes(x = factor(month), y = factor(year), fill = days_above)) +
  geom_tile()

# THEORY: A tile plot (heat map) shows a whole table at once. Your eye
#   finds the dark cells first: the worst year-months.
#   Careful: the number of areas is not the same every year (Week 3), so
#   counts from different years are not fully fair. Better: a proportion.

# TRY: Change days_above to the PROPORTION of measured days above 37.5:
#      mean(pm25 > 37.5, na.rm = TRUE). Does the picture change?


# --- 2.6 Covariation: two numerical variables ------------------------------------
#   https://r4ds.hadley.nz/EDA.html#two-numerical-variables
# In the book: price and carat of the smaller diamonds.
ggplot(smaller, aes(x = carat, y = price)) +
  geom_point()

# THEORY: OVERPLOTTING. 50,000 points hide each other: a black area with
#   10 points looks the same as a black area with 5,000 points. We lose
#   the most important thing: where MOST of the data is.

# Fix 1: transparent points. Darker = more points.
ggplot(smaller, aes(x = carat, y = price)) +
  geom_point(alpha = 1 / 100)

# Fix 2: cut the plot into small rectangles and COUNT the points in each
# (a 2D histogram). The color shows the count.
ggplot(smaller, aes(x = carat, y = price)) +
  geom_bin2d()

# The same with hexagons (needs the hexbin package once:
# install.packages("hexbin")):
ggplot(smaller, aes(x = carat, y = price)) +
  geom_hex()

# Fix 3: cut x into groups of 0.1 carat, then one boxplot per group.
ggplot(smaller, aes(x = carat, y = price)) +
  geom_boxplot(aes(group = cut_width(carat, 0.1)))

# Our PM2.5 scatter plots below have only about 150 points, so we do not
# need these fixes. You will need them for big data in your project.

# Real data: is PM2.5 on the same day similar in two areas?
# We need one column per area: pivot_wider() from Week 3!
pm24_wide <- pm24 |>
  pivot_wider(id_cols = date, names_from = area_id, values_from = pm25)

# Two areas in Mueang Chiang Mai, close to each other:
ggplot(pm24_wide, aes(x = chang_phueak, y = si_phum)) +
  geom_point() +
  geom_abline(color = "red")             # the line y = x

# Mueang Chiang Mai and Mae Chaem, far apart:
ggplot(pm24_wide, aes(x = chang_phueak, y = chang_khoeng)) +
  geom_point() +
  geom_abline(color = "red")

# THEORY: Two different questions:
#   1. Do the two areas go UP and DOWN together? Look at how close the
#      points are to SOME straight line.
#   2. Do they have the SAME level? Look at how close the points are to
#      the red line y = x.
#   Si Phum vs Chang Phueak: yes and yes (points on the red line).
#   Mae Chaem vs Chang Phueak: yes and no -- the points still follow a
#   line, but mostly BELOW the red line: same bad days, lower values.
#   Covariation is not causation: areas move together because they share
#   the same weather and the same smoke.

# TRY: Which pair of areas is the most similar? Try a few pairs.
#      Then check with numbers: cor(pm24_wide$chang_phueak,
#      pm24_wide$si_phum, use = "complete.obs")


# --- 2.7 Patterns and models ---------------------------------------------------------
#   https://r4ds.hadley.nz/EDA.html#patterns-and-models
# THEORY: When you see a pattern, ask: Is it chance? How strong is it?
#   Does another variable explain it? A MODEL helps with the last
#   question: it takes out a strong pattern, so a weaker one shows.
#   We learn models properly in Weeks 12-13. Today: only the idea.

# The puzzle in the book: worse cuts cost MORE on average.
ggplot(diamonds, aes(x = cut, y = price)) +
  geom_boxplot()
# Why? Bigger diamonds (more carat) are often cut worse, and size drives
# price. We must take carat out first.

library(broom)   # comes with the tidyverse, but is not loaded by it

diamonds_log <- diamonds |>
  mutate(
    log_price = log(price),
    log_carat = log(carat)
  )

# A linear model: log_price as a straight line of log_carat.
diamonds_fit <- lm(log_price ~ log_carat, data = diamonds_log)

# augment() adds the model's columns to the data. .resid (residual) is
# the actual value minus what the model predicts from carat alone.
diamonds_aug <- augment(diamonds_fit, data = diamonds_log) |>
  mutate(.resid = exp(.resid))   # back from log: 1.2 = 20% above the model
diamonds_aug |>
  select(carat, cut, price, .fitted, .resid)

# carat is taken out: no pattern left between carat and the residual.
ggplot(diamonds_aug, aes(x = carat, y = .resid)) +
  geom_point(alpha = 1 / 100)

# NOW compare the cuts: for the SAME size, better cuts cost more.
ggplot(diamonds_aug, aes(x = cut, y = .resid)) +
  geom_boxplot()
# Note: the book fits the same model with the tidymodels package
# (linear_reg() |> fit()). The result is the same. We use lm() here.

# Real data: which year was worse than USUAL? March is bad every year,
# so a bad March tells us little. Take the month pattern out first.
pm_log <- pm |>
  filter(!is.na(pm25)) |>
  mutate(log_pm25 = log(pm25))

pm_fit <- lm(log_pm25 ~ factor(month), data = pm_log)

pm_aug <- augment(pm_fit, data = pm_log) |>
  mutate(.resid = exp(.resid))

ggplot(pm_aug, aes(x = factor(year), y = .resid)) +
  geom_boxplot() +
  geom_hline(yintercept = 1, color = "red")

# THEORY: A residual of 1 = a normal day for that month. Above the red
#   line = worse than usual for the season. 2023 is clearly above;
#   2022 is below. This is fairer than comparing raw values, because
#   the missing days (section 2.3) are not in the same months every year.

# TRY: Make the same residual boxplot by area_id instead of year.
#      Which area is worse than usual for its month?


# =============================================================================
# End of live coding. Restart R (Ctrl+Shift+F10) and run this file again
# from the top: it should work without errors.
# Next: open assignment04.qmd.
# =============================================================================
