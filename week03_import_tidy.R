# =============================================================================
# R for Data Analysis -- Week 3
# Projects + Data import + Tidy data
# Reading: R4DS 2e Ch 6 (Workflow: scripts and projects), Ch 7 (Data
#          import), Ch 5 (Data tidying)
#
# HOW TO USE THIS FILE
#   * Open this file INSIDE your RStudio Project. No project yet? Do the
#     mouse steps in Part 1 FIRST, then save this file into the project
#     folder and open it from the Files pane.
#   * Put the cursor on a line and press Ctrl+Enter (Cmd+Enter on Mac)
#     to run that line or the whole statement it belongs to.
#   * Run the file top to bottom. Later sections need objects from
#     earlier sections.
#   * Lines marked "TRY:" are small exercises. Edit the code and run it.
#   * Lines marked "THEORY:" are where we stop and discuss the concept.
#   * Parts 2 and 3 download small files, so you need internet.
# =============================================================================


# -----------------------------------------------------------------------------
# 0. Setup
# -----------------------------------------------------------------------------

library(tidyverse)     # readr (import) and tidyr (pivot) are part of it


# -----------------------------------------------------------------------------
# PART 1. Scripts and RStudio Projects (R4DS Ch 6)
# Do this part with the mouse first, then run the code below.
# -----------------------------------------------------------------------------

# THEORY: Where does R look for files?
#   R reads and writes files relative to the "working directory".
#   If every student has a different working directory, the same code
#   works on one computer and fails on another. An RStudio Project fixes
#   this: when you open the .Rproj file, the working directory is set to
#   the project folder, on every computer.

# TODAY (once, with the mouse, before you open this file):
#   1. Create the project. Choose ONE:
#      a. A new, empty folder:
#         File > New Project > New Directory > New Project
#         Name it "r-course" and choose where to keep it.
#         See Figure 6.3: https://r4ds.hadley.nz/workflow-scripts.html#fig-new-project
#      b. You already keep this course's files in a folder:
#         File > New Project > Existing Directory, and pick that folder.
#         Your old files stay where they are.
#      RStudio restarts and opens the project for you. The top right of
#      RStudio now shows "r-course". The folder holds r-course.Rproj
#      (plus a hidden .Rproj.user folder you can ignore).
#   2. Files pane (bottom right) > New Folder: create data and output
#      (or run the two dir.create() lines below).
#   3. Download this script from GitHub and save it into the project
#      folder. Opened it from Downloads already? File > Save As... and
#      save it into the project folder.
#
# NEXT TIME (every class):
#   4. Open the project FIRST, then open the week's script. Either:
#      - double-click r-course.Rproj in the project folder
#        (File Explorer on Windows, Finder on Mac), or
#      - in RStudio, click the project menu at the top right and
#        choose r-course.

getwd()                       # should end with .../r-course

dir.create("data", showWarnings = FALSE)    # no warning if it exists
dir.create("output", showWarnings = FALSE)
list.files()                  # what is in the project folder?

# THEORY: Absolute vs relative paths.
#   Absolute: "C:/Users/ann/Desktop/r-course/data/sales.csv"
#             works only on Ann's computer.
#   Relative: "data/sales.csv"
#             works on any computer that opens the project.
#   Never use setwd() in a script you share. Use a Project instead.
#   Use "/" in paths, even on Windows ("\" is an escape character in R).

# THEORY: The script is the real record, not the environment.
#   Tools > Global Options > General:
#     * untick "Restore .RData into workspace at startup"
#     * set "Save workspace to .RData on exit" to "Never"
#   Then restart R often: Session > Restart R (Ctrl+Shift+F10).
#   If your script still runs top to bottom after a restart, it is
#   reproducible. This is also how your assignments are checked.
#   See Figure 6.2: https://r4ds.hadley.nz/workflow-scripts.html#fig-blank-slate

# File names: no spaces, lower case, numbers first to keep the order.
#   good: 01-import.R  02-tidy.R   bad: "my script FINAL (2).R"


# -----------------------------------------------------------------------------
# PART 2. Data import with readr (R4DS Ch 7)
# -----------------------------------------------------------------------------

# --- 2.1 Read a CSV file --------------------------------------------------
# read_csv() can read from a URL or from a path. This is the file used
# in the book.
students <- read_csv("https://pos.it/r4ds-students-csv")
students
# The same data as a table in the book, Table 7.1:
#   https://r4ds.hadley.nz/data-import.html#tbl-students-table

# Read the message: readr GUESSES each column type from the first 1000
# rows and tells you what it guessed. Check it every time.

# Save a local copy into the project, then read it from disk.
# From now on the code does not need the internet.
write_csv(students, "data/students.csv")
students <- read_csv("data/students.csv")


# --- 2.2 Missing values that are not NA ------------------------------------
# Look at favourite.food: one value is the text "N/A". To R this is
# just a word, not a missing value.
students |> filter(is.na(favourite.food))       # 0 rows: not missing yet

?read_csv # see default value of na

students <- read_csv("data/students.csv", na = c("N/A", "", "NA"))
students |> filter(is.na(favourite.food))       # now it is NA

# Why list "" and "NA" too? They are the default of na. When you give
# na yourself, you REPLACE the default, so list every marker you need.

# TRY: age was read as <chr>, not a number. Which value causes this?


# --- 2.3 Non-syntactic column names -----------------------------------------
# THEORY: "Student ID" has a space. A name like this is non-syntactic:
#   to use it in code, wrap it in backticks `...`.
#   Python/pandas lets you write df["Student ID"]; in dplyr you write
#   `Student ID` without quotes.
students |> select(`Student ID`, `Full Name`)

students <- students |>
  rename(
    student_id = `Student ID`,
    full_name  = `Full Name`,
    fav_food   = favourite.food,
    meal_plan  = mealPlan,
    age        = AGE
  )
students

# (janitor::clean_names() does all of this in one step. Install janitor
#  if you want to try it: install.packages("janitor").)


# --- 2.4 Fix the column types ------------------------------------------------
glimpse(students)

# meal_plan has only a few possible values -> factor (more in Ch 16)
# age is <chr> because one row says "five" -> fix it, then make it a number
students <- students |>
  mutate(
    meal_plan = factor(meal_plan),
    age = parse_number(if_else(age == "five", "5", age))
  )
students
glimpse(students)

# parse_number() keeps the first number it finds in a text:
parse_number(c("$1,200", "45%", "around 30 years"))


# --- 2.5 Tell readr the types yourself ---------------------------------------
# For small tests you can type the CSV directly. I() means "this text
# IS the data, not a file name". (Same example as the book, Ch 7.)
simple_csv <- I("
x
10
.
20
30
")
read_csv(simple_csv)
# readr guessed <chr> because of the ".".

# THEORY: Guessing is fine for exploring. For code you run every week,
#   state the types with col_types. Then a bad value becomes NA plus a
#   warning, instead of silently changing the whole column type.
df <- read_csv(simple_csv, col_types = list(x = col_double()))
problems(df)                  # row and value that could not be parsed

# Better: tell readr what "missing" looks like in this file
read_csv(simple_csv, na = ".") # fine here: no "" or "NA" in this data

# Other useful arguments when a file is messy:
read_csv(
  I("The first line is a note from the system
date,amount
2026-12-01,500
2026-12-02,750"),
  skip = 1                    # skip lines at the top
)

read_csv(
  I("1,2,3
4,5,6"),
  col_names = c("a", "b", "c")    # the file has no header row
)


# --- 2.6 A real file from the web: PM2.5 in Chiang Mai -------------------------
# Daily PM2.5 (micrograms per cubic metre), January-May, 2019-2026, for
# several sub-districts of Chiang Mai.
# Source: Chiang Mai Provincial Office, Open Government Data of Thailand
#         (data.go.th, "ค่าฝุ่น PM 2.5"; original data from GISTDA).
# The file below is EXACTLY as downloaded from the government site.

download.file(
  "https://raw.githubusercontent.com/trasapong/R/main/data/cm_pm25_raw.csv",
  destfile = "data/cm_pm25_raw.csv",
  mode = "wb"                   # copy the bytes exactly (needed on Windows)
)
pm_raw <- read_csv("data/cm_pm25_raw.csv")
pm_raw

# THEORY: read_csv() already fixed two problems for you:
#   1. The file starts with an invisible "BOM" (3 bytes that tell Excel
#      the file is UTF-8). Without the fix, the first column name would
#      look right on screen but your code could not find it.
#   2. Numbers are written with spaces around them, " 26.0 ". readr
#      trims the spaces, so the value column is a number <dbl>.
#   The column names are Thai: they work, but need backticks, like
#   `Student ID` above.
names(pm_raw)

# Be a data detective: what is still wrong with this file?
# Use only what you know from Week 2.
pm_raw |> count(`ปี`)                       # 1. what kind of years?
pm_raw |> count(`เดือน`)                    # 2. how are months written?
pm_raw |> count(`พื้นที่`, `ปี`)              # 3. same areas every year?
pm_raw |> filter(is.na(`ค่า`))              # 4. missing values
pm_raw |>                                   # 5. same area, same day twice?
  count(`ปี`, `เดือน`, `วัน`, `พื้นที่`) |>
  filter(n > 1)

# THEORY: What we found
#   1. Years are Buddhist Era (2562 = 2019).
#   2. Months are Thai words, and there is no real date (YYYY-MM-DD) column.
#   3. Areas are not the same every year. Some start later (Hang Dong
#      from 2566), and in Chiang Dao the file has Mae Na in 2565 only
#      and Mueang Na from 2566 (the source does not say why).
#   4. 219 days have no value.
#   5. 29 March 2020 appears twice, and February 2020 has only 28 days,
#      although 2020 is a leap year. The first "29 March" is almost
#      certainly 29 February typed in the wrong month.
#   We need tools for text, dates and missing values (Weeks 7-8) to fix
#   these, so today we use a version that is already cleaned. The code
#   that cleaned it is prepare_pm_data.R in the course GitHub repo:
#   have a look if you are curious; you will write code like it later.

download.file(
  "https://raw.githubusercontent.com/trasapong/R/main/data/cm_pm25_clean.csv",
  destfile = "data/cm_pm25_clean.csv",
  mode = "wb"
)
pm <- read_csv("data/cm_pm25_clean.csv")
glimpse(pm)
# date is a real <date>, years are CE, area_id is a short English id,
# and there is exactly one row per area per day.


# --- 2.7 Writing files ------------------------------------------------------
write_csv(students, "output/students-clean.csv")
read_csv("output/students-clean.csv") |> glimpse()
# meal_plan came back as <chr>: a CSV is plain text and forgets types.

write_rds(students, "output/students-clean.rds")
read_rds("output/students-clean.rds") |> glimpse()
# .rds keeps R types (factor, date, ...), but only R can read it.
# Use CSV to share with other programs, .rds between R scripts.


# -----------------------------------------------------------------------------
# PART 3. Tidy data (R4DS Ch 5)
# -----------------------------------------------------------------------------

# THEORY: Three rules of tidy data.
#   1. Each variable is a column.
#   2. Each observation is a row.
#   3. Each value is a cell.
#   dplyr and ggplot2 expect this shape. Data from Excel and reports is
#   often NOT tidy, because it is laid out for people to read.
#   (Similar to "long format" in pandas; databases follow the same idea.)
#   See Figure 5.1: https://r4ds.hadley.nz/data-tidy.html#fig-tidy-structure

# The same data in three layouts (they come with tidyr):
table1                        # tidy
table2                        # one column holds two different variables
table3                        # one cell holds two values

# With tidy data, everything we learned in Week 2 just works:
table1 |>
  mutate(rate = cases / population * 10000)

table1 |>
  summarize(total_cases = sum(cases), .by = year)

# Our PM2.5 data is tidy too: each row is one area on one day.
pm


# --- 3.1 pivot_longer(): columns -> rows ------------------------------------
# Start small: the example from the book, section 5.3.2. Three patients
# (A, B, C), each with two blood pressure measurements (bp1, bp2).
# tribble() makes a small tibble that you type row by row.
df <- tribble(
  ~id,  ~bp1, ~bp2,
   "A",  100,  120,
   "B",  140,  115,
   "C",  120,  125
)
df

# THEORY: The column NAMES bp1, bp2 are values of a variable
#   ("measurement"). The cells are values of another variable ("value").
#   pivot_longer() moves them into two columns.
#   In pandas this is melt().
df |>
  pivot_longer(
    cols = bp1:bp2,             # which columns to pivot (same as select())
    names_to = "measurement",   # new column for the old column names
    values_to = "value"         # new column for the cell values
  )

# THEORY: How it works, step by step (look at the figures with the output):
#   1. id was already a variable: each id is repeated once per pivoted
#      column (2 times).
#      Figure 5.3: https://r4ds.hadley.nz/data-tidy.html#fig-pivot-variables
#   2. The column names bp1, bp2 become values in "measurement",
#      repeated once per row of df (3 times).
#      Figure 5.4: https://r4ds.hadley.nz/data-tidy.html#fig-pivot-names
#   3. The cell values are not repeated: they are unwound row by row
#      into "value".
#      Figure 5.5: https://r4ds.hadley.nz/data-tidy.html#fig-pivot-values
#   3 rows x 2 columns -> 6 rows.

# Now the same idea on real data.
# billboard: songs in the Billboard Top 100 in 2000.
# wk1 ... wk76 = rank in week 1 ... week 76 after the song entered.
billboard

# Here the column NAMES wk1, wk2, ... are values of "week", and the
# cells are values of "rank".
billboard_longer <- billboard |>
  pivot_longer(
    cols = starts_with("wk"),   # which columns to pivot (same as select())
    names_to = "week",          # new column for the old column names
    values_to = "rank",         # new column for the cell values
    values_drop_na = TRUE       # a song that left the chart has NA: drop
  )
billboard_longer

# Look at the size: 317 rows before, about 5,300 rows after.

# week is text like "wk1". Make it a number:
billboard_longer <- billboard_longer |>
  mutate(week = parse_number(week))
billboard_longer

# Now it is easy to plot (Week 1) and summarise (Week 2):
billboard_longer |>
  ggplot(aes(x = week, y = rank, group = track)) +
  geom_line(alpha = 0.25) +
  scale_y_reverse()             # rank 1 at the top
# Compare with Figure 5.2: https://r4ds.hadley.nz/data-tidy.html#fig-billboard-ranks

# TRY: How many weeks did each song stay on the chart?
#      Show the 5 songs that stayed the longest.

# --- 3.2 Many variables in the column names -----------------------------------
# who2: tuberculosis cases from the WHO.
# A name like "sp_m_014" holds three variables:
#   diagnosis method (sp), gender (m), age group (014 = 0-14 years)
# See Figure 5.6: https://r4ds.hadley.nz/data-tidy.html#fig-pivot-multiple-names
who2

who2 |>
  pivot_longer(
    cols = !(country:year),
    names_to = c("diagnosis", "gender", "age"),
    names_sep = "_",            # split the name at "_"
    values_to = "count"
  )

# Not today: sometimes part of a column name is a VARIABLE NAME and part
# is a value (x_1, y_1, x_2, y_2). names_to = c(".value", "num") handles
# that. If you are curious, see section 5.3.4 and Figure 5.7:
#   https://r4ds.hadley.nz/data-tidy.html#fig-pivot-names-and-values


# --- 3.3 pivot_wider(): rows -> columns ----------------------------------------
# THEORY: The opposite of pivot_longer(). Long data is good for computing,
#   but hard to read: to see one patient (or one day), your eyes must jump
#   over several rows. pivot_wider() makes ONE row per patient and ONE
#   column per measurement. In pandas this is pivot().

# Start small: the example from the book, section 5.4.1 (no figure).
#   https://r4ds.hadley.nz/data-tidy.html#how-does-pivot_wider-work
# Now the data is long: one row per patient per measurement.
df <- tribble(
  ~id, ~measurement, ~value,
  "A",        "bp1",    100,
  "B",        "bp1",    140,
  "B",        "bp2",    115,
  "A",        "bp2",    120,
  "A",        "bp3",    105
)
df

df |>
  pivot_wider(
    names_from = measurement,   # new column names come from here
    values_from = value         # cell values come from here
  )

# THEORY: How it works, step by step:
#   1. The new COLUMNS are the distinct values of names_from:
df |> distinct(measurement) |> pull()
#   2. The new ROWS are the distinct values of the other columns (id_cols),
#      here just id:
df |> select(!measurement & !value) |> distinct()
#   3. Each value goes into its cell. A cell with no value gets NA:
#      patient B has no bp3.
#   This is Figure 5.5 in reverse.

# Now the same idea on real data: PM2.5 in Chiang Mai.
# Our PM2.5 data is long: one row per area per day. For a report, people
# want ONE row per day and ONE column per area.
pm24 <- pm |>
  filter(year == 2024)
pm24                            # 152 days x 6 areas = 912 rows

# First try: (incorrect!)
pm24 |>
  pivot_wider(
    names_from = area_id,       # new column names come from here
    values_from = pm25          # cell values come from here
  )
# Not one row per day! Count the rows and look at all the NA.

# THEORY: pivot_wider() keeps one row for every unique combination of
#   the columns you did NOT name in names_from / values_from
#   (step 2 above).
#   tambon and amphoe are different for each area, so every area still
#   gets its own rows. Fix: say which columns identify a row (id_cols).
pm24_wide <- pm24 |>
  pivot_wider(
    id_cols = date,             # one row per date
    names_from = area_id,
    values_from = pm25
  )
pm24_wide                       # 152 rows, one column per area

# The few NA cells left are real missing days in the source data.
pm24_wide |> filter(if_any(everything(), is.na))

# A small table for a report: average PM2.5 by month and area.
pm24 |>
  summarize(avg_pm25 = round(mean(pm25, na.rm = TRUE), 1),
            .by = c(month, area_id)) |>
  pivot_wider(names_from = area_id, values_from = avg_pm25)

# THEORY: Long for computing, wide for reading.
#   Keep data long while you filter, summarise and plot. Make it wide at
#   the end, when a person needs to read a table.


# --- 3.4 pivot_wider() when values are not unique -------------------------------
# Start small again (also from section 5.4.1): patient A has TWO values
# for bp1.
df_dup <- tribble(
  ~id, ~measurement, ~value,
  "A",        "bp1",    100,
  "A",        "bp1",    102,
  "A",        "bp2",    120,
  "B",        "bp1",    140,
  "B",        "bp2",    115
)

df_dup |>
  pivot_wider(names_from = measurement, values_from = value)
# Warning! The cell (A, bp1) would need two values, so the column
# becomes a list-column <list> that holds both.

# Find the duplicates (the warning prints this kind of code for you):
df_dup |>
  summarize(n = n(), .by = c(id, measurement)) |>
  filter(n > 1)

# Now real data. Remember the data detective in 2.6: in the RAW file, 29 March 2020
# (B.E. 2563) appears twice for some areas. What does pivot_wider() do
# with that? Let's try on the raw file.
raw_2563 <- pm_raw |>
  filter(`ปี` == 2563) |>
  select(`เดือน`, `วัน`, `พื้นที่`, `ค่า`)

raw_2563

raw_2563 |>
  pivot_wider(names_from = `พื้นที่`, values_from = `ค่า`)

# THEORY: Read the warning. One cell (one day, one area) should hold
#   ONE value, but some cells get two. pivot_wider() does not choose for
#   you: it keeps both in a list-column <list>, and warns.
#   (Same warning as df_dup above.)
#   The warning even prints dplyr code to find the duplicates:
raw_2563 |>
  summarize(n = n(), .by = c(`เดือน`, `วัน`, `พื้นที่`)) |>
  filter(n > 1)

# The warning also suggests values_fn, a function that turns the
# several values into one. For example, the mean:
raw_2563 |>
  filter(`เดือน` == "มีนาคม", `วัน` == 29)

raw_2563 |>
  pivot_wider(
    names_from = `พื้นที่`,
    values_from = `ค่า`,
    values_fn = mean
  ) |>
  filter(`เดือน` == "มีนาคม", `วัน` == 29)
# (Why is ต.ช้างเผือก NA? One of its two values is NA -- remember
#  mean() and NA from Week 2.)

# THEORY: No warning, no list-column -- but is it RIGHT?
#   The two values are not two measurements of the same day. One of
#   them is 29 February typed in the wrong month. The mean of two
#   different days is a number that never happened, and 29 February is
#   still missing. values_fn = mean (or sum) is correct only when the
#   duplicates really are several measurements of the same thing.
#   Here the right fix is to correct the data first, which is what the
#   clean file does:
pm |>
  filter(date %in% as.Date(c("2020-02-29", "2020-03-29"))) |>
  select(date, area_id, pm25)

# Rule of thumb: when pivot_wider() warns about duplicates, find out
# WHY they exist before you choose values_fn.


# --- 3.5 And back again: wide -> long ----------------------------------------
# Imagine someone sends you pm24_wide as an Excel file. To plot it or
# summarise it with dplyr, make it long first.
pm24_wide
pm24_long <- pm24_wide |>
  pivot_longer(
    cols = !date,
    names_to = "area_id",
    values_to = "pm25"
  )
pm24_long                       # 912 rows again

# Thailand's 24-hour PM2.5 standard is 37.5 micrograms per cubic metre.
ggplot(pm24_long, aes(x = date, y = pm25)) +
  geom_line() +
  geom_hline(yintercept = 37.5, colour = "red", linetype = "dashed") +
  facet_wrap(~ area_id) +
  labs(x = NULL, y = "PM2.5 (µg/m³)", title = "Chiang Mai, Jan-May 2024")

# How many days were above the standard in each area?
pm24_long |>
  summarize(
    days_above = sum(pm25 > 37.5, na.rm = TRUE),
    days_measured = sum(!is.na(pm25)),
    .by = area_id
  ) |>
  arrange(desc(days_above))

# TRY: Make a table with one row per area and one column per month
#      (1 to 5) that shows the number of days above 37.5.
#      Which month was the worst?

# TRY: Make pm22_wide for 2022 in the same way. Which areas have a
#      column? Compare with 2024 and explain the difference.


# --- 3.6 Extra practice: a sales file from Excel -------------------------------
# One column per region, the way people often type data in Excel.
sales_wide <- read_csv(
  "https://raw.githubusercontent.com/trasapong/R/main/nottidy.csv"
)
sales_wide

# TRY: 1. Make it long: columns store, region, sales.
#      2. Which store sells the most in each region?
#      3. Make a table with one row per region and one column per store.


# =============================================================================
# End of live coding.
# Next: open assignment03.qmd, answer the questions, render, and publish
# to Posit Connect Cloud (Assignment 3).
# =============================================================================
