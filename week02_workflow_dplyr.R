# =============================================================================
# R for Data Analysis -- Week 2
# Workflow basics + Data transformation with dplyr
# Reading: R4DS 2e Ch 2 (Workflow: basics), Ch 3 (Data transformation),
#          Ch 4 (Workflow: code style), Ch 27.2-27.3 (base R subsetting)
#
# HOW TO USE THIS FILE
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

# Run these once per computer (remove the # to run). You do not need
# to run them again next week.
# install.packages("tidyverse")
# install.packages("nycflights13")

library(tidyverse)     # loads dplyr, ggplot2, tidyr, readr, ...
library(nycflights13)  # data: all flights that left New York City in 2013

# The startup message lists "Conflicts", for example dplyr::filter()
# masks stats::filter(). The package loaded LAST wins. To call a
# specific one, write package::function(), e.g. stats::filter().


# -----------------------------------------------------------------------------
# PART 1. R basics, fast track (R4DS Ch 2)
# You already know programming, so we focus on how R DIFFERS from
# C++ / Java / Python.
# -----------------------------------------------------------------------------

# --- 1.1 Assignment --------------------------------------------------------
x <- 3 * 4      # "<-" is the assignment operator (shortcut: Alt + -)
x               # typing a name prints its value

# "=" also works for assignment, but by convention we use "<-" for
# assignment and "=" only for function arguments, e.g. mean(x = y).

# Names are case sensitive and use snake_case by convention.
this_is_a_long_name <- 2.5
# This_is_a_long_name   # Error: object not found (capital T)


# --- 1.2 Everything is a vector -------------------------------------------
# THEORY: R has no scalar type. A single number is a vector of length 1.
#   The basic data structure is the "atomic vector": every element has
#   the same type (logical, integer, double, character).
length(x)       # 1

primes <- c(2, 3, 5, 7, 11, 13)   # c() = "combine" into a vector
primes
length(primes)

# Vectorised arithmetic: no loop needed. The operation is applied
# to every element.
primes * 2
primes - 1
primes > 5      # result is a logical vector

# THEORY: Recycling. If two vectors have different lengths, R repeats
#   the shorter one. Useful but can hide bugs.
c(1, 2, 3, 4) + c(10, 20)        # 11 22 13 24
c(1, 2, 3)    + c(10, 20)        # works, but warns: lengths not multiple

# Types and coercion
typeof(primes)          # "double"  (numbers are double by default)
typeof(5L)              # "integer" (L suffix = integer)
typeof("hello")         # "character"
typeof(TRUE)            # "logical"

# THEORY: Implicit coercion. Mixing types in c() converts everything
#   to the most flexible type: logical < integer < double < character.
c(1, "a", TRUE)         # all become character
c(1, TRUE, FALSE)       # TRUE -> 1, FALSE -> 0
sum(primes > 5)         # counting TRUEs is a very common trick


# --- 1.3 Indexing starts at 1 ---------------------------------------------
primes[1]               # first element (not primes[0])
primes[c(1, 3)]         # several elements at once
primes[-1]              # NEGATIVE index = drop. NOT "last element"
                        # as in Python!
primes[primes > 5]      # logical indexing: keep where TRUE
primes[length(primes)]  # the last element

# TRY: get all primes that are between 3 and 11 (inclusive)
# primes[ ... ]


# --- 1.4 Missing values: NA -----------------------------------------------
# THEORY: NA means "unknown value". It is NOT the same as NULL in
#   Java/C++ or None in Python. Almost any operation with an unknown
#   gives an unknown (this is called "three-valued logic"). Full
#   treatment in Ch 12 and Ch 18; we only need the basics today.
NA + 10
NA > 5
NA == NA                # NA, not TRUE! (two unknowns may differ)

scores <- c(80, NA, 95, 70)
mean(scores)            # NA
mean(scores, na.rm = TRUE)   # remove NAs first
is.na(scores)           # the ONLY correct way to test for NA
# scores == NA          # wrong: always returns NA


# --- 1.5 Calling functions & getting help ----------------------------------
seq(from = 1, to = 10, by = 2)  # named arguments
seq(1, 10, 2)                   # positional arguments (same result)
seq(1, 10, length.out = 4)      # skip an argument by naming the next

?seq                    # open the help page (or press F1 on a function)

# TRY: use rep() to make the vector 1 1 1 2 2 2. Check ?rep.


# --- 1.6 The pipe |> ------------------------------------------------------
# THEORY: x |> f(y) is exactly the same as f(x, y).
#   The pipe passes the LEFT side as the FIRST argument of the right
#   side. Read "|>" as "then". You will see the older %>% (magrittr)
#   in older code and on Stack Overflow; for our purposes it works the
#   same. Shortcut: Ctrl+Shift+M (turn on "Use native pipe operator"
#   in Tools > Global Options > Code).
round(sqrt(sum(primes)), 2)               # nested: read inside-out
primes |> sum() |> sqrt() |> round(2)     # piped:  read left-to-right


# -----------------------------------------------------------------------------
# PART 2. Data frames & base R subsetting (R4DS Ch 27.2-27.3)
# You will see this style in a lot of R code on the internet, so you
# must be able to read it, even though we will mostly use dplyr.
# -----------------------------------------------------------------------------

# THEORY: A data frame is a LIST of columns. Every column is a vector,
#   all of the same length. One row = one observation,
#   one column = one variable. (This "tidy data" idea comes in Ch 5.)
#   A tibble is the tidyverse version of a data frame: it prints
#   nicer and is stricter.

df <- tibble(
  name  = c("Ann", "Bo", "Chai", "Dao"),
  score = c(80, NA, 95, 70),
  major = c("CPE", "CPE", "EE", "CPE")
)
df

# --- 2.1 df[rows, cols] ---------------------------------------------------
df[1, ]                         # row 1, all columns
df[, "score"]                   # all rows, one column (still a tibble)
df[df$major == "CPE", ]         # rows where major is CPE
df[c(1, 3), c("name", "score")] # rows 1 & 3, two columns

# --- 2.2 $ and [[ ]] pull out ONE column as a vector ------------------------
df$score                        # a plain vector
df[["score"]]                   # same; useful when the name is in a variable
col_name <- "major"
df[[col_name]]

mean(df$score, na.rm = TRUE)

# $ can also create a new column (base R version of mutate())
df$passed <- df$score >= 75
df

# TRY: using base R, show the names of students whose score is above 75.
#      (Hint: what happens with the NA row? Try which() around the condition.)


# -----------------------------------------------------------------------------
# PART 3. dplyr: transforming data (R4DS Ch 3)
# -----------------------------------------------------------------------------

flights                 # 336,776 rows; a tibble only prints the first 10
glimpse(flights)        # one line per column: name, type, first values
# View(flights)         # opens a spreadsheet-like viewer in RStudio

# Column types you will see: <int> integer, <dbl> double, <chr> character,
# <dttm> date-time.

# THEORY: Every dplyr verb follows the same pattern:
#   1. first argument is always a data frame,
#   2. the other arguments use column names WITHOUT quotes or $,
#   3. the result is always a NEW data frame (the input is not changed).
#   If you know SQL: filter = WHERE, select = SELECT, arrange = ORDER BY,
#   group_by + summarize = GROUP BY with aggregate functions.


# --- 3.1 Rows: filter() ---------------------------------------------------
flights |>
  filter(dep_delay > 120)                 # departed more than 2 hours late

flights |>
  filter(month == 1 & day == 1)           # & = AND (a comma also means AND)

flights |>
  filter(month == 1 | month == 2)         # | = OR

flights |>
  filter(month %in% c(1, 2))              # shorter: value is in this set

# Common mistake: "=" instead of "=="
# flights |> filter(month = 1)            # error, read the message!

# filter() returns a new data frame. To keep it, assign it:
jan1 <- flights |>
  filter(month == 1 & day == 1)

# THEORY: filter() keeps only rows where the condition is TRUE.
#   Rows where the condition is NA are DROPPED silently.
flights |> filter(is.na(dep_time))        # cancelled flights (no dep_time)

# TRY: flights to Houston (dest "IAH" or "HOU") in July


# --- 3.2 Rows: arrange() and distinct() -----------------------------------
flights |>
  arrange(year, month, day, dep_time)     # sort; later columns break ties

flights |>
  arrange(desc(dep_delay))                # descending: biggest delay first

flights |>
  distinct(origin, dest)                  # unique origin-destination pairs

flights |>
  count(origin, dest, sort = TRUE)        # same pairs + how many flights


# --- 3.3 Columns: mutate() -------------------------------------------------
flights |>
  mutate(
    gain  = dep_delay - arr_delay,        # time made up in the air
    speed = distance / air_time * 60,     # miles per hour
    .before = 1                           # put new columns first
  )

flights |>
  mutate(
    gain  = dep_delay - arr_delay,
    hours = air_time / 60,
    gain_per_hour = gain / hours,         # can use a column made just above
    .keep = "used"                        # keep only columns involved
  )


# --- 3.4 Columns: select(), rename(), relocate() ---------------------------
flights |> select(year, month, day)
flights |> select(year:day)               # a range of columns
flights |> select(!year:day)              # everything EXCEPT the range
flights |> select(where(is.character))    # by type
flights |> select(starts_with("dep"))     # helpers: starts_with, ends_with,
                                          #          contains, num_range
flights |> select(tail_num = tailnum)     # select and rename at once
flights |> rename(tail_num = tailnum)     # rename, keep all columns
flights |> relocate(time_hour, air_time)  # move to the front


# --- 3.5 Chaining verbs with the pipe --------------------------------------
# Question: which flights to Houston were the fastest?
flights |>
  filter(dest == "IAH") |>
  mutate(speed = distance / air_time * 60) |>
  select(year:day, dep_time, carrier, flight, speed) |>
  arrange(desc(speed))

# Same thing without the pipe -- compare how hard it is to read:
arrange(
  select(
    mutate(filter(flights, dest == "IAH"), speed = distance / air_time * 60),
    year:day, dep_time, carrier, flight, speed
  ),
  desc(speed)
)


# --- 3.6 Groups: group_by() + summarize() ----------------------------------
# THEORY: "Split - apply - combine".
#   group_by() SPLITS the data into groups (it does not change the rows,
#   it only marks them). summarize() APPLIES a summary function to each
#   group and COMBINES the results into one row per group.

flights |>
  group_by(month)                         # look at the "Groups:" line

flights |>
  group_by(month) |>
  summarize(
    avg_delay = mean(dep_delay, na.rm = TRUE),
    n = n()                               # n() = number of rows in group
  )

# What happens without na.rm = TRUE? Try it.

# Group by more than one variable
flights |>
  group_by(origin, month) |>
  summarize(avg_delay = mean(dep_delay, na.rm = TRUE), n = n())
# Note the message about "regrouping". After summarize(), the LAST
# grouping variable is removed. The result is still grouped by origin.

# Use .by for a one-off grouping (result is never grouped)
flights |>
  summarize(
    avg_delay = mean(dep_delay, na.rm = TRUE),
    n = n(),
    .by = c(origin, month)
  )

# slice_ functions: pick rows within each group
flights |>
  group_by(dest) |>
  slice_max(arr_delay, n = 1) |>          # most delayed flight per destination
  relocate(dest, arr_delay)
# Also: slice_head(), slice_tail(), slice_min(), slice_sample()

# THEORY: Watch the group size (n). An average of 2 flights is much
#   less reliable than an average of 2,000. Always show n with a
#   summary. (More on this in Ch 3.6 "Case study: aggregates and
#   sample size".)


# --- 3.7 Bridge to Week 1: summarize, then plot ----------------------------
delay_by_dest <- flights |>
  summarize(
    avg_delay = mean(arr_delay, na.rm = TRUE),
    n = n(),
    .by = dest
  ) |>
  filter(n > 1000)                        # keep only busy destinations

ggplot(delay_by_dest, aes(x = n, y = avg_delay)) +
  geom_point() +
  labs(
    x = "Number of flights",
    y = "Average arrival delay (minutes)",
    title = "Busy destinations from NYC, 2013"
  )

# TRY: which carrier has the worst average departure delay?
#      Show the carrier code, the average, and n. Sort worst first.
#      (Bonus: look up the full carrier names in the 'airlines' data.)


# -----------------------------------------------------------------------------
# PART 4. Code style (R4DS Ch 4) -- quick rules
# -----------------------------------------------------------------------------
# 1. Names: snake_case, use nouns for objects and verbs for functions.
# 2. Spaces around operators (=, <-, +, ==) and after commas.
#    No space before ( in a function call:  mean(x), not mean (x)
# 3. Pipes: one verb per line. |> at the END of the line,
#    the next line indented by 2 spaces.
# 4. When a function has many arguments, put one argument per line.
# 5. Shortcut: select code, then Ctrl+Shift+A to reformat it.

# Bad
delay_by_dest2<-flights|>filter(!is.na(arr_delay))|>summarize(avg=mean(arr_delay),n=n(),.by=dest)

# Good
delay_by_dest2 <- flights |>
  filter(!is.na(arr_delay)) |>
  summarize(
    avg = mean(arr_delay),
    n = n(),
    .by = dest
  )


# =============================================================================
# End of live coding. Next: open assignment02.qmd, answer the questions,
# render, and publish to Posit Connect Cloud (Assignment 2).
# =============================================================================
