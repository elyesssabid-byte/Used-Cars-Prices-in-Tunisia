# ==============================================================
# 02_clean.R  -  Clean the scraped ads
# ==============================================================

library(tidyverse)

dir.create("data", showWarnings = FALSE)   # create the folder if it is missing

# ---- 1. Load the snapshot -------------------------------------
# every column is read as text: conversion to numbers is done below
cars_raw <- read_csv("data/cars_raw.csv",
                     col_types = cols(.default = col_character()))

# ---- 2. Look at the raw data (exploration, nothing is changed) --
# which categories exist, and how often?
cars_raw |> count(price_type)
cars_raw |> count(gearbox)
cars_raw |> count(fuel)
cars_raw |> count(transmission)

# what do the numeric fields look like before conversion?
cars_raw |> select(price, mileage, year, horsepower) |> slice_head(n = 10)

# how many values are blank in each column?
cars_raw |> summarise(across(everything(), \(x) sum(x == "", na.rm = TRUE))) |> glimpse()

# ---- 3. Keep regular prices and convert text to numbers -------
cars <- cars_raw |>
  # leasing and "customs unpaid" ads have another price logic: keep regular prices only
  filter(is.na(price_type)) |>
  mutate(
    # remove everything that is not a digit ("69 000 DT" -> "69000"), then convert
    across(c(price, mileage, year, horsepower),
           \(x) as.numeric(str_remove_all(x, "[^0-9]"))),
    # age of the car in years at collection time (December 2026)
    age = 2026 - year
  )

nrow(cars)   # should be 1788

# ---- 4. Look for impossible or suspicious values --------------
# (exploration: these listings justify the thresholds of step 5)
cars |> select(price, mileage, year, horsepower, age) |> summary()
cars |> arrange(price)       |> select(title, year, mileage, price) |> head(10)   # cheapest
cars |> arrange(desc(price)) |> select(title, year, mileage, price) |> head(10)   # most expensive
cars |> arrange(mileage)     |> select(title, year, mileage, price) |> head(10)   # lowest mileage
cars |> arrange(desc(mileage)) |> select(title, year, mileage, price) |> head(10) # highest mileage

# same car posted twice under different ids?
cars |>
  count(brand, model, year, mileage, price) |>
  filter(n > 1)

# how many ads per brand? (decides which brands are grouped as "Other")
cars |> count(brand, sort = TRUE) |> print(n = Inf)

# highest horsepower values, to check they are plausible
cars |> arrange(desc(horsepower)) |>
  select(title, year, horsepower, price) |> head(10)

# ---- 5. Apply the cleaning rules ------------------------------
cars_clean <- cars |>
  filter(price >= 5000,       # below 5 000 DT: not a realistic price for a whole car
         mileage <= 700000,   # above 700 000 km: implausible mileage (typing error)
         age <= 30) |>        # over 30 years: old and collector cars follow another price logic
  # keep one copy of ads that are identical on all these columns
  distinct(brand, model, year, mileage, price, horsepower,
           gearbox, fuel, governorate, .keep_all = TRUE) |>
  # group brands with fewer than 20 ads into "Other"
  mutate(brand_group = fct_lump_min(brand, min = 20, other_level = "Other"))

# ---- 6. Checks ------------------------------------------------
nrow(cars) - nrow(cars_clean)   # ads removed by the rules
nrow(cars_clean)                # ads remaining
colSums(is.na(cars_clean))      # missing values per column

# cleaning log: how many ads remain at each step
cleaning_log <- tibble(
  step = c("Raw ads", "Regular prices only", "After outlier and duplicate rules"),
  n    = c(nrow(cars_raw), nrow(cars), nrow(cars_clean))
)
print(cleaning_log)   # 1806 -> 1788 -> 1777

# the variables used by the model must have no missing value
stopifnot(!anyNA(select(cars_clean, price, age, mileage, horsepower,
                        gearbox, fuel, brand_group)))

# ---- 7. Save --------------------------------------------------
write_csv(cars_clean, "data/cars_clean.csv")   # read by 03_analysis.R and 04_plots.R