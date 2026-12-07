library(tidyverse)

# load the saved snapshot, reading every column as text
cars_raw <- read_csv("data/cars_raw.csv",
                     col_types = cols(.default = col_character()))

# which categories exist, and how often?
cars_raw |> count(price_type)
cars_raw |> count(gearbox)
cars_raw |> count(fuel)
cars_raw |> count(transmission)

# what do the numeric fields look like?
cars_raw |> select(price, mileage, year, horsepower) |> slice_head(n = 10)

# are any values blank?
cars_raw |> summarise(across(everything(), \(x) sum(x == "", na.rm = TRUE))) |> glimpse()


cars <- cars_raw |>
  # keep regular prices only (leasing and customs-unpaid aren't comparable)
  filter(is.na(price_type)) |>
  mutate(
    # remove everything that isn't a digit, then convert to a number
    across(c(price, mileage, year, horsepower),
           \(x) as.numeric(str_remove_all(x, "[^0-9]"))),
    # age of the car in years at collection time
    age = 2026 - year
  )

nrow(cars)   # should be 1788

# look for impossible or suspicious values
cars |> select(price, mileage, year, horsepower, age) |> summary()
cars |> arrange(price)         |> select(title, year, mileage, price) |> head(10)
cars |> arrange(desc(price))   |> select(title, year, mileage, price) |> head(10)
cars |> arrange(mileage)       |> select(title, year, mileage, price) |> head(10)
cars |> arrange(desc(mileage)) |> select(title, year, mileage, price) |> head(10)

# same car posted twice under different IDs?
cars |>
  count(brand, model, year, mileage, price) |>
  filter(n > 1)

# how many ads per brand?
cars |> count(brand, sort = TRUE) |> print(n = Inf)


# look at high horsepower values before deciding anything
cars |> arrange(desc(horsepower)) |>
  select(title, year, horsepower, price) |> head(10)

# apply the cleaning rules
cars_clean <- cars |>
  filter(price >= 5000,       # implausibly low prices
         mileage <= 700000,   # implausible mileage
         age <= 30) |>        # old and collector cars
  # keep one copy of ads that match on all these columns
  distinct(brand, model, year, mileage, price, horsepower,
           gearbox, fuel, governorate, .keep_all = TRUE) |>
  # group rare brands together
  mutate(brand_group = fct_lump_min(brand, min = 20, other_level = "Other"))

nrow(cars) - nrow(cars_clean)   # how many ads were removed
nrow(cars_clean)                # how many remain
colSums(is.na(cars_clean))      # missing values

# cleaning log: how many ads remain at each step
cleaning_log <- tibble(
  step = c("Raw ads", "Regular prices only", "After outlier and duplicate rules"),
  n    = c(nrow(cars_raw), nrow(cars), nrow(cars_clean))
)
print(cleaning_log)   # poster says 1806 -> 1788 -> 1777

# the model variables must have no missing values
stopifnot(!anyNA(select(cars_clean, price, age, mileage, horsepower,
                        gearbox, fuel, brand_group)))

write_csv(cars_clean, "data/cars_clean.csv")