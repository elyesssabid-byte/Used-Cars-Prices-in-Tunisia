# ==============================================================
# 01_scrape.R  -  Collect used-car ads from automobile.tn
# ==============================================================

library(tidyverse)  # tibble, dplyr, stringr, readr
library(rvest)      # web scraping

dir.create("data", showWarnings = FALSE)   # create the folder if it is missing

# ---- 1. Function: one results page -> one table ---------------
# One row per ad card on the page.
parse_page <- function(url) {
  page  <- read_html(url)
  cards <- page |> html_elements(".occasion-item-v2")
  
  # text of the element matching a CSS selector inside each card
  # (NA when the card does not contain it)
  get_text <- function(selector) {
    cards |> html_element(selector) |> html_text2() |> str_squish()
  }
  
  tibble(
    link = cards |>
      html_element("a.occasion-link-overlay") |>
      html_attr("href"),
    # the title's own text, without the version written inside <span>
    title = cards |>
      html_element("h2") |>
      html_element(xpath = "text()[1]") |>
      html_text() |>
      str_squish(),
    version      = get_text("h2 span"),
    mileage      = get_text("li.road"),
    year         = get_text("li.year"),
    gearbox      = get_text("li.boite"),
    transmission = get_text("li.transmission"),
    horsepower   = get_text("li.horsepower"),
    fuel         = get_text("li.fuel"),
    governorate  = get_text(".thumb-infos span"),
    price_type   = get_text(".price-type"),   # leasing, customs unpaid... (NA = regular price)
    price        = get_text(".price")
  ) |>
    mutate(
      # the link looks like /fr/occasion/<brand>/<model>/<ad id>
      brand       = str_split_i(link, "/", 4),
      model       = str_split_i(link, "/", 5),
      ad_id       = str_split_i(link, "/", 6),
      scrape_date = Sys.Date()
    )
}

# ---- 2. Quick test on page 1 ----------------------------------
test <- parse_page("https://www.automobile.tn/fr/occasion/1")

glimpse(test)    # one line per column
# View(test)     # spreadsheet view (only for interactive use in RStudio)

# ---- 3. Loop over all pages -----------------------------------
max_pages <- 200      # upper limit; the loop stops earlier when no new ads appear
results   <- list()   # one table per page
seen_ids  <- character()   # ids of the ads already collected

for (i in 1:max_pages) {
  url <- str_c("https://www.automobile.tn/fr/occasion/", i)
  
  # if a page fails, report it and return NULL instead of crashing
  page_data <- tryCatch(
    parse_page(url),
    error = function(e) {
      message("Page ", i, " failed: ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(page_data)) break
  
  # keep only ads we have not collected yet
  new_ads <- page_data |> filter(!ad_id %in% seen_ids)
  if (nrow(new_ads) == 0) break   # nothing new: end of the listings
  
  results[[i]] <- new_ads
  seen_ids     <- c(seen_ids, new_ads$ad_id)
  message("Page ", i, ": ", nrow(new_ads), " new ads")
  
  Sys.sleep(3)   # pause 3 seconds so we do not overload the site
}

# ---- 4. Stack all pages and save the snapshot -----------------
cars_raw <- bind_rows(results)
nrow(cars_raw)   # number of ads collected (1806 on 5 December 2026)

write_csv(cars_raw, "data/cars_raw.csv")   # read by 02_clean.R