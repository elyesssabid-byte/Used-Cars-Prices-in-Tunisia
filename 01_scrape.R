library(tidyverse)  # tibble, stringr and other tools
library(rvest)      # web scraping

# turn one results page into a table, one row per ad
parse_page <- function(url) {
  page  <- read_html(url)
  cards <- page |> html_elements(".occasion-item-v2")
  
  # get the text matching a selector inside each card (NA if absent)
  get_text <- function(selector) {
    cards |> html_element(selector) |> html_text2() |> str_squish()
  }
  
  tibble(
    link = cards |>
      html_element("a.occasion-link-overlay") |>
      html_attr("href"),
    # the title's own text, without the version inside <span>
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
    price_type   = get_text(".price-type"),
    price        = get_text(".price")
  ) |>
    mutate(
      brand       = str_split_i(link, "/", 4),
      model       = str_split_i(link, "/", 5),
      ad_id       = str_split_i(link, "/", 6),
      scrape_date = Sys.Date()
    )
}

# test on page 1 only
test <- parse_page("https://www.automobile.tn/fr/occasion/1")

glimpse(test)  # one line per column
View(test)     # spreadsheet view



max_pages <- 200          # start small; raise to 200 after the test
results   <- list()     # one table per page
seen_ids  <- character()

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
  
  # keep only ads we haven't collected yet
  new_ads <- page_data |> filter(!ad_id %in% seen_ids)
  if (nrow(new_ads) == 0) break   # nothing new: end of the listings
  
  results[[i]] <- new_ads
  seen_ids     <- c(seen_ids, new_ads$ad_id)
  message("Page ", i, ": ", nrow(new_ads), " new ads")
  
  Sys.sleep(3)                    # pause so we don't overload the site
}

cars_raw <- bind_rows(results)    # stack all pages into one table
nrow(cars_raw)
