# ==============================================================
# 00_test.R  -  Explore one results page before writing the scraper
# ==============================================================

library(rvest)    # read and query web pages
library(stringr)  # text helpers
library(xml2)     # move around the HTML tree

# ---- 1. Download page 1 and list the ad links ----------------
page <- read_html("https://www.automobile.tn/fr/occasion/1")

# every link on the page
links <- page |> html_elements("a") |> html_attr("href")

# keep only ad links, which end in /brand/model/number
ads <- unique(str_subset(links, "/fr/occasion/[a-z0-9-]+/[a-z0-9-]+/\\d+$"))

length(ads)  # how many ads were found
head(ads)    # first six links

# ---- 2. Look at the HTML of one ad card ----------------------
# start from the link of the first ad ...
card <- page |> html_element(str_c("a[href='", ads[1], "']"))

# ... and go up one level at a time until the block contains the title (h2)
while (length(html_elements(card, "h2")) == 0) {
  card <- xml_parent(card)
}

# print the card's HTML: the class names seen here (li.road, li.year,
# li.boite, .price, ...) are the selectors used in 01_scrape.R
cat(as.character(card))