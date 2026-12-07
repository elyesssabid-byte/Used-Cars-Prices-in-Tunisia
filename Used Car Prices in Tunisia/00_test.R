library(rvest)    
library(stringr)

# download the first page of used car ads
page <- read_html("https://www.automobile.tn/fr/occasion/1")

# collect the address of every link on the page
links <- page |> html_elements("a") |> html_attr("href")

# keep only ad links, which end in /brand/model/number
ads <- unique(str_subset(links, "/fr/occasion/[a-z0-9-]+/[a-z0-9-]+/\\d+$"))

length(ads)  # how many ads were found
head(ads)    # show the first six



library(xml2)  # lets us move around the HTML tree

# find the link that points to the first ad
card <- page |> html_element(str_c("a[href='", ads[1], "']"))

# move up one level at a time until the block contains the car's title (h2)
while (length(html_elements(card, "h2")) == 0) {
  card <- xml_parent(card)
}

# print the HTML of that card
cat(as.character(card))