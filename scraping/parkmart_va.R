library(tidyverse)
library(rvest)

#--------------------------------------------
base_url <- "https://varna.parkmart.bg/plodove-i-zelenchuci/page/%d/"
scrape_prices <- function(page) {
  url <- sprintf(base_url, page)
  page_content <- read_html(url)
  pc <- page_content %>% 
    html_elements(".product") %>%
    map_dfr(~ tibble(
      product = .x %>% 
        html_element(".product-caption a") %>% 
        html_text2(), 
      # subproduct = .x %>% 
      #   html_element(".m-offer-tile__title") %>% 
      #   html_text2(), 
      price = .x %>% 
        html_element(".product-price") %>% 
        html_text2(),
      # price_old = .x %>%
      #   html_element(".mb-n2") %>%
      #   html_text2(),
      # discount = .x %>%
      #   html_element(".label-discount") %>%
      #   html_text2(),
      # price_kg = .x %>% 
      #   html_element(".m-offer-tile__basic-price") %>% 
      #   html_text2(),
      # unit = .x %>%
      #   html_element("") %>%
      #   html_text2()
    )) %>% 
    mutate(date = Sys.Date(),
           location = "Варна",
           type = "Плодове и зеленчуци",
           source = "Parkmart", .before = product) %>% 
    mutate(price = str_replace(price, ",", "."), 
           #price_old = str_replace(price_old, ",", "."),
           price = parse_number(price),
           #price_old = parse_number(price_old)
    ) %>% distinct()
  return(pc)
}
pages_to_scrape <- 1:10 #15
fruit <- map_dfr(pages_to_scrape, scrape_prices)
#--------------------------------------------
base_url <- "https://varna.parkmart.bg/meso-i-riba/page/%d/"
scrape_prices <- function(page) {
  url <- sprintf(base_url, page)
  page_content <- read_html(url)
  pc <- page_content %>% 
    html_elements(".product") %>%
    map_dfr(~ tibble(
      product = .x %>% 
        html_element(".product-caption a") %>% 
        html_text2(), 
      # subproduct = .x %>% 
      #   html_element(".m-offer-tile__title") %>% 
      #   html_text2(), 
      price = .x %>% 
        html_element(".product-price") %>% 
        html_text2(),
      # price_old = .x %>%
      #   html_element(".mb-n2") %>%
      #   html_text2(),
      # discount = .x %>%
      #   html_element(".label-discount") %>%
      #   html_text2(),
      # price_kg = .x %>% 
      #   html_element(".m-offer-tile__basic-price") %>% 
      #   html_text2(),
      # unit = .x %>%
      #   html_element("") %>%
      #   html_text2()
    )) %>% 
    mutate(date = Sys.Date(),
           location = "Варна",
           type = "Месо и месни продукти",
           source = "Parkmart", .before = product) %>% 
    mutate(price = str_replace(price, ",", "."), 
           #price_old = str_replace(price_old, ",", "."),
           price = parse_number(price),
           #price_old = parse_number(price_old)
    ) %>% distinct()
  return(pc)
}
pages_to_scrape <- 1:4
meat <- map_dfr(pages_to_scrape, scrape_prices)
#--------------------------------------------
base_url <- "https://varna.parkmart.bg/mlechni-i-yajca/page/%d/"
scrape_prices <- function(page) {
  url <- sprintf(base_url, page)
  page_content <- read_html(url)
  pc <- page_content %>% 
    html_elements(".product") %>%
    map_dfr(~ tibble(
      product = .x %>% 
        html_element(".product-caption a") %>% 
        html_text2(), 
      # subproduct = .x %>% 
      #   html_element(".m-offer-tile__title") %>% 
      #   html_text2(), 
      price = .x %>% 
        html_element(".product-price") %>% 
        html_text2(),
      # price_old = .x %>%
      #   html_element(".mb-n2") %>%
      #   html_text2(),
      # discount = .x %>%
      #   html_element(".label-discount") %>%
      #   html_text2(),
      # price_kg = .x %>% 
      #   html_element(".m-offer-tile__basic-price") %>% 
      #   html_text2(),
      # unit = .x %>%
      #   html_element("") %>%
      #   html_text2()
    )) %>% 
    mutate(date = Sys.Date(),
           location = "Варна",
           type = "Мляко и млечни продукти",
           source = "Parkmart", .before = product) %>% 
    mutate(price = str_replace(price, ",", "."), 
           #price_old = str_replace(price_old, ",", "."),
           price = parse_number(price),
           #price_old = parse_number(price_old)
    ) %>% distinct()
  return(pc)
}
pages_to_scrape <- 1:29
milk <- map_dfr(pages_to_scrape, scrape_prices)
#--------------------------------------------
base_url <- "https://varna.parkmart.bg/kolbasi/page/%d/"
scrape_prices <- function(page) {
  url <- sprintf(base_url, page)
  page_content <- read_html(url)
  pc <- page_content %>% 
    html_elements(".product") %>%
    map_dfr(~ tibble(
      product = .x %>% 
        html_element(".product-caption a") %>% 
        html_text2(), 
      # subproduct = .x %>% 
      #   html_element(".m-offer-tile__title") %>% 
      #   html_text2(), 
      price = .x %>% 
        html_element(".product-price") %>% 
        html_text2(),
      # price_old = .x %>%
      #   html_element(".mb-n2") %>%
      #   html_text2(),
      # discount = .x %>%
      #   html_element(".label-discount") %>%
      #   html_text2(),
      # price_kg = .x %>% 
      #   html_element(".m-offer-tile__basic-price") %>% 
      #   html_text2(),
      # unit = .x %>%
      #   html_element("") %>%
      #   html_text2()
    )) %>% 
    mutate(date = Sys.Date(),
           location = "Варна",
           type = "Колбаси",
           source = "Parkmart", .before = product) %>% 
    mutate(price = str_replace(price, ",", "."), 
           #price_old = str_replace(price_old, ",", "."),
           price = parse_number(price),
           #price_old = parse_number(price_old)
    ) %>% distinct()
  return(pc)
}
pages_to_scrape <- 1:15
kolbasi <- map_dfr(pages_to_scrape, scrape_prices)
#--------------------------------------------
base_url <- "https://varna.parkmart.bg/hlyab-i-testeni/page/%d/"
scrape_prices <- function(page) {
  url <- sprintf(base_url, page)
  page_content <- read_html(url)
  pc <- page_content %>% 
    html_elements(".product") %>%
    map_dfr(~ tibble(
      product = .x %>% 
        html_element(".product-caption a") %>% 
        html_text2(), 
      # subproduct = .x %>% 
      #   html_element(".m-offer-tile__title") %>% 
      #   html_text2(), 
      price = .x %>% 
        html_element(".product-price") %>% 
        html_text2(),
      # price_old = .x %>%
      #   html_element(".mb-n2") %>%
      #   html_text2(),
      # discount = .x %>%
      #   html_element(".label-discount") %>%
      #   html_text2(),
      # price_kg = .x %>% 
      #   html_element(".m-offer-tile__basic-price") %>% 
      #   html_text2(),
      # unit = .x %>%
      #   html_element("") %>%
      #   html_text2()
    )) %>% 
    mutate(date = Sys.Date(),
           location = "Варна",
           type = "Брашно и хляб",
           source = "Parkmart", .before = product) %>% 
    mutate(price = str_replace(price, ",", "."), 
           #price_old = str_replace(price_old, ",", "."),
           price = parse_number(price),
           #price_old = parse_number(price_old)
    ) %>% distinct()
  return(pc)
}
pages_to_scrape <- 1:20
hlqb <- map_dfr(pages_to_scrape, scrape_prices)
#--------------------------------------------
base_url <- "https://varna.parkmart.bg/paketirani-hrani/page/%d/"
scrape_prices <- function(page) {
  url <- sprintf(base_url, page)
  page_content <- read_html(url)
  pc <- page_content %>% 
    html_elements(".product") %>%
    map_dfr(~ tibble(
      product = .x %>% 
        html_element(".product-caption a") %>% 
        html_text2(), 
      # subproduct = .x %>% 
      #   html_element(".m-offer-tile__title") %>% 
      #   html_text2(), 
      price = .x %>% 
        html_element(".product-price") %>% 
        html_text2(),
      # price_old = .x %>%
      #   html_element(".mb-n2") %>%
      #   html_text2(),
      # discount = .x %>%
      #   html_element(".label-discount") %>%
      #   html_text2(),
      # price_kg = .x %>% 
      #   html_element(".m-offer-tile__basic-price") %>% 
      #   html_text2(),
      # unit = .x %>%
      #   html_element("") %>%
      #   html_text2()
    )) %>% 
    mutate(date = Sys.Date(),
           location = "Варна",
           type = "Бакалия",
           source = "Parkmart", .before = product) %>% 
    mutate(price = str_replace(price, ",", "."), 
           #price_old = str_replace(price_old, ",", "."),
           price = parse_number(price),
           #price_old = parse_number(price_old)
    ) %>% distinct()
  return(pc)
}
pages_to_scrape <- 1:30
bakaliq <- map_dfr(pages_to_scrape, scrape_prices)
#--------------------------------------------
base_url <- "https://varna.parkmart.bg/zamrazeni/page/%d/"
scrape_prices <- function(page) {
  url <- sprintf(base_url, page)
  page_content <- read_html(url)
  pc <- page_content %>% 
    html_elements(".product") %>%
    map_dfr(~ tibble(
      product = .x %>% 
        html_element(".product-caption a") %>% 
        html_text2(), 
      # subproduct = .x %>% 
      #   html_element(".m-offer-tile__title") %>% 
      #   html_text2(), 
      price = .x %>% 
        html_element(".product-price") %>% 
        html_text2(),
      # price_old = .x %>%
      #   html_element(".mb-n2") %>%
      #   html_text2(),
      # discount = .x %>%
      #   html_element(".label-discount") %>%
      #   html_text2(),
      # price_kg = .x %>% 
      #   html_element(".m-offer-tile__basic-price") %>% 
      #   html_text2(),
      # unit = .x %>%
      #   html_element("") %>%
      #   html_text2()
    )) %>% 
    mutate(date = Sys.Date(),
           location = "Варна",
           type = "Замразени храни",
           source = "Parkmart", .before = product) %>% 
    mutate(price = str_replace(price, ",", "."), 
           #price_old = str_replace(price_old, ",", "."),
           price = parse_number(price),
           #price_old = parse_number(price_old)
    ) %>% distinct()
  return(pc)
}
pages_to_scrape <- 1:7
frozen <- map_dfr(pages_to_scrape, scrape_prices)
#--------------------------------------------
base_url <- "https://varna.parkmart.bg/napitki/page/%d/"
scrape_prices <- function(page) {
  url <- sprintf(base_url, page)
  page_content <- read_html(url)
  pc <- page_content %>% 
    html_elements(".product") %>%
    map_dfr(~ tibble(
      product = .x %>% 
        html_element(".product-caption a") %>% 
        html_text2(), 
      # subproduct = .x %>% 
      #   html_element(".m-offer-tile__title") %>% 
      #   html_text2(), 
      price = .x %>% 
        html_element(".product-price") %>% 
        html_text2(),
      # price_old = .x %>%
      #   html_element(".mb-n2") %>%
      #   html_text2(),
      # discount = .x %>%
      #   html_element(".label-discount") %>%
      #   html_text2(),
      # price_kg = .x %>% 
      #   html_element(".m-offer-tile__basic-price") %>% 
      #   html_text2(),
      # unit = .x %>%
      #   html_element("") %>%
      #   html_text2()
    )) %>% 
    mutate(date = Sys.Date(),
           location = "Варна",
           type = "Напитки",
           source = "Parkmart", .before = product) %>% 
    mutate(price = str_replace(price, ",", "."), 
           #price_old = str_replace(price_old, ",", "."),
           price = parse_number(price),
           #price_old = parse_number(price_old)
    ) %>% distinct()
  return(pc)
}
pages_to_scrape <- 1:30
drinks <- map_dfr(pages_to_scrape, scrape_prices)
#--------------------------------------------
base_url <- "https://varna.parkmart.bg/fermerski-i-bio/page/%d/"
scrape_prices <- function(page) {
  url <- sprintf(base_url, page)
  page_content <- read_html(url)
  pc <- page_content %>% 
    html_elements(".product") %>%
    map_dfr(~ tibble(
      product = .x %>% 
        html_element(".product-caption a") %>% 
        html_text2(), 
      # subproduct = .x %>% 
      #   html_element(".m-offer-tile__title") %>% 
      #   html_text2(), 
      price = .x %>% 
        html_element(".product-price") %>% 
        html_text2(),
      # price_old = .x %>%
      #   html_element(".mb-n2") %>%
      #   html_text2(),
      # discount = .x %>%
      #   html_element(".label-discount") %>%
      #   html_text2(),
      # price_kg = .x %>% 
      #   html_element(".m-offer-tile__basic-price") %>% 
      #   html_text2(),
      # unit = .x %>%
      #   html_element("") %>%
      #   html_text2()
    )) %>% 
    mutate(date = Sys.Date(),
           location = "Варна",
           type = "Специални храни",
           source = "Parkmart", .before = product) %>% 
    mutate(price = str_replace(price, ",", "."), 
           #price_old = str_replace(price_old, ",", "."),
           price = parse_number(price),
           #price_old = parse_number(price_old)
    ) %>% distinct()
  return(pc)
}
pages_to_scrape <- 1:30
vegan <- map_dfr(pages_to_scrape, scrape_prices)
#-----------------------------------------------
parkmart_va <- bind_rows(bakaliq, drinks, frozen, fruit, 
                         hlqb, kolbasi, meat, milk, vegan)

parkmart_va <- parkmart_va %>% 
  mutate(unit = NA, price_old = NA, discount = NA, price_kg = NA) %>% 
  select(date, location, source, type, product,
         unit, price, price_old, discount, price_kg) %>% 
  mutate(across(!c(date, price, price_old), as.character)) %>% 
  mutate(across(price:price_old, as.numeric)) %>% drop_na(price)

glimpse(parkmart_va)
write_csv(parkmart_va, "sapi/scraping/parkmart_va.csv")
