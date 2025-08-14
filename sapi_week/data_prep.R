library(tidyverse)
library(arrow)

week <- read_csv("sapi/sapi_week/sapi_week.csv") %>% 
  pivot_longer(6:89, names_to = "prices", values_to = "price") %>% 
  separate(prices, c("prices", "location"), sep = "_") %>% 
  filter(!price %in% c("*", ",")) %>%
  select(date, location, price_type, type, product, unit, prices, price) %>% 
  mutate(across(everything(), str_squish)) %>% 
  mutate(across(!c(date, price), as.character)) %>% 
  mutate(price = parse_number(price), date = ymd((date))) %>% 
  drop_na(price) %>% 
  mutate(prices = fct_recode(prices, "Максимална" = "max", "Средна" = "mean", "Минимална" = "min"),
         prices = fct_relevel(prices, "Минимална", "Средна", "Максимална")) %>% arrange(date)
write_parquet(week, "sapi/sapi_week/sapi_week.parquet")
