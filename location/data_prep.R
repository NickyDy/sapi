library(tidyverse)
library(arrow)

data <- read_parquet("sapi/location/df_location.parquet") %>% 
  select(army, location, type, date, product, pack, price_min, price_mean, price_max) %>% 
  pivot_longer(7:9, names_to = "price_type", values_to = "price") %>% 
  mutate(price_type = fct_recode(price_type, 
                                 "Минимална цена" = "price_min", 
                                 "Средна цена" = "price_mean",
                                 "Максимална цена" = "price_max"),
         price_type = fct_inorder(price_type)) %>% drop_na(price) %>% arrange(date)
write_parquet(data, "sapi/location/df_location.parquet")
