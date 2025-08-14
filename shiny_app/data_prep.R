library(tidyverse)
library(arrow)

data_sf <- read_parquet("df_sofia.parquet") %>% 
  pivot_longer(6:9, names_to = "price_type", values_to = "price") %>% 
  mutate(price_type = fct_recode(price_type, 
                                 "Средна цена за страната" = "price_mean_country",
                                 "Екстра цена за страната" = "price_extra_country",
                                 "Средна цена за София" = "price_mean_sof", 
                                 "Екстра цена за София" = "price_extra_sof"),
         price = round(price, 2), price_type = fct_inorder(price_type), 
         region = case_when(
           price_type %in% c("Средна цена за страната", "Екстра цена за страната") ~ "Страната",
           price_type %in% c("Средна цена за София", "Екстра цена за София") ~ "София"),
         region = fct_inorder(region), 
         price_type = fct_relevel(price_type, 
                                  "Екстра цена за страната", 
                                  "Средна цена за страната",
                                  "Екстра цена за София", 
                                  "Средна цена за София")) %>% drop_na(price)
write_parquet(data_sf, "df_sofia.parquet")
