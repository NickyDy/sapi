library(shiny)
library(tidyverse)
library(DT)

data <- read_csv("sapi_online_dek3.csv") %>%
  mutate(source = factor(source, levels = c("САПИ", "Zasiti", "Parkmart", "VMV", "Kaufland", "Taraba", "T MARKET",
                                            "Superbag", "Shop24", "Gladen",
                                            "BulMag", "Trista", "Морски дар", "Randi", "Наслада",
                                            "Rusebag", "Бакалийка", "Bestmart"))) %>% 
  mutate(date = format(date, "%V")) %>% distinct()
user_base <- read_rds("user_base.rds")

ui <- fluidPage(theme = bslib::bs_theme(base_font = "Liberation Sans"),
                
                # shinyauthr::loginUI(id = "login"),
                # div(id = "show-page-content",
                    
                    fluidRow(titlePanel(tags$img(src = "logo.png", width = 100, heigth = 100, align = "left"))),
                    DTOutput("table", width = 1850))# %>% shinyjs::hidden())

server <- function(input, output, session) {
  
  # credentials <- shinyauthr::loginServer(
  #   id = "login",
  #   data = user_base,
  #   user_col = user,
  #   pwd_col = password,
  #   sodium_hashed = TRUE,
  #   log_out = reactive(logout_init()))
  # observe({
  #   req(credentials()$user_auth)
  #   shinyjs::show(id = "show-page-content")
  # })
  # logout_init <- shinyauthr::logoutServer(
  #   id = "logout",
  #   active = reactive(credentials()$user_auth))
  #------------------------------------------
  output$table <- renderDT(
    data %>% 
      mutate(price = round(price, 2), across(c(1:4, 6), as.factor)) %>% 
      arrange(price) %>% 
      datatable(extensions = 'Buttons', rownames = F, filter = "top",
                colnames = c("Седмица" = "date",
                             "Населено място" = "location",
                             "Източник на цените" = "source", 
                             "Продуктова група" = "type",
                             "Продукт" = "product", 
                             "Мерна единица" = "unit", 
                             "Цена" = "price"),
                options = list(dom = 'Bfrtip', 
                               buttons = c('copy', 'csv', 'excel', 'pdf', 'print'),
                               pageLength = 1000)))
  session$onSessionEnded(function() {
    stopApp()
  })
}

shinyApp(ui, server)
