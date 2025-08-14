library(shiny)
library(tidyverse)
library(DT)
library(nanoparquet)

data_sf <- read_parquet("df_sofia.parquet") %>% arrange(date)
#user_base <- read_rds("user_base.rds")
colors <- c("TRUE" = "#00BFC4", "FALSE" = "#F8766D")
date_limits <- c(ymd(first(data_sf$date)), ymd(last(data_sf$date)))
#-------------------------------------------------------------
ui <- fluidPage(theme = bslib::bs_theme(base_font = "Liberation Sans", version = 5, bootswatch = "cosmo"),
  
  # shinyauthr::loginUI(id = "login"),
  # div(id = "show-page-content",
  
  fluidRow(titlePanel(tags$img(src = "logo.png", width = 100, heigth = 100, align = "left"))),
  
  tags$style(HTML(".js-irs-0 .irs-line {background: white} .js-irs-0 .irs-bar {background: blue}")),
  tags$style(HTML(".js-irs-1 .irs-line {background: green} .js-irs-1 .irs-bar {background: red}")),
  tags$style(HTML(".js-irs-2 .irs-line {background: green} .js-irs-2 .irs-bar {background: red}")),
  
  sidebarLayout(
    sidebarPanel(width = 2,
                 selectInput("basket", "Кошница:", choices = unique(data_sf$army)),
                 selectInput("type", "Продуктова група:", choices = NULL),
                 selectInput("pack", "Разфасовка:", choices = NULL),
                 selectInput("price_type", "Вид цена:", choices = NULL),
                 dateRangeInput("date_range", "Дата (от/до):", language = "bg", 
                                weekstart = 1, separator = "до",
                                start = first(data_sf$date), end = last(data_sf$date),
                                min = first(data_sf$date), max = last(data_sf$date)),
                 sliderInput("height", "Височина на графиката:", 
                             min = 800, max = 5000, value = 800, step = 100)),
    mainPanel(
      tabsetPanel(type = "tabs",
                  tabPanel("Таблица", 
                           selectInput("product_table", "Продукт:", choices = NULL, multiple = T, width = 500),
                           DTOutput("table", width = 1550)),
                  tabPanel("Ценови тренд", 
                           selectInput("product_trend", "Продукт:", choices = NULL, width = 500),
                           plotOutput("price_trend")),
                  tabPanel("Промяна на цената (%)", 
                           fluidRow(
                             column(4, sliderInput("slider_percent", "Филтър проценти (%):", min = -1, max = 1, 
                                                   value = c(-0.1, 0.1), step = 0.05))),
                           plotOutput("price_percent")),
                  tabPanel("Промяна на цената (лв)", 
                           fluidRow(
                             column(4, sliderInput("slider_lv", "Филтър левове (лв):", min = -5, max = 5, 
                                                    value = c(-0.5, 0.5), step = 0.5))),
                           plotOutput("price_lv")),
                  tabPanel("Ценова разлика",
                           plotOutput("product_diff_plot"))
                  ))))# %>% shinyjs::hidden())
#----------------------------------------------------
server <- function(input, output, session) {
  
  # credentials <- shinyauthr::loginServer(
  #   id = "login",
  #   data = user_base,
  #   user_col = user,
  #   pwd_col = password,
  #   sodium_hashed = TRUE,
  #   log_out = reactive(logout_init()))
  # 
  # observe({
  #   req(credentials()$user_auth)
  #   shinyjs::show(id = "show-page-content")
  # })
  # 
  # logout_init <- shinyauthr::logoutServer(
  #   id = "logout",
  #   active = reactive(credentials()$user_auth))
  #----------------------------------------------
  basket <- reactive({
    filter(data_sf, army == input$basket)
  })
  
  observeEvent(basket(), {
    freezeReactiveValue(input, "type")
    choices <- unique(basket()$type)
    updateSelectInput(inputId = "type", choices = choices)
  })
  
  type <- reactive({
    req(input$type)
    filter(basket(), type == input$type)
  })
  
  observeEvent(type(), {
    freezeReactiveValue(input, "pack")
    choices <- unique(type()$pack)
    updateSelectInput(inputId = "pack", choices = choices)
  })
  
  pack <- reactive({
    req(input$pack)
    filter(type(), pack == input$pack)
  })
  #---------------------
  observeEvent(pack(), {
    freezeReactiveValue(input, "product_table")
    choices <- unique(pack()$product)
    updateSelectInput(inputId = "product_table", choices = choices)
  })
  
  observeEvent(pack(), {
    freezeReactiveValue(input, "product_trend")
    choices <- unique(pack()$product)
    updateSelectInput(inputId = "product_trend", choices = choices)
  })
  
  observeEvent(pack(), {
    freezeReactiveValue(input, "price_type")
    choices <- unique(pack()$price_type)
    updateSelectInput(inputId = "price_type", choices = choices)
  })
  
  observeEvent(pack(), {
    freezeReactiveValue(input, "date_range")
    choices <- unique(pack()$date)
    updateSelectInput(inputId = "date_range", choices = choices)
  })
#--------------------------
  output$table <- renderDT(
    pack() %>% 
      filter(product %in% c(input$product_table), price_type == input$price_type) %>% 
      datatable(extensions = 'Buttons',
                rownames = F,
                filter = "top",
                colnames = c("Кошница" = "army", "Продуктова група" = "type",
                             "Дата" = "date", "Продукт" = "product", 
                             "Разфасовка" = "pack", "Вид цена" = "price_type",
                             "Цена" = "price", "Регион" = "region"),
                options = list(dom = 'Bfrtip', 
                               buttons = c('copy', 'csv', 'excel', 'pdf', 'print'),
                               pageLength = 100)))
  #----------------------------------------
  output$price_trend <- renderPlot({
    pack() %>%
      filter(product == input$product_trend) %>%
      ggplot(aes(date, price, color = price_type)) +
      geom_point(size = 1.5) +
      geom_line(linewidth = 1) +
      scale_x_date(breaks = "2 months", date_labels = "%Y %b", limits = date_limits) +
      scale_y_continuous(expand = expansion(mult = c(0.01, 0.15))) +
      geom_text(aes(label = price), check_overlap = T, na.rm = T,
                position = position_dodge(width = 1), vjust = -0.5, size = 3.5) +
      labs(x = NULL, y = paste0("Цена (лв/", pack()$pack, ")"), 
           title = input$product_trend, color = "Вид цена:") +
      theme(text = element_text(size = 14), legend.position = "top",
            axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
      facet_wrap(vars(region))
  }, height = function() input$height, width = 1550, res = 96)
  #-------------------------------
  output$price_percent <- renderPlot({
    pack() %>%
      filter(price_type == input$price_type, date >= input$date_range[1] & date <= input$date_range[2]) %>%
      summarise(price_change = (last(price)-first(price))/first(price), .by = c(army, type, product)) %>%
      filter(!between(price_change, input$slider_percent[1], input$slider_percent[2])) %>%
      mutate(product = fct_reorder(product, price_change), col = price_change > 0) %>%
      ggplot(aes(price_change, product, fill = col)) +
      geom_col(show.legend = F) +
      scale_x_continuous(expand = expansion(mult = c(.005, .15))) +
      scale_fill_manual(values = colors) +
      geom_text(aes(label = scales::percent(round(price_change, 3))),
                position = position_dodge(width = 1), hjust = -0.1, size = 3.5) +
      labs(y = NULL, x = NULL,
           title = paste0("Промяна в цената (%) на продуктите от ", input$date_range[1], " до ", 
                          input$date_range[2], ".")) +
      theme(text = element_text(size = 14), axis.text.x = element_blank(), 
            axis.ticks.x = element_blank())
  }, height = function() input$height, width = 1550, res = 96)
  #-----------------------------
  output$price_lv <- renderPlot({
    pack() %>% 
      filter(price_type == input$price_type, date >= input$date_range[1] & date <= input$date_range[2]) %>%
      summarise(price_begin = first(price), price_end = last(price), diff = price_end - price_begin,
                col = price_end > price_begin, .by = c(army, type, product)) %>%
      filter(!between(diff, input$slider_lv[1], input$slider_lv[2])) %>%
      mutate(product = fct_rev(product)) %>% 
      ggplot(aes(x = price_begin, xend = price_end, y = product, yend = product)) +
      geom_segment(aes(color = col), show.legend = F , linewidth = 1, 
                   arrow = arrow(ends = "last", length = unit(0.05, "inches"))) +
      scale_color_manual(values = colors) +
      scale_x_log10() +
      geom_text(aes(x = price_begin, y = product, label = round(price_begin, 1)),
                nudge_x = -0.02, nudge_y = 0, size = 3.5) +
      geom_text(aes(x = price_end, y = product, label = round(price_end, 1)),
                nudge_x = 0.02, nudge_y = 0, size = 3.5) +
      labs(y = NULL, x = NULL, 
           title = paste0("Промяна в цената (лв) на продуктите от ", input$date_range[1], " до ", 
                                                     input$date_range[2], ".")) +
      theme(text = element_text(size = 14), axis.text.x = element_blank(), 
            axis.ticks.x = element_blank())
  }, height = function() input$height, width = 1550, res = 96)
  #-------------------------------------
  output$product_diff_plot <- renderPlot({
    pack() %>% 
      filter(date >= input$date_range[1] & date <= input$date_range[2]) %>%
      summarise(Ценова_разлика_за_страната = price[2]-price[1], 
                Ценова_разлика_за_София = price[4]-price[3], .by = product) %>% 
      pivot_longer(-product) %>% 
      mutate(name = fct_inorder(name)) %>% 
      filter(!is.na(value), value != 0) %>% 
      mutate(product = fct_reorder(product, value), col = value > 0) %>%
      ggplot(aes(value, product, fill = col)) +
      geom_col(show.legend = F) +
      scale_x_continuous(expand = expansion(mult = c(.005, .55))) +
      scale_fill_manual(values = colors) +
      geom_text(aes(label = paste0(round(value, 2), " лв")),
                position = position_dodge(width = 1), hjust = -0.05, size = 3.5) +
      labs(y = NULL, x = NULL,
           title = "Ценова разлика между екстра и средна цена за страната и София") +
      theme(text = element_text(size = 14), axis.text.x = element_blank(), 
            axis.ticks.x = element_blank()) +
      facet_wrap(vars(name))
  }, height = function() input$height, width = 1550, res = 96)
  
  session$onSessionEnded(function() {
    stopApp()
  })
}

shinyApp(ui, server)
