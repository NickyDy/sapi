library(shiny)
library(shinyWidgets)
library(tidyverse)
library(DT)

data <- read_rds("df_location.rds")
sel <- data %>% count(army, type, product) %>% select(-n)
user_base <- read_rds("user_base.rds")
date_limits <- c(ymd(first(data$date)), ymd(last(data$date)))

colors <- c("Минимална цена" = "darkgreen", "Средна цена" = "#00BFC4", "Максимална цена" = "red")
colors_percent <- c("TRUE" = "#00BFC4", "FALSE" = "#F8766D")
colors_exp <- c("Поскъпващи" = "#00BFC4", "Поевтиняващи" = "#F8766D")

ui <- fluidPage(theme = bslib::bs_theme(base_font = "Liberation Sans", version = 5, bootswatch = "cosmo"),
  
  # shinyauthr::loginUI(id = "login"),
  # div(id = "show-page-content",
  
  fluidRow(titlePanel(tags$img(src = "logo.png", width = 100, heigth = 100, align = "left"))),
  
  tags$style(HTML(".js-irs-0 .irs-line {background: white} .js-irs-0 .irs-bar {background: blue}")),
  tags$style(HTML(".js-irs-1 .irs-line {background: green} .js-irs-1 .irs-bar {background: red}")),
  tags$style(HTML(".js-irs-2 .irs-line {background: green} .js-irs-2 .irs-bar {background: red}")),
  tags$style(HTML(".js-irs-3 .irs-line {background: green} .js-irs-3 .irs-bar {background: red}")),
  
                sidebarLayout(
                  sidebarPanel(width = 2,
                    selectInput("basket", "Кошница:", choices = unique(data$army)),
                    selectInput("type", "Продуктова група:", choices = NULL),
                    selectInput("pack", "Разфасовка:", choices = NULL),
                    dateRangeInput("date_range", "Дата (от/до):", language = "bg", 
                                   weekstart = 1, separator = "до",
                                   start = first(data$date), end = last(data$date),
                                   min = first(data$date), max = last(data$date)),
                    selectInput("price_type", "Вид цена:", choices = unique(data$price_type),
                                selected = "Средна цена"),
                    selectInput("product", "Продукт:", choices = NULL),
                    sliderInput("height", "Височина на графиката:", 
                                min = 800, max = 5000, value = 800, step = 100)),
                  mainPanel(
                    tabsetPanel(type = "tabs",
                      tabPanel("Таблица", 
                               treeInput("product_table", "Кошница/Група/Продукт:", 
                                         choices = create_tree(sel),
                                         selected = NULL,
                                         returnValue = "text",
                                         closeDepth = 1, 
                                         width = 1000),
                               DTOutput("table", width = 1550)),
                      tabPanel("Ценови тренд", plotOutput("price_trend")),
                      tabPanel("Промяна на цената (%)", 
                               fluidRow(
                                 column(4, sliderInput("slider_percent", "Филтър проценти (%):", min = -1, max = 1, 
                                                       value = c(-0.1, 0.1), step = 0.05))),
                               plotOutput("price_percent")),
                      tabPanel("Промяна на цената (лв)", 
                               fluidRow(
                                 column(4, sliderInput("slider_lv", "Филтър левове (лв):", min = -5, max = 5, 
                                                       value = c(-0.5, 0.5), step = 0.5))),
                               plotOutput("price_currency")),
                      tabPanel("Поскъпващи/Поевтиняващи продукти", 
                               fluidRow(
                                 column(4, sliderInput("slider_exp", "Филтър проценти (%):", min = -1, max = 1, 
                                                       value = c(-0.1, 0.1), step = 0.05))),
                               plotOutput("price_exp"))
                      ))))# %>% shinyjs::hidden())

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
    filter(data, army == input$basket)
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
  
observeEvent(pack(), {
    freezeReactiveValue(input, "product")
    choices <- unique(pack()$product)
    updateSelectInput(inputId = "product", choices = choices)
  })
#----------------------
pack_trend <- reactive(
  pack() %>%
    filter(product == input$product, price_type == input$price_type))

pack_percent <- reactive(
  pack() %>%
    filter(price_type == input$price_type, date >= input$date_range[1] & date <= input$date_range[2]) %>%
    summarise(price_change = (last(price) - first(price)) / first(price), 
              .by = c(army, type, location, product)) %>%
    mutate(product = fct_reorder(product, price_change), col = price_change > 0))

pack_cur <- reactive(
  pack() %>%
    filter(price_type == input$price_type, date >= input$date_range[1] & date <= input$date_range[2]) %>%
    summarise(price_begin = first(price), price_end = last(price), diff = price_end - price_begin,
              col = price_end > price_begin, .by = c(army, location, type, product)) %>% 
    mutate(product = fct_rev(product)))

basket_exp <- reactive(
  basket() %>% 
   filter(price_type == input$price_type, date >= input$date_range[1] & date <= input$date_range[2]) %>%
   summarise(price_change = (last(price, na_rm = T) - first(price, na_rm = T)) / first(price, na_rm = T),
             .by = c(army, type, location, product)) %>%
   filter(!between(price_change, input$slider_exp[1], input$slider_exp[2])) %>%
   mutate(col = price_change > 0, col = factor(col),
             col = fct_recode(col, "Поскъпващи" = "TRUE", "Поевтиняващи" = "FALSE")) %>%
   count(type, location, col) %>%
   mutate(type = fct_rev(type)))
#---------------------------------------------
  output$table <- renderDT(
    data %>%
      filter(product %in% c(input$product_table), price_type == input$price_type) %>%
      datatable(extensions = 'Buttons', rownames = F, filter = "top",
                colnames = c("Кошница" = "army", "Населено място" = "location", "Продуктова група" = "type",
                             "Дата" = "date", "Продукт" = "product", "Разфасовка" = "pack", 
                             "Вид цена" = "price_type",
                             "Цена" = "price"),
                options = list(dom = 'Bfrtip', 
                               buttons = c('copy', 'csv', 'excel', 'pdf', 'print'),
                               pageLength = 100)))
#----------------------------------------
output$price_trend <- renderPlot({

  pack_trend() %>% 
      ggplot(aes(date, price, color = price_type)) +
      geom_point(size = 1.5) +
      geom_line(linewidth = 1) +
      scale_x_date(breaks = "2 months", date_labels = "%b %Y", limits = date_limits) +
      scale_y_continuous(expand = expansion(mult = c(0.01, 0.15))) +
      scale_color_manual(values = colors) +
      geom_text(aes(label = price), check_overlap = T, na.rm = T,
                position = position_dodge(width = 1), vjust = -0.5, size = 3.5) +
      labs(x = NULL, y = glue::glue("Цена (лв/{pack()$pack})"), title = input$product, color = "Вид цена:") +
      theme(text = element_text(size = 14), legend.position = "right",
            axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
      facet_wrap(vars(location))
  }, height = function() input$height, width = 1550, res = 96)

output$price_percent <- renderPlot({
   
  pack_percent() %>% 
    filter(!between(price_change, input$slider_percent[1], input$slider_percent[2])) %>%
    ggplot(aes(price_change, product, fill = col)) +
    geom_col(show.legend = F) +
    scale_fill_manual(values = colors_percent) +
    scale_x_continuous(expand = expansion(mult = c(0.01, 0.40))) +
    geom_text(aes(label = scales::percent(round(price_change, 3))),
              position = position_dodge(width = 1), hjust = -0.1, size = 3.5) +
    labs(y = NULL, x = NULL,
         title = glue::glue("Промяна в цената (%) на продуктите от {input$date_range[1]} до ",
         "{input$date_range[2]}.")) +
    theme(text = element_text(size = 14), axis.text.x = element_blank(), 
          axis.ticks.x = element_blank(), plot.title.position = "plot") +
    facet_wrap(vars(location), ncol = 4)
}, height = function() input$height, width = 1550, res = 96)

output$price_currency <- renderPlot({
  
  pack_cur() %>% 
    filter(!between(diff, input$slider_lv[1], input$slider_lv[2])) %>% 
    ggplot(aes(x = price_begin, xend = price_end, y = product, yend = product)) +
    geom_segment(aes(color = col), show.legend = F, linewidth = 1, 
                 arrow = arrow(ends = "last", length = unit(0.05, "inches"))) +
    scale_color_manual(values = colors_percent) +
    scale_x_log10() +
    geom_text(aes(x = price_begin, y = product, label = round(price_begin, 1)),
                    nudge_x = -0.07, nudge_y = 0, size = 3.5, check_overlap = T) +
    geom_text(aes(x = price_end, y = product, label = round(price_end, 1)),
                    nudge_x = 0.07, nudge_y = 0, size = 3.5, check_overlap = T) +
    labs(y = NULL, x = NULL, 
         title = glue::glue("Промяна в цената на продуктите от {input$date_range[1]} до ", 
                        "{input$date_range[2]}.")) +
    theme(text = element_text(size = 14), axis.text.x = element_blank(), 
          axis.ticks.x = element_blank(), plot.title.position = "plot") +
    facet_wrap(vars(location))
}, height = function() input$height, width = 1550, res = 96)

output$price_exp <- renderPlot({
  
  basket_exp() %>% 
    ggplot(aes(n, type, fill = col)) +
    geom_col(position = position_dodge2(preserve = "single")) +
    scale_fill_manual(values = colors_exp) +
    scale_x_continuous(expand = expansion(mult = c(0.01, 0.15))) +
    geom_text(aes(label = n), position = position_dodge(width = 1), hjust = -0.1, size = 3.5) +
    labs(y = NULL, x = "Брой продукти", fill = "Легенда:",
         title = glue::glue("Брой поскъпващи и поевтиняващи продукти по населени места и продуктови групи от ", 
                   "{input$date_range[1]} до {input$date_range[2]}.")) +
    theme(text = element_text(size = 14), plot.title.position = "plot") +
    guides(fill = guide_legend(reverse = TRUE)) +
    facet_wrap(vars(location), ncol = 4)
}, height = function() input$height, width = 1550, res = 96)
  
session$onSessionEnded(function() {
    stopApp()
  })
}
shinyApp(ui, server)

