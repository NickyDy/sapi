library(tidyverse)
library(shiny)
library(shinyWidgets)
library(DT)
library(nanoparquet)

weekly <- read_parquet("sapi_week.parquet")
date_limits <- c(ymd(first(weekly$date)), ymd(last(weekly$date)))
user_base <- read_rds("user_base.rds")
colors <- c("Минимална" = "#4daf4a", "Средна" = "#ff7f00", "Максимална" = "#e41a1c")
colors_percent <- c("TRUE" = "#00BFC4", "FALSE" = "#F8766D")
colors_exp <- c("Поскъпващи" = "#00BFC4", "Поевтиняващи" = "#F8766D")
price_type_levels <- c("Минимална", "Средна", "Максимална")

find_mode <- function(v) {
  uniqv <- unique(v)
  uniqv[which.max(tabulate(match(v, uniqv)))]}
#---------------------------------------------------------------------
ui <- fluidPage(theme = bslib::bs_theme(base_font = "Liberation Sans", version = 5, bootswatch = "cosmo"),
                
                # shinyauthr::loginUI(id = "login"),
                # div(id = "show-page-content",
                    
         fluidRow(titlePanel(tags$img(src = "logo.png", width = 100, heigth = 100, align = "left"))),
         tags$style(HTML(".js-irs-0 .irs-line {background: white} .js-irs-0 .irs-bar {background: blue}")),
         tags$style(HTML(".js-irs-1 .irs-line {background: green} .js-irs-1 .irs-bar {background: red}")),
         tags$style(HTML(".js-irs-2 .irs-line {background: green} .js-irs-2 .irs-bar {background: red}")),
                    
                    sidebarLayout(
                      sidebarPanel(width = 2,
                                   selectInput("price_type", "Вид цени:", choices = unique(weekly$price_type)),
                                   selectInput("type", "Продуктова група:", choices = NULL),
                                   selectInput("unit", "Мерна единица:", choices = NULL),
                                   selectInput("product", "Продукт:", choices = NULL),
                                   dateRangeInput("date", "Дата (от/до):", language = "bg", 
                                                  weekstart = 1, separator = "до",
                                                  start = first(weekly$date), end = last(weekly$date),
                                                  min = first(weekly$date), max = last(weekly$date)),
                                   sliderInput("height", "Височина на графиката:", 
                                               min = 800, max = 7000, value = 800, step = 100),
                                   selectInput("location", "Област:", multiple = T,
                                                choices = unique(weekly$location), 
                                                selected = c("Благоевград", "Бургас", "Варна", 
                                                              "Велико Търново", "Видин",
                                                              "Враца", "Габрово", "Добрич", "Кърджали", "Кюстендил",
                                                              "Ловеч", "Монтана", "Пазарджик", "Перник", "Плевен",
                                                              "Пловдив", "Разград", "Русе", "Силистра", "Сливен",
                                                              "Смолян", "София", "София област", "Стара Загора",
                                                              "Търговище", "Хасково", "Шумен", "Ямбол"))),
                      mainPanel(
                        tabsetPanel(type = "pills",
                                    tabPanel("Таблица за страната", 
                                             DTOutput("dt_table", width = 1550)),
                                    tabPanel("Ценови тренд за страната",
                                             plotOutput("price_trend_country")),
                                    tabPanel("Таблица по области",
                                             DTOutput("dt_oblasti_table", width = 1550)),
                                    tabPanel("Ценови тренд по области", 
                                             fluidRow(
                                               column(3, selectInput("price_type_obl", "Вид цена:", 
                                                                     choices = c("Минимална", "Средна", "Максимална"), 
                                                                     selected = c("Минимална", "Средна", "Максимална"),
                                                                     multiple = T, width = "100%"))),
                                             plotOutput("price_trend_oblasti")),
                                    tabPanel("Промяна на цената (%)", 
                                             fluidRow(
                                               column(2, selectInput("price_type_perc", "Вид цена:", 
                                                                     choices = c("Минимална", "Средна", "Максимална"), 
                                                                     selected = "Средна")),
                                               column(3, sliderInput("slider_percent", "Филтър проценти (%):", 
                                                min = -1, max = 1, value = c(-0, 0), step = 0.05))),
                                              plotOutput("price_percent")),
                                    tabPanel("Поскъпващи/Поевтиняващи продукти",
                                             fluidRow(
                                               column(2, selectInput("price_type_exp", "Вид цена:", 
                                                choices = c("Минимална", "Средна", "Максимална"), 
                                                selected = "Средна")),
                                               column(4, sliderInput("slider_exp", "Филтър проценти (%):", 
                                                min = -1, max = 1, value = c(-0, 0), step = 0.05))),
                                             plotOutput("price_exp"))
                     ), style ='width: 1500px')))# %>% shinyjs::hidden())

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
  price_type <- reactive({
    filter(weekly, price_type %in% c(input$price_type))
  })
  
  observeEvent(price_type(), {
    freezeReactiveValue(input, "type")
    choices <- unique(price_type()$type)
    updateSelectInput(inputId = "type", choices = choices)
  })
  
  type <- reactive({
    req(input$type)
    filter(price_type(), type %in% c(input$type))
  })
  
  observeEvent(type(), {
    freezeReactiveValue(input, "unit")
    choices <- unique(type()$unit)
    updateSelectInput(inputId = "unit", choices = choices)
  })

  unit <- reactive({
    req(input$unit)
    filter(type(), unit %in% c(input$unit))
  })
  
  observeEvent(unit(), {
    freezeReactiveValue(input, "product")
    choices <- unique(unit()$product)
    updateSelectInput(inputId = "product", choices = choices)
  })
  
  product <- reactive({
    req(input$product)
    filter(unit(), product %in% c(input$product))
  })
#--------------------------
  dt_country <- reactive({
    
    product() %>% 
      filter(product %in% c(input$product), 
             location %in% c(input$location),
             date >= input$date[1] & date <= input$date[2]) %>% 
      group_by(price_type, type, unit, prices, product) %>% 
      summarise(
        'Средна' = round(mean(price), 1),
        'Медиана' = round(median(price), 1),
        'Мода' = round(find_mode(price), 1),
        'Стандартно отклонение' = round(sd(price), 2),
        'Стандартно отклонение (%)' = round(sd(price) / abs(mean(price)), 2),
        'Минимална' = round(min(price), 1),
        'Максимална' = round(max(price), 1)) %>% 
      ungroup() %>% 
      select(`Вид цена` = prices, Средна, Медиана, Мода, 
             `Стандартно отклонение`, `Стандартно отклонение (%)`,
             Минимална, Максимална)
    
      # gt() %>% 
      # fmt_number(decimals = 2) %>% 
      # fmt_percent(columns = c('Стандартно отклонение (%)')) %>% 
      # tab_header(title = paste0(input$product, " (", input$unit, ")")) %>% 
      # data_color(columns = `Вид цена`, method = "factor", palette = colors)
  })
  
  output$dt_table <- renderDT(
    
    dt_country() %>% 
      datatable(rownames = F,
                # colnames = c("Седмица" = "date",
                #              "Населено място" = "location",
                #              "Източник на цените" = "source",
                #              "Продуктова група" = "type",
                #              "Продукт" = "product",
                #              "Грамаж" = "unit",
                #              "Цена" = "price"), 
                options = list(dom = 'Brtip', pageLength = 100)) %>% 
      formatStyle("Вид цена", backgroundColor = styleEqual(price_type_levels, colors)))
#---------------------------------------------------------------------------
  dt_oblasti <- reactive({
    
    product() %>% 
      filter(product %in% c(input$product), 
             location %in% c(input$location),
             date >= input$date[1] & date <= input$date[2]) %>% 
      group_by(location, price_type, type, unit, prices, product) %>% 
      summarise(
        'Средна' = round(mean(price), 1),
        'Медиана' = round(median(price), 1),
        'Мода' = round(find_mode(price), 1),
        'Стандартно отклонение' = round(sd(price), 2),
        'Стандартно отклонение (%)' = round(sd(price) / abs(mean(price)), 2),
        'Минимална' = round(min(price), 1),
        'Максимална' = round(max(price), 1)) %>% 
      ungroup() %>% 
      select(`Вид цена` = prices, `Област` = location, Средна, Медиана, Мода, 
             `Стандартно отклонение`, `Стандартно отклонение (%)`,
             Минимална, Максимална) %>% 
      arrange(`Вид цена`)
    
      # gt() %>% 
      # fmt_number(decimals = 2) %>% 
      # fmt_percent(columns = c('Стандартно отклонение (%)')) %>% 
      # tab_header(title = paste0(input$product, " (", input$unit, ")")) %>% 
      # cols_width(
      #   `Вид цена` ~ px(200),
      #   `Област` ~ px(150),
      #   Средна ~ px(100),
      #   Медиана ~ px(100),
      #   Мода ~ px(100),
      #   `Стандартно отклонение` ~ px(250),
      #   `Стандартно отклонение (%)` ~ px(250),
      #   Минимална ~ px(150),
      #   Максимална ~ px(150)) %>%
      # opt_interactive(use_sorting = T, page_size_default = 28, use_pagination = F, 
      #                 use_pagination_info = F, use_compact_mode = T) %>% 
      # data_color(columns = `Вид цена`, method = "factor", palette = colors)
  })
  
  output$dt_oblasti_table <- renderDT(
    
    dt_oblasti() %>% 
      datatable(rownames = F,
                # colnames = c("Седмица" = "date",
                #              "Населено място" = "location",
                #              "Източник на цените" = "source",
                #              "Продуктова група" = "type",
                #              "Продукт" = "product",
                #              "Грамаж" = "unit",
                #              "Цена" = "price"), 
                options = list(dom = 'Brtip', pageLength = 100)) %>% 
      formatStyle("Вид цена", backgroundColor = styleEqual(price_type_levels, colors)))
  
  # output$gt_table <- render_gt({expr = gt_country()}, width = 1550)
  # output$gt_oblasti_table <- render_gt({expr = gt_oblasti()}, width = 1550)
  #-----------------------------------------
  output$price_trend_country <- renderPlot({
    product() %>%
      filter(product %in% c(input$product), 
             location %in% c(input$location),
             date >= input$date[1] & date <= input$date[2]) %>% 
      group_by(date, prices) %>% 
      summarise(price_mean = mean(price)) %>% 
      ungroup() %>% 
      ggplot(aes(date, price_mean, color = prices)) +
      geom_point(size = 1.5) +
      geom_line(linewidth = 1) +
      scale_x_date(breaks = "1 week", date_labels = "%V/%Y", limits = date_limits) +
      scale_y_continuous(expand = expansion(mult = c(0.01, 0.15))) +
      scale_color_manual(values = colors) +
      geom_text(aes(label = round(price_mean, 2)), check_overlap = T, na.rm = T,
                position = position_dodge(width = 1), vjust = -0.5, size = 3.5) +
      labs(x = "Седмица/Година", y = glue::glue("Средна цена ({unit()$unit})"), 
           title = input$product, color = "Вид цена:") +
      guides(color = guide_legend(reverse = TRUE)) +
      theme(text = element_text(size = 14), 
            axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
            axis.title = element_text(hjust = 1))
  }, height = 800, width = 1550, res = 96)
  
  output$price_trend_oblasti <- renderPlot({
    product() %>%
      filter(product %in% c(input$product), 
             location %in% c(input$location),
             prices %in% c(input$price_type_obl),
             date >= input$date[1] & date <= input$date[2]) %>% 
      ggplot(aes(date, price, color = prices)) +
      geom_point(size = 1) +
      geom_line(linewidth = 0.5) +
      scale_x_date(breaks = "2 weeks", date_labels = "%V/%Y", limits = date_limits) +
      scale_y_continuous(expand = expansion(mult = c(0.01, 0.15))) +
      scale_color_manual(values = colors) +
      geom_text(aes(label = price), check_overlap = T, na.rm = T,
                position = position_dodge(width = 1), vjust = -0.5, size = 3) +
      labs(x = "Седмица/Година", y = glue::glue("Цена ({unit()$unit})"), 
           title = input$product, color = "Вид цена:") +
      theme(text = element_text(size = 14), legend.position = "right", 
            axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
            axis.title = element_text(hjust = 1)) +
      guides(color = guide_legend(reverse = TRUE)) +
      facet_wrap(vars(location))
  }, height = 800, width = 1550, res = 96)
  
  output$price_percent <- renderPlot({
    
    type() %>%
      filter(prices %in% c(input$price_type_perc),
             date >= input$date[1] & date <= input$date[2]) %>%
      summarise(price_change = (last(price, na_rm = T) - first(price, na_rm = T)) / first(price, na_rm = T), 
                .by = c(price_type, type, location, product)) %>%
      mutate(product = fct_reorder(product, price_change), col = price_change > 0) %>% 
      filter(!between(price_change, input$slider_percent[1], input$slider_percent[2])) %>%
      ggplot(aes(price_change, product, fill = col)) +
      geom_col(show.legend = F) +
      scale_fill_manual(values = colors_percent) +
      scale_x_continuous(expand = expansion(mult = c(0.01, 0.40))) +
      geom_text(aes(label = scales::percent(round(price_change, 3))),
                position = position_dodge(width = 1), hjust = -0.1, size = 3.5) +
      labs(y = NULL, x = NULL,
           title = glue::glue("Промяна в цената (%) на продуктите от {input$date[1]} до ",
                              "{input$date[2]}.")) +
      theme(text = element_text(size = 14), axis.text.x = element_blank(), 
            axis.ticks.x = element_blank()) +
      facet_wrap(vars(location), ncol = 4)
  }, height = function() input$height, width = 1550, res = 96)
  
  output$price_exp <- renderPlot({
    
    price_type() %>% 
      filter(prices %in% c(input$price_type_exp), date >= input$date[1] & date <= input$date[2]) %>%
      summarise(price_change = (last(price, na_rm = T) - first(price, na_rm = T)) / first(price, na_rm = T),
                .by = c(price_type, type, location, product)) %>%
      filter(!between(price_change, input$slider_exp[1], input$slider_exp[2])) %>%
      mutate(col = price_change > 0, col = factor(col),
             col = fct_recode(col, "Поскъпващи" = "TRUE", "Поевтиняващи" = "FALSE")) %>%
      count(type, location, col) %>%
      mutate(type = fct_rev(type)) %>% 
      ggplot(aes(n, type, fill = col)) +
      geom_col(position = position_dodge2(preserve = "single")) +
      scale_fill_manual(values = colors_exp) +
      scale_x_continuous(expand = expansion(mult = c(0.01, 0.15))) +
      geom_text(aes(label = n), position = position_dodge(width = 1), hjust = -0.1, size = 3.5) +
      labs(y = NULL, x = "Брой продукти", fill = "Легенда:",
           title = glue::glue("Брой поскъпващи и поевтиняващи продукти от ", 
                              "{input$date[1]} до {input$date[2]}.")) +
      theme(text = element_text(size = 14)) +
      guides(fill = guide_legend(reverse = TRUE)) +
      facet_wrap(vars(location))
  }, height = function() input$height, width = 1550, res = 96)
  
  session$onSessionEnded(function() {
    stopApp()
  })
}
shinyApp(ui, server)

