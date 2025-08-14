library(tidyverse)
library(shiny)
library(shinyWidgets)
library(DT)

levels <- c("Zasiti", "VMV", "Kaufland", "Taraba", "T MARKET", "Superbag", "Shop24", "Gladen",
            "BulMag", "Trista", "Морски дар", "Randi", "Наслада", "Rusebag", "Бакалийка", "Bestmart")
colors <- c("#984ea3", "#4daf4a", "#e41a1c", "#8dd3c7", "#ffed6f", "#bebada", "#fb8072",
            "#2ecc71", "#fdb462", "#b3de69", "blue", "pink", "#bc80bd", "#ccebc5", "midnightblue", "#00FFFF")
colors_percent <- c("TRUE" = "#00BFC4", "FALSE" = "#F8766D")

old_df <- read_rds("old_df.rds") %>% 
  filter(!source == "САПИ") %>% arrange(date)

data <- read_csv("weakly_6_2025.csv") %>%
  mutate(source = factor(source, levels = levels)) %>% 
  mutate(date = format(date, "%V")) %>% distinct()
#user_base <- read_rds("user_base.rds")
#----------------------------------------------------------------------
ui <- fluidPage(
  theme = bslib::bs_theme(base_font = "Liberation Sans", version = 5, bootswatch = "cosmo"),
                
                # shinyauthr::loginUI(id = "login"),
                # div(id = "show-page-content",

                    fluidRow(titlePanel(tags$img(src = "logo.png", width = 100, heigth = 100, align = "left"))),
                    
                    sidebarLayout(
                      sidebarPanel(width = 2,
                                   downloadButton("download"),
                                   textInput("product", "Продукт:", value = "",
                                     placeholder = "Въведете ключова дума"),
                                   selectInput("unit", "Грамаж:", choices = unique(data$unit), multiple = T),
                                   numericRangeInput("price", "Цена:", value = c(0, max(data$price)), 
                                     separator = " до "),
                                   selectInput("sort", "Сортиране по:",
                                     choices = c("Населено място" = "location",
                                                 "Източник на цените" = "source",
                                                 "Продуктова група" = "type" ,
                                                 "Продукт" = "product",
                                                 "Грамаж" = "unit",
                                                 "Цена" = "price"),
                                     selected = "price"),
                                   checkboxInput("desc", "Обратно сортиране?"),
                                   checkboxGroupInput("location", "Населено място:", 
                                     choices = unique(data$location), 
                                     selected = c("Благоевград", "Бургас", "Варна", 
                                                  "Варна, Шумен, Търговище", "Велико Търново", "Видин",
                                                  "Враца", "Габрово", "Добрич", "Кърджали", "Кюстендил",
                                                  "Ловеч", "Монтана", "Пазарджик", "Перник", "Плевен",
                                                  "Пловдив", "Разград", "Русе", "Силистра", "Сливен",
                                                  "Смолян", "София", "София област", "Стара Загора",
                                                  "Търговище", "Хасково", "Цялата страна", "Шумен",
                                                  "Ямбол")),
                                   checkboxGroupInput("market", "Източник на цените:", 
                                     choices = unique(data$source), 
                                     selected = c("Zasiti", "VMV", "Taraba", 
                                                  "T MARKET", "Superbag", "Shop24", "Kaufland", 
                                                  "Gladen", "BulMag", "Trista", "Морски дар", "Randi",
                                                  "Наслада", "Rusebag", "Бакалийка", "Bestmart")),
                                   checkboxGroupInput("product_group", "Продуктова група:",
                                     choices = unique(data$type), 
                                     selected = c("Бакалия", "Брашно и хляб",
                                                  "Варива", "Замразени храни",
                                                  "Кафе и чай", "Колбаси", "Консерви",
                                                  "Месо и месни продукти", 
                                                  "Мляко и млечни продукти",
                                                  "Напитки", "Плодове и зеленчуци",
                                                  "Риба", "Сладки и солени храни",
                                                  "Специални храни", "Разни"))),
                      mainPanel(
                        tabsetPanel(type = "pills",
                          tabPanel("Таблица (продукти)", 
                            DTOutput("dt_table", width = 1550)),
                          tabPanel("Ценови тренд",
                            fluidRow(
                              column(2, selectInput("price_source", "Източник на цените:", 
                              choices = unique(old_df$source))),
                              column(3, selectInput("g_location", "Населено място:", choices = NULL)),
                              column(3, selectInput("g_type", "Продуктова група:", choices = NULL)),
                              column(2, selectInput("g_unit", "Грамаж:", choices = NULL))),
                          fluidRow(
                            column(7, selectInput("g_product", "Продукт:", choices = NULL, width = "100%")),
                              column(3, dateRangeInput("date_range", "Дата (от/до):", language = "bg", 
                                        weekstart = 1, separator = "до",
                                        start = first(old_df$date), end = last(old_df$date),
                                        min = first(old_df$date), max = last(old_df$date))),
                            plotOutput("price_trend"))),
                          tabPanel("Инфлация (%)",
                                   fluidRow(
                                     column(2, selectInput("inf_price_source", "Източник на цените:", 
                                                           choices = unique(old_df$source))),
                                     column(3, selectInput("inf_location", "Населено място:", choices = NULL)),
                                     column(3, selectInput("inf_type", "Продуктова група:", choices = NULL)),
                                     column(2, selectInput("inf_unit", "Грамаж:", choices = NULL))),
                                   fluidRow(
                                     sliderInput("height", "Височина на графиката:", 
                                                 min = 800, max = 7000, value = 800, step = 100),
                                     column(3, dateRangeInput("date_range_inf", "Дата (от/до):", language = "bg", 
                                                              weekstart = 1, separator = "до",
                                                              start = "2024-03-19", end = last(old_df$date),
                                                              min = "2024-03-19", max = last(old_df$date))),
                                     plotOutput("inf_price_trend")))
                        )))) #%>% shinyjs::hidden())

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
  debounced <- reactive({
    input$product
  }) %>% debounce(1000)
  
  online <- reactive({
    
    validate(need(input$product != "", "Моля, въведете продукт и грамаж!"))
    
    data %>% 
      filter(source %in% c(input$market), type %in% c(input$product_group), 
             location %in% c(input$location),
             str_detect(product, regex(debounced(), ignore_case = TRUE)))
  })
  
  observeEvent(online(), {
    freezeReactiveValue(input, "unit")
    choices <- unique(online()$unit)
    updateSelectInput(inputId = "unit", choices = choices)
  })
  
  online_unit <- reactive({
    
    validate(need(input$unit != "", "Моля, въведете продукт и грамаж!"))
    
    online() %>% 
      filter(unit %in% c(input$unit))
  })
  
  online_price <- reactive({
    
    validate(need(input$price[1] != "", "Моля, въведете цена!"))
    validate(need(input$price[2] != "", "Моля, въведете цена!"))
    
    online_unit() %>% 
      filter(price >= input$price[1] & price <= input$price[2])
  })
  
  sorted <- reactive({
    if (input$desc) {
      arrange(online_price(), desc(.data[[input$sort]]))
    } else {
      arrange(online_price(), .data[[input$sort]])
    }
  })

  output$dt_table <- renderDT(
    
    sorted() %>% 
      datatable(rownames = F,
                colnames = c("Седмица" = "date",
                             "Населено място" = "location",
                             "Източник на цените" = "source",
                             "Продуктова група" = "type",
                             "Продукт" = "product",
                             "Грамаж" = "unit",
                             "Цена" = "price"), 
                options = list(dom = 'Brtip', pageLength = 100)) %>% 
      formatRound("Цена", digits = 1) %>% 
      formatStyle("Източник на цените", 
                  backgroundColor = styleEqual(levels, colors)))
#---------------------------------------------------------------
price_source <- reactive({
   filter(old_df, source == input$price_source)
 })
 
 observeEvent(price_source(), {
   freezeReactiveValue(input, "g_location")
   choices <- unique(price_source()$location)
   updateSelectInput(inputId = "g_location", choices = choices)
 })
 
 g_location <- reactive({
   req(input$g_location)
   filter(price_source(), location == input$g_location)
 })
 
 observeEvent(g_location(), {
   freezeReactiveValue(input, "g_type")
   choices <- unique(g_location()$type)
   updateSelectInput(inputId = "g_type", choices = choices)
 })
 
 g_type <- reactive({
   req(input$g_type)
   filter(g_location(), type == input$g_type)
 })
 
 observeEvent(g_type(), {
   freezeReactiveValue(input, "g_unit")
   choices <- unique(g_type()$unit)
   updateSelectInput(inputId = "g_unit", choices = choices)
 })
 
 g_unit <- reactive({
   req(input$g_unit)
   filter(g_type(), unit == input$g_unit)
 })
 
 observeEvent(g_unit(), {
   freezeReactiveValue(input, "g_product")
   choices <- unique(g_unit()$product)
   updateSelectInput(inputId = "g_product", choices = choices)
 })

 g_product <- reactive({
   req(input$g_product)
   filter(g_unit(), product == input$g_product)
 })
 
output$price_trend <- renderPlot({
   g_product() %>%
     filter(date >= input$date_range[1] & date <= input$date_range[2]) %>%
     ggplot(aes(date, price)) +
     geom_line() +
     geom_point() +
     geom_text(aes(label = price), 
               position = position_dodge(width = 1), vjust = -0.5, size = 3.5) +
     scale_x_date(breaks = "1 month", date_labels = "%V/%Y") +
     labs(y = "Цена (лв)", x = NULL, title = input$g_product) +
     theme(text = element_text(size = 14), 
           axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))
 }, height = 600, width = 1550, res = 96)
#----------------------------------------
 new_old_df <- reactive({
   
   old_df %>% 
   filter(date >= input$date_range_inf[1] & date <= input$date_range_inf[2]) %>%
   summarise(price_change = (last(price, na_rm = T) - first(price, na_rm = T)) / first(price, na_rm = T), 
             .by = c(location, source, type, unit, product)) %>% 
   filter(price_change != 0) %>%
   mutate(product = fct_reorder(product, price_change), col = price_change > 0)
   
   })
   
 inf_price_source <- reactive({
   filter(new_old_df(), source == input$inf_price_source)
 })
 
 observeEvent(inf_price_source(), {
   freezeReactiveValue(input, "inf_location")
   choices <- unique(inf_price_source()$location)
   updateSelectInput(inputId = "inf_location", choices = choices)
 })
 
 inf_location <- reactive({
   req(input$inf_location)
   filter(inf_price_source(), location == input$inf_location)
 })
 
 observeEvent(inf_location(), {
   freezeReactiveValue(input, "inf_type")
   choices <- unique(inf_location()$type)
   updateSelectInput(inputId = "inf_type", choices = choices)
 })
 
 inf_type <- reactive({
   req(input$inf_type)
   filter(inf_location(), type == input$inf_type)
 })
 
 observeEvent(inf_type(), {
   freezeReactiveValue(input, "inf_unit")
   choices <- unique(inf_type()$unit)
   updateSelectInput(inputId = "inf_unit", choices = choices)
 })
 
 inf_unit <- reactive({
   req(input$inf_unit)
   filter(inf_type(), unit == input$inf_unit)
 })
 
 output$inf_price_trend <- renderPlot({
   
   inf_unit() %>% 
     ggplot(aes(price_change, product, fill = col)) +
     geom_col(show.legend = F) +
     scale_fill_manual(values = colors_percent) +
     scale_x_continuous(expand = expansion(mult = c(0.01, 0.10))) +
     geom_text(aes(label = scales::percent(price_change, accuracy = 1)),
               position = position_dodge(width = 1), hjust = -0.1, size = 3.5) +
     labs(y = NULL, x = NULL,
          title = glue::glue("Промяна в цената (%) на продуктите от {input$date_range_inf[1]} до ",
                             "{input$date_range_inf[2]}.")) +
     theme(text = element_text(size = 14), axis.text.x = element_blank(), 
           axis.ticks.x = element_blank())
   
 }, height = function() input$height, width = 1550, res = 96)
 
 #-----------------------------------
  output$download <- downloadHandler(
    filename = function() {
      paste0(input$dataset, ".csv")
    },
    content = function(file) {
      write_csv(sorted(), file)
    })
  
  session$onSessionEnded(function() {
    stopApp()
  })
}

shinyApp(ui, server)
