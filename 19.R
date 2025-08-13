library(shiny)
library(shinydashboard)
library(readxl)
library(ggplot2)
library(dplyr)
library(tidyr)
library(purrr)
library(DT)
library(plotly)
library(lubridate)
options(shiny.maxRequestSize = 30 * 1024^2)
 
ui <- dashboardPage(
  dashboardHeader(
    title = "داشبورد خط مقصود(آزمایشی)"#,
   # tags$li(class = "dropdown",    
   #         tags$style(HTML(".ms-pourmohammad { font-weight: bold; padding: 10px; color: white; }")),
   #         tags$span("Created by Ms. Pourmohammad", class = "ms-pourmohammad"))
  ),
  dashboardSidebar(
    ## 👇 اضافه کردن لوگو در پایین سایدبار
    tags$div(
      style = "width: 100%; text-align: center; padding: 5px;",
      tags$img(src = "logo.png", height = "80px", style = "opacity: 0.99;")
    ),
    fileInput("file", "1- فایل خود را بارگزاری کنید", accept = ".xlsx"),
    
    dateRangeInput("date_filter", 
                   "2-بازه زمانی موردنظر را وارد کنید", 
                   start = NULL, 
                   end = NULL, 
                   format = "yyyy-mm-dd", 
                   language = "fa",
                   separator = " تا ",
                   width = "100%"),
    
    helpText("برای مثال 10-02-1404 تا 10-01-1404"),
    
    uiOutput("tab_selector")
  ),
  dashboardBody( 
    uiOutput("main_ui"),
    tags$style(HTML("
      .box {
        font-family: 'B Nazanin', Tahoma;
      }
      .shiny-output-error {
        color: #ff0000;
        font-weight: bold;
      }
    "))
  )
)


server <- function(input, output, session) {
  sheets_data <- reactiveVal(list())
  cleaned_data <- reactiveVal(list())
  
  clean_data <- function(df) {
    threshold <- ncol(df) * 0.8
    df <- df[rowSums(is.na(df)) < threshold, ]
    df <- df %>% mutate(across(where(is.numeric), ~replace_na(., 0)))
    return(df)
  }
  
  observeEvent(input$file, {
    req(input$file)
    tryCatch({
      sheet_names <- excel_sheets(input$file$datapath)
      
      data_list <- map(sheet_names, function(sheet) {
        df <- read_excel(input$file$datapath, sheet = sheet)
        df <- clean_data(df)
        if ("تاریخ" %in% colnames(df)) {
          df$تاریخ <- as.Date(df$تاریخ)
        }
        return(df)
        
      })
      
      names(data_list) <- sheet_names
      sheets_data(data_list)
      cleaned_data(data_list)
      
      # تعیین بازه تاریخ
      all_dates <- unlist(
        map(data_list, ~ if ("تاریخ" %in% names(.x)) .x$تاریخ else NULL)
      )
      all_dates <- as.Date(all_dates[!is.na(all_dates)])
      
      if (length(all_dates) > 0) {
        updateDateRangeInput(session, "date_filter", 
                             start = min(all_dates), 
                             end = max(all_dates),
                             min = min(all_dates),
                             max = max(all_dates))
      }
     
      showNotification("فایل با موفقیت بارگذاری و پاکسازی شد.", type = "message")
    }, error = function(e) {
      showNotification(paste("خطا در بارگذاری فایل:", e$message), type = "error")
    })
  })
  
  filtered_data <- reactive({
    req(input$selected_tab)
    df <- cleaned_data()[[input$selected_tab]]
    if ("تاریخ" %in% names(df)) {
      df$تاریخ <- as.Date(df$تاریخ)
      if (!is.null(input$date_filter)) {
        df <- df %>% filter(تاریخ >= input$date_filter[1], تاریخ <= input$date_filter[2])
      }
    }
    df
  })
  
  
  output$tab_selector <- renderUI({
    req(sheets_data())
    selectInput("selected_tab", "3- ایستگاه موردنظر را انتخاب کنید", choices = c("Executive Summary", names(sheets_data())))
  })
  
  # شیت‌ها و ستون‌های موردنظر برای هر کدام
  # تعریف شیت‌ها و ستون‌های مرتبط
  target_sheets <- list(
    dekor = c("مقدار اجرا", "تاریخ", "نام کالا", "مقدار برنامه"),
    bastebandi = c("نام محصول", "تاریخ", "آمار", "نوع بسته بندی"),
    tarmimi = c("نام طرح", "تاریخ", "تعداد", "درجه"),
    Rsidmvqt = c("نام کالا", "تاریخ", "تاریخ رسید موقت", "تاریخ درخواست"),
    Havalefrosh = c("نام کالا", "تاریخ سند", "مقدار به واحد اصلی", "واحد سنجش اصلی"),
    kolsefarsh = c("تاریخ ثبت سفارش", "نام لیدر", "نام مشتری", "کد محصول")
  )
  
  # خروجی برای هر شیت (جستجو)
  observe({
    lapply(names(target_sheets), function(sheet_name) {
      output[[paste0("table_", sheet_name)]] <- DT::renderDataTable({
        req(input$search_btn)
        req(input$order_search)
        all_data <- cleaned_data()
        if (!sheet_name %in% names(all_data)) return(NULL)
        df <- all_data[[sheet_name]]
        if (!"شماره سفارش" %in% names(df)) return(NULL)
        matched <- df[df$`شماره سفارش` == input$order_search, ]
        if (nrow(matched) == 0) return(NULL)
        
        cols <- intersect(target_sheets[[sheet_name]], colnames(matched))
        DT::datatable(matched[, cols, drop = FALSE], 
                      options = list(pageLength = 5), 
                      caption = paste("شیت:", sheet_name))
      })
    })
  })
  
  
  output$data_summary_ui <- renderUI({
    req(input$selected_tab)
    df <- cleaned_data()[[input$selected_tab]]
    
    box(
      title = paste("خلاصه داده‌های", input$selected_tab),
      width = 12,
      status = "info",
      solidHeader = TRUE,
      # اضافه کردن استایل برای رنگ سیاه متن
      style = "color: black;",
      p(paste("تعداد ردیف‌ها:", nrow(df))),
      p(paste("تعداد ستون‌ها:", ncol(df))),
      p(paste("تعداد مقادیر NA باقیمانده:", sum(is.na(df)))),
      p(paste("تعداد مقادیر صفر:", sum(df == 0, na.rm = TRUE)))
    )
  })
  
  
  output$main_ui <- renderUI({
    req(input$selected_tab)
    tab_name <- input$selected_tab
    
    if (tab_name == "doughabi") {
      uiOutput("dougabi_ui")
    } else if (tab_name == "iso") {
      uiOutput("iso_ui")  # 👉 اضافه کردن رابط کاربری ایزو
    } else if (tab_name == "rikhtegari") {
      uiOutput("R_ui")  # 👉 اضافه کردن رابط کاربری ریخته گری 
    } else if (tab_name == "Pardakht") {
      uiOutput("par_ui")  # 👉 اضافه کردن رابط کاربری پرداخت
    } else if(tab_name == "koure-biscuit"){
      uiOutput("bargiri_ui")# 👉 اضافه کردن رابط کاربری باگیری کوره 
    }else if(tab_name == "laab"){
      uiOutput("laab_ui")# 👉 اضافه کردن رابط کاربری لعاب 
    }else if(tab_name == "sangzani"){
      uiOutput("sangzani_ui")# 👉 اضافه کردن رابط کاربری سنگزنی 
    }else if(tab_name == "anbarmianiRESID"){
      uiOutput("rsid_ui")# 👉 اضافهکردن رابط کاربری انبارمیانی  
    }else if(tab_name == "havale"){
      uiOutput("havale_ui")# 👉 اضافه کردن رابط کاربری حواله انبار
    }else if(tab_name == "Executive Summary") {
        uiOutput("executive_ui")
    }else if(tab_name == "dekor") {
      uiOutput("dekor_ui")
    }else if(tab_name == "koreDekor") {
      uiOutput("kore_dekor")
    }else if(tab_name == "bastebandi") {
      uiOutput("bastebandi_ui")
    }else if(tab_name == "kolsefarsh") {
      uiOutput("kolsefarsh_ui")
    }else {
      tagList(
        box(
          title = paste("نمایش داده‌ها برای شیت:", tab_name),
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          tabsetPanel(
            tabPanel("جدول داده‌ها", div(style = 'overflow-x: auto', tableOutput("data_table"))),
            tabPanel("نمودارها", 
                     plotOutput("data_plot"),
                     plotOutput("missing_data_plot")),
            tabPanel("آمار توصیفی", verbatimTextOutput("summary_stats"))
          )
        )
      )
    }
  })
  # UI مخصوص دوغابی
  output$dougabi_ui <- renderUI({
    tagList(
      box(
        width = 12,
        status = "info",
        solidHeader = TRUE,
        div(
          style = "font-family: Tahoma, sans-serif; direction: rtl; font-size: 14px; color: #444; line-height: 1.5; padding: 15px;",
          HTML(
            "
          <p>در این بخش، آنالیز واحد پرس دوغابی ارائه شده است. با استفاده از تب‌های مختلف می‌توانید:</p>
          <ul>
            <li><b>تحلیل تولید:</b> روند تولید، تولید به تفکیک آیتم، دستگاه، بدنه و عملکرد دستگاه های پرس دوغابی و مقایسه‌ها را مشاهده کنید.</li>
            <li><b>تحلیل ضایعات:</b> میزان ضایعات و عوامل موثر بر آن را بررسی نمایید.</li>
            <li><b>تحلیل توقفات:</b> دلایل توقفات و آیتم ازدست رفته مشخص شده‌اند.</li>
            <li><b>تحلیل کلی:</b> مقایسه کلی ایستگاه ها و جمعبندی وضعیت واحد پرس دوغابی.</li>
          </ul>
          "
          )
        )
      ),
      
      tabsetPanel(
        tabPanel("تحلیل تولید",
                 fluidRow(
                   box(plotlyOutput("dougabi_combined_plot"), width = 12),
                   box(htmlOutput("production_doughabi_analysis"), width = 12)
                 ),
                 fluidRow(
                   box(plotlyOutput("dougabi_vs_chinese_item"), width = 12)
                 ),
                 fluidRow(
                   box(plotlyOutput("dougabi_machine_production"), width = 6),
                   box(plotlyOutput("dougabi_vs_body"), width = 6)
                 ),
                 fluidRow(
                   box(plotlyOutput("D_plot_Press_13_1"), width = 12),
                   box(htmlOutput("press_13_1_analysis"), width=12)
                 ),
                 fluidRow(
                   box(plotlyOutput("D_plot_Press_13_2"), width = 12),
                   box(htmlOutput("press_13_2_analysis"),width= 12)
                 ),
                 fluidRow(
                   box(plotlyOutput("D_plot_Press_14_1"), width = 12),
                   box(htmlOutput("press_14_1_analysis"),width= 12)
                 ),
                 fluidRow(
                   box(plotlyOutput("D_plot_Press_14_2"), width = 12),
                   box(htmlOutput("press_14_2_analysis"),width= 12)
                 ),
                 fluidRow(
                   box(plotlyOutput("D_plot_Press_225_05"), width = 12),
                   box(htmlOutput("press_225_05_analysis"),width= 12)
                 ),
                 fluidRow(
                   box(plotlyOutput("D_plot_Press_225_06"), width = 12),
                   box(htmlOutput("press_225_06_analysis"),width= 12)
                 ),
                 fluidRow(
                   box(plotlyOutput("D_plot_Press_225_07"), width = 12),
                   box(htmlOutput("press_225_07_analysis"),width= 12)
                 ),
                 fluidRow(
                   box(plotlyOutput("D_plot_Press_225_11"), width = 12),
                   box(htmlOutput("press_225_11_analysis"),width= 12)
                 ),
                 fluidRow(
                   box(plotlyOutput("D_plot_Press_225_12"), width = 12),
                   box(htmlOutput("press_225_12_analysis"),width= 12)
                 ),
                 fluidRow(
                   box(plotlyOutput("dougabi_shift_vs_production"), width = 12),
                   box(htmlOutput("dougabi_shift_analysis"), width = 12)
                 ),
                 fluidRow(
                   box(plotlyOutput("dougabi_vs_operator"), width =12)
                 )
        ),
        
        tabPanel("تحلیل ضایعات",
                 fluidRow(
                   box(plotlyOutput("dougabi_defect_time_series"), width = 12),
                   box(htmlOutput("dougabi_defect_analysis"), width=12)
                 ),
                 fluidRow(
                   box(plotlyOutput("dougabi_z_vs_chinese_item"), width = 12)
                 ),
                 fluidRow(
                   box(plotlyOutput("dougabi_Z_machine_production"), width = 6),
                   box(plotlyOutput("dougabi_Z_vs_body"), width = 6)
                 ),
                 fluidRow(
                   box(plotlyOutput("D_Z_combined_plot_"), width = 12)
                 ), 
                 fluidRow(
                   box(plotlyOutput("dougabi_shift_defected_production"), width = 12),
                   box(htmlOutput("dougabi_shift_defected_analysis"), width=12)
                 ),
                 fluidRow(
                   box(plotlyOutput("dougabi_operator_vs_defect"), width = 12)
                 )
        ),
        
        tabPanel("تحلیل توقفات",
                 fluidRow(
                   box(plotlyOutput("dougabi_downtime"), width = 12),
                   box(htmlOutput("downtime_rate"), width= 12)
                 ),
                 fluidRow(
                   box(plotlyOutput("dougabi_downtime_item"), width = 12)
                 )
        ),
        
        tabPanel("تحلیل کلی",
                 fluidRow(
                   box(plotlyOutput("dougabi_comparison_tolid"), width = 18)
                 )
        )
      )
    )
  })
  
  
  # UI مخصوص ISO
  output$iso_ui <- renderUI({
    tagList(
      box(
        title = "واحد پرس ایزواستاتیک",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        tabsetPanel(
          tabPanel(" تحلیل تولید",
                   fluidRow(
                     box(plotlyOutput("iso_combined_plot"), width = 12),
                     box(htmlOutput("production_iso_analysis"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_vs_chinese_item"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_machine_production"), width = 6),
                     box(plotlyOutput("iso_vs_body"), width = 6)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_plot_device_400_1"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_plot_device_400_2"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_plot_device_600_1"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_plot_device_600_2"), width = 12)
                   ),
                   fluidRow( 
                     box(plotlyOutput("iso_plot_device_600_3"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_plot_device_900_1"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_plot_device_900_2"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_item_vs_production_boxplot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_day_vs_production_boxplot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("نمودار در دست توسعه"), width = 6)
                   )
                   
          ),
          tabPanel("تحلیل ضایعات",
                   fluidRow(
                     box(plotlyOutput("iso_Z_combined_plot"), width = 12), 
                     box(htmlOutput("iso_combind_plot_analysis"), width=12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_Z_vs_chinese_item"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_Z_vs_body"), width = 6),
                     box(plotlyOutput("iso_Z_machine_production"), width = 6)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_Z_combined_plot_"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_Z_item_vs_production_boxplot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_Z_day_vs_production_boxplot"), width = 12)
                   )
          ),
          tabPanel("تحلیل توقفات",
                   fluidRow(
                     box(plotlyOutput("iso_stop_by_type_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_stop_combined_plot_"), width = 12)
                   )
          ),
          tabPanel("تحلیل کلی",
                   fluidRow(
                     box(plotlyOutput("iso_comparison_tolid"), width = 12)
                   ),
                   fluidRow(
                     box(DT::dataTableOutput(""), width = 12)
                   )
          )
        )
      )
    )
  })
  # UI مخصوص ریخته گری
  output$R_ui <- renderUI({
    tagList(
      box(
        title = "واحد ریخته گری",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        tabsetPanel(
          tabPanel(" تحلیل تولید",
                   fluidRow(
                     box(plotlyOutput("R_combined_plot"), width = 12),
                     box(htmlOutput("production_R_analysis"), width= 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("R_vs_chinese_item"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("R_vs_body"), width =12)
                   ),
                   fluidRow(
                     box(plotlyOutput("R_item_vs_production_boxplot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("R_day_vs_production_boxplot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 6)
                   )
                   
          ),
          tabPanel("تحلیل ضایعات",
                   fluidRow(
                     box(plotlyOutput("R_Z_combined_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("R_Z_vs_chinese_item"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("R_Z_vs_body"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("R_Z_vs_production_boxplot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("R_Z_day_vs_production_boxplot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 12)
                   )
          ),
          tabPanel("تحلیل کلی",
                   fluidRow(
                     box(plotlyOutput("R_comparison_tolid"), width = 12)
                   )
          ),
        )
      )
    )
  })
  # UI مخصوص پرداخت
  output$par_ui <- renderUI({
    tagList(
      box(
        title = "ایستگاه پرداخت",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        tabsetPanel(
          tabPanel("پرداخت شده",
                   fluidRow(
                     box(plotlyOutput("par_combined_plot"), width = 12),
                     box(htmlOutput("pardakht_analysis"),width= 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("par_rikhte_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("par_dough_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("pardakht_vs_chinese_R"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("pardakht_vs_chinese_D"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("par_badane_vs_production_boxplot"), width = 16)
                   ),
                   fluidRow(
                     box(plotlyOutput("par_day_vs_production_boxplot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("par_type_production"), width = 6),
                     box(plotlyOutput(""), width = 6)
                   )
                   
          ),
          tabPanel("ضایعات پرداخت",
                   fluidRow(
                     box(plotlyOutput("pardakht_stop_by_type_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("pardakht_Z_by_type_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("par_Z_day_vs_production_boxplot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("par_Z_vs_body"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 6),
                     box(plotlyOutput(""), width = 6)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 12)
                   )
          ),
        )
      )
    )
  })
  # UI مخصوص بارگیری کوره
  output$bargiri_ui <- renderUI({
    tagList(
      box(
        title = "ایستگاه بارگیری کوره",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        tabsetPanel(
          tabPanel("بارگیری کوره",
                   fluidRow(
                     box(plotlyOutput("bar_combined_plot"), width = 12),
                     box(htmlOutput("bar_analysis"), width= 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("bar_iso_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("bar_dough_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("bar_rikhte_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("bar_item_vs_boxplot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("bar_day_vs_production_boxplot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("bar_type_production"), width = 6),
                     box(plotlyOutput("bar_badane_production"), width = 6)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 6)
                   )
                   
          ),
          tabPanel("ضایعات کوره",
                   fluidRow(
                     box(plotlyOutput("bargiri_Z_combined_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("bar_Z_type_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("bar_Z_vs_chinese_item"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("bar_Z_day_vs_production_boxplot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("bar_Z_type_production"), width = 6),
                     box(plotlyOutput("bar_Z_badane_production"), width = 6)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 6)
                   )
                   
          ),
        )
      )
    )
  })
  # UI مخصوص لعاب
  output$laab_ui <- renderUI({
    tagList(
      box(
        title = "ایستگاه لعاب",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        tabsetPanel(
          tabPanel("لعاب شده",
                   fluidRow(
                     box(plotlyOutput("laab_combined_plot"), width = 12), 
                     box(htmlOutput("laab_analysis"), width= 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("laab_iso_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("laab_rikhte_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("laab_dough_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("laab_vs_chinese_doghabi"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("laab_vs_chinese_rikhtegari"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("laab_type_production"), width = 6),
                     box(plotlyOutput("laab_badane_production"), width = 6)
                   ),
                   fluidRow(
                     box(plotlyOutput("laab_vs_chinese_item"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("laab_day_vs_production_boxplot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 6)
                   )
          ),
          tabPanel("ضایعات لعاب",
                   fluidRow(
                     box(plotlyOutput("laab_Z_combined_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("laab_Z_vs_chinese_item"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("laab_Z_day_vs_production_boxplot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("laab_Z_type_production"), width = 6),
                     box(plotlyOutput("laab_Z_badane_production"), width = 6)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 12)
                   )
                   
          ),
        )
      )
    )
  })
  # UI مخصوص سنگزنی
  output$sangzani_ui <- renderUI({
    tagList(
      box(
        title = "ایستگاه سنگ زنی",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        tabsetPanel(
          tabPanel("سنگ زنی",
                   fluidRow(
                     box(plotlyOutput("sangzani_combined_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("sangzani_vs_type_item"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("sangzani_vs_chinese_isostatic"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("sangzani_vs_chinese_doghabi"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("sangzani_vs_chinese_rikhtegri"), width = 12)
                   )
                   
          ),
          tabPanel("ضایعات سنگ زنی",
                   fluidRow(
                     box(plotlyOutput(""), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 6),
                     box(plotlyOutput(""), width = 6)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 6)
                   )
                   
          ),
          tabPanel("آنالیز ایزواستاتیک",
                   fluidRow(
                     box(plotlyOutput("iso_grade_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_grade_plot_A"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_grade_plot_B"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_grade_plot_C"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_grade_plot_D"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("iso_grade_plot_Z"), width = 12)
                   )        
          ),
          tabPanel("آنالیز دوغابی",
                   fluidRow(
                     box(plotlyOutput(""), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 6),
                     box(plotlyOutput(""), width = 6)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 6)
                   )
          ),
          tabPanel("آنالیز ریخته گری",
                   fluidRow(
                     box(plotlyOutput(""), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 6),
                     box(plotlyOutput(""), width = 6)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 6)
                   )
          ),
        )
      )
    )
  })
  # UI مخصوص رسید انبار
  output$rsid_ui <- renderUI({
    tagList(
      box(
        title = "ایستگاه رسید انبار",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        tabsetPanel(
          tabPanel("رسید انبار",
                   fluidRow(
                     box(plotlyOutput("rsid_combined_plot"), width = 12),
                     box(htmlOutput("yield_rate"),width=12)
                   ),
                   fluidRow(
                     box(plotlyOutput("rsid_vs_type_item"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("rsid_vs_chinese_isostatic"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("rsid_vs_chinese_doughabi"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("rsid_vs_chinese_rikht"), width = 12)
                   )
                   
          ), 
        )
      )
    )
  })
  # UI مخصوص رسید انبار
  output$rsid_ui <- renderUI({
    tagList(
      box(
        title = "ایستگاه رسید انبار",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        tabsetPanel(
          tabPanel("رسید انبار",
                   fluidRow(
                     box(plotlyOutput("rsid_combined_plot"), width = 12),
                     box(htmlOutput("yield_rate"),width=12)
                   ),
                   fluidRow(
                     box(plotlyOutput("rsid_vs_type_item"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("rsid_vs_chinese_isostatic"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("rsid_vs_chinese_doughabi"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("rsid_vs_chinese_rikht"), width = 12)
                   )
                   
          ), 
        )
      )
    )
  })
  
  
  
  # UI ممخصوص حواله از انبار 
  output$executive_ui <- renderUI({
    tagList(
      box(
        title = "Executive Summary",
        width = 24,
        status = "primary",
        solidHeader = TRUE,
        textInput("order_search", "شماره سفارش را وارد کنید"),
        actionButton("search_btn", "جستجو"),
        br(), br(),
        tabsetPanel(
          
          # 📊 تب اول: نمای کلی
          tabPanel("نمای کلی",
                   fluidRow(
                     box(plotlyOutput("time_series_OFR"), width = 12),
                     box(htmlOutput("summary_OFR"), width = 12)
                   ),
                   fluidRow(
                     box(DT::dataTableOutput("order_summary"), width = 12)
                   ),
                   fluidRow(
                     box(DT::dataTableOutput("item_summary_2"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("summary_plot7"), width = 12)
                   )
          ),
          
          # 🔍 تب دوم: بررسی وضعیت سفارش
          tabPanel("بررسی وضعیت سفارش",
                   fluidRow(
                     box(
                       title = "جستجو بر اساس شماره سفارش",
                       width = 12,
                       status = "info",
                       solidHeader = TRUE,
                       textInput("order_search", "شماره سفارش را وارد کنید"),
                       actionButton("search_btn", "جستجو"),
                       br(), br(),
                       
                       # ایجاد جدول برای هر شیت جداگانه
                       lapply(names(target_sheets), function(sheet_name) {
                         box(
                           title = paste("اطلاعات از شیت", sheet_name),
                           width = 12,
                           DT::dataTableOutput(paste0("table_", sheet_name))
                         )
                       })
                     )
                   )
          )
        )
      )
    )
  })
  
  
  output$dekor_ui <- renderUI({
    tagList(
      box(
        title = "دکور(الصاق برچسب- لبه زنی - رنگپاشی)",
        width = 24,
        status = "primary",
        solidHeader = TRUE,
        tabsetPanel(
          tabPanel("نمای کلی",
                   fluidRow(
                     box(plotlyOutput("time_series_plot"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("time_series_plot_2"), width = 12),
                     box(htmlOutput("dekor_analysis_total"), width= 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("dekor_vs_item"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("dekor_vs_item_labezani"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("dekor_vs_item_rangpashi"), width = 12)
                   )
                   
          ), 
        )
      )
    )
  })
  output$kore_dekor <- renderUI({
    tagList(
      box(
        title = "koreDekor",
        width = 24,
        status = "primary",
        solidHeader = TRUE,
        tabsetPanel(
          tabPanel("نمای کلی",
                   fluidRow(
                     box(plotlyOutput("bar_dekor_plot"), width = 12),
                     box(htmlOutput("bar_kore_analysis"), width= 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("dekor_chinese_item"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("dekor_tarh_item"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("dekor_drje_item"), width = 6),
                     box(plotlyOutput("dekor_brand_item"), width= 6)
                   ),
                   fluidRow(
                     box(plotlyOutput("dekor_khatlabe_item"), width = 6),
                     box(plotlyOutput(""), width = 6)
                   )
                   
          ), 
        )
      )
    )
  })
  output$bastebandi_ui <- renderUI({
    tagList(
      box(
        title = "bastebandi",
        width = 24,
        status = "primary",
        solidHeader = TRUE,
        tabsetPanel(
          tabPanel("نمای کلی",
                   fluidRow(
                     box(plotlyOutput(""), width = 12),
                     box(htmlOutput(""), width= 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 6),
                     box(plotlyOutput(""), width= 6)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 6),
                     box(plotlyOutput(""), width = 6)
                   )
                   
          ), 
        )
      )
    )
  })
  output$kolsefarsh_ui <- renderUI({
    tagList(
      box(
        title = "kolsefarsh",
        width = 24,
        status = "primary",
        solidHeader = TRUE,
        tabsetPanel(
          tabPanel("نمای کلی",
                   fluidRow(
                     box(plotlyOutput("sefarsh_vs_item"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("sell_vs_customer"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("time_series_sell"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput("sefarsh_vs_leader"), width = 12)
                   ),
                   fluidRow(
                     box(plotlyOutput(""), width = 6),
                     box(plotlyOutput(""), width = 6)
                   )
                   
          ), 
        )
      )
    )
  })
  
  # نمودارهای دوغابی
  #تولید به تفکیک دستگاه**
  output$dougabi_machine_production <- renderPlotly({
    df <- filtered_data()
    req("نام دستگاه" %in% names(df),
        "تعداد تولید با ضا یعات" %in% names(df),
        "ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام دستگاه`) %>%
      summarise(
        TotalProduction = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
        Defects = sum(ضایعات, na.rm = TRUE)
      ) %>%
      mutate(
        GoodProduction = TotalProduction - Defects
      ) %>%
      arrange(desc(TotalProduction))
    
    df_summary$`نام دستگاه` <- factor(df_summary$`نام دستگاه`, levels = df_summary$`نام دستگاه`)
    
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`نام دستگاه`[i]),
        y = df_summary$TotalProduction[i],
        text = scales::comma(df_summary$TotalProduction[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 12),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom",
        bgcolor = "rgba(255, 255, 255, 0.7)",
        borderpad = 2
      )
    })
    
    plot_ly(df_summary, x = ~`نام دستگاه`, y = ~Defects, type = 'bar',
            name = 'ضایعات', marker = list(color = 'red'),
            hoverinfo = "y+name+x") %>%
      add_trace(y = ~GoodProduction, name = 'تولید سالم', marker = list(color = 'steelblue'),
                hoverinfo = "y+name+x") %>%
      layout(
        barmode = 'stack',
        title = "تولید و ضایعات به تفکیک دستگاه",
        xaxis = list(title = "نام دستگاه", tickangle = 45),
        yaxis = list(title = "تعداد کل تولید"),
        legend = list(x = 0.1, y = 1),
        annotations = annotations
      )
  })
  
  
    output$dougabi_combined_plot <- renderPlotly({
      df <- filtered_data()
      req("تاریخ" %in% names(df) && 
            "تعداد تولید با ضا یعات" %in% names(df) && 
            "ضایعات" %in% names(df))
      df_summary_prod <- df %>%
        group_by(تاریخ) %>%
        summarise(TotalDefects = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE), .groups = "drop")
      
      df_summary_def <- df %>%
        group_by(تاریخ) %>%
        summarise(DailyDefects = sum(`ضایعات`, na.rm = TRUE), .groups = "drop")
      
      # برچسب‌ها
      annotations_prod <- lapply(1:nrow(df_summary_prod), function(i) {
        list(
          x = df_summary_prod$تاریخ[i],
          y = df_summary_prod$TotalDefects[i],
          text = scales::comma(df_summary_prod$TotalDefects[i]),
          xref = "x",
          yref = "y",
          showarrow = FALSE,
          font = list(color = "darkblue", size = 12),
          textangle = 45,
          xanchor = "left",
          yanchor = "bottom"
        )
      })
      
      annotations_def <- lapply(1:nrow(df_summary_def), function(i) {
        list(
          x = df_summary_def$تاریخ[i],
          y = df_summary_def$DailyDefects[i],
          text = scales::comma(df_summary_def$DailyDefects[i]),
          xref = "x",
          yref = "y",
          showarrow = FALSE,
          font = list(color = "red", size = 12),
          textangle = 45,
          xanchor = "left",
          yanchor = "bottom"
        )
      })
      # رسم نمودار
      plot_ly() %>%
        add_lines(data = df_summary_prod, x = ~تاریخ, y = ~TotalDefects, name = "تولید با ضایعات",
                  line = list(color = "darkblue"),
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
        add_markers(data = df_summary_prod, x = ~تاریخ, y = ~TotalDefects,
                    marker = list(color = "darkblue", size = 6), name = "تولید با ضایعات",
                    hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
        add_markers(data = df_summary_def, x = ~تاریخ, y = ~DailyDefects,
                    marker = list(color = "red", size = 8), name = "ضایعات",
                    hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
        layout(
          title = "تعداد تولید با ضایعات و ضایعات در برابر تاریخ",
          xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),  # <-- مهم
          yaxis = list(title = "تعداد تولید / ضایعات"),
          annotations = c(annotations_prod, annotations_def),
          showlegend = FALSE
        )
    })
  #تحلیل متنی زیرش 
  output$production_doughabi_analysis <- renderUI({
    df <- filtered_data()
    
    req("تاریخ" %in% names(df),
        "تعداد تولید با ضا یعات" %in% names(df),
        "ضایعات" %in% names(df))
    
    df$تاریخ <- as.Date(df$تاریخ)
    
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(
        مجموع_تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
        مجموع_ضایعات = sum(ضایعات, na.rm = TRUE),
        .groups = "drop"
      )
    
    start_date <- min(df_summary$تاریخ, na.rm = TRUE)
    end_date <- max(df_summary$تاریخ, na.rm = TRUE)
    
    max_prod <- max(df_summary$مجموع_تولید, na.rm = TRUE)
    min_prod <- min(df_summary$مجموع_تولید, na.rm = TRUE)
    max_prod_date <- df_summary %>% filter(مجموع_تولید == max_prod) %>% slice(1) %>% pull(تاریخ)
    min_prod_date <- df_summary %>% filter(مجموع_تولید == min_prod) %>% slice(1) %>% pull(تاریخ)
    
    max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
    min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
    max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
    min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
    
    avg_prod <- round(mean(df_summary$مجموع_تولید, na.rm = TRUE))
    avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
    
    total_prod <- sum(df_summary$مجموع_تولید, na.rm = TRUE)
    total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
    waste_ratio <- ifelse(total_prod > 0, round((total_waste / total_prod) * 100, 1), NA)
    
    HTML(paste0(
      '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
      '<b>📊 تحلیل بازه تولید از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
      '<table style="width:100%; border-collapse: collapse;">',
      '<tr><td>🔼 بیشترین تولید:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
      '<td>🔽 کمترین تولید:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
      '<tr><td>🔺 بیشترین ضایعات:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
      '<td>🔻 کمترین ضایعات:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
      '<tr><td>✅ میانگین تولید روزانه:</td><td>', avg_prod, ' آیتم</td>',
      '<td>❗️ میانگین ضایعات روزانه:</td><td>', avg_waste, '</td></tr>',
      '<tr><td colspan="2"><b>📌 نسبت ضایعات به کل:</b></td><td colspan="2">', waste_ratio, '%</td></tr>',
      '</table>',
      '</div>'
    ))
  })
  output$D_plot_Press_13_1 <- renderPlotly({
    df <- filtered_data()
    df_dev <- df %>% filter(`نام دستگاه` == "13-1")
    req(nrow(df_dev) > 0)
    
    # محاسبه آیتم از دست رفته
    df_dev <- df_dev %>%
      mutate(`آیتم از دست رفته` = حفره * تاکت * `مجموع توقفات`)
    
    # خلاصه به تفکیک تاریخ، آیتم، شیفت
    df_summary <- df_dev %>%
      group_by(تاریخ, `نام آیتم چینی`, شیفت) %>%
      summarise(
        تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
        ضایعات = sum(`ضایعات`, na.rm = TRUE),
        ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
        از_دست_رفته = sum(`آیتم از دست رفته`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(تاریخ = as.character(تاریخ))
    
    # خلاصه روزانه
    df_total <- df_summary %>%
      group_by(تاریخ) %>%
      summarise(across(c(تولید, ضایعات, ظرفیت, از_دست_رفته), sum, na.rm = TRUE), .groups = "drop") %>%
      mutate(هشدار = تولید < 0.8 * ظرفیت)
    
    # فقط مواردی که آیتم از دست رفته > 0 دارند (برای رسم)
    df_loss_plot <- df_summary %>%
      filter(از_دست_رفته > 0)
    
    # متن هاور برای آیتم از دست رفته به تفکیک شیفت
    df_loss_plot <- df_loss_plot %>%
      mutate(hover_text = paste0(
        "تاریخ: ", تاریخ, "<br>",
        "شیفت: ", شیفت, "<br>",
        "آیتم چینی: ", `نام آیتم چینی`, "<br>",
        "آیتم از دست رفته: ", round(از_دست_رفته)
      ))
    
    # تابع ساخت متن‌ها برای هاور تولید و ضایعات و ظرفیت
    make_hover_text <- function(var_name) {
      df_summary %>%
        group_by(تاریخ) %>%
        summarise(text = paste0(
          "تاریخ: ", unique(تاریخ), "<br>",
          paste0(`نام آیتم چینی`, " | شیفت: ", شیفت, ": ",
                 scales::comma(.data[[var_name]]), collapse = "<br>")
        )) %>%
        pull(text)
    }
    
    hover_text_prod <- make_hover_text("تولید")
    hover_text_def  <- make_hover_text("ضایعات")
    hover_text_cap  <- make_hover_text("ظرفیت")
    
    # اضافه کردن annotations برای اعداد بالای نقاط تولید (خط سبز)
    ann <- lapply(1:nrow(df_total), function(i) {
      list(
        x = df_total$تاریخ[i],
        y = df_total$تولید[i],
        text = scales::comma(df_total$تولید[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "green", size = 11),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom"
      )
    })
    
    # رسم نمودار
    plot_ly() %>%
      # تولید
      add_lines(data = df_total, x = ~تاریخ, y = ~تولید,
                line = list(color = "green", width = 3),
                hoverinfo = "skip", showlegend = FALSE) %>%
      add_markers(data = df_total, x = ~تاریخ, y = ~تولید,
                  text = hover_text_prod, name = "تولید",
                  marker = list(color = ifelse(df_total$هشدار, "darkred", "green"), size = 6),
                  hovertemplate = "%{text}<extra></extra>") %>%
      
      # ضایعات
      add_lines(data = df_total, x = ~تاریخ, y = ~ضایعات,
                line = list(color = "red", dash = "dash", width = 2),
                hoverinfo = "skip", showlegend = FALSE) %>%
      add_markers(data = df_total, x = ~تاریخ, y = ~ضایعات,
                  text = hover_text_def, name = "ضایعات",
                  marker = list(color = "red", size = 6),
                  hovertemplate = "%{text}<extra></extra>") %>%
      
      # ظرفیت
      add_lines(data = df_total, x = ~تاریخ, y = ~ظرفیت,
                text = hover_text_cap, name = "ظرفیت",
                line = list(color = "orange", dash = "dot", width = 2),
                hovertemplate = "%{text}<extra></extra>") %>%
      
      # آیتم از دست رفته به تفکیک شیفت، فقط اگر مقدارش > 0 باشه
      add_markers(data = df_loss_plot, x = ~تاریخ, y = ~از_دست_رفته,
                  text = ~hover_text, name = "آیتم از دست رفته",
                  marker = list(color = "purple", symbol = "x", size = 8),
                  hovertemplate = "%{text}<extra></extra>") %>%
      
      layout(
        title = "دستگاه 1-13",
        xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
        yaxis = list(title = "تعداد"),
        showlegend = TRUE,
        annotations = ann
      )
  })
  output$press_13_1_analysis <- renderUI({
    df <- filtered_data()
    df <- df %>% filter(`نام دستگاه` == "13-1")
    
    req("تاریخ" %in% names(df),
        "تعداد تولید با ضا یعات" %in% names(df),
        "ضایعات" %in% names(df),
        "نام آیتم چینی" %in% names(df),
        nrow(df) > 0)
    
    df$تاریخ <- as.Date(df$تاریخ)
    
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(
        مجموع_تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
        مجموع_ضایعات = sum(ضایعات, na.rm = TRUE),
        مجموع_ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
        .groups = "drop"
      )
    
    start_date <- min(df_summary$تاریخ, na.rm = TRUE)
    end_date <- max(df_summary$تاریخ, na.rm = TRUE)
    
    max_prod <- max(df_summary$مجموع_تولید, na.rm = TRUE)
    min_prod <- min(df_summary$مجموع_تولید, na.rm = TRUE)
    max_prod_date <- df_summary %>% filter(مجموع_تولید == max_prod) %>% slice(1) %>% pull(تاریخ)
    min_prod_date <- df_summary %>% filter(مجموع_تولید == min_prod) %>% slice(1) %>% pull(تاریخ)
    
    max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
    min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
    max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
    min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
    
    avg_prod <- round(mean(df_summary$مجموع_تولید, na.rm = TRUE))
    avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
    
    total_prod <- sum(df_summary$مجموع_تولید, na.rm = TRUE)
    total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
    total_cap <- sum(df_summary$مجموع_ظرفیت, na.rm = TRUE)
    
    waste_ratio <- ifelse(total_prod > 0, round((total_waste / total_prod) * 100, 1), NA)
    efficiency_ratio <- ifelse(total_cap > 0, round((total_prod / total_cap) * 100, 1), NA)
    
    # استخراج لیست یکتا از آیتم های چینی
    unique_items <- unique(df$`نام آیتم چینی`)
    
    # تبدیل لیست به رشته با جداکننده کاما و فاصله
    items_text <- paste(unique_items, collapse = "، ")
    
    HTML(paste0(
      '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
      '<b>📊 تحلیل عملکرد دستگاه 13-1 از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
      '<table style="width:100%; border-collapse: collapse;">',
      '<tr><td>🔼 بیشترین تولید:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
      '<td>🔽 کمترین تولید:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
      '<tr><td>🔺 بیشترین ضایعات:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
      '<td>🔻 کمترین ضایعات:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
      '<tr><td>✅ میانگین تولید روزانه:</td><td>', avg_prod, ' آیتم</td>',
      '<td>❗ میانگین ضایعات روزانه:</td><td>', avg_waste, ' آیتم</td></tr>',
      '<tr><td>📌 نسبت ضایعات به تولید:</td><td colspan="3">', waste_ratio, '%</td></tr>',
      '<tr><td>⚙️ ضریب بهره‌وری پرس (تولید / ظرفیت):</td><td colspan="3">', efficiency_ratio, '%</td></tr>',
      '<tr><td colspan="4"><b>🛠️ آیتم تولیدی پرس:</b></td></tr>',
      '<tr><td colspan="4" style="color: #444;">', items_text, '</td></tr>',
      '</table>',
      '</div>'
    ))
  })
  
  
  

    output$D_plot_Press_13_2 <- renderPlotly({
      df <- filtered_data()
      df_dev <- df %>% filter(`نام دستگاه` == "13-2")
      req(nrow(df_dev) > 0)
      
      # محاسبه آیتم از دست رفته
      df_dev <- df_dev %>%
        mutate(`آیتم از دست رفته` = حفره * تاکت * `مجموع توقفات`)
      
      # خلاصه به تفکیک تاریخ، آیتم، شیفت
      df_summary <- df_dev %>%
        group_by(تاریخ, `نام آیتم چینی`, شیفت) %>%
        summarise(
          تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          ضایعات = sum(`ضایعات`, na.rm = TRUE),
          ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          از_دست_رفته = sum(`آیتم از دست رفته`, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(تاریخ = as.character(تاریخ))
      
      # خلاصه روزانه
      df_total <- df_summary %>%
        group_by(تاریخ) %>%
        summarise(across(c(تولید, ضایعات, ظرفیت, از_دست_رفته), sum, na.rm = TRUE), .groups = "drop") %>%
        mutate(هشدار = تولید < 0.8 * ظرفیت)
      
      # فقط مواردی که آیتم از دست رفته > 0 دارند (برای رسم)
      df_loss_plot <- df_summary %>%
        filter(از_دست_رفته > 0)
      
      # متن هاور برای آیتم از دست رفته به تفکیک شیفت
      df_loss_plot <- df_loss_plot %>%
        mutate(hover_text = paste0(
          "تاریخ: ", تاریخ, "<br>",
          "شیفت: ", شیفت, "<br>",
          "آیتم چینی: ", `نام آیتم چینی`, "<br>",
          "آیتم از دست رفته: ", round(از_دست_رفته)
        ))
      
      # تابع ساخت متن‌ها برای هاور تولید و ضایعات و ظرفیت
      make_hover_text <- function(var_name) {
        df_summary %>%
          group_by(تاریخ) %>%
          summarise(text = paste0(
            "تاریخ: ", unique(تاریخ), "<br>",
            paste0(`نام آیتم چینی`, " | شیفت: ", شیفت, ": ",
                   scales::comma(.data[[var_name]]), collapse = "<br>")
          )) %>%
          pull(text)
      }
      
      hover_text_prod <- make_hover_text("تولید")
      hover_text_def  <- make_hover_text("ضایعات")
      hover_text_cap  <- make_hover_text("ظرفیت")
      
      # اضافه کردن annotations برای اعداد بالای نقاط تولید (خط سبز)
      ann <- lapply(1:nrow(df_total), function(i) {
        list(
          x = df_total$تاریخ[i],
          y = df_total$تولید[i],
          text = scales::comma(df_total$تولید[i]),
          xref = "x",
          yref = "y",
          showarrow = FALSE,
          font = list(color = "green", size = 11),
          textangle = 45,
          xanchor = "center",
          yanchor = "bottom"
        )
      })
      
      # رسم نمودار
      plot_ly() %>%
        # تولید
        add_lines(data = df_total, x = ~تاریخ, y = ~تولید,
                  line = list(color = "green", width = 3),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~تولید,
                    text = hover_text_prod, name = "تولید",
                    marker = list(color = ifelse(df_total$هشدار, "darkred", "green"), size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ضایعات
        add_lines(data = df_total, x = ~تاریخ, y = ~ضایعات,
                  line = list(color = "red", dash = "dash", width = 2),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~ضایعات,
                    text = hover_text_def, name = "ضایعات",
                    marker = list(color = "red", size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ظرفیت
        add_lines(data = df_total, x = ~تاریخ, y = ~ظرفیت,
                  text = hover_text_cap, name = "ظرفیت",
                  line = list(color = "orange", dash = "dot", width = 2),
                  hovertemplate = "%{text}<extra></extra>") %>%
        
        # آیتم از دست رفته به تفکیک شیفت، فقط اگر مقدارش > 0 باشه
        add_markers(data = df_loss_plot, x = ~تاریخ, y = ~از_دست_رفته,
                    text = ~hover_text, name = "آیتم از دست رفته",
                    marker = list(color = "purple", symbol = "x", size = 8),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        layout(
          title = "دستگاه 2-13",
          xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
          yaxis = list(title = "تعداد"),
          showlegend = TRUE,
          annotations = ann
        )
    })
    output$press_13_2_analysis <- renderUI({
      df <- filtered_data()
      df <- df %>% filter(`نام دستگاه` == "13-2")
      
      req("تاریخ" %in% names(df),
          "تعداد تولید با ضا یعات" %in% names(df),
          "ضایعات" %in% names(df),
          "نام آیتم چینی" %in% names(df),
          nrow(df) > 0)
      
      df$تاریخ <- as.Date(df$تاریخ)
      
      df_summary <- df %>%
        group_by(تاریخ) %>%
        summarise(
          مجموع_تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          مجموع_ضایعات = sum(ضایعات, na.rm = TRUE),
          مجموع_ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          .groups = "drop"
        )
      
      start_date <- min(df_summary$تاریخ, na.rm = TRUE)
      end_date <- max(df_summary$تاریخ, na.rm = TRUE)
      
      max_prod <- max(df_summary$مجموع_تولید, na.rm = TRUE)
      min_prod <- min(df_summary$مجموع_تولید, na.rm = TRUE)
      max_prod_date <- df_summary %>% filter(مجموع_تولید == max_prod) %>% slice(1) %>% pull(تاریخ)
      min_prod_date <- df_summary %>% filter(مجموع_تولید == min_prod) %>% slice(1) %>% pull(تاریخ)
      
      max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
      min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
      max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
      min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
      
      avg_prod <- round(mean(df_summary$مجموع_تولید, na.rm = TRUE))
      avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
      
      total_prod <- sum(df_summary$مجموع_تولید, na.rm = TRUE)
      total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
      total_cap <- sum(df_summary$مجموع_ظرفیت, na.rm = TRUE)
      
      waste_ratio <- ifelse(total_prod > 0, round((total_waste / total_prod) * 100, 1), NA)
      efficiency_ratio <- ifelse(total_cap > 0, round((total_prod / total_cap) * 100, 1), NA)
      
      # استخراج لیست یکتا از آیتم های چینی
      unique_items <- unique(df$`نام آیتم چینی`)
      
      # تبدیل لیست به رشته با جداکننده کاما و فاصله
      items_text <- paste(unique_items, collapse = "، ")
      
      HTML(paste0(
        '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
        '<b>📊 تحلیل عملکرد دستگاه 13-2 از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
        '<table style="width:100%; border-collapse: collapse;">',
        '<tr><td>🔼 بیشترین تولید:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
        '<td>🔽 کمترین تولید:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>🔺 بیشترین ضایعات:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
        '<td>🔻 کمترین ضایعات:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>✅ میانگین تولید روزانه:</td><td>', avg_prod, ' آیتم</td>',
        '<td>❗ میانگین ضایعات روزانه:</td><td>', avg_waste, ' آیتم</td></tr>',
        '<tr><td>📌 نسبت ضایعات به تولید:</td><td colspan="3">', waste_ratio, '%</td></tr>',
        '<tr><td>⚙️ ضریب بهره‌وری پرس (تولید / ظرفیت):</td><td colspan="3">', efficiency_ratio, '%</td></tr>',
        '<tr><td colspan="4"><b>🛠️ آیتم تولیدی پرس:</b></td></tr>',
        '<tr><td colspan="4" style="color: #444;">', items_text, '</td></tr>',
        '</table>',
        '</div>'
      ))
    })

    output$D_plot_Press_14_1 <- renderPlotly({
      df <- filtered_data()
      df_dev <- df %>% filter(`نام دستگاه` == "14-1")
      req(nrow(df_dev) > 0)
      
      # محاسبه آیتم از دست رفته
      df_dev <- df_dev %>%
        mutate(`آیتم از دست رفته` = حفره * تاکت * `مجموع توقفات`)
      
      # خلاصه به تفکیک تاریخ، آیتم، شیفت
      df_summary <- df_dev %>%
        group_by(تاریخ, `نام آیتم چینی`, شیفت) %>%
        summarise(
          تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          ضایعات = sum(`ضایعات`, na.rm = TRUE),
          ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          از_دست_رفته = sum(`آیتم از دست رفته`, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(تاریخ = as.character(تاریخ))
      
      # خلاصه روزانه
      df_total <- df_summary %>%
        group_by(تاریخ) %>%
        summarise(across(c(تولید, ضایعات, ظرفیت, از_دست_رفته), sum, na.rm = TRUE), .groups = "drop") %>%
        mutate(هشدار = تولید < 0.8 * ظرفیت)
      
      # فقط مواردی که آیتم از دست رفته > 0 دارند (برای رسم)
      df_loss_plot <- df_summary %>%
        filter(از_دست_رفته > 0)
      
      # متن هاور برای آیتم از دست رفته به تفکیک شیفت
      df_loss_plot <- df_loss_plot %>%
        mutate(hover_text = paste0(
          "تاریخ: ", تاریخ, "<br>",
          "شیفت: ", شیفت, "<br>",
          "آیتم چینی: ", `نام آیتم چینی`, "<br>",
          "آیتم از دست رفته: ", round(از_دست_رفته)
        ))
      
      # تابع ساخت متن‌ها برای هاور تولید و ضایعات و ظرفیت
      make_hover_text <- function(var_name) {
        df_summary %>%
          group_by(تاریخ) %>%
          summarise(text = paste0(
            "تاریخ: ", unique(تاریخ), "<br>",
            paste0(`نام آیتم چینی`, " | شیفت: ", شیفت, ": ",
                   scales::comma(.data[[var_name]]), collapse = "<br>")
          )) %>%
          pull(text)
      }
      
      hover_text_prod <- make_hover_text("تولید")
      hover_text_def  <- make_hover_text("ضایعات")
      hover_text_cap  <- make_hover_text("ظرفیت")
      
      # اضافه کردن annotations برای اعداد بالای نقاط تولید (خط سبز)
      ann <- lapply(1:nrow(df_total), function(i) {
        list(
          x = df_total$تاریخ[i],
          y = df_total$تولید[i],
          text = scales::comma(df_total$تولید[i]),
          xref = "x",
          yref = "y",
          showarrow = FALSE,
          font = list(color = "green", size = 11),
          textangle = 45,
          xanchor = "center",
          yanchor = "bottom"
        )
      })
      
      # رسم نمودار
      plot_ly() %>%
        # تولید
        add_lines(data = df_total, x = ~تاریخ, y = ~تولید,
                  line = list(color = "green", width = 3),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~تولید,
                    text = hover_text_prod, name = "تولید",
                    marker = list(color = ifelse(df_total$هشدار, "darkred", "green"), size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ضایعات
        add_lines(data = df_total, x = ~تاریخ, y = ~ضایعات,
                  line = list(color = "red", dash = "dash", width = 2),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~ضایعات,
                    text = hover_text_def, name = "ضایعات",
                    marker = list(color = "red", size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ظرفیت
        add_lines(data = df_total, x = ~تاریخ, y = ~ظرفیت,
                  text = hover_text_cap, name = "ظرفیت",
                  line = list(color = "orange", dash = "dot", width = 2),
                  hovertemplate = "%{text}<extra></extra>") %>%
        
        # آیتم از دست رفته به تفکیک شیفت، فقط اگر مقدارش > 0 باشه
        add_markers(data = df_loss_plot, x = ~تاریخ, y = ~از_دست_رفته,
                    text = ~hover_text, name = "آیتم از دست رفته",
                    marker = list(color = "purple", symbol = "x", size = 8),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        layout(
          title = "دستگاه 1-14",
          xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
          yaxis = list(title = "تعداد"),
          showlegend = TRUE,
          annotations = ann
        )
    })
    output$press_14_1_analysis <- renderUI({
      df <- filtered_data()
      df <- df %>% filter(`نام دستگاه` == "14-1")
      
      req("تاریخ" %in% names(df),
          "تعداد تولید با ضا یعات" %in% names(df),
          "ضایعات" %in% names(df),
          "نام آیتم چینی" %in% names(df),
          nrow(df) > 0)
      
      df$تاریخ <- as.Date(df$تاریخ)
      
      df_summary <- df %>%
        group_by(تاریخ) %>%
        summarise(
          مجموع_تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          مجموع_ضایعات = sum(ضایعات, na.rm = TRUE),
          مجموع_ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          .groups = "drop"
        )
      
      start_date <- min(df_summary$تاریخ, na.rm = TRUE)
      end_date <- max(df_summary$تاریخ, na.rm = TRUE)
      
      max_prod <- max(df_summary$مجموع_تولید, na.rm = TRUE)
      min_prod <- min(df_summary$مجموع_تولید, na.rm = TRUE)
      max_prod_date <- df_summary %>% filter(مجموع_تولید == max_prod) %>% slice(1) %>% pull(تاریخ)
      min_prod_date <- df_summary %>% filter(مجموع_تولید == min_prod) %>% slice(1) %>% pull(تاریخ)
      
      max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
      min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
      max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
      min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
      
      avg_prod <- round(mean(df_summary$مجموع_تولید, na.rm = TRUE))
      avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
      
      total_prod <- sum(df_summary$مجموع_تولید, na.rm = TRUE)
      total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
      total_cap <- sum(df_summary$مجموع_ظرفیت, na.rm = TRUE)
      
      waste_ratio <- ifelse(total_prod > 0, round((total_waste / total_prod) * 100, 1), NA)
      efficiency_ratio <- ifelse(total_cap > 0, round((total_prod / total_cap) * 100, 1), NA)
      
      # استخراج لیست یکتا از آیتم های چینی
      unique_items <- unique(df$`نام آیتم چینی`)
      
      # تبدیل لیست به رشته با جداکننده کاما و فاصله
      items_text <- paste(unique_items, collapse = "، ")
      
      HTML(paste0(
        '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
        '<b>📊 تحلیل عملکرد دستگاه 14-1 از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
        '<table style="width:100%; border-collapse: collapse;">',
        '<tr><td>🔼 بیشترین تولید:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
        '<td>🔽 کمترین تولید:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>🔺 بیشترین ضایعات:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
        '<td>🔻 کمترین ضایعات:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>✅ میانگین تولید روزانه:</td><td>', avg_prod, ' آیتم</td>',
        '<td>❗ میانگین ضایعات روزانه:</td><td>', avg_waste, ' آیتم</td></tr>',
        '<tr><td>📌 نسبت ضایعات به تولید:</td><td colspan="3">', waste_ratio, '%</td></tr>',
        '<tr><td>⚙️ ضریب بهره‌وری پرس (تولید / ظرفیت):</td><td colspan="3">', efficiency_ratio, '%</td></tr>',
        '<tr><td colspan="4"><b>🛠️ آیتم تولیدی پرس:</b></td></tr>',
        '<tr><td colspan="4" style="color: #444;">', items_text, '</td></tr>',
        '</table>',
        '</div>'
      ))
    })
    output$D_plot_Press_14_2 <- renderPlotly({
      df <- filtered_data()
      df_dev <- df %>% filter(`نام دستگاه` == "14-2")
      req(nrow(df_dev) > 0)
      
      # محاسبه آیتم از دست رفته
      df_dev <- df_dev %>%
        mutate(`آیتم از دست رفته` = حفره * تاکت * `مجموع توقفات`)
      
      # خلاصه به تفکیک تاریخ، آیتم، شیفت
      df_summary <- df_dev %>%
        group_by(تاریخ, `نام آیتم چینی`, شیفت) %>%
        summarise(
          تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          ضایعات = sum(`ضایعات`, na.rm = TRUE),
          ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          از_دست_رفته = sum(`آیتم از دست رفته`, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(تاریخ = as.character(تاریخ))
      
      # خلاصه روزانه
      df_total <- df_summary %>%
        group_by(تاریخ) %>%
        summarise(across(c(تولید, ضایعات, ظرفیت, از_دست_رفته), sum, na.rm = TRUE), .groups = "drop") %>%
        mutate(هشدار = تولید < 0.8 * ظرفیت)
      
      # فقط مواردی که آیتم از دست رفته > 0 دارند (برای رسم)
      df_loss_plot <- df_summary %>%
        filter(از_دست_رفته > 0)
      
      # متن هاور برای آیتم از دست رفته به تفکیک شیفت
      df_loss_plot <- df_loss_plot %>%
        mutate(hover_text = paste0(
          "تاریخ: ", تاریخ, "<br>",
          "شیفت: ", شیفت, "<br>",
          "آیتم چینی: ", `نام آیتم چینی`, "<br>",
          "آیتم از دست رفته: ", round(از_دست_رفته)
        ))
      
      # تابع ساخت متن‌ها برای هاور تولید و ضایعات و ظرفیت
      make_hover_text <- function(var_name) {
        df_summary %>%
          group_by(تاریخ) %>%
          summarise(text = paste0(
            "تاریخ: ", unique(تاریخ), "<br>",
            paste0(`نام آیتم چینی`, " | شیفت: ", شیفت, ": ",
                   scales::comma(.data[[var_name]]), collapse = "<br>")
          )) %>%
          pull(text)
      }
      
      hover_text_prod <- make_hover_text("تولید")
      hover_text_def  <- make_hover_text("ضایعات")
      hover_text_cap  <- make_hover_text("ظرفیت")
      
      # اضافه کردن annotations برای اعداد بالای نقاط تولید (خط سبز)
      ann <- lapply(1:nrow(df_total), function(i) {
        list(
          x = df_total$تاریخ[i],
          y = df_total$تولید[i],
          text = scales::comma(df_total$تولید[i]),
          xref = "x",
          yref = "y",
          showarrow = FALSE,
          font = list(color = "green", size = 11),
          textangle = 45,
          xanchor = "center",
          yanchor = "bottom"
        )
      })
      
      # رسم نمودار
      plot_ly() %>%
        # تولید
        add_lines(data = df_total, x = ~تاریخ, y = ~تولید,
                  line = list(color = "green", width = 3),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~تولید,
                    text = hover_text_prod, name = "تولید",
                    marker = list(color = ifelse(df_total$هشدار, "darkred", "green"), size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ضایعات
        add_lines(data = df_total, x = ~تاریخ, y = ~ضایعات,
                  line = list(color = "red", dash = "dash", width = 2),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~ضایعات,
                    text = hover_text_def, name = "ضایعات",
                    marker = list(color = "red", size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ظرفیت
        add_lines(data = df_total, x = ~تاریخ, y = ~ظرفیت,
                  text = hover_text_cap, name = "ظرفیت",
                  line = list(color = "orange", dash = "dot", width = 2),
                  hovertemplate = "%{text}<extra></extra>") %>%
        
        # آیتم از دست رفته به تفکیک شیفت، فقط اگر مقدارش > 0 باشه
        add_markers(data = df_loss_plot, x = ~تاریخ, y = ~از_دست_رفته,
                    text = ~hover_text, name = "آیتم از دست رفته",
                    marker = list(color = "purple", symbol = "x", size = 8),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        layout(
          title = "دستگاه 2-14",
          xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
          yaxis = list(title = "تعداد"),
          showlegend = TRUE,
          annotations = ann
        )
    })
    output$press_14_2_analysis <- renderUI({
      df <- filtered_data()
      df <- df %>% filter(`نام دستگاه` == "14-2")
      
      req("تاریخ" %in% names(df),
          "تعداد تولید با ضا یعات" %in% names(df),
          "ضایعات" %in% names(df),
          "نام آیتم چینی" %in% names(df),
          nrow(df) > 0)
      
      df$تاریخ <- as.Date(df$تاریخ)
      
      df_summary <- df %>%
        group_by(تاریخ) %>%
        summarise(
          مجموع_تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          مجموع_ضایعات = sum(ضایعات, na.rm = TRUE),
          مجموع_ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          .groups = "drop"
        )
      
      start_date <- min(df_summary$تاریخ, na.rm = TRUE)
      end_date <- max(df_summary$تاریخ, na.rm = TRUE)
      
      max_prod <- max(df_summary$مجموع_تولید, na.rm = TRUE)
      min_prod <- min(df_summary$مجموع_تولید, na.rm = TRUE)
      max_prod_date <- df_summary %>% filter(مجموع_تولید == max_prod) %>% slice(1) %>% pull(تاریخ)
      min_prod_date <- df_summary %>% filter(مجموع_تولید == min_prod) %>% slice(1) %>% pull(تاریخ)
      
      max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
      min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
      max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
      min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
      
      avg_prod <- round(mean(df_summary$مجموع_تولید, na.rm = TRUE))
      avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
      
      total_prod <- sum(df_summary$مجموع_تولید, na.rm = TRUE)
      total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
      total_cap <- sum(df_summary$مجموع_ظرفیت, na.rm = TRUE)
      
      waste_ratio <- ifelse(total_prod > 0, round((total_waste / total_prod) * 100, 1), NA)
      efficiency_ratio <- ifelse(total_cap > 0, round((total_prod / total_cap) * 100, 1), NA)
      
      # استخراج لیست یکتا از آیتم های چینی
      unique_items <- unique(df$`نام آیتم چینی`)
      
      # تبدیل لیست به رشته با جداکننده کاما و فاصله
      items_text <- paste(unique_items, collapse = "، ")
      
      HTML(paste0(
        '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
        '<b>📊 تحلیل عملکرد دستگاه 14-2 از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
        '<table style="width:100%; border-collapse: collapse;">',
        '<tr><td>🔼 بیشترین تولید:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
        '<td>🔽 کمترین تولید:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>🔺 بیشترین ضایعات:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
        '<td>🔻 کمترین ضایعات:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>✅ میانگین تولید روزانه:</td><td>', avg_prod, ' آیتم</td>',
        '<td>❗ میانگین ضایعات روزانه:</td><td>', avg_waste, ' آیتم</td></tr>',
        '<tr><td>📌 نسبت ضایعات به تولید:</td><td colspan="3">', waste_ratio, '%</td></tr>',
        '<tr><td>⚙️ ضریب بهره‌وری پرس (تولید / ظرفیت):</td><td colspan="3">', efficiency_ratio, '%</td></tr>',
        '<tr><td colspan="4"><b>🛠️ آیتم تولیدی پرس:</b></td></tr>',
        '<tr><td colspan="4" style="color: #444;">', items_text, '</td></tr>',
        '</table>',
        '</div>'
      ))
    })

    output$D_plot_Press_225_05 <- renderPlotly({
      df <- filtered_data()
      df_dev <- df %>% filter(`نام دستگاه` == "225-05")
      req(nrow(df_dev) > 0)
      
      # محاسبه آیتم از دست رفته
      df_dev <- df_dev %>%
        mutate(`آیتم از دست رفته` = حفره * تاکت * `مجموع توقفات`)
      
      # خلاصه به تفکیک تاریخ، آیتم، شیفت
      df_summary <- df_dev %>%
        group_by(تاریخ, `نام آیتم چینی`, شیفت) %>%
        summarise(
          تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          ضایعات = sum(`ضایعات`, na.rm = TRUE),
          ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          از_دست_رفته = sum(`آیتم از دست رفته`, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(تاریخ = as.character(تاریخ))
      
      # خلاصه روزانه
      df_total <- df_summary %>%
        group_by(تاریخ) %>%
        summarise(across(c(تولید, ضایعات, ظرفیت, از_دست_رفته), sum, na.rm = TRUE), .groups = "drop") %>%
        mutate(هشدار = تولید < 0.8 * ظرفیت)
      
      # فقط مواردی که آیتم از دست رفته > 0 دارند (برای رسم)
      df_loss_plot <- df_summary %>%
        filter(از_دست_رفته > 0)
      
      # متن هاور برای آیتم از دست رفته به تفکیک شیفت
      df_loss_plot <- df_loss_plot %>%
        mutate(hover_text = paste0(
          "تاریخ: ", تاریخ, "<br>",
          "شیفت: ", شیفت, "<br>",
          "آیتم چینی: ", `نام آیتم چینی`, "<br>",
          "آیتم از دست رفته: ", round(از_دست_رفته)
        ))
      
      # تابع ساخت متن‌ها برای هاور تولید و ضایعات و ظرفیت
      make_hover_text <- function(var_name) {
        df_summary %>%
          group_by(تاریخ) %>%
          summarise(text = paste0(
            "تاریخ: ", unique(تاریخ), "<br>",
            paste0(`نام آیتم چینی`, " | شیفت: ", شیفت, ": ",
                   scales::comma(.data[[var_name]]), collapse = "<br>")
          )) %>%
          pull(text)
      }
      
      hover_text_prod <- make_hover_text("تولید")
      hover_text_def  <- make_hover_text("ضایعات")
      hover_text_cap  <- make_hover_text("ظرفیت")
      
      # اضافه کردن annotations برای اعداد بالای نقاط تولید (خط سبز)
      ann <- lapply(1:nrow(df_total), function(i) {
        list(
          x = df_total$تاریخ[i],
          y = df_total$تولید[i],
          text = scales::comma(df_total$تولید[i]),
          xref = "x",
          yref = "y",
          showarrow = FALSE,
          font = list(color = "green", size = 11),
          textangle = 45,
          xanchor = "center",
          yanchor = "bottom"
        )
      })
      
      # رسم نمودار
      plot_ly() %>%
        # تولید
        add_lines(data = df_total, x = ~تاریخ, y = ~تولید,
                  line = list(color = "green", width = 3),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~تولید,
                    text = hover_text_prod, name = "تولید",
                    marker = list(color = ifelse(df_total$هشدار, "darkred", "green"), size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ضایعات
        add_lines(data = df_total, x = ~تاریخ, y = ~ضایعات,
                  line = list(color = "red", dash = "dash", width = 2),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~ضایعات,
                    text = hover_text_def, name = "ضایعات",
                    marker = list(color = "red", size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ظرفیت
        add_lines(data = df_total, x = ~تاریخ, y = ~ظرفیت,
                  text = hover_text_cap, name = "ظرفیت",
                  line = list(color = "orange", dash = "dot", width = 2),
                  hovertemplate = "%{text}<extra></extra>") %>%
        
        # آیتم از دست رفته به تفکیک شیفت، فقط اگر مقدارش > 0 باشه
        add_markers(data = df_loss_plot, x = ~تاریخ, y = ~از_دست_رفته,
                    text = ~hover_text, name = "آیتم از دست رفته",
                    marker = list(color = "purple", symbol = "x", size = 8),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        layout(
          title = "دستگاه 05-225",
          xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
          yaxis = list(title = "تعداد"),
          showlegend = TRUE,
          annotations = ann
        )
    })
    output$press_225_05_analysis <- renderUI({
      df <- filtered_data()
      df <- df %>% filter(`نام دستگاه` == "225-05")
      
      req("تاریخ" %in% names(df),
          "تعداد تولید با ضا یعات" %in% names(df),
          "ضایعات" %in% names(df),
          "نام آیتم چینی" %in% names(df),
          nrow(df) > 0)
      
      df$تاریخ <- as.Date(df$تاریخ)
      
      df_summary <- df %>%
        group_by(تاریخ) %>%
        summarise(
          مجموع_تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          مجموع_ضایعات = sum(ضایعات, na.rm = TRUE),
          مجموع_ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          .groups = "drop"
        )
      
      start_date <- min(df_summary$تاریخ, na.rm = TRUE)
      end_date <- max(df_summary$تاریخ, na.rm = TRUE)
      
      max_prod <- max(df_summary$مجموع_تولید, na.rm = TRUE)
      min_prod <- min(df_summary$مجموع_تولید, na.rm = TRUE)
      max_prod_date <- df_summary %>% filter(مجموع_تولید == max_prod) %>% slice(1) %>% pull(تاریخ)
      min_prod_date <- df_summary %>% filter(مجموع_تولید == min_prod) %>% slice(1) %>% pull(تاریخ)
      
      max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
      min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
      max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
      min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
      
      avg_prod <- round(mean(df_summary$مجموع_تولید, na.rm = TRUE))
      avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
      
      total_prod <- sum(df_summary$مجموع_تولید, na.rm = TRUE)
      total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
      total_cap <- sum(df_summary$مجموع_ظرفیت, na.rm = TRUE)
      
      waste_ratio <- ifelse(total_prod > 0, round((total_waste / total_prod) * 100, 1), NA)
      efficiency_ratio <- ifelse(total_cap > 0, round((total_prod / total_cap) * 100, 1), NA)
      
      # استخراج لیست یکتا از آیتم های چینی
      unique_items <- unique(df$`نام آیتم چینی`)
      
      # تبدیل لیست به رشته با جداکننده کاما و فاصله
      items_text <- paste(unique_items, collapse = "، ")
      
      HTML(paste0(
        '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
        '<b>📊 تحلیل عملکرد دستگاه 225-05 از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
        '<table style="width:100%; border-collapse: collapse;">',
        '<tr><td>🔼 بیشترین تولید:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
        '<td>🔽 کمترین تولید:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>🔺 بیشترین ضایعات:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
        '<td>🔻 کمترین ضایعات:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>✅ میانگین تولید روزانه:</td><td>', avg_prod, ' آیتم</td>',
        '<td>❗ میانگین ضایعات روزانه:</td><td>', avg_waste, ' آیتم</td></tr>',
        '<tr><td>📌 نسبت ضایعات به تولید:</td><td colspan="3">', waste_ratio, '%</td></tr>',
        '<tr><td>⚙️ ضریب بهره‌وری پرس (تولید / ظرفیت):</td><td colspan="3">', efficiency_ratio, '%</td></tr>',
        '<tr><td colspan="4"><b>🛠️ آیتم تولیدی پرس:</b></td></tr>',
        '<tr><td colspan="4" style="color: #444;">', items_text, '</td></tr>',
        '</table>',
        '</div>'
      ))
    })
    output$D_plot_Press_225_06 <- renderPlotly({
      df <- filtered_data()
      df_dev <- df %>% filter(`نام دستگاه` == "225-06")
      req(nrow(df_dev) > 0)
      
      # محاسبه آیتم از دست رفته
      df_dev <- df_dev %>%
        mutate(`آیتم از دست رفته` = حفره * تاکت * `مجموع توقفات`)
      
      # خلاصه به تفکیک تاریخ، آیتم، شیفت
      df_summary <- df_dev %>%
        group_by(تاریخ, `نام آیتم چینی`, شیفت) %>%
        summarise(
          تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          ضایعات = sum(`ضایعات`, na.rm = TRUE),
          ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          از_دست_رفته = sum(`آیتم از دست رفته`, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(تاریخ = as.character(تاریخ))
      
      # خلاصه روزانه
      df_total <- df_summary %>%
        group_by(تاریخ) %>%
        summarise(across(c(تولید, ضایعات, ظرفیت, از_دست_رفته), sum, na.rm = TRUE), .groups = "drop") %>%
        mutate(هشدار = تولید < 0.8 * ظرفیت)
      
      # فقط مواردی که آیتم از دست رفته > 0 دارند (برای رسم)
      df_loss_plot <- df_summary %>%
        filter(از_دست_رفته > 0)
      
      # متن هاور برای آیتم از دست رفته به تفکیک شیفت
      df_loss_plot <- df_loss_plot %>%
        mutate(hover_text = paste0(
          "تاریخ: ", تاریخ, "<br>",
          "شیفت: ", شیفت, "<br>",
          "آیتم چینی: ", `نام آیتم چینی`, "<br>",
          "آیتم از دست رفته: ", round(از_دست_رفته)
        ))
      
      # تابع ساخت متن‌ها برای هاور تولید و ضایعات و ظرفیت
      make_hover_text <- function(var_name) {
        df_summary %>%
          group_by(تاریخ) %>%
          summarise(text = paste0(
            "تاریخ: ", unique(تاریخ), "<br>",
            paste0(`نام آیتم چینی`, " | شیفت: ", شیفت, ": ",
                   scales::comma(.data[[var_name]]), collapse = "<br>")
          )) %>%
          pull(text)
      }
      
      hover_text_prod <- make_hover_text("تولید")
      hover_text_def  <- make_hover_text("ضایعات")
      hover_text_cap  <- make_hover_text("ظرفیت")
      
      # اضافه کردن annotations برای اعداد بالای نقاط تولید (خط سبز)
      ann <- lapply(1:nrow(df_total), function(i) {
        list(
          x = df_total$تاریخ[i],
          y = df_total$تولید[i],
          text = scales::comma(df_total$تولید[i]),
          xref = "x",
          yref = "y",
          showarrow = FALSE,
          font = list(color = "green", size = 11),
          textangle = 45,
          xanchor = "center",
          yanchor = "bottom"
        )
      })
      
      # رسم نمودار
      plot_ly() %>%
        # تولید
        add_lines(data = df_total, x = ~تاریخ, y = ~تولید,
                  line = list(color = "green", width = 3),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~تولید,
                    text = hover_text_prod, name = "تولید",
                    marker = list(color = ifelse(df_total$هشدار, "darkred", "green"), size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ضایعات
        add_lines(data = df_total, x = ~تاریخ, y = ~ضایعات,
                  line = list(color = "red", dash = "dash", width = 2),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~ضایعات,
                    text = hover_text_def, name = "ضایعات",
                    marker = list(color = "red", size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ظرفیت
        add_lines(data = df_total, x = ~تاریخ, y = ~ظرفیت,
                  text = hover_text_cap, name = "ظرفیت",
                  line = list(color = "orange", dash = "dot", width = 2),
                  hovertemplate = "%{text}<extra></extra>") %>%
        
        # آیتم از دست رفته به تفکیک شیفت، فقط اگر مقدارش > 0 باشه
        add_markers(data = df_loss_plot, x = ~تاریخ, y = ~از_دست_رفته,
                    text = ~hover_text, name = "آیتم از دست رفته",
                    marker = list(color = "purple", symbol = "x", size = 8),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        layout(
          title = "دستگاه 06-225",
          xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
          yaxis = list(title = "تعداد"),
          showlegend = TRUE,
          annotations = ann
        )
    })
    output$press_225_06_analysis <- renderUI({
      df <- filtered_data()
      df <- df %>% filter(`نام دستگاه` == "225-06")
      
      req("تاریخ" %in% names(df),
          "تعداد تولید با ضا یعات" %in% names(df),
          "ضایعات" %in% names(df),
          "نام آیتم چینی" %in% names(df),
          nrow(df) > 0)
      
      df$تاریخ <- as.Date(df$تاریخ)
      
      df_summary <- df %>%
        group_by(تاریخ) %>%
        summarise(
          مجموع_تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          مجموع_ضایعات = sum(ضایعات, na.rm = TRUE),
          مجموع_ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          .groups = "drop"
        )
      
      start_date <- min(df_summary$تاریخ, na.rm = TRUE)
      end_date <- max(df_summary$تاریخ, na.rm = TRUE)
      
      max_prod <- max(df_summary$مجموع_تولید, na.rm = TRUE)
      min_prod <- min(df_summary$مجموع_تولید, na.rm = TRUE)
      max_prod_date <- df_summary %>% filter(مجموع_تولید == max_prod) %>% slice(1) %>% pull(تاریخ)
      min_prod_date <- df_summary %>% filter(مجموع_تولید == min_prod) %>% slice(1) %>% pull(تاریخ)
      
      max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
      min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
      max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
      min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
      
      avg_prod <- round(mean(df_summary$مجموع_تولید, na.rm = TRUE))
      avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
      
      total_prod <- sum(df_summary$مجموع_تولید, na.rm = TRUE)
      total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
      total_cap <- sum(df_summary$مجموع_ظرفیت, na.rm = TRUE)
      
      waste_ratio <- ifelse(total_prod > 0, round((total_waste / total_prod) * 100, 1), NA)
      efficiency_ratio <- ifelse(total_cap > 0, round((total_prod / total_cap) * 100, 1), NA)
      
      # استخراج لیست یکتا از آیتم های چینی
      unique_items <- unique(df$`نام آیتم چینی`)
      
      # تبدیل لیست به رشته با جداکننده کاما و فاصله
      items_text <- paste(unique_items, collapse = "، ")
      
      HTML(paste0(
        '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
        '<b>📊 تحلیل عملکرد دستگاه 225-06 از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
        '<table style="width:100%; border-collapse: collapse;">',
        '<tr><td>🔼 بیشترین تولید:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
        '<td>🔽 کمترین تولید:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>🔺 بیشترین ضایعات:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
        '<td>🔻 کمترین ضایعات:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>✅ میانگین تولید روزانه:</td><td>', avg_prod, ' آیتم</td>',
        '<td>❗ میانگین ضایعات روزانه:</td><td>', avg_waste, ' آیتم</td></tr>',
        '<tr><td>📌 نسبت ضایعات به تولید:</td><td colspan="3">', waste_ratio, '%</td></tr>',
        '<tr><td>⚙️ ضریب بهره‌وری پرس (تولید / ظرفیت):</td><td colspan="3">', efficiency_ratio, '%</td></tr>',
        '<tr><td colspan="4"><b>🛠️ آیتم تولیدی پرس:</b></td></tr>',
        '<tr><td colspan="4" style="color: #444;">', items_text, '</td></tr>',
        '</table>',
        '</div>'
      ))
    })
    output$D_plot_Press_225_07 <- renderPlotly({
      df <- filtered_data()
      df_dev <- df %>% filter(`نام دستگاه` == "225-07")
      req(nrow(df_dev) > 0)
      
      # محاسبه آیتم از دست رفته
      df_dev <- df_dev %>%
        mutate(`آیتم از دست رفته` = حفره * تاکت * `مجموع توقفات`)
      
      # خلاصه به تفکیک تاریخ، آیتم، شیفت
      df_summary <- df_dev %>%
        group_by(تاریخ, `نام آیتم چینی`, شیفت) %>%
        summarise(
          تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          ضایعات = sum(`ضایعات`, na.rm = TRUE),
          ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          از_دست_رفته = sum(`آیتم از دست رفته`, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(تاریخ = as.character(تاریخ))
      
      # خلاصه روزانه
      df_total <- df_summary %>%
        group_by(تاریخ) %>%
        summarise(across(c(تولید, ضایعات, ظرفیت, از_دست_رفته), sum, na.rm = TRUE), .groups = "drop") %>%
        mutate(هشدار = تولید < 0.8 * ظرفیت)
      
      # فقط مواردی که آیتم از دست رفته > 0 دارند (برای رسم)
      df_loss_plot <- df_summary %>%
        filter(از_دست_رفته > 0)
      
      # متن هاور برای آیتم از دست رفته به تفکیک شیفت
      df_loss_plot <- df_loss_plot %>%
        mutate(hover_text = paste0(
          "تاریخ: ", تاریخ, "<br>",
          "شیفت: ", شیفت, "<br>",
          "آیتم چینی: ", `نام آیتم چینی`, "<br>",
          "آیتم از دست رفته: ", round(از_دست_رفته)
        ))
      
      # تابع ساخت متن‌ها برای هاور تولید و ضایعات و ظرفیت
      make_hover_text <- function(var_name) {
        df_summary %>%
          group_by(تاریخ) %>%
          summarise(text = paste0(
            "تاریخ: ", unique(تاریخ), "<br>",
            paste0(`نام آیتم چینی`, " | شیفت: ", شیفت, ": ",
                   scales::comma(.data[[var_name]]), collapse = "<br>")
          )) %>%
          pull(text)
      }
      
      hover_text_prod <- make_hover_text("تولید")
      hover_text_def  <- make_hover_text("ضایعات")
      hover_text_cap  <- make_hover_text("ظرفیت")
      
      # اضافه کردن annotations برای اعداد بالای نقاط تولید (خط سبز)
      ann <- lapply(1:nrow(df_total), function(i) {
        list(
          x = df_total$تاریخ[i],
          y = df_total$تولید[i],
          text = scales::comma(df_total$تولید[i]),
          xref = "x",
          yref = "y",
          showarrow = FALSE,
          font = list(color = "green", size = 11),
          textangle = 45,
          xanchor = "center",
          yanchor = "bottom"
        )
      })
      
      # رسم نمودار
      plot_ly() %>%
        # تولید
        add_lines(data = df_total, x = ~تاریخ, y = ~تولید,
                  line = list(color = "green", width = 3),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~تولید,
                    text = hover_text_prod, name = "تولید",
                    marker = list(color = ifelse(df_total$هشدار, "darkred", "green"), size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ضایعات
        add_lines(data = df_total, x = ~تاریخ, y = ~ضایعات,
                  line = list(color = "red", dash = "dash", width = 2),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~ضایعات,
                    text = hover_text_def, name = "ضایعات",
                    marker = list(color = "red", size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ظرفیت
        add_lines(data = df_total, x = ~تاریخ, y = ~ظرفیت,
                  text = hover_text_cap, name = "ظرفیت",
                  line = list(color = "orange", dash = "dot", width = 2),
                  hovertemplate = "%{text}<extra></extra>") %>%
        
        # آیتم از دست رفته به تفکیک شیفت، فقط اگر مقدارش > 0 باشه
        add_markers(data = df_loss_plot, x = ~تاریخ, y = ~از_دست_رفته,
                    text = ~hover_text, name = "آیتم از دست رفته",
                    marker = list(color = "purple", symbol = "x", size = 8),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        layout(
          title = "دستگاه 07-225",
          xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
          yaxis = list(title = "تعداد"),
          showlegend = TRUE,
          annotations = ann
        )
    })
    output$press_225_07_analysis <- renderUI({
      df <- filtered_data()
      df <- df %>% filter(`نام دستگاه` == "225-07")
      
      req("تاریخ" %in% names(df),
          "تعداد تولید با ضا یعات" %in% names(df),
          "ضایعات" %in% names(df),
          "نام آیتم چینی" %in% names(df),
          nrow(df) > 0)
      
      df$تاریخ <- as.Date(df$تاریخ)
      
      df_summary <- df %>%
        group_by(تاریخ) %>%
        summarise(
          مجموع_تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          مجموع_ضایعات = sum(ضایعات, na.rm = TRUE),
          مجموع_ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          .groups = "drop"
        )
      
      start_date <- min(df_summary$تاریخ, na.rm = TRUE)
      end_date <- max(df_summary$تاریخ, na.rm = TRUE)
      
      max_prod <- max(df_summary$مجموع_تولید, na.rm = TRUE)
      min_prod <- min(df_summary$مجموع_تولید, na.rm = TRUE)
      max_prod_date <- df_summary %>% filter(مجموع_تولید == max_prod) %>% slice(1) %>% pull(تاریخ)
      min_prod_date <- df_summary %>% filter(مجموع_تولید == min_prod) %>% slice(1) %>% pull(تاریخ)
      
      max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
      min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
      max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
      min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
      
      avg_prod <- round(mean(df_summary$مجموع_تولید, na.rm = TRUE))
      avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
      
      total_prod <- sum(df_summary$مجموع_تولید, na.rm = TRUE)
      total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
      total_cap <- sum(df_summary$مجموع_ظرفیت, na.rm = TRUE)
      
      waste_ratio <- ifelse(total_prod > 0, round((total_waste / total_prod) * 100, 1), NA)
      efficiency_ratio <- ifelse(total_cap > 0, round((total_prod / total_cap) * 100, 1), NA)
      
      # استخراج لیست یکتا از آیتم های چینی
      unique_items <- unique(df$`نام آیتم چینی`)
      
      # تبدیل لیست به رشته با جداکننده کاما و فاصله
      items_text <- paste(unique_items, collapse = "، ")
      
      HTML(paste0(
        '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
        '<b>📊 تحلیل عملکرد دستگاه 225-07 از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
        '<table style="width:100%; border-collapse: collapse;">',
        '<tr><td>🔼 بیشترین تولید:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
        '<td>🔽 کمترین تولید:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>🔺 بیشترین ضایعات:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
        '<td>🔻 کمترین ضایعات:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>✅ میانگین تولید روزانه:</td><td>', avg_prod, ' آیتم</td>',
        '<td>❗ میانگین ضایعات روزانه:</td><td>', avg_waste, ' آیتم</td></tr>',
        '<tr><td>📌 نسبت ضایعات به تولید:</td><td colspan="3">', waste_ratio, '%</td></tr>',
        '<tr><td>⚙️ ضریب بهره‌وری پرس (تولید / ظرفیت):</td><td colspan="3">', efficiency_ratio, '%</td></tr>',
        '<tr><td colspan="4"><b>🛠️ آیتم تولیدی پرس:</b></td></tr>',
        '<tr><td colspan="4" style="color: #444;">', items_text, '</td></tr>',
        '</table>',
        '</div>'
      ))
    })
    output$D_plot_Press_225_11 <- renderPlotly({
      df <- filtered_data()
      df_dev <- df %>% filter(`نام دستگاه` == "225-11")
      req(nrow(df_dev) > 0)
      
      # محاسبه آیتم از دست رفته
      df_dev <- df_dev %>%
        mutate(`آیتم از دست رفته` = حفره * تاکت * `مجموع توقفات`)
      
      # خلاصه به تفکیک تاریخ، آیتم، شیفت
      df_summary <- df_dev %>%
        group_by(تاریخ, `نام آیتم چینی`, شیفت) %>%
        summarise(
          تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          ضایعات = sum(`ضایعات`, na.rm = TRUE),
          ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          از_دست_رفته = sum(`آیتم از دست رفته`, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(تاریخ = as.character(تاریخ))
      
      # خلاصه روزانه
      df_total <- df_summary %>%
        group_by(تاریخ) %>%
        summarise(across(c(تولید, ضایعات, ظرفیت, از_دست_رفته), sum, na.rm = TRUE), .groups = "drop") %>%
        mutate(هشدار = تولید < 0.8 * ظرفیت)
      
      # فقط مواردی که آیتم از دست رفته > 0 دارند (برای رسم)
      df_loss_plot <- df_summary %>%
        filter(از_دست_رفته > 0)
      
      # متن هاور برای آیتم از دست رفته به تفکیک شیفت
      df_loss_plot <- df_loss_plot %>%
        mutate(hover_text = paste0(
          "تاریخ: ", تاریخ, "<br>",
          "شیفت: ", شیفت, "<br>",
          "آیتم چینی: ", `نام آیتم چینی`, "<br>",
          "آیتم از دست رفته: ", round(از_دست_رفته)
        ))
      
      # تابع ساخت متن‌ها برای هاور تولید و ضایعات و ظرفیت
      make_hover_text <- function(var_name) {
        df_summary %>%
          group_by(تاریخ) %>%
          summarise(text = paste0(
            "تاریخ: ", unique(تاریخ), "<br>",
            paste0(`نام آیتم چینی`, " | شیفت: ", شیفت, ": ",
                   scales::comma(.data[[var_name]]), collapse = "<br>")
          )) %>%
          pull(text)
      }
      
      hover_text_prod <- make_hover_text("تولید")
      hover_text_def  <- make_hover_text("ضایعات")
      hover_text_cap  <- make_hover_text("ظرفیت")
      
      # اضافه کردن annotations برای اعداد بالای نقاط تولید (خط سبز)
      ann <- lapply(1:nrow(df_total), function(i) {
        list(
          x = df_total$تاریخ[i],
          y = df_total$تولید[i],
          text = scales::comma(df_total$تولید[i]),
          xref = "x",
          yref = "y",
          showarrow = FALSE,
          font = list(color = "green", size = 11),
          textangle = 45,
          xanchor = "center",
          yanchor = "bottom"
        )
      })
      
      # رسم نمودار
      plot_ly() %>%
        # تولید
        add_lines(data = df_total, x = ~تاریخ, y = ~تولید,
                  line = list(color = "green", width = 3),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~تولید,
                    text = hover_text_prod, name = "تولید",
                    marker = list(color = ifelse(df_total$هشدار, "darkred", "green"), size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ضایعات
        add_lines(data = df_total, x = ~تاریخ, y = ~ضایعات,
                  line = list(color = "red", dash = "dash", width = 2),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~ضایعات,
                    text = hover_text_def, name = "ضایعات",
                    marker = list(color = "red", size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ظرفیت
        add_lines(data = df_total, x = ~تاریخ, y = ~ظرفیت,
                  text = hover_text_cap, name = "ظرفیت",
                  line = list(color = "orange", dash = "dot", width = 2),
                  hovertemplate = "%{text}<extra></extra>") %>%
        
        # آیتم از دست رفته به تفکیک شیفت، فقط اگر مقدارش > 0 باشه
        add_markers(data = df_loss_plot, x = ~تاریخ, y = ~از_دست_رفته,
                    text = ~hover_text, name = "آیتم از دست رفته",
                    marker = list(color = "purple", symbol = "x", size = 8),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        layout(
          title = "دستگاه 11-225",
          xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
          yaxis = list(title = "تعداد"),
          showlegend = TRUE,
          annotations = ann
        )
    })
    output$press_225_11_analysis <- renderUI({
      df <- filtered_data()
      df <- df %>% filter(`نام دستگاه` == "225-11")
      
      req("تاریخ" %in% names(df),
          "تعداد تولید با ضا یعات" %in% names(df),
          "ضایعات" %in% names(df),
          "نام آیتم چینی" %in% names(df),
          nrow(df) > 0)
      
      df$تاریخ <- as.Date(df$تاریخ)
      
      df_summary <- df %>%
        group_by(تاریخ) %>%
        summarise(
          مجموع_تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          مجموع_ضایعات = sum(ضایعات, na.rm = TRUE),
          مجموع_ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          .groups = "drop"
        )
      
      start_date <- min(df_summary$تاریخ, na.rm = TRUE)
      end_date <- max(df_summary$تاریخ, na.rm = TRUE)
      
      max_prod <- max(df_summary$مجموع_تولید, na.rm = TRUE)
      min_prod <- min(df_summary$مجموع_تولید, na.rm = TRUE)
      max_prod_date <- df_summary %>% filter(مجموع_تولید == max_prod) %>% slice(1) %>% pull(تاریخ)
      min_prod_date <- df_summary %>% filter(مجموع_تولید == min_prod) %>% slice(1) %>% pull(تاریخ)
      
      max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
      min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
      max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
      min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
      
      avg_prod <- round(mean(df_summary$مجموع_تولید, na.rm = TRUE))
      avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
      
      total_prod <- sum(df_summary$مجموع_تولید, na.rm = TRUE)
      total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
      total_cap <- sum(df_summary$مجموع_ظرفیت, na.rm = TRUE)
      
      waste_ratio <- ifelse(total_prod > 0, round((total_waste / total_prod) * 100, 1), NA)
      efficiency_ratio <- ifelse(total_cap > 0, round((total_prod / total_cap) * 100, 1), NA)
      
      # استخراج لیست یکتا از آیتم های چینی
      unique_items <- unique(df$`نام آیتم چینی`)
      
      # تبدیل لیست به رشته با جداکننده کاما و فاصله
      items_text <- paste(unique_items, collapse = "، ")
      
      HTML(paste0(
        '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
        '<b>📊 تحلیل عملکرد دستگاه 225-11 از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
        '<table style="width:100%; border-collapse: collapse;">',
        '<tr><td>🔼 بیشترین تولید:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
        '<td>🔽 کمترین تولید:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>🔺 بیشترین ضایعات:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
        '<td>🔻 کمترین ضایعات:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>✅ میانگین تولید روزانه:</td><td>', avg_prod, ' آیتم</td>',
        '<td>❗ میانگین ضایعات روزانه:</td><td>', avg_waste, ' آیتم</td></tr>',
        '<tr><td>📌 نسبت ضایعات به تولید:</td><td colspan="3">', waste_ratio, '%</td></tr>',
        '<tr><td>⚙️ ضریب بهره‌وری پرس (تولید / ظرفیت):</td><td colspan="3">', efficiency_ratio, '%</td></tr>',
        '<tr><td colspan="4"><b>🛠️ آیتم تولیدی پرس:</b></td></tr>',
        '<tr><td colspan="4" style="color: #444;">', items_text, '</td></tr>',
        '</table>',
        '</div>'
      ))
    })
    output$D_plot_Press_225_12 <- renderPlotly({
      df <- filtered_data()
      df_dev <- df %>% filter(`نام دستگاه` == "225-12")
      req(nrow(df_dev) > 0)
      
      # محاسبه آیتم از دست رفته
      df_dev <- df_dev %>%
        mutate(`آیتم از دست رفته` = حفره * تاکت * `مجموع توقفات`)
      
      # خلاصه به تفکیک تاریخ، آیتم، شیفت
      df_summary <- df_dev %>%
        group_by(تاریخ, `نام آیتم چینی`, شیفت) %>%
        summarise(
          تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          ضایعات = sum(`ضایعات`, na.rm = TRUE),
          ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          از_دست_رفته = sum(`آیتم از دست رفته`, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(تاریخ = as.character(تاریخ))
      
      # خلاصه روزانه
      df_total <- df_summary %>%
        group_by(تاریخ) %>%
        summarise(across(c(تولید, ضایعات, ظرفیت, از_دست_رفته), sum, na.rm = TRUE), .groups = "drop") %>%
        mutate(هشدار = تولید < 0.8 * ظرفیت)
      
      # فقط مواردی که آیتم از دست رفته > 0 دارند (برای رسم)
      df_loss_plot <- df_summary %>%
        filter(از_دست_رفته > 0)
      
      # متن هاور برای آیتم از دست رفته به تفکیک شیفت
      df_loss_plot <- df_loss_plot %>%
        mutate(hover_text = paste0(
          "تاریخ: ", تاریخ, "<br>",
          "شیفت: ", شیفت, "<br>",
          "آیتم چینی: ", `نام آیتم چینی`, "<br>",
          "آیتم از دست رفته: ", round(از_دست_رفته)
        ))
      
      # تابع ساخت متن‌ها برای هاور تولید و ضایعات و ظرفیت
      make_hover_text <- function(var_name) {
        df_summary %>%
          group_by(تاریخ) %>%
          summarise(text = paste0(
            "تاریخ: ", unique(تاریخ), "<br>",
            paste0(`نام آیتم چینی`, " | شیفت: ", شیفت, ": ",
                   scales::comma(.data[[var_name]]), collapse = "<br>")
          )) %>%
          pull(text)
      }
      
      hover_text_prod <- make_hover_text("تولید")
      hover_text_def  <- make_hover_text("ضایعات")
      hover_text_cap  <- make_hover_text("ظرفیت")
      
      # اضافه کردن annotations برای اعداد بالای نقاط تولید (خط سبز)
      ann <- lapply(1:nrow(df_total), function(i) {
        list(
          x = df_total$تاریخ[i],
          y = df_total$تولید[i],
          text = scales::comma(df_total$تولید[i]),
          xref = "x",
          yref = "y",
          showarrow = FALSE,
          font = list(color = "green", size = 11),
          textangle = 45,
          xanchor = "center",
          yanchor = "bottom"
        )
      })
      
      # رسم نمودار
      plot_ly() %>%
        # تولید
        add_lines(data = df_total, x = ~تاریخ, y = ~تولید,
                  line = list(color = "green", width = 3),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~تولید,
                    text = hover_text_prod, name = "تولید",
                    marker = list(color = ifelse(df_total$هشدار, "darkred", "green"), size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ضایعات
        add_lines(data = df_total, x = ~تاریخ, y = ~ضایعات,
                  line = list(color = "red", dash = "dash", width = 2),
                  hoverinfo = "skip", showlegend = FALSE) %>%
        add_markers(data = df_total, x = ~تاریخ, y = ~ضایعات,
                    text = hover_text_def, name = "ضایعات",
                    marker = list(color = "red", size = 6),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        # ظرفیت
        add_lines(data = df_total, x = ~تاریخ, y = ~ظرفیت,
                  text = hover_text_cap, name = "ظرفیت",
                  line = list(color = "orange", dash = "dot", width = 2),
                  hovertemplate = "%{text}<extra></extra>") %>%
        
        # آیتم از دست رفته به تفکیک شیفت، فقط اگر مقدارش > 0 باشه
        add_markers(data = df_loss_plot, x = ~تاریخ, y = ~از_دست_رفته,
                    text = ~hover_text, name = "آیتم از دست رفته",
                    marker = list(color = "purple", symbol = "x", size = 8),
                    hovertemplate = "%{text}<extra></extra>") %>%
        
        layout(
          title = "دستگاه 12-225",
          xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
          yaxis = list(title = "تعداد"),
          showlegend = TRUE,
          annotations = ann
        )
    })
    output$press_225_12_analysis <- renderUI({
      df <- filtered_data()
      df <- df %>% filter(`نام دستگاه` == "225-12")
      
      req("تاریخ" %in% names(df),
          "تعداد تولید با ضا یعات" %in% names(df),
          "ضایعات" %in% names(df),
          "نام آیتم چینی" %in% names(df),
          nrow(df) > 0)
      
      df$تاریخ <- as.Date(df$تاریخ)
      
      df_summary <- df %>%
        group_by(تاریخ) %>%
        summarise(
          مجموع_تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
          مجموع_ضایعات = sum(ضایعات, na.rm = TRUE),
          مجموع_ظرفیت = sum(`ظرفیت تولید`, na.rm = TRUE),
          .groups = "drop"
        )
      
      start_date <- min(df_summary$تاریخ, na.rm = TRUE)
      end_date <- max(df_summary$تاریخ, na.rm = TRUE)
      
      max_prod <- max(df_summary$مجموع_تولید, na.rm = TRUE)
      min_prod <- min(df_summary$مجموع_تولید, na.rm = TRUE)
      max_prod_date <- df_summary %>% filter(مجموع_تولید == max_prod) %>% slice(1) %>% pull(تاریخ)
      min_prod_date <- df_summary %>% filter(مجموع_تولید == min_prod) %>% slice(1) %>% pull(تاریخ)
      
      max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
      min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
      max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
      min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
      
      avg_prod <- round(mean(df_summary$مجموع_تولید, na.rm = TRUE))
      avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
      
      total_prod <- sum(df_summary$مجموع_تولید, na.rm = TRUE)
      total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
      total_cap <- sum(df_summary$مجموع_ظرفیت, na.rm = TRUE)
      
      waste_ratio <- ifelse(total_prod > 0, round((total_waste / total_prod) * 100, 1), NA)
      efficiency_ratio <- ifelse(total_cap > 0, round((total_prod / total_cap) * 100, 1), NA)
      
      # استخراج لیست یکتا از آیتم های چینی
      unique_items <- unique(df$`نام آیتم چینی`)
      
      # تبدیل لیست به رشته با جداکننده کاما و فاصله
      items_text <- paste(unique_items, collapse = "، ")
      
      HTML(paste0(
        '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
        '<b>📊 تحلیل عملکرد دستگاه 225-12 از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
        '<table style="width:100%; border-collapse: collapse;">',
        '<tr><td>🔼 بیشترین تولید:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
        '<td>🔽 کمترین تولید:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>🔺 بیشترین ضایعات:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
        '<td>🔻 کمترین ضایعات:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>✅ میانگین تولید روزانه:</td><td>', avg_prod, ' آیتم</td>',
        '<td>❗ میانگین ضایعات روزانه:</td><td>', avg_waste, ' آیتم</td></tr>',
        '<tr><td>📌 نسبت ضایعات به تولید:</td><td colspan="3">', waste_ratio, '%</td></tr>',
        '<tr><td>⚙️ ضریب بهره‌وری پرس (تولید / ظرفیت):</td><td colspan="3">', efficiency_ratio, '%</td></tr>',
        '<tr><td colspan="4"><b>🛠️ آیتم تولیدی پرس:</b></td></tr>',
        '<tr><td colspan="4" style="color: #444;">', items_text, '</td></tr>',
        '</table>',
        '</div>'
      ))
    })
  #روند ضایعات به تفکیک دستگاه 
  output$D_Z_combined_plot_ <- renderPlotly({
    df <- filtered_data()
    req(all(c("تاریخ", "نام دستگاه", "ضایعات") %in% names(df)))
    
    df_summary_prod <- df %>%
      group_by(تاریخ, `نام دستگاه`) %>%
      summarise(ضایعات_روزانه = sum(ضایعات, na.rm = TRUE), .groups = "drop") %>%
      arrange(تاریخ) %>%
      mutate(تاریخ = as.character(تاریخ))  # حفظ ترتیب تاریخ به صورت رشته
    
    p <- ggplot(df_summary_prod, aes(x = تاریخ, y = ضایعات_روزانه, color = `نام دستگاه`, group = `نام دستگاه`)) +
      geom_line(size = 1) +
      geom_point(size = 2) +
      labs(
        title = " ضایعات به تفکیک دستگاه در برابر تاریخ",
        x = "تاریخ", y = "ضایعات روزانه", color = "نام دستگاه"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1, family = "B Nazanin"))
    
    ggplotly(p) %>% layout(xaxis = list(type = "category", tickangle = -45))
  })
  
  #تحلیل زیر سری زمانی ضایعات 
  output$dougabi_defect_analysis <- renderUI({
    df <- filtered_data()
    req("تاریخ" %in% names(df), "ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(ضایعات = sum(`ضایعات`, na.rm = TRUE))
    
    min_row <- df_summary %>% filter(ضایعات == min(ضایعات))
    max_row <- df_summary %>% filter(ضایعات == max(ضایعات))
    avg_defects <- mean(df_summary$ضایعات, na.rm = TRUE)
  
    HTML(paste0(
      "<div style='direction: rtl; text-align: right;'>",
      "<b>تحلیل ضایعات:</b><br>",
      "کمترین ضایعات: ", scales::comma(min_row$ضایعات), " در تاریخ ", min_row$تاریخ, "<br>",
      "بیشترین ضایعات: ", scales::comma(max_row$ضایعات), " در تاریخ ", max_row$تاریخ, "<br>",
      "میانگین ضایعات: ", round(avg_defects, 2),
      "</div>"
    ))
  })
  
  #تعداد تولید در برابر ایتم چینی دوغابی
  output$dougabi_vs_chinese_item <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) &&
          "تعداد تولید با ضا یعات" %in% names(df) &&
          "ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(
        TotalDefects = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
        DailyDefects = sum(`ضایعات`, na.rm = TRUE)
      ) %>%
      mutate(
        OtherDefects = TotalDefects - DailyDefects
      ) %>%
      arrange(desc(TotalDefects))
    
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    # ایجاد annotations برای نمایش عدد کل به صورت اریب روی هر بار
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`نام آیتم چینی`[i]),
        y = df_summary$TotalDefects[i],
        text = scales::comma(df_summary$TotalDefects[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 12),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom",
        bgcolor = "rgba(255, 255, 255, 0.7)", # پس‌زمینه کمی شفاف برای خوانایی بهتر
        borderpad = 2
      )
    })
    
    plot_ly(df_summary, x = ~`نام آیتم چینی`, y = ~DailyDefects, type = 'bar',
            name = 'ضایعات', marker = list(color = 'red')) %>%
      add_trace(y = ~OtherDefects, name = 'تولید سالم', marker = list(color = 'steelblue')) %>%
      layout(
        barmode = 'stack',
        title = "تفکیک تولید و ضایعات بر اساس آیتم چینی-دوغابی",
        xaxis = list(title = "آیتم چینی", tickangle = 45),
        yaxis = list(title = "تعداد کل تولید و ضایعات"),
        legend = list(x = 0.1, y = 1),
        annotations = annotations
      )
  })
  
  
  
  # تعداد تولید در برابر بدنه 
  output$dougabi_vs_body <- renderPlotly({
    df <- filtered_data()
    req("بدنه" %in% names(df), 
        "تعداد تولید با ضا یعات" %in% names(df), 
        "ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`بدنه`) %>%
      summarise(
        TotalProduction = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
        Defects = sum(ضایعات, na.rm = TRUE)
      ) %>%
      mutate(
        GoodProduction = TotalProduction - Defects
      ) %>%
      arrange(desc(TotalProduction))
    
    df_summary$`بدنه` <- factor(df_summary$`بدنه`, levels = df_summary$`بدنه`)
    
    df_long <- df_summary %>%
      select(`بدنه`, Defects, GoodProduction) %>%
      tidyr::pivot_longer(cols = c("Defects", "GoodProduction"),
                          names_to = "نوع",
                          values_to = "مقدار")
    
    df_long$نوع <- factor(df_long$نوع, levels = c("Defects", "GoodProduction"),
                          labels = c("ضایعات", "تولید سالم"))
    
    p <- ggplot(df_long, aes(x = `بدنه`, y = مقدار, fill = نوع)) +
      geom_col(width = 0.7, color = "black", size = 0.3) +  # کادر بارها و عرض مناسب
      geom_text(
        data = df_summary,
        aes(x = `بدنه`, y = TotalProduction,
            label = scales::comma(TotalProduction)),
        inherit.aes = FALSE,
        vjust = -0.8,
        size = 5,
        fontface = "bold",
        color = "#333333"
      ) +
      labs(title = "تعداد تولید و ضایعات به تفکیک بدنه",
           x = "بدنه", y = "تعداد کل تولید با ضایعات") +
      theme_minimal(base_family = "B Nazanin") +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1, size = 12, color = "#444444"),
        axis.text.y = element_text(size = 12, color = "#444444"),
        axis.title = element_text(size = 14, face = "bold"),
        plot.title = element_text(size = 16, face = "bold", hjust = 0.5, margin = margin(b = 15)),
        legend.title = element_blank(),
        legend.text = element_text(size = 12),
        legend.position = "top",
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank()
      ) +
      scale_fill_manual(values = c("ضایعات" = "#D9534F", "تولید سالم" = "#5BC0DE"))  # رنگ‌های مناسب‌تر
    
    ggplotly(p, tooltip = c("y", "fill", "x")) %>%
      layout(legend = list(orientation = "h", x = 0.3, y = 1.1))
  })
  
  
  #تعداد ضایعات در برابر نام دستگاه 
  output$dougabit_Z_vs_device <- renderPlotly({
    df <- filtered_data()
    req("نام دستگاه" %in% names(df) && "ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام دستگاه`) %>%
      summarise(TotalDefects = sum(`ضایعات`, na.rm = TRUE)) %>%
      arrange(desc(TotalDefects))  # مرتب‌سازی به ترتیب نزولی
    
    df_summary$`نام دستگاه` <- factor(df_summary$`نام دستگاه`, levels = df_summary$`نام دستگاه`)
    
    p <- ggplot(df_summary, aes(x = `نام دستگاه`, y = TotalDefects, fill = `نام دستگاه`)) +
      geom_bar(stat = "identity") +
      labs(title = "تعداد ضایعات در برابر نام دستگاه", x = "نام دستگاه", y = "ضایعات") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  #شیفت در برابر تعداد تولید با ضایعات
  output$dougabi_shift_vs_production <- renderPlotly({
    df <- filtered_data()
    req("شیفت" %in% names(df), "تعداد تولید با ضا یعات" %in% names(df), "تاریخ" %in% names(df), "نام آیتم چینی" %in% names(df))
    
    # محاسبه چارک‌ها و تشخیص نقاط پرت
    df <- df %>%
      group_by(شیفت) %>%
      mutate(
        Q1 = quantile(`تعداد تولید با ضا یعات`, 0.25, na.rm = TRUE),
        Q3 = quantile(`تعداد تولید با ضا یعات`, 0.75, na.rm = TRUE),
        IQR = Q3 - Q1,
        LowerFence = Q1 - 1.5 * IQR,
        UpperFence = Q3 + 1.5 * IQR,
        is_outlier = `تعداد تولید با ضا یعات` < LowerFence | `تعداد تولید با ضا یعات` > UpperFence
      ) %>%
      ungroup()
    
    # رسم نمودار با اطلاعات hover
    p <- ggplot(df, aes(x = شیفت, y = `تعداد تولید با ضا یعات`, 
                        text = paste("تاریخ:", تاریخ,
                                     "<br>آیتم چینی:", `نام آیتم چینی`,
                                     "<br>تعداد:", `تعداد تولید با ضا یعات`))) +
      geom_boxplot(aes(fill = شیفت), outlier.shape = NA) +
      geom_jitter(aes(color = is_outlier), width = 0.2, alpha = 0.7) +
      scale_color_manual(values = c("FALSE" = "black", "TRUE" = "red")) +
      labs(
        title = "شیفت در برابر تعداد تولید با ضایعات",
        x = "شیفت",
        y = "تعداد تولید با ضایعات"
      ) +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"))
    
    ggplotly(p, tooltip = "text")
  })
  
  
  
  #تحلیل زیرش 
  output$dougabi_shift_analysis <- renderUI({
    df <- filtered_data()
    req("شیفت" %in% names(df), "تعداد تولید با ضا یعات" %in% names(df), "تاریخ" %in% names(df), "نام آیتم چینی" %in% names(df))
    
    df$تاریخ <- as.Date(df$تاریخ)
    start_date <- min(df$تاریخ, na.rm = TRUE)
    end_date <- max(df$تاریخ, na.rm = TRUE)
    
    # آمار توصیفی برای هر شیفت
    stats_shift <- df %>%
      group_by(شیفت) %>%
      summarise(
        Q1 = quantile(`تعداد تولید با ضا یعات`, 0.25, na.rm = TRUE),
        Median = median(`تعداد تولید با ضا یعات`, na.rm = TRUE),
        Q3 = quantile(`تعداد تولید با ضا یعات`, 0.75, na.rm = TRUE),
        .groups = "drop"
      )
    
    # شناسایی داده‌های پرت به همراه نام آیتم و تاریخ
    outliers_df <- df %>%
      group_by(شیفت) %>%
      mutate(
        Q1 = quantile(`تعداد تولید با ضا یعات`, 0.25, na.rm = TRUE),
        Q3 = quantile(`تعداد تولید با ضا یعات`, 0.75, na.rm = TRUE),
        IQR = Q3 - Q1,
        LowerFence = Q1 - 1.5 * IQR,
        UpperFence = Q3 + 1.5 * IQR,
        is_outlier = `تعداد تولید با ضا یعات` < LowerFence | `تعداد تولید با ضا یعات` > UpperFence
      ) %>%
      filter(is_outlier) %>%
      select(تاریخ, شیفت, `نام آیتم چینی`, `تعداد تولید با ضا یعات`)
    
    max_shift <- stats_shift$شیفت[which.max(stats_shift$Median)]
    
    analysis_text <- paste0(
      '<div style="direction: rtl; text-align: right;">',
      '<b>📅 بازه زمانی:</b> ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '<br><br>',
      
      '<b>📊 مقایسه میانه تولید با ضایعات بین شیفت‌ها:</b><br>'
    )
    
    for (i in 1:nrow(stats_shift)) {
      analysis_text <- paste0(
        analysis_text,
        'شیفت ', stats_shift$شیفت[i], 
        ': Q1 = ', round(stats_shift$Q1[i], 1), 
        '، میانه = ', round(stats_shift$Median[i], 1), 
        '، Q3 = ', round(stats_shift$Q3[i], 1), '<br>'
      )
    }
    if (nrow(outliers_df) > 0) {
      analysis_text <- paste0(
        analysis_text,
        '<br>⚠️ <b>', nrow(outliers_df), ' داده پرت شناسایی شده‌اند.</b> جزئیات:<br><ul>'
      )
      
      for (i in 1:nrow(outliers_df)) {
        analysis_text <- paste0(
          analysis_text,
          '<li>',
          'تاریخ: ', format(outliers_df$تاریخ[i], "%Y-%m-%d"), ' | ',
          'شیفت: ', outliers_df$شیفت[i], ' | ',
          'آیتم: ', outliers_df$`نام آیتم چینی`[i], ' | ',
          'مقدار: ', outliers_df$`تعداد تولید با ضا یعات`[i],
          '</li>'
        )
      }
      
      analysis_text <- paste0(analysis_text, '</ul>')
    } else {
      analysis_text <- paste0(analysis_text, '<br>✔️ داده پرت خاصی شناسایی نشد.')
    }
    
    analysis_text <- paste0(analysis_text, '</div>')
    HTML(analysis_text)
  })
  
  
  #شیفت در برابر تعداد  ضایعات
  output$dougabi_shift_defected_production <- renderPlotly({
    df <- filtered_data()
    req("شیفت" %in% names(df), 
        "ضایعات" %in% names(df),
        "نام آیتم چینی" %in% names(df),
        "نام اپراتور" %in% names(df))
    
    df <- df %>%
      group_by(شیفت) %>%
      mutate(
        Q1 = quantile(ضایعات, 0.25, na.rm = TRUE),
        Q3 = quantile(ضایعات, 0.75, na.rm = TRUE),
        IQR = Q3 - Q1,
        LowerFence = Q1 - 1.5 * IQR,
        UpperFence = Q3 + 1.5 * IQR,
        is_outlier = ضایعات < LowerFence | ضایعات > UpperFence,
        hover_text = paste0("آیتم: ", `نام آیتم چینی`, "<br>",
                            "اپراتور: ", `نام اپراتور`, "<br>",
                            "ضایعات: ", ضایعات)
      ) %>%
      ungroup()
    
    p <- ggplot(df, aes(x = شیفت, y = ضایعات, fill = شیفت)) +
      geom_boxplot(outlier.shape = NA) +
      geom_jitter(aes(color = is_outlier, text = hover_text), width = 0.2, alpha = 0.5) +
      scale_color_manual(values = c("FALSE" = "black", "TRUE" = "red")) +
      labs(title = "شیفت در برابر تعداد ضایعات", x = "شیفت", y = "ضایعات") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"))
    
    ggplotly(p, tooltip = "text")
  })
  output$dougabi_shift_defected_analysis <- renderUI({
    df <- filtered_data()
    req("شیفت" %in% names(df), "ضایعات" %in% names(df), "تاریخ" %in% names(df))
    
    df$تاریخ <- as.Date(df$تاریخ)
    start_date <- min(df$تاریخ, na.rm = TRUE)
    end_date <- max(df$تاریخ, na.rm = TRUE)
    
    # آمار توصیفی ضایعات به تفکیک شیفت
    stats_shift <- df %>%
      group_by(شیفت) %>%
      summarise(
        Q1 = quantile(ضایعات, 0.25, na.rm = TRUE),
        Median = median(ضایعات, na.rm = TRUE),
        Q3 = quantile(ضایعات, 0.75, na.rm = TRUE),
        Mean = mean(ضایعات, na.rm = TRUE),
        .groups = "drop"
      )
    
    # تشخیص داده‌های پرت
    outliers_df <- df %>%
      group_by(شیفت) %>%
      mutate(
        Q1 = quantile(ضایعات, 0.25, na.rm = TRUE),
        Q3 = quantile(ضایعات, 0.75, na.rm = TRUE),
        IQR = Q3 - Q1,
        LowerFence = Q1 - 1.5 * IQR,
        UpperFence = Q3 + 1.5 * IQR,
        is_outlier = ضایعات < LowerFence | ضایعات > UpperFence
      ) %>%
      filter(is_outlier) %>%
      select(تاریخ, شیفت, ضایعات)
    
    # کمترین، بیشترین و میانگین کلی ضایعات
    min_defect <- df %>% filter(!is.na(ضایعات)) %>% slice_min(ضایعات, n = 1)
    max_defect <- df %>% filter(!is.na(ضایعات)) %>% slice_max(ضایعات, n = 1)
    avg_defect <- mean(df$ضایعات, na.rm = TRUE)
    
    # تولید متن تحلیلی
    analysis_text <- paste0(
      '<div style="direction: rtl; text-align: right;">',
      '<b>📅 بازه زمانی:</b> ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '<br><br>',
      '<b>📊 آمار توصیفی ضایعات به تفکیک شیفت:</b><br>'
    )
    
    for (i in 1:nrow(stats_shift)) {
      analysis_text <- paste0(
        analysis_text,
        'شیفت ', stats_shift$شیفت[i],
        ': Q1 = ', round(stats_shift$Q1[i], 2),
        '، میانه = ', round(stats_shift$Median[i], 2),
        '، Q3 = ', round(stats_shift$Q3[i], 2),
        '، میانگین = ', round(stats_shift$Mean[i], 2), '<br>'
      )
    }
    
    analysis_text <- paste0(
      analysis_text,
      '<br><b>کمترین ضایعات:</b> ', min_defect$ضایعات, ' در تاریخ ', format(min_defect$تاریخ, "%Y-%m-%d"), ', شیفت ', min_defect$شیفت, '<br>',
      '<b>بیشترین ضایعات:</b> ', max_defect$ضایعات, ' در تاریخ ', format(max_defect$تاریخ, "%Y-%m-%d"), ', شیفت ', max_defect$شیفت, '<br>',
      '<b>میانگین کل ضایعات:</b> ', round(avg_defect, 2), '<br><br>'
    )
    
    if (nrow(outliers_df) > 0) {
      analysis_text <- paste0(
        analysis_text,
        '⚠️ <b>', nrow(outliers_df), ' داده پرت شناسایی شده‌اند:</b><br><ul>'
      )
      
      for (i in 1:nrow(outliers_df)) {
        analysis_text <- paste0(
          analysis_text,
          '<li>',
          'تاریخ: ', format(outliers_df$تاریخ[i], "%Y-%m-%d"), ' | ',
          'شیفت: ', outliers_df$شیفت[i], ' | ',
          'ضایعات: ', outliers_df$ضایعات[i],
          '</li>'
        )
      }
      
      analysis_text <- paste0(analysis_text, '</ul>')
    } else {
      analysis_text <- paste0(analysis_text, '✔️ داده پرت خاصی شناسایی نشد.')
    }
    
    analysis_text <- paste0(analysis_text, '</div>')
    HTML(analysis_text)
  })
  
  
  #تولید دربرابر اپراتور 
  output$dougabi_vs_operator <- renderPlotly({
    df <- filtered_data()
    req("نام اپراتور" %in% names(df) && "تعداد تولید با ضا یعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام اپراتور`) %>%
      summarise(TotalDefects = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE)) %>%
      arrange(desc(TotalDefects))  # مرتب‌سازی به ترتیب نزولی
    
    df_summary$`نام اپراتور` <- factor(df_summary$`نام اپراتور`, levels = df_summary$`نام اپراتور`)
    
    p <- ggplot(df_summary, aes(x = `نام اپراتور`, y = TotalDefects, fill = `نام اپراتور`)) +
      geom_bar(stat = "identity") +
      labs(title = "تعداد تولید با ضایعات در برابر نام اپراتور", x = "نام اپراتور", y = "تعداد تولید با ضایعات") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  #ضایعات نام اپراتور 
  output$dougabi_operator_vs_defect <- renderPlotly({
    df <- filtered_data()
    req("نام اپراتور" %in% names(df) && "ضایعات" %in% names(df))
    
    # محاسبه مجموع ضایعات برای هر اپراتور و مرتب‌سازی به ترتیب نزولی
    df_summary <- df %>%
      group_by(`نام اپراتور`) %>%
      summarise(TotalDefects = sum(ضایعات, na.rm = TRUE)) %>%
      arrange(desc(TotalDefects))  # مرتب‌سازی به ترتیب نزولی
    
    # تغییر ترتیب مقادیر در محور x
    df_summary$`نام اپراتور` <- factor(df_summary$`نام اپراتور`, levels = df_summary$`نام اپراتور`)
    
    # ساخت نمودار
    p <- ggplot(df_summary, aes(x = `نام اپراتور`, y = TotalDefects, fill = `نام اپراتور`)) +
      geom_bar(stat = "identity") +
      labs(title = "نام اپراتور در برابر ضایعات", x = "نام اپراتور", y = "ضایعات") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 35, hjust = 0.5))
    
    ggplotly(p)
  })
  #ضایعات دربرابر تاریخ
  output$dougabi_defect_time_series <- renderPlotly({
    df <- filtered_data()
    req("تاریخ" %in% names(df), "ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(ضایعات = sum(`ضایعات`, na.rm = TRUE)) %>%
      mutate(تاریخ = as.character(تاریخ))  # حفظ فرمت شمسی به صورت رشته
    
    # ایجاد annotations برای نمایش اعداد بالای گره‌ها با زاویه 45 درجه
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$ضایعات[i],
        text = scales::comma(df_summary$ضایعات[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    plot_ly(df_summary, x = ~تاریخ, y = ~ضایعات, type = 'scatter', mode = 'lines+markers',
            line = list(color = 'red'), marker = list(size = 6),
            text = ~paste("تاریخ:", تاریخ, "<br>ضایعات:", ضایعات),
            hoverinfo = 'text') %>%
      layout(
        title = "ضایعات در برابر تاریخ",
        xaxis = list(title = "تاریخ", tickangle = -45, type = "category"),
        yaxis = list(title = "ضایعات"),
        annotations = annotations,
        showlegend = FALSE
      )
  })
  
  
  
  #تعداد ضایعات در برابر ایتم چینی دوغابی
  output$dougabi_z_vs_chinese_item <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) && "ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(میزان_ضایعات = sum(`ضایعات`, na.rm = TRUE)) %>%
      arrange(desc(میزان_ضایعات))
    
    # سطح factor با ترتیب دلخواه برای مرتب بودن x-axis
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    # annotations برای نمایش عدد روی هر bar
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`نام آیتم چینی`[i]),
        y = df_summary$میزان_ضایعات[i],
        text = scales::comma(df_summary$میزان_ضایعات[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 12),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom"
      )
    })
    
    plot_ly(
      data = df_summary,
      x = ~`نام آیتم چینی`,
      y = ~میزان_ضایعات,
      type = 'bar',
      marker = list(color = 'steelblue'),
      showlegend = FALSE,
      hovertemplate = paste("آیتم: %{x}<br>تعداد: %{y}<extra></extra>")
    ) %>%
      layout(
        title = "میزان ضایعات در برابر آیتم چینی",
        xaxis = list(title = "آیتم چینی", tickangle = 45, categoryorder = "array", categoryarray = df_summary$`نام آیتم چینی`),
        yaxis = list(title = "تعداد ضایعات"),
        annotations = annotations
      )
  })
  
  #ضایعات به تفکیک دستگاه**
  output$dougabi_Z_machine_production <- renderPlotly({
    df <- filtered_data()
    
    req("نام دستگاه" %in% names(df), 
        "ضایعات" %in% names(df))  # اصلاح نام ستون
    req(nrow(df) > 0)
    
    df_summary <- df %>%
      group_by(`نام دستگاه`) %>%
      summarise(ضایعات = sum(`ضایعات`, na.rm = TRUE)) %>%
      arrange(desc(ضایعات))
    
    df_summary$`نام دستگاه` <- factor(df_summary$`نام دستگاه`, levels = df_summary$`نام دستگاه`)
    
    p <- ggplot(df_summary, aes(x = `نام دستگاه`, y = ضایعات, fill = `نام دستگاه`)) +
      geom_col() +
      geom_text(aes(label = scales::comma(ضایعات)), vjust = -0.5, size = 4) +
      labs(title = "ضایعات به تفکیک دستگاه", x = "نام دستگاه", y = "تعداد ضایعات") +
      theme_minimal() +
      theme(
        text = element_text(family = "B Nazanin"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none"
      )
    
    ggplotly(p)
  })
  
  # تعداد تولید در برابر بدنه 
  output$dougabi_Z_vs_body <- renderPlotly({
    df <- filtered_data()
    req("بدنه" %in% names(df), "ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`بدنه`) %>%
      summarise(میزان_ضایعات = sum(`ضایعات`, na.rm = TRUE)) %>%
      arrange(desc(میزان_ضایعات))
    
    # تنظیم ترتیب فاکتور برای مرتب بودن محور x
    df_summary$`بدنه` <- factor(df_summary$`بدنه`, levels = df_summary$`بدنه`)
    
    p <- ggplot(df_summary, aes(x = `بدنه`, y = میزان_ضایعات, fill = `بدنه`)) +
      geom_bar(stat = "identity") +
      geom_text(aes(label = scales::comma(میزان_ضایعات)), vjust = -0.5, size = 4) +  # عدد کل بالای ستون
      labs(title = "تعداد  ضایعات در برابر بدنه", x = "بدنه", y = "تعداد ضایعات") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none")
    
    ggplotly(p)
  })
  #توقف فنی و تولیدی در برابر زمان 
  output$dougabi_downtime <- renderPlotly({
    df <- filtered_data()
    req("تاریخ" %in% names(df) && "توقف تولیدی(دقیقه)" %in% names(df) && "توقف فنی(دقیقه)" %in% names(df))
    
    
    df_summary_prod <- df %>%
      group_by(تاریخ) %>%
      summarise(توقف_فنی = sum(`توقف فنی(دقیقه)`, na.rm = TRUE))
    
    df_summary_def <- df %>%
      group_by(تاریخ) %>%
      summarise(توقف_تولیدی = sum(`توقف تولیدی(دقیقه)`, na.rm = TRUE))
    
    # رسم نمودار ترکیبی
    p <- ggplot() +
      # خط برای توقفات فنی
      geom_line(data = df_summary_prod, aes(x = تاریخ, y = توقف_فنی), color = "darkgreen", size = 0.5) +
      geom_point(data = df_summary_prod, aes(x = تاریخ, y = توقف_فنی), color = "darkgreen") +
      
      # نقاط برای توقفات تولیدی
      geom_line(data = df_summary_def, aes(x = تاریخ, y = توقف_تولیدی), color = "red", size = 0.5) +
      geom_point(data = df_summary_def, aes(x = تاریخ, y = توقف_تولیدی), color = "red", size = 2) +
      labs(title = " توقفات فنی و تولیدی درطول زمان", x = "تاریخ", y = "توقفات(فنی-تولیدی)") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    # تبدیل به نمودار اینترکتیو
    ggplotly(p)
  })
  output$downtime_rate <- renderUI({
    data_all <- cleaned_data()
    req("doughabi" %in% names(data_all))
    
    df_actual_D <- data_all[["doughabi"]]
    df_actual_D$تاریخ <- as.Date(df_actual_D$تاریخ)
    
    if (!is.null(input$date_filter)) {
      start_date <- as.Date(input$date_filter[1])
      end_date <- as.Date(input$date_filter[2])
      
      df_actual_D <- df_actual_D %>% filter(تاریخ >= start_date & تاریخ <= end_date)
      
      df_actual_D_DT <- df_actual_D %>%
        group_by(تاریخ) %>%
        summarise(
          planed_time = sum(`ساعت کارکرد پرس(دقیقه)`, na.rm = TRUE),
          stops_time = sum(`مجموع توقفات`, na.rm = TRUE),
          .groups = "drop"
        )
      
      total_stops <- sum(df_actual_D_DT$stops_time, na.rm = TRUE)
      total_planned <- sum(df_actual_D_DT$planed_time, na.rm = TRUE)
      days_count <- nrow(df_actual_D_DT)
      
      downtime_rate_D <- if (total_planned > 0) {
        (total_stops / total_planned) * 100
      } else {
        NA
      }
      
      avg_stops_per_day <- if (days_count > 0) {
        total_stops / days_count
      } else {
        NA
      }
      
      uptime_rate <- if (!is.na(downtime_rate_D)) {
        100 - downtime_rate_D
      } else {
        NA
      }
      
      # تعداد روزهایی که توقف داشتند (تعداد خرابی‌ها)
      days_with_failure <- df_actual_D_DT %>% filter(stops_time > 0) %>% nrow()
      
      # میانگین زمان بین خرابی‌ها
      mtbf <- if (days_with_failure > 0) {
        total_planned / days_with_failure
      } else {
        NA
      }
      
      HTML(paste0(
        '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
        '<table style="width:100%; border-collapse: collapse;">',
        '<tr><td>❗ نرخ خرابی دستگاه :</td><td>', ifelse(is.na(downtime_rate_D), "نامشخص", paste0(format(downtime_rate_D, digits=2, nsmall=2), "%")), '</td></tr>',
        '<tr><td>🕒 مجموع زمان برنامه‌ریزی شده (دقیقه):</td><td>', format(total_planned, big.mark = ","), '</td></tr>',
        '<tr><td>🛑 مجموع زمان توقف (دقیقه):</td><td>', format(total_stops, big.mark = ","), '</td></tr>',
        '<tr><td>📅 تعداد روزهای بررسی شده:</td><td>', days_count, '</td></tr>',
        '<tr><td>⏳ میانگین زمان توقف روزانه (دقیقه):</td><td>', ifelse(is.na(avg_stops_per_day), "نامشخص", format(avg_stops_per_day, digits=2, nsmall=2)), '</td></tr>',
        '<tr><td>✅ درصد زمان کارکرد:</td><td>', ifelse(is.na(uptime_rate), "نامشخص", paste0(format(uptime_rate, digits=2, nsmall=2), "%")), '</td></tr>',
        '<tr><td>📈 میانگین زمان بین خرابی‌ها (MTBF) دقیقه:</td><td>', ifelse(is.na(mtbf), "نامشخص", format(mtbf, digits=2, nsmall=2)), '</td></tr>',
        '</table>',
        '</div>'
      ))
    }
  })
  output$dougabi_downtime_item <- renderPlotly({
    df <- filtered_data()
    
    req(
      "تاریخ" %in% names(df),
      "مجموع توقفات" %in% names(df),
      "تاکت" %in% names(df),
      "نام دستگاه" %in% names(df)
    )
    
    df$تاریخ <- as.Date(df$تاریخ, format = "%Y-%m-%d")
    
    # محاسبه میزان تولید از دست رفته
    df <- df %>%
      mutate(میزان_تولید_از_دست_رفته = `مجموع توقفات` * تاکت)
    
    # خلاصه‌سازی به تفکیک تاریخ و دستگاه
    df_summary <- df %>%
      group_by(تاریخ, `نام دستگاه`) %>%
      summarise(
        میزان_تولید_از_دست_رفته = sum(میزان_تولید_از_دست_رفته, na.rm = TRUE),
        .groups = "drop"
      )
    
    # مجموع کل هر تاریخ
    total_per_date <- df_summary %>% 
      group_by(تاریخ) %>%
      summarise(total = sum(میزان_تولید_از_دست_رفته), .groups = "drop")
    
    # نمودار
    p <- ggplot(df_summary, aes(x = تاریخ, y = میزان_تولید_از_دست_رفته, fill = `نام دستگاه`)) +
      geom_bar(stat = "identity", position = "stack") +
      
      # عدد وسط هر بخش از بار
      geom_text(
        aes(label = round(میزان_تولید_از_دست_رفته, 0)),
        position = position_stack(vjust = 0.5),
        size = 3,
        color = "black"
      ) +
      
      # عدد جمع کل بالای ستون
      geom_text(
        data = total_per_date,
        aes(x = تاریخ, y = total, label = round(total, 0)),
        vjust = -0.5,
        inherit.aes = FALSE,
        fontface = "bold",
        size = 4
      ) +
      
      labs(
        title = "میزان تولید از دست رفته به تفکیک دستگاه و تاریخ",
        x = "تاریخ",
        y = "مقدار از دست رفته",
        fill = "نام دستگاه"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  
  
  ##########تب کلی مقایسه
  output$dougabi_comparison_tolid <- renderPlotly({
    data_all <- cleaned_data()
    req("doughabi" %in% names(data_all), "barname-doughabi" %in% names(data_all),
        "Pardakht" %in% names(data_all), "koure-biscuit" %in% names(data_all), "laab" %in% names(data_all),"sangzani" %in% names(data_all),
        "anbarmianiRESID"%in% names(data_all), "havale" %in% names(data_all) )
    
    df_actual <- data_all[["doughabi"]]
    df_plan <- data_all[["barname-doughabi"]]
    df_pardakht <- data_all[["Pardakht"]]
    df_bargirikore <- data_all[["koure-biscuit"]]
    df_laab<- data_all[["laab"]]
    df_sangzani <- data_all[["sangzani"]]
    df_anbar <- data_all[["anbarmianiRESID"]]
    df_havaleanbar <- data_all[["havale"]]
    
    df_actual$تاریخ <- as.Date(df_actual$تاریخ)
    df_plan$تاریخ <- as.Date(df_plan$تاریخ)
    df_pardakht$تاریخ <- as.Date(df_pardakht$تاریخ)
    df_bargirikore$تاریخ <- as.Date(df_bargirikore$تاریخ)
    df_laab$تاریخ <- as.Date(df_laab$تاریخ)
    df_sangzani$تاریخ <- as.Date(df_sangzani$تاریخ)
    df_anbar$تاریخ <- as.Date(df_anbar$تاریخ)
    df_havaleanbar$تاریخ <- as.Date(df_havaleanbar$تاریخ)
    
    # تاریخ شروع و پایان فیلتر
    date_text_actual <- ""  # برای df_actual
    date_text_pardakht <- ""  # برای df_pardakht
    date_text_bargiri <- ""  # برای df_bargirikore
    date_text_laab <- "" 
    data_text_sangzani <- ""
    data_text_anbar <- ""
    data_text_havaleanbar<- ""
    
    if (!is.null(input$date_filter)) {
      start_date <- as.Date(input$date_filter[1])
      end_date <- as.Date(input$date_filter[2])
      
      # تاریخ مورد استفاده برای فیلتر کردن داده‌ها
      date_text_actual <- paste0(" (از ", format(start_date, "%Y-%m-%d"), " تا ", format(end_date, "%Y-%m-%d"), ")")
      date_text_pardakht <- paste0(" (از ", format(start_date + 1, "%Y-%m-%d"), " تا ", format(end_date + 1, "%Y-%m-%d"), ")")
      date_text_bargiri <- paste0(" (از ", format(start_date + 2, "%Y-%m-%d"), " تا ", format(end_date + 2, "%Y-%m-%d"), ")")
      date_text_laab <- paste0(" (از ", format(start_date + 3, "%Y-%m-%d"), " تا ", format(end_date + 3, "%Y-%m-%d"), ")")
      data_text_sangzani <- paste0(" (از ", format(start_date + 4, "%Y-%m-%d"), " تا ", format(end_date + 4, "%Y-%m-%d"), ")")
      data_text_anbar <- paste0(" (از ", format(start_date + 4, "%Y-%m-%d"), " تا ", format(end_date + 4, "%Y-%m-%d"), ")")
      data_text_havaleanbar <- paste0(" (از ", format(start_date + 4, "%Y-%m-%d"), " تا ", format(end_date + 4, "%Y-%m-%d"), ")")
      # فیلتر کردن داده‌ها
      df_actual <- df_actual %>% filter(تاریخ >= start_date & تاریخ <= end_date)
      df_plan <- df_plan %>% filter(تاریخ >= start_date & تاریخ <= end_date)
      
      df_pardakht <- df_pardakht %>%
        filter(
          تاریخ >= (start_date + 1) & تاریخ <= (end_date + 1),
          `نوع تولید` == "دوغابی"
        )
      
      df_bargirikore <- df_bargirikore %>%
        filter(
          تاریخ >= (start_date + 2) & تاریخ <= (end_date + 2),
          `نوع تولید` == "دوغابی"
        )
      df_laab <- df_laab %>%
        filter(
          تاریخ >= (start_date + 3) & تاریخ <= (end_date + 3),
          `نوع تولید` == "دوغابی"
        )
      
      df_sangzani <- df_sangzani %>%
        filter(
          تاریخ >= (start_date + 4) & تاریخ <= (end_date + 4),
          `نوع تولید` == "دوغابی"
        )
      
      df_anbar <- df_anbar %>%
        filter(
          تاریخ >= (start_date + 4) & تاریخ <= (end_date + 4),
          `نوع تولید` == "دوغابی",
          `نوع رسید` == "رسید از سنگزن"
          
        )
      df_havaleanbar <- df_havaleanbar %>%
        filter(
          تاریخ >= (start_date + 4) & تاریخ <= (end_date + 4),
          `نوع تولید` == "دوغابی"
          
        )
    }
    
    # محاسبه مقادیر برای نمودارها
    total_planned <- sum(df_plan$`برنامه توليد`, na.rm = TRUE)
    total_produced <- sum(df_actual$`تعداد تولید با ضا یعات`, na.rm = TRUE)
    total_defect <- sum(df_actual$`ضایعات`, na.rm = TRUE)
    total_ok <- total_produced - total_defect
    
    df_summary <- tibble::tibble(
      daste = c("تولید برنامه‌ریزی‌شده", "تولید کل", "تولید سالم", "ضایعات"),
      value = c(total_planned, total_produced, total_ok, total_defect)
    )
    df_summary$daste <- factor(df_summary$daste, levels = df_summary$daste)
    
    p1 <- ggplot(df_summary, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    total_pardakht <- sum(df_pardakht$`تعداد آیتم پرداخت شده`, df_pardakht$`کل ضایعات`, na.rm = TRUE)
    total_pardakht_salem <- sum(df_pardakht$`تعداد آیتم پرداخت شده`, na.rm = TRUE)
    total_pardakht_defect <- sum(df_pardakht$`کل ضایعات`, na.rm = TRUE)
    ekhtlaf_pardakht <- total_ok - total_pardakht
    
    df_summary2 <- tibble::tibble(
      daste = c("پرداخت نیومده", "کل پرداخت", " سالم پرداخت", "ضایعات پرداخت"),
      value = c(ekhtlaf_pardakht, total_pardakht, total_pardakht_salem, total_pardakht_defect)
    )
    df_summary2$daste <- factor(df_summary2$daste, levels = df_summary2$daste)
    
    p2 <- ggplot(df_summary2, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    total_bargiri <- sum(df_bargirikore$`تعداد بارگیری`, df_bargirikore$`تعداد ضایعات`, na.rm = TRUE)
    total_bargiri_salem <- sum(df_bargirikore$`تعداد بارگیری`, na.rm = TRUE)
    total_bargiri_defect <- sum(df_bargirikore$`تعداد ضایعات`, na.rm = TRUE)
    ekhtlaf_bargiri <- total_pardakht_salem - total_bargiri
    
    df_summary3 <- tibble::tibble(
      daste = c("بارگیری نیومده", "کل گزارش بارگیری", " سالم بارگیری", "ضایعات بارگیری"),
      value = c(ekhtlaf_bargiri, total_bargiri, total_bargiri_salem, total_bargiri_defect)
    )
    df_summary3$daste <- factor(df_summary3$daste, levels = df_summary3$daste)
    
    p3 <- ggplot(df_summary3, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    total_laab <- sum(df_laab$`تعداد آیتم لعاب خورده`, df_laab$`مجموع ضایعات`, na.rm = TRUE)
    total_laab_salem <- sum(df_laab$`تعداد آیتم لعاب خورده`, na.rm = TRUE)
    total_laab_defect <- sum(df_laab$`مجموع ضایعات`, na.rm = TRUE)
    ekhtlaf_laab <- total_bargiri_salem - total_laab
    
    df_summary4 <- tibble::tibble(
      daste = c("لعاب نیومده", "کل گزارش لعاب", " سالم لعاب", "ضایعات لعاب"),
      value = c(ekhtlaf_laab, total_laab, total_laab_salem, total_laab_defect)
    )
    df_summary4$daste <- factor(df_summary4$daste, levels = df_summary4$daste)
    
    p4 <- ggplot(df_summary4, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    total_sangzani <- sum(df_sangzani$`تعداد کل`, na.rm = TRUE)
    total_sangzani_defect <- sum(df_sangzani$`Z`, na.rm = TRUE)
    total_sangzani_A <- sum(df_sangzani$`A`, na.rm = TRUE)
    total_sangzani_B <- sum(df_sangzani$`B`, na.rm = TRUE)
    total_sangzani_C <- sum(df_sangzani$`C`, na.rm = TRUE)
    total_sangzani_D <- sum(df_sangzani$`D`, na.rm = TRUE)
    ekhtlaf_sangzani <- total_laab_salem - total_sangzani
    
    df_summary5 <- tibble::tibble(
      daste = c("سنگزنی نیومده", "کل گزارش سنگ زنی", " درجه ای", " درجه بی" , " درجه سی", " درجه دی","ضایعات سنگزنی"),
      value = c(ekhtlaf_sangzani, total_sangzani, total_sangzani_A, total_sangzani_B, total_sangzani_C, total_sangzani_D, total_sangzani_defect)
    )
    df_summary5$daste <- factor(df_summary5$daste, levels = df_summary5$daste)
    
    p5 <- ggplot(df_summary5, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    total_anbar_A <- sum(df_anbar$`درجه A`, na.rm = TRUE)
    total_anbar_B <- sum(df_anbar$`درجه B`, na.rm = TRUE)
    total_anbar_C <- sum(df_anbar$`درجه C`, na.rm = TRUE)
    total_anbar_D <- sum(df_anbar$`درجهd`, na.rm = TRUE)
    total_anbar_defect <- sum(df_anbar$`ضایعات`, na.rm = TRUE)
    total_anbar <- sum(total_anbar_A,total_anbar_B,total_anbar_C,total_anbar_D,total_anbar_defect, na.rm = TRUE)
    ekhtlaf_anbar <- total_sangzani - total_anbar
    
    df_summary6 <- tibble::tibble(
      daste = c("انبارنیومده", "کل گزارش انبار", " درجه ای", " درجه بی" , " درجه سی", " درجه دی","ضایعات انبار"),
      value = c(ekhtlaf_anbar, total_anbar, total_anbar_A, total_anbar_B, total_anbar_C, total_anbar_D, total_anbar_defect)
    )
    df_summary6$daste <- factor(df_summary6$daste, levels = df_summary6$daste)
    
    p6 <- ggplot(df_summary6, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    total_havale <- sum(df_havaleanbar$`تعداد`, na.rm = TRUE)
    total_havale_AB <- df_havaleanbar %>%
      filter(`درجه` == "درجه AوB") %>%
      summarise(total = sum(`تعداد`, na.rm = TRUE)) %>%
      pull(total)
    totall_havale_C <- df_havaleanbar %>% 
      filter(`درجه` == "درجه C") %>%
      summarise(total = sum(`تعداد`, na.rm = TRUE)) %>%
      pull(total)
    total_havale_D <- df_havaleanbar %>%
      filter(`درجه` == "درجه D" ) %>%
      summarise(total = sum (`تعداد`, na.rm = TRUE)) %>%
      pull(total)
    df_summary7 <- tibble::tibble(
      daste = c( "کل گزارش حواله از انبار", "حواله ای و بی", "حواله سی", "حواله دی"),
      value = c(total_havale, total_havale_AB, totall_havale_C, total_havale_D)
    )
    df_summary7$daste <- factor(df_summary7$daste, levels = df_summary7$daste)
    
    p7 <- ggplot(df_summary7, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    # اضافه کردن عنوان با استفاده از annotations در هر subplot
    subplot(
      ggplotly(p1) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی تولید برنامه واحد پرس دوغابی", date_text_actual),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p2) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی واحد پرداخت (دوغابی)", date_text_pardakht),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p3) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی بارگیری کوره (دوغابی)", date_text_bargiri),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p4) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی لعاب (دوغابی)", date_text_laab),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p5) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی سنگزنی (دوغابی)", data_text_sangzani),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p6) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کل رسیدی انبارمیانی (دوغابی)", data_text_anbar),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p7) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی حواله انبارمیانی (دوغابی)", data_text_anbar),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      nrows =7,  # Set this to 4 since you have 4 plots
      heights = c(0.15,0.15, 0.15, 0.15,0.15,0.15, 0.10),  # Define a height for each row (total should be 1)
      margin = 0.05,
      shareX = FALSE
    ) %>%
      layout(height = 2000) 
  })
  
  
  
  
  
  # بقیه نمودارهای دوغابی به همین شکل تعریف می‌شوند...
  
  # جدول داده‌ها برای همه شیت‌ها
  output$data_table <- renderTable({
    req(input$selected_tab)
    head(cleaned_data()[[input$selected_tab]], 10)
  })
  
  # آمار توصیفی برای همه شیت‌ها
  output$summary_stats <- renderPrint({
    req(input$selected_tab)
    df <- cleaned_data()[[input$selected_tab]]
    cat("آمار توصیفی برای شیت:", input$selected_tab, "\n\n")
    summary(df)
    str(df)
  })
  #بدنه در برابر ضایعات
  output$dougabi_body_vs_defect <- renderPlotly({
    df <- filtered_data()
    req("بدنه" %in% names(df) && "ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(بدنه) %>%
      summarise(TotalDefects = sum(ضایعات, na.rm = TRUE))
    
    p <- ggplot(df_summary, aes(x = بدنه, y = TotalDefects, fill = بدنه)) +
      geom_bar(stat = "identity") +
      labs(title = "بدنه در برابر ضایعات", x = "بدنه", y = "ضایعات") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  #آیتم چینی در برابر ضایعات
  output$dougabi_chinese_item_vs_defect <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) && "ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(TotalDefects = sum(ضایعات, na.rm = TRUE)) %>%
      arrange(desc(TotalDefects))  # مرتب‌سازی نزولی
    
    # تبدیل به فاکتور مرتب‌شده برای نمایش صحیح در ggplot
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    p <- ggplot(df_summary, aes(x = `نام آیتم چینی`, y = TotalDefects, fill = `نام آیتم چینی`)) +
      geom_bar(stat = "identity") +
      labs(title = "آیتم چینی در برابر ضایعات", x = "آیتم چینی", y = "ضایعات") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            text = element_text(family = "B Nazanin")) +
      guides(fill = "none")  # مخفی کردن راهنمای رنگ‌ها 
    
    ggplotly(p)
  })
  #نام دستگاه در برابر ضایعات
  output$dougabi_device_vs_defect <- renderPlotly({
    df <- filtered_data()
    req("نام دستگاه" %in% names(df) && "ضایعات" %in% names(df))
    
    # محاسبه مجموع ضایعات برای هر دستگاه و مرتب‌سازی به ترتیب نزولی
    df_summary <- df %>%
      group_by(`نام دستگاه`) %>%
      summarise(TotalDefects = sum(ضایعات, na.rm = TRUE)) %>%
      arrange(desc(TotalDefects))  # مرتب‌سازی به ترتیب نزولی
    df_summary$`نام دستگاه` <- factor(df_summary$`نام دستگاه`, levels = df_summary$`نام دستگاه`)
    
    p <- ggplot(df_summary, aes(x = `نام دستگاه`, y = TotalDefects, fill = `نام دستگاه`)) +
      geom_bar(stat = "identity") +
      labs(title = "نام دستگاه در برابر ضایعات", x = "نام دستگاه", y = "ضایعات") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  #شیفت دربرابر ضایعات
  output$dougabi_shift_vs_defect <- renderPlotly({
    df <- filtered_data()
    req("شیفت" %in% names(df) && "ضایعات" %in% names(df))
    
    # محاسبه مقادیر آماری
    df_summary <- df %>%
      group_by(`شیفت`) %>%
      summarise(
        min_defect = min(ضایعات, na.rm = TRUE),
        max_defect = max(ضایعات, na.rm = TRUE),
        median_defect = median(ضایعات, na.rm = TRUE),
        mean_defect = mean(ضایعات, na.rm = TRUE)
      )
    
    # ایجاد نمودار boxplot
    p <- ggplot(df, aes(x = `شیفت`, y = `ضایعات`, fill = `شیفت`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(title = "شیفت در برابر ضایعات", x = "شیفت", y = "ضایعات") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
      geom_text(data = df_summary, aes(x = `شیفت`, y = max_defect + 2, label = paste("Max: ", round(max_defect, 2))), color = "red", size = 3) +
      geom_text(data = df_summary, aes(x = `شیفت`, y = min_defect - 2, label = paste("Min: ", round(min_defect, 2))), color = "blue", size = 3) +
      geom_text(data = df_summary, aes(x = `شیفت`, y = median_defect + 4, label = paste("Median: ", round(median_defect, 2))), color = "green", size = 3) +
      geom_text(data = df_summary, aes(x = `شیفت`, y = mean_defect + 6, label = paste("Mean: ", round(mean_defect, 2))), color = "purple", size = 3)
    
    ggplotly(p)
  })
  # نمودارهای ISO
  ##########تب کلی مقایسه
  output$iso_comparison_tolid <- renderPlotly({
    data_all <- cleaned_data()
    req("iso" %in% names(data_all), "barname-iso" %in% names(data_all),
        "Pardakht" %in% names(data_all), "koure-biscuit" %in% names(data_all),
        "laab" %in% names(data_all),"sangzani" %in% names(data_all),"anbarmianiRESID"%in% names(data_all), "havale" %in% names(data_all) )
    
    df_actual <- data_all[["iso"]]
    df_plan <- data_all[["barname-iso"]]
    df_pardakht <- data_all[["Pardakht"]]
    df_bargirikore <- data_all[["koure-biscuit"]]
    df_laab<- data_all[["laab"]]
    df_sangzani <- data_all[["sangzani"]]
    df_anbar <- data_all[["anbarmianiRESID"]]
    df_havaleanbar <- data_all[["havale"]]
    
    df_actual$تاریخ <- as.Date(df_actual$تاریخ)
    df_plan$تاریخ <- as.Date(df_plan$تاریخ)
    df_pardakht$تاریخ <- as.Date(df_pardakht$تاریخ)
    df_bargirikore$تاریخ <- as.Date(df_bargirikore$تاریخ)
    df_laab$تاریخ <- as.Date(df_laab$تاریخ)
    df_sangzani$تاریخ <- as.Date(df_sangzani$تاریخ)
    df_anbar$تاریخ <- as.Date(df_anbar$تاریخ)
    df_havaleanbar$تاریخ <- as.Date(df_havaleanbar$تاریخ)
    
    # تاریخ شروع و پایان فیلتر
    date_text_actual <- ""  # برای df_actual
    date_text_pardakht <- ""  # برای df_pardakht
    date_text_bargiri <- ""  # برای df_bargirikore
    date_text_laab <- "" 
    data_text_sangzani <- ""
    data_text_anbar <- ""
    data_text_havaleanbar<- ""
    
    if (!is.null(input$date_filter)) {
      start_date <- as.Date(input$date_filter[1])
      end_date <- as.Date(input$date_filter[2])
      
      # تاریخ مورد استفاده برای فیلتر کردن داده‌ها
      date_text_actual <- paste0(" (از ", format(start_date, "%Y-%m-%d"), " تا ", format(end_date, "%Y-%m-%d"), ")")
      date_text_bargiri <- paste0(" (از ", format(start_date + 1, "%Y-%m-%d"), " تا ", format(end_date + 1, "%Y-%m-%d"), ")")
      date_text_laab <- paste0(" (از ", format(start_date + 2, "%Y-%m-%d"), " تا ", format(end_date + 2, "%Y-%m-%d"), ")")
      data_text_sangzani <- paste0(" (از ", format(start_date + 3, "%Y-%m-%d"), " تا ", format(end_date + 3, "%Y-%m-%d"), ")")
      data_text_anbar <- paste0(" (از ", format(start_date + 3, "%Y-%m-%d"), " تا ", format(end_date + 3, "%Y-%m-%d"), ")")
      data_text_havaleanbar <- paste0(" (از ", format(start_date + 4, "%Y-%m-%d"), " تا ", format(end_date + 4, "%Y-%m-%d"), ")")
      
      # فیلتر کردن داده‌ها
      df_actual <- df_actual %>% filter(تاریخ >= start_date & تاریخ <= end_date)
      df_plan <- df_plan %>% filter(تاریخ >= start_date & تاریخ <= end_date)
      
      df_bargirikore <- df_bargirikore %>%
        filter(
          تاریخ >= (start_date + 1) & تاریخ <= (end_date + 1),
          `نوع تولید` == "ایزواستاتیک"
        )
      df_laab <- df_laab %>%
        filter(
          تاریخ >= (start_date + 2) & تاریخ <= (end_date + 2),
          `نوع تولید` == "ایزواستاتیک"
        )
      
      df_sangzani <- df_sangzani %>%
        filter(
          تاریخ >= (start_date + 3) & تاریخ <= (end_date + 3),
          `نوع تولید` == "ایزواستاتیک"
        )
      
      df_anbar <- df_anbar %>%
        filter(
          تاریخ >= (start_date + 3) & تاریخ <= (end_date + 3),
          `نوع تولید` == "ایزواستاتیک",
          `نوع رسید` == "رسید از سنگزن"
        )
      df_havaleanbar <- df_havaleanbar %>%
        filter(
          تاریخ >= (start_date + 4) & تاریخ <= (end_date + 4),
          `نوع تولید` == "ایزواستاتیک"
          
        )
    }
    
    # محاسبه مقادیر برای نمودارها
    total_planned <- sum(df_plan$`برنامه توليد`, na.rm = TRUE)
    total_produced <- sum(df_actual$`میزان تولید روزانه (تعداد آیتم)`, na.rm = TRUE)
    total_defect <- sum(df_actual$`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE)
    total_ok <- total_produced - total_defect
    
    df_summary <- tibble::tibble(
      daste = c("تولید برنامه‌ریزی‌شده", "تولید کل", "تولید سالم", "ضایعات"),
      value = c(total_planned, total_produced, total_ok, total_defect)
    )
    df_summary$daste <- factor(df_summary$daste, levels = df_summary$daste)
    
    p1 <- ggplot(df_summary, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    total_bargiri <- sum(df_bargirikore$`تعداد بارگیری`, df_bargirikore$`تعداد ضایعات`, na.rm = TRUE)
    total_bargiri_salem <- sum(df_bargirikore$`تعداد بارگیری`, na.rm = TRUE)
    total_bargiri_defect <- sum(df_bargirikore$`تعداد ضایعات`, na.rm = TRUE)
    ekhtlaf_bargiri <- total_ok - total_bargiri
    
    df_summary3 <- tibble::tibble(
      daste = c("بارگیری نیومده", "کل گزارش بارگیری", " سالم بارگیری", "ضایعات بارگیری"),
      value = c(ekhtlaf_bargiri, total_bargiri, total_bargiri_salem, total_bargiri_defect)
    )
    df_summary3$daste <- factor(df_summary3$daste, levels = df_summary3$daste)
    
    p3 <- ggplot(df_summary3, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    total_laab <- sum(df_laab$`تعداد آیتم لعاب خورده`, df_laab$`مجموع ضایعات`, na.rm = TRUE)
    total_laab_salem <- sum(df_laab$`تعداد آیتم لعاب خورده`, na.rm = TRUE)
    total_laab_defect <- sum(df_laab$`مجموع ضایعات`, na.rm = TRUE)
    ekhtlaf_laab <- total_bargiri_salem - total_laab
    
    df_summary4 <- tibble::tibble(
      daste = c("لعاب نیومده", "کل گزارش لعاب", " سالم لعاب", "ضایعات لعاب"),
      value = c(ekhtlaf_laab, total_laab, total_laab_salem, total_laab_defect)
    )
    df_summary4$daste <- factor(df_summary4$daste, levels = df_summary4$daste)
    
    p4 <- ggplot(df_summary4, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    total_sangzani <- sum(df_sangzani$`تعداد کل`, na.rm = TRUE)
    total_sangzani_defect <- sum(df_sangzani$`Z`, na.rm = TRUE)
    total_sangzani_A <- sum(df_sangzani$`A`, na.rm = TRUE)
    total_sangzani_B <- sum(df_sangzani$`B`, na.rm = TRUE)
    total_sangzani_C <- sum(df_sangzani$`C`, na.rm = TRUE)
    total_sangzani_D <- sum(df_sangzani$`D`, na.rm = TRUE)
    ekhtlaf_sangzani <- total_laab_salem - total_sangzani
    
    df_summary5 <- tibble::tibble(
      daste = c("سنگزنی نیومده", "کل گزارش سنگ زنی", " درجه ای", " درجه بی" , " درجه سی", " درجه دی","ضایعات سنگزنی"),
      value = c(ekhtlaf_sangzani, total_sangzani, total_sangzani_A, total_sangzani_B, total_sangzani_C, total_sangzani_D, total_sangzani_defect)
    )
    df_summary5$daste <- factor(df_summary5$daste, levels = df_summary5$daste)
    
    p5 <- ggplot(df_summary5, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    total_anbar_A <- sum(df_anbar$`درجه A`, na.rm = TRUE)
    total_anbar_B <- sum(df_anbar$`درجه B`, na.rm = TRUE)
    total_anbar_C <- sum(df_anbar$`درجه C`, na.rm = TRUE)
    total_anbar_D <- sum(df_anbar$`درجهd`, na.rm = TRUE)
    total_anbar_defect <- sum(df_anbar$`ضایعات`, na.rm = TRUE)
    total_anbar <- sum(total_anbar_A,total_anbar_B,total_anbar_C,total_anbar_D,total_anbar_defect, na.rm = TRUE)
    ekhtlaf_anbar <- total_sangzani - total_anbar
    
    df_summary6 <- tibble::tibble(
      daste = c("انبارنیومده", "کل گزارش انبار", " درجه ای", " درجه بی" , " درجه سی", " درجه دی","ضایعات انبار"),
      value = c(ekhtlaf_anbar, total_anbar, total_anbar_A, total_anbar_B, total_anbar_C, total_anbar_D, total_anbar_defect)
    )
    df_summary6$daste <- factor(df_summary6$daste, levels = df_summary6$daste)
    
    p6 <- ggplot(df_summary6, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    total_havale <- sum(df_havaleanbar$`تعداد`, na.rm = TRUE)
    total_havale_AB <- df_havaleanbar %>%
      filter(`درجه` == "درجه AوB") %>%
      summarise(total = sum(`تعداد`, na.rm = TRUE)) %>%
      pull(total)
    totall_havale_C <- df_havaleanbar %>% 
      filter(`درجه` == "درجه C") %>%
      summarise(total = sum(`تعداد`, na.rm = TRUE)) %>%
      pull(total)
    total_havale_D <- df_havaleanbar %>%
      filter(`درجه` == "درجه D" ) %>%
      summarise(total = sum (`تعداد`, na.rm = TRUE)) %>%
      pull(total)
    df_summary7 <- tibble::tibble(
      daste = c( "کل گزارش حواله از انبار", "حواله ای و بی", "حواله سی", "حواله دی"),
      value = c(total_havale, total_havale_AB, totall_havale_C, total_havale_D)
    )
    df_summary7$daste <- factor(df_summary7$daste, levels = df_summary7$daste)
    
    p7 <- ggplot(df_summary7, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    # اضافه کردن عنوان با استفاده از annotations در هر subplot
    subplot(
      ggplotly(p1) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی تولید برنامه واحد پرس ایزواستاتیک", date_text_actual),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      
      ggplotly(p3) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی بارگیری کوره (ایزواستاتیک)", date_text_bargiri),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p4) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی لعاب (ایزواستاتیک)", date_text_laab),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p5) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی سنگزنی (ایزواستاتیک)", data_text_sangzani),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p6) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کل رسیدی انبارمیانی (ایزواستاتیک)", data_text_anbar),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p7) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کل حواله انبارمیانی (ایزواستاتیک)", data_text_anbar),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      nrows =6,  # Set this to 4 since you have 4 plots
      heights = c(0.15, 0.20, 0.20, 0.15,0.15, 0.15),  # Define a height for each row (total should be 1)
      margin = 0.05,
      shareX = FALSE
    ) %>%
      layout(height = 2000) 
  })
  
  #روند تولید روزانه ایزواستاتیک**
  output$iso_combined_plot <- renderPlotly({
    df <- filtered_data()
    req("تاریخ" %in% names(df) && 
          "میزان تولید روزانه (تعداد آیتم)" %in% names(df) && 
          "ضایعات تولید  روزانه (تعداد آیتم)" %in% names(df))
    
    df_summary_prod <- df %>%
      group_by(تاریخ) %>%
      summarise(TotalDefects = sum(`میزان تولید روزانه (تعداد آیتم)`, na.rm = TRUE), .groups = "drop")
    
    df_summary_def <- df %>%
      group_by(تاریخ) %>%
      summarise(DailyDefects = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE), .groups = "drop")
    
    # برچسب‌ها
    annotations_prod <- lapply(1:nrow(df_summary_prod), function(i) {
      list(
        x = df_summary_prod$تاریخ[i],
        y = df_summary_prod$TotalDefects[i],
        text = scales::comma(df_summary_prod$TotalDefects[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkblue", size = 10),
        textangle = 25,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    annotations_def <- lapply(1:nrow(df_summary_def), function(i) {
      list(
        x = df_summary_def$تاریخ[i],
        y = df_summary_def$DailyDefects[i],
        text = scales::comma(df_summary_def$DailyDefects[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 10),
        textangle = 30,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # رسم نمودار
    plot_ly() %>%
      add_lines(data = df_summary_prod, x = ~تاریخ, y = ~TotalDefects, name = "تولید با ضایعات",
                line = list(color = "darkblue"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_prod, x = ~تاریخ, y = ~TotalDefects,
                  marker = list(color = "darkblue", size = 6), name = "تولید با ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_def, x = ~تاریخ, y = ~DailyDefects,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "تعداد تولید روزانه و ضایعات در برابر تاریخ",
        xaxis = list(title = "تاریخ", tickangle = 30, type = "category"),  # <-- مهم
        yaxis = list(title = "تعداد تولید / ضایعات"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$production_iso_analysis <- renderUI({
    df <- filtered_data()
    
    req("تاریخ" %in% names(df),
        "میزان تولید روزانه (تعداد آیتم)" %in% names(df),
        "ضایعات تولید  روزانه (تعداد آیتم)" %in% names(df))
    
    df$تاریخ <- as.Date(df$تاریخ)
    
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(
        مجموع_تولید = sum(`میزان تولید روزانه (تعداد آیتم)`, na.rm = TRUE),
        مجموع_ضایعات = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE),
        .groups = "drop"
      )
    
    start_date <- min(df_summary$تاریخ, na.rm = TRUE)
    end_date <- max(df_summary$تاریخ, na.rm = TRUE)
    
    max_prod <- max(df_summary$مجموع_تولید, na.rm = TRUE)
    min_prod <- min(df_summary$مجموع_تولید, na.rm = TRUE)
    max_prod_date <- df_summary %>% filter(مجموع_تولید == max_prod) %>% slice(1) %>% pull(تاریخ)
    min_prod_date <- df_summary %>% filter(مجموع_تولید == min_prod) %>% slice(1) %>% pull(تاریخ)
    
    max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
    min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
    max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
    min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
    
    avg_prod <- round(mean(df_summary$مجموع_تولید, na.rm = TRUE))
    avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
    
    total_prod <- sum(df_summary$مجموع_تولید, na.rm = TRUE)
    total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
    waste_ratio <- ifelse(total_prod > 0, round((total_waste / total_prod) * 100, 1), NA)
    
    HTML(paste0(
      '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
      '<b>📊 تحلیل بازه تولید از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
      '<table style="width:100%; border-collapse: collapse;">',
      '<tr><td>🔼 بیشترین تولید:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
      '<td>🔽 کمترین تولید:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
      '<tr><td>🔺 بیشترین ضایعات:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
      '<td>🔻 کمترین ضایعات:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
      '<tr><td>✅ میانگین تولید روزانه:</td><td>', avg_prod, ' آیتم</td>',
      '<td>❗️ میانگین ضایعات روزانه:</td><td>', avg_waste, '</td></tr>',
      '<tr><td colspan="2"><b>📌 نرخ ضایعات:</b></td><td colspan="2">', waste_ratio, '%</td></tr>',
      '</table>',
      '</div>'
    ))
  })
  
  
  ##############تولید به تفکیک پرس
  output$iso_plot_device_400_1 <- renderPlotly({
    df <- filtered_data()
    df_dev <- df %>% filter(`نام دستگاه` == "400-1")
    req(nrow(df_dev) > 0)
    
    df_summary <- df_dev %>%
      group_by(تاریخ) %>%
      summarise(
        تولید = sum(`میزان تولید روزانه (تعداد آیتم)`, na.rm = TRUE),
        ضایعات = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        تاریخ = as.character(تاریخ)  # خیلی مهم برای نمایش دقیق تاریخ شمسی تاریخ plotly
      )
    
    # برچسب تولید
    annotations_prod <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$تولید[i],
        text = scales::comma(df_summary$تولید[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkgreen", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # برچسب ضایعات
    annotations_def <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$ضایعات[i],
        text = scales::comma(df_summary$ضایعات[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    plot_ly() %>%
      add_lines(data = df_summary, x = ~تاریخ, y = ~تولید, name = "تولید",
                line = list(color = "darkgreen"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary, x = ~تاریخ, y = ~تولید,
                  marker = list(color = "darkgreen", size = 6), name = "تولید",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary, x = ~تاریخ, y = ~ضایعات,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "400-1 تولید کل پرس",
        xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
        yaxis = list(title = "تعداد"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$iso_plot_device_400_2 <- renderPlotly({
    df <- filtered_data()
    df_dev <- df %>% filter(`نام دستگاه` == "400-2")
    req(nrow(df_dev) > 0)
    
    df_summary <- df_dev %>%
      group_by(تاریخ) %>%
      summarise(
        تولید = sum(`میزان تولید روزانه (تعداد آیتم)`, na.rm = TRUE),
        ضایعات = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        تاریخ = as.character(تاریخ)  # خیلی مهم برای نمایش دقیق تاریخ شمسی تاریخ plotly
      )
    
    # برچسب تولید
    annotations_prod <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$تولید[i],
        text = scales::comma(df_summary$تولید[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkgreen", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # برچسب ضایعات
    annotations_def <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$ضایعات[i],
        text = scales::comma(df_summary$ضایعات[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    plot_ly() %>%
      add_lines(data = df_summary, x = ~تاریخ, y = ~تولید, name = "تولید",
                line = list(color = "darkgreen"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary, x = ~تاریخ, y = ~تولید,
                  marker = list(color = "darkgreen", size = 6), name = "تولید",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary, x = ~تاریخ, y = ~ضایعات,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "400-2 تولید کل پرس",
        xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
        yaxis = list(title = "تعداد"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$iso_plot_device_600_1 <- renderPlotly({
    df <- filtered_data()
    df_dev <- df %>% filter(`نام دستگاه` == "600-1")
    req(nrow(df_dev) > 0)
    
    df_summary <- df_dev %>%
      group_by(تاریخ) %>%
      summarise(
        تولید = sum(`میزان تولید روزانه (تعداد آیتم)`, na.rm = TRUE),
        ضایعات = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        تاریخ = as.character(تاریخ)  # خیلی مهم برای نمایش دقیق تاریخ شمسی تاریخ plotly
      )
    
    # برچسب تولید
    annotations_prod <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$تولید[i],
        text = scales::comma(df_summary$تولید[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkgreen", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # برچسب ضایعات
    annotations_def <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$ضایعات[i],
        text = scales::comma(df_summary$ضایعات[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    plot_ly() %>%
      add_lines(data = df_summary, x = ~تاریخ, y = ~تولید, name = "تولید",
                line = list(color = "darkgreen"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary, x = ~تاریخ, y = ~تولید,
                  marker = list(color = "darkgreen", size = 6), name = "تولید",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary, x = ~تاریخ, y = ~ضایعات,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "600-1 تولید کل پرس",
        xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
        yaxis = list(title = "تعداد"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$iso_plot_device_600_2 <- renderPlotly({
    df <- filtered_data()
    df_dev <- df %>% filter(`نام دستگاه` == "600-2")
    req(nrow(df_dev) > 0)
    
    df_summary <- df_dev %>%
      group_by(تاریخ) %>%
      summarise(
        تولید = sum(`میزان تولید روزانه (تعداد آیتم)`, na.rm = TRUE),
        ضایعات = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        تاریخ = as.character(تاریخ)  # خیلی مهم برای نمایش دقیق تاریخ شمسی تاریخ plotly
      )
    
    # برچسب تولید
    annotations_prod <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$تولید[i],
        text = scales::comma(df_summary$تولید[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkgreen", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # برچسب ضایعات
    annotations_def <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$ضایعات[i],
        text = scales::comma(df_summary$ضایعات[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    plot_ly() %>%
      add_lines(data = df_summary, x = ~تاریخ, y = ~تولید, name = "تولید",
                line = list(color = "darkgreen"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary, x = ~تاریخ, y = ~تولید,
                  marker = list(color = "darkgreen", size = 6), name = "تولید",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary, x = ~تاریخ, y = ~ضایعات,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "600-2 تولید کل پرس",
        xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
        yaxis = list(title = "تعداد"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$iso_plot_device_600_3 <- renderPlotly({
    df <- filtered_data()
    df_dev <- df %>% filter(`نام دستگاه` == "600-3")
    req(nrow(df_dev) > 0)
    
    df_summary <- df_dev %>%
      group_by(تاریخ) %>%
      summarise(
        تولید = sum(`میزان تولید روزانه (تعداد آیتم)`, na.rm = TRUE),
        ضایعات = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        تاریخ = as.character(تاریخ)  # خیلی مهم برای نمایش دقیق تاریخ شمسی تاریخ plotly
      )
    
    # برچسب تولید
    annotations_prod <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$تولید[i],
        text = scales::comma(df_summary$تولید[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkgreen", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # برچسب ضایعات
    annotations_def <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$ضایعات[i],
        text = scales::comma(df_summary$ضایعات[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    plot_ly() %>%
      add_lines(data = df_summary, x = ~تاریخ, y = ~تولید, name = "تولید",
                line = list(color = "darkgreen"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary, x = ~تاریخ, y = ~تولید,
                  marker = list(color = "darkgreen", size = 6), name = "تولید",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary, x = ~تاریخ, y = ~ضایعات,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "600-3 تولید کل پرس",
        xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
        yaxis = list(title = "تعداد"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$iso_plot_device_900_1 <- renderPlotly({
    df <- filtered_data()
    df_dev <- df %>% filter(`نام دستگاه` == "900-1")
    req(nrow(df_dev) > 0)
    
    df_summary <- df_dev %>%
      group_by(تاریخ) %>%
      summarise(
        تولید = sum(`میزان تولید روزانه (تعداد آیتم)`, na.rm = TRUE),
        ضایعات = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        تاریخ = as.character(تاریخ)  # خیلی مهم برای نمایش دقیق تاریخ شمسی تاریخ plotly
      )
    
    # برچسب تولید
    annotations_prod <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$تولید[i],
        text = scales::comma(df_summary$تولید[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkgreen", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # برچسب ضایعات
    annotations_def <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$ضایعات[i],
        text = scales::comma(df_summary$ضایعات[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    plot_ly() %>%
      add_lines(data = df_summary, x = ~تاریخ, y = ~تولید, name = "تولید",
                line = list(color = "darkgreen"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary, x = ~تاریخ, y = ~تولید,
                  marker = list(color = "darkgreen", size = 6), name = "تولید",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary, x = ~تاریخ, y = ~ضایعات,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "900-1 تولید کل پرس",
        xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
        yaxis = list(title = "تعداد"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$iso_plot_device_900_2 <- renderPlotly({
    df <- filtered_data()
    df_dev <- df %>% filter(`نام دستگاه` == "900-2")
    req(nrow(df_dev) > 0)
    
    df_summary <- df_dev %>%
      group_by(تاریخ) %>%
      summarise(
        تولید = sum(`میزان تولید روزانه (تعداد آیتم)`, na.rm = TRUE),
        ضایعات = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        تاریخ = as.character(تاریخ)  # خیلی مهم برای نمایش دقیق تاریخ شمسی تاریخ plotly
      )
    
    # برچسب تولید
    annotations_prod <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$تولید[i],
        text = scales::comma(df_summary$تولید[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkgreen", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # برچسب ضایعات
    annotations_def <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$ضایعات[i],
        text = scales::comma(df_summary$ضایعات[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    plot_ly() %>%
      add_lines(data = df_summary, x = ~تاریخ, y = ~تولید, name = "تولید",
                line = list(color = "darkgreen"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary, x = ~تاریخ, y = ~تولید,
                  marker = list(color = "darkgreen", size = 6), name = "تولید",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary, x = ~تاریخ, y = ~ضایعات,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "900-2 تولید کل پرس",
        xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
        yaxis = list(title = "تعداد"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  
  #تعداد تولید در برابر ایتم چینی ایزواستاتیک
  output$iso_vs_chinese_item <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) &&
          "میزان تولید روزانه (تعداد آیتم)" %in% names(df) &&
          "ضایعات تولید  روزانه (تعداد آیتم)" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(
        TotalDefects = sum(`میزان تولید روزانه (تعداد آیتم)`, na.rm = TRUE),
        DailyDefects = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE)
      ) %>%
      mutate(
        OtherDefects = TotalDefects - DailyDefects
      ) %>%
      arrange(desc(TotalDefects))
    
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    # ایجاد annotations برای نمایش عدد کل به صورت اریب روی هر بار
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`نام آیتم چینی`[i]),
        y = df_summary$TotalDefects[i],
        text = scales::comma(df_summary$TotalDefects[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 12),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom",
        bgcolor = "rgba(255, 255, 255, 0.7)", # پس‌زمینه کمی شفاف برای خوانایی بهتر
        borderpad = 2
      )
    })
    
    plot_ly(df_summary, x = ~`نام آیتم چینی`, y = ~DailyDefects, type = 'bar',
            name = 'ضایعات', marker = list(color = 'red')) %>%
      add_trace(y = ~OtherDefects, name = 'تولید سالم', marker = list(color = 'steelblue')) %>%
      layout(
        barmode = 'stack',
        title = "تفکیک تولید و ضایعات بر اساس آیتم چینی - ایزواستاتیک",
        xaxis = list(title = "آیتم چینی", tickangle = 45),
        yaxis = list(title = "تعداد کل تولید و ضایعات"),
        legend = list(x = 0.1, y = 1),
        annotations = annotations
      )
  })
  
  #آیتم در برابر تعداد تولید ایزواستاتیک
  output$iso_item_vs_production_boxplot <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) && "میزان تولید روزانه (تعداد آیتم)" %in% names(df))
    
    p <- ggplot(df, aes(x = `نام آیتم چینی`, y = `میزان تولید روزانه (تعداد آیتم)`, fill = `نام آیتم چینی`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(title = "باکس پلات میزان تولید آیتم‌ها", x = "نام آیتم چینی", y = "میزان تولید روزانه (تعداد آیتم)") +
      theme_minimal() +
      theme(
        text = element_text(family = "B Nazanin"),
        axis.text.x = element_text(angle = 45, hjust = 1)  # ← این خط اریب کردن برچسب‌هاست
      )
    
    ggplotly(p)
  })
  
  
  
  #شیفت در برابر تعداد تولید ایزواستاتیک
  output$iso_day_vs_production_boxplot <- renderPlotly({
    df <- filtered_data()
    req("ایام هفته" %in% names(df) && "میزان تولید روزانه (تعداد آیتم)" %in% names(df))
    
    p <- ggplot(df, aes(x = `ایام هفته`, y = `میزان تولید روزانه (تعداد آیتم)`, fill = `ایام هفته`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(title = " باکس پلات ایام هفته vs تولید ایزو  ", x = "ایام هفته", y = "میزان تولید روزانه (تعداد آیتم)") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"))
    
    ggplotly(p)
  })
  
  #تولید به تفکیک دستگاه**
  output$iso_machine_production <- renderPlotly({
    df <- filtered_data()
    req("نام دستگاه" %in% names(df), "میزان تولید روزانه (تعداد آیتم)" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام دستگاه`) %>%
      summarise(TotalProduction = sum(`میزان تولید روزانه (تعداد آیتم)`, na.rm = TRUE)) %>%
      arrange(desc(TotalProduction))  # مرتب‌سازی نزولی
    
    # تبدیل نام دستگاه به فاکتور با ترتیب مرتب‌شده برای مرتب بودن محور x
    df_summary$`نام دستگاه` <- factor(df_summary$`نام دستگاه`, levels = df_summary$`نام دستگاه`)
    
    p <- ggplot(df_summary, aes(x = `نام دستگاه`, y = TotalProduction, fill = `نام دستگاه`)) +
      geom_col() +
      geom_text(aes(label = scales::comma(TotalProduction)), vjust = -0.5, size = 4) +  # اضافه کردن عدد کل بالای هر ستون
      labs(title = "تولید به تفکیک دستگاه", x = "نام دستگاه", y = "تعداد تولید روزانه") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"),
            axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none")
    
    ggplotly(p)
  })
  
  
  # تعداد تولید در برابر بدنه 
  output$iso_vs_body <- renderPlotly({
    df <- filtered_data()
    req("بدنه" %in% names(df), "میزان ظرفیت تولید روزانه (تعداد آیتم)" %in% names(df))
    
    df_summary <- df %>%
      group_by(`بدنه`) %>%
      summarise(میزان_تولید = sum(`میزان تولید روزانه (تعداد آیتم)`, na.rm = TRUE)) %>%
      arrange(desc(میزان_تولید))  # مرتب‌سازی نزولی
    
    # تنظیم ترتیب فاکتور برای مرتب بودن محور x
    df_summary$`بدنه` <- factor(df_summary$`بدنه`, levels = df_summary$`بدنه`)
    
    p <- ggplot(df_summary, aes(x = `بدنه`, y = میزان_تولید, fill = `بدنه`)) +
      geom_bar(stat = "identity") +
      geom_text(aes(label = scales::comma(میزان_تولید)), vjust = -0.5, size = 4) +  # عدد کل بالای ستون
      labs(title = "تعداد تولید روزانه در برابر بدنه", x = "بدنه", y = "تعداد تولید با ضایعات") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none")
    
    ggplotly(p)
  })
  
  ###################
  #روند ضایعات روزانه ایزواستاتیک**
  #ضایعات دربرابر تاریخ
  
  output$iso_Z_combined_plot_ <- renderPlotly({
    df <- filtered_data()
    req("تاریخ" %in% names(df) && "نام دستگاه" %in% names(df) && "ضایعات تولید  روزانه (تعداد آیتم)" %in% names(df))
    
    # محاسبه مجموع ضایعات برای هر تاریخ و دستگاه
    df_summary_prod <- df %>%
      group_by(تاریخ,`نام دستگاه`) %>%
      summarise(ضایعات_روزانه = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE), .groups = "drop")
    
    # رسم نمودار ترکیبی
    p <- ggplot() +
      # خط برای تعداد ضایعات به تفکیک دستگاه
      geom_line(data = df_summary_prod, aes(x = تاریخ, y = ضایعات_روزانه, color = `نام دستگاه`, group = `نام دستگاه`), size = 1) +
      
      # نقاط برای ضایعات به تفکیک دستگاه
      geom_point(data = df_summary_prod, aes(x = تاریخ, y = ضایعات_روزانه, color = `نام دستگاه`), size = 2) +
      
      labs(title = "ضایعات به تفکیک دستگاه در برابر تاریخ", x = "تاریخ", y = "ضایعات روزانه", color = "نام دستگاه") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    # تبدیل به نمودار اینترکتیو
    ggplotly(p)
  })
  output$iso_defect_time_series <- renderPlotly({
    df <- filtered_data()
    req("تاریخ" %in% names(df) && "ضایعات تولید  روزانه (تعداد آیتم)" %in% names(df))
    
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(DailyDefects = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE))
    
    # رسم نمودار با خط قرمز نازک
    p <- ggplot(df_summary, aes(x = تاریخ, y = DailyDefects)) +
      geom_line(color = "red", size = 1.5) +  # تغییر رنگ به قرمز و ضخامت خط به نازک
      geom_point(color = "red") +
      labs(title = "ضایعات در طول زمان", x = "تاریخ", y = "ضایعات") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  output$iso_Z_combined_plot <- renderPlotly({
    df <- filtered_data()
    req("تاریخ" %in% names(df), "ضایعات تولید  روزانه (تعداد آیتم)" %in% names(df))
    
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(ضایعات = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE)) %>%
      mutate(تاریخ = as.character(تاریخ))  # حفظ فرمت شمسی به صورت رشته
    
    # ایجاد annotations برای نمایش اعداد بالای گره‌ها با زاویه 45 درجه
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$ضایعات[i],
        text = scales::comma(df_summary$ضایعات[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    plot_ly(df_summary, x = ~تاریخ, y = ~ضایعات, type = 'scatter', mode = 'lines+markers',
            line = list(color = 'red'), marker = list(size = 6),
            text = ~paste("تاریخ:", تاریخ, "<br>ضایعات:", ضایعات),
            hoverinfo = 'text') %>%
      layout(
        title = "ضایعات در برابر تاریخ",
        xaxis = list(title = "تاریخ", tickangle = -45, type = "category"),
        yaxis = list(title = "ضایعات"),
        annotations = annotations,
        showlegend = FALSE
      )
  })
  
  output$iso_combind_plot_analysis <- renderUI({
    df <- filtered_data()
    req("تاریخ" %in% names(df), "ضایعات تولید  روزانه (تعداد آیتم)" %in% names(df))
    
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(ضایعات = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE))
    
    min_row <- df_summary %>% filter(ضایعات == min(ضایعات))
    max_row <- df_summary %>% filter(ضایعات == max(ضایعات))
    avg_defects <- mean(df_summary$ضایعات, na.rm = TRUE)
    
    HTML(paste0(
      "<div style='direction: rtl; text-align: right;'>",
      "<b>تحلیل ضایعات:</b><br>",
      "کمترین ضایعات: ", scales::comma(min_row$ضایعات), " در تاریخ ", min_row$تاریخ, "<br>",
      "بیشترین ضایعات: ", scales::comma(max_row$ضایعات), " در تاریخ ", max_row$تاریخ, "<br>",
      "میانگین ضایعات: ", round(avg_defects, 2),
      "</div>"
    ))
  })
  
  #تعداد ضایعات در برابر ایتم چینی ایزواستاتیک
  output$iso_Z_vs_chinese_item <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) && "ضایعات تولید  روزانه (تعداد آیتم)" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(میزان_ضایعات = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE)) %>%
      arrange(desc(میزان_ضایعات))
    
    # سطح factor با ترتیب دلخواه برای مرتب بودن x-axis
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    # annotations برای نمایش عدد روی هر bar
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`نام آیتم چینی`[i]),
        y = df_summary$میزان_ضایعات[i],
        text = scales::comma(df_summary$میزان_ضایعات[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 12),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom"
      )
    })
    
    plot_ly(
      data = df_summary,
      x = ~`نام آیتم چینی`,
      y = ~میزان_ضایعات,
      type = 'bar',
      marker = list(color = 'steelblue'),
      showlegend = FALSE,
      hovertemplate = paste("آیتم: %{x}<br>تعداد: %{y}<extra></extra>")
    ) %>%
      layout(
        title = "میزان ضایعات در برابر آیتم چینی",
        xaxis = list(title = "آیتم چینی", tickangle = 45, categoryorder = "array", categoryarray = df_summary$`نام آیتم چینی`),
        yaxis = list(title = "تعداد ضایعات"),
        annotations = annotations
      )
  })
  
  
  #نام ایتم  در برابر تعداد ضایعات ایزواستاتیک
  output$iso_Z_item_vs_production_boxplot <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) && "ضایعات تولید  روزانه (تعداد آیتم)" %in% names(df))
    
    p <- ggplot(df, aes(x = `نام آیتم چینی`, y = `ضایعات تولید  روزانه (تعداد آیتم)`, fill = `نام آیتم چینی`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(title = "باکس پلات میزان ضایعات ایتم ها", x = "نام آیتم چینی", y = "ضایعات تولید  روزانه (تعداد آیتم)") +
      theme_minimal() +
      theme(
        text = element_text(family = "B Nazanin"),
        axis.text.x = element_text(angle = 45, hjust = 1)  # چرخاندن محور x به 45 درجه
      )
    
    ggplotly(p)
  })
  
  
  #روز هفته در برابر تعداد ضایعات ایزواستاتیک
  output$iso_Z_day_vs_production_boxplot <- renderPlotly({
    df <- filtered_data()
    req("ایام هفته" %in% names(df) && "ضایعات تولید  روزانه (تعداد آیتم)" %in% names(df))
    
    p <- ggplot(df, aes(x = `ایام هفته`, y = `ضایعات تولید  روزانه (تعداد آیتم)`, fill = `ایام هفته`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(title = " باکس پلات ایام هفته vs ضایعات ایزو  ", x = "ایام هفته", y = "ضایعات تولید  روزانه (تعداد آیتم)") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"))
    
    ggplotly(p)
  })
  
  #ضایعات به تفکیک دستگاه**
  output$iso_Z_machine_production <- renderPlotly({
    df <- filtered_data()
    
    req("نام دستگاه" %in% names(df), 
        "ضایعات تولید  روزانه (تعداد آیتم)" %in% names(df))  # اصلاح نام ستون
    req(nrow(df) > 0)
    
    df_summary <- df %>%
      group_by(`نام دستگاه`) %>%
      summarise(ضایعات = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE)) %>%
      arrange(desc(ضایعات))
    
    df_summary$`نام دستگاه` <- factor(df_summary$`نام دستگاه`, levels = df_summary$`نام دستگاه`)
    
    p <- ggplot(df_summary, aes(x = `نام دستگاه`, y = ضایعات, fill = `نام دستگاه`)) +
      geom_col() +
      geom_text(aes(label = scales::comma(ضایعات)), vjust = -0.5, size = 4) +
      labs(title = "ضایعات به تفکیک دستگاه", x = "نام دستگاه", y = "تعداد ضایعات") +
      theme_minimal() +
      theme(
        text = element_text(family = "B Nazanin"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none"
      )
    
    ggplotly(p)
  })
  
  # تعداد تولید در برابر بدنه 
  output$iso_Z_vs_body <- renderPlotly({
    df <- filtered_data()
    req("بدنه" %in% names(df), "ضایعات تولید  روزانه (تعداد آیتم)" %in% names(df))
    
    df_summary <- df %>%
      group_by(`بدنه`) %>%
      summarise(میزان_ضایعات = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE)) %>%
      arrange(desc(میزان_ضایعات))
    
    # تنظیم ترتیب فاکتور برای مرتب بودن محور x
    df_summary$`بدنه` <- factor(df_summary$`بدنه`, levels = df_summary$`بدنه`)
    
    p <- ggplot(df_summary, aes(x = `بدنه`, y = میزان_ضایعات, fill = `بدنه`)) +
      geom_bar(stat = "identity") +
      geom_text(aes(label = scales::comma(میزان_ضایعات)), vjust = -0.5, size = 4) +  # عدد کل بالای ستون
      labs(title = "تعداد  ضایعات در برابر بدنه", x = "بدنه", y = "تعداد ضایعات") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none")
    
    ggplotly(p)
  })
  
  
  #نمودار توقفات فنی ایزو
  output$iso_stop_by_type_plot <- renderPlotly({
    df <- filtered_data()
    
    # بررسی وجود ستون‌ها
    req(
      "تاریخ" %in% names(df) &&
        "مجموع توقفات فنی روزانه(دقیقه)" %in% names(df) &&
        "مجموع توقفات صنایع روزانه(دقیقه)" %in% names(df) &&
        "مجموع توقفات تولیدی روزانه(دقیقه)" %in% names(df) &&
        "مجموع توقفات قالب روزانه(دقیقه)" %in% names(df)
    )
    
    # تبدیل داده‌ها به فرمت long (فقط جمع توقفات، بدون دستگاه)
    df_long <- df %>%
      pivot_longer(
        cols = c(
          "مجموع توقفات فنی روزانه(دقیقه)",
          "مجموع توقفات صنایع روزانه(دقیقه)",
          "مجموع توقفات تولیدی روزانه(دقیقه)",
          "مجموع توقفات قالب روزانه(دقیقه)"
        ),
        names_to = "نوع توقف فنی",
        values_to = "مقدار توقف"
      ) %>%
      group_by(تاریخ, `نوع توقف فنی`) %>%
      summarise(مقدار_توقف = sum(`مقدار توقف`, na.rm = TRUE), .groups = "drop")
    
    # رسم نمودار
    p <- ggplot(df_long, aes(x = تاریخ, y = مقدار_توقف, color = `نوع توقف فنی`)) +
      geom_line(size = 1) +
      geom_point(size = 2) +
      labs(
        title = "مقدار توقفات فنی در طول زمان به تفکیک نوع توقف",
        x = "تاریخ",
        y = "مقدار توقف (دقیقه)",
        color = "نوع توقف فنی"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  # UI بخش فیلترها
  output$iso_stop_combined_plot_ui <- renderUI({
    df <- filtered_data() # داده‌های فیلتر شده
    
    # فیلتر کردن انواع توقفات فنی
    stop_types <- unique(c("مجموع توقفات فنی روزانه(دقیقه)", 
                           "مجموع توقفات صنایع روزانه(دقیقه)", 
                           "مجموع توقفات تولیدی روزانه(دقیقه)", 
                           "مجموع توقفات قالب روزانه(دقیقه)"))
    
    # فیلتر کردن دستگاه‌ها
    devices <- unique(df$`نام دستگاه`)
    
    tagList(
      selectInput("stop_type", "نوع توقف فنی", choices = stop_types, selected = stop_types, multiple = TRUE),
      selectInput("device", "دستگاه", choices = devices, selected = devices, multiple = TRUE),
      plotlyOutput("iso_stop_combined_plot_")
    )
  })
  output$iso_stop_combined_plot_ <- renderPlotly({
    df <- filtered_data()
    
    # بررسی وجود ستون‌ها با نام‌های صحیح
    req("تاریخ" %in% names(df) &&
          "نام دستگاه" %in% names(df) &&
          "مجموع توقفات فنی روزانه(دقیقه)" %in% names(df) &&
          "مجموع توقفات صنایع روزانه(دقیقه)" %in% names(df) &&
          "مجموع توقفات تولیدی روزانه(دقیقه)" %in% names(df) &&
          "مجموع توقفات قالب روزانه(دقیقه)" %in% names(df))
    
    # تبدیل داده‌ها به فرمت long
    df_long <- df %>%
      pivot_longer(
        cols = c(
          "مجموع توقفات فنی روزانه(دقیقه)",
          "مجموع توقفات صنایع روزانه(دقیقه)",
          "مجموع توقفات تولیدی روزانه(دقیقه)",
          "مجموع توقفات قالب روزانه(دقیقه)"
        ),
        names_to = "نوع توقف فنی",
        values_to = "مقدار توقف"
      ) %>%
      group_by(تاریخ, `نام دستگاه`, `نوع توقف فنی`) %>%
      summarise(مقدار_توقف = sum(`مقدار توقف`, na.rm = TRUE), .groups = "drop")
    
    # رسم نمودار با facet_wrap برای نوع توقف
    p <- ggplot(df_long, aes(x = تاریخ, y = مقدار_توقف, color = `نام دستگاه`,
                             group = `نام دستگاه`,
                             text = paste("تاریخ:", تاریخ,
                                          "<br>دستگاه:", `نام دستگاه`,
                                          "<br>مقدار توقف:", مقدار_توقف))) +
      geom_line(size = 1) +
      geom_point(size = 2) +
      facet_wrap(~ `نوع توقف فنی`, scales = "free_y") +
      labs(title = "توقفات فنی به تفکیک نوع توقف و دستگاه",
           x = "تاریخ", y = "مقدار توقف (دقیقه)", color = "نام دستگاه") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p, tooltip = "text")
  })
  
  #میزان محصول تولید نشده به دلیل توقف فنی 
  ######################
  # نمودارهای ریخته گری
  
  output$R_combined_plot <- renderPlotly({
    df <- filtered_data()
    req("تاریخ" %in% names(df) && 
          "تولید" %in% names(df) && 
          "ضایعات" %in% names(df))
    
    df_summary_prod <- df %>%
      group_by(تاریخ) %>%
      summarise(TotalDefects = sum(`تولید`, na.rm = TRUE), .groups = "drop")
    
    df_summary_def <- df %>%
      group_by(تاریخ) %>%
      summarise(DailyDefects = sum(`ضایعات`, na.rm = TRUE), .groups = "drop")
    
    # برچسب‌ها
    annotations_prod <- lapply(1:nrow(df_summary_prod), function(i) {
      list(
        x = df_summary_prod$تاریخ[i],
        y = df_summary_prod$TotalDefects[i],
        text = scales::comma(df_summary_prod$TotalDefects[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkblue", size = 10),
        textangle = 25,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    annotations_def <- lapply(1:nrow(df_summary_def), function(i) {
      list(
        x = df_summary_def$تاریخ[i],
        y = df_summary_def$DailyDefects[i],
        text = scales::comma(df_summary_def$DailyDefects[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 10),
        textangle = 30,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    output$production_R_analysis <- renderUI({
      df <- filtered_data()
      
      req("تاریخ" %in% names(df),
          "تولید" %in% names(df),
          "ضایعات" %in% names(df))
      
      df$تاریخ <- as.Date(df$تاریخ)
      
      df_summary <- df %>%
        group_by(تاریخ) %>%
        summarise(
          مجموع_تولید = sum(`تولید`, na.rm = TRUE),
          مجموع_ضایعات = sum(`ضایعات`, na.rm = TRUE),
          .groups = "drop"
        )
      
      start_date <- min(df_summary$تاریخ, na.rm = TRUE)
      end_date <- max(df_summary$تاریخ, na.rm = TRUE)
      
      max_prod <- max(df_summary$مجموع_تولید, na.rm = TRUE)
      min_prod <- min(df_summary$مجموع_تولید, na.rm = TRUE)
      max_prod_date <- df_summary %>% filter(مجموع_تولید == max_prod) %>% slice(1) %>% pull(تاریخ)
      min_prod_date <- df_summary %>% filter(مجموع_تولید == min_prod) %>% slice(1) %>% pull(تاریخ)
      
      max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
      min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
      max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
      min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
      
      avg_prod <- round(mean(df_summary$مجموع_تولید, na.rm = TRUE))
      avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
      
      total_prod <- sum(df_summary$مجموع_تولید, na.rm = TRUE)
      total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
      waste_ratio <- ifelse(total_prod > 0, round((total_waste / (total_prod+total_waste)) * 100, 1), NA)
      
      HTML(paste0(
        '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
        '<b>📊 تحلیل بازه تولید از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
        '<table style="width:100%; border-collapse: collapse;">',
        '<tr><td>🔼 بیشترین تولید:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
        '<td>🔽 کمترین تولید:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>🔺 بیشترین ضایعات:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
        '<td>🔻 کمترین ضایعات:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>✅ میانگین تولید روزانه:</td><td>', avg_prod, ' آیتم</td>',
        '<td>❗️ میانگین ضایعات روزانه:</td><td>', avg_waste, '</td></tr>',
        '<tr><td colspan="2"><b>📌 نسبت ضایعات به کل:</b></td><td colspan="2">', waste_ratio, '%</td></tr>',
        '</table>',
        '</div>'
      ))
    })
    
    # رسم نمودار
    plot_ly() %>%
      add_lines(data = df_summary_prod, x = ~تاریخ, y = ~TotalDefects, name = "تولیدخالص",
                line = list(color = "darkblue"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_prod, x = ~تاریخ, y = ~TotalDefects,
                  marker = list(color = "darkblue", size = 6), name = "تولیدخالص",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_def, x = ~تاریخ, y = ~DailyDefects,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "تعداد تولید خالص روزانه در برابر تاریخ",
        xaxis = list(title = "تاریخ", tickangle = 30, type = "category"),  # <-- مهم
        yaxis = list(title = "تعداد تولید خالص"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  
  
  #تعداد تولید در برابر ایتم چینی ریخته گری
  output$R_vs_chinese_item <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df),
        "تولید" %in% names(df),
        "ضایعات" %in% names(df))
    
    df <- df %>%
      mutate(`نام آیتم چینی` = ifelse(is.na(`نام آیتم چینی`), "دسته", `نام آیتم چینی`))
    
    df_summary <- df %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(
        Production = sum(تولید, na.rm = TRUE),   # تولید خالص
        Defects = sum(ضایعات, na.rm = TRUE)      # ضایعات جدا
      ) %>%
      mutate(
        TotalWithDefects = Production + Defects  # کل تولید با ضایعات
      ) %>%
      arrange(desc(TotalWithDefects))
    
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`نام آیتم چینی`[i]),
        y = df_summary$TotalWithDefects[i],
        text = scales::comma(df_summary$TotalWithDefects[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 12),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom",
        bgcolor = "rgba(255,255,255,0.7)",
        borderpad = 2
      )
    })
    
    plot_ly(df_summary, x = ~`نام آیتم چینی`, y = ~Defects, type = 'bar',
            name = 'ضایعات', marker = list(color = 'red')) %>%
      add_trace(y = ~Production, name = 'تولید خالص', marker = list(color = 'steelblue')) %>%
      layout(
        barmode = 'stack',
        title = "تفکیک تولید خالص و ضایعات بر اساس آیتم چینی- ریخته گری",
        xaxis = list(title = "آیتم چینی", tickangle = 45),
        yaxis = list(title = "مقدار کل تولید با ضایعات"),
        legend = list(x = 0.1, y = 1),
        annotations = annotations
      )
  })
  
    
  
  #شیفت در برابر تعداد تولید ریخته گری
  output$R_item_vs_production_boxplot <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) && "تولید" %in% names(df))
    
    p <- ggplot(df, aes(x = `نام آیتم چینی`, y = `تولید`, fill = `نام آیتم چینی`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(title = "باکس پلات میزان تولید آیتم‌ها", x = "نام آیتم چینی", y = "تولید") +
      theme_minimal() +
      theme(
        text = element_text(family = "B Nazanin"),
        axis.text.x = element_text(angle = 45, hjust = 1)
      )
    
    ggplotly(p)
  })
  
  
  
  #ایام هفته در برابر تعداد تولید ریخته گری
  output$R_day_vs_production_boxplot <- renderPlotly({
    df <- filtered_data()
    req("ایام هفته" %in% names(df) && "تولید" %in% names(df))
    
    p <- ggplot(df, aes(x = `ایام هفته`, y = `تولید`, fill = `ایام هفته`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(title = " باکس پلات ایام هفته vs تولید ریخته گری  ", x = "ایام هفته", y = "تولید") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"))
    
    ggplotly(p)
  })
  
  #تولید به تفکیک دستگاه**
  
  # تعداد تولید در برابر بدنه 
  output$R_vs_body <- renderPlotly({
    df <- filtered_data()
    req("بدنه" %in% names(df), "تولید" %in% names(df))
    
    df_summary <- df %>%
      group_by(`بدنه`) %>%
      summarise(میزان_تولید = sum(`تولید`, na.rm = TRUE)) %>%
      arrange(desc(میزان_تولید))  # مرتب‌سازی نزولی
    
    # تنظیم ترتیب فاکتور برای مرتب بودن محور x
    df_summary$`بدنه` <- factor(df_summary$`بدنه`, levels = df_summary$`بدنه`)
    
    p <- ggplot(df_summary, aes(x = `بدنه`, y = میزان_تولید, fill = `بدنه`)) +
      geom_bar(stat = "identity") +
      geom_text(aes(label = scales::comma(میزان_تولید)), vjust = -0.5, size = 4) +  # عدد کل بالای ستون
      labs(title = "تعداد تولید روزانه در برابر بدنه", x = "بدنه", y = "تعداد تولید خالص") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none")
    
    ggplotly(p)
  })
  ###################
  #روند ضایعات روزانه ریخته گری**
  output$R_Z_combined_plot <- renderPlotly({
    df <- filtered_data()
    req("تاریخ" %in% names(df), "ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(ضایعات = sum(`ضایعات`, na.rm = TRUE)) %>%
      mutate(تاریخ = as.character(تاریخ))  # حفظ فرمت شمسی به صورت رشته
    
    # ایجاد annotations برای نمایش اعداد بالای گره‌ها با زاویه 45 درجه
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = df_summary$تاریخ[i],
        y = df_summary$ضایعات[i],
        text = scales::comma(df_summary$ضایعات[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 12),
        textangle = 45,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    plot_ly(df_summary, x = ~تاریخ, y = ~ضایعات, type = 'scatter', mode = 'lines+markers',
            line = list(color = 'red'), marker = list(size = 6),
            text = ~paste("تاریخ:", تاریخ, "<br>ضایعات:", ضایعات),
            hoverinfo = 'text') %>%
      layout(
        title = "ضایعات در برابر تاریخ",
        xaxis = list(title = "تاریخ", tickangle = -45, type = "category"),
        yaxis = list(title = "ضایعات"),
        annotations = annotations,
        showlegend = FALSE
      )
  })
  output$R_combind_plot_analysis <- renderUI({
    df <- filtered_data()
    req("تاریخ" %in% names(df), "ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(ضایعات = sum(`ضایعات`, na.rm = TRUE))
    
    min_row <- df_summary %>% filter(ضایعات == min(ضایعات))
    max_row <- df_summary %>% filter(ضایعات == max(ضایعات))
    avg_defects <- mean(df_summary$ضایعات, na.rm = TRUE)
    
    HTML(paste0(
      "<div style='direction: rtl; text-align: right;'>",
      "<b>تحلیل ضایعات:</b><br>",
      "کمترین ضایعات: ", scales::comma(min_row$ضایعات), " در تاریخ ", min_row$تاریخ, "<br>",
      "بیشترین ضایعات: ", scales::comma(max_row$ضایعات), " در تاریخ ", max_row$تاریخ, "<br>",
      "میانگین ضایعات: ", round(avg_defects, 2),
      "</div>"
    ))
  })
  #تعداد ضایعات در برابر ایتم چینی ریخته گری
  output$R_Z_vs_chinese_item <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) && "ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(میزان_ضایعات = sum(`ضایعات`, na.rm = TRUE)) %>%
      arrange(desc(میزان_ضایعات))
    
    # سطح factor با ترتیب دلخواه برای مرتب بودن x-axis
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    # annotations برای نمایش عدد روی هر bar
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`نام آیتم چینی`[i]),
        y = df_summary$میزان_ضایعات[i],
        text = scales::comma(df_summary$میزان_ضایعات[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 12),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom"
      )
    })
    
    plot_ly(
      data = df_summary,
      x = ~`نام آیتم چینی`,
      y = ~میزان_ضایعات,
      type = 'bar',
      marker = list(color = 'steelblue'),
      showlegend = FALSE,
      hovertemplate = paste("آیتم: %{x}<br>تعداد: %{y}<extra></extra>")
    ) %>%
      layout(
        title = "میزان ضایعات در برابر آیتم چینی",
        xaxis = list(title = "آیتم چینی", tickangle = 45, categoryorder = "array", categoryarray = df_summary$`نام آیتم چینی`),
        yaxis = list(title = "تعداد ضایعات"),
        annotations = annotations
      )
  })
  #نام ایتم  در برابر تعداد ضایعات ریخته گری
  output$R_Z_vs_production_boxplot <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) && "ضایعات" %in% names(df))
    
    p <- ggplot(df, aes(x = `نام آیتم چینی`, y = `ضایعات`, fill = `نام آیتم چینی`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(title = "باکس پلات میزان ضایعات ایتم ها", x = "نام آیتم چینی", y = "ضایعات") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"))
    
    ggplotly(p)
  })
  
  #روز هفته در برابر تعداد ضایعات ریخته گری
  output$R_Z_day_vs_production_boxplot <- renderPlotly({
    df <- filtered_data()
    req("ایام هفته" %in% names(df) && "ضایعات" %in% names(df))
    
    p <- ggplot(df, aes(x = `ایام هفته`, y = `ضایعات`, fill = `ایام هفته`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(title = " باکس پلات ایام هفته vs ضایعات ریخته گری  ", x = "ایام هفته", y = "ضایعات") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"))
    
    ggplotly(p)
  })
  
  # تعداد ضایعات در برابر بدنه 
  output$R_Z_vs_body <- renderPlotly({
    df <- filtered_data()
    req("بدنه" %in% names(df), "ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`بدنه`) %>%
      summarise(میزان_ضایعات = sum(`ضایعات`, na.rm = TRUE)) %>%
      arrange(desc(میزان_ضایعات))
    
    # تنظیم ترتیب فاکتور برای مرتب بودن محور x
    df_summary$`بدنه` <- factor(df_summary$`بدنه`, levels = df_summary$`بدنه`)
    
    p <- ggplot(df_summary, aes(x = `بدنه`, y = میزان_ضایعات, fill = `بدنه`)) +
      geom_bar(stat = "identity") +
      geom_text(aes(label = scales::comma(میزان_ضایعات)), vjust = -0.5, size = 4) +  # عدد کل بالای ستون
      labs(title = "تعداد  ضایعات در برابر بدنه", x = "بدنه", y = "تعداد ضایعات") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none")
    
    ggplotly(p)
  })
  
  output$iso_Z_machine_production <- renderPlotly({
    df <- filtered_data()
    
    req("نام دستگاه" %in% names(df), 
        "ضایعات تولید  روزانه (تعداد آیتم)" %in% names(df))  # اصلاح نام ستون
    req(nrow(df) > 0)
    
    df_summary <- df %>%
      group_by(`نام دستگاه`) %>%
      summarise(ضایعات = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE)) %>%
      arrange(desc(ضایعات))
    
    df_summary$`نام دستگاه` <- factor(df_summary$`نام دستگاه`, levels = df_summary$`نام دستگاه`)
    
    p <- ggplot(df_summary, aes(x = `نام دستگاه`, y = ضایعات, fill = `نام دستگاه`)) +
      geom_col() +
      geom_text(aes(label = scales::comma(ضایعات)), vjust = -0.5, size = 4) +
      labs(title = "ضایعات به تفکیک دستگاه", x = "نام دستگاه", y = "تعداد ضایعات") +
      theme_minimal() +
      theme(
        text = element_text(family = "B Nazanin"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none"
      )
    
    ggplotly(p)
  })
  ###############نمودارهای ایستگاه پرداخت
  # نمودارهای پرداخت
  
  #روند پرداخت روزانه 
  output$par_combined_plot <- renderPlotly({
    df <- filtered_data()
    req("تاریخ" %in% names(df) && 
          "تعداد آیتم پرداخت شده" %in% names(df) && 
          "کل ضایعات" %in% names(df))
    
    df_summary_prod <- df %>%
      group_by(تاریخ) %>%
      summarise(پرداخت_شده = sum(`تعداد آیتم پرداخت شده`, na.rm = TRUE), .groups = "drop")
    
    df_summary_def <- df %>%
      group_by(تاریخ) %>%
      summarise(DailyDefects = sum(`کل ضایعات`, na.rm = TRUE), .groups = "drop")
    
    # برچسب‌ها
    annotations_prod <- lapply(1:nrow(df_summary_prod), function(i) {
      list(
        x = df_summary_prod$تاریخ[i],
        y = df_summary_prod$پرداخت_شده[i],
        text = scales::comma(df_summary_prod$پرداخت_شده[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkblue", size = 10),
        textangle = 25,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    annotations_def <- lapply(1:nrow(df_summary_def), function(i) {
      list(
        x = df_summary_def$تاریخ[i],
        y = df_summary_def$DailyDefects[i],
        text = scales::comma(df_summary_def$DailyDefects[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 10),
        textangle = 30,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # رسم نمودار
    plot_ly() %>%
      add_lines(data = df_summary_prod, x = ~تاریخ, y = ~پرداخت_شده, name = "پرداخت ",
                line = list(color = "darkblue"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_prod, x = ~تاریخ, y = ~پرداخت_شده,
                  marker = list(color = "darkblue", size = 6), name = "پرداخت ",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_def, x = ~تاریخ, y = ~DailyDefects,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "تعداد آیتم پرداخت شده روزانه و ضایعات در برابر تاریخ",
        xaxis = list(title = "تاریخ", tickangle = 30, type = "category"),  # <-- مهم
        yaxis = list(title = "تعداد پرداخت / ضایعات"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$pardakht_analysis <- renderUI({
    df <- filtered_data()
    
    req("تاریخ" %in% names(df),
        "تعداد آیتم پرداخت شده" %in% names(df),
        "کل ضایعات" %in% names(df))
    
    df$تاریخ <- as.Date(df$تاریخ)
    
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(
        مجموع_تولید = sum(`تعداد آیتم پرداخت شده`, na.rm = TRUE),
        مجموع_ضایعات = sum(`کل ضایعات`, na.rm = TRUE),
        .groups = "drop"
      )
    
    start_date <- min(df_summary$تاریخ, na.rm = TRUE)
    end_date <- max(df_summary$تاریخ, na.rm = TRUE)
    
    max_prod <- max(df_summary$مجموع_تولید, na.rm = TRUE)
    min_prod <- min(df_summary$مجموع_تولید, na.rm = TRUE)
    max_prod_date <- df_summary %>% filter(مجموع_تولید == max_prod) %>% slice(1) %>% pull(تاریخ)
    min_prod_date <- df_summary %>% filter(مجموع_تولید == min_prod) %>% slice(1) %>% pull(تاریخ)
    
    max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
    min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
    max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
    min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
    
    avg_prod <- round(mean(df_summary$مجموع_تولید, na.rm = TRUE))
    avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
    
    total_prod <- sum(df_summary$مجموع_تولید, na.rm = TRUE)
    total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
    waste_ratio <- ifelse(total_prod > 0, round((total_waste / (total_prod+total_waste)) * 100, 1), NA)
    
    HTML(paste0(
      '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
      '<b>📊 تحلیل بازه پرداخت از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
      '<table style="width:100%; border-collapse: collapse;">',
      '<tr><td>🔼 بیشترین پرداخت:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
      '<td>🔽 کمترین پرداخت:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
      '<tr><td>🔺 بیشترین ضایعات پرداخت:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
      '<td>🔻 کمترین ضایعات پردخت:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
      '<tr><td>✅ میانگین پرداخت روزانه:</td><td>', avg_prod, ' آیتم</td>',
      '<td>❗️ میانگین ضایعات پرداخت روزانه:</td><td>', avg_waste, '</td></tr>',
      '<tr><td colspan="2"><b>📌 نسبت ضایعات پرداخت به کل:</b></td><td colspan="2">', waste_ratio, '%</td></tr>',
      '</table>',
      '</div>'
    ))
  })
  output$par_dough_plot <- renderPlotly({
    df <- filtered_data()
    req(all(c("تاریخ", "تعداد آیتم پرداخت شده", "کل ضایعات", "نوع تولید") %in% names(df)))
    
    df_dough <- df %>% filter(`نوع تولید` == "دوغابی")
    
    df_summary_prod <- df_dough %>%
      group_by(تاریخ) %>%
      summarise(پرداخت_روزانه = sum(`تعداد آیتم پرداخت شده`, na.rm = TRUE), .groups = "drop")
    
    df_summary_def <- df_dough %>%
      group_by(تاریخ) %>%
      summarise(ضایعات_پرداخت = sum(`کل ضایعات`, na.rm = TRUE), .groups = "drop")
    
    # برچسب‌ها
    annotations_prod <- lapply(1:nrow(df_summary_prod), function(i) {
      list(
        x = df_summary_prod$تاریخ[i],
        y = df_summary_prod$پرداخت_روزانه[i],
        text = scales::comma(df_summary_prod$پرداخت_روزانه[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkgreen", size = 10),
        textangle = 25,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    annotations_def <- lapply(1:nrow(df_summary_def), function(i) {
      list(
        x = df_summary_def$تاریخ[i],
        y = df_summary_def$ضایعات_پرداخت[i],
        text = scales::comma(df_summary_def$ضایعات_پرداخت[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 10),
        textangle = 30,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # رسم نمودار
    plot_ly() %>%
      add_lines(data = df_summary_prod, x = ~تاریخ, y = ~پرداخت_روزانه, name = "پرداخت ",
                line = list(color = "darkgreen"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_prod, x = ~تاریخ, y = ~پرداخت_روزانه,
                  marker = list(color = "darkgreen", size = 6), name = "پرداخت ",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_def, x = ~تاریخ, y = ~ضایعات_پرداخت,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "تعداد آیتم پرداخت شده روزانه و ضایعات در برابر تاریخ-دوغابی",
        xaxis = list(title = "تاریخ", tickangle = 30, type = "category"),  # <-- مهم
        yaxis = list(title = "تعداد پرداخت /  ضایعات"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  
  output$par_rikhte_plot <- renderPlotly({
    df <- filtered_data()
    req(all(c("تاریخ", "تعداد آیتم پرداخت شده", "کل ضایعات", "نوع تولید") %in% names(df)))
    
    df_dough <- df %>% filter(`نوع تولید` == "ریخته گری")
    
    df_summary_prod <- df_dough %>%
      group_by(تاریخ) %>%
      summarise(پرداخت_روزانه = sum(`تعداد آیتم پرداخت شده`, na.rm = TRUE), .groups = "drop")
    
    df_summary_def <- df_dough %>%
      group_by(تاریخ) %>%
      summarise(ضایعات_پرداخت = sum(`کل ضایعات`, na.rm = TRUE), .groups = "drop")
    
    # برچسب‌ها
    annotations_prod <- lapply(1:nrow(df_summary_prod), function(i) {
      list(
        x = df_summary_prod$تاریخ[i],
        y = df_summary_prod$پرداخت_روزانه[i],
        text = scales::comma(df_summary_prod$پرداخت_روزانه[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkgreen", size = 10),
        textangle = 25,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    annotations_def <- lapply(1:nrow(df_summary_def), function(i) {
      list(
        x = df_summary_def$تاریخ[i],
        y = df_summary_def$ضایعات_پرداخت[i],
        text = scales::comma(df_summary_def$ضایعات_پرداخت[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 10),
        textangle = 30,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    # رسم نمودار
    plot_ly() %>%
      add_lines(data = df_summary_prod, x = ~تاریخ, y = ~پرداخت_روزانه, name = "پرداخت ",
                line = list(color = "darkgreen"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_prod, x = ~تاریخ, y = ~پرداخت_روزانه,
                  marker = list(color = "darkgreen", size = 6), name = "پرداخت ",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_def, x = ~تاریخ, y = ~ضایعات_پرداخت,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "تعداد آیتم پرداخت شده روزانه و ضایعات در برابر تاریخ- ریخته گری",
        xaxis = list(title = "تاریخ", tickangle = 30, type = "category"),  # <-- مهم
        yaxis = list(title = "تعداد پرداخت /  ضایعات"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$par_badane_vs_production_boxplot <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) && "تعداد آیتم پرداخت شده" %in% names(df))
    
    p <- ggplot(df, aes(x = `نام آیتم چینی`, y = `تعداد آیتم پرداخت شده`, fill = `نام آیتم چینی`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(
        title = "باکس پلات میزان پرداخت به تفکیک آیتم",
        x = "نام آیتم چینی",
        y = "تعداد آیتم پرداخت شده"
      ) +
      theme_minimal() +
      theme(
        text = element_text(family = "B Nazanin"),
        axis.text.x = element_text(angle = 45, hjust = 1)  # 👈 زاویه و چیدمان محور X
    )
    
    ggplotly(p)
  })
  #ایام هفته در برابر تعداد پرداخت 
  output$par_day_vs_production_boxplot <- renderPlotly({
    df <- filtered_data()
    req("ایام هفته" %in% names(df) && "تعداد آیتم پرداخت شده" %in% names(df))
    
    p <- ggplot(df, aes(x = `ایام هفته`, y = `تعداد آیتم پرداخت شده`, fill = `ایام هفته`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(title = " باکس پلات ایام هفته vs تعداد پرداخت شده ", x = "ایام هفته", y = "تعداد آیتم پرداخت شده") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"))
    
    ggplotly(p)
  })
  #پرداخت به تفکیک نوع بدنه**
  output$par_type_production <- renderPlotly({
    df <- filtered_data()
    req("نوع تولید" %in% names(df) && "تعداد آیتم پرداخت شده" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نوع تولید`) %>%
      summarise(TotalProduction = sum(`تعداد آیتم پرداخت شده`, na.rm = TRUE))
    
    p <- ggplot(df_summary, aes(x = `نوع تولید`, y = TotalProduction, fill = `نوع تولید`)) +
      geom_col() +
      labs(title = "تعداد آیتم پرداخت شده به تفکیک نوع تولید", x = "نوع تولید", y = "تعداد آیتم پرداخت شده") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"),
            axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none")
    
    ggplotly(p)
  })
################
  #روند ضایعات روزانه پرداخت**
  
  output$pardakht_stop_by_type_plot <- renderPlotly({
    df <- filtered_data()
    
    # بررسی وجود ستون‌ها - بدون ویرگول اضافی
    req(
      "تاریخ" %in% names(df),
      "ضایعات تولید" %in% names(df),
      "ضایعات پرداخت" %in% names(df)
    )
    # تبدیل به فرمت long
    df_long <- df %>%
      pivot_longer(
        cols = c("ضایعات تولید", "ضایعات پرداخت"),
        names_to = "نوع ضایعات",
        values_to = "مقدار ضایعات"
      ) %>%
      group_by(تاریخ, `نوع ضایعات`) %>%
      summarise(مقدار_ضایعات = sum(`مقدار ضایعات`, na.rm = TRUE), .groups = "drop")
    # رسم نمودار
    p <- ggplot(df_long, aes(x = تاریخ, y = مقدار_ضایعات, color = `نوع ضایعات`)) +
      geom_line(size = 1) +
      geom_point(size = 2) +
      labs(
        title = "(مقدار ضایعات در طول زمان (تولید/پرداخت",
        x = "تاریخ",
        y = "مقدار ضایعات",
        color = "نوع ضایعات"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  output$pardakht_Z_by_type_plot <- renderPlotly({
    df <- filtered_data()
    
    # بررسی وجود ستون‌ها
    req(
      "تاریخ" %in% names(df),
      "ترک" %in% names(df),
      "حباب" %in% names(df),
      "رگه" %in% names(df),
      "دفرمگی" %in% names(df),
      "فرورفتگی" %in% names(df),
      "دانه خارجی" %in% names(df),
      "تاول" %in% names(df),
      "دوپله" %in% names(df),
      "جابجایی" %in% names(df),
      "ضایعات پرداخت" %in% names(df)
    )
    
    # فیلتر کردن فقط برای ضایعات پرداخت
    df_long <- df %>%
      select(تاریخ, "ترک", "حباب", "رگه", "دفرمگی", "فرورفتگی", "دانه خارجی", "تاول", "دوپله", "جابجایی") %>%
      pivot_longer(
        cols = c("ترک", "حباب", "رگه", "دفرمگی", "فرورفتگی", "دانه خارجی", "تاول", "دوپله", "جابجایی"),
        names_to = "نوع ضایعه",
        values_to = "مقدار ضایعات"
      ) %>%
      group_by(تاریخ, `نوع ضایعه`) %>%
      summarise(مقدار_ضایعات = sum(`مقدار ضایعات`, na.rm = TRUE), .groups = "drop")
    
    # رسم نمودار
    p <- ggplot(df_long, aes(x = تاریخ, y = مقدار_ضایعات, color = `نوع ضایعه`)) +
      geom_line(size = 1) +
      geom_point(size = 2) +
      labs(
        title = "مقدار ضایعات تولید در طول زمان به تفکیک نوع ضایعه",
        x = "تاریخ",
        y = "مقدار ضایعات",
        color = "نوع ضایعه"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  #روز هفته در برابر تعداد ضایعات پرداخت
  output$par_Z_day_vs_production_boxplot <- renderPlotly({
    df <- filtered_data()
    req("ایام هفته" %in% names(df) && "کل ضایعات" %in% names(df))
    
    p <- ggplot(df, aes(x = `ایام هفته`, y = `کل ضایعات`, fill = `ایام هفته`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(title = " باکس پلات ایام هفته vs کل ضایعات پرداخت  ", x = "ایام هفته", y = "کل ضایعات") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"))
    
    ggplotly(p)
  })
  
  # تعداد ضایعات در برابر بدنه 
  output$par_Z_vs_body <- renderPlotly({
    df <- filtered_data()
    req("بدنه" %in% names(df) && "کل ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`بدنه`) %>%
      summarise(TotalDefects = sum(`کل ضایعات`, na.rm = TRUE)) %>%
      arrange(desc(TotalDefects))  # مرتب‌سازی به ترتیب نزولی
    
    df_summary$`بدنه` <- factor(df_summary$`بدنه`, levels = df_summary$`بدنه`)
    
    p <- ggplot(df_summary, aes(x = `بدنه`, y = TotalDefects, fill = `بدنه`)) +
      geom_bar(stat = "identity") +
      labs(title = "تعداد ضایعات در برابر بدنه", x = "بدنه", y = "کل ضایعات") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  ############مقایسه کلی ریخته گری
  ##########تب کلی مقایسه
  output$R_comparison_tolid <- renderPlotly({
    data_all <- cleaned_data()
    req("barname-rikhtegari" %in% names(data_all), "rikhtegari" %in% names(data_all),
        "Pardakht" %in% names(data_all), "koure-biscuit" %in% names(data_all), "laab" %in% names(data_all),
        "sangzani" %in% names(data_all), "anbarmianiRESID" %in% names(data_all), "havale" %in% names(data_all))
    
    df_actual_R <- data_all[["rikhtegari"]]
    df_plan_R <- data_all[["barname-rikhtegari"]]
    df_pardakht_R <- data_all[["Pardakht"]]
    df_bargirikore_R <- data_all[["koure-biscuit"]]
    df_laab_R <- data_all[["laab"]]
    df_sangzani_R <- data_all[["sangzani"]]
    df_anbar_R <- data_all[["anbarmianiRESID"]]
    df_havaleanbar <- data_all[["havale"]]
    
    df_actual_R$تاریخ <- as.Date(df_actual_R$تاریخ)
    df_plan_R$تاریخ <- as.Date(df_plan_R$تاریخ)
    df_pardakht_R$تاریخ <- as.Date(df_pardakht_R$تاریخ)
    df_bargirikore_R$تاریخ <- as.Date(df_bargirikore_R$تاریخ)
    df_laab_R$تاریخ <- as.Date(df_laab_R$تاریخ)
    df_sangzani_R$تاریخ <- as.Date(df_sangzani_R$تاریخ)
    df_anbar_R$تاریخ <- as.Date(df_anbar_R$تاریخ)
    df_havaleanbar$تاریخ <- as.Date(df_havaleanbar$تاریخ)
    
    # تاریخ شروع و پایان فیلتر
    date_text_actual_R <- ""  # برای df_actual
    date_text_pardakht_R <- ""  # برای df_pardakht
    date_text_bargiri_R <- ""  # برای df_bargirikore
    date_text_laab_R <- "" 
    data_text_sangzani_R <- ""
    data_text_anbar_R <- ""
    data_text_havaleanbar<- ""
    
    if (!is.null(input$date_filter)) {
      start_date <- as.Date(input$date_filter[1])
      end_date <- as.Date(input$date_filter[2])
      
      # تاریخ مورد استفاده برای فیلتر کردن داده‌ها
      date_text_actual_R <- paste0(" (از ", format(start_date, "%Y-%m-%d"), " تا ", format(end_date, "%Y-%m-%d"), ")")
      date_text_pardakht_R <- paste0(" (از ", format(start_date + 1, "%Y-%m-%d"), " تا ", format(end_date + 1, "%Y-%m-%d"), ")")
      date_text_bargiri_R <- paste0(" (از ", format(start_date + 2, "%Y-%m-%d"), " تا ", format(end_date + 2, "%Y-%m-%d"), ")")
      date_text_laab_R <- paste0(" (از ", format(start_date + 3, "%Y-%m-%d"), " تا ", format(end_date + 3, "%Y-%m-%d"), ")")
      data_text_sangzani_R <- paste0(" (از ", format(start_date + 4, "%Y-%m-%d"), " تا ", format(end_date + 4, "%Y-%m-%d"), ")")
      data_text_anbar_R <- paste0(" (از ", format(start_date + 4, "%Y-%m-%d"), " تا ", format(end_date + 4, "%Y-%m-%d"), ")")
      data_text_havaleanbar <- paste0(" (از ", format(start_date + 4, "%Y-%m-%d"), " تا ", format(end_date + 4, "%Y-%m-%d"), ")")
      
      # فیلتر کردن داده‌ها
      df_actual_R <- df_actual_R %>% filter(تاریخ >= start_date & تاریخ <= end_date)
      df_plan_R <- df_plan_R %>% filter(تاریخ >= start_date & تاریخ <= end_date)
      
      df_pardakht_R <- df_pardakht_R %>%
        filter(
          تاریخ >= (start_date + 1) & تاریخ <= (end_date + 1),
          `نوع تولید` == "ریخته گری"
        )
      
      df_bargirikore_R <- df_bargirikore_R %>%
        filter(
          تاریخ >= (start_date + 2) & تاریخ <= (end_date + 2),
          `نوع تولید` == "ریخته گری"
        )
      df_laab_R <- df_laab_R %>%
        filter(
          تاریخ >= (start_date + 3) & تاریخ <= (end_date + 3),
          `نوع تولید` == "ریخته گری"
        )
      
      df_sangzani_R <- df_sangzani_R %>%
        filter(
          تاریخ >= (start_date + 4) & تاریخ <= (end_date + 4),
          `نوع تولید` == "ریخته گری"
        )
      
      df_anbar_R <- df_anbar_R %>%
        filter(
          تاریخ >= (start_date + 4) & تاریخ <= (end_date + 4),
          `نوع تولید` == "ریخته گری",
          `نوع رسید` == "رسید از سنگزن"
        )
      df_havaleanbar <- df_havaleanbar %>%
        filter(
          تاریخ >= (start_date + 4) & تاریخ <= (end_date + 4),
          `نوع تولید` == "ریخته گری"
          
        )
    }
    
    # محاسبه مقادیر برای نمودارها
    total_planned <- sum(df_plan_R$`برنامه تولید`, na.rm = TRUE)
    total_produced <- sum(df_actual_R$`تولید`,df_actual_R$`ضایعات`, na.rm = TRUE)
    total_produced_with_daste <- sum(df_actual_R$`تولید`[!is.na(df_actual_R$دسته) & df_actual_R$دسته != ""], na.rm = TRUE)
    total_defect <- sum(df_actual_R$`ضایعات`, na.rm = TRUE)
    total_item_produced <-total_produced- sum(total_produced_with_daste,total_defect)
    
    df_summary <- tibble::tibble(
      daste = c("تولید برنامه‌ریزی‌شده","تولید کل","آیتم سالم", "دسته سالم", "ضایعات"),
      value = c(total_planned, total_produced,total_item_produced,total_produced_with_daste, total_defect)
    )
    df_summary$daste <- factor(df_summary$daste, levels = df_summary$daste)
    
    p1 <- ggplot(df_summary, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    print(nrow(df_plan_R))  # بررسی تعداد ردیف‌های باقی‌مانده بعد از فیلتر
    print(total_planned)
    total_pardakht <- sum(df_pardakht_R$`تعداد آیتم پرداخت شده`, df_pardakht_R$`کل ضایعات`, na.rm = TRUE)
    total_pardakht_salem <- sum(df_pardakht_R$`تعداد آیتم پرداخت شده`, na.rm = TRUE)
    total_pardakht_defect <- sum(df_pardakht_R$`کل ضایعات`, na.rm = TRUE)
    ekhtlaf_pardakht <- total_item_produced - total_pardakht
    
    df_summary2 <- tibble::tibble(
      daste = c("پرداخت نیومده", "کل پرداخت", " سالم پرداخت", "ضایعات پرداخت"),
      value = c(ekhtlaf_pardakht, total_pardakht, total_pardakht_salem, total_pardakht_defect)
    )
    df_summary2$daste <- factor(df_summary2$daste, levels = df_summary2$daste)
    
    p2 <- ggplot(df_summary2, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    total_bargiri <- sum(df_bargirikore_R$`تعداد بارگیری`, df_bargirikore_R$`تعداد ضایعات`, na.rm = TRUE)
    total_bargiri_salem <- sum(df_bargirikore_R$`تعداد بارگیری`, na.rm = TRUE)
    total_bargiri_defect <- sum(df_bargirikore_R$`تعداد ضایعات`, na.rm = TRUE)
    ekhtlaf_bargiri <- total_pardakht_salem -total_bargiri
    
    df_summary3 <- tibble::tibble(
      daste = c("بارگیری نیومده", "کل گزارش بارگیری", " سالم بارگیری", "ضایعات بارگیری"),
      value = c(ekhtlaf_bargiri, total_bargiri, total_bargiri_salem, total_bargiri_defect)
    )
    df_summary3$daste <- factor(df_summary3$daste, levels = df_summary3$daste)
    
    p3 <- ggplot(df_summary3, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    total_laab <- sum(df_laab_R$`تعداد آیتم لعاب خورده`, df_laab_R$`مجموع ضایعات`, na.rm = TRUE)
    total_laab_salem <- sum(df_laab_R$`تعداد آیتم لعاب خورده`, na.rm = TRUE)
    total_laab_defect <- sum(df_laab_R$`مجموع ضایعات`, na.rm = TRUE)
    ekhtlaf_laab <- total_bargiri_salem - total_laab
    
    df_summary4 <- tibble::tibble(
      daste = c("لعاب نیومده", "کل گزارش لعاب", " سالم لعاب", "ضایعات لعاب"),
      value = c(ekhtlaf_laab, total_laab, total_laab_salem, total_laab_defect)
    )
    df_summary4$daste <- factor(df_summary4$daste, levels = df_summary4$daste)
    
    p4 <- ggplot(df_summary4, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    total_sangzani <- sum(df_sangzani_R$`تعداد کل`, na.rm = TRUE)
    total_sangzani_defect <- sum(df_sangzani_R$`Z`, na.rm = TRUE)
    total_sangzani_A <- sum(df_sangzani_R$`A`, na.rm = TRUE)
    total_sangzani_B <- sum(df_sangzani_R$`B`, na.rm = TRUE)
    total_sangzani_C <- sum(df_sangzani_R$`C`, na.rm = TRUE)
    total_sangzani_D <- sum(df_sangzani_R$`D`, na.rm = TRUE)
    ekhtlaf_sangzani <- total_laab_salem - total_sangzani
    
    df_summary5 <- tibble::tibble(
      daste = c("سنگزنی نیومده", "کل گزارش سنگ زنی", " درجه ای", " درجه بی" , " درجه سی", " درجه دی","ضایعات سنگزنی"),
      value = c(ekhtlaf_sangzani, total_sangzani, total_sangzani_A, total_sangzani_B, total_sangzani_C, total_sangzani_D, total_sangzani_defect)
    )
    df_summary5$daste <- factor(df_summary5$daste, levels = df_summary5$daste)
    p5 <- ggplot(df_summary5, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) + 
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    total_anbar_A <- sum(df_anbar_R$`درجه A`, na.rm = TRUE)
    total_anbar_B <- sum(df_anbar_R$`درجه B`, na.rm = TRUE)
    total_anbar_C <- sum(df_anbar_R$`درجه C`, na.rm = TRUE)
    total_anbar_D <- sum(df_anbar_R$`درجهd`, na.rm = TRUE)
    total_anbar_defect <- sum(df_anbar_R$`ضایعات`, na.rm = TRUE)
    total_anbar <- sum(total_anbar_A,total_anbar_B,total_anbar_C,total_anbar_D,total_anbar_defect, na.rm = TRUE)
    ekhtlaf_anbar <- total_sangzani - total_anbar
    
    df_summary6 <- tibble::tibble(
      daste = c("انبارنیومده", "کل گزارش انبار", " درجه ای", " درجه بی" , " درجه سی", " درجه دی","ضایعات انبار"),
      value = c(ekhtlaf_anbar, total_anbar, total_anbar_A, total_anbar_B, total_anbar_C, total_anbar_D, total_anbar_defect)
    )
    df_summary6$daste <- factor(df_summary6$daste, levels = df_summary6$daste)
    
    p6 <- ggplot(df_summary6, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    total_havale <- sum(df_havaleanbar$`تعداد`, na.rm = TRUE)
    total_havale_AB <- df_havaleanbar %>%
      filter(`درجه` == "درجه AوB") %>%
      summarise(total = sum(`تعداد`, na.rm = TRUE)) %>%
      pull(total)
    totall_havale_C <- df_havaleanbar %>% 
      filter(`درجه` == "درجه C") %>%
      summarise(total = sum(`تعداد`, na.rm = TRUE)) %>%
      pull(total)
    total_havale_D <- df_havaleanbar %>%
      filter(`درجه` == "درجه D" ) %>%
      summarise(total = sum (`تعداد`, na.rm = TRUE)) %>%
      pull(total)
    df_summary7 <- tibble::tibble(
      daste = c( "کل گزارش حواله از انبار", "حواله ای و بی", "حواله سی", "حواله دی"),
      value = c(total_havale, total_havale_AB, totall_havale_C, total_havale_D)
    )
    df_summary7$daste <- factor(df_summary7$daste, levels = df_summary7$daste)
    
    p7 <- ggplot(df_summary7, aes(x = daste, y = value, fill = daste)) +
      geom_col(show.legend = FALSE) +
      geom_text(aes(label = scales::comma(value)), vjust = -0.5, size = 4) +
      labs(
        x = NULL,
        y = "تعداد"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1))
    
    # اضافه کردن عنوان با استفاده از annotations در هر subplot
    subplot(
      ggplotly(p1) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی تولید برنامه واحد ریخته گری", date_text_actual_R),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p2) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی واحد پرداخت (ریخته گری)", date_text_pardakht_R),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p3) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی بارگیری کوره (ریخته گری)", date_text_bargiri_R),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p4) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی لعاب (ریخته گری)", date_text_laab_R),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p5) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی سنگزنی (ریخته گری)", data_text_sangzani_R),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p6) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کل رسیدی انبارمیانی (ریخته گری)", data_text_anbar_R),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      ggplotly(p7) %>% 
        layout(
          showlegend = FALSE,
          annotations = list(
            list(
              text = paste0("مقایسه کلی حواله انبارمیانی (ریخته گری)", data_text_havaleanbar),
              x = 0.5,
              y = 1.1,
              xref = "paper",
              yref = "paper",
              showarrow = FALSE,
              font = list(size = 16)
            )
          )
        ),
      nrows =7,  # Set this to 4 since you have 4 plots
      heights = c(0.15,0.15, 0.15, 0.15,0.15,0.15, 0.10),   # Define a height for each row (total should be 1)
      margin = 0.05,
      shareX = FALSE
    ) %>%
      layout(height = 2000) 
    
    
  })
  
  
  ###############نمودارهای ایستگاه بارگیری کوره
  # نمودارهای بارگیری
  
  #روند بارگیری روزانه 
  output$bar_combined_plot <- renderPlotly({
    df <- filtered_data()
    req("تاریخ" %in% names(df) && "تعداد بارگیری" %in% names(df) && "تعداد ضایعات" %in% names(df))
    
    # محاسبه مجموع تولید با ضایعات برای هر تاریخ
    df_summary_prod <- df %>%
      group_by(تاریخ) %>%
      summarise(بارگیری_روزانه = sum(`تعداد بارگیری`, na.rm = TRUE))
    
    # محاسبه مجموع ضایعات برای هر تاریخ
    df_summary_def <- df %>%
      group_by(تاریخ) %>%
      summarise(ضایعات_بارگیری = sum(`تعداد ضایعات`, na.rm = TRUE))
    # برچسب‌ها
    annotations_prod <- lapply(1:nrow(df_summary_prod), function(i) {
      list(
        x = df_summary_prod$تاریخ[i],
        y = df_summary_prod$بارگیری_روزانه[i],
        text = scales::comma(df_summary_prod$بارگیری_روزانه[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkblue", size = 10),
        textangle = 25,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    annotations_def <- lapply(1:nrow(df_summary_def), function(i) {
      list(
        x = df_summary_def$تاریخ[i],
        y = df_summary_def$ضایعات_بارگیری[i],
        text = scales::comma(df_summary_def$ضایعات_بارگیری[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 10),
        textangle = 30,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # رسم نمودار
    plot_ly() %>%
      add_lines(data = df_summary_prod, x = ~تاریخ, y = ~بارگیری_روزانه, name = "پرداخت ",
                line = list(color = "darkblue"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_prod, x = ~تاریخ, y = ~بارگیری_روزانه,
                  marker = list(color = "darkblue", size = 6), name = "پرداخت ",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_def, x = ~تاریخ, y = ~ضایعات_بارگیری,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "تعداد آیتم بارگیری شده روزانه و ضایعات در برابر تاریخ",
        xaxis = list(title = "تاریخ", tickangle = 30, type = "category"),  # <-- مهم
        yaxis = list(title = "تعداد بارگیری / ضایعات"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$bar_analysis <- renderUI({
    df <- filtered_data()
    
    req("تاریخ" %in% names(df),
        "تعداد بارگیری" %in% names(df),
        "تعداد ضایعات" %in% names(df))
    
    df$تاریخ <- as.Date(df$تاریخ)
    
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(
        مجموع_بارگیری = sum(`تعداد بارگیری`, na.rm = TRUE),
        مجموع_ضایعات = sum(`تعداد ضایعات`, na.rm = TRUE),
        .groups = "drop"
      )
    
    start_date <- min(df_summary$تاریخ, na.rm = TRUE)
    end_date <- max(df_summary$تاریخ, na.rm = TRUE)
    
    max_prod <- max(df_summary$مجموع_بارگیری, na.rm = TRUE)
    min_prod <- min(df_summary$مجموع_بارگیری, na.rm = TRUE)
    max_prod_date <- df_summary %>% filter(مجموع_بارگیری == max_prod) %>% slice(1) %>% pull(تاریخ)
    min_prod_date <- df_summary %>% filter(مجموع_بارگیری == min_prod) %>% slice(1) %>% pull(تاریخ)
    
    max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
    min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
    max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
    min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
    
    avg_prod <- round(mean(df_summary$مجموع_بارگیری, na.rm = TRUE))
    avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
    
    total_prod <- sum(df_summary$مجموع_بارگیری, na.rm = TRUE)
    total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
    waste_ratio <- ifelse(total_prod > 0, round((total_waste / (total_prod+total_waste)) * 100, 1), NA)
    
    HTML(paste0(
      '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
      '<b>📊 تحلیل بازه بارگیری از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
      '<table style="width:100%; border-collapse: collapse;">',
      '<tr><td>🔼 بیشترین بارگیری:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
      '<td>🔽 کمترین بارگیری:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
      '<tr><td>🔺 بیشترین ضایعات بارگیری:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
      '<td>🔻 کمترین ضایعات بارگیری:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
      '<tr><td>✅ میانگین بارگیری روزانه:</td><td>', avg_prod, ' آیتم</td>',
      '<td>❗️ میانگین ضایعات بارگیری روزانه:</td><td>', avg_waste, '</td></tr>',
      '<tr><td colspan="2"><b>📌 نسبت ضایعات بارگیری به کل:</b></td><td colspan="2">', waste_ratio, '%</td></tr>',
      '</table>',
      '</div>'
    ))
  })
  output$bar_rikhte_plot <- renderPlotly({
    df <- filtered_data()
    req(all(c("تاریخ", "تعداد بارگیری", "تعداد ضایعات", "نوع تولید") %in% names(df)))
    
    df_rikhte <- df %>% filter(`نوع تولید` == "ریخته گری")
    
    df_summary_prod <- df_rikhte %>%
      group_by(تاریخ) %>%
      summarise(بارگیری_روزانه = sum(`تعداد بارگیری`, na.rm = TRUE), .groups = "drop")
    
    df_summary_def <- df_rikhte %>%
      group_by(تاریخ) %>%
      summarise(ضایعات_بارگیری = sum(`تعداد ضایعات`, na.rm = TRUE), .groups = "drop")
    
    # برچسب‌ها
    annotations_prod <- lapply(1:nrow(df_summary_prod), function(i) {
      list(
        x = df_summary_prod$تاریخ[i],
        y = df_summary_prod$بارگیری_روزانه[i],
        text = scales::comma(df_summary_prod$بارگیری_روزانه[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkblue", size = 10),
        textangle = 25,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    annotations_def <- lapply(1:nrow(df_summary_def), function(i) {
      list(
        x = df_summary_def$تاریخ[i],
        y = df_summary_def$ضایعات_بارگیری[i],
        text = scales::comma(df_summary_def$ضایعات_بارگیری[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 10),
        textangle = 30,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # رسم نمودار
    plot_ly() %>%
      add_lines(data = df_summary_prod, x = ~تاریخ, y = ~بارگیری_روزانه, name = "پرداخت ",
                line = list(color = "darkblue"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_prod, x = ~تاریخ, y = ~بارگیری_روزانه,
                  marker = list(color = "darkblue", size = 6), name = "پرداخت ",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_def, x = ~تاریخ, y = ~ضایعات_بارگیری,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "تعداد آیتم بارگیری شده روزانه و ضایعات در برابر تاریخ-ریخته گری",
        xaxis = list(title = "تاریخ", tickangle = 30, type = "category"),  # <-- مهم
        yaxis = list(title = "تعداد بارگیری / ضایعات"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$bar_dough_plot <- renderPlotly({
    df <- filtered_data()
    req(all(c("تاریخ", "تعداد بارگیری", "تعداد ضایعات", "نوع تولید") %in% names(df)))
    
    df_rikhte <- df %>% filter(`نوع تولید` == "دوغابی")
    
    df_summary_prod <- df_rikhte %>%
      group_by(تاریخ) %>%
      summarise(بارگیری_روزانه = sum(`تعداد بارگیری`, na.rm = TRUE), .groups = "drop")
    
    df_summary_def <- df_rikhte %>%
      group_by(تاریخ) %>%
      summarise(ضایعات_بارگیری = sum(`تعداد ضایعات`, na.rm = TRUE), .groups = "drop")
    
    # برچسب‌ها
    annotations_prod <- lapply(1:nrow(df_summary_prod), function(i) {
      list(
        x = df_summary_prod$تاریخ[i],
        y = df_summary_prod$بارگیری_روزانه[i],
        text = scales::comma(df_summary_prod$بارگیری_روزانه[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkblue", size = 10),
        textangle = 25,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    annotations_def <- lapply(1:nrow(df_summary_def), function(i) {
      list(
        x = df_summary_def$تاریخ[i],
        y = df_summary_def$ضایعات_بارگیری[i],
        text = scales::comma(df_summary_def$ضایعات_بارگیری[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 10),
        textangle = 30,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # رسم نمودار
    plot_ly() %>%
      add_lines(data = df_summary_prod, x = ~تاریخ, y = ~بارگیری_روزانه, name = "پرداخت ",
                line = list(color = "darkblue"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_prod, x = ~تاریخ, y = ~بارگیری_روزانه,
                  marker = list(color = "darkblue", size = 6), name = "پرداخت ",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_def, x = ~تاریخ, y = ~ضایعات_بارگیری,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "تعداد آیتم بارگیری شده روزانه و ضایعات در برابر تاریخ- دوغابی",
        xaxis = list(title = "تاریخ", tickangle = 30, type = "category"),  # <-- مهم
        yaxis = list(title = "تعداد بارگیری / ضایعات"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$bar_iso_plot <- renderPlotly({
    df <- filtered_data()
    req(all(c("تاریخ", "تعداد بارگیری", "تعداد ضایعات", "نوع تولید") %in% names(df)))
    
    df_rikhte <- df %>% filter(`نوع تولید` == "ایزواستاتیک")
    
    df_summary_prod <- df_rikhte %>%
      group_by(تاریخ) %>%
      summarise(بارگیری_روزانه = sum(`تعداد بارگیری`, na.rm = TRUE), .groups = "drop")
    
    df_summary_def <- df_rikhte %>%
      group_by(تاریخ) %>%
      summarise(ضایعات_بارگیری = sum(`تعداد ضایعات`, na.rm = TRUE), .groups = "drop")
    
    
    # برچسب‌ها
    annotations_prod <- lapply(1:nrow(df_summary_prod), function(i) {
      list(
        x = df_summary_prod$تاریخ[i],
        y = df_summary_prod$بارگیری_روزانه[i],
        text = scales::comma(df_summary_prod$بارگیری_روزانه[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkblue", size = 10),
        textangle = 25,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    annotations_def <- lapply(1:nrow(df_summary_def), function(i) {
      list(
        x = df_summary_def$تاریخ[i],
        y = df_summary_def$ضایعات_بارگیری[i],
        text = scales::comma(df_summary_def$ضایعات_بارگیری[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 10),
        textangle = 30,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # رسم نمودار
    plot_ly() %>%
      add_lines(data = df_summary_prod, x = ~تاریخ, y = ~بارگیری_روزانه, name = "پرداخت ",
                line = list(color = "darkblue"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_prod, x = ~تاریخ, y = ~بارگیری_روزانه,
                  marker = list(color = "darkblue", size = 6), name = "پرداخت ",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_def, x = ~تاریخ, y = ~ضایعات_بارگیری,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "تعداد آیتم بارگیری شده روزانه و ضایعات در برابر تاریخ- ایزواستاتیک",
        xaxis = list(title = "تاریخ", tickangle = 30, type = "category"),  # <-- مهم
        yaxis = list(title = "تعداد بارگیری / ضایعات"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  #تعداد بارگیری در برابر ایتم چینی 
  output$par_vs_chinese_item <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) && "تعداد بارگیری" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(TotalDefects = sum(`تعداد بارگیری`, na.rm = TRUE)) %>%
      arrange(desc(TotalDefects))  # مرتب‌سازی به ترتیب نزولی
    
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    p <- ggplot(df_summary, aes(x = `نام آیتم چینی`, y = TotalDefects, fill = `نام آیتم چینی`)) +
      geom_bar(stat = "identity") +
      labs(title = "تعداد بارگیری در برابر آیتم چینی", x = "آیتم چینی", y = "تعداد آیتم بارگیری شده") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  #بارگیری به تفکیک ایتم چینی 
  output$bar_item_vs_boxplot <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) && "تعداد بارگیری" %in% names(df))
    
    p <- ggplot(df, aes(x = `نام آیتم چینی`, y = `تعداد بارگیری`, fill = `نام آیتم چینی`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(
        title = "باکس پلات میزان بارگیری کوره به تفکیک آیتم",
        x = "نام آیتم چینی",
        y = "تعداد بارگیری"
      ) +
      theme_minimal() +
      theme(
        text = element_text(family = "B Nazanin"),
        axis.text.x = element_text(angle = 45, hjust = 1)  # 👈 زاویه و چیدمان محور X
      )
    
    ggplotly(p)
  })
  
  
  #ایام هفته در برابر تعداد بارگیری  
  output$bar_day_vs_production_boxplot <- renderPlotly({
    df <- filtered_data()
    req("ایام هفته" %in% names(df) && "تعداد بارگیری" %in% names(df))
    
    p <- ggplot(df, aes(x = `ایام هفته`, y = `تعداد بارگیری`, fill = `ایام هفته`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(title = " باکس پلات ایام هفته vs تعداد بارگیری شده ", x = "ایام هفته", y = "تعداد بارگیری") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"))
    
    ggplotly(p)
  })
  
  #بارگیری به تفکیک نوع تولید**
  output$bar_type_production <- renderPlotly({
    df <- filtered_data()
    req("نوع تولید" %in% names(df) && "تعداد بارگیری" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نوع تولید`) %>%
      summarise(TotalProduction = sum(`تعداد بارگیری`, na.rm = TRUE))
    
    p <- ggplot(df_summary, aes(x = `نوع تولید`, y = TotalProduction, fill = `نوع تولید`)) +
      geom_col() +
      labs(title = "تعداد آیتم بارگیری شده به تفکیک نوع تولید", x = "نوع تولید", y = "تعداد بارگیری") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"),
            axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none")
    
    ggplotly(p)
  })
  #پرداخت شده به تفکیک نوع بدنه
  output$bar_badane_production <- renderPlotly({
    df <- filtered_data()
    req("بدنه" %in% names(df) && "تعداد بارگیری" %in% names(df))
    
    df_summary <- df %>%
      group_by(`بدنه`) %>%
      summarise(TotalProduction = sum(`تعداد بارگیری`, na.rm = TRUE))
    
    p <- ggplot(df_summary, aes(x = `بدنه`, y = TotalProduction, fill = `بدنه`)) +
      geom_col() +
      labs(title = "تعداد آیتم بارگیری شده به تفکیک نوع بدنه", x = "بدنه", y = "تعداد بارگیری") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"),
            axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none")
    
    ggplotly(p)
  })
  
  ###################
  ##ضایعات بارگیری کوره
  
  #روند ضایعات بارگیری روزانه 
  output$bargiri_Z_combined_plot <- renderPlotly({
    df <- filtered_data()
    req("تاریخ" %in% names(df) && "تعداد ضایعات" %in% names(df))
    
    # محاسبه مجموع ضایعات برای هر تاریخ
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(ضایعات_بارگیری = sum(`تعداد ضایعات`, na.rm = TRUE), .groups = "drop")
    
    # رسم نمودار
    p <- ggplot(df_summary, aes(x = تاریخ, y = ضایعات_بارگیری)) +
      geom_line(color = "darkgreen", size = 1) +  # خط برای ضایعات بارگیری
      geom_point(color = "darkgreen") +  # نقاط برای ضایعات
      geom_text(aes(label = ضایعات_بارگیری), color = "darkgreen", vjust = -0.7, size = 3) +  # اضافه کردن برچسب به نقاط
      labs(title = "تعداد ضایعات در برابر تاریخ", x = "تاریخ", y = "ضایعات") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    # تبدیل به نمودار اینترکتیو
    ggplotly(p)
  })
  
  output$bar_Z_type_plot <- renderPlotly({
    df <- filtered_data()
    
    # بررسی وجود ستون‌ها
    req(
      "تاریخ" %in% names(df),
      "تعداد ضایعات" %in% names(df),
      "نوع تولید" %in% names(df)  # اطمینان از وجود ستون نوع تولید
    )
    
    # گروه‌بندی بر اساس تاریخ و نوع تولید
    df_summary <- df %>%
      group_by(تاریخ, `نوع تولید`) %>%
      summarise(مقدار_ضایعات = sum(`تعداد ضایعات`, na.rm = TRUE), .groups = "drop")
    
    # رسم نمودار
    p <- ggplot(df_summary, aes(x = تاریخ, y = مقدار_ضایعات, color = `نوع تولید`, group = `نوع تولید`)) +
      geom_line(size = 1) +
      geom_point(size = 2) +
      labs(
        title = "(مقدار ضایعات در طول زمان (به تفکیک نوع تولید",
        x = "تاریخ",
        y = "مقدار ضایعات",
        color = "نوع تولید"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  
  #تعدادضایعات بارگیری در برابر ایتم چینی 
  output$bar_Z_vs_chinese_item <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) && "تعداد ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(TotalDefects = sum(`تعداد ضایعات`, na.rm = TRUE)) %>%
      arrange(desc(TotalDefects))  # مرتب‌سازی به ترتیب نزولی
    
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    p <- ggplot(df_summary, aes(x = `نام آیتم چینی`, y = TotalDefects, fill = `نام آیتم چینی`)) +
      geom_bar(stat = "identity") +
      labs(title = "تعداد ضایعات بارگیری در برابر آیتم چینی", x = "آیتم چینی", y = "تعداد ضایعات آیتم بارگیری شده") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  #ایام هفته در برابر تعداد بارگیری  
  output$bar_Z_day_vs_production_boxplot <- renderPlotly({
    df <- filtered_data()
    req("ایام هفته" %in% names(df) && "تعداد ضایعات" %in% names(df))
    
    p <- ggplot(df, aes(x = `ایام هفته`, y = `تعداد ضایعات`, fill = `ایام هفته`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(title = " باکس پلات ایام هفته vs تعداد ضایعات بارگیری شده ", x = "ایام هفته", y = "تعداد ضایعات") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"))
    
    ggplotly(p)
  })
  
  #بارگیری به تفکیک نوع تولید**
  output$bar_Z_type_production <- renderPlotly({
    df <- filtered_data()
    req("نوع تولید" %in% names(df) && "تعداد ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نوع تولید`) %>%
      summarise(TotalProduction = sum(`تعداد ضایعات`, na.rm = TRUE))
    
    p <- ggplot(df_summary, aes(x = `نوع تولید`, y = TotalProduction, fill = `نوع تولید`)) +
      geom_col() +
      labs(title = "تعداد آیتم ضایع شده بارگیری  به تفکیک نوع تولید", x = "نوع تولید", y = "تعداد ضایعات") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"),
            axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none")
    
    ggplotly(p)
  })
  #ضایع شده به تفکیک نوع بدنه
  output$bar_Z_badane_production <- renderPlotly({
    df <- filtered_data()
    req("بدنه" %in% names(df) && "تعداد ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`بدنه`) %>%
      summarise(TotalProduction = sum(`تعداد ضایعات`, na.rm = TRUE))
    
    p <- ggplot(df_summary, aes(x = `بدنه`, y = TotalProduction, fill = `بدنه`)) +
      geom_col() +
      labs(title = "تعداد آیتم ضایع شده بارگیری به تفکیک نوع بدنه", x = "بدنه", y = "تعداد ضایعات") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"),
            axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none")
    
    ggplotly(p)
  })
  ###############نمودارهای ایستگاه لعاب
  # نمودارهای لعاب
  
  #روند لعاب روزانه 
  output$laab_combined_plot <- renderPlotly({
    df <- filtered_data()
    req("تاریخ" %in% names(df) && "تعداد آیتم لعاب خورده" %in% names(df) && "مجموع ضایعات" %in% names(df))
    
    # محاسبه مجموع تولید با ضایعات برای هر تاریخ
    df_summary_prod <- df %>%
      group_by(تاریخ) %>%
      summarise(لعاب_روزانه = sum(`تعداد آیتم لعاب خورده`, na.rm = TRUE), .groups = "drop")
    
    # محاسبه مجموع ضایعات برای هر تاریخ
    df_summary_def <- df %>%
      group_by(تاریخ) %>%
      summarise(ضایعات_لعاب = sum(`مجموع ضایعات`, na.rm = TRUE), .groups = "drop")
    
    # برچسب‌ها
    annotations_prod <- lapply(1:nrow(df_summary_prod), function(i) {
      list(
        x = df_summary_prod$تاریخ[i],
        y = df_summary_prod$لعاب_روزانه[i],
        text = scales::comma(df_summary_prod$لعاب_روزانه[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkblue", size = 10),
        textangle = 25,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    annotations_def <- lapply(1:nrow(df_summary_def), function(i) {
      list(
        x = df_summary_def$تاریخ[i],
        y = df_summary_def$ضایعات_لعاب[i],
        text = scales::comma(df_summary_def$ضایعات_لعاب[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 10),
        textangle = 30,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # رسم نمودار
    plot_ly() %>%
      add_lines(data = df_summary_prod, x = ~تاریخ, y = ~لعاب_روزانه, name = "پرداخت ",
                line = list(color = "darkblue"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_prod, x = ~تاریخ, y = ~لعاب_روزانه,
                  marker = list(color = "darkblue", size = 6), name = "پرداخت ",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_def, x = ~تاریخ, y = ~ضایعات_لعاب,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "تعداد آیتم لعاب شده روزانه و ضایعات در برابر تاریخ",
        xaxis = list(title = "تاریخ", tickangle = 30, type = "category"),  # <-- مهم
        yaxis = list(title = "تعداد لعاب / ضایعات"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$laab_analysis <- renderUI({
    df <- filtered_data()
    
    req("تاریخ" %in% names(df),
        "تعداد آیتم لعاب خورده" %in% names(df),
        "مجموع ضایعات" %in% names(df))
    
    df$تاریخ <- as.Date(df$تاریخ)
    
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(
        مجموع_لعاب = sum(`تعداد آیتم لعاب خورده`, na.rm = TRUE),
        مجموع_ضایعات = sum(`مجموع ضایعات`, na.rm = TRUE),
        .groups = "drop"
      )
    
    start_date <- min(df_summary$تاریخ, na.rm = TRUE)
    end_date <- max(df_summary$تاریخ, na.rm = TRUE)
    
    max_prod <- max(df_summary$مجموع_لعاب, na.rm = TRUE)
    min_prod <- min(df_summary$مجموع_لعاب, na.rm = TRUE)
    max_prod_date <- df_summary %>% filter(مجموع_لعاب == max_prod) %>% slice(1) %>% pull(تاریخ)
    min_prod_date <- df_summary %>% filter(مجموع_لعاب == min_prod) %>% slice(1) %>% pull(تاریخ)
    
    max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
    min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
    max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
    min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
    
    avg_prod <- round(mean(df_summary$مجموع_لعاب, na.rm = TRUE))
    avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
    
    total_prod <- sum(df_summary$مجموع_لعاب, na.rm = TRUE)
    total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
    waste_ratio <- ifelse(total_prod > 0, round((total_waste / (total_prod+total_waste)) * 100, 1), NA)
    
    HTML(paste0(
      '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
      '<b>📊 تحلیل بازه لعاب از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
      '<table style="width:100%; border-collapse: collapse;">',
      '<tr><td>🔼 بیشترین لعاب:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
      '<td>🔽 کمترین لعاب:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
      '<tr><td>🔺 بیشترین ضایعات لعاب:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
      '<td>🔻 کمترین ضایعات لعاب:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
      '<tr><td>✅ میانگین لعاب روزانه:</td><td>', avg_prod, ' آیتم</td>',
      '<td>❗️ میانگین ضایعات لعاب روزانه:</td><td>', avg_waste, '</td></tr>',
      '<tr><td colspan="2"><b>📌 نسبت ضایعات لعاب به کل:</b></td><td colspan="2">', waste_ratio, '%</td></tr>',
      '</table>',
      '</div>'
    ))
  })
  output$laab_rikhte_plot <- renderPlotly({
    df <- filtered_data()
    req(all(c("تاریخ", "تعداد آیتم لعاب خورده", "مجموع ضایعات", "نوع تولید") %in% names(df)))
    
    df_rikhte <- df %>% filter(`نوع تولید` == "ریخته گری")
    
    df_summary_prod <- df_rikhte %>%
      group_by(تاریخ) %>%
      summarise(لعاب_روزانه = sum(`تعداد آیتم لعاب خورده`, na.rm = TRUE), .groups = "drop")
    
    df_summary_def <- df_rikhte %>%
      group_by(تاریخ) %>%
      summarise(ضایعات_لعاب = sum(`مجموع ضایعات`, na.rm = TRUE), .groups = "drop")
    
    
    # برچسب‌ها
    annotations_prod <- lapply(1:nrow(df_summary_prod), function(i) {
      list(
        x = df_summary_prod$تاریخ[i],
        y = df_summary_prod$لعاب_روزانه[i],
        text = scales::comma(df_summary_prod$لعاب_روزانه[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkgreen", size = 10),
        textangle = 25,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    annotations_def <- lapply(1:nrow(df_summary_def), function(i) {
      list(
        x = df_summary_def$تاریخ[i],
        y = df_summary_def$ضایعات_لعاب[i],
        text = scales::comma(df_summary_def$ضایعات_لعاب[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 10),
        textangle = 30,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # رسم نمودار
    plot_ly() %>%
      add_lines(data = df_summary_prod, x = ~تاریخ, y = ~لعاب_روزانه, name = "پرداخت ",
                line = list(color = "darkgreen"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_prod, x = ~تاریخ, y = ~لعاب_روزانه,
                  marker = list(color = "darkgreen", size = 6), name = "پرداخت ",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_def, x = ~تاریخ, y = ~ضایعات_لعاب,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "تعداد آیتم لعاب شده روزانه و ضایعات در برابر تاریخ-ریخته گری ",
        xaxis = list(title = "تاریخ", tickangle = 30, type = "category"),  # <-- مهم
        yaxis = list(title = "تعداد لعاب / ضایعات"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$laab_dough_plot <- renderPlotly({
    df <- filtered_data()
    req(all(c("تاریخ", "تعداد آیتم لعاب خورده", "مجموع ضایعات", "نوع تولید") %in% names(df)))
    
    df_rikhte <- df %>% filter(`نوع تولید` == "دوغابی")
    
    df_summary_prod <- df_rikhte %>%
      group_by(تاریخ) %>%
      summarise(لعاب_روزانه = sum(`تعداد آیتم لعاب خورده`, na.rm = TRUE), .groups = "drop")
    
    df_summary_def <- df_rikhte %>%
      group_by(تاریخ) %>%
      summarise(ضایعات_لعاب = sum(`مجموع ضایعات`, na.rm = TRUE), .groups = "drop")
    
    
    # برچسب‌ها
    annotations_prod <- lapply(1:nrow(df_summary_prod), function(i) {
      list(
        x = df_summary_prod$تاریخ[i],
        y = df_summary_prod$لعاب_روزانه[i],
        text = scales::comma(df_summary_prod$لعاب_روزانه[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkgreen", size = 10),
        textangle = 25,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    annotations_def <- lapply(1:nrow(df_summary_def), function(i) {
      list(
        x = df_summary_def$تاریخ[i],
        y = df_summary_def$ضایعات_لعاب[i],
        text = scales::comma(df_summary_def$ضایعات_لعاب[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 10),
        textangle = 30,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # رسم نمودار
    plot_ly() %>%
      add_lines(data = df_summary_prod, x = ~تاریخ, y = ~لعاب_روزانه, name = "پرداخت ",
                line = list(color = "darkgreen"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_prod, x = ~تاریخ, y = ~لعاب_روزانه,
                  marker = list(color = "darkgreen", size = 6), name = "پرداخت ",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_def, x = ~تاریخ, y = ~ضایعات_لعاب,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "تعداد آیتم لعاب شده روزانه و ضایعات در برابر تاریخ-دوغابی",
        xaxis = list(title = "تاریخ", tickangle = 30, type = "category"),  # <-- مهم
        yaxis = list(title = "تعداد لعاب / ضایعات"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$laab_iso_plot <- renderPlotly({
    df <- filtered_data()
    req(all(c("تاریخ", "تعداد آیتم لعاب خورده", "مجموع ضایعات", "نوع تولید") %in% names(df)))
    
    df_rikhte <- df %>% filter(`نوع تولید` == "ایزواستاتیک")
    
    df_summary_prod <- df_rikhte %>%
      group_by(تاریخ) %>%
      summarise(لعاب_روزانه = sum(`تعداد آیتم لعاب خورده`, na.rm = TRUE), .groups = "drop")
    
    df_summary_def <- df_rikhte %>%
      group_by(تاریخ) %>%
      summarise(ضایعات_لعاب = sum(`مجموع ضایعات`, na.rm = TRUE), .groups = "drop")
    
    # برچسب‌ها
    annotations_prod <- lapply(1:nrow(df_summary_prod), function(i) {
      list(
        x = df_summary_prod$تاریخ[i],
        y = df_summary_prod$لعاب_روزانه[i],
        text = scales::comma(df_summary_prod$لعاب_روزانه[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkgreen", size = 10),
        textangle = 25,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    annotations_def <- lapply(1:nrow(df_summary_def), function(i) {
      list(
        x = df_summary_def$تاریخ[i],
        y = df_summary_def$ضایعات_لعاب[i],
        text = scales::comma(df_summary_def$ضایعات_لعاب[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 10),
        textangle = 30,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # رسم نمودار
    plot_ly() %>%
      add_lines(data = df_summary_prod, x = ~تاریخ, y = ~لعاب_روزانه, name = "پرداخت ",
                line = list(color = "darkgreen"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_prod, x = ~تاریخ, y = ~لعاب_روزانه,
                  marker = list(color = "darkgreen", size = 6), name = "پرداخت ",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_def, x = ~تاریخ, y = ~ضایعات_لعاب,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "تعداد آیتم لعاب شده روزانه و ضایعات در برابر تاریخ- ایزو استاتیک",
        xaxis = list(title = "تاریخ", tickangle = 30, type = "category"),  # <-- مهم
        yaxis = list(title = "تعداد لعاب / ضایعات"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  
  #بارگیری به تفکیک ایتم چینی 
  output$laab_vs_chinese_item <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) && "تعداد آیتم لعاب خورده" %in% names(df))
    
    p <- ggplot(df, aes(x = `نام آیتم چینی`, y = `تعداد آیتم لعاب خورده`, fill = `نام آیتم چینی`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(
        title = "باکس پلات میزان لعاب به تفکیک آیتم",
        x = "نام آیتم چینی",
        y = "تعداد لعاب"
      ) +
      theme_minimal() +
      theme(
        text = element_text(family = "B Nazanin"),
        axis.text.x = element_text(angle = 45, hjust = 1)  # 👈 زاویه و چیدمان محور X
      )
    
    ggplotly(p)
  })
  
  
  #ایام هفته در برابر تعداد لعاب  
  output$laab_day_vs_production_boxplot <- renderPlotly({
    df <- filtered_data()
    req("ایام هفته" %in% names(df) && "تعداد آیتم لعاب خورده" %in% names(df))
    
    p <- ggplot(df, aes(x = `ایام هفته`, y = `تعداد آیتم لعاب خورده`, fill = `ایام هفته`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(title = " باکس پلات ایام هفته vs تعداد لعاب شده ", x = "ایام هفته", y = "تعداد آیتم لعاب خورده") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"))
    
    ggplotly(p)
  })
  
  #لعاب به تفکیک نوع تولید**
  output$laab_type_production <- renderPlotly({
    df <- filtered_data()
    req("نوع تولید" %in% names(df) && "تعداد آیتم لعاب خورده" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نوع تولید`) %>%
      summarise(TotalProduction = sum(`تعداد آیتم لعاب خورده`, na.rm = TRUE))
    
    p <- ggplot(df_summary, aes(x = `نوع تولید`, y = TotalProduction, fill = `نوع تولید`)) +
      geom_col() +
      labs(title = "تعداد آیتم لعاب شده به تفکیک نوع تولید", x = "نوع تولید", y = "تعداد آیتم لعاب خورده") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"),
            axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none")
    
    ggplotly(p)
  })
  #لعاب شده به تفکیک نوع بدنه
  output$laab_badane_production <- renderPlotly({
    df <- filtered_data()
    req("بدنه" %in% names(df) && "تعداد آیتم لعاب خورده" %in% names(df))
    
    df_summary <- df %>%
      group_by(`بدنه`) %>%
      summarise(TotalProduction = sum(`تعداد آیتم لعاب خورده`, na.rm = TRUE))
    
    p <- ggplot(df_summary, aes(x = `بدنه`, y = TotalProduction, fill = `بدنه`)) +
      geom_col() +
      labs(title = "تعداد آیتم لعاب شده به تفکیک نوع بدنه", x = "بدنه", y = "تعداد آیتم لعاب خورده") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"),
            axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "none")
    
    ggplotly(p)
  })
  
  ###################
  ##ضایعات لعاب 
  
  #روند ضایعات بارگیری روزانه 
  
  output$laab_Z_combined_plot <- renderPlotly({
    df <- filtered_data()
    
    req("تاریخ" %in% names(df),
        "مجموع ضایعات" %in% names(df),
        "ضایعات آیتم لعاب خورده" %in% names(df),
        "ضایعات بیسکوییت" %in% names(df),
        "ضایعات تخلیه کوره بیسکوییت" %in% names(df))
    
    # خلاصه‌سازی داده‌ها بر اساس تاریخ
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(
        ضایعات_کل = sum(`مجموع ضایعات`, na.rm = TRUE),
        ضایعات_لعاب = sum(`ضایعات آیتم لعاب خورده`, na.rm = TRUE),
        ضایعات_بیسکوییت = sum(`ضایعات بیسکوییت`, na.rm = TRUE),
        ضایعات_تخلیه_کوره = sum(`ضایعات تخلیه کوره بیسکوییت`, na.rm = TRUE)
      ) %>%
      ungroup()
    
    # رسم نمودار با سه خط
    p <- ggplot(df_summary, aes(x = تاریخ)) +
      geom_line(aes(y = ضایعات_کل, color = "ضایعات کل"), size = 1) +
      geom_line(aes(y = ضایعات_لعاب, color = "ضایعات لعاب"), size = 1) +
      geom_line(aes(y = ضایعات_بیسکوییت, color = "ضایعات بیسکوییت"), size = 1) +
      geom_line(aes(y = ضایعات_تخلیه_کوره, color = "ضایعات تخلیه کوره"), size = 1) +
      labs(
        title = "روند روزانه ضایعات",
        x = "تاریخ",
        y = " تعداد ضایعات",
        color = "دسته‌بندی"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    # تبدیل به نمودار تعاملی
    ggplotly(p)
  })
  
  #تعدادضایعات بارگیری در برابر ایتم چینی 
  output$laab_Z_vs_chinese_item <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم چینی" %in% names(df) && "مجموع ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(TotalDefects = sum(`مجموع ضایعات`, na.rm = TRUE)) %>%
      arrange(desc(TotalDefects))  # مرتب‌سازی به ترتیب نزولی
    
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    p <- ggplot(df_summary, aes(x = `نام آیتم چینی`, y = TotalDefects, fill = `نام آیتم چینی`)) +
      geom_bar(stat = "identity") +
      labs(title = "تعداد ضایعات لعاب در برابر آیتم چینی", x = "آیتم چینی", y = "تعداد ضایعات آیتم ایستگاه لعاب ") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  #ایام هفته در برابر تعداد ضایعات لعاب  
  output$laab_Z_day_vs_production_boxplot <- renderPlotly({
    df <- filtered_data()
    req("ایام هفته" %in% names(df) && "مجموع ضایعات" %in% names(df))
    
    p <- ggplot(df, aes(x = `ایام هفته`, y = `مجموع ضایعات`, fill = `ایام هفته`)) +
      geom_boxplot() +
      geom_jitter(width = 0.2, alpha = 0.5) +
      labs(title = " باکس پلات ایام هفته vs تعداد ضایعات ایستگاه لعاب  ", x = "ایام هفته", y = "مجموع ضایعات") +
      theme_minimal() +
      theme(text = element_text(family = "B Nazanin"))
    
    ggplotly(p)
  })
  ###########سنگزنی
  #روند ضایعات بارگیری روزانه 
  
  output$sangzani_combined_plot <- renderPlotly({
    df <- filtered_data()
    
    # اطمینان از وجود ستون‌ها
    req("تاریخ" %in% names(df),
        "تعداد کل" %in% names(df),
        "A" %in% names(df),
        "B" %in% names(df),
        "C" %in% names(df),
        "D" %in% names(df),
        "Z" %in% names(df))
    
    # تبدیل ستون تاریخ به نوع Date اگر نیاز باشد
    df$تاریخ <- as.Date(df$تاریخ, format = "%Y-%m-%d")  # یا فرمت دیگر بسته به داده‌ها
    
    # خلاصه‌سازی داده‌ها بر اساس تاریخ
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(
        تعداد_کل = sum(`تعداد کل`, na.rm = TRUE),
        سری_ای = sum(`A`, na.rm = TRUE),
        سری_بی = sum(`B`, na.rm = TRUE),
        سری_سی = sum(`C`, na.rm = TRUE),
        سری_دی = sum(`D`, na.rm = TRUE),
        ضایعات = sum(`Z`, na.rm = TRUE)
      ) %>%
      ungroup()
    
    # رسم نمودار با سه خط
    p <- ggplot(df_summary, aes(x = تاریخ)) +
      geom_line(aes(y = تعداد_کل, color = "تعداد کل"), size = 1) +
      geom_line(aes(y = سری_ای, color = "A"), size = 1) +
      geom_line(aes(y = سری_بی, color = "B"), size = 1) +
      geom_line(aes(y = سری_سی, color = "C"), size = 1) +
      geom_line(aes(y = سری_دی, color = "D"), size = 1) +
      geom_line(aes(y = ضایعات, color = "Z"), size = 1) +
      labs(
        title = "روند روزانه سنگ زنی",
        x = "تاریخ",
        y = "تعداد آیتم",
        color = "دسته‌بندی"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    # تبدیل به نمودار تعاملی
    ggplotly(p)
  })
  output$sangzani_vs_chinese_item <- renderPlotly({
    df <- filtered_data()
    
    # اطمینان از وجود ستون‌ها
    req("نام ايتم" %in% names(df),
        "تعداد کل" %in% names(df),
        "A" %in% names(df),
        "B" %in% names(df),
        "C" %in% names(df),
        "D" %in% names(df),
        "Z" %in% names(df),
        "نوع تولید" %in% names(df))  # اطمینان از وجود ستون نوع تولید
    
    # خلاصه‌سازی داده‌ها برای هر آیتم چینی
    df_summary <- df %>%
      group_by(`نام ايتم`, `نوع تولید`) %>%
      summarise(
        تعداد_کل = sum(`تعداد کل`, na.rm = TRUE),
        سری_ای = sum(`A`, na.rm = TRUE),
        سری_بی = sum(`B`, na.rm = TRUE),
        سری_سی = sum(`C`, na.rm = TRUE),
        سری_دی = sum(`D`, na.rm = TRUE),
        ضایعات = sum(`Z`, na.rm = TRUE)
      ) %>%
      arrange(desc(تعداد_کل))
    
    # تبدیل آیتم چینی به factor با ترتیب نزولی تعداد_کل
    df_summary$`نام ايتم` <- factor(df_summary$`نام ايتم`, levels = df_summary$`نام ايتم`)
    
    # تبدیل به فرمت long فقط برای اجزای ضایعات
    df_long <- df_summary %>%
      pivot_longer(cols = c(سری_بی, سری_سی, سری_دی, ضایعات, سری_ای),
                   names_to = "نوع_سنگزنی",
                   values_to = "مقدار_سنگزنی_شده")
    
    # ایجاد نمودارها برای سه نوع تولید مختلف
    plot_list <- lapply(unique(df_summary$`نوع تولید`), function(type) {
      
      # فیلتر کردن داده‌ها برای نوع تولید خاص
      df_filtered <- df_long %>%
        filter(`نوع تولید` == type)
      
      # رسم نمودار ستونی روی‌هم برای نوع تولید خاص
      p <- ggplot(df_filtered, aes(x = `نام ايتم`, y = مقدار_سنگزنی_شده, fill = نوع_سنگزنی)) +
        geom_bar(stat = "identity", position = "stack") +
        labs(
          title = paste("آیتم سنگ زنی شده به تفکیک درجه - نوع تولید:", type),
          x = "نام آیتم چینی به تفکیک نوع تولید",
          y = "مقدار سنگزنی شده",
          fill = "نوع درجه"
        ) +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
      
      ggplotly(p)
    })
    
    # ترکیب نمودارها به صورت یک آرایه از نمودارها
    subplot(plot_list, nrows = 1, shareX = TRUE, shareY = TRUE)
  })
  
  output$sangzani_vs_type_item <- renderPlotly({
    df <- filtered_data()
    
    req("نام ايتم" %in% names(df),
        "تعداد کل" %in% names(df),
        "A" %in% names(df),
        "B" %in% names(df),
        "C" %in% names(df),
        "D" %in% names(df),
        "Z" %in% names(df))
    
    # خلاصه‌سازی
    df_summary <- df %>%
      group_by(`نوع تولید`) %>%
      summarise(
        تعداد_کل = sum(`تعداد کل`, na.rm = TRUE),
        سری_ای = sum(`A`, na.rm = TRUE),
        سری_بی = sum(`B`, na.rm = TRUE),
        سری_سی = sum(`C`, na.rm = TRUE),
        سری_دی = sum(`D`, na.rm = TRUE),
        ضایعات = sum(`Z`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(desc(تعداد_کل))
    
    df_summary$`نوع تولید` <- factor(df_summary$`نوع تولید`, levels = df_summary$`نوع تولید`)
    
    # تبدیل به long
    df_long <- df_summary %>%
      pivot_longer(cols = c(سری_بی, سری_سی, سری_دی, ضایعات, سری_ای),
                   names_to = "نوع_سنگزنی",
                   values_to = "مقدار_سنگزنی_شده")
    
    # نمودار
    p <- ggplot(df_long, aes(x = `نوع تولید`, y = مقدار_سنگزنی_شده, fill = نوع_سنگزنی)) +
      geom_bar(stat = "identity", position = "stack") +
      geom_text(data = df_summary,
                aes(x = `نوع تولید`, y = تعداد_کل, label = تعداد_کل),
                inherit.aes = FALSE,
                vjust = -0.5,
                size = 4) +
      labs(
        title = "آیتم سنگ‌زنی شده به تفکیک نوع تولید",
        x = "نوع تولید",
        y = "مقدار سنگ‌زنی شده",
        fill = "نوع سنگ‌زنی"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  
  
  output$sangzani_vs_chinese_isostatic <- renderPlotly({
    df <- filtered_data()
    
    req("نام ايتم" %in% names(df),
        "تعداد کل" %in% names(df),
        "A" %in% names(df),
        "B" %in% names(df),
        "C" %in% names(df),
        "D" %in% names(df),
        "Z" %in% names(df),
        "نوع تولید" %in% names(df))
    
    df_summary <- df %>%
      filter(`نوع تولید` == "ایزواستاتیک") %>%
      group_by(`نام ايتم`) %>%
      summarise(
        تعداد_کل = sum(`تعداد کل`, na.rm = TRUE),
        سری_ای = sum(`A`, na.rm = TRUE),
        سری_بی = sum(`B`, na.rm = TRUE),
        سری_سی = sum(`C`, na.rm = TRUE),
        سری_دی = sum(`D`, na.rm = TRUE),
        ضایعات = sum(`Z`, na.rm = TRUE)
      ) %>%
      arrange(desc(تعداد_کل))  # مرتب‌سازی بر اساس تعداد کل به صورت نزولی
    
    df_summary$`نام ايتم` <- factor(df_summary$`نام ايتم`, levels = df_summary$`نام ايتم`)
    
    df_long <- df_summary %>%
      pivot_longer(cols = c(سری_بی, سری_سی, سری_دی, ضایعات, سری_ای),
                   names_to = "نوع_سنگزنی",
                   values_to = "مقدار_سنگزنی_شده")
    
    p <- ggplot(df_long, aes(x = `نام ايتم`, y = مقدار_سنگزنی_شده, fill = نوع_سنگزنی)) +
      geom_bar(stat = "identity", position = "stack") +
      labs(
        title = "آیتم سنگ‌زنی شده به تفکیک آیتم تولیدی - واحد ایزواستاتیک",
        x = "نام آیتم چینی",
        y = "مقدار سنگ‌زنی",
        fill = "نوع درجه"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  output$sangzani_vs_chinese_doghabi <- renderPlotly({
    df <- filtered_data()
    req("نام ايتم" %in% names(df),
        "تعداد کل" %in% names(df),
        "A" %in% names(df),
        "B" %in% names(df),
        "C" %in% names(df),
        "D" %in% names(df),
        "Z" %in% names(df),
        "نوع تولید" %in% names(df))
    
    df_summary <- df %>%
      filter(`نوع تولید` == "دوغابی") %>%
      group_by(`نام ايتم`) %>%
      summarise(
        تعداد_کل = sum(`تعداد کل`, na.rm = TRUE),
        سری_ای = sum(`A`, na.rm = TRUE),
        سری_بی = sum(`B`, na.rm = TRUE),
        سری_سی = sum(`C`, na.rm = TRUE),
        سری_دی = sum(`D`, na.rm = TRUE),
        ضایعات = sum(`Z`, na.rm = TRUE)
      ) %>%
      arrange(desc(تعداد_کل))  # مرتب‌سازی بر اساس تعداد کل به صورت نزولی
    
    df_summary$`نام ايتم` <- factor(df_summary$`نام ايتم`, levels = df_summary$`نام ايتم`)
    
    df_long <- df_summary %>%
      pivot_longer(cols = c(سری_بی, سری_سی, سری_دی, ضایعات, سری_ای),
                   names_to = "نوع_سنگزنی",
                   values_to = "مقدار_سنگزنی_شده")
    
    p <- ggplot(df_long, aes(x = `نام ايتم`, y = مقدار_سنگزنی_شده, fill = نوع_سنگزنی)) +
      geom_bar(stat = "identity", position = "stack") +
      labs(
        title = "آیتم سنگ‌زنی شده به تفکیک آیتم - واحد دوغابی",
        x = "نام آیتم چینی",
        y = "مقدار سنگ‌زنی",
        fill = "نوع درجه"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  output$sangzani_vs_chinese_rikhtegri <- renderPlotly({
    df <- filtered_data()
    
    req("نام ايتم" %in% names(df),
        "تعداد کل" %in% names(df),
        "A" %in% names(df),
        "B" %in% names(df),
        "C" %in% names(df),
        "D" %in% names(df),
        "Z" %in% names(df),
        "نوع تولید" %in% names(df))
    
    df_summary <- df %>%
      filter(`نوع تولید` == "ریخته گری") %>%
      group_by(`نام ايتم`) %>%
      summarise(
        تعداد_کل = sum(`تعداد کل`, na.rm = TRUE),
        سری_ای = sum(`A`, na.rm = TRUE),
        سری_بی = sum(`B`, na.rm = TRUE),
        سری_سی = sum(`C`, na.rm = TRUE),
        سری_دی = sum(`D`, na.rm = TRUE),
        ضایعات = sum(`Z`, na.rm = TRUE)
      ) %>%
      arrange(desc(تعداد_کل))  # مرتب‌سازی بر اساس تعداد کل به صورت نزولی
    
    df_summary$`نام ايتم` <- factor(df_summary$`نام ايتم`, levels = df_summary$`نام ايتم`)
    
    df_long <- df_summary %>%
      pivot_longer(cols = c(سری_بی, سری_سی, سری_دی, ضایعات, سری_ای),
                   names_to = "نوع_سنگزنی",
                   values_to = "مقدار_سنگزنی_شده")
    
    p <- ggplot(df_long, aes(x = `نام ايتم`, y = مقدار_سنگزنی_شده, fill = نوع_سنگزنی)) +
      geom_bar(stat = "identity", position = "stack") +
      labs(
        title = "آیتم سنگ‌زنی شده به تفکیک آیتم - اواحد ریخته گری",
        x = "نام آیتم چینی",
        y = "مقدار سنگ‌زنی",
        fill = "نوع درجه"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  output$iso_gradeA_plot <- renderPlotly({
    df <- filtered_data()
    
    req(all(c("تاریخ", "نام ايتم", "نوع تولید", "A", "B", "C", "D", "Z") %in% names(df)))
    
    # فیلتر فقط روی نوع تولید ایزو استاتیک
    df_iso <- df %>% filter(`نوع تولید` == "ایزواستاتیک")
    
    # تبدیل ستون‌های درجه به long format
    df_long <- df_iso %>%
      pivot_longer(
        cols = c("A", "B", "C", "D", "Z"),
        names_to = "درجه",
        values_to = "تعداد"
      ) %>%
      group_by(تاریخ, `نام ايتم`, درجه) %>%
      summarise(مقدار = sum(تعداد, na.rm = TRUE), .groups = "drop")
    
    # رسم نمودار با facet برای هر درجه
    p <- ggplot(df_long, aes(x = تاریخ, y = مقدار, color = `نام ايتم`, group = `نام ايتم`,
                             text = paste("تاریخ:", تاریخ,
                                          "<br>آیتم:", `نام ايتم`,
                                          "<br>درجه:", درجه,
                                          "<br>تعداد:", مقدار))) +
      geom_line(size = 1) +
      geom_point(size = 2) +
      facet_wrap(~ درجه, scales = "free_y") +
      labs(title = "روند تولید به تفکیک درجه و آیتم - ایزو استاتیک",
           x = "تاریخ", y = "تعداد", color = "نام آیتم") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p, tooltip = "text")
  })
  output$iso_grade_plot_B <- renderPlotly({
    df <- filtered_data()
    req(all(c("تاریخ", "نام ايتم", "نوع تولید", "B") %in% names(df)))
    
    df_iso <- df %>% filter(`نوع تولید` == "ایزواستاتیک")
    
    df_B <- df_iso %>%
      group_by(تاریخ, `نام ايتم`) %>%
      summarise(تعداد = sum(B, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(df_B, aes(x = تاریخ, y = تعداد, color = `نام ايتم`, group = `نام ايتم`,
                          text = paste("تاریخ:", تاریخ, "<br>آیتم:", `نام ايتم`, "<br>تعداد:", تعداد))) +
      geom_line(size = 1) +
      geom_point(size = 1.5) +
      labs(title = "درجه B - ایزواستاتیک", x = "تاریخ", y = "تعداد") +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
  })
  
  output$iso_grade_plot_A <- renderPlotly({
    df <- filtered_data()
    req(all(c("تاریخ", "نام ايتم", "نوع تولید", "A") %in% names(df)))
    
    df_iso <- df %>% filter(`نوع تولید` == "ایزواستاتیک")
    
    df_A <- df_iso %>%
      group_by(تاریخ, `نام ايتم`) %>%
      summarise(تعداد = sum(A, na.rm = TRUE))
    
    p <- ggplot(df_A, aes(x = تاریخ, y = تعداد, color = `نام ايتم`, group = `نام ايتم`,
                          text = paste("تاریخ:", تاریخ, "<br>آیتم:", `نام ايتم`, "<br>تعداد:", تعداد))) +
      geom_line(size = 1) +
      geom_point(size = 1.5) +
      labs(title = "درجه A - ایزواستاتیک", x = "تاریخ", y = "تعداد") +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
  })
  
  output$iso_grade_plot_C <- renderPlotly({
    df <- filtered_data()
    req(all(c("تاریخ", "نام ايتم", "نوع تولید", "C") %in% names(df)))
    
    df_iso <- df %>% filter(`نوع تولید` == "ایزواستاتیک")
    
    df_C <- df_iso %>%
      group_by(تاریخ, `نام ايتم`) %>%
      summarise(تعداد = sum(C, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(df_C, aes(x = تاریخ, y = تعداد, color = `نام ايتم`, group = `نام ايتم`,
                          text = paste("تاریخ:", تاریخ, "<br>آیتم:", `نام ايتم`, "<br>تعداد:", تعداد))) +
      geom_line(size = 1) +
      geom_point(size = 1.5) +
      labs(title = "درجه C - ایزواستاتیک", x = "تاریخ", y = "تعداد") +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
  })
  
  output$iso_grade_plot_D <- renderPlotly({
    df <- filtered_data()
    req(all(c("تاریخ", "نام ايتم", "نوع تولید", "D") %in% names(df)))
    
    df_iso <- df %>% filter(`نوع تولید` == "ایزواستاتیک")
    
    df_D <- df_iso %>%
      group_by(تاریخ, `نام ايتم`) %>%
      summarise(تعداد = sum(D, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(df_D, aes(x = تاریخ, y = تعداد, color = `نام ايتم`, group = `نام ايتم`,
                          text = paste("تاریخ:", تاریخ, "<br>آیتم:", `نام ايتم`, "<br>تعداد:", تعداد))) +
      geom_line(size = 1) +
      geom_point(size = 1.5) +
      labs(title = "درجه D - ایزواستاتیک", x = "تاریخ", y = "تعداد") +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
  })
  
  output$iso_grade_plot_Z <- renderPlotly({
    df <- filtered_data()
    req(all(c("تاریخ", "نام ايتم", "نوع تولید", "Z") %in% names(df)))
    
    df_iso <- df %>% filter(`نوع تولید` == "ایزواستاتیک")
    
    df_Z <- df_iso %>%
      group_by(تاریخ, `نام ايتم`) %>%
      summarise(تعداد = sum(Z, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(df_Z, aes(x = تاریخ, y = تعداد, color = `نام ايتم`, group = `نام ايتم`,
                          text = paste("تاریخ:", تاریخ, "<br>آیتم:", `نام ايتم`, "<br>تعداد:", تعداد))) +
      geom_line(size = 1) +
      geom_point(size = 1.5) +
      labs(title = "درجه Z - ایزواستاتیک", x = "تاریخ", y = "تعداد") +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
  })
  
  output$iso_grade_1_plot <- renderPlotly({
    df <- filtered_data()
    
    req(all(c("تاریخ", "نام ايتم", "نوع تولید", "A", "B", "C", "D", "Z") %in% names(df)))
    
    # فیلتر فقط روی نوع تولید ایزو استاتیک
    df_iso <- df %>% filter(`نوع تولید` == "ایزواستاتیک")
    
    # تبدیل ستون‌های درجه به long format
    df_long <- df_iso %>%
      pivot_longer(
        cols = c("A", "B", "C", "D", "Z"),
        names_to = "درجه",
        values_to = "تعداد"
      ) %>%
      group_by(تاریخ, `نام ايتم`, درجه) %>%
      summarise(مقدار = sum(تعداد, na.rm = TRUE), .groups = "drop")
    
    # Initialize an empty list to store individual plots for each 'درجه'
    plot_list <- list()
    
    # Loop through each unique grade (درجه) and create a separate plot
    for (grade in unique(df_long$درجه)) {
      df_grade <- df_long %>% filter(درجه == grade)
      
      # Create a plot for each grade
      p <- plot_ly(df_grade, x = ~تاریخ, y = ~مقدار, type = 'scatter', mode = 'lines+markers',
                   color = ~`نام ايتم`, text = ~paste("تاریخ:", تاریخ,
                                                      "<br>آیتم:", `نام ايتم`,
                                                      "<br>درجه:", درجه,
                                                      "<br>تعداد:", مقدار),
                   hoverinfo = 'text') %>%
        layout(title = paste("روند تولید - درجه:", grade),
               xaxis = list(title = "تاریخ", tickangle = 45),
               yaxis = list(title = "تعداد"),
               legend = list(title = list(text = 'نام آیتم')),
               showlegend = TRUE)
      
      plot_list[[grade]] <- p  # Add the plot to the list
    }
    
    # Combine all the plots using subplot 
    subplot(plot_list, nrows = length(plot_list), shareX = TRUE, shareY = TRUE)
  })
  ############لعاب به تفکیک نوع تولید برای ایتم 
  
  output$laab_vs_chinese_isostatic <- renderPlotly({
    df <- filtered_data()
    
    req("نام آیتم چینی" %in% names(df),
        "تعداد آیتم لعاب خورده" %in% names(df),
        "ضایعات تخلیه کوره بیسکوییت" %in% names(df),
        "ضایعات بیسکوییت" %in% names(df),
        "ضایعات آیتم لعاب خورده" %in% names(df),
        "نوع تولید" %in% names(df))
    
    df_summary <- df %>%
      filter(`نوع تولید` == "ایزواستاتیک") %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(
        تعداد_لعاب = sum(`تعداد آیتم لعاب خورده`, na.rm = TRUE),
        ضایعات_تخلیه_کوره = sum(`ضایعات تخلیه کوره بیسکوییت`, na.rm = TRUE),
        ضایعات_بیسکوییت = sum(`ضایعات بیسکوییت`, na.rm = TRUE),
        ضایعات_لعاب = sum(`ضایعات آیتم لعاب خورده`, na.rm = TRUE)
      ) %>%
      arrange(desc(تعداد_لعاب))  # مرتب‌سازی بر اساس تعداد_لعاب
    
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    # تبدیل به فرمت long برای ضایعات و تعداد_لعاب
    df_long <- df_summary %>%
      pivot_longer(cols = c(ضایعات_لعاب, ضایعات_بیسکوییت, ضایعات_تخلیه_کوره, تعداد_لعاب),
                   names_to = "نوع",
                   values_to = "تعداد")
    
    p <- ggplot(df_long, aes(x = `نام آیتم چینی`, y = تعداد, fill = نوع)) +
      geom_bar(stat = "identity", position = "stack") +
      labs(
        title = "آیتم لعاب شده به تفکیک آیتم تولیدی - واحد ایزواستاتیک",
        x = "نام آیتم چینی",
        y = "مقدار",
        fill = "نوع"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  output$laab_vs_chinese_doghabi <- renderPlotly({
    df <- filtered_data()
    
    req("نام آیتم چینی" %in% names(df),
        "تعداد آیتم لعاب خورده" %in% names(df),
        "ضایعات تخلیه کوره بیسکوییت" %in% names(df),
        "ضایعات بیسکوییت" %in% names(df),
        "ضایعات آیتم لعاب خورده" %in% names(df),
        "نوع تولید" %in% names(df))
    
    df_summary <- df %>%
      filter(`نوع تولید` == "دوغابی") %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(
        تعداد_لعاب = sum(`تعداد آیتم لعاب خورده`, na.rm = TRUE),
        ضایعات_تخلیه_کوره = sum(`ضایعات تخلیه کوره بیسکوییت`, na.rm = TRUE),
        ضایعات_بیسکوییت = sum(`ضایعات بیسکوییت`, na.rm = TRUE),
        ضایعات_لعاب = sum(`ضایعات آیتم لعاب خورده`, na.rm = TRUE)
      ) %>%
      arrange(desc(تعداد_لعاب))  # مرتب‌سازی بر اساس تعداد_لعاب
    
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    # تبدیل به فرمت long برای ضایعات و تعداد_لعاب
    df_long <- df_summary %>%
      pivot_longer(cols = c(ضایعات_لعاب, ضایعات_بیسکوییت, ضایعات_تخلیه_کوره, تعداد_لعاب),
                   names_to = "نوع",
                   values_to = "تعداد")
    
    p <- ggplot(df_long, aes(x = `نام آیتم چینی`, y = تعداد, fill = نوع)) +
      geom_bar(stat = "identity", position = "stack") +
      labs(
        title = "آیتم لعاب شده به تفکیک آیتم تولیدی - واحد دوغابی",
        x = "نام آیتم چینی",
        y = "مقدار ",
        fill = "نوع"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  output$laab_vs_chinese_rikhtegari <- renderPlotly({
    df <- filtered_data()
    
    req("نام آیتم چینی" %in% names(df),
        "تعداد آیتم لعاب خورده" %in% names(df),
        "ضایعات تخلیه کوره بیسکوییت" %in% names(df),
        "ضایعات بیسکوییت" %in% names(df),
        "ضایعات آیتم لعاب خورده" %in% names(df),
        "نوع تولید" %in% names(df))
    
    df_summary <- df %>%
      filter(`نوع تولید` == "ریخته گری") %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(
        تعداد_لعاب = sum(`تعداد آیتم لعاب خورده`, na.rm = TRUE),
        ضایعات_تخلیه_کوره = sum(`ضایعات تخلیه کوره بیسکوییت`, na.rm = TRUE),
        ضایعات_بیسکوییت = sum(`ضایعات بیسکوییت`, na.rm = TRUE),
        ضایعات_لعاب = sum(`ضایعات آیتم لعاب خورده`, na.rm = TRUE)
      ) %>%
      arrange(desc(تعداد_لعاب))  # مرتب‌سازی بر اساس تعداد_لعاب
    
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    # تبدیل به فرمت long برای ضایعات و تعداد_لعاب
    df_long <- df_summary %>%
      pivot_longer(cols = c(ضایعات_لعاب, ضایعات_بیسکوییت, ضایعات_تخلیه_کوره, تعداد_لعاب),
                   names_to = "نوع",
                   values_to = "تعداد")
    
    p <- ggplot(df_long, aes(x = `نام آیتم چینی`, y = تعداد, fill = نوع)) +
      geom_bar(stat = "identity", position = "stack") +
      labs(
        title = "آیتم لعاب شده به تفکیک آیتم تولیدی - واحد ریخته گری",
        x = "نام آیتم چینی",
        y = "مقدار ",
        fill = "نوع"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  ############پرداخت به تفکیک نوع تولید برای ایتم 
  
  output$pardakht_vs_chinese_D <- renderPlotly({
    df <- filtered_data()
    
    req("نام آیتم چینی" %in% names(df),
        "تعداد آیتم پرداخت شده" %in% names(df),
        "ضایعات تولید" %in% names(df),
        "ضایعات پرداخت" %in% names(df),
        "نوع تولید" %in% names(df))
    
    df_summary <- df %>%
      filter(`نوع تولید` == "دوغابی") %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(
        تعداد_پرداخت = sum(`تعداد آیتم پرداخت شده`, na.rm = TRUE),
        ضایعات_تولید = sum(`ضایعات تولید`, na.rm = TRUE),
        ضایعات_پرداخت = sum(`ضایعات پرداخت`, na.rm = TRUE)
      ) %>%
      arrange(desc(تعداد_پرداخت))
    
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    # تبدیل به فرمت long برای ضایعات و تعداد_لعاب
    df_long <- df_summary %>%
      pivot_longer(cols = c(ضایعات_پرداخت, ضایعات_تولید, تعداد_پرداخت),
                   names_to = "نوع",
                   values_to = "تعداد")
    
    p <- ggplot(df_long, aes(x = `نام آیتم چینی`, y = تعداد, fill = نوع)) +
      geom_bar(stat = "identity", position = "stack") +
      labs(
        title = "آیتم پرداخت شده به تفکیک آیتم تولیدی - واحد دوغابی",
        x = "نام آیتم چینی",
        y = "مقدار",
        fill = "نوع"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  
  output$pardakht_vs_chinese_R <- renderPlotly({
    df <- filtered_data()
    
    req("نام آیتم چینی" %in% names(df),
        "تعداد آیتم پرداخت شده" %in% names(df),
        "ضایعات تولید" %in% names(df),
        "ضایعات پرداخت" %in% names(df),
        "نوع تولید" %in% names(df))
    
    df_summary <- df %>%
      filter(`نوع تولید` == "ریخته گری") %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(
        تعداد_پرداخت = sum(`تعداد آیتم پرداخت شده`, na.rm = TRUE),
        ضایعات_تولید = sum(`ضایعات تولید`, na.rm = TRUE),
        ضایعات_پرداخت = sum(`ضایعات پرداخت`, na.rm = TRUE)
      ) %>%
      arrange(desc(تعداد_پرداخت))
    
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    # تبدیل به فرمت long برای ضایعات و تعداد_لعاب
    df_long <- df_summary %>%
      pivot_longer(cols = c(ضایعات_پرداخت, ضایعات_تولید, تعداد_پرداخت),
                   names_to = "نوع",
                   values_to = "تعداد")
    
    p <- ggplot(df_long, aes(x = `نام آیتم چینی`, y = تعداد, fill = نوع)) +
      geom_bar(stat = "identity", position = "stack") +
      labs(
        title = "آیتم پرداخت شده به تفکیک آیتم تولیدی - واحد ریخته گری ",
        x = "نام آیتم چینی",
        y = "مقدار",
        fill = "نوع"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  ########## رسید انبار میانی
  #روند روزانه ثبت رسید انبارمیانی
  output$rsid_combined_plot <- renderPlotly({
    df <- filtered_data()
    df <- df %>% filter(`نوع رسید` == "رسید از سنگزن")
    # اطمینان از وجود ستون‌ها
    req("تاریخ" %in% names(df),
        "درجه A" %in% names(df),
        "درجه B" %in% names(df),
        "درجه C" %in% names(df),
        "درجهd" %in% names(df),
        "ضایعات" %in% names(df))
    
    # تبدیل ستون تاریخ به نوع Date اگر نیاز باشد
    df$تاریخ <- as.Date(df$تاریخ, format = "%Y-%m-%d")  # یا فرمت دیگر بسته به داده‌ها
    
    # خلاصه‌سازی داده‌ها بر اساس تاریخ
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(
        سری_ای = sum(`درجه A`, na.rm = TRUE),
        سری_بی = sum(`درجه B`, na.rm = TRUE),
        سری_سی = sum(`درجه C`, na.rm = TRUE),
        سری_دی = sum(`درجهd`, na.rm = TRUE),
        ضایعات = sum(`ضایعات`, na.rm = TRUE)
      ) %>%
      ungroup()
    
    # رسم نمودار با سه خط
    p <- ggplot(df_summary, aes(x = تاریخ)) +
      geom_line(aes(y = سری_ای, color = "A"), size = 1) +
      geom_line(aes(y = سری_بی, color = "B"), size = 1) +
      geom_line(aes(y = سری_سی, color = "C"), size = 1) +
      geom_line(aes(y = سری_دی, color = "D"), size = 1) +
      geom_line(aes(y = ضایعات, color = "Z"), size = 1) +
      labs(
        title = "روند روزانه رسیدانبارمیانی",
        x = "تاریخ",
        y = "تعداد آیتم",
        color = "دسته‌بندی"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    # تبدیل به نمودار تعاملی
    ggplotly(p)
  })
  output$yield_rate <- renderUI({
    data_all <- cleaned_data()
    req( "rikhtegari" %in% names(data_all),"doughabi" %in% names(data_all), "iso" %in% names(data_all), "anbarmianiRESID" %in% names(data_all))
    
    df_actual_R <- data_all[["rikhtegari"]]
    df_anbar <- data_all[["anbarmianiRESID"]]
    df_actual_D <- data_all[["doughabi"]]
    df_actual_iso <- data_all[["iso"]]
    
    df_actual_R$تاریخ <- as.Date(df_actual_R$تاریخ)
    df_anbar$تاریخ <- as.Date(df_anbar$تاریخ)
    df_actual_D$تاریخ <- as.Date(df_actual_D$تاریخ)
    df_actual_iso$تاریخ <- as.Date(df_actual_iso$تاریخ)  
    
    if (!is.null(input$date_filter)) {
      start_date <- as.Date(input$date_filter[1])
      end_date <- as.Date(input$date_filter[2])
      
      df_actual_D <- df_actual_D %>% filter(تاریخ >= start_date & تاریخ <= end_date)
      df_actual_iso <- df_actual_iso %>% filter(تاریخ >= start_date & تاریخ <= end_date)
      
      df_actual_R <- df_actual_R %>%
        filter(
          تاریخ >= start_date & تاریخ <= end_date,
          is.na(دسته)
        )
      #دیتا رسید انبار ریخته گری 
      df_anbar_R <- df_anbar %>%
        filter(
          تاریخ >= (start_date + 5) & تاریخ <= (end_date + 5),
          `نوع تولید` == "ریخته گری",
          `نوع رسید` == "رسید از سنگزن"
        )
      df_anbar_D <- df_anbar %>%
        filter(
          تاریخ >= (start_date + 5) & تاریخ <= (end_date + 5),
          `نوع تولید` == "دوغابی",
          `نوع رسید` == "رسید از سنگزن"
        )
      df_anbar_iso <- df_anbar %>%
        filter(
          تاریخ >= (start_date + 5) & تاریخ <= (end_date + 5),
          `نوع تولید` == "ایزواستاتیک",
          `نوع رسید` == "رسید از سنگزن"
        )
    }
    # مجموع درجات برای هر بخش
    total_iso <- df_anbar_iso %>%
      summarise(
        A = sum(`درجه A`, na.rm = TRUE),
        B = sum(`درجه B`, na.rm = TRUE),
        C = sum(`درجه C`, na.rm = TRUE),
        D = sum(`درجهd`, na.rm = TRUE)
      )
    
    total_doughabi <- df_anbar_D %>%
      summarise(
        A = sum(`درجه A`, na.rm = TRUE),
        B = sum(`درجه B`, na.rm = TRUE),
        C = sum(`درجه C`, na.rm = TRUE),
        D = sum(`درجهd`, na.rm = TRUE)
      )
    
    total_rikhtegari <- df_anbar_R %>%
      summarise(
        A = sum(`درجه A`, na.rm = TRUE),
        B = sum(`درجه B`, na.rm = TRUE),
        C = sum(`درجه C`, na.rm = TRUE),
        D = sum(`درجهd`, na.rm = TRUE)
      )
    # تعریف متغیر 
    total_rsidshode_iso <- sum(
      c(total_iso$A, total_iso$B, total_iso$C, total_iso$D),
      na.rm = TRUE
    )
    total_rsidshode_D <- sum(
      c(total_doughabi$A, total_doughabi$B, total_doughabi$C, total_doughabi$D),
      na.rm = TRUE
    )
    total_rsidshode_R <- sum(
      c(total_rikhtegari$A, total_rikhtegari$B, total_rikhtegari$C, total_rikhtegari$D),
      na.rm = TRUE
    )
    
    df_summary_R <- df_actual_R %>%
      group_by(تاریخ) %>%
      summarise(
        مجموع_تولید = sum(`تولید`, na.rm = TRUE),
        مجموع_ضایعات = sum(`ضایعات`, na.rm = TRUE),
        .groups = "drop"
      )
    df_summary_D <- df_actual_D %>%
      group_by(تاریخ) %>%
      summarise(
        مجموع_تولید = sum(`تعداد تولید با ضا یعات`, na.rm = TRUE),
        مجموع_ضایعات = sum(`ضایعات`, na.rm = TRUE),
        .groups = "drop"
      )
    df_summary_iso <- df_actual_iso %>%
      group_by(تاریخ) %>%
      summarise(
        مجموع_تولید = sum(`میزان تولید روزانه (تعداد آیتم)`, na.rm = TRUE),
        مجموع_ضایعات = sum(`ضایعات تولید  روزانه (تعداد آیتم)`, na.rm = TRUE),
        .groups = "drop"
      )
    
    # start_date <- min(df_summary$تاریخ, na.rm = TRUE)
    # end_date <- max(df_summary$تاریخ, na.rm = TRUE)
    
    # max_prod <- max(df_summary$مجموع_تولید, na.rm = TRUE)
    #min_prod <- min(df_summary$مجموع_تولید, na.rm = TRUE)
    # max_prod_date <- df_summary %>% filter(مجموع_تولید == max_prod) %>% slice(1) %>% pull(تاریخ)
    # min_prod_date <- df_summary %>% filter(مجموع_تولید == min_prod) %>% slice(1) %>% pull(تاریخ)
    
    # max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
    # min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
    #max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
    #min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
    yield_rate_D <- if (sum(df_summary_D$مجموع_تولید, na.rm = TRUE) > 0) {
      format((total_rsidshode_D / sum(df_summary_D$مجموع_تولید, na.rm = TRUE)) * 100, digits = 2, nsmall = 2)
    } else {
      NA
    }
    yield_rate_R <- if (sum(df_summary_R$مجموع_تولید, na.rm = TRUE) > 0) {
      format((total_rsidshode_R / sum(df_summary_R$مجموع_تولید, na.rm = TRUE)) * 100, digits = 2, nsmall = 2)
    } else {
      NA
    }
    yield_rate_iso <- if (sum(df_summary_iso$مجموع_تولید, na.rm = TRUE) > 0) {
      format((total_rsidshode_iso / sum(df_summary_iso$مجموع_تولید, na.rm = TRUE)) * 100, digits = 2, nsmall = 2)
    } else {
      NA
    }
    print(paste("R:", yield_rate_R, "D:", yield_rate_D, "ISO:", yield_rate_iso,
                total_rsidshode_D, total_rsidshode_R, total_rsidshode_iso,sum(df_summary_R$مجموع_تولید, na.rm = TRUE),
                sum(df_summary_D$مجموع_تولید, na.rm = TRUE),sum(df_summary_iso$مجموع_تولید, na.rm = TRUE) ))
    HTML(paste0(
      '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
      '<table style="width:100%; border-collapse: collapse;">',
      '<tr><td>❗درصد محصول پذیرفته شده-ریخته گری:</td><td>', ifelse(is.na(yield_rate_R), "نامشخص", paste0(yield_rate_R, "%")), '</td></tr>',
      '<tr><td>❗درصد محصول پذیرفته شده-ایزواستاتیک:</td><td>', ifelse(is.na(yield_rate_iso), "نامشخص",paste0(yield_rate_iso, "%")), '</td></tr>',
      '<tr><td>❗درصد محصول پذیرفته شده-دوغابی:</td><td>', ifelse(is.na(yield_rate_D), "نامشخص",paste0(yield_rate_D, "%") ), '</td></tr>',
      '</table>',
      '</div>'
    ))
  })
  
  output$rsid_vs_type_item <- renderPlotly({
    df <- filtered_data()
    
    df <- df %>% filter(`نوع رسید` == "رسید از سنگزن")
    
    req(all(c("درجه A", "درجه B", "درجه C", "درجهd", "ضایعات", "نوع تولید") %in% names(df)))
    
    # خلاصه‌سازی بر اساس نوع تولید
    df_summary <- df %>%
      group_by(`نوع تولید`) %>%
      summarise(
        سری_ای = sum(`درجه A`, na.rm = TRUE),
        سری_بی = sum(`درجه B`, na.rm = TRUE),
        سری_سی = sum(`درجه C`, na.rm = TRUE),
        سری_دی = sum(`درجهd`, na.rm = TRUE),
        ضایعات = sum(`ضایعات`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(تعداد_کل = سری_ای + سری_بی + سری_سی + سری_دی + ضایعات)
    
    # تغییر شکل به long
    df_long <- df_summary %>%
      pivot_longer(
        cols = c(سری_ای, سری_بی, سری_سی, سری_دی, ضایعات),
        names_to = "نوع_رسید_شده",
        values_to = "مقدار_رسید_شده"
      ) %>%
      mutate(text = paste0(
        "نوع تولید: ", `نوع تولید`, "\n",
        "نوع رسید شده: ", نوع_رسید_شده, "\n",
        "مقدار: ", مقدار_رسید_شده
      ))
  
    # ترسیم
    p <- ggplot(df_long, aes(x = `نوع تولید`, y = مقدار_رسید_شده, fill = نوع_رسید_شده, text = text)) +
      geom_bar(stat = "identity", position = "stack") +
      geom_text(data = df_summary, 
                aes(x = `نوع تولید`, y = تعداد_کل, label = تعداد_کل),
                inherit.aes = FALSE, vjust = -0.5, size = 4) +
      labs(
        title = "آیتم‌های رسید شده به تفکیک نوع تولید",
        x = "نوع تولید",
        y = "مقدار کل رسید شده",
        fill = "نوع رسید شده"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p, tooltip = "text")
  })
  #رسید شده به تفکیک ایتم در هر نوع تولید
  output$rsid_vs_chinese_isostatic <- renderPlotly({
    df <- filtered_data()
    df <- df %>% filter(`نوع رسید` == "رسید از سنگزن") 
  
    # بررسی وجود ستون‌ها
    req("نام آیتم چینی" %in% names(df),
        "درجه A" %in% names(df),
        "درجه B" %in% names(df),
        "درجه C" %in% names(df),
        "درجهd" %in% names(df),
        "ضایعات" %in% names(df),
        "نوع تولید" %in% names(df))
    
    # فقط برای نوع تولید ایزواستاتیک
    df_summary <- df %>%
      filter(`نوع تولید` == "ایزواستاتیک") %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(
        سری_ای = sum(`درجه A`, na.rm = TRUE),
        سری_بی = sum(`درجه B`, na.rm = TRUE),
        سری_سی = sum(`درجه C`, na.rm = TRUE),
        سری_دی = sum(`درجهd`, na.rm = TRUE),
        ضایعات = sum(`ضایعات`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(تعداد_کل = سری_ای + سری_بی + سری_سی + سری_دی + ضایعات) %>%
      arrange(desc(تعداد_کل))
    
    # ترتیب آیتم‌ها بر اساس نزول تعداد کل
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    # به فرمت long
    df_long <- df_summary %>%
      pivot_longer(cols = c(سری_بی, سری_سی, سری_دی, ضایعات, سری_ای),
                   names_to = "نوع_رسید_شده",
                   values_to = "مقدار_رسید_شده")
    
    # رسم نمودار
    p <- ggplot(df_long, aes(x = `نام آیتم چینی`, y = مقدار_رسید_شده, fill = نوع_رسید_شده)) +
      geom_bar(stat = "identity", position = "stack") +
      labs(
        title = "آیتم‌های رسید شده - واحد ایزواستاتیک",
        x = "نام آیتم چینی",
        y = "مقدار رسید شده",
        fill = "نوع درجه"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })

  
  output$rsid_vs_chinese_doughabi <- renderPlotly({
    df <- filtered_data()
    df <- df %>% filter(`نوع رسید` == "رسید از سنگزن") 
    
    # بررسی وجود ستون‌ها
    req("نام آیتم چینی" %in% names(df),
        "درجه A" %in% names(df),
        "درجه B" %in% names(df),
        "درجه C" %in% names(df),
        "درجهd" %in% names(df),
        "ضایعات" %in% names(df),
        "نوع تولید" %in% names(df))
    
    # فقط برای نوع تولیددوغابی
    df_summary <- df %>%
      filter(`نوع تولید` == "دوغابی") %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(
        سری_ای = sum(`درجه A`, na.rm = TRUE),
        سری_بی = sum(`درجه B`, na.rm = TRUE),
        سری_سی = sum(`درجه C`, na.rm = TRUE),
        سری_دی = sum(`درجهd`, na.rm = TRUE),
        ضایعات = sum(`ضایعات`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(تعداد_کل = سری_ای + سری_بی + سری_سی + سری_دی + ضایعات) %>%
      arrange(desc(تعداد_کل))
    
    # ترتیب آیتم‌ها بر اساس نزول تعداد کل
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    # به فرمت long
    df_long <- df_summary %>%
      pivot_longer(cols = c(سری_بی, سری_سی, سری_دی, ضایعات, سری_ای),
                   names_to = "نوع_رسید_شده",
                   values_to = "مقدار_رسید_شده")
    
    # رسم نمودار
    p <- ggplot(df_long, aes(x = `نام آیتم چینی`, y = مقدار_رسید_شده, fill = نوع_رسید_شده)) +
      geom_bar(stat = "identity", position = "stack") +
      labs(
        title = "آیتم‌های رسید شده - واحد دوغابی",
        x = "نام آیتم چینی",
        y = "مقدار رسید شده",
        fill = "نوع درجه"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  output$rsid_vs_chinese_rikht <- renderPlotly({
    df <- filtered_data()
    df <- df %>% filter(`نوع رسید` == "رسید از سنگزن") 
    
    # بررسی وجود ستون‌ها
    req("نام آیتم چینی" %in% names(df),
        "درجه A" %in% names(df),
        "درجه B" %in% names(df),
        "درجه C" %in% names(df),
        "درجهd" %in% names(df),
        "ضایعات" %in% names(df),
        "نوع تولید" %in% names(df))
    
    # فقط برای نوع تولید ایزواستاتیک
    df_summary <- df %>%
      filter(`نوع تولید` == "ریخته گری") %>%
      group_by(`نام آیتم چینی`) %>%
      summarise(
        سری_ای = sum(`درجه A`, na.rm = TRUE),
        سری_بی = sum(`درجه B`, na.rm = TRUE),
        سری_سی = sum(`درجه C`, na.rm = TRUE),
        سری_دی = sum(`درجهd`, na.rm = TRUE),
        ضایعات = sum(`ضایعات`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(تعداد_کل = سری_ای + سری_بی + سری_سی + سری_دی + ضایعات) %>%
      arrange(desc(تعداد_کل))
    
    # ترتیب آیتم‌ها بر اساس نزول تعداد کل
    df_summary$`نام آیتم چینی` <- factor(df_summary$`نام آیتم چینی`, levels = df_summary$`نام آیتم چینی`)
    
    # به فرمت long
    df_long <- df_summary %>%
      pivot_longer(cols = c(سری_بی, سری_سی, سری_دی, ضایعات, سری_ای),
                   names_to = "نوع_رسید_شده",
                   values_to = "مقدار_رسید_شده")
    
    # رسم نمودار
    p <- ggplot(df_long, aes(x = `نام آیتم چینی`, y = مقدار_رسید_شده, fill = نوع_رسید_شده)) +
      geom_bar(stat = "identity", position = "stack") +
      labs(
        title = "آیتم‌های رسید شده - واحد ریخته گری",
        x = "نام آیتم چینی",
        y = "مقدار رسید شده",
        fill = "نوع درجه"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  ###### حواله از انبار
  output$havale_combined_plot <- renderPlotly({
    df <- filtered_data()
    req(
      "تاریخ" %in% names(df),
      "تعداد" %in% names(df), 
      "نوع تولید" %in% names(df),
      "نوع حواله" %in% names(df),
      "درجه" %in% names(df), 
      "نوع حواله3" %in% names(df)
    )
    # تبدیل تاریخ
    df$تاریخ <- as.Date(df$تاریخ, format = "%Y-%m-%d")
    
    # فقط درجات A، B، C
    df <- df %>% filter(درجه %in% c("درجه D", "درجه AوB", "درجه C"))
    
    # خلاصه‌سازی بر اساس تاریخ و درجه
    df_summary <- df %>%
      group_by(تاریخ, درجه) %>%
      summarise(تعداد = sum(تعداد, na.rm = TRUE), .groups = "drop")
    
    # رسم نمودار خطی
    p <- ggplot(df_summary, aes(x = تاریخ, y = تعداد, color = درجه, group = درجه)) +
      geom_line(size = 1) +
      geom_point(size = 2) +
      labs(
        title = "روند تعداد حواله به تفکیک درجه",
        x = "تاریخ",
        y = "تعداد حواله",
        color = "درجه"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  #حواله از انبار به تفکیک نوع تولید
  output$havale_combined_typeP_plot <- renderPlotly({
    df <- filtered_data()
    
    req(
      "تاریخ" %in% names(df),
      "تعداد" %in% names(df), 
      "نوع تولید" %in% names(df),
      "نوع حواله" %in% names(df),
      "درجه" %in% names(df), 
      "نوع حواله3" %in% names(df)
      )
    # تبدیل تاریخ
    df$تاریخ <- as.Date(df$تاریخ, format = "%Y-%m-%d")
    
    # فقط درجات A، B، C
    df <- df %>% filter(`نوع تولید` %in% c("ایزواستاتیک", "دوغابی","ریخته گری"))
    
    # خلاصه‌سازی بر اساس تاریخ و درجه
    df_summary <- df %>%
      group_by(تاریخ, `نوع تولید`) %>%
      summarise(تعداد = sum(تعداد, na.rm = TRUE), .groups = "drop")
    
    # رسم نمودار خطی
    p <- ggplot(df_summary, aes(x = تاریخ, y = تعداد, color = `نوع تولید`, group = `نوع تولید`)) +
      geom_line(size = 1) +
      geom_point(size = 2) +
      labs(
        title = "روند تعداد حواله به تفکیک نوع تولبد",
        x = "تاریخ",
        y = "تعداد حواله",
        color = "نوع تولید"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  # حواله از انبار به تفکیک نوع حواله 
  output$havale_combined_havale_plot <- renderPlotly({
    df <- filtered_data()
    
    req(
      "تاریخ" %in% names(df),
      "تعداد" %in% names(df), 
      "نوع تولید" %in% names(df),
      "نوع حواله" %in% names(df),
      "درجه" %in% names(df), 
      "نوع حواله3" %in% names(df)
    )
    
    # تبدیل تاریخ
    df$تاریخ <- as.Date(df$تاریخ, format = "%Y-%m-%d")
    
    # فقط درجات A، B، C
    df <- df %>% filter(`نوع حواله` %in% c("ضایعات", "اصلاح موجودی","حواله به دکور"))
    
    # خلاصه‌سازی بر اساس تاریخ و درجه
    df_summary <- df %>%
      group_by(تاریخ, `نوع حواله`) %>%
      summarise(تعداد = sum(تعداد, na.rm = TRUE), .groups = "drop")
    
    # رسم نمودار خطی
    p <- ggplot(df_summary, aes(x = تاریخ, y = تعداد, color = `نوع حواله`, group = `نوع حواله`)) +
      geom_line(size = 1) +
      geom_point(size = 2) +
      labs(
        title = "روند تعداد حواله به تفکیک نوع حواله",
        x = "تاریخ",
        y = "تعداد حواله",
        color = "نوع حواله"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p)
  })
  output$time_series_plot <- renderPlotly({
    data_all <- cleaned_data()
    req(data_all[["dekor"]], data_all[["labezani"]], data_all[["rangpashi"]])
    
    # آماده‌سازی دیتافریم‌ها و تبدیل تاریخ
    df_dekor <- data_all[["dekor"]] %>% mutate(تاریخ = as.Date(تاریخ))
    df_labezani <- data_all[["labezani"]] %>% mutate(تاریخ = as.Date(تاریخ))
    df_rangpashi <- data_all[["rangpashi"]] %>% mutate(تاریخ = as.Date(تاریخ))
    
    # فیلتر تاریخ اگر کاربر بازه انتخاب کرده
    if (!is.null(input$date_filter)) {
      start_date <- as.Date(input$date_filter[1])
      end_date <- as.Date(input$date_filter[2])
      
      df_dekor <- df_dekor %>% filter(تاریخ >= start_date & تاریخ <= end_date)
      df_labezani <- df_labezani %>% filter(تاریخ >= start_date & تاریخ <= end_date)
      df_rangpashi <- df_rangpashi %>% filter(تاریخ >= start_date & تاریخ <= end_date)
    }
    
    # ادغام داده‌ها (بدون نیاز به نوع تولید)
    df_all <- bind_rows(
      df_dekor %>% select(تاریخ, `مقدار اجرا`, `مقدار برنامه`, `ضایعات آیتم`),
      df_labezani %>% select(تاریخ, `مقدار اجرا`, `مقدار برنامه`, `ضایعات آیتم`),
      df_rangpashi %>% select(تاریخ, `مقدار اجرا`, `مقدار برنامه`, `ضایعات آیتم`)
    )
    
    # خلاصه‌سازی روزانه
    df_summary <- df_all %>%
      group_by(تاریخ) %>%
      summarise(
        مقدار_اجرا = sum(`مقدار اجرا`, na.rm = TRUE),
        مقدار_برنامه = sum(`مقدار برنامه`, na.rm = TRUE),
        ضایعات = sum(`ضایعات آیتم`, na.rm = TRUE),
        هشدار = مقدار_اجرا < 0.9 * مقدار_برنامه,
        .groups = "drop"
      ) %>%
      arrange(تاریخ) %>%
      mutate(تاریخ = as.character(تاریخ))  # برای نمایش مرتب در محور X
    
    # هاور تکست
    df_summary <- df_summary %>%
      mutate(
        hover_text = paste0(
          "تاریخ: ", تاریخ, "<br>",
          "مقدار اجرا: ", مقدار_اجرا, "<br>",
          "مقدار برنامه: ", مقدار_برنامه, "<br>",
          "ضایعات: ", ضایعات
        )
      )
    
    # رسم نمودار
    plot_ly(data = df_summary, x = ~تاریخ) %>%
      add_lines(y = ~مقدار_اجرا, name = "مقدار اجرا", line = list(color = "darkblue", width = 3)) %>%
      add_markers(y = ~مقدار_اجرا, name = "نقاط اجرا",
                  marker = list(color = ifelse(df_summary$هشدار, "red", "darkblue"), size = 8),
                  text = ~hover_text,
                  hoverinfo = "text") %>%
      add_lines(y = ~ضایعات, name = "ضایعات", line = list(color = "red", dash = "dash", width = 2)) %>%
      add_lines(y = ~مقدار_برنامه, name = "مقدار برنامه", line = list(color = "orange", dash = "dot", width = 2)) %>%
      layout(
        title = "روند تولید کلی",
        xaxis = list(title = "تاریخ", tickangle = 45, type = "category"),
        yaxis = list(title = "تعداد"),
        showlegend = TRUE
      )
  })
  output$time_series_plot_2 <- renderPlotly({
    data_all <- cleaned_data()
    req(data_all[["dekor"]], data_all[["labezani"]], data_all[["rangpashi"]])
    
    df_dekor <- data_all[["dekor"]] %>% mutate(نوع_تولید = "dekor")
    df_labezani <- data_all[["labezani"]] %>% mutate(نوع_تولید = "labezani")
    df_rangpashi <- data_all[["rangpashi"]] %>% mutate(نوع_تولید = "rangpashi")
    
    df_dekor$تاریخ <- as.Date(df_dekor$تاریخ)
    df_labezani$تاریخ <- as.Date(df_labezani$تاریخ)
    df_rangpashi$تاریخ <- as.Date(df_rangpashi$تاریخ)
    
    if (!is.null(input$date_filter)) {
      start_date <- as.Date(input$date_filter[1])
      end_date <- as.Date(input$date_filter[2])
      df_dekor <- df_dekor %>% filter(تاریخ >= start_date & تاریخ <= end_date)
      df_labezani <- df_labezani %>% filter(تاریخ >= start_date & تاریخ <= end_date)
      df_rangpashi <- df_rangpashi %>% filter(تاریخ >= start_date & تاریخ <= end_date)
    }
    
    df_all <- bind_rows(
      df_dekor %>% select(تاریخ, نوع_تولید, `مقدار اجرا`, `مقدار برنامه`, `ضایعات آیتم`),
      df_labezani %>% select(تاریخ, نوع_تولید, `مقدار اجرا`, `مقدار برنامه`, `ضایعات آیتم`),
      df_rangpashi %>% select(تاریخ, نوع_تولید, `مقدار اجرا`, `مقدار برنامه`, `ضایعات آیتم`)
    )
    
    df_summary <- df_all %>%
      group_by(تاریخ, نوع_تولید) %>%
      summarise(
        مقدار_اجرا = sum(`مقدار اجرا`, na.rm = TRUE),
        مقدار_برنامه = sum(`مقدار برنامه`, na.rm = TRUE),
        ضایعات = sum(`ضایعات آیتم`, na.rm = TRUE),
        .groups = "drop"
      )
    
    # tooltip ترکیبی برای هر تاریخ
    df_tooltip <- df_summary %>%
      group_by(تاریخ) %>%
      summarise(
        tooltip = paste0(
          "📅 تاریخ: ", format(unique(تاریخ), "%Y-%m-%d"), "<br><br>",
          paste0(
            "🔹 ", نوع_تولید, " → ",
            "اجرا: ", مقدار_اجرا,
            " | برنامه: ", مقدار_برنامه,
            " | ضایعات: ", ضایعات,
            collapse = "<br>"
          )
        ),
        .groups = "drop"
      )
    
    df_summary <- df_summary %>%
      left_join(df_tooltip, by = "تاریخ") %>%
      mutate(
        نقطه_قرمز = مقدار_اجرا < 0.9 * مقدار_برنامه,
        رنگ_گره = case_when(
          نوع_تولید == "dekor" & !نقطه_قرمز ~ "darkgreen",
          نوع_تولید == "labezani" & !نقطه_قرمز ~ "orange",
          نوع_تولید == "rangpashi" & !نقطه_قرمز ~ "blue",
          TRUE ~ "red"
        )
      )
    
    df_total <- df_summary %>%
      group_by(تاریخ) %>%
      summarise(ضایعات = sum(ضایعات), .groups = "drop") %>%
      filter(ضایعات > 0)
    
    p <- plot_ly()
    
    # رنگ‌ها برای هر نوع تولید
    colors_main <- c("dekor" = "darkgreen", "labezani" = "orange", "rangpashi" = "blue")
    colors_program <- c("dekor" = "darkgreen", "labezani" = "orange", "rangpashi" = "blue")
    
    # خطوط مقدار اجرا
    p <- p %>% add_lines(
      data = df_summary, x = ~تاریخ, y = ~مقدار_اجرا,
      color = ~نوع_تولید, colors = colors_main,
      line = list(width = 2),
      text = ~tooltip, hoverinfo = "none",
      name = "مقدار اجرا"
    )
    
    # خطوط مقدار برنامه
    p <- p %>% add_lines(
      data = df_summary, x = ~تاریخ, y = ~مقدار_برنامه,
      color = ~نوع_تولید, colors = colors_program,
      line = list(dash = "dot", width = 1),
      hoverinfo = "none",
      showlegend = FALSE
    )
    
    # نقاط با رنگ شرطی
    p <- p %>% add_markers(
      data = df_summary, x = ~تاریخ, y = ~مقدار_اجرا,
      marker = list(
        size = 10,
        color = df_summary$رنگ_گره
      ),
      text = ~tooltip, hoverinfo = "text",
      showlegend = FALSE
    )
    
    
    # ضایعات کل
    p <- p %>% add_lines(
      data = df_total, x = ~تاریخ, y = ~ضایعات,
      line = list(color = "red", dash = "dash", width = 2),
      name = "ضایعات کل", hoverinfo = "none"
    )
    
    p %>% layout(
      xaxis = list(title = "تاریخ", tickangle = 45),
      yaxis = list(title = "تعداد"),
      showlegend = TRUE,
      legend = list(orientation = "h", x = 0.1, y = -0.3)
    )
  })
  
  output$dekor_analysis_total <- renderUI({
    data_all <- cleaned_data()
    req(data_all[["dekor"]], data_all[["labezani"]], data_all[["rangpashi"]])
    
    df_dekor <- data_all[["dekor"]] %>%
      select(تاریخ, `مقدار اجرا`, `مقدار برنامه`, `ضایعات آیتم`) %>%
      mutate(`نوع تولید` = "dekor")
    
    df_labezani <- data_all[["labezani"]] %>%
      select(تاریخ, `مقدار اجرا`, `مقدار برنامه`, `ضایعات آیتم`) %>%
      mutate(`نوع تولید` = "labezani")
    
    df_rangpashi <- data_all[["rangpashi"]] %>%
      select(تاریخ, `مقدار اجرا`, `مقدار برنامه`, `ضایعات آیتم`) %>%
      mutate(`نوع تولید` = "rangpashi")
    
    df_all <- bind_rows(df_dekor, df_labezani, df_rangpashi) %>%
      mutate(تاریخ = as.Date(تاریخ))
    
    if (!is.null(input$date_filter)) {
      start_date <- as.Date(input$date_filter[1])
      end_date <- as.Date(input$date_filter[2])
      df_all <- df_all %>% filter(تاریخ >= start_date & تاریخ <= end_date)
    } else {
      start_date <- min(df_all$تاریخ, na.rm = TRUE)
      end_date <- max(df_all$تاریخ, na.rm = TRUE)
    }
  
    summary <- df_all %>%
      group_by(`نوع تولید`, تاریخ) %>%
      summarise(
        مقدار_اجرا = sum(`مقدار اجرا`, na.rm = TRUE),
        مقدار_برنامه = sum(`مقدار برنامه`, na.rm = TRUE),
        ضایعات = sum(`ضایعات آیتم`, na.rm = TRUE),
        .groups = "drop"
      )
    
    summary_total <- summary %>%
      group_by(`نوع تولید`) %>%
      summarise(
        max_exec = max(مقدار_اجرا, na.rm = TRUE),
        min_exec = min(مقدار_اجرا, na.rm = TRUE),
        date_max_exec = تاریخ[which.max(مقدار_اجرا)],
        date_min_exec = تاریخ[which.min(مقدار_اجرا)],
        avg_exec = round(mean(مقدار_اجرا, na.rm = TRUE)),
        
        max_plan = max(مقدار_برنامه, na.rm = TRUE),
        min_plan = min(مقدار_برنامه, na.rm = TRUE),
        avg_plan = round(mean(مقدار_برنامه, na.rm = TRUE)),
        
        total_exec = sum(مقدار_اجرا, na.rm = TRUE),
        total_plan = sum(مقدار_برنامه, na.rm = TRUE),
        total_waste = sum(ضایعات, na.rm = TRUE),
        avg_waste = round(mean(ضایعات, na.rm = TRUE)),
        waste_ratio = round((total_waste / total_exec) * 100, 2),
        productivity = round((total_exec / total_plan) * 100, 2),
        .groups = "drop"
      )
    
    html_blocks <- lapply(1:nrow(summary_total), function(i) {
      row <- summary_total[i, ]
      paste0(
        '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif; margin-bottom: 25px;">',
        '<b>📊 تحلیل تولید برای نوع ', row$`نوع تولید`, ' از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
        '<table style="width:100%; border-collapse: collapse;">',
        '<tr><td>🔼 بیشترین مقدار اجرا:</td><td>', row$max_exec, ' در ', format(row$date_max_exec, "%Y-%m-%d"), '</td>',
        '<td>🔽 کمترین مقدار اجرا:</td><td>', row$min_exec, ' در ', format(row$date_min_exec, "%Y-%m-%d"), '</td></tr>',
        '<tr><td>✅ میانگین مقدار اجرا:</td><td>', row$avg_exec, '</td>',
        '<td>📌 کل مقدار اجرا:</td><td>', row$total_exec, '</td></tr>',
        '<tr><td>🎯 میانگین مقدار برنامه:</td><td>', row$avg_plan, '</td>',
        '<td>📋 کل مقدار برنامه:</td><td>', row$total_plan, '</td></tr>',
        '<tr><td>❗️ میانگین ضایعات:</td><td>', row$avg_waste, '</td>',
        '<td>💥 کل ضایعات:</td><td>', row$total_waste, '</td></tr>',
        '<tr><td><b>⚠️ نسبت ضایعات به مقدار اجرا:</b></td><td>', row$waste_ratio, '%</td>',
        '<td><b>📈 درصد بهره‌وری:</b></td><td>', row$productivity, '%</td></tr>',
        '</table>',
        '</div>'
      )
    })
    
    HTML(paste0(html_blocks, collapse = "<hr style='margin: 20px 0;'>"))
  })
  
  
  output$dekor_vs_item <- renderPlotly({
    df <- filtered_data()
    req("نام کالا" %in% names(df) &&
          "مقدار اجرا" %in% names(df) &&
          "ضایعات آیتم" %in% names(df))  # فاصله اضافی حذف شد
    
    df_summary <- df %>%
      group_by(`نام کالا`) %>%
      summarise(
        مقدار_اجرا = sum(`مقدار اجرا`, na.rm = TRUE),
        ضایعات_آیتم = sum(`ضایعات آیتم`, na.rm = TRUE)
      ) %>%
      arrange(desc(مقدار_اجرا))
    
    df_summary$`نام کالا` <- factor(df_summary$`نام کالا`, levels = df_summary$`نام کالا`)
    
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`نام کالا`[i]),
        y = df_summary$مقدار_اجرا[i] + df_summary$ضایعات_آیتم[i],
        text = scales::comma(df_summary$مقدار_اجرا[i] + df_summary$ضایعات_آیتم[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 8),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom"
        # bgcolor = "transparent"
      )
    })
    
    
    plot_ly(df_summary, x = ~`نام کالا`, y = ~ضایعات_آیتم, type = 'bar',
            name = 'ضایعات آیتم', marker = list(color = 'red')) %>%
      add_trace(y = ~مقدار_اجرا, name = 'مقدار اجرا', marker = list(color = 'steelblue')) %>%
      layout(
        barmode = 'stack',
        title = "تفکیک مقدار اجرا (الصاق برچسب)و ضایعات بر اساس نام کالا",
        xaxis = list(title = "نام کالا", tickangle = 45),
        yaxis = list(title = "تعداد کل اجرا و ضایعات"),
        legend = list(x = 0.1, y = 1),
        annotations = annotations
      )
  })
  
  
  output$dekor_vs_item_labezani <- renderPlotly({
    data_all <- cleaned_data()
    df <- data_all[["labezani"]]
    
    # حالا اینجا req روی df
    req(df)
    req(all(c("نام کالا", "مقدار اجرا", "ضایعات آیتم") %in% names(df)))
    
    df_summary <- df %>%
      group_by(`نام کالا`) %>%
      summarise(
        مقدار_اجرا = sum(`مقدار اجرا`, na.rm = TRUE),
        ضایعات_آیتم = sum(`ضایعات آیتم`, na.rm = TRUE)
      ) %>%
      arrange(desc(مقدار_اجرا))
    
    df_summary$`نام کالا` <- factor(df_summary$`نام کالا`, levels = df_summary$`نام کالا`)
    
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`نام کالا`[i]),
        y = df_summary$مقدار_اجرا[i] + df_summary$ضایعات_آیتم[i],
        text = scales::comma(df_summary$مقدار_اجرا[i] + df_summary$ضایعات_آیتم[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 8),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom"
      )
    })
    
    plot_ly(df_summary, x = ~`نام کالا`, y = ~ضایعات_آیتم, type = 'bar',
            name = 'ضایعات آیتم', marker = list(color = 'red')) %>%
      add_trace(y = ~مقدار_اجرا, name = 'مقدار اجرا', marker = list(color = 'steelblue')) %>%
      layout(
        barmode = 'stack',
        title = "تفکیک مقدار اجرا(لبه زنی) و ضایعات بر اساس نام کالا",
        xaxis = list(title = "نام کالا", tickangle = 45),
        yaxis = list(title = "تعداد کل اجرا و ضایعات"),
        legend = list(x = 0.1, y = 1),
        annotations = annotations
      )
  })
  
  output$dekor_vs_item_rangpashi <- renderPlotly({
    data_all <- cleaned_data()
    df <- data_all[["rangpashi"]]
    
    # حالا اینجا req روی df
    req(df)
    req(all(c("نام کالا", "مقدار اجرا", "ضایعات آیتم") %in% names(df)))
    
    df_summary <- df %>%
      group_by(`نام کالا`) %>%
      summarise(
        مقدار_اجرا = sum(`مقدار اجرا`, na.rm = TRUE),
        ضایعات_آیتم = sum(`ضایعات آیتم`, na.rm = TRUE)
      ) %>%
      arrange(desc(مقدار_اجرا))
    
    df_summary$`نام کالا` <- factor(df_summary$`نام کالا`, levels = df_summary$`نام کالا`)
    
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`نام کالا`[i]),
        y = df_summary$مقدار_اجرا[i] + df_summary$ضایعات_آیتم[i],
        text = scales::comma(df_summary$مقدار_اجرا[i] + df_summary$ضایعات_آیتم[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 8),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom"
      )
    })
    
    plot_ly(df_summary, x = ~`نام کالا`, y = ~ضایعات_آیتم, type = 'bar',
            name = 'ضایعات آیتم', marker = list(color = 'red')) %>%
      add_trace(y = ~مقدار_اجرا, name = 'مقدار اجرا', marker = list(color = 'steelblue')) %>%
      layout(
        barmode = 'stack',
        title = "تفکیک مقدار اجرا(رنگپاشی) و ضایعات بر اساس نام کالا",
        xaxis = list(title = "نام کالا", tickangle = 45),
        yaxis = list(title = "تعداد کل اجرا و ضایعات"),
        legend = list(x = 0.1, y = 1),
        annotations = annotations
      )
  })
  output$bar_dekor_plot <- renderPlotly({
    df <- filtered_data()
    req("تاریخ" %in% names(df) && "تعداد بارگیری" %in% names(df) && "کل ضایعات" %in% names(df))
    
    # محاسبه مجموع تولید با ضایعات برای هر تاریخ
    df_summary_prod <- df %>%
      group_by(تاریخ) %>%
      summarise(بارگیری_روزانه = sum(`تعداد بارگیری`, na.rm = TRUE))
    
    # محاسبه مجموع ضایعات برای هر تاریخ
    df_summary_def <- df %>%
      group_by(تاریخ) %>%
      summarise(ضایعات_بارگیری = sum(`کل ضایعات`, na.rm = TRUE))
    # برچسب‌ها
    annotations_prod <- lapply(1:nrow(df_summary_prod), function(i) {
      list(
        x = df_summary_prod$تاریخ[i],
        y = df_summary_prod$بارگیری_روزانه[i], 
        text = scales::comma(df_summary_prod$بارگیری_روزانه[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "darkblue", size = 10),
        textangle = 25,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    annotations_def <- lapply(1:nrow(df_summary_def), function(i) {
      list(
        x = df_summary_def$تاریخ[i],
        y = df_summary_def$ضایعات_بارگیری[i],
        text = scales::comma(df_summary_def$ضایعات_بارگیری[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "red", size = 10),
        textangle = 30,
        xanchor = "left",
        yanchor = "bottom"
      )
    })
    
    # رسم نمودار
    plot_ly() %>%
      add_lines(data = df_summary_prod, x = ~تاریخ, y = ~بارگیری_روزانه, name = "پرداخت ",
                line = list(color = "darkblue"),
                hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_prod, x = ~تاریخ, y = ~بارگیری_روزانه,
                  marker = list(color = "darkblue", size = 6), name = "پرداخت ",
                  hovertemplate = paste("تاریخ: %{x}<br>تولید: %{y}<extra></extra>")) %>%
      add_markers(data = df_summary_def, x = ~تاریخ, y = ~ضایعات_بارگیری,
                  marker = list(color = "red", size = 8), name = "ضایعات",
                  hovertemplate = paste("تاریخ: %{x}<br>ضایعات: %{y}<extra></extra>")) %>%
      layout(
        title = "(کوره دکور) تعداد آیتم بارگیری شده روزانه و ضایعات در برابر تاریخ",
        xaxis = list(title = "تاریخ", tickangle = 30, type = "category"),  # <-- مهم
        yaxis = list(title = "تعداد بارگیری / ضایعات"),
        annotations = c(annotations_prod, annotations_def),
        showlegend = FALSE
      )
  })
  output$bar_kore_analysis <- renderUI({
    df <- filtered_data()
    
    req("تاریخ" %in% names(df),
        "تعداد بارگیری" %in% names(df),
        "کل ضایعات" %in% names(df))
    
    df$تاریخ <- as.Date(df$تاریخ)
    
    df_summary <- df %>%
      group_by(تاریخ) %>%
      summarise(
        مجموع_بارگیری = sum(`تعداد بارگیری`, na.rm = TRUE),
        مجموع_ضایعات = sum(`کل ضایعات`, na.rm = TRUE),
        .groups = "drop"
      )
    
    start_date <- min(df_summary$تاریخ, na.rm = TRUE)
    end_date <- max(df_summary$تاریخ, na.rm = TRUE)
    
    max_prod <- max(df_summary$مجموع_بارگیری, na.rm = TRUE)
    min_prod <- min(df_summary$مجموع_بارگیری, na.rm = TRUE)
    max_prod_date <- df_summary %>% filter(مجموع_بارگیری == max_prod) %>% slice(1) %>% pull(تاریخ)
    min_prod_date <- df_summary %>% filter(مجموع_بارگیری == min_prod) %>% slice(1) %>% pull(تاریخ)
    
    max_waste <- max(df_summary$مجموع_ضایعات, na.rm = TRUE)
    min_waste <- min(df_summary$مجموع_ضایعات, na.rm = TRUE)
    max_waste_date <- df_summary %>% filter(مجموع_ضایعات == max_waste) %>% slice(1) %>% pull(تاریخ)
    min_waste_date <- df_summary %>% filter(مجموع_ضایعات == min_waste) %>% slice(1) %>% pull(تاریخ)
    
    avg_prod <- round(mean(df_summary$مجموع_بارگیری, na.rm = TRUE))
    avg_waste <- round(mean(df_summary$مجموع_ضایعات, na.rm = TRUE))
    
    total_prod <- sum(df_summary$مجموع_بارگیری, na.rm = TRUE)
    total_waste <- sum(df_summary$مجموع_ضایعات, na.rm = TRUE)
    waste_ratio <- ifelse(total_prod > 0, round((total_waste / (total_prod+total_waste)) * 100, 1), NA)
    
    HTML(paste0(
      '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif;">',
      '<b>📊 تحلیل بازه بارگیری از ', format(start_date, "%Y-%m-%d"), ' تا ', format(end_date, "%Y-%m-%d"), '</b><br><br>',
      '<table style="width:100%; border-collapse: collapse;">',
      '<tr><td>🔼 بیشترین بارگیری:</td><td>', max_prod, ' آیتم در ', format(max_prod_date, "%Y-%m-%d"), '</td>',
      '<td>🔽 کمترین بارگیری:</td><td>', min_prod, ' آیتم در ', format(min_prod_date, "%Y-%m-%d"), '</td></tr>',
      '<tr><td>🔺 بیشترین ضایعات بارگیری:</td><td>', max_waste, ' آیتم در ', format(max_waste_date, "%Y-%m-%d"), '</td>',
      '<td>🔻 کمترین ضایعات بارگیری:</td><td>', min_waste, ' آیتم در ', format(min_waste_date, "%Y-%m-%d"), '</td></tr>',
      '<tr><td>✅ میانگین بارگیری روزانه:</td><td>', avg_prod, ' آیتم</td>',
      '<td>❗️ میانگین ضایعات بارگیری روزانه:</td><td>', avg_waste, '</td></tr>',
      '<tr><td colspan="2"><b>📌 نسبت ضایعات بارگیری به کل:</b></td><td colspan="2">', waste_ratio, '%</td></tr>',
      '</table>',
      '</div>'
    ))
  })
  output$dekor_chinese_item <- renderPlotly({
    df <- filtered_data()
    req("نام آیتم تکمیلی" %in% names(df) &&
          "تعداد بارگیری" %in% names(df) &&
          "کل ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام آیتم تکمیلی`) %>%
      summarise(
        کل_بارگیری = sum(`تعداد بارگیری`, na.rm = TRUE),
        ضایعات_بارگیری = sum(`کل ضایعات`, na.rm = TRUE)
      ) %>%
      arrange(desc(کل_بارگیری))
    
    df_summary$`نام آیتم تکمیلی` <- factor(df_summary$`نام آیتم تکمیلی`, levels = df_summary$`نام آیتم تکمیلی`)
    
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`نام آیتم تکمیلی`[i]),
        y = df_summary$کل_بارگیری[i],
        text = scales::comma(df_summary$کل_بارگیری[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 12),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom",
        borderpad = 2
      )
    })
    
    plot_ly(df_summary, x = ~`نام آیتم تکمیلی`, y = ~کل_بارگیری, type = 'bar',
            name = 'کل بارگیری', marker = list(color = 'steelblue'),
            opacity = 1) %>%
      add_trace(y = ~ضایعات_بارگیری, name = 'ضایعات',
                type = 'bar', marker = list(color = 'red'),
                opacity = 1) %>%
      layout(
        barmode = 'overlay',  # نمایش روی هم
        title = "کل بارگیری دکور به همراه ضایعات دربرابر تاریخ",
        xaxis = list(title = "آیتم تکمیلی", tickangle = 45),
        yaxis = list(title = "تعداد"),
        legend = list(x = 0.1, y = 1),
        annotations = annotations
      )
  })
  output$dekor_tarh_item <- renderPlotly({
    df <- filtered_data()
    req("نام طرح" %in% names(df) &&
          "تعداد بارگیری" %in% names(df) &&
          "کل ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام طرح`) %>%
      summarise(
        کل_بارگیری = sum(`تعداد بارگیری`, na.rm = TRUE),
        ضایعات_بارگیری = sum(`کل ضایعات`, na.rm = TRUE)
      ) %>%
      arrange(desc(کل_بارگیری))
    
    df_summary$`نام طرح` <- factor(df_summary$`نام طرح`, levels = df_summary$`نام طرح`)
    
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`نام طرح`[i]),
        y = df_summary$کل_بارگیری[i],
        text = scales::comma(df_summary$کل_بارگیری[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 12),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom",
        borderpad = 2
      )
    })
    
    plot_ly(df_summary, x = ~`نام طرح`, y = ~کل_بارگیری, type = 'bar',
            name = 'کل بارگیری', marker = list(color = 'steelblue'),
            opacity = 1) %>%
      add_trace(y = ~ضایعات_بارگیری, name = 'ضایعات',
                type = 'bar', marker = list(color = 'red'),
                opacity = 1) %>%
      layout(
        barmode = 'overlay',  # نمایش روی هم
        title = "کل بارگیری دکور به همراه ضایعات دربرابر نام طرح",
        xaxis = list(title = "نام طرح", tickangle = 45),
        yaxis = list(title = "تعداد"),
        legend = list(x = 0.1, y = 1),
        annotations = annotations
      )
  })
  output$dekor_drje_item <- renderPlotly({
    df <- filtered_data()
    req("درجه" %in% names(df) &&
          "تعداد بارگیری" %in% names(df) &&
          "کل ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`درجه`) %>%
      summarise(
        کل_بارگیری = sum(`تعداد بارگیری`, na.rm = TRUE),
        ضایعات_بارگیری = sum(`کل ضایعات`, na.rm = TRUE)
      ) %>%
      arrange(desc(کل_بارگیری))
    
    df_summary$`درجه` <- factor(df_summary$`درجه`, levels = df_summary$`درجه`)
    
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`درجه`[i]),
        y = df_summary$کل_بارگیری[i],
        text = scales::comma(df_summary$کل_بارگیری[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 12),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom",
        borderpad = 2
      )
    })
    
    plot_ly(df_summary, x = ~`درجه`, y = ~کل_بارگیری, type = 'bar',
            name = 'کل بارگیری', marker = list(color = 'steelblue'),
            opacity = 1) %>%
      add_trace(y = ~ضایعات_بارگیری, name = 'ضایعات',
                type = 'bar', marker = list(color = 'red'),
                opacity = 1) %>%
      layout(
        barmode = 'overlay',  # نمایش روی هم
        title = "کل بارگیری دکور به همراه ضایعات دربرابر درجه",
        xaxis = list(title = "درجه", tickangle = 45), 
        yaxis = list(title = "تعداد"),
        legend = list(x = 0.1, y = 1),
        annotations = annotations
      )
  })
  output$dekor_brand_item <- renderPlotly({
    df <- filtered_data()
    req("برند" %in% names(df) &&
          "تعداد بارگیری" %in% names(df) &&
          "کل ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`برند`) %>%
      summarise(
        کل_بارگیری = sum(`تعداد بارگیری`, na.rm = TRUE),
        ضایعات_بارگیری = sum(`کل ضایعات`, na.rm = TRUE)
      ) %>%
      arrange(desc(کل_بارگیری))
    
    df_summary$`برند` <- factor(df_summary$`برند`, levels = df_summary$`برند`)
    
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`برند`[i]),
        y = df_summary$کل_بارگیری[i],
        text = scales::comma(df_summary$کل_بارگیری[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 12),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom",
        borderpad = 2
      )
    })
    
    plot_ly(df_summary, x = ~`برند`, y = ~کل_بارگیری, type = 'bar',
            name = 'کل بارگیری', marker = list(color = 'steelblue'),
            opacity = 1) %>%
      add_trace(y = ~ضایعات_بارگیری, name = 'ضایعات',
                type = 'bar', marker = list(color = 'red'),
                opacity = 1) %>%
      layout(
        barmode = 'overlay',  # نمایش روی هم
        title = "کل بارگیری دکور به همراه ضایعات دربرابر برند",
        xaxis = list(title = "برند", tickangle = 45),
        yaxis = list(title = "تعداد"),
        legend = list(x = 0.1, y = 1),
        annotations = annotations
      )
  })
  output$dekor_khatlabe_item <- renderPlotly({
    df <- filtered_data()
    req("خط لبه" %in% names(df) &&
          "تعداد بارگیری" %in% names(df) &&
          "کل ضایعات" %in% names(df))
    
    df_summary <- df %>%
      group_by(`خط لبه`) %>%
      summarise(
        کل_بارگیری = sum(`تعداد بارگیری`, na.rm = TRUE),
        ضایعات_بارگیری = sum(`کل ضایعات`, na.rm = TRUE)
      ) %>%
      arrange(desc(کل_بارگیری))
    
    df_summary$`خط لبه` <- factor(df_summary$`خط لبه`, levels = df_summary$`خط لبه`)
    
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`خط لبه`[i]),
        y = df_summary$کل_بارگیری[i],
        text = scales::comma(df_summary$کل_بارگیری[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 12),
        textangle = 45,
        xanchor = "center",
        yanchor = "bottom",
        borderpad = 2
      )
    })
    
    plot_ly(df_summary, x = ~`خط لبه`, y = ~کل_بارگیری, type = 'bar',
            name = 'کل بارگیری', marker = list(color = 'steelblue'),
            opacity = 1) %>%
      add_trace(y = ~ضایعات_بارگیری, name = 'ضایعات',
                type = 'bar', marker = list(color = 'red'),
                opacity = 1) %>%
      layout(
        barmode = 'overlay',  # نمایش روی هم
        title = "کل بارگیری دکور به همراه ضایعات دربرابر خط لبه",
        xaxis = list(title = "خط لبه", tickangle = 45),
        yaxis = list(title = "تعداد"),
        legend = list(x = 0.1, y = 1),
        annotations = annotations
      )
  })
 
  output$time_series_OFR <- renderPlotly({
  data_all <- cleaned_data()
  req(data_all[["kolsefarsh"]], data_all[["Havalefrosh"]], input$date_filter)
  
  start_date <- ymd(input$date_filter[1])
  end_date <- ymd(input$date_filter[2])
  
  get_filtered_orders <- function(data, start_date, end_date) {
    data %>%
      select(`شماره سفارش`, `تاریخ ثبت سفارش`, `مقدار سفارش به عدد`, `نام مشتری`, `نام لیدر`) %>%
      mutate(
        `شماره سفارش` = as.character(`شماره سفارش`),
        `تاریخ ثبت سفارش` = ymd(`تاریخ ثبت سفارش`)
      ) %>%
      filter(`تاریخ ثبت سفارش` >= start_date & `تاریخ ثبت سفارش` <= end_date) %>%
      group_by(`شماره سفارش`) %>%
      summarise(
        `تاریخ ثبت سفارش` = min(`تاریخ ثبت سفارش`, na.rm = TRUE),
        کل_سفارش = sum(`مقدار سفارش به عدد`, na.rm = TRUE),
        `نام مشتری` = first(`نام مشتری`),
        `نام لیدر` = first(`نام لیدر`),
        .groups = "drop"
      )
  }
  
  get_filtered_havale <- function(data, start_date, end_date) {
    data %>%
      select(`شماره سفارش`, `تاریخ سند`, `مقدار به واحد اصلی`) %>%
      mutate(
        `شماره سفارش` = as.character(`شماره سفارش`),
        `تاریخ سند` = ymd(`تاریخ سند`)
      ) %>%
      filter(`تاریخ سند` >= start_date & `تاریخ سند` <= end_date) %>%
      group_by(`شماره سفارش`) %>%
      summarise(
        مقدار_حواله = sum(`مقدار به واحد اصلی`, na.rm = TRUE),
        .groups = "drop"
      )
  }
  
  df_sefarsh <- get_filtered_orders(data_all[["kolsefarsh"]], start_date, end_date)
  df_havale <- get_filtered_havale(data_all[["Havalefrosh"]], start_date, end_date)
  
  df_combined <- left_join(df_sefarsh, df_havale, by = "شماره سفارش") %>%
    mutate(
      مقدار_حواله = replace_na(مقدار_حواله, 0),
      درصد_تحقق = ifelse(کل_سفارش == 0, 0, round(100 * مقدار_حواله / کل_سفارش, 1))
    ) %>%
    arrange(`تاریخ ثبت سفارش`)
  
  if (nrow(df_combined) == 0) return(plotly_empty())
  
  lower_bound <- 70
  upper_bound <- 100
  
  plot_ly() %>%
    add_bars(
      data = df_combined,
      x = ~reorder(`شماره سفارش`, `تاریخ ثبت سفارش`),
      y = ~درصد_تحقق,
      name = "درصد تحقق",
      text = ~paste0(
        "شماره سفارش: ", `شماره سفارش`, "<br>",
        "تاریخ ثبت سفارش: ", format(`تاریخ ثبت سفارش`, "%Y-%m-%d"), "<br>",
        "نام مشتری: ", `نام مشتری`, "<br>",
        "نام لیدر: ", `نام لیدر`, "<br>",
        "کل سفارش: ", کل_سفارش, "<br>",
        "حواله شده: ", مقدار_حواله, "<br>",
        "درصد تحقق: ", درصد_تحقق, "%"
      ),
      hoverinfo = "text",
      marker = list(color = '#1f77b4'),
      textposition = "none"
    ) %>%
    add_lines(
      x = df_combined$`شماره سفارش`,
      y = rep(lower_bound, nrow(df_combined)),
      name = paste0("حد پایین (", lower_bound, "%)"),
      line = list(color = 'red', dash = 'dot'),
      hoverinfo = "none"
    ) %>%
    add_lines(
      x = df_combined$`شماره سفارش`,
      y = rep(upper_bound, nrow(df_combined)),
      name = paste0("حد بالا (", upper_bound, "%)"),
      line = list(color = 'green', dash = 'dash'),
      hoverinfo = "none"
    ) %>%
    layout(
      title = "درصد تحقق سفارش‌ها بر اساس شماره سفارش",
      xaxis = list(
        title = "شماره سفارش",
        tickangle = -90,
        automargin = TRUE
      ),
      yaxis = list(title = "درصد تحقق", range = c(0, 120)),
      legend = list(x = 1.05, y = 1),
      margin = list(b = 120),
      dragmode = "pan"
    )
})

  output$summary_OFR <- renderUI({
    data_all <- cleaned_data()
    req(data_all[["kolsefarsh"]], data_all[["Havalefrosh"]], input$date_filter)
    
    start_date <- ymd(input$date_filter[1])
    end_date <- ymd(input$date_filter[2])
    
    # فیلتر سفارش‌ها بر اساس تاریخ
    df_sefarsh <- data_all[["kolsefarsh"]] %>%
      filter(ymd(`تاریخ ثبت سفارش`) >= start_date & ymd(`تاریخ ثبت سفارش`) <= end_date) %>%
      mutate(`شماره سفارش` = as.character(`شماره سفارش`)) %>%
      group_by(`شماره سفارش`) %>%
      summarise(
        کل_سفارش = sum(`مقدار سفارش به عدد`, na.rm = TRUE),
        `تاریخ ثبت سفارش` = min(ymd(`تاریخ ثبت سفارش`), na.rm = TRUE),
        .groups = "drop"
      )
    
    # فیلتر حواله‌ها بر اساس تاریخ
    df_havale <- data_all[["Havalefrosh"]] %>%
      filter(ymd(`تاریخ سند`) >= start_date & ymd(`تاریخ سند`) <= end_date) %>%
      mutate(`شماره سفارش` = as.character(`شماره سفارش`)) %>%
      group_by(`شماره سفارش`) %>%
      summarise(
        مقدار_حواله = sum(`مقدار به واحد اصلی`, na.rm = TRUE),
        .groups = "drop"
      )
    
    # ادغام سفارش و حواله
    df <- left_join(df_sefarsh, df_havale, by = "شماره سفارش") %>%
      mutate(
        مقدار_حواله = replace_na(مقدار_حواله, 0),
        درصد_تحقق = ifelse(کل_سفارش == 0, 0, round(100 * مقدار_حواله / کل_سفارش, 1))
      )
    
    # محاسبه مقادیر خلاصه
    total_orders <- sum(df$کل_سفارش, na.rm = TRUE)
    total_havale <- sum(df$مقدار_حواله, na.rm = TRUE)
    mean_percent <- round(mean(df$درصد_تحقق, na.rm = TRUE), 1)
    low_count <- sum(df$درصد_تحقق < 70, na.rm = TRUE)
    acceptable_count <- sum(df$درصد_تحقق >= 70 & df$درصد_تحقق <= 100, na.rm = TRUE)
    high_count <- sum(df$درصد_تحقق > 100, na.rm = TRUE) 
     
    HTML(paste0(
      '<div style="direction: rtl; text-align: right; font-family: Tahoma, sans-serif; padding: 10px;">',
      '<table style="width:100%; border-collapse: collapse;">',
      '<tr><td style="padding: 8px; border: 1px solid #ddd;">📦 کل سفارش‌ها:</td><td style="padding: 8px; border: 1px solid #ddd;">', format(total_orders, big.mark = ","), '</td></tr>',
      '<tr><td style="padding: 8px; border: 1px solid #ddd;">🚚 کل حواله شده:</td><td style="padding: 8px; border: 1px solid #ddd;">', format(total_havale, big.mark = ","), '</td></tr>',
      '<tr><td style="padding: 8px; border: 1px solid #ddd;">📊 میانگین درصد تحقق:</td><td style="padding: 8px; border: 1px solid #ddd;">', paste0(mean_percent, "٪"), '</td></tr>',
      '<tr><td style="padding: 8px; border: 1px solid #ddd;">⚠️ تعداد سفارش‌های کمتر از ۷۰٪:</td><td style="padding: 8px; border: 1px solid #ddd;">', low_count, '</td></tr>',
      '<tr><td style="padding: 8px; border: 1px solid #ddd;">✅ تعداد سفارش‌های بین ۷۰٪ تا ۱۰۰٪:</td><td style="padding: 8px; border: 1px solid #ddd;">', acceptable_count, '</td></tr>',
      '<tr><td style="padding: 8px; border: 1px solid #ddd;">❗ تعداد سفارش‌های بیشتر از ۱۰۰٪:</td><td style="padding: 8px; border: 1px solid #ddd;">', high_count, '</td></tr>',
      '</table>',
      '</div>'
    ))
    
  })
  
  output$order_summary <- DT::renderDataTable({
    req(input$search_btn)
    req(input$order_search)
    
    all_data <- cleaned_data()
    order_number <- input$order_search
    
    # گرفتن نام لیدر و مشتری (اولین مقدار، یا "-" اگر موجود نبود)
    df_kol <- all_data[["kolsefarsh"]]
    df_kol_filtered <- df_kol[df_kol$`شماره سفارش` == order_number, ]
    
    leader_name <- if("نام لیدر" %in% colnames(df_kol_filtered) && length(unique(df_kol_filtered$`نام لیدر`)) > 0) {
      unique(df_kol_filtered$`نام لیدر`)[1]
    } else {
      "-"
    }
    
    customer_name <- if("نام مشتری" %in% colnames(df_kol_filtered) && length(unique(df_kol_filtered$`نام مشتری`)) > 0) {
      unique(df_kol_filtered$`نام مشتری`)[1]
    } else {
      "-"
    }
    
    sheet_order <- c("kolsefarsh", "dekor", "bastebandi", "Rsidmvqt", "Havalefrosh")
    
    value_columns <- list(
      dekor        = "مقدار اجرا",
      bastebandi   = "آمار",
      Rsidmvqt     = "مقدار رسید موقت به واحد اصلی",
      Havalefrosh  = "مقدار به واحد اصلی",
      kolsefarsh   = "مقدار سفارش به عدد"
    )
    
    date_columns <- list(
      dekor        = "تاریخ",
      bastebandi   = "تاریخ",
      Rsidmvqt     = "تاریخ رسید موقت",
      Havalefrosh  = "تاریخ سند",
      kolsefarsh   = "تاریخ ثبت سفارش"
    )
    
    summary_table <- lapply(sheet_order, function(sheet_name) {
      value_col <- value_columns[[sheet_name]]
      date_col <- date_columns[[sheet_name]]
      
      if (!sheet_name %in% names(all_data)) {
        return(data.frame(شیت = sheet_name, مقدار_کل = NA_real_, تاریخ_شروع = NA, تاریخ_پایان = NA, مدت_توقف_روز = NA_integer_))
      }
      
      df <- all_data[[sheet_name]]
      if (!"شماره سفارش" %in% colnames(df)) {
        return(data.frame(شیت = sheet_name, مقدار_کل = NA_real_, تاریخ_شروع = NA, تاریخ_پایان = NA, مدت_توقف_روز = NA_integer_))
      }
      
      df_filtered <- df[df$`شماره سفارش` == order_number, ]
      
      total_value <- if (value_col %in% colnames(df_filtered)) {
        sum(df_filtered[[value_col]], na.rm = TRUE)
      } else NA_real_
      
      if (date_col %in% colnames(df_filtered)) {
        dates <- lubridate::ymd(df_filtered[[date_col]])
        date_min <- min(dates, na.rm = TRUE)
        date_max <- max(dates, na.rm = TRUE)
        date_diff <- as.integer(difftime(date_max, date_min, units = "days"))
      } else {
        date_min <- NA
        date_max <- NA
        date_diff <- NA_integer_
      }
      
      data.frame(
        شیت = sheet_name,
        مقدار_کل = total_value,
        تاریخ_شروع = as.character(date_min),
        تاریخ_پایان = as.character(date_max),
        مدت_توقف_روز = date_diff
      )
    })
    
    final_df <- do.call(rbind, summary_table)
    
    # محاسبه مدت زمان کلی تحویل سفارش
    # تاریخ شروع = اولین تاریخ ثبت سفارش در kolsefarsh
    kol_dates <- final_df[final_df$شیت == "kolsefarsh", c("تاریخ_شروع", "تاریخ_پایان")]
    havale_dates <- final_df[final_df$شیت == "Havalefrosh", c("تاریخ_شروع", "تاریخ_پایان")]
    
    start_date <- as.Date(kol_dates$تاریخ_شروع)
    end_date <- as.Date(havale_dates$تاریخ_پایان)
    
    total_duration <- if (!is.na(start_date) && !is.na(end_date)) {
      as.integer(difftime(end_date, start_date, units = "days"))
    } else {
      NA_integer_
    }
    
    # اضافه کردن ردیف کل زمان تحویل سفارش
    final_df <- rbind(final_df,
                      data.frame(
                        شیت = "کل زمان تحویل سفارش (روز)",
                        مقدار_کل = NA_real_,
                        تاریخ_شروع = as.character(start_date),
                        تاریخ_پایان = as.character(end_date),
                        مدت_توقف_روز = total_duration
                      ))
    
    # ساختن caption با استایل rtl و span برای نام ها
    caption_text <- htmltools::tags$caption(
      style = 'caption-side: top; text-align: center; font-weight: bold; font-size: 16px; direction: rtl;',
      htmltools::tags$span("شماره سفارش: ", style = "display:inline-block; margin-left:10px;"),
      htmltools::tags$span(order_number, style = "display:inline-block; margin-left:20px; color: #1a237e; font-weight:bold;"),
      htmltools::tags$span("لیدر: ", style = "display:inline-block; margin-left:10px;"),
      htmltools::tags$span(leader_name, style = "display:inline-block; margin-left:20px; color: #0d47a1; font-weight:bold;"),
      htmltools::tags$span("مشتری: ", style = "display:inline-block; margin-left:10px;"),
      htmltools::tags$span(customer_name, style = "display:inline-block; margin-left:20px; color: #0d47a1; font-weight:bold;")
    )
    
    DT::datatable(
      final_df,
      rownames = FALSE,
      options = list(
        dom = 't',
        ordering = FALSE,
        scrollX = TRUE,
        columnDefs = list(list(className = 'dt-center', targets = "_all"))
      ),
      class = 'cell-border stripe hover',
      caption = caption_text
    )
  })
  
  
  
  output$item_summary_2 <- DT::renderDataTable({
    req(input$search_btn)
    req(input$order_search)
    
    all_data <- cleaned_data()
    order_number <- input$order_search
    
    df_kol <- all_data[["kolsefarsh"]]
    df_havale <- all_data[["Havalefrosh"]]
    
    kol_filtered <- df_kol[df_kol$`شماره سفارش` == order_number, c("نام محصول", "مقدار سفارش به عدد")]
    havale_filtered <- df_havale[df_havale$`شماره سفارش` == order_number, c("نام کالا", "مقدار به واحد اصلی")]
    
    library(dplyr)
    
    kol_summary <- kol_filtered %>%
      group_by(`نام محصول`) %>%
      summarise(مقدار_سفارش = sum(`مقدار سفارش به عدد`, na.rm = TRUE), .groups = "drop")
    
    havale_summary <- havale_filtered %>%
      group_by(`نام کالا`) %>%
      summarise(مقدار_حواله = sum(`مقدار به واحد اصلی`, na.rm = TRUE), .groups = "drop")
    
    kol_names <- kol_summary$`نام محصول`
    kol_qtys <- kol_summary$مقدار_سفارش
    
    havale_names <- havale_summary$`نام کالا`
    havale_qtys <- havale_summary$مقدار_حواله
    
    max_rows <- max(length(kol_names), length(havale_names))
    
    if(length(kol_names) < max_rows) {
      kol_names <- c(kol_names, rep(NA, max_rows - length(kol_names)))
      kol_qtys <- c(kol_qtys, rep(NA, max_rows - length(kol_qtys)))
    }
    
    if(length(havale_names) < max_rows) {
      havale_names <- c(havale_names, rep(NA, max_rows - length(havale_names)))
      havale_qtys <- c(havale_qtys, rep(NA, max_rows - length(havale_qtys)))
    }
    
    final_df <- data.frame(
      "نام محصول (kolsefarsh)" = kol_names,
      "مقدار سفارش به عدد" = kol_qtys,
      "نام کالا (Havalefrosh)" = havale_names,
      "مقدار به واحد اصلی" = havale_qtys,
      stringsAsFactors = FALSE
    )
    
    total_row <- data.frame(
      "نام محصول (kolsefarsh)" = "جمع کل",
      "مقدار سفارش به عدد" = sum(kol_qtys, na.rm = TRUE),
      "نام کالا (Havalefrosh)" = "جمع کل",
      "مقدار به واحد اصلی" = sum(havale_qtys, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
    
    final_df <- rbind(final_df, total_row)
    
    # عنوان زیبا با استایل فارسی و شماره سفارش
    caption_text <- htmltools::tags$caption(
      style = 'caption-side: top; text-align: center; font-weight: bold; font-size: 16px; direction: rtl; margin-bottom: 10px;',
      paste0("مقایسه سفارش کالاها برای شماره سفارش: ", order_number)
    )
    
    DT::datatable(
      final_df,
      rownames = FALSE,
      options = list(
        dom = 't',                 # فقط جدول
        ordering = FALSE,          # غیرفعال‌سازی مرتب‌سازی
        scrollX = TRUE,            # فعال‌سازی اسکرول افقی برای جدول‌های عریض
        pageLength = 10,
        columnDefs = list(list(className = 'dt-center', targets = "_all"))
      ),
      class = 'cell-border stripe hover',
      caption = caption_text
    )
  })

  
  
  output$order_summary_item <- DT::renderDataTable({
    req(input$search_btn)
    req(input$order_search)
    
    all_data <- cleaned_data()
    order_number <- input$order_search
    
    # گرفتن داده‌ها از دو شیت
    df_kol <- all_data[["kolsefarsh"]]
    df_havale <- all_data[["Havalefrosh"]]
    
    # فیلتر کردن بر اساس شماره سفارش
    kol_filtered <- df_kol[df_kol$`شماره سفارش` == order_number, c("نام محصول")]
    havale_filtered <- df_havale[df_havale$`شماره سفارش` == order_number, c("نام کالا")]
    
    # اگر تعداد ردیف‌ها متفاوت بود، به اندازه بزرگ‌ترینشون NA اضافه کن
    max_rows <- max(nrow(kol_filtered), nrow(havale_filtered))
    
    kol_names <- if(nrow(kol_filtered) < max_rows) {
      c(kol_filtered$`نام محصول`, rep(NA, max_rows - nrow(kol_filtered)))
    } else {
      kol_filtered$`نام محصول`
    }
    
    havale_names <- if(nrow(havale_filtered) < max_rows) {
      c(havale_filtered$`نام کالا`, rep(NA, max_rows - nrow(havale_filtered)))
    } else {
      havale_filtered$`نام کالا`
    }
    
    # ساخت دیتافریم نهایی
    final_df <- data.frame(
      "نام محصول (kolsefarsh)" = kol_names,
      "نام کالا (Havalefrosh)" = havale_names,
      stringsAsFactors = FALSE
    )
    
    # نمایش جدول
    DT::datatable(final_df, options = list(pageLength = 10), 
                  caption = "نام محصولات و کالاها در دو شیت مختلف برای شماره سفارش")
  })
  
  output$sefarsh_vs_item <- renderPlotly({
    df <- filtered_data()
    
    # بررسی وجود ستون‌های مورد نیاز
    req("نام محصول" %in% names(df), "مقدار سفارش به عدد" %in% names(df))
    
    # خلاصه‌سازی داده‌ها بر اساس نام محصول
    df_summary <- df %>%
      group_by(`نام محصول`) %>%
      summarise(
        مقدار_اجرا = sum(`مقدار سفارش به عدد`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(desc(مقدار_اجرا))
    
    # تنظیم سطح‌های فاکتور برای نمایش مرتب‌شده روی محور x
    df_summary$`نام محصول` <- factor(df_summary$`نام محصول`, levels = df_summary$`نام محصول`)
    
    # اضافه کردن برچسب مقدار روی هر ستون
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`نام محصول`[i]),
        y = df_summary$مقدار_اجرا[i],
        text = scales::comma(df_summary$مقدار_اجرا[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 10),
        textangle = 0,
        xanchor = "center",
        yanchor = "bottom"
      )
    })
    
    # ترسیم نمودار ستونی
    plot_ly(
      df_summary,
      x = ~`نام محصول`,
      y = ~مقدار_اجرا,
      type = 'bar',
      name = 'مقدار سفارش',
      marker = list(color = 'steelblue')
    ) %>%
      layout(
        title = "مقدار سفارش به تفکیک نام محصول",
        xaxis = list(title = "نام محصول", tickangle = 45),
        yaxis = list(title = "مقدار سفارش"),
        legend = list(x = 0.1, y = 1),
        annotations = annotations
      )
  })
  output$sell_vs_customer <- renderPlotly({
    df <- filtered_data()
    
    # بررسی وجود ستون‌های مورد نیاز
    req("نام مشتری" %in% names(df), "مقدار سفارش به عدد" %in% names(df))
    
    # خلاصه‌سازی داده‌ها بر اساس نام محصول
    df_summary <- df %>%
      group_by(`نام مشتری`) %>%
      summarise(
        مقدار_اجرا = sum(`مقدار سفارش به عدد`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(desc(مقدار_اجرا))
    
    # تنظیم سطح‌های فاکتور برای نمایش مرتب‌شده روی محور x
    df_summary$`نام مشتری` <- factor(df_summary$`نام مشتری`, levels = df_summary$`نام مشتری`)
    
    # اضافه کردن برچسب مقدار روی هر ستون
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`نام مشتری`[i]),
        y = df_summary$مقدار_اجرا[i],
        text = scales::comma(df_summary$مقدار_اجرا[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 10),
        textangle = 0,
        xanchor = "center",
        yanchor = "bottom"
      )
    })
    
    # ترسیم نمودار ستونی
    plot_ly(
      df_summary,
      x = ~`نام مشتری`,
      y = ~مقدار_اجرا,
      type = 'bar',
      name = 'مقدار سفارش',
      marker = list(color = 'steelblue')
    ) %>%
      layout(
        title = "مقدار سفارش به تفکیک نام محصول",
        xaxis = list(title = "نام مشتری", tickangle = 45),
        yaxis = list(title = "مقدار سفارش"),
        legend = list(x = 0.1, y = 1),
        annotations = annotations
      )
  })
  library(tidyr)
  library(dplyr)
  library(plotly)
  
  output$time_series_sell <- renderPlotly({
    data_all <- cleaned_data()
    req(data_all[["kolsefarsh"]], data_all[["Havalefrosh"]], data_all[["Rsidmvqt"]])
    
    # آماده‌سازی دیتافریم‌ها با تاریخ مناسب و تبدیل شماره سفارش به کاراکتر
    df_kolsefarsh <- data_all[["kolsefarsh"]] %>%
      mutate(`تاریخ ثبت سفارش` = as.Date(`تاریخ ثبت سفارش`),
             `شماره سفارش` = as.character(`شماره سفارش`))
    
    df_Havalefrosh <- data_all[["Havalefrosh"]] %>%
      mutate(`تاریخ سند` = as.Date(`تاریخ سند`),
             `شماره سفارش` = as.character(`شماره سفارش`))
    
    df_Rsidmvqt <- data_all[["Rsidmvqt"]] %>%
      mutate(`تاریخ رسید موقت` = as.Date(`تاریخ رسید موقت`),
             `شماره سفارش` = as.character(`شماره سفارش`))
    
    # فیلتر بر اساس تاریخ ورودی
    if (!is.null(input$date_filter)) {
      start_date <- as.Date(input$date_filter[1])
      end_date <- as.Date(input$date_filter[2])
      
      df_kolsefarsh <- df_kolsefarsh %>%
        filter(`تاریخ ثبت سفارش` >= start_date & `تاریخ ثبت سفارش` <= end_date)
      
      df_Havalefrosh <- df_Havalefrosh %>%
        filter(`تاریخ سند` >= start_date & `تاریخ سند` <= end_date)
      
      df_Rsidmvqt <- df_Rsidmvqt %>%
        filter(`تاریخ رسید موقت` >= start_date & `تاریخ رسید موقت` <= end_date)
    }
    
    # خلاصه‌سازی مقادیر
    kolsefarsh_summary <- df_kolsefarsh %>%
      group_by(`شماره سفارش`) %>%
      summarise(سفارش = sum(`مقدار سفارش به عدد`, na.rm = TRUE))
    
    havalefrosh_summary <- df_Havalefrosh %>%
      group_by(`شماره سفارش`) %>%
      summarise(حواله = sum(`مقدار به واحد اصلی`, na.rm = TRUE))
    
    rsidmvqt_summary <- df_Rsidmvqt %>%
      group_by(`شماره سفارش`) %>%
      summarise(رسید = sum(`مقدار رسید موقت به واحد اصلی`, na.rm = TRUE))
    
    # ادغام همه داده‌ها
    final_df <- full_join(kolsefarsh_summary, havalefrosh_summary, by = "شماره سفارش") %>%
      full_join(rsidmvqt_summary, by = "شماره سفارش") %>%
      replace_na(list(سفارش = 0, حواله = 0, رسید = 0))
    
    # تبدیل به فرمت long
    long_df <- final_df %>%
      pivot_longer(cols = c("سفارش", "حواله", "رسید"),
                   names_to = "نوع",
                   values_to = "مقدار")
    
    # رسم نمودار خطی
    plot_ly(long_df, x = ~`شماره سفارش`, y = ~مقدار, color = ~نوع, type = 'scatter', mode = 'lines+markers') %>%
      layout(
        title = "مقایسه سفارش، حواله و رسید موقت برای همه سفارش‌ها",
        xaxis = list(title = "شماره سفارش", tickangle = -45),
        yaxis = list(title = "مقدار"),
        legend = list(x = 0.05, y = 0.95)
      )
  })
  output$sefarsh_vs_leader <- renderPlotly({
    df <- filtered_data()
    
    req("نام لیدر" %in% names(df))
    req("مقدار سفارش به عدد" %in% names(df))
    
    df_summary <- df %>%
      group_by(`نام لیدر`) %>%
      summarise(
        مقدار_سفارش = sum(`مقدار سفارش به عدد`, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(desc(مقدار_سفارش))
    
    df_summary$`نام لیدر` <- factor(df_summary$`نام لیدر`, levels = df_summary$`نام لیدر`)
    
    annotations <- lapply(1:nrow(df_summary), function(i) {
      list(
        x = as.character(df_summary$`نام لیدر`[i]),
        y = df_summary$مقدار_سفارش[i],
        text = scales::comma(df_summary$مقدار_سفارش[i]),
        xref = "x",
        yref = "y",
        showarrow = FALSE,
        font = list(color = "black", size = 10),
        xanchor = "center",
        yanchor = "bottom"
      )
    })
    
    plot_ly(df_summary, x = ~`نام لیدر`, y = ~مقدار_سفارش, type = 'bar') %>%
      layout(
        title = "مقدار سفارش به تفکیک نام لیدر",
        xaxis = list(title = "نام لیدر", tickangle = -45),
        yaxis = list(title = "مقدار سفارش"),
        annotations = annotations
      )
  })
  
}
shinyApp(ui, server)



