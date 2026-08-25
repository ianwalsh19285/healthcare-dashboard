library(arrow)
library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)
library(usmap)
library(usmapdata)
library(RColorBrewer)
library(scales)
library(DT)
library(plotly)
library(networkD3)
library(htmlwidgets)
library(viridis)
library(fresh)

# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

data_dir <- "Data"
logo_path <- "logo.png"

# -----------------------------------------------------------------------------
# Theme and helpers
# -----------------------------------------------------------------------------

app_theme <- create_theme(
  adminlte_color(
    light_blue = "#96B5F3",
    green = "#78c2ad",
    teal = "#56cc9d",
    aqua = "#6cc3d5",
    yellow = "#ffce67",
    red = "#ff7851"
  ),
  adminlte_sidebar(
    dark_bg = "#78c2ad",
    dark_color = "#ffffff",
    dark_submenu_bg = "#67b09a"
  ),
  adminlte_global(
    content_bg = "#f9f9f9",
    box_bg = "#ffffff",
    info_box_bg = "#ffffff"
  )
)

app_css <- "
.sidebar-filters {
  margin: 15px;
  padding: 15px;
  background: #FAFAFA;
  border-radius: 8px;
  border: 1px solid #EBEDF2;
}
.sidebar-filters .control-label,
.sidebar-filters .checkbox {
  color: #2E2C2C;
}
.sidebar-filters .filter-section-title {
  margin-top: 1px;
  margin-bottom: 10px;
  color: #000000;
  font-weight: 600;
  text-align: center;
}
"

read_summary <- function(name) readRDS(file.path(data_dir, name))

format_number <- function(x) {
  if (is.na(x)) return("0")
  if (x >= 1000000) {
    paste0(round(x / 1000000, 1), "M")
  } else if (x >= 1000) {
    paste0(round(x / 1000, 1), "K")
  } else {
    as.character(round(x))
  }
}

empty_plot <- function(label = "No data") {
  ggplot() + annotate("text", x = 1, y = 1, label = label) + theme_void()
}

filter_demo <- function(df, input) {
  df %>%
    filter(
      BENE_SEX_IDENT_CD %in% input$sex,
      BENE_RACE_CD %in% input$race
    )
}

filter_demo_time <- function(df, input, date_col = "mon_yr") {
  df %>%
    filter(
      .data[[date_col]] >= input$time_months[1],
      .data[[date_col]] <= input$time_months[2],
      BENE_SEX_IDENT_CD %in% input$sex,
      BENE_RACE_CD %in% input$race
    )
}

# -----------------------------------------------------------------------------
# Data
# -----------------------------------------------------------------------------

summary_visits <- read_summary("summary_visits.rds")
bene_dems <- read_summary("bene_dems_summary.rds")
urgent_month <- read_summary("urgent_month_summary.rds")
urgent_dow <- read_summary("urgent_dow_summary.rds")
urgent_state <- read_summary("urgent_state_summary.rds")
urgent_cpt <- read_summary("urgent_cpt_summary.rds")
med_type <- read_summary("med_type_summary.rds")
med_state <- read_summary("med_state_summary.rds")
med_ndc <- read_summary("med_ndc_summary.rds")
delivery_counts <- read_summary("delivery_counts_summary.rds")
delivery_scatter <- read_summary("delivery_scatter_summary.rds")
delivery_conditions <- read_summary("delivery_conditions_summary.rds")
cardiac_hmo <- read_summary("cardiac_hmo_summary.rds")
cardiac_daily <- read_summary("cardiac_daily_summary.rds")
cardiac_comorbidity <- read_summary("cardiac_comorbidity_summary.rds")
mh_sankey <- read_summary("mh_sankey_summary.rds")
mh_year <- read_summary("mh_year_summary.rds")
mh_month <- read_summary("mh_month_summary.rds")

# -----------------------------------------------------------------------------
# UI
# -----------------------------------------------------------------------------

header <- dashboardHeader(title = "Evergreen Health Clinic", titleWidth = 300)

sidebar <- dashboardSidebar(
  width = 300,
  sidebarMenu(
    id = "pages",
    menuItem("Summary", tabName = "Summary", selected = TRUE),
    menuItem("Urgent & Emergency Care", tabName = "Urgent"),
    menuItem("Medications", tabName = "Medications"),
    menuItem("Deliveries", tabName = "Deliveries"),
    menuItem("Cardiac Events", tabName = "Events"),
    menuItem("Mental Health Care", tabName = "Mental")
  ),
  div(
    class = "sidebar-filters",
    tags$h4("FILTERS", class = "filter-section-title"),
    sliderInput(
      "time_months",
      label = "Months to View:",
      min = as.Date("2007-11-01"),
      max = as.Date("2010-12-31"),
      value = c(as.Date("2007-11-01"), as.Date("2010-12-01")),
      timeFormat = "%m-%Y"
    ),
    checkboxGroupInput(
      "sex",
      label = "Select Sex of Patients to Include:",
      choices = c("Male", "Female"),
      selected = c("Male", "Female")
    ),
    checkboxGroupInput(
      "race",
      label = "Select Race/Ethnicity of Patients to Include:",
      choices = c("White", "Black", "Hispanic", "Others"),
      selected = c("White", "Black", "Hispanic", "Others")
    )
  )
)

body <- dashboardBody(
  tags$head(tags$style(HTML(app_css))),
  tabItems(
    tabItem(
      tabName = "Summary",
      fluidRow(
        box(
          title = "Dashboard Purpose",
          width = 6,
          p("The purpose of this dashboard is allow clinical teams interested in purchasing customized dashboard services to see the breadth and complexity of visualizations that could guide clinical staff in immediate decision making and future planning when the dashboard is customized to their specific data and clinical needs. For this reason, the product focuses on variation of visualizations, rather than using continuity as a tool, to demonstrate a wide range of possibilities. This is also why synthetic data was selected to prioritize large populations over plausibility of data to demostrate the tools ability to vizualize a realistic sized patient population.")
        ),
        box(width = 6, img(src = logo_path, width = "100%"))
      ),
      fluidRow(
        box(
          title = "About the Data",
          width = 6,
          p("This dashboard is populated with Center for Medicaid & Medicare's SynPUF Synthetic Patient data. This data is a large, synthetic patient population showing 3 consecutive years of beneficiary data. Keeping the synthetic nature of this data in mind, analytic results, even when descriptive in nature, should not be considered reflective of plauisble estimates.")
        ),
        box(width = 3, valueBoxOutput("total_inpatient_visits", width = "100%")),
        box(width = 3, valueBoxOutput("total_outpatient_visits", width = "100%"))
      ),
      fluidRow(
        box(title = "Glossary", width = 12,
            tags$dl(
              tags$dt("CPT Code"),
              tags$dd("Current Procedural Terminology (CPT) codes are the system of codes used by medical professionals to classify procedures, and can be used to find similar procedures within or across patients.")
            ),
            tags$dl(
              tags$dt("NDC"),
              tags$dd("National Drug Codes (NDCs) are a system of codes assigned to every drug product in the US, and are maintained by the US Food and Drug Administration (FDA). Each NDC code is 10-11 digits and is unique for each combination of labeler, product, and package of a drug.")
            )
        )
      )
    ),
    tabItem(
      tabName = "Urgent",
      fluidRow(
        box(title = "Urgent and Emergency Care Visits by Month", width = 12, plotOutput("urgent_plot1")),
        box(title = "Urgent and Emergency Care Visits by Day of Week", width = 12, plotOutput("urgent_plot3")),
        box(title = "Urgent and Emergency Care Visits by State", width = 12, plotlyOutput("urgent_plot2")),
        box(
          title = "Search for CPT Code Occurrences in Emergency or Urgent Care Visits",
          width = 12,
          textInput("search_cpt", label = "Search CPT Code:", placeholder = "85610"),
          actionButton("search_cpt_button", "Search"),
          br(),
          DTOutput("urgent_table1")
        )
      )
    ),
    tabItem(
      tabName = "Medications",
      fluidRow(
        box(title = "Total Days Supply of Medications Dispensed by Medication Type", width = 12, plotOutput("med_plot1")),
        box(title = "Number of Medications Dispense Events by State", width = 12, plotlyOutput("med_plot2")),
        box(
          title = "Top NDCs by Quantity Dispensed",
          width = 12,
          fluidRow(
            column(
              width = 2,
              checkboxGroupInput(
                "med_type",
                label = "Select Medication Type(s):",
                choices = c("Antibiotics", "GLP", "SSRI", "Stimulant"),
                selected = c("Antibiotics", "GLP", "SSRI", "Stimulant")
              )
            ),
            column(width = 10, DTOutput("med_table1"))
          )
        )
      )
    ),
    tabItem(
      tabName = "Deliveries",
      fluidRow(
        box(title = "Types of Pregnancy Outcomes", width = 6, plotOutput("delivery_plot1")),
        box(title = "Proportion of Live Births with Chronic Conditions", width = 6, plotOutput("delivery_plot3")),
        box(title = "Maternal Age and Length of Stay by Gestational Age at Delivery Category", width = 12, plotOutput("delivery_plot2"))
      )
    ),
    tabItem(
      tabName = "Events",
      fluidRow(
        box(title = "Length of Stay for Inpatient Cardiac Events by HMO Coverage Months", width = 6, plotOutput("cardiac_plot1")),
        box(title = "Comorbidity Type and Count per Cardiac Event Claim", width = 6, plotlyOutput("cardiac_plot3")),
        box(title = "Daily Count of Inpatient and Outpatient Cardiac Events", width = 12, plotOutput("cardiac_plot2"))
      )
    ),
    tabItem(
      tabName = "Mental",
      fluidRow(
        box(
          title = "Beneficiary Depression Diagnosis Status Year to Year",
          width = 12,
          helpText("Note: This plot does not respond to the time slider filter."),
          sankeyNetworkOutput("mh_plot1")
        ),
        box(
          title = "Mental Health Visit Count by Year of Beneficiaries with Depression",
          width = 12,
          helpText("Note: This plot does not respond to the time slider filter."),
          plotOutput("mh_plot2")
        ),
        box(title = "Average Mental Health Visits Per Month", width = 12, plotOutput("mh_plot3"))
      )
    )
  )
)

ui <- dashboardPage(
  header,
  sidebar,
  body,
  use_theme(app_theme)
)

# -----------------------------------------------------------------------------
# Server
# -----------------------------------------------------------------------------

server <- function(input, output, session) {
  summary_visits_data <- reactive({
    summary_visits %>% filter(start_date >= input$time_months[1], start_date <= input$time_months[2])
  }) %>% bindCache(input$time_months)
  
  urgent_month_data <- reactive({
    filter_demo_time(urgent_month, input, "mon_yr")
  }) %>% bindCache(input$time_months, input$sex, input$race)
  
  urgent_dow_data <- reactive({
    filter_demo_time(urgent_dow, input, "start_date")
  }) %>% bindCache(input$time_months, input$sex, input$race)
  
  urgent_state_data <- reactive({
    filter_demo_time(urgent_state, input, "mon_yr") %>%
      group_by(fips, full, total_pop) %>%
      summarise(count_urg_er = sum(count_urg_er), .groups = "drop") %>%
      mutate(
        urg_er_rate = (count_urg_er / total_pop) * 100000,
        hover_text = paste("State:", full, "ER/Urgent Care Claims per 100,000:", round(urg_er_rate, 1))
      )
  }) %>% bindCache(input$time_months, input$sex, input$race)
  
  urgent_cpt_data <- reactive({
    filter_demo_time(urgent_cpt, input, "mon_yr")
  }) %>% bindCache(input$time_months, input$sex, input$race)
  
  med_type_data <- reactive({
    filter_demo_time(med_type, input, "SRVC_DATE") %>%
      group_by(med_type) %>%
      summarise(total_days = sum(total_days), .groups = "drop")
  }) %>% bindCache(input$time_months, input$sex, input$race)
  
  med_state_data <- reactive({
    filter_demo_time(med_state, input, "SRVC_DATE") %>%
      group_by(fips, full, total_pop) %>%
      summarise(count_med_events = sum(count_med_events), .groups = "drop") %>%
      mutate(
        med_rate = (count_med_events / total_pop) * 100000,
        hover_text = paste("State:", full, "Medication Dispense Events per 100,000:", round(med_rate, 1))
      )
  }) %>% bindCache(input$time_months, input$sex, input$race)
  
  med_ndc_data <- reactive({
    filter_demo_time(med_ndc, input, "SRVC_DATE") %>%
      filter(med_type %in% input$med_type) %>%
      group_by(PRODUCTNDC, med_type) %>%
      summarise(quant_disp = sum(quant_disp), .groups = "drop") %>%
      arrange(desc(quant_disp))
  }) %>% bindCache(input$time_months, input$sex, input$race, input$med_type)
  
  delivery_counts_data <- reactive({
    filter_demo_time(delivery_counts, input, "mon_yr") %>%
      group_by(type) %>%
      summarise(count = sum(count), .groups = "drop")
  }) %>% bindCache(input$time_months, input$sex, input$race)
  
  delivery_scatter_data <- reactive({
    filter_demo_time(delivery_scatter, input, "mon_yr")
  }) %>% bindCache(input$time_months, input$sex, input$race)
  
  delivery_conditions_data <- reactive({
    filter_demo_time(delivery_conditions, input, "mon_yr") %>%
      summarise(
        depression = sum(depression_n) / sum(total_n),
        diabetes = sum(diabetes_n) / sum(total_n)
      ) %>%
      tidyr::pivot_longer(cols = everything(), names_to = "condition", values_to = "prop") %>%
      mutate(condition = recode(condition, depression = "Depression", diabetes = "Diabetes"))
  }) %>% bindCache(input$time_months, input$sex, input$race)
  
  cardiac_hmo_data <- reactive({
    filter_demo_time(cardiac_hmo, input, "mon_yr") %>%
      group_by(BENE_HMO_CVRAGE_TOT_MONS) %>%
      summarise(
        avg_los = weighted.mean(avg_los, w = count, na.rm = TRUE),
        count = sum(count),
        .groups = "drop"
      ) %>%
      filter(!is.na(BENE_HMO_CVRAGE_TOT_MONS))
  }) %>% bindCache(input$time_months, input$sex, input$race)
  
  cardiac_daily_data <- reactive({
    filter_demo_time(cardiac_daily, input, "start_date")
  }) %>% bindCache(input$time_months, input$sex, input$race)
  
  cardiac_comorbidity_data <- reactive({
    filter_demo_time(cardiac_comorbidity, input, "mon_yr") %>%
      group_by(co_morb_cat, sum_com) %>%
      summarise(count = sum(count), .groups = "drop")
  }) %>% bindCache(input$time_months, input$sex, input$race)
  
  output$total_inpatient_visits <- renderValueBox({
    total <- summary_visits_data() %>%
      filter(event_type == "inpatient_events_n") %>%
      summarise(total = sum(n_events, na.rm = TRUE)) %>%
      pull(total)
    
    valueBox(format_number(total), "Total Inpatient Visits", icon = icon("bed"), color = "light-blue")
  })
  
  output$total_outpatient_visits <- renderValueBox({
    total <- summary_visits_data() %>%
      filter(event_type == "outpatient_events_n") %>%
      summarise(total = sum(n_events, na.rm = TRUE)) %>%
      pull(total)
    
    valueBox(format_number(total), "Total Outpatient Visits", icon = icon("hospital"), color = "navy")
  })
  
  output$summary_plot2 <- renderPlot({
    ggplot(bene_dems, aes(BENE_SEX_IDENT_CD, n, fill = BENE_SEX_IDENT_CD)) +
      geom_col() +
      scale_y_continuous(labels = label_comma()) +
      scale_fill_manual(values = c("Female" = "darkorchid4", "Male" = "lightgoldenrod4")) +
      labs(x = "Sex", y = "Number of Beneficiaries", subtitle = "Number of Total Beneficiaries by Sex") +
      theme_minimal() +
      theme(legend.position = "none")
  })
  
  output$summary_plot3 <- renderPlot({
    ggplot(bene_dems, aes(reorder(BENE_RACE_CD, n), n, fill = BENE_RACE_CD)) +
      geom_col() +
      scale_y_continuous(labels = label_comma()) +
      scale_fill_brewer(palette = "Dark2") +
      labs(x = "Race", y = "Number of Beneficiaries", subtitle = "Number of Total Beneficiaries by Race") +
      theme_minimal() +
      theme(legend.position = "none")
  })
  
  output$urgent_plot1 <- renderPlot({
    plot_df <- urgent_month_data() %>%
      group_by(urg_emer, mon_yr, outpatient_events_n) %>%
      summarise(vist_per_day = sum(vist_per_day), .groups = "drop") %>%
      mutate(prop_opt = vist_per_day / outpatient_events_n)
    
    if (nrow(plot_df) == 0) return(empty_plot())
    
    ggplot(plot_df, aes(x = mon_yr, y = prop_opt, fill = urg_emer)) +
      geom_col(position = "dodge") +
      labs(fill = "") +
      xlab("Month of Visit") +
      ylab("Percentage of Outpatient Visits") +
      scale_y_continuous(labels = scales::percent) +
      scale_fill_manual(values = c("Emergency Room Visit" = "darkred", "Urgent Care Visit" = "coral1"))
  })
  
  output$urgent_plot2 <- renderPlotly({
    plot_df <- urgent_state_data()
    if (nrow(plot_df) == 0) return(ggplotly(empty_plot()))
    
    p <- plot_usmap(data = plot_df, values = "urg_er_rate", color = "white") +
      aes(text = hover_text) +
      scale_fill_distiller(palette = "Oranges", direction = 1, name = "ER/Urgent Care Claims\n per 100,000 Patients") +
      theme(legend.position = "right")
    
    ggplotly(p, tooltip = "text")
  })
  
  output$urgent_plot3 <- renderPlot({
    plot_df <- urgent_dow_data() %>%
      group_by(dow, urg_emer) %>%
      summarise(visits = sum(visits), .groups = "drop")
    
    if (nrow(plot_df) == 0) return(empty_plot())
    
    ggplot(plot_df, aes(x = dow, y = visits, fill = urg_emer)) +
      geom_col(position = "dodge") +
      labs(fill = "") +
      xlab("Day of Week") +
      ylab("Number of Visits") +
      scale_fill_manual(values = c("Emergency Room Visit" = "darkred", "Urgent Care Visit" = "coral1"))
  })
  
  table_data <- eventReactive(input$search_cpt_button, {
    urgent_cpt_data() %>%
      filter(grepl(tolower(input$search_cpt), cpt_lower, fixed = TRUE)) %>%
      summarise(n = sum(n)) %>%
      pull(n)
  }, ignoreNULL = FALSE)
  
  output$urgent_table1 <- renderDT({
    value <- if (is.na(table_data()) || table_data() == 0) c("No", 0) else c("Yes", table_data())
    table_df <- data.frame(Labels = c("Is this Code Found in any visits?", "Number of Codes Found"), Value = value)
    datatable(table_df, rownames = FALSE, colnames = c("", ""), options = list(dom = "t"))
  })
  
  output$med_plot1 <- renderPlot({
    plot_df <- med_type_data()
    if (nrow(plot_df) == 0) return(empty_plot())
    
    ggplot(plot_df, aes(x = med_type, y = total_days, fill = med_type)) +
      geom_col() +
      xlab("Medication Type") +
      ylab("Total Days Supply Dispensed") +
      scale_fill_brewer(palette = "Set2", guide = "none") +
      scale_y_continuous(labels = label_comma())
  })
  
  output$med_plot2 <- renderPlotly({
    plot_df <- med_state_data()
    if (nrow(plot_df) == 0) return(ggplotly(empty_plot()))
    
    p <- plot_usmap(data = plot_df, values = "med_rate", color = "white") +
      aes(text = hover_text) +
      scale_fill_distiller(palette = "Greens", direction = 1, name = "Medication Dispense Events \nper 100,000 patients") +
      theme(legend.position = "right")
    
    ggplotly(p, tooltip = "text")
  })
  
  output$med_table1 <- renderDataTable({
    table_df <- med_ndc_data() %>%
      rename(
        NDC = PRODUCTNDC,
        `Medication Type` = med_type,
        `Quantity Dispensed` = quant_disp
      )
    
    if (nrow(table_df) == 0) return(datatable(data.frame(Message = "No Data"), options = list(dom = "t"), rownames = FALSE))
    datatable(table_df, options = list(pageLength = 10))
  })
  
  output$delivery_plot1 <- renderPlot({
    plot_df <- delivery_counts_data()
    if (nrow(plot_df) == 0) return(empty_plot())
    
    ggplot(plot_df, aes(x = count, y = type, fill = type)) +
      geom_col(width = 0.2) +
      geom_text(aes(label = count), vjust = -0.9, hjust = 0) +
      xlab("Number of Events") +
      ylab("") +
      theme_minimal() +
      scale_fill_manual(values = c("Live Births" = "darkseagreen4", "Abortions" = "deepskyblue2", "Ectopic Pregnancies" = "cornflowerblue"), guide = "none")
  })
  
  output$delivery_plot2 <- renderPlot({
    plot_df <- delivery_scatter_data()
    if (nrow(plot_df) == 0) return(empty_plot())
    
    ggplot(plot_df, aes(x = age_at_event, y = length_of_stay, color = ga_cat, shape = ga_cat)) +
      geom_point(alpha = 0.6, size = 2) +
      xlab("Age of Mother at Delivery (Years)") +
      ylab("Maternal Length of Stay (Days)") +
      theme_minimal() +
      scale_color_manual(values = c("Pre-term" = "yellowgreen", "Early Term" = "darkolivegreen4", "Full Term" = "darkolivegreen", "Late Term" = "aquamarine4", "Post-term" = "darkslategrey"), name = "Gestational Age Category") +
      scale_shape_manual(values = c("Pre-term" = 19, "Early Term" = 1, "Full Term" = 17, "Late Term" = 2, "Post-term" = 15), name = "Gestational Age Category")
  })
  
  output$delivery_plot3 <- renderPlot({
    plot_df <- delivery_conditions_data()
    if (nrow(plot_df) == 0) return(empty_plot())
    
    ggplot(plot_df, aes(x = condition, y = prop)) +
      geom_segment(aes(y = 0, yend = prop), color = "yellowgreen") +
      geom_point(color = "darkolivegreen", size = 4, alpha = 0.6) +
      ylim(0, 1) +
      coord_flip() +
      xlab("") +
      ylab("") +
      theme_minimal() +
      theme(panel.grid.major.y = element_blank(), panel.border = element_blank(), axis.ticks.y = element_blank())
  })
  
  output$cardiac_plot1 <- renderPlot({
    plot_df <- cardiac_hmo_data()
    if (nrow(plot_df) == 0) return(empty_plot())
    
    ggplot(plot_df, aes(x = BENE_HMO_CVRAGE_TOT_MONS, y = avg_los)) +
      geom_segment(aes(y = 0, yend = avg_los), color = "thistle3") +
      geom_point(color = "darkmagenta", size = 4, alpha = 0.6) +
      xlab("Number of Months of HMO Coverage") +
      ylab("Average Length of Stay in Hospital (Days)") +
      ylim(0, 10) +
      scale_x_continuous(breaks = 0:12, labels = as.character(0:12)) +
      coord_flip() +
      theme_minimal() +
      theme(panel.grid.major.y = element_blank(), panel.border = element_blank(), axis.ticks.y = element_blank())
  })
  
  output$cardiac_plot2 <- renderPlot({
    plot_df <- cardiac_daily_data()
    if (nrow(plot_df) == 0) return(empty_plot())
    
    ggplot(plot_df, aes(x = count, fill = type)) +
      geom_histogram(binwidth = 0.5, position = "stack", alpha = 0.8) +
      xlab("Number of Cardiac Event Visits Per Day") +
      ylab("Frequency") +
      scale_fill_manual(values = c("Inpatient" = "slateblue4", "Outpatient" = "darkolivegreen"), name = NULL) +
      theme_minimal()
  })
  
  output$cardiac_plot3 <- renderPlotly({
    plot_df <- cardiac_comorbidity_data()
    if (nrow(plot_df) == 0) return(ggplotly(empty_plot()))
    
    colors_card_t3 <- c(
      "No Comorbidities" = hcl(h = 67, c = 29, l = 90),
      "Chronic Heart Failure Only" = hcl(h = 298, c = 29, l = 85),
      "COPD Only" = hcl(h = 71, c = 29, l = 85),
      "Diabetes Only" = hcl(h = 135, c = 29, l = 85),
      "Ischemic Heart Disease Only" = hcl(h = 250, c = 29, l = 85),
      "CHF & COPD" = hcl(h = 298, c = 29, l = 74),
      "CHF & Diabetes" = hcl(h = 135, c = 29, l = 74),
      "CHF & Ischemic Heart Disease" = hcl(h = 20, c = 29, l = 74),
      "COPD & Diabetes" = hcl(h = 105, c = 29, l = 74),
      "COPD & Ischemic Heart Disease" = hcl(h = 161, c = 29, l = 74),
      "Diabetes & Ischemic Heart Disease" = hcl(h = 315, c = 29, l = 74),
      "CHF, COPD & Diabetes" = hcl(h = 315, c = 29, l = 50),
      "COPD, Diabetes & Ischemic Heart Disease" = hcl(h = 256, c = 29, l = 50),
      "CHF, Diabetes & Ischemic Heart Disease" = hcl(h = 119, c = 29, l = 50),
      "CHF, COPD & Ischemic Heart Disease" = hcl(h = 23, c = 29, l = 50),
      "All Comorbidities" = hcl(h = 307, c = 29, l = 25)
    )
    
    p <- ggplot(plot_df, aes(y = count, x = sum_com, fill = co_morb_cat, text = paste("Comorbidities:", co_morb_cat, "Number of Comorbidities:", sum_com, "Number of Claims:", count))) +
      geom_col(width = 0.2) +
      xlab("Number of Comorbidities") +
      ylab("Number of Claims") +
      scale_fill_manual(values = colors_card_t3, name = NULL) +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
  })
  
  output$mh_plot1 <- renderSankeyNetwork({
    plot_df <- filter_demo(mh_sankey, input)
    validate(need(nrow(plot_df) > 0, "No data"))
    
    links <- data.frame(
      source = plot_df$source,
      target = plot_df$target,
      value = plot_df$value,
      group = plot_df$group
    )
    
    nodes <- data.frame(
      name = c(
        "Depression Diagnosis (2008)",
        "No Depression Diagnosis (2008)",
        "Depression Diagnosis (2009)",
        "No Depression Diagnosis (2009)",
        "Depression Diagnosis (2010)",
        "No Depression Diagnosis (2010)"
      ),
      group = c("dep", "no_dep", "dep", "no_dep", "dep", "no_dep")
    )
    
    my_color2 <- 'd3.scaleOrdinal().domain(["dep", "no_dep", "dep_to_dep", "dep_to_no", "no_to_dep", "no_to_no"]).range(["#C0392B", "#2980B9", "#E74C3C", "#E8A0BF", "#8ad5d4", "#2471A3"])'
    
    p <- sankeyNetwork(
      Links = links,
      Nodes = nodes,
      Source = "source",
      Target = "target",
      Value = "value",
      NodeID = "name",
      NodeGroup = "group",
      LinkGroup = "group",
      colourScale = my_color2,
      fontSize = 14,
      nodeWidth = 30
    )
    
    onRender(p, '
      function(el) {
        d3.select(el).selectAll(".node text")
          .style("font-size", "12px")
          .style("font-family", "Arial")
          .style("font-weight", "bold")
          .style("fill", "#333333");
        d3.select(el).selectAll(".link").style("opacity", 0.4);
        d3.select(el).selectAll(".node rect").style("stroke", "none");
      }
    ')
  })
  
  output$mh_plot2 <- renderPlot({
    plot_df <- filter_demo(mh_year, input)
    if (nrow(plot_df) == 0) return(empty_plot())
    
    ggplot(plot_df, aes(x = factor(year), y = mh_count)) +
      geom_point(aes(color = prop_mh_any, size = count)) +
      xlab("Beneficiary Year") +
      ylab("Number of Mental Health Encounters") +
      scale_color_viridis(option = "rocket", direction = -1, begin = 0.15, end = 0.95, labels = scales::percent_format(accuracy = 0.1), name = "% of patients with depression \n getting any mental health care") +
      scale_size_continuous(range = c(3, 6), name = "Number of patients") +
      theme_minimal()
  })
  
  output$mh_plot3 <- renderPlot({
    plot_df <- filter_demo_time(mh_month, input, "mon_yr") %>%
      group_by(mon) %>%
      summarise(avg = mean(avg, na.rm = TRUE), .groups = "drop") %>%
      mutate(mon = factor(mon, levels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")))
    
    if (nrow(plot_df) == 0) return(empty_plot())
    
    palette <- colorRampPalette(brewer.pal(9, "Blues")[3:9])(12)
    names(palette) <- levels(plot_df$mon)
    
    ggplot(plot_df, aes(x = mon, y = avg, fill = mon)) +
      geom_col() +
      xlab("") +
      ylab("Average Number of Monthly Encounters") +
      scale_fill_manual(values = palette, guide = "none") +
      theme_minimal()
  })
}

shinyApp(ui = ui, server = server)
