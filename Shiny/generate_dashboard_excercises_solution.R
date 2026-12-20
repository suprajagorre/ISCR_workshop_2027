# ==============================================================================
# generate_all_solutions.R
# Creates 11 standalone Shiny dashboard solution scripts in:
#   ~/ISCR_SZIH/dashboard_handson_exercises
# ==============================================================================

target_dir <- path.expand("~/dashboard_handson_exercises")

if (!dir.exists(target_dir)) {
  dir.create(target_dir, recursive = TRUE)
}

solutions <- list(
  
  "01_step_solution.R" = r"---(
# ==============================================================================
# Step 1 Solution: Empty Dashboard Skeleton
# What was solved:
#   1. Defined header, sidebar, and body using dashboardHeader(),
#      dashboardSidebar(), and dashboardBody().
#   2. Combined them into `ui` with dashboardPage(header, sidebar, body).
#   3. Launched the app with shinyApp(ui = ui, server = server).
#   (Note: The exercise uses capitalized Header/Sidebar/Body; either works
#    as long as the names match inside dashboardPage().)
# ==============================================================================

library(shiny)
library(shinydashboard)

header <- dashboardHeader(title = "Events and vital signs")
sidebar <- dashboardSidebar()
body <- dashboardBody(
  h3("Welcome to the Clinical Dashboard"),
  p("We will add KPIs, plots, and tables using pharmaverseadam (adsl, adae, advs).")
)

ui <- dashboardPage(header, sidebar, body)
server <- function(input, output) {}

shinyApp(ui = ui, server = server)
)---",

  "02_step_solution.R" = r"---(
# ==============================================================================
# Step 2 Solution: 3 Static Overall KPI Cards (Output Only, No Reactivity)
# What was solved:
#   1. Added valueBoxOutput("kpi_events", width = 4) and
#      valueBoxOutput("kpi_arms", width = 4) to fluidRow().
#   2. Used renderValueBox() for output$kpi_events.
#   3. Filled in nrow(adae) and icon("notes-medical") for kpi_events.
#   4. Filled in n_distinct(adsl$ARM) for kpi_arms.
# ==============================================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(pharmaverseadam)

adsl <- pharmaverseadam::adsl
adae <- pharmaverseadam::adae |> mutate(ACTARM = as.factor(ACTARM))

header <- dashboardHeader(title = "Events and vital signs")
sidebar <- dashboardSidebar()
body <- dashboardBody(
  fluidRow(
    valueBoxOutput("kpi_subjects", width = 4),
    valueBoxOutput("kpi_events",   width = 4),
    valueBoxOutput("kpi_arms",     width = 4)
  )
)

ui <- dashboardPage(header, sidebar, body)
server <- function(input, output) {
  
  output$kpi_subjects <- renderValueBox({
    valueBox(n_distinct(adsl$USUBJID), "Total Subjects (ADSL)", icon = icon("users"), color = "blue")
  })
  output$kpi_events <- renderValueBox({
    valueBox(nrow(adae), "Total AE Events (ADAE)", icon = icon("notes-medical"), color = "red")
  })
  output$kpi_arms <- renderValueBox({
    valueBox(n_distinct(adsl$ARM), "Treatment Arms (ADSL)", icon = icon("layer-group"), color = "purple")
  })
}

shinyApp(ui = ui, server = server)
)---",

  "03_step_solution.R" = r"---(
# ==============================================================================
# Step 3 Solution: Adverse Events Plot (1 Input, 1 Output)
# What was solved:
#   1. Added sliderInput("top_n", "Number of event terms", min = 1, max = 10,
#      value = 8, step = 1) inside dashboardSidebar() to match input$top_n.
#   2. Wired output$event_plot in server to match plotOutput("event_plot") in UI.
# ==============================================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(pharmaverseadam)

 source("~/ISCR_workshop_2027/Shiny/functions.R")

adsl <- pharmaverseadam::adsl
adae <- pharmaverseadam::adae |> mutate(ACTARM = as.factor(ACTARM))

header <- dashboardHeader(title = "Events and vital signs")

sidebar <- dashboardSidebar(
  sliderInput("top_n", "Number of event terms", min = 1, max = 10, value = 8, step = 1)
)

body <- dashboardBody(
  fluidRow(
    valueBoxOutput("kpi_subjects", width = 4),
    valueBoxOutput("kpi_events",   width = 4),
    valueBoxOutput("kpi_arms",     width = 4)
  ),
  box(
    title = "Top Adverse Events", width = 12, status = "danger", solidHeader = TRUE,
    plotOutput("event_plot", height = "550px")
  )
)

ui <- dashboardPage(header, sidebar, body)

server <- function(input, output) {
  output$kpi_subjects <- renderValueBox({
    valueBox(n_distinct(adsl$USUBJID), "Total Subjects (ADSL)", icon = icon("users"), color = "blue")
  })
  output$kpi_events <- renderValueBox({
    valueBox(nrow(adae), "Total AE Events (ADAE)", icon = icon("notes-medical"), color = "red")
  })
  output$kpi_arms <- renderValueBox({
    valueBox(n_distinct(adsl$ARM), "Treatment Arms (ADSL)", icon = icon("layer-group"), color = "purple")
  })
  output$event_plot <- renderPlot({
    plot_top_events(adae, top_n = input$top_n)
  })
}

shinyApp(ui = ui, server = server)
)---",

  "04_step_solution.R" = r"---(
# ==============================================================================
# Step 4 Solution: Vital Signs Table (2 Inputs, 2 Outputs)
# What was solved:
#   1. Added selectInput("paramcd", "Vital sign (PARAMCD)", choices = param_choices,
#      selected = "DIABP") in dashboardSidebar() to match input$paramcd.
#   2. Added gt::gt_output("visit_table") inside the Vital Signs Summary box
#      to match output$visit_table in server.
# ==============================================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)
library(gt)
library(pharmaverseadam)

 source("~/ISCR_workshop_2027/Shiny/functions.R")
adsl <- pharmaverseadam::adsl
adae <- pharmaverseadam::adae |> mutate(ACTARM = as.factor(ACTARM))
advs <- pharmaverseadam::advs

param_choices <- advs |>
  filter(!is.na(PARAMCD), !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM)) |>
  distinct(PARAMCD) |>
  arrange(PARAMCD) |>
  pull(PARAMCD) |>
  as.character()

header <- dashboardHeader(title = "Events and vital signs")
sidebar <- dashboardSidebar(
  sliderInput("top_n", "Number of event terms", min = 1, max = 10, value = 8, step = 1),
  selectInput("paramcd", "Vital sign (PARAMCD)", choices = param_choices, selected = "DIABP")
)

body <- dashboardBody(
  fluidRow(
    valueBoxOutput("kpi_subjects", width = 4),
    valueBoxOutput("kpi_events",   width = 4),
    valueBoxOutput("kpi_arms",     width = 4)
  ),
  box(title = "Top Adverse Events", width = 12, status = "danger", solidHeader = TRUE,
      plotOutput("event_plot", height = "450px")),
  box(title = "Vital Signs Summary", width = 12, status = "primary", solidHeader = TRUE,
      gt::gt_output("visit_table"))
)

ui <- dashboardPage(header, sidebar, body)
server <- function(input, output) {
  output$kpi_subjects <- renderValueBox({ valueBox(n_distinct(adsl$USUBJID), "Total Subjects (ADSL)", icon = icon("users"), color = "blue") })
  output$kpi_events   <- renderValueBox({ valueBox(nrow(adae), "Total AE Events (ADAE)", icon = icon("notes-medical"), color = "red") })
  output$kpi_arms     <- renderValueBox({ valueBox(n_distinct(adsl$ARM), "Treatment Arms (ADSL)", icon = icon("layer-group"), color = "purple") })
  output$event_plot   <- renderPlot({ plot_top_events(adae, top_n = input$top_n) })
  output$visit_table  <- gt::render_gt({
    vitals <- advs |> filter(PARAMCD == .env$input$paramcd, !is.na(AVISITN), !is.na(AVISIT))
    ct_summarise(vitals, ARM, AVISIT, value_col = AVAL)$table
  })
}

shinyApp(ui = ui, server = server)
)---",

  "05_step_solution.R" = r"---(
# ==============================================================================
# Step 5 Solution: Separate Tabs for Adverse Events & Vital Signs
# What was solved:
#   1. Added menuItem("Vital Signs", tabName = "vitals", icon = icon("heartbeat"))
#      to sidebarMenu() to match the second tabItem().
#   2. Set tabName = "events" on the first tabItem() to match the Adverse Events
#      menuItem().
# ==============================================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)
library(gt)
library(pharmaverseadam)

 source("~/ISCR_workshop_2027/Shiny/functions.R")
adsl <- pharmaverseadam::adsl
adae <- pharmaverseadam::adae |> mutate(ACTARM = as.factor(ACTARM))
advs <- pharmaverseadam::advs
param_choices <- advs |> filter(!is.na(PARAMCD), !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM)) |> distinct(PARAMCD) |> arrange(PARAMCD) |> pull(PARAMCD) |> as.character()

header <- dashboardHeader(title = "Events and vital signs")
sidebar <- dashboardSidebar(
  sidebarMenu(
    menuItem("Adverse Events", tabName = "events", icon = icon("exclamation-triangle")),
    menuItem("Vital Signs",    tabName = "vitals", icon = icon("heartbeat"))
  ),
  sliderInput("top_n", "Number of event terms", min = 1, max = 10, value = 8, step = 1),
  selectInput("paramcd", "Vital sign (PARAMCD)", choices = param_choices, selected = "DIABP")
)
body <- dashboardBody(
  tabItems(
    tabItem(tabName = "events",
            fluidRow(valueBoxOutput("kpi_subjects", 4), valueBoxOutput("kpi_events", 4), valueBoxOutput("kpi_arms", 4)),
            box(title = "Top Adverse Events", width = 12, status = "danger", solidHeader = TRUE,
                plotOutput("event_plot", height = "550px"))),
    tabItem(tabName = "vitals",
            tabBox(title = "Vital Signs Analysis", width = 12,
                   tabPanel("Mean Plot",     plotOutput("visit_plot", height = "550px")),
                   tabPanel("Summary Table", gt::gt_output("visit_table"))))
  )
)

ui <- dashboardPage(header, sidebar, body)
server <- function(input, output) {
  output$kpi_subjects <- renderValueBox({ valueBox(n_distinct(adsl$USUBJID), "Total Subjects (ADSL)", icon = icon("users"), color = "blue") })
  output$kpi_events   <- renderValueBox({ valueBox(nrow(adae), "Total AE Events (ADAE)", icon = icon("notes-medical"), color = "red") })
  output$kpi_arms     <- renderValueBox({ valueBox(n_distinct(adsl$ARM), "Treatment Arms (ADSL)", icon = icon("layer-group"), color = "purple") })
  output$event_plot   <- renderPlot({ plot_top_events(adae, top_n = input$top_n) })
  output$visit_plot   <- renderPlot({
    vitals <- advs |> filter(PARAMCD == .env$input$paramcd, !is.na(AVISITN), !is.na(AVISIT))
    ct_summarise(vitals, ARM, AVISIT, value_col = AVAL)$plot
  })
  output$visit_table  <- gt::render_gt({
    vitals <- advs |> filter(PARAMCD == .env$input$paramcd, !is.na(AVISITN), !is.na(AVISIT))
    ct_summarise(vitals, ARM, AVISIT, value_col = AVAL)$table
  })
}

shinyApp(ui = ui, server = server)
)---",

  "06_step_solution.R" = r"---(
# ==============================================================================
# Step 6 Solution: Shared Reactivity with Treatment Filter
# What was solved:
#   1. Added checkboxGroupInput("treatments", "Treatment arms",
#      choices = treatment_choices, selected = treatment_choices) to sidebar.
#   2. Wrapped selected_treatments in reactive({ ... }) so both tabs share
#      the cached filter while the 3 KPI valueBoxes remain static.
# ==============================================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)
library(gt)
library(pharmaverseadam)

 source("~/ISCR_workshop_2027/Shiny/functions.R")
adsl <- pharmaverseadam::adsl
adae <- pharmaverseadam::adae |> mutate(ACTARM = as.factor(ACTARM))
advs <- pharmaverseadam::advs
treatment_choices <- sort(unique(c(as.character(adsl$ARM), as.character(adae$ACTARM), as.character(advs$ARM))))
param_choices <- advs |> filter(!is.na(PARAMCD), !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM)) |> distinct(PARAMCD) |> arrange(PARAMCD) |> pull(PARAMCD) |> as.character()

header <- dashboardHeader(title = "Events and vital signs")
sidebar <- dashboardSidebar(
  sidebarMenu(
    menuItem("Adverse Events", tabName = "events", icon = icon("exclamation-triangle")),
    menuItem("Vital Signs",    tabName = "vitals", icon = icon("heartbeat"))
  ),
  checkboxGroupInput("treatments", "Treatment arms", choices = treatment_choices, selected = treatment_choices),
  sliderInput("top_n", "Number of event terms", min = 1, max = 10, value = 8, step = 1),
  selectInput("paramcd", "Vital sign (PARAMCD)", choices = param_choices, selected = "DIABP")
)
body <- dashboardBody(
  tabItems(
    tabItem(tabName = "events",
            fluidRow(valueBoxOutput("kpi_subjects", 4), valueBoxOutput("kpi_events", 4), valueBoxOutput("kpi_arms", 4)),
            box(title = "Top Adverse Events", width = 12, status = "danger", solidHeader = TRUE,
                plotOutput("event_plot", height = "550px"))),
    tabItem(tabName = "vitals",
            tabBox(title = "Vital Signs Analysis", width = 12,
                   tabPanel("Mean Plot",     plotOutput("visit_plot", height = "550px")),
                   tabPanel("Summary Table", gt::gt_output("visit_table"))))
  )
)

ui <- dashboardPage(header, sidebar, body)
server <- function(input, output) {
  # Fixed overall KPIs — do NOT depend on selected_treatments()
  output$kpi_subjects <- renderValueBox({ valueBox(n_distinct(adsl$USUBJID), "Total Subjects (ADSL)", icon = icon("users"), color = "blue") })
  output$kpi_events   <- renderValueBox({ valueBox(nrow(adae), "Total AE Events (ADAE)", icon = icon("notes-medical"), color = "red") })
  output$kpi_arms     <- renderValueBox({ valueBox(n_distinct(adsl$ARM), "Treatment Arms (ADSL)", icon = icon("layer-group"), color = "purple") })

  selected_treatments <- reactive({
    validate(need(length(input$treatments) > 0L, "Select at least one treatment arm."))
    input$treatments
  })
  filtered_events <- reactive({ adae |> filter(ACTARM %in% selected_treatments()) })
  output$event_plot <- renderPlot({ plot_top_events(filtered_events(), top_n = input$top_n) })

  filtered_vitals <- reactive({
    req(input$paramcd)
    advs |> filter(ARM %in% selected_treatments(), PARAMCD == .env$input$paramcd, !is.na(AVISITN), !is.na(AVISIT))
  })
  visit_results <- reactive({ ct_summarise(filtered_vitals(), ARM, AVISIT, value_col = AVAL) })
  output$visit_plot  <- renderPlot({ visit_results()$plot })
  output$visit_table <- gt::render_gt({ visit_results()$table })
}

shinyApp(ui = ui, server = server)
)---",

  "07_step_solution.R" = r"---(
# ==============================================================================
# Step 7 Solution: Action Button to Gate Filter Updates
# What was solved:
#   1. Added actionButton("apply_filter", "Apply Filter", ...) in sidebar.
#   2. Changed selected_treatments to eventReactive(input$apply_filter, ...,
#      ignoreNULL = FALSE) so data loads immediately on startup and only
#      updates when the button is clicked.
# ==============================================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)
library(gt)
library(pharmaverseadam)

 source("~/ISCR_workshop_2027/Shiny/functions.R")
adsl <- pharmaverseadam::adsl
adae <- pharmaverseadam::adae |> mutate(ACTARM = as.factor(ACTARM))
advs <- pharmaverseadam::advs
treatment_choices <- sort(unique(c(as.character(adsl$ARM), as.character(adae$ACTARM), as.character(advs$ARM))))
param_choices <- advs |> filter(!is.na(PARAMCD), !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM)) |> distinct(PARAMCD) |> arrange(PARAMCD) |> pull(PARAMCD) |> as.character()

header <- dashboardHeader(title = "Events and vital signs")
sidebar <- dashboardSidebar(
  sidebarMenu(
    menuItem("Adverse Events", tabName = "events", icon = icon("exclamation-triangle")),
    menuItem("Vital Signs",    tabName = "vitals", icon = icon("heartbeat"))
  ),
  checkboxGroupInput("treatments", "Treatment arms", choices = treatment_choices, selected = treatment_choices),
  actionButton("apply_filter", "Apply Filter", icon = icon("filter"), class = "btn-primary",
               style = "margin: 0 15px 15px 15px; width: calc(100% - 30px);"),
  sliderInput("top_n", "Number of event terms", min = 1, max = 10, value = 8, step = 1),
  selectInput("paramcd", "Vital sign (PARAMCD)", choices = param_choices, selected = "DIABP")
)
body <- dashboardBody(
  tabItems(
    tabItem(tabName = "events",
            fluidRow(valueBoxOutput("kpi_subjects", 4), valueBoxOutput("kpi_events", 4), valueBoxOutput("kpi_arms", 4)),
            box(title = "Top Adverse Events", width = 12, status = "danger", solidHeader = TRUE,
                plotOutput("event_plot", height = "550px"))),
    tabItem(tabName = "vitals",
            tabBox(title = "Vital Signs Analysis", width = 12,
                   tabPanel("Mean Plot",     plotOutput("visit_plot", height = "550px")),
                   tabPanel("Summary Table", gt::gt_output("visit_table"))))
  )
)

ui <- dashboardPage(header, sidebar, body)
server <- function(input, output) {
  # Fixed overall KPIs — do NOT change with filter
  output$kpi_subjects <- renderValueBox({ valueBox(n_distinct(adsl$USUBJID), "Total Subjects (ADSL)", icon = icon("users"), color = "blue") })
  output$kpi_events   <- renderValueBox({ valueBox(nrow(adae), "Total AE Events (ADAE)", icon = icon("notes-medical"), color = "red") })
  output$kpi_arms     <- renderValueBox({ valueBox(n_distinct(adsl$ARM), "Treatment Arms (ADSL)", icon = icon("layer-group"), color = "purple") })

  selected_treatments <- eventReactive(input$apply_filter, {
    validate(need(length(input$treatments) > 0L, "Select at least one treatment arm."))
    input$treatments
  }, ignoreNULL = FALSE)
  filtered_events <- reactive({ adae |> filter(ACTARM %in% selected_treatments()) })
  output$event_plot <- renderPlot({ plot_top_events(filtered_events(), top_n = input$top_n) })

  filtered_vitals <- reactive({
    req(input$paramcd)
    advs |> filter(ARM %in% selected_treatments(), PARAMCD == .env$input$paramcd, !is.na(AVISITN), !is.na(AVISIT))
  })
  visit_results <- reactive({ ct_summarise(filtered_vitals(), ARM, AVISIT, value_col = AVAL) })
  output$visit_plot  <- renderPlot({ visit_results()$plot })
  output$visit_table <- gt::render_gt({ visit_results()$table })
}

shinyApp(ui = ui, server = server)
)---",

  "08_step_solution.R" = r"---(
# ==============================================================================
# Step 8 Solution: Interactive Plots with plotly
# What was solved:
#   1. Replaced plotOutput("event_plot") with plotlyOutput("event_plot").
#   2. Replaced renderPlot() with renderPlotly() and wrapped the ggplot2 object
#      in ggplotly() for output$visit_plot.
# ==============================================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)
library(gt)
library(plotly)
library(pharmaverseadam)

 source("~/ISCR_workshop_2027/Shiny/functions.R")
adsl <- pharmaverseadam::adsl
adae <- pharmaverseadam::adae |> mutate(ACTARM = as.factor(ACTARM))
advs <- pharmaverseadam::advs
treatment_choices <- sort(unique(c(as.character(adsl$ARM), as.character(adae$ACTARM), as.character(advs$ARM))))
param_choices <- advs |> filter(!is.na(PARAMCD), !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM)) |> distinct(PARAMCD) |> arrange(PARAMCD) |> pull(PARAMCD) |> as.character()

header <- dashboardHeader(title = "Events and vital signs")
sidebar <- dashboardSidebar(
  sidebarMenu(
    menuItem("Adverse Events", tabName = "events", icon = icon("exclamation-triangle")),
    menuItem("Vital Signs",    tabName = "vitals", icon = icon("heartbeat"))
  ),
  checkboxGroupInput("treatments", "Treatment arms", choices = treatment_choices, selected = treatment_choices),
  actionButton("apply_filter", "Apply Filter", icon = icon("filter"), class = "btn-primary",
               style = "margin: 0 15px 15px 15px; width: calc(100% - 30px);"),
  sliderInput("top_n", "Number of event terms", min = 1, max = 10, value = 8, step = 1),
  selectInput("paramcd", "Vital sign (PARAMCD)", choices = param_choices, selected = "DIABP")
)
body <- dashboardBody(
  tabItems(
    tabItem(tabName = "events",
            fluidRow(valueBoxOutput("kpi_subjects", 4), valueBoxOutput("kpi_events", 4), valueBoxOutput("kpi_arms", 4)),
            box(title = "Interactive Adverse Events Plot", width = 12, status = "danger", solidHeader = TRUE,
                plotlyOutput("event_plot", height = "550px"))),
    tabItem(tabName = "vitals",
            tabBox(title = "Vital Signs Analysis", width = 12,
                   tabPanel("Mean Plot",     plotlyOutput("visit_plot", height = "550px")),
                   tabPanel("Summary Table", gt::gt_output("visit_table"))))
  )
)

ui <- dashboardPage(header, sidebar, body)
server <- function(input, output) {
  # Fixed overall KPIs — do NOT change with filter
  output$kpi_subjects <- renderValueBox({ valueBox(n_distinct(adsl$USUBJID), "Total Subjects (ADSL)", icon = icon("users"), color = "blue") })
  output$kpi_events   <- renderValueBox({ valueBox(nrow(adae), "Total AE Events (ADAE)", icon = icon("notes-medical"), color = "red") })
  output$kpi_arms     <- renderValueBox({ valueBox(n_distinct(adsl$ARM), "Treatment Arms (ADSL)", icon = icon("layer-group"), color = "purple") })

  selected_treatments <- eventReactive(input$apply_filter, {
    validate(need(length(input$treatments) > 0L, "Select at least one treatment arm."))
    input$treatments
  }, ignoreNULL = FALSE)
  filtered_events <- reactive({ adae |> filter(ACTARM %in% selected_treatments()) })
  output$event_plot <- renderPlotly({
    ggplotly(plot_top_events(filtered_events(), top_n = input$top_n)) |>
      layout(legend = list(orientation = "h", x = 0.2, y = -0.2))
  })
  filtered_vitals <- reactive({
    req(input$paramcd)
    advs |> filter(ARM %in% selected_treatments(), PARAMCD == .env$input$paramcd, !is.na(AVISITN), !is.na(AVISIT))
  })
  visit_results <- reactive({ ct_summarise(filtered_vitals(), ARM, AVISIT, value_col = AVAL) })
  output$visit_plot  <- renderPlotly({ ggplotly(visit_results()$plot) })
  output$visit_table <- gt::render_gt({ visit_results()$table })
}

shinyApp(ui = ui, server = server)
)---",

  "09_step_solution.R" = r"---(
# ==============================================================================
# Step 9 Solution: Tab-Specific Inputs (Sidebar Controls Inside Each Tab)
# What was solved:
#   1. Placed sliderInput("top_n", ...) inside the Adverse Events tabItem().
#   2. Placed selectInput("paramcd", ...) inside the Vital Signs tabItem().
# ==============================================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)
library(gt)
library(plotly)
library(pharmaverseadam)

 source("~/ISCR_workshop_2027/Shiny/functions.R")
adsl <- pharmaverseadam::adsl
adae <- pharmaverseadam::adae |> mutate(ACTARM = as.factor(ACTARM))
advs <- pharmaverseadam::advs
treatment_choices <- sort(unique(c(as.character(adsl$ARM), as.character(adae$ACTARM), as.character(advs$ARM))))
param_choices <- advs |> filter(!is.na(PARAMCD), !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM)) |> distinct(PARAMCD) |> arrange(PARAMCD) |> pull(PARAMCD) |> as.character()

header <- dashboardHeader(title = "Events and vital signs")
sidebar <- dashboardSidebar(
  sidebarMenu(
    menuItem("Adverse Events", tabName = "events", icon = icon("exclamation-triangle")),
    menuItem("Vital Signs",    tabName = "vitals", icon = icon("heartbeat"))
  ),
  hr(),
  # Shared filter stays in the sidebar across all tabs
  checkboxGroupInput("treatments", "Treatment arms", choices = treatment_choices, selected = treatment_choices),
  actionButton("apply_filter", "Apply Filter", icon = icon("filter"), class = "btn-primary",
               style = "margin: 0 15px 15px 15px; width: calc(100% - 30px);")
)

body <- dashboardBody(
  tabItems(
    tabItem(
      tabName = "events",
      fluidRow(valueBoxOutput("kpi_subjects", 4), valueBoxOutput("kpi_events", 4), valueBoxOutput("kpi_arms", 4)),
      # AE-specific input lives inside the Adverse Events tab
      box(
        title = "Adverse Events Controls", width = 12, status = "warning", solidHeader = TRUE,
        sliderInput("top_n", "Number of event terms", min = 1, max = 10, value = 8, step = 1, width = "300px")
      ),
      box(
        title = "Interactive Adverse Events Plot", width = 12, status = "danger", solidHeader = TRUE,
        plotlyOutput("event_plot", height = "550px")
      )
    ),
    tabItem(
      tabName = "vitals",
      # Vital Signs-specific input lives inside the Vital Signs tab
      box(
        title = "Vital Signs Controls", width = 12, status = "info", solidHeader = TRUE,
        selectInput("paramcd", "Vital sign (PARAMCD)", choices = param_choices, selected = "DIABP", width = "300px")
      ),
      tabBox(
        title = "Vital Signs Analysis", width = 12,
        tabPanel("Mean Plot",     plotlyOutput("visit_plot", height = "550px")),
        tabPanel("Summary Table", gt::gt_output("visit_table"))
      )
    )
  )
)

ui <- dashboardPage(header, sidebar, body)
server <- function(input, output) {
  # Fixed overall KPIs — do NOT change with filter
  output$kpi_subjects <- renderValueBox({ valueBox(n_distinct(adsl$USUBJID), "Total Subjects (ADSL)", icon = icon("users"), color = "blue") })
  output$kpi_events   <- renderValueBox({ valueBox(nrow(adae), "Total AE Events (ADAE)", icon = icon("notes-medical"), color = "red") })
  output$kpi_arms     <- renderValueBox({ valueBox(n_distinct(adsl$ARM), "Treatment Arms (ADSL)", icon = icon("layer-group"), color = "purple") })

  selected_treatments <- eventReactive(input$apply_filter, {
    validate(need(length(input$treatments) > 0L, "Select at least one treatment arm."))
    input$treatments
  }, ignoreNULL = FALSE)

  filtered_events <- reactive({ adae |> filter(ACTARM %in% selected_treatments()) })
  output$event_plot <- renderPlotly({
    ggplotly(plot_top_events(filtered_events(), top_n = input$top_n)) |>
      layout(legend = list(orientation = "h", x = 0.2, y = -0.2))
  })

  filtered_vitals <- reactive({
    req(input$paramcd)
    advs |> filter(ARM %in% selected_treatments(), PARAMCD == .env$input$paramcd, !is.na(AVISITN), !is.na(AVISIT))
  })
  visit_results <- reactive({ ct_summarise(filtered_vitals(), ARM, AVISIT, value_col = AVAL) })
  output$visit_plot  <- renderPlotly({ ggplotly(visit_results()$plot) })
  output$visit_table <- gt::render_gt({ visit_results()$table })
}

shinyApp(ui = ui, server = server)
)---",

  "10_step_solution.R" = r"---(
# ==============================================================================
# Step 10 Solution: Download gt Summary Table as Word (.docx) & Choose AVAL / CHG
# What was solved:
#   1. Added radioButtons("value_col", "Analysis Value", ...) to switch between
#      AVAL and CHG.
#   2. Used downloadHandler() for output$download_gt_docx to export the gt table
#      as a Word (.docx) file via gt::gtsave().
# ==============================================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)
library(gt)
library(plotly)
library(rlang)
library(pharmaverseadam)

 source("~/ISCR_workshop_2027/Shiny/functions.R")
adsl <- pharmaverseadam::adsl
adae <- pharmaverseadam::adae |> mutate(ACTARM = as.factor(ACTARM))
advs <- pharmaverseadam::advs
treatment_choices <- sort(unique(c(as.character(adsl$ARM), as.character(adae$ACTARM), as.character(advs$ARM))))
param_choices <- advs |> filter(!is.na(PARAMCD), !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM)) |> distinct(PARAMCD) |> arrange(PARAMCD) |> pull(PARAMCD) |> as.character()

header <- dashboardHeader(title = "Events and vital signs")
sidebar <- dashboardSidebar(
  sidebarMenu(
    menuItem("Adverse Events", tabName = "events", icon = icon("exclamation-triangle")),
    menuItem("Vital Signs",    tabName = "vitals", icon = icon("heartbeat"))
  ),
  hr(),
  checkboxGroupInput("treatments", "Treatment arms", choices = treatment_choices, selected = treatment_choices),
  actionButton("apply_filter", "Apply Filter", icon = icon("filter"), class = "btn-primary",
               style = "margin: 0 15px 15px 15px; width: calc(100% - 30px);")
)

body <- dashboardBody(
  tabItems(
    tabItem(
      tabName = "events",
      fluidRow(valueBoxOutput("kpi_subjects", 4), valueBoxOutput("kpi_events", 4), valueBoxOutput("kpi_arms", 4)),
      box(
        title = "Adverse Events Controls", width = 12, status = "warning", solidHeader = TRUE,
        sliderInput("top_n", "Number of event terms", min = 1, max = 10, value = 8, step = 1, width = "300px")
      ),
      box(
        title = "Interactive Adverse Events Plot", width = 12, status = "danger", solidHeader = TRUE,
        plotlyOutput("event_plot", height = "550px")
      )
    ),
    tabItem(
      tabName = "vitals",
      box(
        title = "Vital Signs Controls", width = 12, status = "info", solidHeader = TRUE,
        fluidRow(
          column(6, selectInput("paramcd", "Vital sign (PARAMCD)", choices = param_choices, selected = "DIABP")),
          column(6, radioButtons(
            "value_col", "Analysis Value",
            choices = c("Actual Value (AVAL)" = "AVAL", "Change from Baseline (CHG)" = "CHG"),
            selected = "AVAL",
            inline = TRUE
          ))
        )
      ),
      tabBox(
        title = "Vital Signs Analysis", width = 12,
        tabPanel("Mean Plot", plotlyOutput("visit_plot", height = "550px")),
        tabPanel(
          "Summary Table",
          downloadButton("download_gt_docx", "Download Summary Table (Word .docx)", class = "btn-success"),
          br(), br(),
          gt::gt_output("visit_table")
        )
      )
    )
  )
)

ui <- dashboardPage(header, sidebar, body)
server <- function(input, output) {
  # Fixed overall KPIs — do NOT change with filter
  output$kpi_subjects <- renderValueBox({ valueBox(n_distinct(adsl$USUBJID), "Total Subjects (ADSL)", icon = icon("users"), color = "blue") })
  output$kpi_events   <- renderValueBox({ valueBox(nrow(adae), "Total AE Events (ADAE)", icon = icon("notes-medical"), color = "red") })
  output$kpi_arms     <- renderValueBox({ valueBox(n_distinct(adsl$ARM), "Treatment Arms (ADSL)", icon = icon("layer-group"), color = "purple") })

  selected_treatments <- eventReactive(input$apply_filter, {
    validate(need(length(input$treatments) > 0L, "Select at least one treatment arm."))
    input$treatments
  }, ignoreNULL = FALSE)

  filtered_events <- reactive({ adae |> filter(ACTARM %in% selected_treatments()) })
  output$event_plot <- renderPlotly({
    ggplotly(plot_top_events(filtered_events(), top_n = input$top_n)) |>
      layout(legend = list(orientation = "h", x = 0.2, y = -0.2))
  })

  filtered_vitals <- reactive({
    req(input$paramcd)
    advs |> filter(ARM %in% selected_treatments(), PARAMCD == .env$input$paramcd, !is.na(AVISITN), !is.na(AVISIT))
  })
  visit_results <- reactive({
    req(input$value_col)
    ct_summarise(filtered_vitals(), ARM, AVISIT, value_col = !!sym(input$value_col))
  })
  output$visit_plot  <- renderPlotly({ ggplotly(visit_results()$plot) })
  output$visit_table <- gt::render_gt({ visit_results()$table })

  # Export gt table as a Word (.docx) document
  # Requires rmarkdown/pandoc (bundled with RStudio)
  output$download_gt_docx <- downloadHandler(
    filename = function() {
      paste0("vitals_summary_", input$paramcd, "_", input$value_col, "_", Sys.Date(), ".docx")
    },
    content = function(file) {
      gt::gtsave(visit_results()$table, filename = file)
    }
  )
}

shinyApp(ui = ui, server = server)
)---",

  "11_step_solution.R" = r"---(
# ==============================================================================
# Step 11 Solution: Conditional Sidebar Inputs + AVAL/CHG + Word (.docx) Download
# What was solved:
#   1. Added JavaScript condition = "input.tabs == 'events'" to show
#      sliderInput("top_n") only on the Adverse Events tab.
#   2. Added JavaScript condition = "input.tabs == 'vitals'" to show
#      selectInput("paramcd") and radioButtons("value_col") only on the Vital
#      Signs tab.
# ==============================================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)
library(gt)
library(plotly)
library(rlang)
library(pharmaverseadam)

 source("~/ISCR_workshop_2027/Shiny/functions.R")
adsl <- pharmaverseadam::adsl
adae <- pharmaverseadam::adae |> mutate(ACTARM = as.factor(ACTARM))
advs <- pharmaverseadam::advs
treatment_choices <- sort(unique(c(as.character(adsl$ARM), as.character(adae$ACTARM), as.character(advs$ARM))))
param_choices <- advs |> filter(!is.na(PARAMCD), !is.na(AVISITN), !is.na(AVISIT), !is.na(ARM)) |> distinct(PARAMCD) |> arrange(PARAMCD) |> pull(PARAMCD) |> as.character()

header <- dashboardHeader(title = "Events and vital signs")
sidebar <- dashboardSidebar(
  sidebarMenu(
    id = "tabs",
    menuItem("Adverse Events", tabName = "events", icon = icon("exclamation-triangle")),
    menuItem("Vital Signs",    tabName = "vitals", icon = icon("heartbeat"))
  ),
  hr(),
  checkboxGroupInput("treatments", "Treatment arms", choices = treatment_choices, selected = treatment_choices),
  actionButton("apply_filter", "Apply Filter", icon = icon("filter"), class = "btn-primary",
               style = "margin: 0 15px 15px 15px; width: calc(100% - 30px);"),
  hr(),
  conditionalPanel(
    condition = "input.tabs == 'events'",
    sliderInput("top_n", "Number of event terms", min = 1, max = 10, value = 8, step = 1)
  ),
  conditionalPanel(
    condition = "input.tabs == 'vitals'",
    selectInput("paramcd", "Vital sign (PARAMCD)", choices = param_choices, selected = "DIABP"),
    radioButtons(
      "value_col", "Analysis Value",
      choices = c("Actual Value (AVAL)" = "AVAL", "Change from Baseline (CHG)" = "CHG"),
      selected = "AVAL"
    )
  )
)

body <- dashboardBody(
  tabItems(
    tabItem(
      tabName = "events",
      fluidRow(valueBoxOutput("kpi_subjects", 4), valueBoxOutput("kpi_events", 4), valueBoxOutput("kpi_arms", 4)),
      box(
        title = "Interactive Adverse Events Plot", width = 12, status = "danger", solidHeader = TRUE,
        plotlyOutput("event_plot", height = "550px")
      )
    ),
    tabItem(
      tabName = "vitals",
      tabBox(
        title = "Vital Signs Analysis", width = 12,
        tabPanel("Mean Plot", plotlyOutput("visit_plot", height = "550px")),
        tabPanel(
          "Summary Table",
          downloadButton("download_gt_docx", "Download Summary Table (Word .docx)", class = "btn-success"),
          br(), br(),
          gt::gt_output("visit_table")
        )
      )
    )
  )
)

ui <- dashboardPage(header, sidebar, body)
server <- function(input, output) {
  # Fixed overall KPIs — do NOT change with filter
  output$kpi_subjects <- renderValueBox({ valueBox(n_distinct(adsl$USUBJID), "Total Subjects (ADSL)", icon = icon("users"), color = "blue") })
  output$kpi_events   <- renderValueBox({ valueBox(nrow(adae), "Total AE Events (ADAE)", icon = icon("notes-medical"), color = "red") })
  output$kpi_arms     <- renderValueBox({ valueBox(n_distinct(adsl$ARM), "Treatment Arms (ADSL)", icon = icon("layer-group"), color = "purple") })

  selected_treatments <- eventReactive(input$apply_filter, {
    validate(need(length(input$treatments) > 0L, "Select at least one treatment arm."))
    input$treatments
  }, ignoreNULL = FALSE)

  filtered_events <- reactive({ adae |> filter(ACTARM %in% selected_treatments()) })
  output$event_plot <- renderPlotly({
    ggplotly(plot_top_events(filtered_events(), top_n = input$top_n)) |>
      layout(legend = list(orientation = "h", x = 0.2, y = -0.2))
  })

  filtered_vitals <- reactive({
    req(input$paramcd)
    advs |> filter(ARM %in% selected_treatments(), PARAMCD == .env$input$paramcd, !is.na(AVISITN), !is.na(AVISIT))
  })
  visit_results <- reactive({
    req(input$value_col)
    ct_summarise(filtered_vitals(), ARM, AVISIT, value_col = !!sym(input$value_col))
  })
  output$visit_plot  <- renderPlotly({ ggplotly(visit_results()$plot) })
  output$visit_table <- gt::render_gt({ visit_results()$table })

  output$download_gt_docx <- downloadHandler(
    filename = function() {
      paste0("vitals_summary_", input$paramcd, "_", input$value_col, "_", Sys.Date(), ".docx")
    },
    content = function(file) {
      gt::gtsave(visit_results()$table, filename = file)
    }
  )
}

shinyApp(ui = ui, server = server)
)---"
)

# Display numbered list of available solutions
cat("\nAvailable solutions:\n")
for (i in seq_along(solutions)) {
  cat(sprintf("  [%2d] %s\n", i, names(solutions)[i]))
}
cat("\n")

# Ask the user which solution(s) to generate
choice <- trimws(readline(prompt = "Enter solution number(s) to generate (e.g., 3, 1:4, 2,5, or all): "))

if (tolower(choice) == "all") {
  selected_idx <- seq_along(solutions)
} else {
  # Parse comma-separated numbers or colon ranges (e.g., "1, 3:5")
  parts <- unlist(strsplit(choice, ","))
  selected_idx <- unique(unlist(lapply(parts, function(p) {
    p <- trimws(p)
    if (grepl(":", p)) {
      bounds <- suppressWarnings(as.integer(unlist(strsplit(p, ":"))))
      if (length(bounds) == 2 && all(!is.na(bounds))) {
        seq(bounds[1], bounds[2])
      } else {
        integer(0)
      }
    } else {
      val <- suppressWarnings(as.integer(p))
      if (!is.na(val)) val else integer(0)
    }
  })))
}

# Validate selection against available solutions (1 to 11)
valid_idx <- selected_idx[selected_idx >= 1 & selected_idx <= length(solutions)]

if (length(valid_idx) == 0) {
  message("No valid solution numbers entered. Nothing was generated.")
} else {
  for (fname in names(solutions)[valid_idx]) {
    out_path <- file.path(target_dir, fname)
    writeLines(trimws(solutions[[fname]]), con = out_path)
    message("Created: ", out_path)
  }
  message("Done! Created ", length(valid_idx), " solution file(s) in '", target_dir, "'.")
}

