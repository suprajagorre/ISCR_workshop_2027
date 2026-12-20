# ==============================================================================
# generate_exercises-v2.R
# Run this script in R (4.0+) to generate all 11 exercise files verbatim in:
#   workshop_exercises/
# ==============================================================================

out_dir <- "~/dashboard_handson_exercises/"

if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE)
}

files <- list(
  "01_step_exercise.R" = r"--(# ==============================================================================
# Step 1 Exercise: Empty Dashboard Skeleton
# Focus:
#   Combine header, sidebar, and body into a complete shinydashboard UI,
#   then launch it with shinyApp().
# ==============================================================================

library(shiny)
library(shinydashboard)

source("~/ISCR_workshop_2027/Shiny/functions.R")

# getNamespaceExports("shinydashboard") -----

# 1. define header sidebar and body of dashbaord ----
Header  <- 
Sidebar <- 
Body    <- 

# 2. TODO: Combine header, sidebar, and body using dashboardPage() ----
ui <- 

# 3. Empty server function ----
server <- function(input, output) {}

# 4. TODO: Launch the app using your ui and server objects ----
shinyApp(ui = , server = ))--",

"02_step_exercise.R" = r"--(# ==============================================================================
# Step 2 Exercise: 3 Static Overall KPI Cards (Output Only, No Reactivity)
# Focus:
#   Look at the output$ definitions in server and place the matching UI
#   valueBoxOutput() placeholders inside fluidRow().
# ==============================================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(pharmaverseadam)

source("~/ISCR_workshop_2027/Shiny/functions.R")

adsl <- pharmaverseadam::adsl
adae <- pharmaverseadam::adae |> mutate(ACTARM = as.factor(ACTARM))

header  <- dashboardHeader(title = "Events and vital signs")
sidebar <- dashboardSidebar()

body <- dashboardBody(
  fluidRow(
    # TODO 1: Add the matching valueBoxOutput() for the two missing KPIs.
    #         Check the output$ names in server below! (All widths = 4)
    valueBoxOutput("kpi_subjects", width = 4),
    ___,
    ___
  )
)

ui <- dashboardPage(header, sidebar, body)

server <- function(input, output) {

    output$kpi_subjects <- renderValueBox({
    valueBox(n_distinct(adsl$USUBJID), "Total Subjects (ADSL)", icon = icon("users"), color = "blue")
  })

  # TODO 2: Fill in the render function for kpi_events ----
  # TODO 3: Fill in R code which returns value of number of events ----
  # TODO 4 : add "notes-medical" icon for kpi_events output ----
  output$kpi_events <- ___({
    valueBox(nrow(____), "Total AE Events (ADAE)", icon = icon(""), color = "red")
  })

  # TODO 5: Fill in R code which returns value of number of treatment in dataset ----
  # TODO 6 : add "layer-group" icon for kpi_arms output ----
  output$kpi_arms <- renderValueBox({
    valueBox(n_distinct(____), "Treatment Arms (ADSL)", icon = icon("layer-group"), color = "purple")
  })
}

shinyApp(ui = ui, server = server))--",

"03_step_exercise.R" = r"--(# ==============================================================================
# Step 3 Exercise: Adverse Events Plot (1 Input, 1 Output)
# Focus:
#   Check the input$ used inside server to place the matching sliderInput(),
#   then wire the plot output ID.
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
  # TODO 1: Look at input$top_n in server below and add the matching sliderInput()
  #         (min = 1, max = 10, value = 8, step = 1)
  ___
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

  # TODO 2: Match the output$ name from plotOutput() in body above
  output$___ <- renderPlot({
    plot_top_events(adae, top_n = input$top_n)
  })
}

shinyApp(ui = ui, server = server))--",

"04_step_exercise.R" = r"--(# ==============================================================================
# Step 4 Exercise: Vital Signs Table (2 Inputs, 2 Outputs)
# Focus:
#   Add the dropdown input for PARAMCD (check server to see which input$ ID
#   it expects) and the gt table output placeholder.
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
  # TODO 1: Look at input$paramcd in server below and add the matching selectInput()
  #         using choices = param_choices and selected = "DIABP"
  ___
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
      # TODO 2: Add the matching gt UI output placeholder for output$visit_table
      ___)
)

ui <- dashboardPage(header, sidebar, body)

server <- function(input, output) {
  output$kpi_subjects <- renderValueBox({ valueBox(n_distinct(adsl$USUBJID), "Total Subjects (ADSL)", icon = icon("users"), color = "blue") })
  output$kpi_events   <- renderValueBox({ valueBox(nrow(adae), "Total AE Events (ADAE)", icon = icon("notes-medical"), color = "red") })
  output$kpi_arms     <- renderValueBox({ valueBox(n_distinct(adsl$ARM), "Treatment Arms (ADSL)", icon = icon("layer-group"), color = "purple") })
  output$event_plot   <- renderPlot({ plot_top_events(adae, top_n = input$top_n) })

  output$visit_table <- gt::render_gt({
    vitals <- advs |>
      filter(PARAMCD == .env$input$paramcd, !is.na(AVISITN), !is.na(AVISIT))
    ct_summarise(vitals, ARM, AVISIT, value_col = AVAL)$table
  })
}

shinyApp(ui = ui, server = server))--",

"05_step_exercise.R" = r"--(# ==============================================================================
# Step 5 Exercise: Separate Tabs for Adverse Events & Vital Signs
# Focus:
#   Connect the sidebar menuItem() to the matching body tabItem() using tabName.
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
    # TODO 1: Look at the second tabItem() in body below and add the matching menuItem()
    ___
  ),
  sliderInput("top_n", "Number of event terms", min = 1, max = 10, value = 8, step = 1),
  selectInput("paramcd", "Vital sign (PARAMCD)", choices = param_choices, selected = "DIABP")
)

body <- dashboardBody(
  tabItems(
    tabItem(
      # TODO 2: Match the tabName from the "Adverse Events" menuItem() above
      tabName = ___,
      fluidRow(valueBoxOutput("kpi_subjects", 4), valueBoxOutput("kpi_events", 4), valueBoxOutput("kpi_arms", 4)),
      box(title = "Top Adverse Events", width = 12, status = "danger", solidHeader = TRUE,
          plotOutput("event_plot", height = "550px"))
    ),
    tabItem(
      tabName = "vitals",
      tabBox(
        title = "Vital Signs Analysis", width = 12,
        tabPanel("Mean Plot",     plotOutput("visit_plot", height = "550px")),
        tabPanel("Summary Table", gt::gt_output("visit_table"))
      )
    )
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

shinyApp(ui = ui, server = server))--",

"06_step_exercise.R" = r"--(# ==============================================================================
# Step 6 Exercise: Shared Reactivity with Treatment Filter
# Focus:
#   Add the shared treatment checkboxGroupInput and wrap selected_treatments
#   in reactive(). Notice the 3 overall KPI valueBoxes remain static!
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
  # TODO 1: Look at input$treatments in server below and add the matching
  #         checkboxGroupInput() (choices = treatment_choices, selected = treatment_choices)
  ___,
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

  # TODO 2: Fill in the Shiny function that caches this shared filter
  selected_treatments <- ___({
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

shinyApp(ui = ui, server = server))--",

"07_step_exercise.R" = r"--(# ==============================================================================
# Step 7 Exercise: Action Button to Gate Filter Updates
# Focus:
#   Change selected_treatments from reactive() to eventReactive() triggered
#   by input$apply_filter (and set ignoreNULL = FALSE so it loads on startup!).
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
  # TODO 1: Add the matching actionButton() for input$apply_filter in server
  ___,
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

  # TODO 2: Gate updates using eventReactive(input$apply_filter, ..., ignoreNULL = FALSE)
  selected_treatments <- ___(input$apply_filter, {
    validate(need(length(input$treatments) > 0L, "Select at least one treatment arm."))
    input$treatments
  }, ignoreNULL = ___)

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

shinyApp(ui = ui, server = server))--",

"08_step_exercise.R" = r"--(# ==============================================================================
# Step 8 Exercise: Interactive Plots with plotly
# Focus:
#   Replace the static plotOutput()/renderPlot() pair for BOTH charts with
#   plotlyOutput()/renderPlotly() and wrap ggplot2 objects with ggplotly().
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
                # TODO 1: Replace plotOutput with plotlyOutput
                ___("event_plot", height = "550px"))),
    tabItem(tabName = "vitals",
            tabBox(title = "Vital Signs Analysis", width = 12,
                   tabPanel("Mean Plot",     plotlyOutput("visit_plot", height = "550px")),
                   tabPanel("Summary Table", gt::gt_output("visit_table"))))
  )
)

ui <- dashboardPage(header, sidebar, body)

server <- function(input, output) {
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

  # TODO 2: Fill in the matching plotly render function & conversion function
  output$visit_plot <- ___({
    ___(visit_results()$plot)
  })
  output$visit_table <- gt::render_gt({ visit_results()$table })
}

shinyApp(ui = ui, server = server))--",

"09_step_exercise.R" = r"--(# ==============================================================================
# Step 9 Exercise: Tab-Specific Inputs (Move Side Inputs Into Their Own Tab)
# Focus:
#   Place sliderInput("top_n") inside the Adverse Events tab and
#   selectInput("paramcd") inside the Vital Signs tab.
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
        # TODO 1: Look at input$top_n in server and place sliderInput("top_n", ...) here
        ___
      ),
      box(title = "Interactive Adverse Events Plot", width = 12, status = "danger", solidHeader = TRUE,
          plotlyOutput("event_plot", height = "550px"))
    ),
    tabItem(
      tabName = "vitals",
      box(
        title = "Vital Signs Controls", width = 12, status = "info", solidHeader = TRUE,
        # TODO 2: Look at input$paramcd in server and place selectInput("paramcd", ...) here
        ___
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

shinyApp(ui = ui, server = server))--",

"10_step_exercise.R" = r"--(# ==============================================================================
# Step 10 Exercise: AVAL/CHG Radio Buttons & Download gt Table as Word (.docx)
# Focus:
#   Add radioButtons("value_col") to switch between AVAL and CHG, and wire
#   downloadButton("download_gt_docx") to downloadHandler() using gt::gtsave().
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
      box(title = "Adverse Events Controls", width = 12, status = "warning", solidHeader = TRUE,
          sliderInput("top_n", "Number of event terms", min = 1, max = 10, value = 8, step = 1, width = "300px")),
      box(title = "Interactive Adverse Events Plot", width = 12, status = "danger", solidHeader = TRUE,
          plotlyOutput("event_plot", height = "550px"))
    ),
    tabItem(
      tabName = "vitals",
      box(
        title = "Vital Signs Controls", width = 12, status = "info", solidHeader = TRUE,
        fluidRow(
          column(6, selectInput("paramcd", "Vital sign (PARAMCD)", choices = param_choices, selected = "DIABP")),
          # TODO 1: Add radioButtons("value_col", ...) matching input$value_col in server
          #         choices = c("Actual Value (AVAL)" = "AVAL", "Change from Baseline (CHG)" = "CHG")
          column(6, ___)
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

  # TODO 2: Fill in the output$ handler function that saves a file download (.docx)
  output$download_gt_docx <- ___(
    filename = function() paste0("vitals_summary_", input$paramcd, "_", input$value_col, "_", Sys.Date(), ".docx"),
    content  = function(file) gt::gtsave(visit_results()$table, filename = file)
  )
}

shinyApp(ui = ui, server = server))--",

"11_step_exercise.R" = r"--(# ==============================================================================
# Step 11 Exercise: Conditional Sidebar Inputs (Shown Only for Active Tab)
# Focus:
#   Fill in the two JavaScript condition strings for conditionalPanel().
#   Remember: use dot notation (input.tabs), NOT $.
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
  # TODO 1: Show sliderInput("top_n") only when the "events" tab is active
  conditionalPanel(
    condition = ___,
    sliderInput("top_n", "Number of event terms", min = 1, max = 10, value = 8, step = 1)
  ),
  # TODO 2: Show selectInput("paramcd") & radioButtons("value_col") only on "vitals" tab
  conditionalPanel(
    condition = ___,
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
      box(title = "Interactive Adverse Events Plot", width = 12, status = "danger", solidHeader = TRUE,
          plotlyOutput("event_plot", height = "550px"))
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
    filename = function() paste0("vitals_summary_", input$paramcd, "_", input$value_col, "_", Sys.Date(), ".docx"),
    content  = function(file) gt::gtsave(visit_results()$table, filename = file)
  )
}

shinyApp(ui = ui, server = server))--"
)

# Generate all exercise files directly 
for (fname in names(files)) {
  out_path <- file.path(out_dir, fname)
  writeLines(files[[fname]], out_path)
  message("Created: ", out_path)
}

message("Done! Created ", length(files), " exercise file(s) in '", out_dir, "'.")