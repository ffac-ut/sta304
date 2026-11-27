library(shiny)

source("data_filter.R")
source("R/member_b.R")

survey <- load_survey_data("survey_public.csv")

ui <- fluidPage(
  titlePanel("STA304: Study Breaks and Perceived Learning"),
  sidebarLayout(
    sidebarPanel(
      data_filter_ui(),
      width = 3
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Explore data",
          selectInput("analysis_group", "Respondents shown", choices = c(
            "Selected respondents" = "selected",
            "Prior statistics grade 80-89%" = "grade"
          )),
          helpText("The 80-89% comparison uses only respondents in that grade group within the sidebar selection."),
          bPlotUI("analysis", "num_breaks", "break_helps_efficiency")
        ),
        tabPanel("Survey responses", data_table_ui())
      ),
      width = 9
    )
  )
)

server <- function(input, output, session) {
  filtered_data <- data_filter_server(input, output, session, survey)

  analysis_data <- reactive({
    data <- filtered_data()
    if (identical(input$analysis_group, "grade")) {
      data <- subset(data, prior_grade_pct == 85)
    }
    validate(need(nrow(data) > 0, "No responses in this comparison for the selected filter."))
    data
  })

  analysis <- bPlotServer("analysis", analysis_data,
    "num_breaks", "break_helps_efficiency")

  output$`analysis-mode` <- renderText({
    req(input$`analysis-x`, input$`analysis-y`)
    if (input$`analysis-x` == "num_breaks" &&
        input$`analysis-y` == "break_helps_efficiency") {
      "RQ1: Break frequency and efficiency agreement."
    } else if (input$`analysis-x` == "break_duration_min" &&
        input$`analysis-y` == "memory_retention") {
      "RQ2: Break duration and self-rated next-day retention."
    } else {
      "Exploratory comparison: the selected variables differ from RQ1 and RQ2."
    }
  })
}

shinyApp(ui = ui, server = server)
