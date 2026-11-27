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
        tabPanel("Research questions", memberBUI("b")),
        tabPanel("Survey responses", data_table_ui())
      ),
      width = 9
    )
  )
)

server <- function(input, output, session) {
  filtered_data <- data_filter_server(input, output, session, survey)
  memberBServer("b", filtered_data)
}

shinyApp(ui = ui, server = server)
