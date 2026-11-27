library(shiny)

source("data_filter.R")
source("R/member_b.R")

survey <- load_survey_data("survey_public.csv")

no_break <- which(survey$num_breaks == 0)
survey$break_duration_min[no_break] <- NA_real_
total_break_min <- with(survey, num_breaks * break_duration_min)
total_break_min[no_break] <- 0

valid_proportion <- with(survey,
  is.finite(study_session_min) & study_session_min > 0 &
    is.finite(total_break_min) & total_break_min >= 0 &
    total_break_min < study_session_min)
survey$break_proportion_pct <- NA_real_
survey$break_proportion_pct[valid_proportion] <-
  100 * total_break_min[valid_proportion] / survey$study_session_min[valid_proportion]

x_choices <- c(
  "Break time as a share of the study session (%)" = "break_proportion_pct",
  "Break frequency (breaks per session)" = "num_breaks",
  "Average duration per break (minutes)" = "break_duration_min"
)

y_choices <- c(
  "Self-rated next-day retention (1-10)" = "memory_retention",
  "Agreement that breaks improve efficiency (1-7)" = "break_helps_efficiency"
)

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
          selectInput("x", "Explanatory variable", choices = x_choices),
          selectInput("y", "Response variable", choices = y_choices),
          selectInput("point_colour", "Point colour", choices = c(
            "Navy" = "#23425A",
            "Teal" = "#176B60",
            "Purple" = "#633C8F"
          )),
          tabsetPanel(
            tabPanel("Selected respondents",
              plotOutput("all_plot"), textOutput("all_findings")),
            tabPanel("Prior statistics grade 80-89%",
              helpText("This tab shows respondents with prior grades of 80-89% within the current selection."),
              plotOutput("grade_plot"), textOutput("grade_findings"))
          )
        ),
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

  grade_band <- reactive(subset(filtered_data(), prior_grade_pct == 85))

  get_plot_data <- function(data) {
    req(input$x, input$y)
    points <- data.frame(x = data[[input$x]], y = data[[input$y]])
    points[complete.cases(points), , drop = FALSE]
  }

  all_points <- reactive(get_plot_data(filtered_data()))
  grade_points <- reactive(get_plot_data(grade_band()))

  draw_scatter <- function(points) {
    req(input$point_colour)
    validate(need(nrow(points) > 0, "No complete responses for these variables."))
    x_label <- names(x_choices)[match(input$x, x_choices)]
    y_label <- names(y_choices)[match(input$y, y_choices)]
    x_limits <- range(survey[[input$x]], na.rm = TRUE)
    y_limits <- if (input$y == "memory_retention") c(1, 10) else c(1, 7)

    plot(y ~ x, data = points, xlab = x_label, ylab = y_label,
      xlim = x_limits, ylim = y_limits,
      pch = 19, col = adjustcolor(input$point_colour, alpha.f = 0.45))
    if (length(unique(points$x)) > 1) {
      model <- lm(y ~ x, data = points)
      observed_x <- range(points$x)
      fitted_y <- predict(model, newdata = data.frame(x = observed_x))
      lines(observed_x, fitted_y, col = "#B44B45", lwd = 2)
    }
  }

  get_findings <- function(points, total) {
    prefix <- paste("Responses shown:", nrow(points), "of", total, "in this selection.")
    if (nrow(points) == 0) {
      return(paste(prefix, "No complete responses for these variables."))
    }
    if (length(unique(points$x)) < 2) {
      return(paste(prefix, "A fitted line is unavailable because the explanatory variable has no variation."))
    }
    model <- lm(y ~ x, data = points)
    slope <- unname(coef(model)[2])
    unit <- switch(input$x,
      num_breaks = "One additional break per session",
      break_duration_min = "One additional minute per break",
      break_proportion_pct = "One percentage point more session time spent on breaks")
    response <- if (input$y == "memory_retention") "retention rating" else "efficiency agreement rating"
    paste(prefix,
      sprintf("%s corresponds to a %.3f-point %s in the fitted %s.",
        unit, abs(slope), if (slope >= 0) "increase" else "decrease", response),
      if (nrow(points) < 5) "Very few responses are shown, so individual answers can strongly affect the fitted line." else "",
      "These self-reported ratings show associations, not cause and effect.")
  }

  output$all_plot <- renderPlot(draw_scatter(all_points()))
  output$grade_plot <- renderPlot(draw_scatter(grade_points()))

  output$all_findings <- renderText({
    get_findings(all_points(), nrow(filtered_data()))
  })

  output$grade_findings <- renderText({
    get_findings(grade_points(), nrow(grade_band()))
  })
}

shinyApp(ui = ui, server = server)
