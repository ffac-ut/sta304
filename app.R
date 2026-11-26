library(shiny)

survey <- read.csv("survey_public.csv", na.strings = c("", "NA"))

no_break <- which(survey$num_breaks == 0)
survey$break_duration_min[no_break] <- NA_real_
total_break_min <- with(survey, num_breaks * break_duration_min)
total_break_min[no_break] <- 0

# The session duration includes breaks. Use only valid session and break times.
valid_proportion <- with(survey,
  is.finite(study_session_min) & study_session_min > 0 &
    is.finite(total_break_min) & total_break_min >= 0 &
    total_break_min < study_session_min)
survey$break_proportion_pct <- NA_real_
survey$break_proportion_pct[valid_proportion] <-
  100 * total_break_min[valid_proportion] / survey$study_session_min[valid_proportion]

grade_band <- subset(survey, prior_grade_pct == 85)

x_choices <- c(
  "Break time as a share of the study session (%)" = "break_proportion_pct",
  "Break frequency (breaks per session)" = "num_breaks",
  "Average duration per break (minutes)" = "break_duration_min"
)

y_choices <- c(
  "Self-rated next-day retention (1-10)" = "memory_retention",
  "Agreement that breaks improve efficiency (1-7)" = "break_helps_efficiency"
)

all_findings <- c(
  memory_retention = paste(
    "Next-day recall ratings changed very little across break lengths or shares of session time spent on breaks.",
    "Students who took breaks more often reported slightly better recall on average."
  ),
  break_helps_efficiency = paste(
    "Students who took breaks more often tended to agree slightly more that breaks helped their studying.",
    "Time spent on breaks as a share of the session and average break length showed little relationship with these ratings."
  )
)

grade_findings <- c(
  memory_retention = paste(
    "In this group, students who took longer or more frequent breaks, or spent more of the session on breaks,",
    "tended to report lower next-day recall. Each comparison uses just three to five responses, so individual answers can shift the pattern."
  ),
  break_helps_efficiency = paste(
    "In this group, efficiency ratings were slightly higher among students who took more breaks or spent more of the session on breaks.",
    "Ratings were lower at the longer of the two break lengths reported. Each comparison uses just three to five responses."
  )
)

ui <- fluidPage(
  titlePanel("STA304: Study Breaks and Study Efficiency"),
  selectInput("x", "Explanatory variable", choices = x_choices),
  selectInput("y", "Response variable", choices = y_choices),
  selectInput("point_colour", "Point colour", choices = c(
    "Navy" = "#23425A",
    "Teal" = "#176B60",
    "Purple" = "#633C8F"
  )),
  tabsetPanel(
    tabPanel("All respondents", plotOutput("all_plot"), textOutput("all_findings")),
    tabPanel("Prior statistics grade 80-89%", plotOutput("grade_plot"), textOutput("grade_findings"))
  )
)

server <- function(input, output) {
  get_plot_data <- function(data) {
    req(input$x, input$y)
    points <- data.frame(x = data[[input$x]], y = data[[input$y]])
    points[complete.cases(points), , drop = FALSE]
  }

  all_points <- reactive(get_plot_data(survey))
  grade_points <- reactive(get_plot_data(grade_band))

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

  output$all_plot <- renderPlot(draw_scatter(all_points()))
  output$grade_plot <- renderPlot(draw_scatter(grade_points()))

  output$all_findings <- renderText({
    paste("Responses shown:", nrow(all_points()), "of", nrow(survey), "\u2014", all_findings[[input$y]])
  })

  output$grade_findings <- renderText({
    paste("Responses shown:", nrow(grade_points()), "of", nrow(grade_band), "\u2014", grade_findings[[input$y]])
  })
}

shinyApp(ui = ui, server = server)
