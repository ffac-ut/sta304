library(shiny)

source("data_filter.R")
survey <- load_survey_data("survey_public.csv")

no_break <- which(survey$num_breaks == 0)
survey$break_duration_min[no_break] <- NA_real_
total_break_min <- survey$num_breaks * survey$break_duration_min
total_break_min[no_break] <- 0

# The study session includes the time spent on breaks.
valid_share <- with(survey,
  is.finite(study_session_min) & study_session_min > 0 &
    is.finite(total_break_min) & total_break_min >= 0 &
    total_break_min < study_session_min)
survey$break_proportion_pct <- rep(NA_real_, nrow(survey))
survey$break_proportion_pct[valid_share] <-
  100 * total_break_min[valid_share] / survey$study_session_min[valid_share]

x_choices <- c(
  "Break time as a share of the study session (%)" = "break_proportion_pct",
  "Break frequency (breaks per session)" = "num_breaks",
  "Average duration per break (minutes)" = "break_duration_min"
)
y_labels <- c(
  break_helps_efficiency = "Agreement that breaks improve efficiency (1-7)",
  memory_retention = "Self-rated next-day retention (1-10)"
)
x_domains <- list(
  break_proportion_pct = c(0, 100),
  num_breaks = c(0, max(survey$num_breaks, na.rm = TRUE)),
  break_duration_min = c(0, max(survey$break_duration_min, na.rm = TRUE))
)
y_domains <- list(break_helps_efficiency = c(1, 7), memory_retention = c(1, 10))

rq1_model <- lm(break_helps_efficiency ~ num_breaks, data = rq1_data(survey))
rq2_model <- lm(memory_retention ~ break_duration_min, data = rq2_data(survey))

regression_results <- function(model, change_label, change, digits) {
  estimate <- coef(model)[2] * change
  interval <- confint(model)[2, ] * change
  p_value <- coef(summary(model))[2, "Pr(>|t|)"]

  tagList(
    h4("Linear regression results"),
    tags$table(class = "table table-condensed", style = "width: auto;",
      tags$caption("Full survey sample"),
      tags$tbody(
        tags$tr(tags$th(scope = "row", "Complete responses"), tags$td(nobs(model))),
        tags$tr(tags$th(scope = "row", change_label),
          tags$td(sprintf("%+.*f points", digits, estimate)))
      )
    ),
    tags$details(
      tags$summary("Model details"),
      tags$table(class = "table table-condensed", style = "width: auto;",
        tags$tbody(
          tags$tr(tags$th(scope = "row", "95% confidence interval"),
            tags$td(sprintf("[%.*f, %.*f] points", digits, interval[1], digits, interval[2]))),
          tags$tr(tags$th(scope = "row", "p-value"), tags$td(sprintf("%.3f", p_value)))
        )
      )
    )
  )
}

ui <- fluidPage(
  titlePanel("STA304: Study Breaks and Perceived Learning"),
  tabsetPanel(
    tabPanel("Research questions",
      tabsetPanel(
        tabPanel("RQ1: Frequency and efficiency",
          h3("Do students who take more breaks feel that breaks help them study more efficiently?"),
          p("In the full survey sample, students who took more breaks per session tended to agree slightly more that breaks helped them study efficiently. Average break length and the share of the session spent on breaks showed little relationship with those ratings."),
          regression_results(rq1_model, "Estimated difference per extra break per session", change = 1, digits = 2)
        ),
        tabPanel("RQ2: Duration and retention",
          h3("Do students who take longer breaks report remembering more the next day?"),
          p("In the full survey sample, next-day recall ratings were similar across different average break lengths and shares of time spent on breaks. Students who took breaks more often reported slightly better recall on average, and the pattern was weak."),
          regression_results(rq2_model, "Estimated difference per 10 extra minutes per break", change = 10, digits = 3)
        )
      ),
      h4("One possible explanation"),
      p("Students may have settled into break routines that suit the way they study. To see whether a different routine would help, we would need to follow the same students as they change their break habits.")
    ),
    tabPanel("Explore data",
      sidebarLayout(
        sidebarPanel(
          selectInput("a_grade", "Prior statistics course grade", choices = grade_choices),
          actionButton("a_reset", "Reset filter"),
          textOutput("a_sample_size"),
          textOutput("a_sample_note")
        ),
        mainPanel(
          fluidRow(
            column(8, selectInput("x", "Explanatory variable", choices = x_choices,
              width = "100%")),
            column(4, selectInput("point_colour", "Point colour", choices = c(
              "Navy" = "#23425A", "Teal" = "#176B60", "Purple" = "#633C8F"
            )))
          ),
          checkboxInput("zoom", "Adjust axis limits", value = FALSE),
          conditionalPanel("input.zoom",
            uiOutput("x_limits_control"),
            sliderInput("efficiency_limits", "Efficiency Y-axis range",
              min = 1, max = 7, value = y_domains$break_helps_efficiency, step = 0.5),
            sliderInput("retention_limits", "Retention Y-axis range",
              min = 1, max = 10, value = y_domains$memory_retention, step = 0.5),
            helpText("Axis ranges change the view. Fitted lines use all complete responses in the selected group.")
          ),
          plotOutput("efficiency_plot", height = "360px"),
          textOutput("efficiency_findings"),
          plotOutput("retention_plot", height = "360px"),
          textOutput("retention_findings")
        )
      )
    ),
    tabPanel("Survey responses", data_table_ui())
  )
)

server <- function(input, output, session) {
  filtered_data <- data_filter_server(input, output, session, survey)

  get_points <- function(y_column) {
    req(input$x)
    d <- filtered_data()
    points <- data.frame(x = d[[input$x]], y = d[[y_column]])
    points[complete.cases(points), , drop = FALSE]
  }

  fit_line <- function(points) {
    if (nrow(points) < 5L || length(unique(points$x)) < 2L ||
        length(unique(points$y)) < 2L) {
      return(NULL)
    }
    model <- lm(y ~ x, data = points)
    if (sum(residuals(model)^2) < .Machine$double.eps) return(NULL)
    model
  }

  efficiency_points <- reactive(get_points("break_helps_efficiency"))
  retention_points <- reactive(get_points("memory_retention"))
  efficiency_model <- reactive(fit_line(efficiency_points()))
  retention_model <- reactive(fit_line(retention_points()))

  output$x_limits_control <- renderUI({
    req(input$x)
    domain <- x_domains[[input$x]]
    sliderInput(paste0("x_limits_", input$x), "X-axis range",
      min = domain[1], max = domain[2], value = domain, step = 1)
  })

  axis_limits <- function(chosen, domain) {
    limits <- if (isTRUE(input$zoom) && !is.null(chosen)) chosen else domain
    validate(need(diff(limits) > 0, "Choose two different endpoints for each axis."))
    # Leave room at the full-range edges and respect manually chosen zoom bounds.
    padding <- 0.08 * diff(domain)
    limits + c(-padding, padding) * (limits == domain)
  }

  draw_scatter <- function(points, model, y_column, y_range, title) {
    req(input$point_colour)
    validate(need(nrow(points) > 0, "No complete responses for these variables in this group."))
    x_domain <- x_domains[[input$x]]
    x_limits <- axis_limits(input[[paste0("x_limits_", input$x)]], x_domain)
    y_limits <- axis_limits(y_range, y_domains[[y_column]])

    plot(y ~ x, data = points, main = title,
      xlab = names(x_choices)[match(input$x, x_choices)], ylab = y_labels[[y_column]],
      xlim = x_limits, ylim = y_limits, xaxs = "i", yaxs = "i",
      pch = 19, col = adjustcolor(input$point_colour, alpha.f = 0.45))

    if (!is.null(model)) {
      observed_x <- range(points$x)
      lines(observed_x, predict(model, newdata = data.frame(x = observed_x)),
        col = "#B44B45", lwd = 2)
    }
  }

  describe_scatter <- function(points, model) {
    count <- sprintf("%d of %d selected responses have values for both variables.",
      nrow(points), nrow(filtered_data()))
    if (nrow(points) == 0L) return(paste(count, "There are no complete responses for this comparison."))
    if (is.null(model)) return(paste(count,
      "A trend line needs at least five responses and enough variation in the answers."))

    r <- cor(points$x, points$y)
    if (abs(r) < 0.1) {
      trend <- "Ratings stayed roughly level across the values shown."
    } else {
      direction <- if (r > 0) "higher" else "lower"
      size <- if (abs(r) < 0.3) "slightly " else ""
      behaviour <- switch(input$x,
        break_proportion_pct = "spent more of the session on breaks",
        num_breaks = "took more breaks per session",
        break_duration_min = "took longer breaks on average")
      trend <- sprintf("Ratings tended to be %s%s among students who %s.", size, direction, behaviour)
    }
    paste(count, trend,
      if (nrow(points) < 10L) "A few responses can shift this pattern.")
  }

  output$efficiency_plot <- renderPlot({
    draw_scatter(efficiency_points(), efficiency_model(), "break_helps_efficiency",
      input$efficiency_limits, "Study efficiency")
  })
  output$retention_plot <- renderPlot({
    draw_scatter(retention_points(), retention_model(), "memory_retention",
      input$retention_limits, "Next-day retention")
  })
  output$efficiency_findings <- renderText(describe_scatter(efficiency_points(), efficiency_model()))
  output$retention_findings <- renderText(describe_scatter(retention_points(), retention_model()))
}

shinyApp(ui = ui, server = server)
