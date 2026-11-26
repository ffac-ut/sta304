# Member B: reactive plots using Member A's already-cleaned, filtered data.
b_labels <- c(num_breaks = "Breaks per study session",
  break_duration_min = "Average break duration (minutes)",
  break_proportion_pct = "Break time as a share of the session (%)",
  break_helps_efficiency = "Efficiency agreement (1-7)",
  memory_retention = "Self-rated next-day retention (1-10)")

b_points <- function(d, x, y) {
  if (x == "break_proportion_pct") {
    total <- d$num_breaks * d$break_duration_min
    total[which(d$num_breaks == 0)] <- 0
    valid <- is.finite(total) & is.finite(d$study_session_min) &
      d$study_session_min > 0 & total >= 0 & total < d$study_session_min
    d$break_proportion_pct <- NA_real_
    d$break_proportion_pct[valid] <- 100 * total[valid] / d$study_session_min[valid]
  }
  if (x == "break_duration_min") {
    d <- d[which(is.finite(d$num_breaks) & d$num_breaks > 0), , drop = FALSE]
  }
  z <- data.frame(x = d[[x]], y = d[[y]])
  z[is.finite(z$x) & is.finite(z$y), , drop = FALSE]
}
b_model <- function(z) {
  if (nrow(z) < 5 || length(unique(z$x)) < 2 || length(unique(z$y)) < 2)
    return(NULL)
  fit <- lm(y ~ x, data = z)
  if (sum(residuals(fit)^2) < .Machine$double.eps) return(NULL)
  fit
}
b_range <- function(x) {
  x <- x[is.finite(x)]
  if (!length(x)) return(c(0, 1))
  r <- range(x)
  if (diff(r) == 0) r <- r + c(-0.5, 0.5)
  r
}

bPlotUI <- function(id, default_x, default_y) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(4, shiny::selectInput(ns("x"), "Explanatory variable",
        choices = setNames(names(b_labels)[1:3], b_labels[1:3]), selected = default_x)),
      shiny::column(4, shiny::selectInput(ns("y"), "Response variable",
        choices = setNames(names(b_labels)[4:5], b_labels[4:5]), selected = default_y)),
      shiny::column(4, shiny::selectInput(ns("colour"), "Point colour",
        c("Navy" = "#23425A", "Teal" = "#176B60", "Purple" = "#633C8F")))
    ),
    shiny::checkboxInput(ns("line"), "Show fitted line", TRUE),
    shiny::checkboxInput(ns("zoom"), "Adjust axis limits", FALSE),
    shiny::conditionalPanel("input.zoom", ns = ns, shiny::uiOutput(ns("limits"))),
    shiny::helpText("Axis limits change the view only; all complete responses in the selected subgroup remain in the fitted model."),
    shiny::textOutput(ns("mode")),
    shiny::plotOutput(ns("plot"), height = "380px"),
    shiny::textOutput(ns("interpretation")),
    shiny::tableOutput(ns("statistics"))
  )
}
bPlotServer <- function(id, filtered_data, default_x, default_y) {
  shiny::moduleServer(id, function(input, output, session) {
    points <- shiny::reactive({
      shiny::req(input$x %in% names(b_labels)[1:3], input$y %in% names(b_labels)[4:5])
      b_points(filtered_data(), input$x, input$y)
    })
    model <- shiny::reactive(b_model(points()))
    output$mode <- shiny::renderText({
      if (identical(input$x, default_x) && identical(input$y, default_y))
        "Research-question view: simple linear regression."
      else "Exploratory comparison: the selected variables differ from this tab's research question."
    })
    output$limits <- shiny::renderUI({
      shiny::req(input$y)
      xr <- b_range(points()$x)
      yr <- if (input$y == "memory_retention") c(1, 10) else c(1, 7)
      shiny::tagList(
        shiny::sliderInput(session$ns("xlim"), "Horizontal axis", min = xr[1], max = xr[2], value = xr),
        shiny::sliderInput(session$ns("ylim"), "Vertical axis", min = yr[1], max = yr[2], value = yr, step = 0.5))
    })
    output$plot <- shiny::renderPlot({
      z <- points()
      shiny::validate(shiny::need(nrow(z) > 0, "No complete responses for these variables and this filter."))
      xl <- b_range(z$x)
      yl <- if (input$y == "memory_retention") c(1, 10) else c(1, 7)
      if (isTRUE(input$zoom)) {
        if (length(input$xlim) == 2) xl <- input$xlim
        if (length(input$ylim) == 2) yl <- input$ylim
      }
      shiny::validate(shiny::need(diff(xl) > 0 && diff(yl) > 0, "Choose two different axis endpoints."))
      plot(z$x, z$y, xlim = xl, ylim = yl, xlab = b_labels[[input$x]],
        ylab = b_labels[[input$y]], pch = 19,
        col = adjustcolor(if (is.null(input$colour)) "#23425A" else input$colour, alpha.f = 0.5))
      fit <- model()
      if (isTRUE(input$line) && !is.null(fit)) {
        xx <- range(z$x)
        lines(xx, predict(fit, data.frame(x = xx)), col = "#B44B45", lwd = 2)
      }
    })
    output$interpretation <- shiny::renderText({
      z <- points(); fit <- model()
      prefix <- sprintf("Complete responses: %d of %d in the selected subgroup. ", nrow(z), nrow(filtered_data()))
      if (is.null(fit)) return(paste0(prefix,
        "A fitted line is unavailable: at least five responses and variation in both variables are needed, with nonzero residual variation."))
      slope <- unname(coef(fit)[2]); p <- summary(fit)$coefficients[2, 4]
      unit <- switch(input$x, num_breaks = "one additional break per session",
        break_duration_min = "one additional minute per break",
        break_proportion_pct = "one percentage point more session time spent on breaks")
      response <- if (input$y == "memory_retention") "retention rating" else "efficiency agreement rating"
      paste0(prefix, sprintf("In this subgroup, %s corresponds to a %.3f-point %s in the fitted %s. ",
        unit, abs(slope), if (slope >= 0) "increase" else "decrease", response),
        if (p >= 0.05) "The data do not provide clear evidence of a linear association at the 5% level. " else
          "The model gives evidence of a linear association at the 5% level. ",
        "These are self-reported ratings from volunteers; the association does not establish cause and effect. Model intervals and p-values rely on linear regression assumptions; subgroup results are exploratory.")
    })
    output$statistics <- shiny::renderTable({
      fit <- model(); shiny::req(!is.null(fit))
      s <- summary(fit); ci <- confint(fit)[2, ]
      data.frame(N = nrow(points()), Slope = unname(coef(fit)[2]),
        `95% CI lower` = ci[1], `95% CI upper` = ci[2],
        `R squared` = s$r.squared, `Unadjusted p-value` = s$coefficients[2, 4],
        check.names = FALSE, row.names = NULL)
    }, digits = 4)
    list(points = points, model = model)
  })
}
memberBUI <- function(id) {
  ns <- shiny::NS(id)
  shiny::tabsetPanel(
    shiny::tabPanel("RQ1: Frequency and efficiency",
      bPlotUI(ns("rq1"), "num_breaks", "break_helps_efficiency")),
    shiny::tabPanel("RQ2: Duration and retention",
      bPlotUI(ns("rq2"), "break_duration_min", "memory_retention"))
  )
}
memberBServer <- function(id, filtered_data) {
  shiny::moduleServer(id, function(input, output, session) {
    list(rq1 = bPlotServer("rq1", filtered_data, "num_breaks", "break_helps_efficiency"),
      rq2 = bPlotServer("rq2", filtered_data, "break_duration_min", "memory_retention"))
  })
}
