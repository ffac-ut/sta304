# Member A: shared data and filters. Requires shiny and DT.
# Source this file from app.R. See test_A.R for wiring.
load_survey_data <- function(path = "survey_public.csv") {
  d <- read.csv(path, na.strings = "", stringsAsFactors = FALSE)
  required <- c("study_session_min", "num_breaks", "break_duration_min",
    "memory_retention", "weekly_study_hours", "prior_grade_pct",
    "break_helps_efficiency", "activity_profile")
  stopifnot(all(required %in% names(d)))
  d <- d[required]
  d$activity_profile <- factor(d$activity_profile,
    levels = c("Exercise only", "Gaming only", "Neither", "Both"))
  # Support both versions of RQ1 until the team confirms the final method.
  d$break_count_group <- cut(d$num_breaks, c(-1, 0, 1, 2, 3, Inf),
    labels = c("0", "1", "2", "3", "4+"))
  d$agreement_group <- cut(d$break_helps_efficiency, c(0, 3, 4, 7),
    labels = c("Disagree (1-3)", "Neutral (4)", "Agree (5-7)"))
  d
}

grade_choices <- c("All responses" = "all", "50-59%" = "55",
  "60-69%" = "65", "70-79%" = "75", "80-89%" = "85",
  "90-100%" = "95", "Unavailable" = "missing")

data_filter_ui <- function() {
  shiny::tagList(
    shiny::selectInput("a_grade", "Prior statistics course grade",
      choices = grade_choices, selected = "all"),
    shiny::helpText("Academic background filter; not a verified demographic variable."),
    shiny::actionButton("a_reset", "Reset filter"),
    shiny::textOutput("a_sample_size"),
    shiny::textOutput("a_sample_note")
  )
}

data_table_ui <- function() {
  shiny::tagList(
    shiny::h3("Filtered survey responses"),
    shiny::p("Selected survey fields only. The table is hidden for subgroups of fewer than five respondents."),
    DT::DTOutput("a_data_table")
  )
}

# Call once inside server(). Returns the common reactive for B and C.
data_filter_server <- function(input, output, session, data) {
  shiny::observeEvent(input$a_reset, {
    shiny::updateSelectInput(session, "a_grade", selected = "all")
  })
  filtered_data <- shiny::reactive({
    choice <- input$a_grade
    if (is.null(choice) || identical(choice, "all")) return(data)
    if (identical(choice, "missing")) {
      return(data[is.na(data$prior_grade_pct), , drop = FALSE])
    }
    grade <- suppressWarnings(as.numeric(choice))
    if (is.na(grade)) return(data[FALSE, , drop = FALSE])
    data[!is.na(data$prior_grade_pct) & data$prior_grade_pct == grade,
         , drop = FALSE]
  })
  output$a_sample_size <- shiny::renderText({
    paste0("Filtered respondents: ", nrow(filtered_data()), " / ", nrow(data))
  })
  output$a_sample_note <- shiny::renderText({
    n <- nrow(filtered_data())
    if (n == 0) "No responses match this filter."
    else if (n < 5) "Very small subgroup: interpret results cautiously."
    else "Analysis-specific sample sizes may differ due to missing values."
  })
  output$a_data_table <- DT::renderDT({
    d <- filtered_data()
    shiny::validate(
      shiny::need(nrow(d) > 0, "No responses match the selected filter."),
      shiny::need(nrow(d) >= 5, "Response table hidden for subgroups smaller than five.")
    )
    # Limit individual-level fields displayed; no IDs, grade, notes or write-ins.
    cols <- c("num_breaks", "break_duration_min",
              "break_helps_efficiency", "memory_retention")
    view <- d[cols]
    names(view) <- c("Breaks per session", "Break duration (min)",
      "Efficiency agreement (1-7)", "Next-day retention (1-10)")
    DT::datatable(view, rownames = FALSE, escape = TRUE,
      options = list(pageLength = 10, lengthChange = FALSE))
  }, server = TRUE)
  filtered_data
}

# Optional shared helpers: call on filtered_data() within a reactive/render.
rq1_data <- function(d) {
  d[complete.cases(d[c("num_breaks", "break_helps_efficiency")]), , drop = FALSE]
}
rq2_data <- function(d) {
  keep <- !is.na(d$num_breaks) & d$num_breaks > 0 &
    complete.cases(d[c("break_duration_min", "memory_retention")])
  d[keep, , drop = FALSE]
}
rq3_data <- function(d) {
  keep <- !is.na(d$num_breaks) & d$num_breaks > 0 &
    complete.cases(d[c("memory_retention", "activity_profile")])
  droplevels(d[keep, , drop = FALSE])
}
