library(shiny)

source("R/analysis.R", local = TRUE)
source("R/views.R", local = TRUE)
trial <- read_trial()
sections <- c(overview = "Study overview", efficacy = "Efficacy", safety = "Safety",
  listings = "Subject listings", guide = "Dataset guide")

ui <- bslib::page_fluid(
  theme = bslib::bs_theme(version = 5, primary = "#235a8b", base_font = "system-ui"),
  title = "Oncology TFL | Clinical Reporting", lang = "en",
  tags$head(tags$link(rel = "stylesheet", href = "dashboard.css")),
  tags$header(class = "report-header",
    div(class = "site-width masthead", strong("Oncology TFL"), span("CDISCPILOT01"))),
  tags$main(class = "site-width workspace-body", id = "main-content",
    bslib::navset_underline(id = "views", selected = "overview",
      header = tagList(
        h1(class = "page-heading", textOutput("page_heading", inline = TRUE)),
        div(class = "cohort-bar", role = "group", `aria-label` = "Cohort and endpoint filters",
          selectizeInput("arms", "Treatment arms", choices = names(arm_colors),
            selected = names(arm_colors), multiple = TRUE,
            options = list(plugins = list("remove_button"), placeholder = "Select treatment arms")),
          selectInput("sex", "Sex", choices = c("All participants" = "all", "Female" = "F", "Male" = "M")),
          conditionalPanel("input.views === 'overview' || input.views === 'efficacy'", class = "endpoint-controls",
            selectInput("endpoint", "Survival endpoint", choices = endpoints, selected = "PFS"),
            checkboxInput("show_censors", "Show censor marks", FALSE)),
          actionButton("reset_cohort", "Reset cohort", class = "reset-btn"))),
      bslib::nav_panel(sections[["overview"]], value = "overview",
        uiOutput("metrics", class = "metrics-grid"),
        div(class = "overview-grid",
          panel("Kaplan–Meier estimates",
            uiOutput("overview_legend"), plotly::plotlyOutput("overview_km", height = "300px"),
            uiOutput("overview_risk"), action = download_link("overview_endpoint_csv", "Records CSV")),
          div(
            panel("Endpoint summary", uiOutput("endpoint_summary"),
              action = download_link("endpoint_summary_csv")),
            panel("TEAE incidence", uiOutput("overview_safety"),
              action = download_link("overview_safety_csv")))
        ),
        panel("Baseline characteristics",
          uiOutput("baseline"), action = download_link("baseline_csv"))
      ),
      bslib::nav_panel(sections[["efficacy"]], value = "efficacy",
        panel("Kaplan–Meier estimates",
          uiOutput("efficacy_legend"), plotly::plotlyOutput("efficacy_km", height = "350px"),
          uiOutput("efficacy_risk"), uiOutput("endpoint_note"), action = download_link("endpoint_csv", "Endpoint CSV")),
        panel("Best overall response",
          uiOutput("response"), p(class = "panel-note",
            "All selected participants are in the denominator. Missing response and not evaluable (NE) are retained as distinct categories."),
          action = download_link("response_csv"))
      ),
      bslib::nav_panel(sections[["safety"]], value = "safety",
        panel("Most common preferred terms",
          uiOutput("safety_legend"), plotly::plotlyOutput("ae_chart", height = "395px"),
          action = download_link("ae_terms_csv")),
        panel("Treatment-emergent adverse event summary",
          uiOutput("safety"), p(class = "panel-note",
            "Seriousness uses AESER. Severe intensity uses ASEV. Each participant is counted once per measure."),
          action = download_link("safety_csv"))
      ),
      bslib::nav_panel(sections[["listings"]], value = "listings",
        panel("Analysis records",
          div(class = "listing-choice", selectInput("listing", "Listing", choices = c(
            "ADSL · Participant characteristics" = "adsl", "ADTTE_ONCO · Time to event" = "adtte",
            "ADRS_ONCO · Best overall response" = "adrs", "ADAE · Treatment-emergent events" = "adae"))),
          DT::DTOutput("listing_table"), action = download_link("listing_csv", "Cohort CSV"))
      ),
      bslib::nav_panel(sections[["guide"]], value = "guide",
        panel("Source and scope",
          div(class = "guide-content",
            p("The data come from Pharmaverse ADaM version 1.4.0. CDISCPILOT01 combines base CDISC pilot records with template-generated oncology test endpoints. The analysis groups and treatment names are demonstration labels."),
            tags$a("View the upstream Pharmaverse datasets", href = "https://pharmaverse.github.io/pharmaverseadam/", target = "_blank", rel = "noopener"),
            tags$dl(
              tags$dt("ADSL · Cohort and baseline"), tags$dd("One record per participant. SAFFL = Y defines the common demonstration cohort. TRT01P assigns efficacy arms. TRT01A assigns safety arms."),
              tags$dt("ADTTE_ONCO · Survival"), tags$dd("Use one record per USUBJID and endpoint. AVAL is time in days. CNSR = 0 indicates an event. At-risk counts include participants with AVAL equal to the displayed day. NR marks a median that the Kaplan–Meier curve did not reach."),
              tags$dt("ADRS_ONCO · Response"), tags$dd("Use the BOR record with ANL01FL = Y per participant. Missing outcomes remain in the denominator. CR or PR is the observed response count within that denominator."),
              tags$dt("ADAE · Safety"), tags$dd("Include records with TRTEMFL = Y. The chart ranks up to eight MedDRA preferred terms by pooled participant count. Rates count unique participants per term within each selected actual arm."))))
      )
    )
  )
)

server <- function(input, output, session) {
  output$page_heading <- renderText(sections[[if (is.null(input$views)) "overview" else input$views]])
  observeEvent(input$reset_cohort, {
    updateSelectizeInput(session, "arms", selected = names(arm_colors))
    updateSelectInput(session, "sex", selected = "all")
  })

  selected_sex <- reactive(if (identical(input$sex, "all")) c("F", "M") else input$sex)
  planned <- reactive(cohort_data(trial, input$arms, selected_sex(), "planned"))
  actual <- reactive(cohort_data(trial, input$arms, selected_sex(), "actual"))
  events <- reactive(teae_data(trial, actual()))
  endpoint_records <- reactive(tte_data(trial, planned(), req(input$endpoint)))
  risk_times <- seq(0L, 210L, by = 42L)
  endpoint_fit <- reactive(fit_survival(blank_cohort(endpoint_records()), risk_times))
  baseline <- reactive(baseline_table(blank_cohort(planned())))
  response_records <- reactive(response_data(trial, blank_cohort(planned())))
  responses <- reactive(response_table(response_records()))
  safety <- reactive(safety_table(events(), blank_cohort(actual())))
  incidence <- reactive(teae_incidence(events(), blank_cohort(actual())))
  preferred_terms <- reactive(ae_terms(events(), blank_cohort(actual())))

  output$metrics <- renderUI({
    arms <- length(unique(planned()$Arm))
    tagList(metric("Participants", nrow(planned())), metric("Treatment arms", arms),
      metric(paste(input$endpoint, "events"), sum(endpoint_records()$CNSR == 0)),
      metric("TEAE records", format(nrow(events()), big.mark = ",")))
  })
  output$overview_legend <- renderUI(arm_key(names(endpoint_fit()$curves), lines = TRUE))
  output$overview_km <- plotly::renderPlotly(km_plot(endpoint_fit(), isTRUE(input$show_censors)))
  output$overview_risk <- renderUI(risk_table(endpoint_fit()))
  output$efficacy_legend <- renderUI(arm_key(names(endpoint_fit()$curves), lines = TRUE))
  output$efficacy_km <- plotly::renderPlotly(km_plot(endpoint_fit(), isTRUE(input$show_censors)))
  output$efficacy_risk <- renderUI(risk_table(endpoint_fit()))
  output$endpoint_note <- renderUI({
    x <- blank_cohort(endpoint_records())
    p(class = "panel-note",
      sprintf("%d events and %d censored records among %d selected participants.", sum(x$CNSR == 0), sum(x$CNSR == 1), nrow(x)))
  })

  output$endpoint_summary <- renderUI({
    data <- endpoint_fit()$summary
    median_days <- data[["Median (days)"]]
    data[["Median (days)"]] <- ifelse(is.na(median_days), "NR", median_days)
    note <- if (anyNA(median_days)) "Planned arm · NR = median not reached" else "Planned arm"
    tagList(compact_table(data), p(class = "panel-note", note))
  })
  output$overview_safety <- renderUI({
    data <- incidence()
    data$Rate <- sprintf("%.1f%%", data$Rate)
    tagList(compact_table(data), p(class = "panel-note", "Participants with at least one TEAE, by actual arm."))
  })
  output$safety_legend <- renderUI(arm_key(actual()$Arm))
  output$ae_chart <- plotly::renderPlotly(ae_plot(blank_cohort(preferred_terms())))
  output$baseline <- renderUI(compact_table(baseline()))
  output$response <- renderUI(compact_table(responses()))
  output$safety <- renderUI(compact_table(safety()))

  listing_records <- reactive({
    switch(req(input$listing),
      adsl = blank_cohort(planned())[, c("USUBJID", "Arm", "TRT01P", "TRT01A", "AGE", "SEX", "RACE", "SAFFL")],
      adtte = attach_arm(subset(trial$adtte_onco, PARAMCD %in% c("PFS", "OS")), blank_cohort(planned())),
      adrs = response_records(),
      adae = events())
  })
  output$listing_table <- DT::renderDT(listing_table(blank_cohort(listing_records())))

  csv <- function(name, data) {
    downloadHandler(filename = function() paste0(name(), ".csv"),
      content = function(file) write.csv(data(), file, row.names = FALSE, na = ""), contentType = "text/csv")
  }
  output$baseline_csv <- csv(function() "tfl_baseline", baseline)
  output$response_csv <- csv(function() "tfl_best_overall_response", responses)
  endpoint_filename <- function() paste0("tfl_adtte_", tolower(input$endpoint))
  output$endpoint_csv <- csv(endpoint_filename, endpoint_records)
  output$overview_endpoint_csv <- csv(endpoint_filename, endpoint_records)
  output$endpoint_summary_csv <- csv(function() paste0(endpoint_filename(), "_summary"),
    reactive(endpoint_fit()$summary))
  output$overview_safety_csv <- csv(function() "tfl_teae_incidence", incidence)
  output$safety_csv <- csv(function() "tfl_teae_summary", safety)
  output$ae_terms_csv <- csv(function() "tfl_teae_preferred_terms", preferred_terms)
  output$listing_csv <- csv(function() paste0("tfl_listing_", input$listing), listing_records)
}

shinyApp(ui, server)
