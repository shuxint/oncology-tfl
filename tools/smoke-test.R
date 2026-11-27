# Run from the Shiny project: Rscript tools/smoke-test.R
options(sass.cache = FALSE)
app <- source("app.R", local = TRUE)$value

shiny::testServer(app, {
  session$setInputs(views = "overview", arms = names(arm_colors), sex = "all", endpoint = "PFS", listing = "adsl")
  stopifnot(nrow(planned()) == 254L, nrow(actual()) == 254L, nrow(events()) == 1122L,
    sum(endpoint_records()$CNSR == 0) == 6L, nrow(response_records()) == 254L,
    sum(response_records()$BOR %in% c("CR", "PR")) == 4L,
    nrow(listing_records()) == 254L,
    unname(vapply(endpoint_fit()$risk, function(x) x[[1]], integer(1))) == c(84, 84, 86),
    identical(output$page_heading, "Study overview"))
  for (id in c("metrics", "overview_legend", "overview_km", "overview_risk", "endpoint_summary", "overview_safety", "baseline",
    "efficacy_legend", "efficacy_km", "efficacy_risk", "endpoint_note", "response",
    "safety_legend", "ae_chart", "safety", "listing_table")) {
    stopifnot(!is.null(output[[id]]))
  }
  stopifnot(grepl("1122|1,122", output$metrics$html))
  endpoint_totals <- read.csv(output$endpoint_summary_csv)
  safety_incidence <- read.csv(output$overview_safety_csv)
  stopifnot(nrow(endpoint_totals) == 3L, sum(endpoint_totals$Events) == 6L,
    all(endpoint_totals$Events + endpoint_totals$Censored == endpoint_totals$N),
    safety_incidence$N == c(72, 96, 86), safety_incidence$With.TEAE == c(68, 84, 65))
  stopifnot(nrow(read.csv(output$baseline_csv)) == 5L,
    nrow(read.csv(output$response_csv)) == 8L,
    nrow(read.csv(output$safety_csv)) == 4L,
    nrow(read.csv(output$ae_terms_csv)) == 24L)
  session$setInputs(views = "efficacy", endpoint = "OS", show_censors = TRUE, listing = "adtte")
  stopifnot(sum(endpoint_records()$CNSR == 0) == 3L,
    nrow(listing_records()) == 508L, grepl("3 events", output$endpoint_note$html),
    grepl("OS events", output$metrics$html), !is.null(output$efficacy_km),
    identical(output$page_heading, "Efficacy"))
  stopifnot(all(read.csv(output$endpoint_csv)$PARAMCD == "OS"),
    identical(read.csv(output$overview_endpoint_csv), read.csv(output$endpoint_csv)),
    nrow(read.csv(output$listing_csv)) == 508L)
  session$setInputs(arms = "High dose", sex = "F", listing = "adae")
  stopifnot(nrow(planned()) != nrow(actual()), all(planned()$SEX == "F"),
    all(actual()$TRT01A == "Xanomeline High Dose"), all(listing_records()$TRTEMFL == "Y"),
    identical(names(safety()), c("Measure", "High dose")))
  session$setInputs(arms = character())
  stopifnot(!nrow(planned()), !nrow(actual()), grepl("Participants", output$metrics$html))
})

message("Shiny server smoke test passed.")
