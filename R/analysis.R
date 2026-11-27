# Input data and analysis sets -------------------------------------------------

read_trial <- function(data_dir = "data") {
  domains <- c("adsl", "adtte_onco", "adrs_onco", "adae")
  data <- setNames(lapply(domains, function(domain) {
    read.csv(file.path(data_dir, paste0(domain, ".csv")), na.strings = "")
  }), domains)
  stopifnot(!anyDuplicated(data$adsl$USUBJID),
    all(vapply(data[-1], function(x) all(x$USUBJID %in% data$adsl$USUBJID), logical(1))))
  data
}

arm_labels <- c("Xanomeline High Dose" = "High dose", "Xanomeline Low Dose" = "Low dose", "Placebo" = "Placebo")
arm_colors <- c("High dose" = "#185184", "Low dose" = "#4478a6", "Placebo" = "#606c78")
arm_lines <- c("High dose" = "solid", "Low dose" = "dash", "Placebo" = "dot")
endpoints <- c("Progression-free survival" = "PFS", "Overall survival" = "OS")
response_levels <- c("CR", "PR", "SD", "PD", "NON-CR/NON-PD", "NE", "Missing")

cohort_data <- function(trial, arms, sex, basis = c("planned", "actual")) {
  column <- if (match.arg(basis) == "planned") "TRT01P" else "TRT01A"
  data <- subset(trial$adsl, SAFFL == "Y" & SEX %in% sex)
  data$Arm <- unname(arm_labels[data[[column]]])
  data[data$Arm %in% arms, , drop = FALSE]
}

attach_arm <- function(records, cohort) {
  index <- match(records$USUBJID, cohort$USUBJID)
  keep <- !is.na(index)
  records <- records[keep, , drop = FALSE]
  records$Arm <- cohort$Arm[index[keep]]
  records
}

tte_data <- function(trial, cohort, endpoint) {
  records <- attach_arm(trial$adtte_onco, cohort)
  records <- records[records$PARAMCD == endpoint, , drop = FALSE]
  stopifnot(!anyDuplicated(records$USUBJID), all(records$CNSR %in% c(0, 1)),
    all(is.finite(records$AVAL) & records$AVAL >= 0))
  records
}

response_data <- function(trial, cohort) {
  bor <- subset(trial$adrs_onco, PARAMCD == "BOR" & ANL01FL == "Y")
  stopifnot(!anyDuplicated(bor$USUBJID))
  index <- match(cohort$USUBJID, bor$USUBJID)
  response <- bor$AVALC[index]
  response[is.na(response) | response == "MISSING"] <- "Missing"
  stopifnot(all(response %in% response_levels))
  data.frame(USUBJID = cohort$USUBJID, Arm = cohort$Arm, ASEQ = bor$ASEQ[index],
    BOR = response, RSSEQ = bor$RSSEQ[index])
}

teae_data <- function(trial, cohort) {
  attach_arm(subset(trial$adae, TRTEMFL == "Y"), cohort)
}

# Tables ---------------------------------------------------------------------

count_pct <- function(count, total) sprintf("%d (%.1f%%)", count, 100 * count / total)

baseline_table <- function(cohort) {
  result <- data.frame(Characteristic = c("Participants", "Age, mean (SD)",
    "Age, median [min, max]", "Female", "Male"))
  for (arm in names(arm_colors)) {
    x <- cohort[cohort$Arm == arm, , drop = FALSE]
    if (!nrow(x)) next
    age <- x$AGE[!is.na(x$AGE)]
    age_mean <- if (length(age) > 1L) sprintf("%.1f (%.1f)", mean(age), sd(age)) else
      if (length(age)) sprintf("%.1f (—)", age) else "—"
    age_range <- if (length(age)) sprintf("%.1f [%g, %g]", median(age), min(age), max(age)) else "—"
    result[[arm]] <- c(nrow(x), age_mean, age_range,
      count_pct(sum(x$SEX == "F", na.rm = TRUE), nrow(x)), count_pct(sum(x$SEX == "M", na.rm = TRUE), nrow(x)))
  }
  result
}

response_table <- function(data) {
  result <- data.frame(Response = c(response_levels, "CR or PR"))
  for (arm in names(arm_colors)) {
    x <- data$BOR[data$Arm == arm]
    if (!length(x)) next
    counts <- as.integer(table(factor(x, levels = response_levels)))
    result[[arm]] <- count_pct(c(counts, sum(x %in% c("CR", "PR"))), length(x))
  }
  result
}

safety_table <- function(events, cohort) {
  result <- data.frame(Measure = c("At least one TEAE", "At least one serious TEAE",
    "At least one severe TEAE", "TEAE records"))
  for (arm in names(arm_colors)) {
    total <- sum(cohort$Arm == arm)
    if (!total) next
    x <- events[events$Arm == arm, , drop = FALSE]
    counts <- c(length(unique(x$USUBJID)), length(unique(x$USUBJID[x$AESER %in% "Y"])),
      length(unique(x$USUBJID[x$ASEV %in% "SEVERE"])))
    result[[arm]] <- c(count_pct(counts, total), nrow(x))
  }
  result
}

teae_incidence <- function(events, cohort) {
  arms <- intersect(names(arm_colors), cohort$Arm)
  total <- vapply(arms, function(arm) sum(cohort$Arm == arm), integer(1))
  count <- vapply(arms, function(arm) length(unique(events$USUBJID[events$Arm == arm])), integer(1))
  data.frame(Arm = arms, N = unname(total), `With TEAE` = unname(count),
    Rate = unname(100 * count / total), check.names = FALSE)
}

ae_terms <- function(events, cohort, limit = 8L) {
  valid <- events[!is.na(events$AEDECOD), c("USUBJID", "AEDECOD", "Arm")]
  distinct <- unique(valid)
  pooled <- sort(table(distinct$AEDECOD), decreasing = TRUE)
  terms <- head(names(pooled), limit)
  grid <- expand.grid(Term = terms, Arm = intersect(names(arm_colors), cohort$Arm), stringsAsFactors = FALSE)
  grid$Participants <- vapply(seq_len(nrow(grid)), function(i) {
    sum(distinct$AEDECOD == grid$Term[i] & distinct$Arm == grid$Arm[i])
  }, integer(1))
  grid$Denominator <- as.integer(table(cohort$Arm)[grid$Arm])
  grid$Percent <- 100 * grid$Participants / grid$Denominator
  grid
}

# Kaplan–Meier results -------------------------------------------------------

fit_survival <- function(data, risk_times) {
  groups <- split(data, factor(data$Arm, levels = names(arm_colors)), drop = TRUE)
  fits <- lapply(groups, function(x) survival::survfit(survival::Surv(AVAL, CNSR == 0) ~ 1, data = x))
  curves <- lapply(fits, function(fit) {
    data.frame(Day = c(0, fit$time), Survival = c(1, fit$surv),
      Censored = c(0L, fit$n.censor), Risk = c(fit$n, fit$n.risk))
  })
  at_risk <- lapply(groups, function(x) vapply(risk_times, function(day) sum(x$AVAL >= day), integer(1)))
  report <- data.frame(Arm = names(fits), N = vapply(fits, function(fit) fit$n, numeric(1)),
    Events = vapply(fits, function(fit) sum(fit$n.event), numeric(1)),
    Censored = vapply(fits, function(fit) sum(fit$n.censor), numeric(1)),
    `Median (days)` = vapply(fits, function(fit) summary(fit)$table[["median"]], numeric(1)),
    check.names = FALSE, row.names = NULL)
  list(curves = curves, risk = at_risk, times = risk_times, summary = report)
}
