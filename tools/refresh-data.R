# Run from the Shiny project with pharmaverseadam 1.4.0 installed.
stopifnot(packageVersion("pharmaverseadam") == "1.4.0")
columns <- list(
  adsl = c("USUBJID", "TRT01P", "TRT01A", "SAFFL", "AGE", "SEX", "RACE"),
  adtte_onco = c("USUBJID", "ASEQ", "PARAMCD", "AVAL", "CNSR", "EVNTDESC", "CNSDTDSC", "SRCDOM", "SRCVAR", "SRCSEQ"),
  adrs_onco = c("USUBJID", "ASEQ", "PARAMCD", "AVALC", "ANL01FL", "RSSEQ"),
  adae = c("USUBJID", "AESEQ", "AEBODSYS", "AEDECOD", "ASEV", "AESER", "TRTEMFL", "ASTDY")
)
dir.create("data", showWarnings = FALSE)
for (domain in names(columns)) {
  input <- getExportedValue("pharmaverseadam", domain)
  output <- input[, columns[[domain]]]
  write.csv(output, file.path("data", paste0(domain, ".csv")), row.names = FALSE, na = "")
}
