# ==============================================================================
# Shared read-only access to approved PostgreSQL results
# ==============================================================================

read_approved_results <- function() {
  con <- connect_stage_c_postgresql()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, paste(
      "SET TRANSACTION ISOLATION LEVEL REPEATABLE READ, READ ONLY"
    ))
    list(
      indicators = DBI::dbGetQuery(con, paste(
        "SELECT indicator_code, indicator_label, indicator_order",
        "FROM monitoreo_cdes.indicators ORDER BY indicator_order"
      )),
      distribution_concentration_ingpc = DBI::dbGetQuery(con, paste(
        "SELECT period_code, indicator_code, decile, measure, value",
        "FROM monitoreo_cdes.distribution_concentration_ingpc",
        "ORDER BY period_code, indicator_code COLLATE \"C\", decile, measure COLLATE \"C\""
      ))
    )
  })
}

validate_approved_results <- function(records) {
  indicators <- records$indicators
  results <- records$distribution_concentration_ingpc
  stopifnot(
    identical(names(indicators), c("indicator_code", "indicator_label", "indicator_order")),
    identical(names(results), c("period_code", "indicator_code", "decile", "measure", "value")),
    nrow(indicators) > 0L, nrow(results) > 0L,
    !anyNA(indicators), !anyNA(results),
    is.character(indicators$indicator_code),
    is.character(indicators$indicator_label),
    is.integer(indicators$indicator_order),
    is.character(results$period_code),
    is.character(results$indicator_code),
    is.integer(results$decile), is.character(results$measure),
    is.double(results$value), all(is.finite(results$value)),
    !anyDuplicated(indicators$indicator_code),
    !anyDuplicated(indicators$indicator_order),
    !anyDuplicated(results[c("period_code", "indicator_code", "decile", "measure")]),
    all(results$indicator_code %in% indicators$indicator_code),
    all(grepl("^[0-9]{4}_(0[1-9]|1[0-2])$", results$period_code)),
    all(results$decile %in% 0:10),
    all(results$measure %in% c("Population", "Percentage", "Income_Millions", "Participation")),
    all(as.numeric(table(results$period_code)) == nrow(indicators) * 11L * 4L)
  )
  invisible(TRUE)
}
