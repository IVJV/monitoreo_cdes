# ==============================================================================
# Stage C04 — Preparation of records for historical persistence
# ==============================================================================
# Reuses the B02 catalog and the unrounded numeric outputs from C02 and C03.
# This transformation does not calculate indicators, open a connection or
# publish results. The existing C04 release gate remains mandatory for writing.

prepare_stage_c_storage_records <- function(context) {
  if (!is.list(context))
    stop("Se requiere el contexto del RAP para preparar los registros.")

  period <- context$stage_A01$period_metadata$period_code
  if (!is.character(period) || length(period) != 1L || is.na(period) ||
      !grepl("^[0-9]{4}_(0[1-9]|1[0-2])$", period) ||
      !identical(period, context$stage_C01$period_file))
    stop("El código del período de A01 no corresponde al recibido en C01.")

  # Preserve the indicator codes, labels and presentation order from B02.
  catalog <- context$stage_B02$population_classification_table_num
  if (!is.data.frame(catalog) || nrow(catalog) != 16L ||
      !all(c("Variable", "Category", "Order") %in% names(catalog)) ||
      !is.numeric(catalog$Order) || anyNA(catalog$Order) ||
      !identical(sort(as.numeric(catalog$Order)), as.numeric(1:16)))
    stop("El catálogo de B02 no contiene los 16 indicadores ordenados.")

  catalog <- catalog[order(catalog$Order), , drop = FALSE]
  indicators <- data.frame(
    indicator_code = as.character(catalog$Variable),
    indicator_label = as.character(catalog$Category),
    indicator_order = as.integer(catalog$Order),
    stringsAsFactors = FALSE
  )
  if (anyNA(indicators) || any(!nzchar(indicators$indicator_code)) ||
      any(!nzchar(indicators$indicator_label)) ||
      anyDuplicated(indicators$indicator_code))
    stop("El catálogo de indicadores de B02 contiene códigos o etiquetas inválidos.")

  # Map the existing decile labels to the physical model: Total = 0.
  decile_labels <- c("Total", paste("Decil", 1:10))
  expected_keys <- as.vector(outer(
    indicators$indicator_code, 0:10, paste, sep = ":"
  ))

  prepare_measures <- function(data, measures) {
    required <- c("Periodo", "Variable", "Indicator", "Decile", measures)
    if (!is.data.frame(data) || nrow(data) != 176L ||
        !all(required %in% names(data)))
      stop("La tabla numérica no contiene las 176 combinaciones esperadas.")

    codes <- as.character(data$Variable)
    deciles <- match(as.character(data$Decile), decile_labels) - 1L
    keys <- paste(codes, deciles, sep = ":")
    catalog_rows <- match(codes, indicators$indicator_code)

    if (anyNA(catalog_rows) || anyNA(deciles) || anyDuplicated(keys) ||
        !setequal(keys, expected_keys) ||
        anyNA(data$Periodo) ||
        !all(as.character(data$Periodo) == context$stage_C01$period_excel) ||
        !identical(as.character(data$Indicator),
                   indicators$indicator_label[catalog_rows]))
      stop("Las combinaciones de período, indicador o decil no son consistentes.")

    if (!all(vapply(data[measures], function(x) {
      is.numeric(x) && all(is.finite(x))
    }, logical(1))))
      stop("Las medidas estadísticas contienen valores no numéricos o no finitos.")

    do.call(rbind, lapply(measures, function(measure_name) {
      data.frame(
        period_code = period,
        indicator_code = codes,
        decile = deciles,
        measure = measure_name,
        value = as.numeric(data[[measure_name]]),
        stringsAsFactors = FALSE
      )
    }))
  }

  # Reshape the four statistical measures without rounding or recalculation.
  results <- rbind(
    prepare_measures(
      context$stage_C02$population_distribution_table_num,
      c("Population", "Percentage")
    ),
    prepare_measures(
      context$stage_C03$income_concentration_table_num,
      c("Income_Millions", "Participation")
    )
  )
  if (nrow(results) != 704L ||
      anyDuplicated(results[c("period_code", "indicator_code", "decile", "measure")]))
    stop("La preparación no produjo los 704 registros únicos esperados.")

  rownames(results) <- NULL
  list(
    indicators = indicators,
    distribution_concentration_ingpc = results
  )
}

# ==============================================================================
# Stage C04 — Transactional persistence of approved statistical results
# ==============================================================================
# No existing period or indicator catalog is overwritten; historical revision
# policy is pending. Authorization and numeric evidence are checked before writing.

# One connection configuration for production and integration QA.
connect_stage_c_postgresql <- function() {
  vars <- c("PGHOST", "PGPORT", "PGDATABASE", "PGUSER", "PGPASSWORD",
            "PGSSLMODE", "PGCHANNELBINDING")
  if (!all(nzchar(Sys.getenv(vars))) ||
      !identical(Sys.getenv("PGDATABASE"), "monitoreo_cdes") ||
      !identical(Sys.getenv("PGSSLMODE"), "require") ||
      !identical(Sys.getenv("PGCHANNELBINDING"), "require"))
    stop("Configuración PostgreSQL incompleta o incompatible con monitoreo_cdes.")

  DBI::dbConnect(RPostgres::Postgres(),
                 dbname = Sys.getenv("PGDATABASE"), connect_timeout = 15)
}

persist_stage_c_results <- function(context, con = NULL) {
  approved <- context$stage_C04
  evidence <- approved$validation_evidence
  expected_checks <- c(
    "table1_total_consistency", "table2_total_consistency",
    "table1_decile_consistency", "table2_decile_consistency"
  )
  if (!isTRUE(approved$verification_approved) ||
      !isTRUE(approved$stage_passed) ||
      !isTRUE(approved$total_discrepancies == 0L) ||
      !identical(approved$stage_id, "C04_table_output_verification") ||
      !is.data.frame(evidence) || nrow(evidence) != 4L ||
      !all(c("stage_id", "check_id", "passed") %in% names(evidence)) ||
      !identical(sort(evidence$check_id), sort(expected_checks)) ||
      !isTRUE(all(evidence$stage_id == approved$stage_id)) ||
      !is.logical(evidence$passed) || anyNA(evidence$passed) ||
      !all(evidence$passed))
    stop("Persistencia no autorizada: la Etapa C04 no ha superado sus controles.")

  records <- prepare_stage_c_storage_records(context)
  indicators <- records$indicators
  results <- records$distribution_concentration_ingpc
  period <- unique(results$period_code)

  # Confirm that the values to be stored are exactly the observed values
  # recorded in the approved C04 evidence, not independently recalculated values.
  observed_columns <- c(Population = "Population_Table1",
                        Percentage = "Percentage_Table1",
                        Income_Millions = "Income_Millions_Table2",
                        Participation = "Participation_Table2")
  for (decile_group in c("total", "decile")) {
    is_total <- identical(decile_group, "total")
    checked <- if (is_total) approved$total_verification else approved$decile_verification
    required <- c("Variable", unname(observed_columns),
                  if (!is_total) "ningpc")
    if (!is.data.frame(checked) || nrow(checked) != (if (is_total) 16L else 160L) ||
        !all(required %in% names(checked)))
      stop("La evidencia numérica de C04 está incompleta.")
    checked_keys <- paste(checked$Variable,
                          if (is_total) 0L else checked$ningpc, sep = ":")
    if (anyNA(checked[required]) || anyDuplicated(checked_keys))
      stop("La evidencia numérica de C04 no identifica registros únicos.")
    for (measure_name in names(observed_columns)) {
      selected <- results[results$measure == measure_name &
                            (results$decile == 0L) == is_total, , drop = FALSE]
      keys <- paste(selected$indicator_code, selected$decile, sep = ":")
      idx <- match(keys, checked_keys)
      if (anyNA(idx) || !isTRUE(all(selected$value ==
                    checked[[observed_columns[[measure_name]]]][idx])))
        stop("Los valores preparados no corresponden a los verificados en C04.")
    }
  }

  # When no connection is supplied, own its entire lifecycle. This occurs
  # only after the C04 authorization and numeric evidence checks above.
  if (is.null(con)) {
    con <- connect_stage_c_postgresql()
    on.exit(DBI::dbDisconnect(con), add = TRUE)
  }
  if (!DBI::dbIsValid(con)) stop("Se requiere una conexión PostgreSQL válida.")

  # Compare rows by their physical keys rather than database return order.
  same_records <- function(actual, expected, keys) {
    if (!identical(names(actual), names(expected)) ||
        nrow(actual) != nrow(expected) || anyNA(actual)) return(FALSE)
    row_key <- function(data) do.call(paste, c(unname(as.list(data[keys])), sep = "\034"))
    a <- row_key(actual)
    e <- row_key(expected)
    if (anyDuplicated(a) || anyDuplicated(e) || !setequal(a, e)) return(FALSE)
    idx <- match(e, a)
    all(vapply(names(expected), function(column) {
      isTRUE(all(actual[[column]][idx] == expected[[column]]))
    }, logical(1)))
  }
  indicator_keys <- "indicator_code"
  result_keys <- c("period_code", "indicator_code", "decile", "measure")
  indicator_table <- DBI::Id(schema = "monitoreo_cdes", table = "indicators")
  result_table <- DBI::Id(schema = "monitoreo_cdes",
                          table = "distribution_concentration_ingpc")
  read_indicators <- function() DBI::dbGetQuery(con, paste(
    "SELECT indicator_code, indicator_label, indicator_order",
    "FROM monitoreo_cdes.indicators"
  ))
  read_results <- function() DBI::dbGetQuery(con, paste(
    "SELECT period_code, indicator_code, decile, measure, value",
    "FROM monitoreo_cdes.distribution_concentration_ingpc WHERE period_code = $1"
  ), params = list(period))

  # Serialize concurrent writers and commit only after complete readback.
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, paste(
      "LOCK TABLE monitoreo_cdes.indicators,",
      "monitoreo_cdes.distribution_concentration_ingpc IN SHARE ROW EXCLUSIVE MODE"
    ))
    stored_indicators <- read_indicators()
    stored_results <- read_results()
    if (nrow(stored_indicators) > 0L &&
        !same_records(stored_indicators, indicators, indicator_keys))
      stop("El catálogo almacenado difiere de B02; no se autoriza su modificación.")
    if (nrow(stored_results) > 0L &&
        !same_records(stored_results, results, result_keys))
      stop("El período ya contiene resultados diferentes o incompletos; no se autoriza su reemplazo.")

    indicators_inserted <- 0L
    results_inserted <- 0L
    if (nrow(stored_indicators) == 0L)
      indicators_inserted <- DBI::dbAppendTable(con, indicator_table, indicators)
    if (nrow(stored_results) == 0L)
      results_inserted <- DBI::dbAppendTable(con, result_table, results)

    if (!same_records(read_indicators(), indicators, indicator_keys) ||
        !same_records(read_results(), results, result_keys))
      stop("La comprobación posterior a la escritura no coincide con los registros aprobados.")

    list(period_code = period,
         indicators_inserted = indicators_inserted,
         results_inserted = results_inserted,
         indicators_verified = nrow(indicators),
         results_verified = nrow(results))
  })
}
