# ==============================================================================
# Consolidated Excel publication of approved PostgreSQL results
# ==============================================================================
# Only rearrange stored measures. Excel percentages use fractions (0–1).

excel_sheet_name <- "Distribución y concentración"

excel_period_label <- function(period_code) {
  months <- c("Ene", "Feb", "Mar", "Abr", "May", "Jun",
              "Jul", "Ago", "Sep", "Oct", "Nov", "Dic")
  paste0(months[as.integer(substr(period_code, 6L, 7L))], "-",
         substr(period_code, 3L, 4L))
}

write_excel_workbook <- function(records, path) {
  validate_approved_results(records)
  indicators <- records$indicators[order(records$indicators$indicator_order), ]
  results <- records$distribution_concentration_ingpc
  periods <- sort(unique(results$period_code))
  n <- nrow(indicators)
  sheet <- excel_sheet_name
  decile_labels <- c("Total", paste("Decil", 1:10))
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, sheet, gridLines = FALSE)

  write_merged <- function(value, row, cols, style) {
    openxlsx::writeData(wb, sheet, value, startRow = row, startCol = min(cols))
    openxlsx::mergeCells(wb, sheet, cols = cols, rows = row)
    openxlsx::addStyle(wb, sheet, style, rows = row, cols = cols, gridExpand = TRUE)
  }
  title <- openxlsx::createStyle(fontSize = 14, textDecoration = "bold",
                                 halign = "center", valign = "center",
                                 fgFill = "#234B40", fontColour = "#FFFFFF")
  group1 <- openxlsx::createStyle(textDecoration = "bold", halign = "center",
                                  valign = "center", fgFill = "#D8E9DF")
  group2 <- openxlsx::createStyle(textDecoration = "bold", halign = "center",
                                  valign = "center", fgFill = "#DCE7EE")
  subtitle <- openxlsx::createStyle(textDecoration = "italic", halign = "center")
  header <- openxlsx::createStyle(textDecoration = "bold", halign = "center",
                                  valign = "center", border = "Bottom")
  period_style <- openxlsx::createStyle(textDecoration = "bold", halign = "center",
                                        valign = "center", fgFill = "#EFF4F1")
  indicator_style <- openxlsx::createStyle(halign = "left", valign = "center",
                                           wrapText = TRUE)
  number_style <- openxlsx::createStyle(numFmt = "#,##0", halign = "right")
  income_style <- openxlsx::createStyle(numFmt = "#,##0.00", halign = "right")
  percent_style <- openxlsx::createStyle(numFmt = "0.0%", halign = "right")
  total_style <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#F1F4F3")
  boundary_style <- openxlsx::createStyle(border = "Top", borderColour = "#82958F")

  write_merged("DISTRIBUCIÓN Y CONCENTRACIÓN DEL INGRESO PER CÁPITA", 1L, 1:24, title)
  write_merged("Tabla 1 — DISTRIBUCIÓN DE LA POBLACIÓN POR DECILES DE INGRESO PER CÁPITA",
               2L, 3:13, group1)
  write_merged("Tabla 2 — CONCENTRACIÓN DEL INGRESO PER CÁPITA POR DECILES",
               2L, 14:24, group2)
  write_merged("Población y porcentaje de la población", 3L, 3:13, subtitle)
  write_merged("Ingreso per cápita (millones de USD) y participación (%)", 3L, 14:24, subtitle)
  openxlsx::writeData(wb, sheet, matrix(c("Periodo", "Indicador", decile_labels,
                                          decile_labels), nrow = 1L),
                      startRow = 4L, colNames = FALSE)
  openxlsx::addStyle(wb, sheet, header, rows = 4L, cols = 1:24, gridExpand = TRUE)

  # Each period occupies 2 rows per indicator, with identical row keys in both tables.
  for (p in seq_along(periods)) {
    first <- 5L + (p - 1L) * 2L * n
    rows <- first + seq_len(2L * n) - 1L
    absolute_rows <- rows[seq(1L, length(rows), by = 2L)]
    percent_rows <- absolute_rows + 1L
    period_results <- results[results$period_code == periods[p], ]
    block <- matrix(NA_real_, nrow = 2L * n, ncol = 22L)
    # Direct assignment by catalog order, decile and measure; no aggregation.
    indicator_index <- match(period_results$indicator_code, indicators$indicator_code)
    measure_index <- match(period_results$measure,
                           c("Population", "Percentage", "Income_Millions", "Participation"))
    percent <- measure_index %in% c(2L, 4L)
    block_row <- 2L * indicator_index - 1L + as.integer(percent)
    block_col <- period_results$decile + 1L + 11L * as.integer(measure_index > 2L)
    values <- period_results$value
    values[percent] <- values[percent] / 100
    block[cbind(block_row, block_col)] <- values
    if (anyNA(block)) stop("El bloque Excel contiene combinaciones faltantes.")

    openxlsx::writeData(wb, sheet, block, startRow = first, startCol = 3L,
                        colNames = FALSE, rowNames = FALSE)
    openxlsx::writeData(wb, sheet, excel_period_label(periods[p]), startRow = first)
    openxlsx::mergeCells(wb, sheet, cols = 1L, rows = rows)
    for (i in seq_len(n)) {
      openxlsx::writeData(wb, sheet, indicators$indicator_label[i],
                          startRow = absolute_rows[i], startCol = 2L)
      openxlsx::mergeCells(wb, sheet, cols = 2L, rows = absolute_rows[i] + 0:1)
    }
    openxlsx::addStyle(wb, sheet, period_style, rows = rows, cols = 1L, gridExpand = TRUE)
    openxlsx::addStyle(wb, sheet, indicator_style, rows = rows, cols = 2L, gridExpand = TRUE)
    openxlsx::addStyle(wb, sheet, number_style, rows = absolute_rows, cols = 3:13, gridExpand = TRUE)
    openxlsx::addStyle(wb, sheet, income_style, rows = absolute_rows, cols = 14:24, gridExpand = TRUE)
    openxlsx::addStyle(wb, sheet, percent_style, rows = percent_rows, cols = 3:24, gridExpand = TRUE)
    openxlsx::addStyle(wb, sheet, total_style, rows = rows, cols = c(3L, 14L),
                       gridExpand = TRUE, stack = TRUE)
    openxlsx::addStyle(wb, sheet, boundary_style, rows = first, cols = 1:24,
                       gridExpand = TRUE, stack = TRUE)
    openxlsx::setRowHeights(wb, sheet, rows = rows, heights = 17)
  }
  openxlsx::setColWidths(wb, sheet, cols = 1:2, widths = c(12, 45))
  openxlsx::setColWidths(wb, sheet, cols = 3:24, widths = 14)
  openxlsx::setRowHeights(wb, sheet, rows = 1:4, heights = c(27, 24, 20, 22))
  openxlsx::freezePane(wb, sheet, firstActiveRow = 5L, firstActiveCol = 3L)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

# Read back by explicit statistical keys, independently of the write mapping.
# XLSX serialization is not a bitwise-preserving interchange format.
verify_excel_file <- function(records, path) {
  validate_approved_results(records)
  indicators <- records$indicators[order(records$indicators$indicator_order), ]
  results <- records$distribution_concentration_ingpc
  periods <- sort(unique(results$period_code))
  n <- nrow(indicators)
  sheet <- excel_sheet_name
  if (!identical(openxlsx::getSheetNames(path), sheet)) stop("Hojas Excel inesperadas.")
  header <- openxlsx::read.xlsx(path, sheet = sheet, rows = 4L, colNames = FALSE)
  deciles <- c("Total", paste("Decil", 1:10))
  stopifnot(identical(as.character(unlist(header, use.names = FALSE)),
                      c("Periodo", "Indicador", deciles, deciles)))
  data <- openxlsx::read.xlsx(path, sheet = sheet, startRow = 5L, colNames = FALSE,
                              skipEmptyRows = FALSE, skipEmptyCols = FALSE,
                              fillMergedCells = TRUE, detectDates = FALSE)
  stopifnot(nrow(data) == 2L * n * length(periods), ncol(data) == 24L,
            !anyNA(data), all(vapply(data[3:24], is.numeric, logical(1))))
  stopifnot(identical(as.character(data[[1L]]), rep(excel_period_label(periods), each = 2L * n)),
            identical(as.character(data[[2L]]), rep(rep(indicators$indicator_label, each = 2L),
                                                      times = length(periods))))
  for (p in seq_along(periods)) {
    for (i in seq_len(n)) {
      r <- (p - 1L) * 2L * n + 2L * i - 1L
      for (measure in c("Population", "Percentage", "Income_Millions", "Participation")) {
        source_rows <- results[results$period_code == periods[p] &
                               results$indicator_code == indicators$indicator_code[i] &
                               results$measure == measure, ]
        expected <- source_rows$value[match(0:10, source_rows$decile)]
        if (measure == "Population") actual <- unlist(data[r, 3:13], use.names = FALSE)
        if (measure == "Percentage") actual <- unlist(data[r + 1L, 3:13], use.names = FALSE) * 100
        if (measure == "Income_Millions") actual <- unlist(data[r, 14:24], use.names = FALSE)
        if (measure == "Participation") actual <- unlist(data[r + 1L, 14:24], use.names = FALSE) * 100
        if (anyNA(expected) || any(!is.finite(actual)) ||
            any(abs(actual - expected) > 1e-12 + 1e-12 * abs(expected)))
          stop("Valores Excel inconsistentes: ", periods[p], " / ", indicators$indicator_code[i],
               " / ", measure)
      }
    }
  }
  invisible(TRUE)
}

export_excel <- function(path = "output/excel/monitoreo_cdes.xlsx") {
  records <- read_approved_results()
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  staging <- tempfile(".excel_stage_", tmpdir = dirname(path), fileext = ".xlsx")
  on.exit(unlink(staging), add = TRUE)
  write_excel_workbook(records, staging)
  verify_excel_file(records, staging)
  # Preserve the previous workbook if replacement fails (e.g. locked by Excel).
  backup <- NULL
  if (file.exists(path)) {
    backup <- tempfile(".excel_previous_", tmpdir = dirname(path), fileext = ".xlsx")
    if (!file.rename(path, backup)) stop("No se pudo preservar el Excel anterior. Cierre el archivo.")
  }
  if (!file.rename(staging, path)) {
    if (!is.null(backup) && !file.rename(backup, path))
      stop("No se pudo restaurar el Excel anterior. Se conserva en: ", backup)
    stop("No se pudo publicar el Excel consolidado.")
  }
  if (!is.null(backup)) unlink(backup)
  invisible(data.frame(periods = length(unique(records$distribution_concentration_ingpc$period_code)),
                       indicators = nrow(records$indicators),
                       records = nrow(records$distribution_concentration_ingpc), file = path))
}
