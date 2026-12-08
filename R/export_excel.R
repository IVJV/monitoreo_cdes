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
                                 fgFill = "#E7E6E6", fontColour = "#17365D")
  group1 <- openxlsx::createStyle(textDecoration = "bold", halign = "center",
                                  valign = "center", fgFill = "#2F5496",
                                  fontColour = "#FFFFFF")
  group2 <- openxlsx::createStyle(textDecoration = "bold", halign = "center",
                                  valign = "center", fgFill = "#2F5496",
                                  fontColour = "#FFFFFF")
  subtitle <- openxlsx::createStyle(textDecoration = "italic", halign = "center",
                                    valign = "center", fgFill = "#2F5496", fontColour = "#FFFFFF")
  header <- openxlsx::createStyle(textDecoration = "bold", halign = "center",
                                  valign = "center", border = "Bottom",
                                  fgFill = "#2F5496", fontColour = "#FFFFFF",
                                  borderColour = "#708399")
  period_style <- openxlsx::createStyle(textDecoration = "bold", halign = "center",
                                        valign = "center", fgFill = "#FFFFFF", fontColour = "#000000")
  indicator_style <- openxlsx::createStyle(halign = "left", valign = "center",
                                           wrapText = TRUE)
  number_style <- openxlsx::createStyle(numFmt = "#,##0", halign = "right", valign = "center")
  income_style <- openxlsx::createStyle(numFmt = "#,##0.00", halign = "right", valign = "center")
  percent_style <- openxlsx::createStyle(numFmt = "0.0%", halign = "right", valign = "center")
  total_style <- openxlsx::createStyle(textDecoration = "bold")
  # Historical CDES header colour and subtle blue-grey block outlines.
  boundary_style <- openxlsx::createStyle(border = "Top", borderColour = "#708399",
                                           borderStyle = "thin")
  bottom_boundary_style <- openxlsx::createStyle(border = "Bottom", borderColour = "#708399",
                                                  borderStyle = "thin")
  left_boundary_style <- openxlsx::createStyle(border = "Left", borderColour = "#708399",
                                                borderStyle = "thin")
  right_boundary_style <- openxlsx::createStyle(border = "Right", borderColour = "#708399",
                                                 borderStyle = "thin")

  # Historical B02.6 Visual_Group: presentation only, not Level/Parent.
  visual_groups <- list(
    "poblacion_total",
    c("menor_15", "pet"),
    c("pea", "pei"),
    c("poblacion_ocupada", "desempleo"),
    c("empleo_adecuado", "subempleo", "otro_empleo_inadecuado",
      "empleo_no_remunerado", "empleo_no_clasificado"),
    c("subempleo_tiempo", "subempleo_ingresos", "desempleo_abierto", "desempleo_oculto")
  )
  palette <- c("#4F6FA3", "#6F8FB5", "#8FA8C5", "#AABACD", "#C0CBD8", "#D6DCE4")
  visual_group <- match(indicators$indicator_code, unlist(visual_groups))
  group_index <- rep(seq_along(visual_groups), lengths(visual_groups))[visual_group]
  if (anyNA(group_index)) stop("El Excel contiene indicadores sin grupo cromático.")
  visual_styles <- lapply(seq_along(palette), function(g) {
    openxlsx::createStyle(fgFill = palette[g],
                         fontColour = if (g == 1L) "#FFFFFF" else "#142132")
  })
  emphasis_style <- openxlsx::createStyle(textDecoration = "bold")
  indicator_separator_style <- openxlsx::createStyle(border = "Bottom",
                                                       borderColour = "#FFFFFF",
                                                       borderStyle = "thin")

  write_merged("DISTRIBUCIÓN Y CONCENTRACIÓN DEL INGRESO PER CÁPITA POR DECILES", 1L, 1:24, title)
  write_merged("DISTRIBUCIÓN",
               2L, 3:13, group1)
  write_merged("CONCENTRACIÓN",
               2L, 14:24, group2)
  write_merged("Población y porcentaje (%)", 3L, 3:13, subtitle)
  write_merged("Millones de USD y participación (%)", 3L, 14:24, subtitle)
  # Shared row headers span the three header levels, as in the reference workbook.
  openxlsx::writeData(wb, sheet, matrix(c("Periodo", "Indicador"), nrow = 1L),
                      startRow = 2L, colNames = FALSE)
  for (column in 1:2) {
    openxlsx::mergeCells(wb, sheet, cols = column, rows = 2:4)
  }
  openxlsx::addStyle(wb, sheet, group1, rows = 2:4, cols = 1:2, gridExpand = TRUE)
  openxlsx::writeData(wb, sheet, matrix(rep(decile_labels, 2L), nrow = 1L),
                      startRow = 4L, startCol = 3L, colNames = FALSE)
  openxlsx::addStyle(wb, sheet, header, rows = 4L, cols = 1:24,
                     gridExpand = TRUE, stack = TRUE)
  openxlsx::addStyle(wb, sheet, boundary_style, rows = 1L, cols = 1:24,
                     gridExpand = TRUE, stack = TRUE)
  openxlsx::addStyle(wb, sheet, bottom_boundary_style, rows = 1L, cols = 1:24,
                     gridExpand = TRUE, stack = TRUE)
  openxlsx::addStyle(wb, sheet, bottom_boundary_style, rows = 2:3, cols = 3:24,
                     gridExpand = TRUE, stack = TRUE)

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
    # Apply the same visual group to both measures and both tables.
    for (i in seq_len(n)) {
      indicator_rows <- absolute_rows[i] + 0:1
      openxlsx::addStyle(wb, sheet, visual_styles[[group_index[i]]],
                         rows = indicator_rows, cols = 2:24, gridExpand = TRUE, stack = TRUE)
      if (indicators$indicator_code[i] == "poblacion_total") {
        openxlsx::addStyle(wb, sheet, emphasis_style, rows = indicator_rows, cols = 2:24,
                           gridExpand = TRUE, stack = TRUE)
      }
    }
    # Separate indicators, not the two measures within each indicator.
    if (n > 1L) {
      openxlsx::addStyle(wb, sheet, indicator_separator_style,
                         rows = percent_rows[-n], cols = 2:24,
                         gridExpand = TRUE, stack = TRUE)
    }
    openxlsx::addStyle(wb, sheet, total_style, rows = rows, cols = c(3L, 14L),
                       gridExpand = TRUE, stack = TRUE)
    openxlsx::addStyle(wb, sheet, boundary_style, rows = first, cols = 1:24,
                       gridExpand = TRUE, stack = TRUE)
    openxlsx::addStyle(wb, sheet, bottom_boundary_style, rows = tail(rows, 1L), cols = 1:24,
                       gridExpand = TRUE, stack = TRUE)
    openxlsx::setRowHeights(wb, sheet, rows = rows, heights = 17)
  }
  # Outline the shared keys and the two tables without changing their columns.
  all_rows <- seq_len(4L + 2L * n * length(periods))
  openxlsx::addStyle(wb, sheet, left_boundary_style, rows = all_rows, cols = 1L,
                     gridExpand = TRUE, stack = TRUE)
  openxlsx::addStyle(wb, sheet, right_boundary_style, rows = all_rows, cols = 24L,
                     gridExpand = TRUE, stack = TRUE)
  openxlsx::addStyle(wb, sheet, right_boundary_style, rows = all_rows[-1L], cols = c(1L, 2L, 13L),
                     gridExpand = TRUE, stack = TRUE)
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
  header <- openxlsx::read.xlsx(path, sheet = sheet, rows = 2:4, colNames = FALSE,
                                skipEmptyRows = FALSE, skipEmptyCols = FALSE,
                                fillMergedCells = TRUE)
  deciles <- c("Total", paste("Decil", 1:10))
  stopifnot(nrow(header) == 3L, ncol(header) == 24L,
            identical(as.character(unlist(header[3L, ], use.names = FALSE)),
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
