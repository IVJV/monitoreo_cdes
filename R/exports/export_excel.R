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

  write_merged("DISTRIBUCIÓN Y CONCENTRACIÓN DEL INGRESO PER CÁPITA DE LA POBLACIÓN TOTAL POR DECILES", 1L, 1:24, title)
  write_merged("DISTRIBUCIÓN",
               2L, 3:13, group1)
  write_merged("CONCENTRACIÓN",
               2L, 14:24, group2)
  write_merged("Población y porcentaje respecto de la población total (%)", 3L, 3:13, subtitle)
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
  # A single explanatory note follows the final period, outside the data grid.
  note_row <- tail(all_rows, 1L) + 2L
  note_style <- openxlsx::createStyle(fontSize = 10, fontColour = "#000000",
                                      halign = "left", valign = "center", wrapText = TRUE)
  write_merged(paste0("Nota: Los porcentajes de distribución se calculan sobre el total de la población ",
                      "y los de concentración sobre el total del ingreso, tanto para cada decil ",
                      "como para el total general."), note_row, 1:24, note_style)
  openxlsx::setRowHeights(wb, sheet, rows = note_row, heights = 24)
  openxlsx::setColWidths(wb, sheet, cols = 1:2, widths = c(9.14453125, 45))
  openxlsx::setColWidths(wb, sheet, cols = 3:24, widths = 14)
  openxlsx::setRowHeights(wb, sheet, rows = 1:4, heights = c(27, 24, 20, 22))
  openxlsx::freezePane(wb, sheet, firstActiveRow = 5L, firstActiveCol = 3L)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  apply_excel_outline(path, indicators, length(periods))
  verify_excel_outline(path, indicators, length(periods))
  invisible(path)
}

# Match the manually approved Excel outline (summary rows below each detail).
# Set the final OOXML attributes after saveWorkbook, so serialization cannot drop them.
excel_outline_spec <- function(indicators, periods) {
  indicators <- indicators[order(indicators$indicator_order), ]
  visible <- c("poblacion_total", "menor_15", "pet", "pea",
               "poblacion_ocupada", "desempleo", "pei")
  nested <- c("subempleo_tiempo", "subempleo_ingresos")
  stopifnot(nrow(indicators) == 16L, sum(indicators$indicator_code %in% visible) == 7L,
            all(nested %in% indicators$indicator_code))
  levels <- rep(rep(ifelse(indicators$indicator_code %in% visible, 0L,
                           ifelse(indicators$indicator_code %in% nested, 2L, 1L)),
                    each = 2L), times = periods)
  rows <- seq_along(levels) + 4L
  # A collapsed marker belongs to the first row after each group (Excel default).
  collapsed <- rows[c(FALSE, head(levels, -1L) > tail(levels, -1L))]
  stopifnot(length(collapsed) == 3L * periods)
  list(rows = rows, levels = levels, collapsed = collapsed)
}

apply_excel_outline <- function(path, indicators, periods) {
  spec <- excel_outline_spec(indicators, periods)
  root <- tempfile("excel_outline_")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  utils::unzip(path, exdir = root)
  sheet_path <- file.path(root, "xl", "worksheets", "sheet1.xml")
  doc <- xml2::read_xml(sheet_path)
  ns <- c(x = "http://schemas.openxmlformats.org/spreadsheetml/2006/main")
  nodes <- xml2::xml_find_all(doc, "/x:worksheet/x:sheetData/x:row", ns = ns)
  row_numbers <- as.integer(xml2::xml_attr(nodes, "r"))
  positions <- match(spec$rows, row_numbers)
  stopifnot(!anyNA(positions))
  for (i in which(spec$levels > 0L)) {
    node <- nodes[[positions[i]]]
    xml2::xml_set_attr(node, "hidden", "1")
    xml2::xml_set_attr(node, "outlineLevel", as.character(spec$levels[i]))
  }
  for (r in spec$collapsed) {
    xml2::xml_set_attr(nodes[[match(r, row_numbers)]], "collapsed", "1")
  }
  fmt <- xml2::xml_find_first(doc, "/x:worksheet/x:sheetFormatPr", ns = ns)
  stopifnot(!inherits(fmt, "xml_missing"))
  xml2::xml_set_attr(fmt, "outlineLevelRow", "2")
  # Explicitly retain the default (summary below, outline symbols visible).
  outline <- xml2::xml_find_first(doc, "/x:worksheet/x:sheetPr/x:outlinePr", ns = ns)
  if (!inherits(outline, "xml_missing")) xml2::xml_set_attr(outline, "summaryBelow", "1")
  views <- xml2::xml_find_all(doc, "/x:worksheet/x:sheetViews/x:sheetView", ns = ns)
  for (view in views) xml2::xml_set_attr(view, "showOutlineSymbols", "1")
  xml2::write_xml(doc, sheet_path)
  archive <- tempfile("excel_outlined_", tmpdir = normalizePath(dirname(path), winslash = "/", mustWork = TRUE), fileext = ".xlsx")
  on.exit(unlink(archive), add = TRUE)
  zip::zipr(archive, files = list.files(root, recursive = TRUE, all.files = TRUE,
                                        no.. = TRUE), root = root,
            include_directories = FALSE, mode = "mirror")
  # The caller supplies a staging path; a failure cannot replace the published workbook.
  if (!file.copy(archive, path, overwrite = TRUE)) stop("No se pudo guardar la agrupación Excel.")
  invisible(path)
}

verify_excel_outline <- function(path, indicators, periods) {
  spec <- excel_outline_spec(indicators, periods)
  root <- tempfile("excel_outline_qa_")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  utils::unzip(path, files = "xl/worksheets/sheet1.xml", exdir = root)
  doc <- xml2::xml_ns_strip(xml2::read_xml(file.path(root, "xl", "worksheets", "sheet1.xml")))
  nodes <- xml2::xml_find_all(doc, "/worksheet/sheetData/row")
  row_numbers <- as.integer(xml2::xml_attr(nodes, "r"))
  hidden <- xml2::xml_attr(nodes, "hidden") %in% c("1", "true")
  collapsed <- xml2::xml_attr(nodes, "collapsed") %in% c("1", "true")
  levels <- as.integer(xml2::xml_attr(nodes, "outlineLevel"))
  levels[is.na(levels)] <- 0L
  fmt <- xml2::xml_find_first(doc, "/worksheet/sheetFormatPr")
  stopifnot(setequal(row_numbers[hidden], spec$rows[spec$levels > 0L]),
            identical(levels[match(spec$rows, row_numbers)], spec$levels),
            all(levels[!row_numbers %in% spec$rows] == 0L),
            setequal(row_numbers[collapsed], spec$collapsed),
            xml2::xml_attr(fmt, "outlineLevelRow") == "2")
  invisible(TRUE)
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
  # Read only statistical rows: the explanatory note is not a data record.
  last_data_row <- 4L + 2L * n * length(periods)
  data <- openxlsx::read.xlsx(path, sheet = sheet, rows = 5L:last_data_row, colNames = FALSE,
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

export_excel <- function(path = "output/publications/excel/monitoreo_cdes.xlsx") {
  records <- read_approved_results()
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  staging <- tempfile(".excel_stage_", tmpdir = normalizePath(dirname(path), winslash = "/", mustWork = TRUE), fileext = ".xlsx")
  on.exit(unlink(staging), add = TRUE)
  write_excel_workbook(records, staging)
  verify_excel_file(records, staging)
  verify_excel_outline(staging, records$indicators,
                       length(unique(records$distribution_concentration_ingpc$period_code)))
  # Preserve the previous workbook if replacement fails (e.g. locked by Excel).
  backup <- NULL
  if (file.exists(path)) {
    backup <- tempfile(".excel_previous_", tmpdir = normalizePath(dirname(path), winslash = "/", mustWork = TRUE), fileext = ".xlsx")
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
