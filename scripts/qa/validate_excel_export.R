# ==============================================================================
# Excel export QA — run against an unchanged database during this test
# ==============================================================================
source("R/C04_persistencia_resultados.R")
source("R/data_access/approved_results.R")
source("R/exports/export_excel.R")

# Inspect the actual XLSX XML, including numeric formats and merged ranges.
verify_excel_presentation <- function(path, indicators, periods) {
  indicators <- indicators[order(indicators$indicator_order), ]
  n <- nrow(indicators)
  root <- tempfile("excel_xml_")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  utils::unzip(path, files = c("xl/styles.xml", "xl/worksheets/sheet1.xml"), exdir = root)
  style_doc <- xml2::xml_ns_strip(xml2::read_xml(file.path(root, "xl/styles.xml")))
  sheet_doc <- xml2::xml_ns_strip(xml2::read_xml(file.path(root, "xl/worksheets/sheet1.xml")))
  xfs <- xml2::xml_find_all(style_doc, "/styleSheet/cellXfs/xf")
  custom <- xml2::xml_find_all(style_doc, "/styleSheet/numFmts/numFmt")
  formats <- c(`3` = "#,##0", `4` = "#,##0.00", `9` = "0%", `10` = "0.00%")
  formats[xml2::xml_attr(custom, "numFmtId")] <- xml2::xml_attr(custom, "formatCode")
  cells <- xml2::xml_find_all(sheet_doc, "/worksheet/sheetData/row/c")
  refs <- xml2::xml_attr(cells, "r")
  stopifnot(!anyDuplicated(refs), length(xml2::xml_find_all(sheet_doc, "//f")) == 0L)
  letters <- c(LETTERS[3:24])
  data_rows <- 5L:(4L + 2L * n * periods)
  for (r in data_rows) {
    numeric_cells <- cells[match(paste0(letters, r), refs)]
    stopifnot(length(numeric_cells) == 22L,
              all(is.na(xml2::xml_attr(numeric_cells, "t")) | xml2::xml_attr(numeric_cells, "t") == "n"))
    style_ids <- as.integer(xml2::xml_attr(numeric_cells, "s")) + 1L
    format_ids <- xml2::xml_attr(xfs, "numFmtId")
    observed <- unname(formats[format_ids[style_ids]])
    expected <- if (r %% 2L == 1L) rep(c("#,##0", "#,##0.00"), each = 11L) else rep("0.0%", 22L)
    stopifnot(identical(observed, expected))
  }
  # Check the saved outline, not just the number of visible labels.
  visible_codes <- c("poblacion_total", "menor_15", "pet", "pea",
                     "poblacion_ocupada", "desempleo", "pei")
  nested_codes <- c("subempleo_tiempo", "subempleo_ingresos")
  row_nodes <- xml2::xml_find_all(sheet_doc, "/worksheet/sheetData/row")
  row_numbers <- as.integer(xml2::xml_attr(row_nodes, "r"))
  hidden_rows <- row_numbers[xml2::xml_attr(row_nodes, "hidden") %in% c("1", "true")]
  outline <- as.integer(xml2::xml_attr(row_nodes, "outlineLevel"))
  outline[is.na(outline)] <- 0L
  codes <- rep(rep(indicators$indicator_code, each = 2L), times = periods)
  expected_levels <- ifelse(codes %in% visible_codes, 0L,
                            ifelse(codes %in% nested_codes, 2L, 1L))
  stopifnot(sum(indicators$indicator_code %in% visible_codes) == 7L,
            length(hidden_rows) == 18L * periods,
            setequal(hidden_rows, data_rows[expected_levels > 0L]),
            identical(outline[match(data_rows, row_numbers)], expected_levels),
            all(outline[!row_numbers %in% data_rows] == 0L))
  for (p in seq_len(periods)) {
    period_rows <- data_rows[(p - 1L) * 2L * n + seq_len(2L * n)]
    stopifnot(sum(!period_rows %in% hidden_rows) == 14L)
  }
  # Excel uses three collapsed markers per period, below the respective detail.
  # Match the manually approved row layout independently from the exporter.
  expected_collapsed <- unlist(lapply(seq_len(periods), function(p) {
    4L + (p - 1L) * 2L * n + c(19L, 25L, 31L)
  }), use.names = FALSE)
  stopifnot(setequal(row_numbers[xml2::xml_attr(row_nodes, "collapsed") %in% c("1", "true")],
                     expected_collapsed),
            xml2::xml_attr(xml2::xml_find_first(sheet_doc, "/worksheet/sheetFormatPr"),
                            "outlineLevelRow") == "2")
  # Independent expectations from historical B02.6 and the agreed presentation.
  expected_colors <- c(
    poblacion_total = "4F6FA3", menor_15 = "6F8FB5", pet = "6F8FB5",
    pea = "8FA8C5", pei = "8FA8C5", poblacion_ocupada = "AABACD", desempleo = "AABACD",
    empleo_adecuado = "C0CBD8", subempleo = "C0CBD8", otro_empleo_inadecuado = "C0CBD8",
    empleo_no_remunerado = "C0CBD8", empleo_no_clasificado = "C0CBD8",
    subempleo_tiempo = "D6DCE4", subempleo_ingresos = "D6DCE4",
    desempleo_abierto = "D6DCE4", desempleo_oculto = "D6DCE4"
  )
  expected_bold <- "poblacion_total"
  fills <- xml2::xml_find_all(style_doc, "/styleSheet/fills/fill")
  fonts <- xml2::xml_find_all(style_doc, "/styleSheet/fonts/font")
  fill_rgb <- toupper(substr(xml2::xml_attr(xml2::xml_find_first(fills, "patternFill/fgColor"),
                                           "rgb"), 3L, 8L))
  font_bold <- vapply(fonts, function(font) {
    b <- xml2::xml_find_first(font, "b")
    !inherits(b, "xml_missing") && !isTRUE(xml2::xml_attr(b, "val") %in% c("0", "false"))
  }, logical(1))
  fill_ids <- as.integer(xml2::xml_attr(xfs, "fillId")) + 1L
  font_ids <- as.integer(xml2::xml_attr(xfs, "fontId")) + 1L
  borders <- xml2::xml_find_all(style_doc, "/styleSheet/borders/border")
  bottoms <- xml2::xml_find_first(borders, "bottom")
  bottom_styles <- xml2::xml_attr(bottoms, "style")
  bottom_colors <- toupper(xml2::xml_attr(xml2::xml_find_first(bottoms, "color"), "rgb"))
  border_ids <- as.integer(xml2::xml_attr(xfs, "borderId")) + 1L
  # Verify the reference header colour and the neutral period column.
  style_at <- function(columns, r) {
    ids <- as.integer(xml2::xml_attr(cells[match(paste0(LETTERS[columns], r), refs)], "s")) + 1L
    stopifnot(!anyNA(ids))
    ids
  }
  assert_block_edge <- function(ids, edge) {
    nodes <- xml2::xml_find_first(borders[border_ids[ids]], edge)
    colours <- xml2::xml_attr(xml2::xml_find_first(nodes, "color"), "rgb")
    stopifnot(all(xml2::xml_attr(nodes, "style") == "thin"),
              all(toupper(substr(colours, 3L, 8L)) == "708399"))
  }
  alignments <- xml2::xml_find_first(xfs, "alignment")
  vertical <- xml2::xml_attr(alignments, "vertical")
  horizontal <- xml2::xml_attr(alignments, "horizontal")
  for (r in 1:4) {
    ids <- style_at(1:24, r)
    stopifnot(all(vertical[ids] == "center"), all(horizontal[ids] == "center"))
    expected_fill <- if (r == 1L) "E7E6E6" else "2F5496"
    stopifnot(all(fill_rgb[fill_ids[ids]] == expected_fill))
    if (r == 1L) {
      title_font <- xml2::xml_find_first(fonts[font_ids[ids]], "color")
      stopifnot(all(toupper(substr(xml2::xml_attr(title_font, "rgb"), 3L, 8L)) == "17365D"))
    }
    assert_block_edge(style_at(1L, r), "left")
    assert_block_edge(style_at(24L, r), "right")
    if (r > 1L) assert_block_edge(style_at(c(1L, 2L, 13L), r), "right")
  }
  for (r in data_rows) {
    i <- ((r - 5L) %% (2L * n)) %/% 2L + 1L
    code <- indicators$indicator_code[i]
    # The merged indicator cell has text only on the absolute-value row.
    columns <- if (r %% 2L == 1L) 2:24 else 3:24
    styled <- cells[match(paste0(LETTERS[columns], r), refs)]
    ids <- as.integer(xml2::xml_attr(styled, "s")) + 1L
    stopifnot(!anyNA(ids),
              all(fill_rgb[fill_ids[ids]] == unname(expected_colors[code])),
              identical(unname(font_bold[font_ids[ids]]),
                        columns %in% c(3L, 14L) | code %in% expected_bold))
    # The bottom edge of the merged label and both tables must align.
    separator_cells <- cells[match(paste0(LETTERS[2:24], r), refs)]
    separator_ids <- as.integer(xml2::xml_attr(separator_cells, "s")) + 1L
    stopifnot(!anyNA(separator_ids))
    bottom_ids <- border_ids[separator_ids]
    stopifnot(!anyNA(bottom_ids))
    if (r %% 2L == 0L && i < n) {
      stopifnot(all(bottom_styles[bottom_ids] == "thin"),
                all(substr(bottom_colors[bottom_ids], 3L, 8L) == "FFFFFF"))
    } else if (r %% 2L == 0L && i == n) {
      assert_block_edge(style_at(1:24, r), "bottom")
    } else {
      stopifnot(all(is.na(bottom_styles[bottom_ids]) | bottom_styles[bottom_ids] == "none"))
    }
    stopifnot(fill_rgb[fill_ids[style_at(1L, r)]] == "FFFFFF",
              all(vertical[style_at(1:24, r)] == "center"),
              horizontal[style_at(1L, r)] == "center",
              horizontal[style_at(2L, r)] == "left",
              all(horizontal[style_at(3:24, r)] == "right"))
    assert_block_edge(style_at(1L, r), "left")
    assert_block_edge(style_at(c(1L, 2L, 13L, 24L), r), "right")
    if ((r - 5L) %% (2L * n) == 0L) assert_block_edge(style_at(1:24, r), "top")
  }
  merges <- xml2::xml_attr(xml2::xml_find_all(sheet_doc, "/worksheet/mergeCells/mergeCell"), "ref")
  expected_merges <- c("A1:X1", "A2:A4", "B2:B4", "C2:M2", "N2:X2", "C3:M3", "N3:X3")
  for (p in seq_len(periods)) {
    first <- 5L + (p - 1L) * 2L * n
    starts <- first + 2L * (seq_len(n) - 1L)
    expected_merges <- c(expected_merges, paste0("A", first, ":A", first + 2L * n - 1L),
                         paste0("B", starts, ":B", starts + 1L))
  }
  # One blank row separates the table from the note; its position follows the data.
  note_row <- tail(data_rows, 1L) + 2L
  expected_merges <- c(expected_merges, paste0("A", note_row, ":X", note_row))
  stopifnot(length(merges) == length(expected_merges), setequal(merges, expected_merges))
  note <- openxlsx::read.xlsx(path, sheet = excel_sheet_name, rows = note_row,
                               cols = 1L, colNames = FALSE)
  stopifnot(identical(as.character(note[1L, 1L]),
                      paste0("Nota: Los porcentajes de distribución se calculan sobre el total de la población ",
                             "y los de concentración sobre el total del ingreso, tanto para cada decil ",
                             "como para el total general.")),
            horizontal[style_at(1L, note_row)] == "left",
            vertical[style_at(1L, note_row)] == "center")
  blank_row <- xml2::xml_find_all(sheet_doc, paste0("/worksheet/sheetData/row[@r='", note_row - 1L, "']/c/v"))
  stopifnot(length(blank_row) == 0L)
  labels <- openxlsx::read.xlsx(path, sheet = excel_sheet_name, rows = 1:4,
                                colNames = FALSE, skipEmptyRows = FALSE,
                                skipEmptyCols = FALSE)
  stopifnot(identical(as.character(labels[1L, 1L]),
                      "DISTRIBUCIÓN Y CONCENTRACIÓN DEL INGRESO PER CÁPITA DE LA POBLACIÓN TOTAL POR DECILES"),
            identical(as.character(unlist(labels[2L, c(3L, 14L)], use.names = FALSE)),
                      c("DISTRIBUCIÓN", "CONCENTRACIÓN")),
            identical(as.character(unlist(labels[3L, c(3L, 14L)], use.names = FALSE)),
                      c("Población y porcentaje respecto de la población total (%)", "Millones de USD y participación (%)")))
  pane <- xml2::xml_find_first(sheet_doc, "/worksheet/sheetViews/sheetView/pane")
  stopifnot(xml2::xml_attr(pane, "xSplit") == "2", xml2::xml_attr(pane, "ySplit") == "4")
  invisible(TRUE)
}

validate_excel_export <- function() {
  stopifnot(identical(formals(export_excel)$path, "output/publications/excel/monitoreo_cdes.xlsx"))
  cat("PASS: Productive publication path\n")
  root <- tempfile("excel_qa_")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  path <- file.path(root, "monitoreo_cdes.xlsx")
  reference <- read_approved_results()
  validate_approved_results(reference)
  cat("PASS: PostgreSQL snapshot and record integrity\n")

  first <- export_excel(path)
  stopifnot(file.exists(path), first$records == nrow(reference$distribution_concentration_ingpc))
  verify_excel_file(reference, path)
  cat("PASS: Excel headers, labels, order, dimensions and numeric readback\n")
  verify_excel_presentation(path, reference$indicators, first$periods)
  cat("PASS: Excel number formats, visual groups, bold emphasis, white indicator separators, grey title, blue headers, blue-grey block outlines, cell alignment, headers, explanatory note, grouped rows (7 of 16 indicators visible per period), merged ranges, frozen panes and no formulas\n")

  second <- export_excel(path)
  verify_excel_presentation(path, reference$indicators, first$periods)
  stopifnot(identical(first, second), identical(list.files(root, all.files = TRUE, no.. = TRUE),
                                                "monitoreo_cdes.xlsx"))
  verify_excel_file(reference, path)
  cat("PASS: repeated export replaces the workbook without duplicates\n")

  # Negative check: missing and duplicated keys are rejected before writing.
  incomplete <- reference
  incomplete$distribution_concentration_ingpc <- incomplete$distribution_concentration_ingpc[-1L, ]
  rejected <- tryCatch(write_excel_workbook(incomplete, file.path(root, "invalid.xlsx")), error = identity)
  stopifnot(inherits(rejected, "error"), !file.exists(file.path(root, "invalid.xlsx")))
  duplicated <- reference
  duplicated$distribution_concentration_ingpc <- rbind(duplicated$distribution_concentration_ingpc,
                                                        duplicated$distribution_concentration_ingpc[1L, ])
  rejected <- tryCatch(write_excel_workbook(duplicated, file.path(root, "invalid.xlsx")), error = identity)
  stopifnot(inherits(rejected, "error"), !file.exists(file.path(root, "invalid.xlsx")))
  cat("PASS: incomplete or duplicated keys rejected\n")

  # Alter one published numeric value and ensure readback detects the change.
  tampered <- file.path(root, "tampered.xlsx")
  wb <- openxlsx::loadWorkbook(path)
  openxlsx::writeData(wb, excel_sheet_name, -999, startRow = 5L, startCol = 3L)
  openxlsx::saveWorkbook(wb, tampered, overwrite = TRUE)
  rejected <- tryCatch(verify_excel_file(reference, tampered), error = identity)
  stopifnot(inherits(rejected, "error"), grepl("Valores Excel inconsistentes", conditionMessage(rejected)))
  cat("PASS: modified workbook value detected\n")

  # Simulate one additional period in memory only; do not publish or persist it.
  extended <- reference
  results <- reference$distribution_concentration_ingpc
  sample_period <- sort(unique(results$period_code))[1L]
  extra <- results[results$period_code == sample_period, ]
  candidates <- sprintf("%04d_01", 1900:9999)
  extra$period_code <- setdiff(candidates, results$period_code)[1L]
  extended$distribution_concentration_ingpc <- rbind(results, extra)
  extended_path <- file.path(root, "extended.xlsx")
  write_excel_workbook(extended, extended_path)
  verify_excel_file(extended, extended_path)
  verify_excel_presentation(extended_path, extended$indicators, first$periods + 1L)
  cat("PASS: additional period supported without code changes\n")

  stopifnot(identical(reference, read_approved_results()))
  cat("PASS: PostgreSQL results unchanged\n")
  print(second, row.names = FALSE)
  cat("EXCEL EXPORT QA: ALL CHECKS PASSED\n")
}

validate_excel_export()
