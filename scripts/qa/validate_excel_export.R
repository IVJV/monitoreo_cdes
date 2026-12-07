# ==============================================================================
# Excel export QA — run against an unchanged database during this test
# ==============================================================================
source("R/C04_persistencia_resultados.R")
source("R/approved_results.R")
source("R/export_excel.R")

# Inspect the actual XLSX XML, including numeric formats and merged ranges.
verify_excel_presentation <- function(path, n, periods) {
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
  merges <- xml2::xml_attr(xml2::xml_find_all(sheet_doc, "/worksheet/mergeCells/mergeCell"), "ref")
  expected_merges <- c("A1:X1", "C2:M2", "N2:X2", "C3:M3", "N3:X3")
  for (p in seq_len(periods)) {
    first <- 5L + (p - 1L) * 2L * n
    starts <- first + 2L * (seq_len(n) - 1L)
    expected_merges <- c(expected_merges, paste0("A", first, ":A", first + 2L * n - 1L),
                         paste0("B", starts, ":B", starts + 1L))
  }
  stopifnot(length(merges) == length(expected_merges), setequal(merges, expected_merges))
  pane <- xml2::xml_find_first(sheet_doc, "/worksheet/sheetViews/sheetView/pane")
  stopifnot(xml2::xml_attr(pane, "xSplit") == "2", xml2::xml_attr(pane, "ySplit") == "4")
  invisible(TRUE)
}

validate_excel_export <- function() {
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
  verify_excel_presentation(path, first$indicators, first$periods)
  cat("PASS: Excel number formats, merged ranges, frozen panes and no formulas\n")

  second <- export_excel(path)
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
  cat("PASS: additional period supported without code changes\n")

  stopifnot(identical(reference, read_approved_results()))
  cat("PASS: PostgreSQL results unchanged\n")
  print(second, row.names = FALSE)
  cat("EXCEL EXPORT QA: ALL CHECKS PASSED\n")
}

validate_excel_export()
