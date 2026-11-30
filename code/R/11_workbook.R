# Step 11. Companion workbook: every exhibit of the paper as one sheet (outputs/tables_cancer.xlsx), under the file name of the earlier edition for
# the tables and under the name of the earlier chunk for the data of a figure. Reads the record of exhibits XL (R/06_house.R); writes the file to outputs/.
write_workbook <- function() {
  wb <- openxlsx::createWorkbook()
  hdr <- openxlsx::createStyle(fgFill = NAVY, fontColour = "white", textDecoration = "bold", halign = "center")
  for (nm in names(XL)) {
    df <- XL[[nm]]
    if (is.null(df) || !is.data.frame(df)) next
    sn <- substr(gsub("[^A-Za-z0-9_]", "_", nm), 1, 31)
    openxlsx::addWorksheet(wb, sn)
    openxlsx::writeData(wb, sn, df, headerStyle = hdr)
    openxlsx::setColWidths(wb, sn, cols = seq_len(ncol(df)), widths = "auto")
    openxlsx::freezePane(wb, sn, firstRow = TRUE)
  }
  openxlsx::saveWorkbook(wb, file.path(OUT_DIR, "tables_cancer.xlsx"), overwrite = TRUE)
}
