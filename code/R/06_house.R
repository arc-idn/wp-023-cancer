# Step 6. House look of the exhibits: the chart colours of the paper (a few deliberate colours, as in the editions before), the chart theme with
# black x and y axes and no title (the title, the unit and the source of each exhibit are written in its caption), number formats, and the helpers that
# write the numbers behind every exhibit to outputs/tables/ (addXL and xlput). Reads R/arc_style.R (through R/04_setup.R) and the objects of
# R/05_load.R; writes nothing by itself.

## ---- House chart theme (black x and y axes, no grid) from R/arc_style.R, centre palette (NCD: navy) by name ------------------------
th   <- function(b = 12) theme_arc(b)
gfmt <- function(g) gt_arc(g)
NAVY <- arc_palette("NCD", "lead"); BLUE <- arc_palette("NCD", "tint"); TEAL <- ARC_FIX[["teal"]]
AMBER <- ARC_FIX[["gold"]]; RED <- ARC_FIX[["rust"]]; PURPLE <- ARC_FIX[["purple"]]
GREEN <- ARC_FIX[["green"]]; ORANGE <- ARC_FIX[["orange"]]; GREY <- ARC_FIX[["grey"]]
COLS6 <- c(NAVY, BLUE, TEAL, AMBER, RED, PURPLE)
SITE_COLS <- setNames(c(colorRampPalette(arc_palette("NCD", "cat")[1:8])(length(SITE_LAB) - 1), GREY), SITE_LAB)
ISLAND_COLS <- c("Jawa"=NAVY, "Sumatera"=BLUE, "Sulawesi"=TEAL, "Kalimantan"=AMBER, "Bali-Nusra"=PURPLE, "Maluku-Papua"=RED,
                 "Unknown"=GREY, "Tidak diketahui"=GREY)
LVL_COLS <- c("FKTP (Primary)"=TEAL, "FKRTL Outpatient"=BLUE, "FKRTL Inpatient"=NAVY)
MOD_COLS <- c("Chemotherapy"=PURPLE, "Radiotherapy"=AMBER, "Surgery/Procedure"=NAVY, "Diagnostic/Support"=TEAL,
              "Care/Inpatient"=BLUE, "Consultation"=GREEN, "Other"=GREY)
fmt <- function(x) formatC(round(as.numeric(x)), format = "d", big.mark = ",")
yrx <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))

## ---- A chart has no title, subtitle or source line of its own: the caption in the text carries all three ---------------------------
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) ggplot2::labs(...)

## ---- Companion tables: every exhibit writes the numbers it shows to outputs/tables/<name>.csv ---------------------------
XL <- list(); .fign <- list(); .FIGLAB <- "fig"
addXL <- function(name, df) {
  if (is.null(df) || !length(df)) return(invisible(df))
  d <- as.data.frame(df); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  XL[[name]] <<- d
  utils::write.csv(d, file.path(OUT_DIR, "tables", paste0(name, ".csv")), row.names = FALSE)
  invisible(df)
}
xlput <- function(name, df) { addXL(name, df); invisible(df) }
# every chart that is drawn from a data frame writes that data frame as <chunk of the earlier edition>_fig<n>.csv
ggplot <- function(data = NULL, mapping = ggplot2::aes(), ..., environment = parent.frame()) {
  if (is.data.frame(data)) {
    lab <- .FIGLAB
    .fign[[lab]] <<- (.fign[[lab]] %||% 0L) + 1L
    addXL(paste0(lab, "_fig", .fign[[lab]]), data) }
  ggplot2::ggplot(data, mapping, ..., environment = environment) }
