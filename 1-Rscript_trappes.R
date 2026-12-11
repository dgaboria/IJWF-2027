###############################################################################
# Charcoal deposition in sediment traps (area and count)
# Boreal forests of northwestern Quebec, 2011-2025
###############################################################################

if (!is.null(dev.list())) dev.off()
rm(list = ls())

# ---- Libraries --------------------------------------------------------------
library(ggplot2)
library(ggpubr)
library(cowplot)
library(corrplot)
library(Kendall)
library(trend)
library(FactoMineR)
library(factoextra)

# ---- Paths (modify here only) -----------------------------------------------
dir_trap <- "D:/PROJETS_POSTDOC/Trappes_charbon/Fichiers_scripts/Trappes/"
dir_scr  <- "D:/PROJETS_POSTDOC/Trappes_charbon/Fichiers_scripts/"

# ---- Constants / helpers ----------------------------------------------------
lakes      <- c("DAVE", "GAROT", "LOUP", "NANO", "PESSIERE", "SCHON", "WALT")
vars       <- c(lakes, "COMPOSITE")
plot_order <- c("LOUP", "NANO", "DAVE", "WALT", "GAROT", "SCHON", "PESSIERE", "COMPOSITE")

lake_names <- c(DAVE = "Dave", GAROT = "Garot", LOUP = "Loup", NANO = "Nano",
                PESSIERE = "Pessière", SCHON = "Schön", WALT = "Walt",
                COMPOSITE = "Composite (sum)")
lake_lat   <- c(DAVE = "Dave 52.1°N", GAROT = "Garot 51.1°N", LOUP = "Loup 53.1°N",
                NANO = "Nano 53.0°N", PESSIERE = "Pessière 49.5°N",
                SCHON = "Schön 50.6°N", WALT = "Walt 51.9°N")

read_csv_fr <- function(path) read.csv(path, header = TRUE, sep = ";", dec = ",")

# Spearman between two tables (same column names, matched BY YEAR)
spearman_by_year <- function(x_df, y_df, sites = vars, x_label = NA, y_label = NA) {
  do.call(rbind, lapply(sites, function(v) {
    d <- merge(x_df[, c("YEAR", v)], y_df[, c("YEAR", v)],
               by = "YEAR", suffixes = c("_x", "_y"))
    x  <- d[[paste0(v, "_x")]]
    y  <- d[[paste0(v, "_y")]]
    ok <- complete.cases(x, y)
    tst <- suppressWarnings(cor.test(x[ok], y[ok], method = "spearman", exact = FALSE))
    data.frame(X = x_label, Y = y_label, Site = v, n_years = sum(ok),
               rho = unname(tst$estimate), p_value = tst$p.value)
  }))
}

add_signif <- function(tab) {
  tab$signif <- as.character(cut(tab$p_value,
                                 breaks = c(-Inf, 0.001, 0.01, 0.05, 0.1, Inf),
                                 labels = c("***", "**", "*", ".", "ns")))
  tab
}


traps_area <- read_csv_fr(paste0(dir_trap, "Area_mm2_Trappes_2011_2025.csv"))
traps_nbr  <- read_csv_fr(paste0(dir_trap, "Nbr_Trappes_2011_2025.csv"))

make_traps_plot <- function(var, title, area_df, nbr_df) {
  is_comp <- var == "COMPOSITE"
  prim <- if (is_comp) c(0, 100) else c(0, 40)
  sec  <- if (is_comp) c(0, 600) else if (var %in% c("LOUP", "NANO")) c(0, 250) else c(0, 80)
  div  <- sec[2] / prim[2]
  
  ggplot() +
    geom_bar(data = area_df, aes(x = YEAR, y = .data[[var]]),
             stat = "identity", width = 0.5, fill = "red") +
    geom_line(data = nbr_df, aes(x = YEAR, y = .data[[var]] / div),
              color = "black", linewidth = 1) +
    scale_x_continuous(breaks = seq(2011, 2025, 1)) +
    scale_y_continuous(name = expression("Char area (" * mm^2 * ")"),
                       limits = prim, breaks = pretty(prim, n = 6),
                       sec.axis = sec_axis(~ . * div, name = "Char count",
                                           breaks = pretty(sec, n = 6))) +
    theme_classic() +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 13, color = "black"),
          axis.title.x = element_blank(),
          axis.title.y.left  = element_text(color = "red", size = 13),
          axis.text.y.left   = element_text(color = "red", size = 12),
          axis.title.y.right = element_text(color = "black", size = 13),
          axis.text.y.right  = element_text(color = "black", size = 12),
          axis.line.y.left   = element_line(color = "red"),
          axis.ticks.y.left  = element_line(color = "red")) +
    annotate("text", x = -Inf, y = Inf, label = title,
             hjust = -0.1, vjust = 1.5, fontface = "bold", size = 7)
}

p_traps <- setNames(lapply(plot_order, function(v)
  make_traps_plot(v, paste0(" ", lake_names[v]), traps_area, traps_nbr)), plot_order)

fig_charcoal <- ggarrange(plotlist = p_traps, ncol = 3, nrow = 3); print(fig_charcoal)

# Spearman: char AREA vs char COUNT in traps
traps_cols <- setdiff(colnames(traps_area), "YEAR")
corr_traps <- add_signif(spearman_by_year(traps_area, traps_nbr, traps_cols,
                                          "Traps area", "Traps count"))
print(corr_traps)




