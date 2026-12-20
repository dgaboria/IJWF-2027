###############################################################################
# Historical fire activity (30 and 100 km buffers)
# Boreal forests of northwestern Quebec, 2011-2025
# Author : Dorian M. Gaboriau
# December 2026
###############################################################################

if (!is.null(dev.list())) dev.off()
rm(list = ls())

# ---- Libraries --------------------------------------------------------------
library(ggplot2)
library(ggpubr)

# ---- Paths (modify here only) -----------------------------------------------
dir_scr  <- "D:/PROJETS_POSTDOC/Trappes_charbon/Fichiers_scripts/"
dir_trap <- "D:/PROJETS_POSTDOC/Trappes_charbon/Fichiers_scripts/Trappes/"

read_csv_fr <- function(path) read.csv(path, header = TRUE, sep = ";", dec = ",")

# ---- Constants / helpers ----------------------------------------------------
lakes      <- c("DAVE", "GAROT", "LOUP", "NANO", "PESSIERE", "SCHON", "WALT")
vars       <- c(lakes, "COMPOSITE")
plot_order <- c("LOUP", "NANO", "DAVE", "WALT", "GAROT", "SCHON", "PESSIERE", "COMPOSITE")

lake_names <- c(DAVE = "Dave", GAROT = "Garot", LOUP = "Loup", NANO = "Nano",
                PESSIERE = "Pessière", SCHON = "Schön", WALT = "Walt",
                COMPOSITE = "Composite")

read_archives <- function(suffix) {
  setNames(lapply(vars, function(v) read_csv_fr(paste0(dir_trap, v, suffix))), vars)
}
arch_area_raw <- read_archives("_archivesbuffer.csv")
arch_nbr_raw  <- read_archives("_archivesbuffernbr.csv")

get_col <- function(df, buffer, site) {
  col <- grep(paste0("^X", buffer, "km_area(_km2)?$"), names(df), value = TRUE)
  if (length(col) != 1)
    stop("Column not found/ambiguous for ", site, " (", buffer, " km). Columns: ",
         paste(names(df), collapse = ", "))
  df[[col]]
}

build_archive <- function(raw_list, buffer) {
  out <- data.frame(YEAR = raw_list[["DAVE"]]$YEAR)
  for (v in vars) {
    stopifnot(identical(raw_list[[v]]$YEAR, out$YEAR))   # same years everywhere
    out[[v]] <- get_col(raw_list[[v]], buffer, v)
  }
  out
}

arch_area_100 <- build_archive(arch_area_raw, 100)
arch_nbr_100  <- build_archive(arch_nbr_raw,  100)
arch_area_30  <- build_archive(arch_area_raw, 30)
arch_nbr_30   <- build_archive(arch_nbr_raw,  30)

# ---- Composite: median of the 7 lakes ---------------------------------------

# Calculate annual median across the 7 lakes
calc_median_composite <- function(df) {
  
  df$COMPOSITE <- apply(
    df[, lakes, drop = FALSE],
    1,
    median,
    na.rm = TRUE
  )
  
  return(df)
}

# Replace summed composites with median composites
arch_area_100 <- calc_median_composite(arch_area_100)
arch_nbr_100  <- calc_median_composite(arch_nbr_100)

arch_area_30 <- calc_median_composite(arch_area_30)
arch_nbr_30  <- calc_median_composite(arch_nbr_30)

# ---- Figure: area burned (bars) + number of fires (line) --------------------

fire_axes <- function(var, buffer) {
  
  if (buffer == 100) {
    
    if (var == "COMPOSITE") {
      list(
        prim = c(0, 8000),
        brk = seq(0, 8000, 2000),
        sec = c(0, 20),
        sbrk = pretty(c(0, 20), n = 6)
      )
      
    } else {
      list(
        prim = c(0, 8000),
        brk = seq(0, 8000, 2000),
        sec = c(0, 20),
        sbrk = pretty(c(0, 20), n = 6)
      )
    }
    
  } else if (buffer == 30) {
    
    if (var == "COMPOSITE") {
      list(
        prim = c(0, 1500),
        brk = pretty(c(0, 1500), n = 6),
        sec = c(0, 4),
        sbrk = 0:4
      )
      
    } else if (var %in% c("SCHON", "PESSIERE")) {
      list(
        prim = c(0, 5),
        brk = 0:5,
        sec = c(0, 4),
        sbrk = 0:4
      )
      
    } else if (var %in% c("DAVE", "WALT", "GAROT")) {
      list(
        prim = c(0, 150),
        brk = pretty(c(0, 150), n = 6),
        sec = c(0, 4),
        sbrk = 0:4
      )
      
    } else {
      list(
        prim = c(0, 1500),
        brk = pretty(c(0, 1500), n = 6),
        sec = c(0, 4),
        sbrk = 0:4
      )
    }
    
  } else {
    stop("Buffer must be 30 or 100 km.")
  }
}

make_fire_plot <- function(var, title, area_df, nbr_df, buffer, col = "#3A5FCD",
                           size_year = 13, size_title = 7,
                           year_breaks = seq(2011, 2025, 1),
                           size_ytext = 12, size_ytitle = 13,
                           title_hjust = -0.1,
                           min_frac = 0.001) {
  ax <- fire_axes(var, buffer)
  div <- ax$sec[2] / ax$prim[2]
  
  min_h <- min_frac * ax$prim[2]      # hauteur minimale visible (fraction de l'axe)
  area_plot <- data.frame(YEAR = area_df$YEAR,
                          val  = ifelse(area_df[[var]] > 0, pmax(area_df[[var]], min_h), NA))
  
  ggplot() +
    geom_col(data = area_plot, aes(x = YEAR, y = val),
             width = 0.5, fill = col, colour = col, linewidth = 0.3, na.rm = TRUE) +
    geom_line(data = nbr_df, aes(x = YEAR, y = .data[[var]] / div),
              color = "black", linewidth = 1) +
    scale_x_continuous(breaks = year_breaks) +
    scale_y_continuous(name = "Area burned (km²)", limits = ax$prim, breaks = ax$brk,
                       sec.axis = sec_axis(~ . * div, name = "Fire occurrences",
                                           breaks = ax$sbrk)) +
    theme_classic() +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1,
                                     size = size_year, color = "black"),
          axis.title.x = element_blank(),
          axis.title.y.left  = element_text(color = col, size = size_ytitle),
          axis.text.y.left   = element_text(color = col, size = size_ytext),
          axis.title.y.right = element_text(color = "black", size = size_ytitle),
          axis.text.y.right  = element_text(color = "black", size = size_ytext),
          axis.line.y.left   = element_line(color = col),
          axis.ticks.y.left  = element_line(color = col)) +
    annotate("text", x = -Inf, y = Inf, label = title,
             hjust = title_hjust, vjust = 1.5, fontface = "bold", size = size_title)
}

make_fire_figure <- function(area_df, nbr_df, buffer) {
  plots <- lapply(plot_order, function(v)
    make_fire_plot(v, paste0(" ", lake_names[v]), area_df, nbr_df, buffer))
  ggarrange(plotlist = plots, ncol = 3, nrow = 3)
}

fig_fire_100 <- make_fire_figure(arch_area_100, arch_nbr_100, 100); print(fig_fire_100)

fig_fire_30 <- make_fire_figure(arch_area_30, arch_nbr_30, 30); print(fig_fire_30)

# ---- Faceted figure: 100 km (dark blue, top row) / 30 km (light blue, bottom row)

col_100 <- "#1F3A93"   # dark blue
col_30  <- "#6CA6E8"   # light blue

SIZE_YEAR   <- 9   
SIZE_TITLE  <- 4   
SIZE_YTEXT  <- 9     
SIZE_YTITLE <- 9   
YEARS_SHOW  <- seq(2011, 2025, 2)   
TITLE_HJUST <- -0.02   

make_set <- function(buffer) {
  area_df <- if (buffer == 30) arch_area_30 else arch_area_100
  nbr_df  <- if (buffer == 30) arch_nbr_30  else arch_nbr_100
  col     <- if (buffer == 30) col_30       else col_100
  
  plots <- lapply(plot_order, function(v)
    make_fire_plot(v, paste0(" ", lake_names[v], " - ", buffer, " km"),
                   area_df, nbr_df, buffer, col = col,
                   size_year = SIZE_YEAR, size_title = SIZE_TITLE,
                   year_breaks = YEARS_SHOW,
                   size_ytext = SIZE_YTEXT, size_ytitle = SIZE_YTITLE,
                   title_hjust = TITLE_HJUST))
  ggarrange(plotlist = plots, ncol = 4, nrow = 2)
}

fig_fire_facet <- ggarrange(make_set(30), make_set(100), ncol = 1, nrow = 2)
print(fig_fire_facet)


# ---- Final figure ---------------------------------------

col_30  <- "#2B7BBA"   # bleu moyen (plus contrasté que le bleu clair)
col_100 <- "#1F3A93"   # bleu foncé

F_TEXT  <- 11                          # chiffres des axes
F_NAME  <- 14                     # noms des lacs
F_AXIS  <- 12                         # titres communs
F_YEARS <- seq(2011, 2025, 2)

make_panel <- function(v, buffer, show_years = FALSE) {
  area_df <- if (buffer == 30) arch_area_30 else arch_area_100
  nbr_df <- if (buffer == 30) arch_nbr_30 else arch_nbr_100
  col <- if (buffer == 30) col_30 else col_100
  
  ax <- fire_axes(v, buffer)
  
  # Échelle spécifique au composite médian à 30 km dans fig_final
  if (v == "COMPOSITE" && buffer == 30) {
    ax$prim <- c(0, 2)  # Axe gauche : superficie brûlée (km²)
    ax$sec  <- c(0, 2)    # Axe droit : nombre de feux
  }
  
  # Conversion entre les deux axes Y
  div <- ax$sec[2] / ax$prim[2]
  
  # Trois graduations : minimum, milieu, maximum
  brk <- c(0, ax$prim[2] / 2, ax$prim[2])
  sbrk <- c(0, ax$sec[2] / 2, ax$sec[2])
  
  min_h <- 0.02 * ax$prim[2]          # hauteur minimale visible des barres
  bars  <- data.frame(YEAR = area_df$YEAR,
                      val  = ifelse(area_df[[v]] > 0, pmax(area_df[[v]], min_h), NA))
  
  g <- ggplot() +
    geom_col(data = bars, aes(x = YEAR, y = val), width = 0.7, fill = col, na.rm = TRUE) +
    geom_line(data = nbr_df, aes(x = YEAR, y = .data[[v]] / div),
              color = "black", linewidth = 0.6) +
    scale_x_continuous(breaks = F_YEARS, limits = c(2010.4, 2025.6), expand = c(0, 0)) +
    scale_y_continuous(limits = ax$prim, breaks = brk, expand = expansion(mult = c(0, 0.05)),
                       sec.axis = sec_axis(~ . * div, breaks = sbrk)) +
    labs(title = if (v == "COMPOSITE") "Composite (median)" else lake_names[[v]],
         x = NULL, y = NULL) +
    theme_classic() +
    theme(plot.title        = element_text(face = "bold", size = F_NAME, hjust = 0,
                                           margin = margin(b = 3)),
          axis.text.x       = element_text(angle = 90, vjust = 0.5, hjust = 1,
                                           size = F_TEXT, color = "black"),
          axis.text.y.left  = element_text(color = col, size = F_TEXT),
          axis.text.y.right = element_text(color = "black", size = F_TEXT),
          axis.line.y.left  = element_line(color = col),
          axis.ticks.y.left = element_line(color = col),
          plot.margin       = margin(t = 4, r = 8, b = 2, l = 8))
  
  # Années uniquement sous la dernière rangée
  if (!show_years) g <- g + theme(axis.text.x = element_blank())
  g
}

rows <- c(setdiff(plot_order, "COMPOSITE"), "COMPOSITE")
last <- rows[length(rows)]   # = "COMPOSITE" : les années s'affichent sous le composite
panels <- unlist(lapply(rows, function(v)
  list(make_panel(v, 30, v == last), make_panel(v, 100, v == last))), recursive = FALSE)

grid <- ggarrange(plotlist = panels, ncol = 2, nrow = length(rows), align = "v",
                  heights = c(rep(1, length(rows) - 1), 1.35))

# En-têtes des deux colonnes
header <- ggarrange(
  as_ggplot(text_grob("30 km",  face = "bold", size = 14, color = col_30)),
  as_ggplot(text_grob("100 km", face = "bold", size = 14, color = col_100)),
  ncol = 2)

body <- ggarrange(header, grid, ncol = 1, heights = c(0.03, 1))

# Titres d'axes écrits une seule fois pour toute la figure
fig_final <- annotate_figure(body,
                             left   = text_grob("Area burned (km²; bars)", rot = 90, size = F_AXIS),
                             right  = text_grob("Number of fires (line)", rot = 270, size = F_AXIS),
                             bottom = text_grob("Year", size = F_AXIS))

print(fig_final)

#ggsave(paste0(dir_scr, "Fig_fire_final.png"), fig_final,
# width = 7.5, height = 10, units = "in", dpi = 400, bg = "white")


# Composite values
composite_100 <- data.frame(YEAR = arch_area_100$YEAR,
                            AREA_100km = arch_area_100$COMPOSITE,
                            NBR_100km  = arch_nbr_100$COMPOSITE)
composite_30  <- data.frame(YEAR = arch_area_30$YEAR,
                            AREA_30km = arch_area_30$COMPOSITE,
                            NBR_30km  = arch_nbr_30$COMPOSITE)
print(composite_100)
print(composite_30)

# Spearman, archives: area burned vs number of fires (per lake + composite)

# ---- Spearman helpers --------------------------------------------------------
spearman_by_year <- function(df_x, df_y, cols, label_x = "X", label_y = "Y") {
  out <- do.call(rbind, lapply(cols, function(v) {
    ok  <- complete.cases(df_x[[v]], df_y[[v]])
    tst <- suppressWarnings(
      cor.test(df_x[[v]][ok], df_y[[v]][ok], method = "spearman", exact = FALSE)
    )
    data.frame(Site = v, Var_x = label_x, Var_y = label_y,
               n = sum(ok), rho = unname(tst$estimate), p_value = tst$p.value,
               stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  out
}

# Adds significance stars
add_signif <- function(df) {
  df$signif <- cut(df$p_value,
                   breaks = c(-Inf, 0.001, 0.01, 0.05, 0.1, Inf),
                   labels = c("***", "**", "*", ".", "ns"))
  df$rho     <- round(df$rho, 3)
  df$p_value <- signif(df$p_value, 3)
  df
}

corr_arch_100 <- add_signif(spearman_by_year(arch_area_100, arch_nbr_100, vars,
                                             "Area burned 100 km", "Nbr fires 100 km"))
corr_arch_30  <- add_signif(spearman_by_year(arch_area_30, arch_nbr_30, vars,
                                             "Area burned 30 km", "Nbr fires 30 km"))
print(corr_arch_100)
print(corr_arch_30)

# ============================================================
# Annual regional medians across the seven lakes (2011–2025)
# ============================================================

fire_medians <- data.frame(
  Year = arch_area_30$YEAR,
  Area_30km = arch_area_30$COMPOSITE,
  Fires_30km = arch_nbr_30$COMPOSITE,
  Area_100km = arch_area_100$COMPOSITE,
  Fires_100km = arch_nbr_100$COMPOSITE
)

# Display all annual medians
print(fire_medians, row.names = FALSE)

