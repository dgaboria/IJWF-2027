###############################################################################
# Historical fire activity (30 and 100 km buffers)
# Boreal forests of northwestern Quebec, 2011-2025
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

# ---- Figure: area burned (bars) + number of fires (line) --------------------
fire_axes <- function(var, buffer) {
  if (buffer == 100) {
    if (var == "COMPOSITE") {
      list(prim = c(0, 16000), brk = seq(0, 16000, 4000), sec = c(0, 60), sbrk = pretty(c(0, 60), n = 6))
    } else {
      list(prim = c(0, 8000), brk = seq(0, 8000, 2000), sec = c(0, 20), sbrk = pretty(c(0, 20), n = 6))
    }
  } else {
    if (var == "COMPOSITE") {
      list(prim = c(0, 2000), brk = pretty(c(0, 2000), n = 6), sec = c(0, 10), sbrk = pretty(c(0, 10), n = 6))
    } else if (var %in% c("SCHON", "PESSIERE")) {
      list(prim = c(0, 5), brk = 0:5, sec = c(0, 4), sbrk = 0:4)
    } else if (var %in% c("DAVE", "WALT", "GAROT")) {
      list(prim = c(0, 150), brk = pretty(c(0, 150), n = 6), sec = c(0, 4), sbrk = 0:4)
    } else {
      list(prim = c(0, 1500), brk = pretty(c(0, 1500), n = 6), sec = c(0, 4), sbrk = 0:4)
    }
  }
}

make_fire_plot <- function(var, title, area_df, nbr_df, buffer, col = "#3A5FCD",
                           size_year = 13, size_title = 7,
                           year_breaks = seq(2011, 2025, 1),
                           size_ytext = 12, size_ytitle = 13,
                           title_hjust = -0.1,
                           min_frac = 0.001) {
  ax  <- fire_axes(var, buffer)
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

SIZE_YEAR   <- 9   # années, axe x (avant : 13)
SIZE_TITLE  <- 4    # noms de lac (avant : 7)
SIZE_YTEXT  <- 9     # valeurs des axes Y (avant : 12)
SIZE_YTITLE <- 9    # titres des axes Y (avant : 13)
YEARS_SHOW  <- seq(2011, 2025, 2)   # 2011, 2013, ..., 2025
TITLE_HJUST <- -0.02   # avant : -0.1 (plus proche de 0 = plus à gauche)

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


# ---- Final figure (portrait) -------------------------------------------------
# Gauche : 7 lacs x (30 km | 100 km) ; droite : composite 30 km / 100 km (grands)

col_100 <- "#1F3A93"   # dark blue
col_30  <- "#6CA6E8"   # light blue

# Petits panels (lacs individuels)
S_YEAR  <- 7;  S_TITLE <- 3;  S_YTEXT <- 7;  S_YTITLE <- 7
S_YEARS <- seq(2011, 2025, 4)        # 2011, 2015, 2019, 2023
S_HJUST <- -0.04
S_MINFRAC <- 0.02                    # hauteur minimale des barres (fraction de l'axe)

# Grands panels (composites)
L_YEAR  <- 10; L_TITLE <- 5;  L_YTEXT <- 10; L_YTITLE <- 11
L_YEARS <- seq(2011, 2025, 2)
L_HJUST <- -0.02
L_MINFRAC <- 0.01

make_panel <- function(v, buffer, large = FALSE) {
  area_df <- if (buffer == 30) arch_area_30 else arch_area_100
  nbr_df  <- if (buffer == 30) arch_nbr_30  else arch_nbr_100
  col     <- if (buffer == 30) col_30       else col_100
  
  # Titre : "- xx km" seulement pour les composites (grands panels)
  ttl <- if (large) paste0(" ", lake_names[v], " - ", buffer, " km") else paste0(" ", lake_names[v])
  
  make_fire_plot(v, ttl,
                 area_df, nbr_df, buffer, col = col,
                 size_year   = if (large) L_YEAR    else S_YEAR,
                 size_title  = if (large) L_TITLE   else S_TITLE,
                 year_breaks = if (large) L_YEARS   else S_YEARS,
                 size_ytext  = if (large) L_YTEXT   else S_YTEXT,
                 size_ytitle = if (large) L_YTITLE  else S_YTITLE,
                 title_hjust = if (large) L_HJUST   else S_HJUST,
                 min_frac    = if (large) L_MINFRAC else S_MINFRAC)
}

# Légende : carré bleu clair = 30 km, carré bleu foncé = 100 km
legend_df <- data.frame(x = 1:2, y = 1:2,
                        buffer = factor(c("30 km", "100 km"), levels = c("30 km", "100 km")))
legend_plot <- ggplot(legend_df, aes(x, y, colour = buffer)) +
  geom_point(shape = 15, size = 4) +
  scale_colour_manual(values = c("30 km" = col_30, "100 km" = col_100), name = NULL) +
  theme_void() +
  theme(legend.position = "top",
        legend.text = element_text(size = 9),
        legend.key.size = unit(0.4, "cm"))
fig_legend <- as_ggplot(get_legend(legend_plot))

# Gauche : on entrelace 30 km / 100 km pour chaque lac (ligne = un lac)
lakes_only <- setdiff(plot_order, "COMPOSITE")   # LOUP, NANO, DAVE, WALT, GAROT, SCHON, PESSIERE
left_plots <- unlist(lapply(lakes_only, function(v)
  list(make_panel(v, 30), make_panel(v, 100))), recursive = FALSE)

fig_left <- ggarrange(plotlist = left_plots, ncol = 2, nrow = length(lakes_only))

# Ajout de la légende au-dessus du bloc de gauche
fig_left <- ggarrange(fig_legend, fig_left, ncol = 1, nrow = 2,
                      heights = c(0.04, 1))

# Droite : composites, un au-dessus de l'autre
fig_right <- ggarrange(make_panel("COMPOSITE", 30,  large = TRUE),
                       make_panel("COMPOSITE", 100, large = TRUE),
                       ncol = 1, nrow = 2)

# Assemblage final
fig_final <- ggarrange(fig_left, fig_right, ncol = 2, nrow = 1,
                       widths = c(2, 1.3))
print(fig_final)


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
