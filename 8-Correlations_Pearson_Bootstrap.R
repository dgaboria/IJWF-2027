###############################################################################
# Spearman correlations: fire activity, charcoal deposition traps, and
# PM2.5 concentrations, all restricted to 2011-2024 (n = 14 years)
###############################################################################

if (!is.null(dev.list())) dev.off()
rm(list = ls())

# ---- Libraries --------------------------------------------------------------
library(corrplot)

# ---- Paths and settings (modify here only) ------------------------------------
dir_data <- "D:/PROJETS_POSTDOC/Trappes_charbon/Fichiers_scripts/"   # adapt
file_in  <- paste0(dir_data, "Data_boxplots.csv")

year_col   <- "Year"      # ADAPT: name of the year column in the csv
year_range <- 2011:2024   # study period

# ---- Data ---------------------------------------------------------------------
raw <- read.csv(file_in, header = TRUE, sep = ";", dec = ",", check.names = FALSE)

if (!year_col %in% names(raw))
  stop("Column '", year_col, "' not found. Available columns: ",
       paste(names(raw), collapse = ", "))

# Keep only 2011-2024 (also drops empty trailing rows, if any)
raw <- raw[which(raw[[year_col]] %in% year_range), ]
raw <- raw[order(raw[[year_col]]), ]
years <- raw[[year_col]]

# Safety checks
stopifnot(!anyDuplicated(years))
stopifnot(identical(as.integer(years), as.integer(year_range)))
cat("Years kept:", min(years), "-", max(years), "(n =", length(years), ")\n")

# The file has empty trailing columns: keep only the named variables
vars <- c("Fire_season_length", "Area_100km", "Area_30km",
          "Traps_area_sum", "Traps_nbr_sum", "Mean_PM2.5")
dat <- raw[, vars]

labels <- c(Fire_season_length       = "Fire season length",
            Area_100km               = "Area burned 100 km",
            Area_30km                = "Area burned 30 km",
            Traps_area_sum           = "Trap charcoal area",
            Traps_nbr_sum            = "Trap charcoal number",
            Mean_PM2.5               = "PM2.5")


# ---- Pearson + bootstrap (rééchantillonnage des années) -----------------------
B    <- 10000     # nombre de réplicats bootstrap
conf <- 0.95
set.seed(123)     # reproductibilité

boot_pearson <- function(x, y, B = 10000, conf = 0.95) {
  ok <- complete.cases(x, y); x <- x[ok]; y <- y[ok]
  n  <- length(x)
  r_obs <- cor(x, y, method = "pearson")
  
  # B x n matrice d'indices (années tirées avec remise)
  idx <- matrix(sample.int(n, n * B, replace = TRUE), nrow = B)
  r_b <- apply(idx, 1, function(i) suppressWarnings(cor(x[i], y[i])))
  r_b <- r_b[is.finite(r_b)]            # écarte les rééchantillons à variance nulle
  
  a  <- (1 - conf) / 2
  ci <- unname(quantile(r_b, c(a, 1 - a)))
  # p-value bootstrap bilatérale (H0 : r = 0), plancher = 1/B
  p  <- 2 * min(mean(r_b <= 0), mean(r_b >= 0))
  p  <- max(min(p, 1), 1 / length(r_b))
  
  list(n = n, r = r_obs, lo = ci[1], hi = ci[2], p = p,
       p_pearson = cor.test(x, y, method = "pearson")$p.value,
       n_valid = length(r_b))
}

k    <- length(vars)
rho  <- matrix(NA, k, k, dimnames = list(vars, vars))
pval <- matrix(NA, k, k, dimnames = list(vars, vars))
lo   <- hi <- pp <- nobs <- rho

for (i in 1:k) {
  for (j in 1:k) {
    if (i == j) { rho[i, j] <- 1; pval[i, j] <- 0; nobs[i, j] <- sum(!is.na(dat[[i]])); next }
    if (j < i) next
    res <- boot_pearson(dat[[i]], dat[[j]], B = B, conf = conf)
    rho[i, j]  <- rho[j, i]  <- res$r
    pval[i, j] <- pval[j, i] <- res$p
    lo[i, j]   <- lo[j, i]   <- res$lo
    hi[i, j]   <- hi[j, i]   <- res$hi
    pp[i, j]   <- pp[j, i]   <- res$p_pearson
    nobs[i, j] <- nobs[j, i] <- res$n
  }
}

# ---- Table (une ligne par paire) ----------------------------------------------
pairs <- which(upper.tri(rho), arr.ind = TRUE)
tab <- data.frame(
  Variable_1  = labels[vars[pairs[, 1]]],
  Variable_2  = labels[vars[pairs[, 2]]],
  n           = nobs[pairs],
  r           = round(rho[pairs], 3),
  IC95_low    = round(lo[pairs], 3),
  IC95_high   = round(hi[pairs], 3),
  p_boot      = signif(pval[pairs], 3),
  p_pearson   = signif(pp[pairs], 3),     # p classique, pour comparaison
  stringsAsFactors = FALSE
)
tab$Signif <- as.character(cut(tab$p_boot,
                               breaks = c(-Inf, 0.001, 0.01, 0.05, 0.1, Inf),
                               labels = c("***", "**", "*", ".", "ns")))
rownames(tab) <- NULL
print(tab, row.names = FALSE)

rho_print <- round(rho, 2); dimnames(rho_print) <- list(labels, labels)
print(rho_print)

# ---- Corrplot (Pearson, bootstrap) ----------------------------------------------
rho_plot  <- rho;  dimnames(rho_plot)  <- list(labels, labels)
pval_plot <- pval; dimnames(pval_plot) <- list(labels, labels)

# Palette: bleu (négatif) - blanc - rouge doux (positif)
col_corr <- colorRampPalette(c("#3A5FCD", "white", "#D6604D"))(200)

draw_corrplot <- function() {
  res <- corrplot(rho_plot,
                  method      = "color",
                  type        = "upper",
                  diag        = FALSE,
                  col         = col_corr,
                  col.lim     = c(-1, 1),        # échelle fixe de -1 à 1
                  tl.col      = "black", tl.srt = 45, tl.cex = 1,
                  cl.cex      = 0.9,
                  mar         = c(0, 0, 2, 0))
  
  # Coefficients + étoiles dessinés manuellement, mêmes coordonnées
  pos <- res$corrPos
  kk  <- nrow(pval_plot)
  x0  <- min(pos$x)
  y0  <- max(pos$y)
  
  for (i in 1:(kk - 1)) {
    for (j in (i + 1):kk) {
      p <- pval_plot[i, j]
      s <- as.character(cut(p, breaks = c(-Inf, 0.001, 0.01, 0.05, Inf),
                            labels = c("***", "**", "*", "")))
      x <- x0 + (j - 2)
      y <- y0 - (i - 1)
      text(x, y - 0.1, labels = sprintf("%.2f", rho_plot[i, j]),
           cex = 0.85, font = 2, col = "black", xpd = NA)
      text(x, y + 0.25, labels = s, cex = 1.8, font = 2,
           col = "black", xpd = NA)
    }
  }
}

# Affichage à l'écran
draw_corrplot()

# Export (décommenter au besoin)
# png(paste0(dir_data, "Corrplot_Pearson_boot.png"), width = 2400, height = 2400, res = 300)
# draw_corrplot(); dev.off()
# pdf(paste0(dir_data, "Corrplot_Pearson_boot.pdf"), width = 8, height = 8)
# draw_corrplot(); dev.off()

# write.csv2(tab, paste0(dir_data, "Pearson_boot_table.csv"), row.names = FALSE)


