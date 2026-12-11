##########################################################################################
#Sediments from upper 10 cm cores collected in 2024 in each lake
##########################################################################################

if (!is.null(dev.list())) dev.off()
rm(list = ls())

# ---- Libraries --------------------------------------------------------------
library(devtools)
library(ggplot2)
library(ggpubr)

area<-read.csv("D:/PROJETS_POSTDOC/Trappes_charbon/Fichiers_scripts/Sediments/Area_mm2_10cm.csv",h=T,sep=";", dec = ',')
nbr<-read.csv('D:/PROJETS_POSTDOC/Trappes_charbon/Fichiers_scripts/Sediments/Nbr_10cm.csv',h=T,sep=";", dec = ',')

ylim.prim <- c(0,6)   # in this example, area
ylim.sec <- c(0,65)    # in this example, nbr

pessiere = ggplot() +
  geom_bar(data = area,
           aes(x = rev(YEAR), y = PESSIERE),
           stat = "identity", position = "dodge",
           width = 0.5, fill = "red", colour = "black", linewidth = 0.1) +
  
  geom_line(data = nbr,
            aes(x = rev(YEAR), y = PESSIERE / 12),
            color = "black", size = 1) +
  
  scale_x_continuous(
    breaks = c(0,0.5,1,1.5,2,2.5,3,3.5,4,4.5,5,5.5,6,6.5,7,7.5,8,8.5,9,9.5),
    labels = c("9.5","9","8.5","8","7.5","7","6.5","6","5.5","5","4.5","4",
               "3.5","3","2.5","2","1.5","1","0.5","0"), name = c('Depth in cm')
  ) +
  
  scale_y_continuous(
    name = expression("Char area (" * mm^2 * ")"),
    limits = ylim.prim,
    sec.axis = sec_axis(~ . * 12, name = "Char number")
  ) +
  
  theme_classic() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 13, color = "black"), axis.line.y.left = element_line(color = "red"), axis.ticks.y.left = element_line(color = "red"),
        axis.text.y.left = element_text(color = "red", size = 12), 
        axis.title.y.left = element_text(color = "red", size = 13),
        axis.text.y.right  = element_text(color = "black", size = 12),
        axis.title.y.right = element_text(color = "black", size = 13))+
  ggtitle(" Pessière")+
  theme(plot.title = element_text(face = "bold", size = 20))


pessiere

schon = ggplot() +
  geom_bar(data = area,
           aes(x = rev(YEAR), y = SCHON),
           stat = "identity", position = "dodge",
           width = 0.5, fill = "red", colour = "black", linewidth = 0.1) +
  
  geom_line(data = nbr,
            aes(x = rev(YEAR), y = SCHON / 12),
            color = "black", size = 1) +
  
  scale_x_continuous(
    breaks = c(0,0.5,1,1.5,2,2.5,3,3.5,4,4.5,5,5.5,6,6.5,7,7.5,8,8.5,9,9.5),
    labels = c("9.5","9","8.5","8","7.5","7","6.5","6","5.5","5","4.5","4",
               "3.5","3","2.5","2","1.5","1","0.5","0"), name = c('Depth in cm')
  ) +
  
  scale_y_continuous(
    name = expression("Char area (" * mm^2 * ")"),
    limits = ylim.prim,
    sec.axis = sec_axis(~ . * 12, name = "Char number")
  ) +
  
  theme_classic() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 13, color = "black"), axis.line.y.left = element_line(color = "red"), axis.ticks.y.left = element_line(color = "red"),
        axis.text.y.left = element_text(color = "red", size = 12), 
        axis.title.y.left = element_text(color = "red", size = 13),
        axis.text.y.right  = element_text(color = "black", size = 12),
        axis.title.y.right = element_text(color = "black", size = 13))+
  ggtitle(" Schön")+
  theme(plot.title = element_text(face = "bold", size = 20))

schon

garot = ggplot() +
  geom_bar(data=area, aes(x=rev(YEAR), y = GAROT), stat = 'identity', position="dodge", width = 0.5, fill = 'red', colour = "black", linewidth = 0.1)+
  geom_line(data= nbr, aes(x = rev(YEAR), y = GAROT/12), color = 'black', size = 1)+
  #geom_smooth(method = "loess", level = .90,colour="black")+
  scale_x_continuous(breaks = c(0,0.5,1,1.5,2,2.5,3,3.5,4,4.5,5,5.5,6,6.5,7,7.5,8,8.5,9,9.5), labels = c("9.5", "9", "8.5", "8", "7.5", "7", "6.5", "6", "5.5", "5", "4.5", '4', '3.5', '3', '2.5', '2', '1.5', '1', '0.5', '0'), name = c('Depth in cm'))+
  scale_y_continuous(
    name = expression("Char area (" * mm^2 * ")"),
    limits = ylim.prim,
    sec.axis = sec_axis(~ . * 12, name = "Char number")
  ) +  theme_classic()+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 13, color = "black"), axis.line.y.left = element_line(color = "red"), axis.ticks.y.left = element_line(color = "red"),
        axis.text.y.left = element_text(color = "red", size = 12), 
        axis.title.y.left = element_text(color = "red", size = 13),
        axis.text.y.right  = element_text(color = "black", size = 12),
        axis.title.y.right = element_text(color = "black", size = 13))+
  ggtitle(' Garot')+
  theme(plot.title = element_text(face = "bold", size = 20))

garot

walt = ggplot() +
  geom_bar(data=area, aes(x=rev(YEAR), y = WALT), stat = 'identity', position="dodge", width = 0.5, fill = 'red', colour = "black", linewidth = 0.1)+
  geom_line(data= nbr, aes(x = rev(YEAR), y = WALT/12), color = 'black', size = 1)+
  scale_y_continuous(
    name = expression("Char area (" * mm^2 * ")"),
    limits = ylim.prim,
    sec.axis = sec_axis(~ . * 12, name = "Char number")
  ) +  scale_x_continuous(breaks = c(0,0.5,1,1.5,2,2.5,3,3.5,4,4.5,5,5.5,6,6.5,7,7.5,8,8.5,9,9.5), labels = c("9.5", "9", "8.5", "8", "7.5", "7", "6.5", "6", "5.5", "5", "4.5", '4', '3.5', '3', '2.5', '2', '1.5', '1', '0.5', '0'), name = c('Depth in cm'))+
  theme_classic()+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 13, color = "black"), axis.line.y.left = element_line(color = "red"), axis.ticks.y.left = element_line(color = "red"),
        axis.text.y.left = element_text(color = "red", size = 12), 
        axis.title.y.left = element_text(color = "red", size = 13),
        axis.text.y.right  = element_text(color = "black", size = 12),
        axis.title.y.right = element_text(color = "black", size = 13))+
  ggtitle(' Walt')+
  theme(plot.title = element_text(face = "bold", size = 20))

walt

dave = ggplot() +
  geom_bar(data=area, aes(x=rev(YEAR), y = DAVE), stat = 'identity', position="dodge", width = 0.5, fill = 'red', colour = "black", linewidth = 0.1)+
  geom_line(data= nbr, aes(x = rev(YEAR), y = DAVE/12), color = 'black', size = 1)+
  scale_y_continuous(
    name = expression("Char area (" * mm^2 * ")"),
    limits = ylim.prim,
    sec.axis = sec_axis(~ . * 12, name = "Char number")
  ) +  scale_x_continuous(breaks = c(0,0.5,1,1.5,2,2.5,3,3.5,4,4.5,5,5.5,6,6.5,7,7.5,8,8.5,9,9.5), labels = c("9.5", "9", "8.5", "8", "7.5", "7", "6.5", "6", "5.5", "5", "4.5", '4', '3.5', '3', '2.5', '2', '1.5', '1', '0.5', '0'), name = c('Depth in cm'))+
  theme_classic()+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 13, color = "black"), axis.line.y.left = element_line(color = "red"), axis.ticks.y.left = element_line(color = "red"),
        axis.text.y.left = element_text(color = "red", size = 12), 
        axis.title.y.left = element_text(color = "red", size = 13),
        axis.text.y.right  = element_text(color = "black", size = 12),
        axis.title.y.right = element_text(color = "black", size = 13))+
  ggtitle(' Dave')+
  theme(plot.title = element_text(face = "bold", size = 20))

dave

nano = ggplot() +
  geom_bar(data=area, aes(x=rev(YEAR), y = NANO), stat = 'identity', position="dodge", width = 0.5, fill = 'red', colour = "black", linewidth = 0.1)+
  geom_line(data= nbr, aes(x = rev(YEAR), y = NANO/12), color = 'black', size = 1)+
  scale_x_continuous(breaks = c(0,0.5,1,1.5,2,2.5,3,3.5,4,4.5,5,5.5,6,6.5,7,7.5,8,8.5,9,9.5), labels = c("9.5", "9", "8.5", "8", "7.5", "7", "6.5", "6", "5.5", "5", "4.5", '4', '3.5', '3', '2.5', '2', '1.5', '1', '0.5', '0'), name = c('Depth in cm'))+
  scale_y_continuous(
    name = expression("Char area (" * mm^2 * ")"),
    limits = ylim.prim,
    sec.axis = sec_axis(~ . * 12, name = "Char number")
  ) +  theme_classic()+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 13, color = "black"), axis.line.y.left = element_line(color = "red"), axis.ticks.y.left = element_line(color = "red"),
        axis.text.y.left = element_text(color = "red", size = 12), 
        axis.title.y.left = element_text(color = "red", size = 13),
        axis.text.y.right  = element_text(color = "black", size = 12),
        axis.title.y.right = element_text(color = "black", size = 13))+
  ggtitle(' Nano')+
  theme(plot.title = element_text(face = "bold", size = 20))

nano

loup = ggplot() +
  geom_bar(data=area, aes(x=rev(YEAR), y = LOUP), stat = 'identity', position="dodge", width = 0.5, fill = 'red', colour = "black", linewidth = 0.1)+
  geom_line(data= nbr, aes(x = rev(YEAR), y = LOUP/12), color = 'black', size = 1)+
  #geom_smooth(method = "loess", level = .90,colour="black")+
  scale_x_continuous(breaks = c(0,0.5,1,1.5,2,2.5,3,3.5,4,4.5,5,5.5,6,6.5,7,7.5,8,8.5,9,9.5), labels = c("9.5", "9", "8.5", "8", "7.5", "7", "6.5", "6", "5.5", "5", "4.5", '4', '3.5', '3', '2.5', '2', '1.5', '1', '0.5', '0'), name = c('Depth in cm'))+
  scale_y_continuous(
    name = expression("Char area (" * mm^2 * ")"),
    limits = ylim.prim,
    sec.axis = sec_axis(~ . * 12, name = "Char number")
  ) +  theme_classic()+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1, size = 13, color = "black"), axis.line.y.left = element_line(color = "red"), axis.ticks.y.left = element_line(color = "red"),
        axis.text.y.left = element_text(color = "red", size = 12), 
        axis.title.y.left = element_text(color = "red", size = 13),
        axis.text.y.right  = element_text(color = "black", size = 12),
        axis.title.y.right = element_text(color = "black", size = 13))+
  ggtitle(' Loup')+
  theme(plot.title = element_text(face = "bold", size = 20))
loup

##########################################################################################
fig = ggarrange(loup, nano, dave, walt, garot, schon, pessiere,  ncol = 3, nrow = 3)
fig
getwd()


##########################################################################################
##########################################################################################
##########################################################################################
#TAUX ACCUMULATION
##########################################################################################
##########################################################################################
##########################################################################################

#GAROT
depth <- c(0,0.25,1.25,2.25,3.25,4.25,5.25,6.25,7.25,8.25)
age   <- c(0,1.4,13.24,32.61,48.24,63.34,79.97,98.28,119.08,158.93)
coring <- 2024.10                            # date réelle de carottage

seg_rate <- diff(depth) / diff(age)         # cm/an entre deux points
fine     <- seq(0.025, 7.975, by = 0.05)    # pas fins de 0,05 cm
r        <- seg_rate[findInterval(fine, depth)]
duree    <- as.numeric(tapply(0.05 / r, floor(fine / 0.5), sum))

res <- data.frame(
  top       = seq(0, 7.5, 0.5),
  bottom    = seq(0.5, 8, 0.5),
  taux_mm_an = 5 / duree,
  duree_ans  = duree,
  annee_haut = coring - c(0, head(cumsum(duree), -1)),
  annee_bas  = coring - cumsum(duree))
res

depths <- seq(0, 9.5, 0.5)
i <- match(depths, res$top)
etiq <- ifelse(is.na(i),
               paste(depths, "cm"),
               sprintf("%s cm (%d-%d)", depths,
                       floor(res$annee_bas[i]), floor(res$annee_haut[i])))

depths <- seq(0, 9.5, 0.5)
i <- match(depths, res$top)
etiq <- ifelse(is.na(i), "", floor(res$annee_bas[i]))

garot2 <- garot +
  geom_text(data = res,
            aes(x = 9.5 - top, y = 5.7, label = sprintf("%.2f", taux_mm_an)),
            colour = "black", angle = 90, size = 3.5) +
  scale_x_continuous(breaks = 9.5 - depths, labels = etiq,
                     name = "Estimated year (base of slice)") +
  labs(subtitle = "Sedimentation rate (mm/yr)")+
  theme(plot.subtitle = element_text(hjust = 0.95, colour = "black",
                                     margin = margin(t = 10, b = 5)))
garot2


#LOUP ET NANO
llp <- data.frame(
  depth = c(0.5,1,1.5,2,2.5,3.5,4.5,5.5,6.5,7.5,8.5,10,11.5,13.5),
  pb    = c(798,799,796,800,688,586,447,299,222,80,106,78,41,27))
lna <- data.frame(depth = llp$depth,
                  pb = c(203,206,135,145,89,49,36,17,16,15,13,10,12,12))

crs_pb <- function(df, sup, zmax, coring = 2024.7) {
  th    <- diff(c(0, df$depth))
  inv   <- pmax(df$pb - sup, 0) * th
  below <- sum(inv) - cumsum(inv)
  ok    <- below > 1e-6
  age   <- log(sum(inv) / below[ok]) * 22.3 / log(2)
  b     <- seq(0, zmax, 0.5)
  a     <- approx(c(0, df$depth[ok]), c(0, age), xout = b)$y
  data.frame(top = head(b, -1), bottom = b[-1],
             taux_mm_an = 5 / diff(a), duree_ans = diff(a),
             annee_haut = coring - head(a, -1),
             annee_bas  = coring - a[-1])
}
res_loup <- crs_pb(llp, sup = 27, zmax = 8)
res_nano <- crs_pb(lna, sup = 10, zmax = 4.5)

ajouter_dates <- function(p, res) {
  depths <- seq(0, 9.5, 0.5)
  
  # années aux limites des tranches (surface = année de carottage)
  bornes <- c(0, res$bottom)
  annees <- floor(c(res$annee_haut[1], res$annee_bas))
  ok     <- !is.na(annees)
  
  p +
    scale_x_continuous(
      breaks = 9.5 - depths,
      labels = as.character(depths),
      name   = "Depth in cm",
      sec.axis = dup_axis(
        breaks = 9.75 - bornes[ok],
        labels = annees[ok],
        name   = "Estimated year")
    ) +
    theme(
      axis.text.x.top  = element_text(angle = 90, hjust = 0, vjust = 0.5,
                                      size = 11, colour = "black"),
      axis.title.x.top = element_text(size = 13, margin = margin(b = 5))
    )
}

garot2 <- ajouter_dates(garot, res)
loup2  <- ajouter_dates(loup,  res_loup)
nano2  <- ajouter_dates(nano,  res_nano)

fig <- ggarrange(loup2, nano2, dave, walt, garot2, schon, pessiere,
                 ncol = 3, nrow = 3, align = "hv")
fig



##########################################################################
##########################################################################
lacs <- c(LOUP = "Loup", NANO = "Nano", DAVE = "Dave", WALT = "Walt",
          GAROT = "Garot", SCHON = "Sch\u00f6n", PESSIERE = "Pessi\u00e8re")

# ---- 1. Profondeur atteinte en 2011 (debut des trappes) -----------------
# Garot : ages CRS fournis
garot_age <- data.frame(
  depth = c(0,0.25,1.25,2.25,3.25,4.25,5.25,6.25,7.25,8.25),
  age   = c(0,1.4,13.24,32.61,48.24,63.34,79.97,98.28,119.08,158.93))

# Loup et Nano : ages CRS calcules a partir du Pb-210 total (Bq/kg)
prof <- c(0.5,1,1.5,2,2.5,3.5,4.5,5.5,6.5,7.5,8.5,10,11.5,13.5)
crs_pb <- function(pb, sup) {
  inv   <- pmax(pb - sup, 0) * diff(c(0, prof))
  reste <- sum(inv) - cumsum(inv)
  ok    <- reste > 1e-6
  data.frame(depth = c(0, prof[ok]),
             age   = c(0, log(sum(inv) / reste[ok]) * 22.3 / log(2)))
}
ages <- list(
  Loup  = crs_pb(c(798,799,796,800,688,586,447,299,222,80,106,78,41,27), 27),
  Nano  = crs_pb(c(203,206,135,145,89,49,36,17,16,15,13,10,12,12), 10),
  Garot = garot_age)

lim2011 <- data.frame(
  lac = factor(names(ages), levels = lacs),
  z   = sapply(ages, function(a) approx(a$age, a$depth, xout = coring - 2011, ties = mean)$y))

# ---- 2. Donnees en format long ------------------------------------------
long <- function(d) do.call(rbind, lapply(names(lacs), function(l)
  data.frame(lac = factor(lacs[[l]], levels = lacs),
             prof = d$YEAR, val = d[[l]])))

# ---- 3. Figure ----------------------------------------------------------
panneau <- function(d, titre, couleur) {
  ggplot(long(d), aes(x = val, y = prof + 0.25)) +
    geom_col(orientation = "y", width = 0.45, fill = couleur) +
    geom_hline(data = lim2011, aes(yintercept = z), linetype = "dashed") +
    facet_wrap(~ lac, nrow = 1, drop = FALSE) +
    scale_y_reverse(breaks = 0:10) +
    labs(x = titre, y = "Profondeur (cm)") +
    theme_classic(base_size = 13) +
    theme(strip.background = element_blank(),
          strip.text = element_text(face = "bold"))
}


# ---- 4. Taux d'accumulation (mm/an) : Garot, Loup, Nano -----------------
# Chaque point = tranche de 0,5 cm, placee a la profondeur de son sommet
b <- seq(0, 8, 0.5)

taux <- do.call(rbind, lapply(names(ages), function(l) {
  a <- approx(ages[[l]]$depth, ages[[l]]$age, xout = b, ties = mean)$y
  data.frame(lac = l, prof = head(b, -1), taux = 5 / diff(a))
}))

# Retirer les tranches hors du modele d'age
taux <- taux[!is.na(taux$taux), ]
# Nano : au-dela de 4,5 cm, activite trop proche du fond
taux <- taux[!(taux$lac == "Nano" & taux$prof > 4), ]

# Loup : arret a 6 cm (derniere tranche : 5,5-6 cm)
taux <- taux[!(taux$lac == "Loup" & taux$prof >= 6), ]

taux$lac <- factor(taux$lac, levels = c("Garot", "Loup", "Nano"))

noms <- c(Garot = "Garot", Loup = "Loup", Nano = "Nano")
coul <- c(Garot = "#F8766D", Loup = "#00BA38", Nano = "#619CFF")

fig_taux <- ggplot(taux, aes(prof, taux, colour = lac)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2.5) +
  scale_colour_manual(values = coul, labels = noms) +
  scale_x_continuous(breaks = head(b, -1)) +
  labs(x = "Depth (cm)", y = expression("Sediment accumulation rate (mm " * yr^-1 * ")"), colour = NULL)+     
  theme_classic(base_size = 14) +
  theme(legend.position = "top")

fig_taux
