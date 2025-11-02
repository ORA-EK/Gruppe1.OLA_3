library(dplyr)
library(ggplot2)

PF <- PF2025
FORV1_ <- uge41
#Vektor 1: realvækst, for privatforbrug 
pfveakst <- c(diff(log(PF$`P.31 Privatforbrug`),lag=4)*100)

#Data.frame af realvækst
pfdf <- as.data.frame(pfveakst)

#Nu skal vi have indelt vores datasæt fra måneder til kvartalrt- vi bruger OLA1, opg 5.2:

# Gør alle datakolonner (undtagen dato) numeriske
forvn <- FORV1_[ , -1, drop = FALSE]
forvn[] <- lapply(forvn, function(x) as.numeric(gsub(",", ".", x)))

#lav dataen kvatalvis
fend <- data.frame(matrix(nrow = 0, ncol = ncol(forvn)))
names(fend) <- names(forvn)

for(i in seq(3, nrow(forvn), by = 3)){
  rows  <- (i-2):i
  means <- colMeans(forvn[rows, , drop = FALSE], na.rm = TRUE)
  fend  <- rbind(fend, as.data.frame.list(means))  # bevarer numerisk type
}

#isoler de forskellige spørgsmål

spg1 <- as.numeric(fend[,1])
spg2 <- as.numeric(fend[,2])
spg3 <- as.numeric(fend[,3])
spg4 <- as.numeric(fend[,4])
spg5 <- as.numeric(fend[,5])
spg6 <- -as.numeric(fend[,6])
spg7 <- as.numeric(fend[,7])
spg8 <- -as.numeric(fend[,8])
spg9 <- as.numeric(fend[,9])
spg10 <- as.numeric(fend[,10])
spg11 <- as.numeric(fend[,11])
spg12 <- as.numeric(fend[,12])

#Kig på korrelation
cor(pfveakst,spg1)
cor(pfveakst,spg2)
cor(pfveakst,spg3)
cor(pfveakst,spg4)
cor(pfveakst,spg5)
cor(pfveakst,spg6)
cor(pfveakst,spg7)
cor(pfveakst,spg8)
cor(pfveakst,spg9)
cor(pfveakst,spg10)
cor(pfveakst,spg11)
cor(pfveakst,spg12)

####################################################

#prøv at finde 4 kvartal fra FORV1 til FEND 
kvartal_labels <- rep(c("K1","K2","K3","K4"), times = nrow(fend)/4)

n <- nrow(fend)
kvartal_mdr <- rep(c("K1","K2","K3","K4"), length.out = n)

# Tving de sidste to måneder til K1 og K2
if (n >= 2) kvartal_mdr[(n-1):n] <- c("K1","K2")
#lave mdr til kvartal
fend$kvartal <- kvartal_mdr
fend_Q4 <- fend[fend$kvartal == "K4", ]

############################################
#lave nkn1(altså pfdf) til den nye fend
kvartal_labels1 <- rep(c("K1","K2","K3","K4"), times = nrow(pfdf)/4)

n <- nrow(pfdf)
kvartal_mdr1 <- rep(c("K1","K2","K3","K4"), length.out = n)

# Tving de sidste to måneder til K1 og K2
if (n >= 2) kvartal_mdr1[(n-1):n] <- c("K1","K2")
#lave mdr til kvartal
pfdf$kvartal <- kvartal_mdr1
pfdf_Q4 <- pfdf[pfdf$kvartal == "K4", ]
######################grafisk med k4#################3
#det er ikke fend men nkn1

pfdf_Q4$veakst <- as.integer(pfdf_Q4$pfveakst>0)

pfdf_Q4$veakst <- factor(pfdf_Q4$veakst, levels = c(0,1), labels = c("ned","op"))
summary(pfdf_Q4$veakst)

##################################################### nu er det tid til at kigge på måneder 10,11,12
####Her kigger vi kun på kvatal 4
FORV1_ <- Uge44
df_vinter <- FORV1_[grep("M(10|11|12)$", FORV1_$...1), ]

# --- Hjælperfunktion: plot oktober–december for valgfri kolonne ---
plot_okt_nov_dec <- function(FORV1_, kolnavn,
                             ylab   = kolnavn,
                             title  = "Forbrugertillid - oktober, november, december") {
  # 1) Filtrér M10, M11 og M12
  df_vinter <- FORV1_[grep("M(10|11|12)$", FORV1_$...1), ]
  
  # 2) Hent år og måned ud fra formatet "YYYYMmm"
  dato_str <- df_vinter$...1
  aar  <- as.integer(substr(dato_str, 1, 4))
  maan <- as.integer(sub(".*M", "", dato_str))
  
  # 3) Sikr numeriske værdier (hvis der bruges komma som decimal)
  df_vinter[[kolnavn]] <- as.numeric(gsub(",", ".", df_vinter[[kolnavn]]))
  
  # 4) Forbered data til ggplot
  df_plot <- data.frame(
    aar   = factor(aar, levels = sort(unique(aar))),
    maan  = factor(maan, levels = c(10, 11, 12),
                   labels = c("Oktober", "November", "December")),
    værdi = df_vinter[[kolnavn]]
  )
  
  # 5) Lav kolonnediagram
  ggplot(df_plot, aes(x = aar, y = værdi, fill = maan)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.7) +
    labs(
      x = "År", y = ylab, fill = "Måned",
      title = title,
      subtitle = kolnavn
    ) +
    theme_minimal(base_size = 13) +
    theme(
      legend.position = "bottom",
      panel.grid.minor = element_blank(),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
}
####################
###Så gør vi for DST's spørgsmål##############
# ----------------- DST samlet gennemsnit (spg1–spg5) -----------------


# 1) Beregn gennemsnit for DST’s 5 spørgsmål (brug kolonnenavne)
dst_kolonner <- c(
  "Familiens økonomiske situation i dag, sammenlignet med for et år siden",
  "Familiens økonomiske  situation om et år, sammenlignet med i dag",
  "Danmarks økonomiske situation i dag, sammenlignet med for et år siden",
  "Danmarks økonomiske situation om et år, sammenlignet med i dag",
  "Anskaffelse af større forbrugsgoder, inden for de næste 12 mdr."
)

# Lav dem numeriske (hvis nødvendigt)
df_vinter[dst_kolonner] <- lapply(df_vinter[dst_kolonner], function(x) as.numeric(gsub(",", ".", x)))

# Beregn gennemsnittet
df_vinter$DST_snit <- rowMeans(df_vinter[dst_kolonner], na.rm = TRUE)

# 2) Plot DST’s gennemsnit for oktober–november–december
dato_str <- df_vinter$...1
aar  <- as.integer(substr(dato_str, 1, 4))
maan <- as.integer(sub(".*M", "", dato_str))

df_plot <- data.frame(
  aar   = factor(aar, levels = sort(unique(aar))),
  maan  = factor(maan, levels = c(10, 11, 12),
                 labels = c("Oktober", "November", "December")),
  værdi = df_vinter$DST_snit
)

ggplot(df_plot, aes(x = aar, y = værdi, fill = maan)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  labs(
    x = "År",
    y = "Nettotal (gennemsnit af DST’s 5 spørgsmål)",
    fill = "Måned",
    title = "DST's samlede forbrugertillid - oktober, november, december",
    subtitle = "Gennemsnit af spørgsmål 1–5 (DST)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
###############################
# --- Vores Kombi5: spg 3, 5, 7, 9, 11 (med præcise navne) ---
kombi5_kolonner <- c(
  "Danmarks økonomiske situation i dag, sammenlignet med for et år siden",   # spg 3
  "Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket",        # spg 5
  "Priser om et år, sammenlignet med i dag",                                  # spg 7
  "Anskaffelse af større forbrugsgoder, inden for de næste 12 mdr.",         # spg 9
  "Regner med at kunne spare op i de kommende 12 måneder"                    # spg 11
)

# Gør kolonnerne numeriske (komma -> punktum)
df_vinter[kombi5_kolonner] <- lapply(df_vinter[kombi5_kolonner], function(x) as.numeric(gsub(",", ".", x)))

# Beregn gennemsnit for Kombi5
df_vinter$Kombi5_snit <- rowMeans(df_vinter[kombi5_kolonner], na.rm = TRUE)

# Forbered datoer
dato_str <- df_vinter$...1
aar  <- as.integer(substr(dato_str, 1, 4))
maan <- as.integer(sub(".*M", "", dato_str))

df_plot <- data.frame(
  aar   = factor(aar, levels = sort(unique(aar))),
  maan  = factor(maan, levels = c(10, 11, 12),
                 labels = c("Oktober", "November", "December")),
  værdi = df_vinter$Kombi5_snit
)

# Plot: Kombi5 gennemsnit for okt/nov/dec
ggplot(df_plot, aes(x = aar, y = værdi, fill = maan)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  labs(
    x = "År",
    y = "Nettotal (gennemsnit af spg 3, 5, 7, 9, 11)",
    fill = "Måned",
    title = "Kombi5 – oktober, november, december",
    subtitle = "Gennemsnit af spørgsmål 3, 5, 7, 9 og 11"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
# ----------------- Brug funktionen til vores spørgsmål -----------------

# Spørgsmål 1
kol1 <- "Familiens økonomiske situation i dag, sammenlignet med for et år siden"
plot_okt_nov_dec(FORV1_, kol1,
                 ylab = "Nettotal - Familiens økonomi i dag vs. for et år siden",
                 title = "Forbrugertillid - okt/nov/dec")

# Spørgsmål 2
kol2 <- "Familiens økonomiske  situation om et år, sammenlignet med i dag"
plot_okt_nov_dec(FORV1_, kol2,
                 ylab = "Nettotal - Familiens økonomi om et år vs. i dag")

# Spørgsmål 3
kol3 <- "Danmarks økonomiske situation i dag, sammenlignet med for et år siden"
plot_okt_nov_dec(FORV1_, kol3,
                 ylab = "Nettotal - Danmarks økonomi i dag vs. for et år siden")

# Spørgsmål 9
kol4 <- "Anskaffelse af større forbrugsgoder, inden for de næste 12 mdr."
plot_okt_nov_dec(FORV1_, kol4,
                 ylab = "Nettotal - Større forbrugsgoder (næste 12 mdr.)")

########### OPGAVE 3.1 – Forudsig julehandel (K4) med M10 fra uge43 ###########

# 1) Dummy for årlig vækst (2000K1–2025K2)
y <- as.integer(pfveakst > 0)
n <- length(y)

# 2) DST’s kvartalsindikator (som før, på uge41/kvartalsdata)
sam_DST_spg <- (spg1[1:n] + spg2[1:n] + spg3[1:n] + spg4[1:n] + spg5[1:n]) / 5

# 3) Logistisk model (trænes kun på 2000K1–2025K2)
mod_DST <- glm(y ~ sam_DST_spg, family = binomial())

# 4) Hent M10 fra uge44 (sidste række) og lav en M10-udgave af DST-indikatoren
DI <- Uge44
DI1 <- DI[, -1, drop = FALSE]
DI1[] <- lapply(DI1, function(x) as.numeric(gsub(",", ".", x)))

# Antag: sidste række i uge44 er M10
m10_row <- tail(DI1, 1)
m10_dst <- mean(as.numeric(m10_row[ , 1:5]), na.rm = TRUE)  

# 5) Forudsig sandsynlighed for "op" i julehandlen 2025 (K4)
p_K4_2025 <- predict(mod_DST,
                     newdata = data.frame(sam_DST_spg = m10_dst),
                     type = "response")
retning_K4_2025 <- ifelse(p_K4_2025 >= 0.5, "op", "ned")

# 6) Resultat
round(p_K4_2025, 3)
retning_K4_2025

#######Vores egen inditikator###########
##################

# 1) Dummy for årlig vækst (2000K1–2025K2)
y <- as.integer(pfveakst > 0)
n <- length(y)

# 2) Vores indikator (Top-5: spg3, spg5, spg7, spg9, spg11) på kvartalsdata (uge41)
sam_TOP5_spg <- (spg3[1:n] + spg5[1:n] + spg7[1:n] + spg9[1:n] + spg11[1:n]) / 5

# 3) Logistisk model (trænes kun på 2000K1–2025K2)
mod_TOP5 <- glm(y ~ sam_TOP5_spg, family = binomial())

# 4) Hent M10 fra uge43 (sidste række) og lav M10-udgave af vores Top-5-indikator
DI <- Uge43
DI1 <- DI[, -1, drop = FALSE]
DI1[] <- lapply(DI1, function(x) as.numeric(gsub(",", ".", x)))

# Antag: sidste række i uge43 er M10
m10_row <- tail(DI1, 1)
m10_top5 <- mean(as.numeric(m10_row[, c(3, 5, 7, 9, 11)]), na.rm = TRUE)  # spg3,5,7,9,11

# 5) Forudsig sandsynlighed for "op" i julehandlen 2025 (K4)
p_K4_2025 <- predict(mod_TOP5,
                     newdata = data.frame(sam_TOP5_spg = m10_top5),
                     type = "response")
retning_K4_2025 <- ifelse(p_K4_2025 >= 0.5, "op", "ned")

# 6) Resultat
round(p_K4_2025, 3)
retning_K4_2025

#####Grafisk###########
###### Kolonnediagram: antal "op" vs "ned" i historikken ######

# Saml historiske klasser (0/1 -> "ned"/"op")
df_hist <- data.frame(
  veakst = factor(ifelse(y == 1, "op", "ned"), levels = c("ned","op"))
)

# Lav en tælling pr. klasse til visning på søjlerne
ggplot(df_hist, aes(x = veakst, fill = veakst)) +
  geom_bar(width = 0.7) +
  geom_text(stat = "count", aes(label = ..count..), vjust = -0.2, size = 4) +
  scale_fill_manual(values = c("ned" = "Blue", "op" = "Red")) +
  labs(
    x = NULL, y = "Antal kvartaler",
    title = "Klassedeling: op vs. ned (2000K1–2025K2)",
    subtitle = paste0(
      ""
    ),
    caption = "Kilde: Danmarks Statistik og egne beregninger"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

#################################################
###############################################################
### Sammenlign: hvor mange "op" og "ned" for DST og vores indikator ###
###############################################################

# Dummy for årlig vækst (1 = op, 0 = ned)
y <- as.integer(pfveakst > 0)
n <- length(y)

### DST’s indikator ###
sam_DST_spg <- (spg1[1:n] + spg2[1:n] + spg3[1:n] + spg4[1:n] + spg5[1:n]) / 5
mod_DST <- glm(y ~ sam_DST_spg, family = binomial())
pred_DST <- ifelse(predict(mod_DST, type = "response") >= 0.5, 1, 0)

### Vores indikator (Top-5) ###
sam_TOP5_spg <- (spg3[1:n] + spg5[1:n] + spg7[1:n] + spg9[1:n] + spg11[1:n]) / 5
mod_TOP5 <- glm(y ~ sam_TOP5_spg, family = binomial())
pred_TOP5 <- ifelse(predict(mod_TOP5, type = "response") >= 0.5, 1, 0)

### Lav samlet dataframe ###
df_plot <- data.frame(
  Model = rep(c("DST's indikator", "Vores indikator"), each = n),
  Forudsigelse = factor(c(pred_DST, pred_TOP5), levels = c(0,1), labels = c("ned","op"))
)

### Tæl hvor mange "op"/"ned" for hver model ###
df_tal <- df_plot %>%
  group_by(Model, Forudsigelse) %>%
  summarise(Antal = n(), .groups = "drop")

### Plot søjler ###
ggplot(df_tal, aes(x = Model, y = Antal, fill = Forudsigelse)) +
  geom_col(position = "dodge", width = 0.7) +
  geom_text(aes(label = Antal), position = position_dodge(width = 0.7), vjust = -0.3, size = 4) +
  scale_fill_manual(values = c("ned" = "Blue", "op" = "Red")) +
  labs(
    title = "Antal forudsigelser af 'op' og 'ned' – DST vs. vores indikator",
    x = NULL, y = "Antal kvartaler",
    fill = "Retning",
    caption = "Kilde: Danmarks Statistik og egne beregninger"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )
####################################################
############################################################
### OPGAVE 3.1 – Endelig forudsigelse: K4 2025 > K4 2024? ###
############################################################

## ---- DST (afgørende svar) ----
# (forudsætter at 'mod_DST' allerede er estimeret på 2000K1–2025K2)
# Brug M10 fra Uge44 som input til K4-2025
DI_dst  <- Uge44
DI1_dst <- DI_dst[, -1, drop = FALSE]
DI1_dst[] <- lapply(DI1_dst, function(x) as.numeric(gsub(",", ".", x)))

# Antag: sidste række i Uge44 = M10
m10_row_dst <- tail(DI1_dst, 1)
m10_dst_val <- mean(as.numeric(m10_row_dst[, 1:5]), na.rm = TRUE)  # spm 1–5 for DST

# Forudsig sandsynlighed for "op" i julehandlen 2025 (K4)
p_DST_K4_2025 <- predict(mod_DST,
                         newdata = data.frame(sam_DST_spg = m10_dst_val),
                         type = "response")
retning_DST_K4_2025 <- ifelse(p_DST_K4_2025 >= 0.5, "op", "ned")


## ---- Kombi5 (vores indikator som reference) ----
# (forudsætter at 'mod_TOP5' er estimeret på 2000K1–2025K2)
# Brug M10 fra Uge44 til vores kombi5-model
kombi5 <- Uge44
kombi5_1 <- kombi5[, -1, drop = FALSE]
kombi5_1[] <- lapply(kombi5_1, function(x) as.numeric(gsub(",", ".", x)))

# Antag: sidste række i Uge44 = M10
m10_row_kombi5 <- tail(kombi5_1, 1)
m10_kombi5_val <- mean(as.numeric(m10_row_kombi5[, c(3, 5, 7, 9, 11)]), na.rm = TRUE)  # spg3,5,7,9,11

# Forudsig sandsynlighed for "op" i julehandlen 2025 (K4)
p_K4_2025_kombi5 <- predict(mod_TOP5,
                            newdata = data.frame(sam_TOP5_spg = m10_kombi5_val),
                            type = "response")
retning_K4_2025_kombi5 <- ifelse(p_K4_2025_kombi5 >= 0.5, "op", "ned")


## ---- Saml og vis resultat ----
resultat_Julehandel <- data.frame(
  Model      = c("DST (afgørende)", "Kombi5 (reference)"),
  Input_M10  = c(round(m10_dst_val, 2), round(m10_kombi5_val, 2)),
  Sandsynlighed_for_op = round(c(p_DST_K4_2025, p_K4_2025_kombi5), 3),
  Retning    = c(retning_DST_K4_2025, retning_K4_2025_kombi5),
  row.names  = NULL
)
print(resultat_Julehandel)


####Validering 3.2#####
######Ændre i vores tærskel i DI Forbrugertillid så rammer alle op
#Er der vækst ned eller op

PF2 <- PF[-(1:4), ]
PF2$pfveakst <- diff(log(PF$`P.31 Privatforbrug`), lag = 4) * 100
PF2$veakst <- as.integer(PF2$pfveakst>0)
PF2$veakst <- factor(PF2$veakst, levels = c(0,1), labels = c("ned","op"))
summary(PF2$veakst)

sam_DST_spg <- c(spg1+spg2+spg3+spg4+spg5)/5
sam_log_DST <- glm(y ~ sam_DST_spg, data = dat, family = binomial())
PF2$pred_DST <- predict(sam_log_DST, type = "response")
pred_DST <- ifelse(PF2$pred_DST >= 0.5, 1, 0)

table_DST <- table(faktisk = dat$y, forudsigelse = pred_DST)
acc_DST <- mean(pred_DST == dat$y)

table_DST
acc_DST
################################

sam_komb5_spg <- c(spg3+spg5+spg7+spg9+spg11)/5
sam_log_komb5 <- glm(y ~ sam_komb5_spg, data = dat, family = binomial())
PF2$pred_komb5 <- predict(sam_log_komb5, type = "response")
pred_komb5 <- ifelse(PF2$pred_komb5 >= 0.5, 1, 0)

table_komb5 <- table(faktisk = dat$y, forudsigelse = pred_komb5)
acc_komb5 <- mean(pred_komb5 == dat$y)

table_komb5
acc_komb5

#############################
# 1) Skaler PF (pct.) over på nettotal-skalaen (så søjler kan sammenlignes)
a <- sd(c(sam_DST_spg, komb5_spg), na.rm = TRUE) / sd(pfveakst, na.rm = TRUE)
PF_on_NT <- a * pfveakst

# 2) Lav et samlet dataframe
df <- data.frame(
  kvartal   = 1:length(pfveakst),
  PF_on_NT  = PF_on_NT,
  DST       = sam_DST_spg[1:length(pfveakst)],
  Kombi5    = komb5_spg[1:length(pfveakst)]
)

# 3) Plot: venstre akse = nettotal (linjer), højre akse = pct. (søjler)
ggplot(df, aes(x = kvartal)) +
  geom_col(aes(y = PF_on_NT), fill = "blue", width = 0.8) +  # PF som søjler
  geom_line(aes(y = DST, colour = "DST's indikator"), size = 1.1) +
  geom_line(aes(y = Kombi5, colour = "Kombi5 (vores) indikator"), size = 1.1) +
  scale_colour_manual(values = c("DST's indikator" = "darkgray", 
                                 "Kombi5 (vores) indikator" = "black")) +
  scale_y_continuous(
    name = "Nettotal (indikatorer)",
    sec.axis = sec_axis(~ . / a, name = "Pct. (realvækst)")  # højre akse tilbage til pct.
  ) +
  labs(
    x = NULL,
    title = "Kombi5-indikator sammenlignet med DST’s indikator i forhold til privatforbrug",
    subtitle = "Kombi5 er generelt meget mere positiv",
    caption = "Kilde: Danmarks Statistik og egne beregninger"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    axis.title.y.left  = element_text(margin = margin(r = 8)),
    axis.title.y.right = element_text(margin = margin(l = 8))
  )

