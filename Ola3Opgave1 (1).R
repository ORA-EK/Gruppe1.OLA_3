#####################Før opgave start###############################
library("ggplot2")
library("tidyverse")
PF <- PF2025
DI <- uge41
#Vektor 1: realvækst, for privatforbrug 

pfveakst <- c(diff(log(PF$`P.31 Privatforbrug`),lag=4)*100)

#Data.frame af realvækst
pfdf <- as.data.frame(pfveakst)

#Nu skal vi have indelt vores datasæt fra måneder til kvartalrt- vi bruger OLA1, opg 5.2:

# Gør alle datakolonner
DI1 <- DI[ , -1, drop = FALSE]
DI1[] <- lapply(DI1, function(x) as.numeric(gsub(",", ".", x)))

#lav dataen kvatalvis
fend <- data.frame(matrix(nrow = 0, ncol = ncol(DI1)))
names(fend) <- names(DI1)

for(i in seq(3, nrow(DI1), by = 3)){
  rows  <- (i-2):i
  means <- colMeans(DI1[rows, , drop = FALSE], na.rm = TRUE)
  fend  <- rbind(fend, as.data.frame.list(means))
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

#Tag gennemsnittet af DI spg
DI_spg <- c(spg1+spg3+spg5+spg9)/4
NDI_spg <- as.data.frame(DI_spg)
#Gennemsnittet af DST spg
FTI_spg <- c((spg1+spg2+spg3+spg4+spg5)/5)
NTI_spg <- as.data.frame(FTI_spg)            
#Gennemsnit af Mikro
mikro_spg <- c(spg1+spg2+spg5+spg9+spg11+spg12)/6
dfmikro_spg <- as.data.frame(mikro_spg)

#Gennemsnit af CCI
CCI_spg <- c(spg1+spg2+spg5+spg11)/4
dfCCI_spg <- as.data.frame(CCI_spg)

# Laver kvartaler om til dato med start 2000
kvartaler <- seq.Date(as.Date("2000-01-01"), by = "quarter", length.out = length(DI_spg))

#Kigger på DI spg
DI_sam <- lm(pfveakst~NDI_spg$DI_spg)
summary(DI_sam)
fit_DI <- fitted(DI_sam)  
cor(pfveakst,fit_DI)

#Kigger på FTI spg
FTI_sam <- lm(pfveakst~NTI_spg$FTI_spg)
summary(FTI_sam)
fit_FTI <- fitted(FTI_sam) 
cor(pfveakst,fit_FTI)

#Kigger på mikro
mikro_sam <- lm(pfveakst~dfmikro_spg$mikro_spg)
summary(mikro_sam)
fit_mikro <- fitted(mikro_sam) 
cor(pfveakst,fit_mikro)
#Kigger på CCI
CCI_sam <- lm(pfveakst~dfCCI_spg$CCI_spg)
summary(CCI_sam)
fit_CCI <- fitted(CCI_sam) 
cor(pfveakst,fit_CCI)

#################################################################################
#################Her starter OLA3 Opgave 1.1 #################

# Antal spørgsmål
antal_spg <- 12

# Sættes ind i matrix (bruger vendte serier)
mat <- cbind(spg1, spg2, spg3, spg4, spg5, spg6, spg7, spg8, spg9, spg10, spg11, spg12)
colnames(mat) <- paste0("spg", 1:12)


# Alle kombinationer 
kombi_spx <- unlist(
  lapply(1:antal_spg, function(k) combn(antal_spg, k, simplify = FALSE)),
  recursive = FALSE
)

length(kombi_spx)

res <- do.call(rbind, lapply(kombi_spx, function(spx){
  rm <- rowMeans(mat[, spx, drop = FALSE])
  fit <- lm(pfveakst ~ rm)
  r2  <- summary(fit)$r.squared
  r2a <- summary(fit)$adj.r.squared
  kor <- cor(pfveakst, rm, use = "complete.obs")
  data.frame(
    k        = length(spx),
    set      = paste0("spg", spx, collapse = "+"),
    r2       = r2,
    adj_r2   = r2a,
    kor      = kor,
    abs_kor  = abs(kor),
    stringsAsFactors = FALSE
  )
}))


# Sorter efter bedste r2
resultat_r2 <- res[order(-res$r2), ]
head(resultat_r2, 5)

# Laver datafram med bedste til værst
df_rank <- res[order(-res$r2, -res$abs_kor, res$k), ]
df_rank
df_rank$rank_r2  <- seq_len(nrow(df_rank))

#Gennemsnit af kombi 6
bedst_spg <- (spg1+spg3+spg5+spg7+spg9+spg11)/6
dfbedst_spg <- as.data.frame(bedst_spg)
bedst_sam <- lm(pfveakst~dfbedst_spg$bedst_spg)
summary(bedst_sam)
fit_bedst <- fitted(bedst_sam) 
cor(pfveakst,fit_bedst)

#Gennemsnit af kombi 5
komb5_spg <- (spg3+spg5+spg7+spg9+spg11)/5
dfkomb5_spg <- as.data.frame(komb5_spg)
komb5_sam <- lm(pfveakst~dfkomb5_spg$komb5_spg)
summary(komb5_sam)
fit_komb5 <- fitted(komb5_sam) 
cor(pfveakst,fit_komb5)

#Gennemsnit af kombi 4
komb4_spg <- (spg3+spg5+spg7+spg11)/4
dfkomb4_spg <- as.data.frame(komb4_spg)
komb4_sam <- lm(pfveakst~dfkomb4_spg$komb4_spg)
summary(komb4_sam)
fit_komb4 <- fitted(komb4_sam) 
cor(pfveakst,fit_komb4)

#####Kigger på det grafisk############
#####Kigger på vores bedste inditikator########

# Vores bedste indikator
vores_nt <- dfbedst_spg$bedst_spg

# 1) Skaler PF (pct.) over på nettotal-skalaen til venstre akse
a <- sd(c(DI_spg, vores_nt), na.rm = TRUE) / sd(pfveakst, na.rm = TRUE) 
PF_on_NT <- a * pfveakst

# 2) Dataframe
df <- data.frame(
  kvartal  = kvartaler,
  PF_on_NT = PF_on_NT,   
  DI       = DI_spg,     
  Vores    = vores_nt    
)

# 3) Plot: venstre akse = nettotal (linjer), højre akse = pct. (søjler)
ggplot(df, aes(x = kvartal)) +
  geom_col(aes(y = PF_on_NT), fill = "blue", width = 80) +         # blå søjler = PF (men på nettotal-skala)
  geom_line(aes(y = DI,    colour = "DI's indikator"), size = 1.1) +  # grå linje = DI (nettotal)
  geom_line(aes(y = Vores, colour = "Vores indikator"), size = 1.1) + # sort/blå linje = vores (nettotal)
  scale_colour_manual(values = c("DI's indikator" = "darkgray", "Vores indikator" = "black")) +
  scale_y_continuous(
    name = "Nettotal (indikatorer)",                         # venstre akse
    sec.axis = sec_axis(~ . / a, name = "Pct. (realvækst)")  # højre akse: tilbage til pct.
  ) +
  labs(
    x = NULL,
    title = "Kombi 6 indikator sammenlignet med DI i forhold til privatforbrug",
    subtitle = "Vores indikator er bedre til at fange perioder med positiv vækst",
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
#####Kigger på vores anden bedste inditikator########

# Kombination af 5 
vores_nt <- dfkomb5_spg$komb5_spg

# 1) Skaler PF (pct.) over på nettotal-skalaen til venstre akse
a <- sd(c(DI_spg, vores_nt), na.rm = TRUE) / sd(pfveakst, na.rm = TRUE) 
PF_on_NT <- a * pfveakst

# 2) Dataframe
df <- data.frame(
  kvartal  = kvartaler,
  PF_on_NT = PF_on_NT,   
  DI       = DI_spg,     
  Vores    = vores_nt    
)

# 3) Plot: venstre akse = nettotal (linjer), højre akse = pct. (søjler)
ggplot(df, aes(x = kvartal)) +
  geom_col(aes(y = PF_on_NT), fill = "blue", width = 80) +         # blå søjler = PF (men på nettotal-skala)
  geom_line(aes(y = DI,    colour = "DI's indikator"), size = 1.1) +  # grå linje = DI (nettotal)
  geom_line(aes(y = Vores, colour = "Vores indikator"), size = 1.1) + # sort/blå linje = vores (nettotal)
  scale_colour_manual(values = c("DI's indikator" = "darkgray", "Vores indikator" = "black")) +
  scale_y_continuous(
    name = "Nettotal (indikatorer)",                         # venstre akse
    sec.axis = sec_axis(~ . / a, name = "Pct. (realvækst)")  # højre akse: tilbage til pct.
  ) +
  labs(
    x = NULL,
    title = "Kombination 5 indikator sammenlignet med DI i forhold til privatforbrug",
    subtitle = "Vores indikator er bedre til at fange perioder med positiv vækst",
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


#####Kigger på vores tredje bedste inditikator######

# kombination af 4 
vores_nt <- dfkomb4_spg$komb4_spg

# 1) Skaler PF (pct.) over på nettotal-skalaen til venstre akse
a <- sd(c(DI_spg, vores_nt), na.rm = TRUE) / sd(pfveakst, na.rm = TRUE) 
PF_on_NT <- a * pfveakst

# 2) Dataframe
df <- data.frame(
  kvartal  = kvartaler,
  PF_on_NT = PF_on_NT,   
  DI       = DI_spg,     
  Vores    = vores_nt    
)

# 3) Plot: venstre akse = nettotal (linjer), højre akse = pct. (søjler)
ggplot(df, aes(x = kvartal)) +
  geom_col(aes(y = PF_on_NT), fill = "blue", width = 80) +         # blå søjler = PF (men på nettotal-skala)
  geom_line(aes(y = DI,    colour = "DI's indikator"), size = 1.1) +  # grå linje = DI (nettotal)
  geom_line(aes(y = Vores, colour = "Vores indikator"), size = 1.1) + # sort/blå linje = vores (nettotal)
  scale_colour_manual(values = c("DI's indikator" = "darkgray", "Vores indikator" = "black")) +
  scale_y_continuous(
    name = "Nettotal (indikatorer)",                         # venstre akse
    sec.axis = sec_axis(~ . / a, name = "Pct. (realvækst)")  # højre akse: tilbage til pct.
  ) +
  labs(
    x = NULL,
    title = "Kombination af 4 indikator sammenlignet med DI i forhold til privatforbrug",
    subtitle = "Vores indikator er bedre til at fange perioder med positiv vækst",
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

##############################################################
############## OPGAVE 1.4 – Forudsig forbruget ###############
##############################################################

# Nyt datasæt med de nyeste observationer (uge43)
DI <- Uge43

# Gør alle kolonner numeriske
DI1 <- DI[, -1, drop = FALSE]
DI1[] <- lapply(DI1, function(x) as.numeric(gsub(",", ".", x)))

# Omdan månedstal til kvartaler (gennemsnit af hver 3. måned)
fend <- data.frame(matrix(nrow = 0, ncol = ncol(DI1)))
names(fend) <- names(DI1)

for (i in seq(3, nrow(DI1), by = 3)) {
  rows  <- (i - 2):i
  means <- colMeans(DI1[rows, , drop = FALSE], na.rm = TRUE)
  fend  <- rbind(fend, as.data.frame.list(means))
}

# Isoler spørgsmål (samme som før)
spg1  <- as.numeric(fend[, 1])
spg2  <- as.numeric(fend[, 2])
spg3  <- as.numeric(fend[, 3])
spg4  <- as.numeric(fend[, 4])
spg5  <- as.numeric(fend[, 5])
spg6  <- -as.numeric(fend[, 6])
spg7  <- as.numeric(fend[, 7])
spg8  <- -as.numeric(fend[, 8])
spg9  <- as.numeric(fend[, 9])
spg10 <- as.numeric(fend[,10])
spg11 <- as.numeric(fend[,11])
spg12 <- as.numeric(fend[,12])

##############################################################
### T5-INDIKATOR (spg3 + spg5 + spg9 + spg11) og forudsigelse ###
##############################################################

# Opretter T5-indikatoren (samme sammensætning som i opg. 1.3)
kombi5_spg <- (spg3 + spg5 + spg7 + spg9+spg11) / 5

# Saml alt i et dataframe til regression
df_T5 <- data.frame(
  pfveakst = pfveakst,      # årlig realvækst (2000K1–2025K2)
  T5 = kombi5_spg[1:102]      # indikator frem til 2025K2
)

# Estimer lineær model mellem privatforbrug og T5
mod_T5 <- lm(pfveakst ~ T5, data = df_T5)
summary(mod_T5)

##############################################################
### FORUDSIGELSE FOR 2025K3 OG 2025K4 ########################
##############################################################

# Tjek at vi har observation for K3 (og evt. K4)
ny_T5 <- kombi5_spg[103]  
##Hvormange kvataler vil i inkludere kun 4 eller måske mere
komm_T5 <- mean(tail(kombi5_spg, 4)) 

# Forudsig realvækst for 2025K3 og 2025K4
forudsig_2025K3 <- predict(mod_T5, newdata = data.frame(T5 = ny_T5))
forudsig_2025K4 <- predict(mod_T5, newdata = data.frame(T5 = komm_T5))

# Saml resultaterne pænt
forudsigelser <- data.frame(
  Kvartal = c("2025K3", "2025K4"),
  T5_værdi = c(round(ny_T5, 2), round(komm_T5, 2)),
  Forudsiget_vækst = round(c(forudsig_2025K3, forudsig_2025K4), 2)
)

print(forudsigelser)



#################################################################################
################# OLA3 Opgave 1.5 – Bedste mikro-indikator ######################
DI <- uge41
#Vektor 1: realvækst, for privatforbrug 
# Gør alle datakolonner
DI1 <- DI[ , -1, drop = FALSE]
DI1[] <- lapply(DI1, function(x) as.numeric(gsub(",", ".", x)))

#lav dataen kvatalvis
fend <- data.frame(matrix(nrow = 0, ncol = ncol(DI1)))
names(fend) <- names(DI1)

for(i in seq(3, nrow(DI1), by = 3)){
  rows  <- (i-2):i
  means <- colMeans(DI1[rows, , drop = FALSE], na.rm = TRUE)
  fend  <- rbind(fend, as.data.frame.list(means))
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

# Vælger mikro-spørgsmål (1,2,5,9,11,12)
mikro_idx  <- c(1, 2, 5, 9, 11, 12)
mat_mikro  <- cbind(spg1, spg2, spg5, spg9, spg11, spg12)
colnames(mat_mikro) <- paste0("spg", mikro_idx)

# Alle kombinationer K = 1..6
kombi_mikro <- unlist(
  lapply(1:ncol(mat_mikro), function(k) combn(ncol(mat_mikro), k, simplify = FALSE)),
  recursive = FALSE
)
length(kombi_mikro)   #63

# Finder r2, adj_r2 og kor for hver kombination
res_mikro <- do.call(rbind, lapply(kombi_mikro, function(idxs){
  rm  <- rowMeans(mat_mikro[, idxs, drop = FALSE])      
  fit <- lm(pfveakst ~ rm)
  data.frame(
    k       = length(idxs),
    set     = paste0(colnames(mat_mikro)[idxs], collapse = "+"),
    r2      = summary(fit)$r.squared,
    adj_r2  = summary(fit)$adj.r.squared,
    kor     = cor(pfveakst, rm, use = "complete.obs"),
    abs_kor = abs(cor(pfveakst, rm, use = "complete.obs")),
    stringsAsFactors = FALSE
  )
}))

# Sorter efter bedste r2 (som i opg. 1)
resultat_mikro_r2 <- res_mikro[order(-res_mikro$r2, -res_mikro$abs_kor, res_mikro$k), ]
head(resultat_mikro_r2, 10)

# Konstruerer serie for bedste mikro-kombination
best_row_mikro    <- resultat_mikro_r2[1, ]
best_names_mikro  <- unlist(strsplit(best_row_mikro$set, "\\+"))
mikro_bedst_spg   <- rowMeans(mat_mikro[, match(best_names_mikro, colnames(mat_mikro)), drop = FALSE])
dfmikro_bedst_spg <- data.frame(mikro_bedst_spg = mikro_bedst_spg)

# Model for bedste mikro-indikator
mikro_bedst_sam  <- lm(pfveakst ~ dfmikro_bedst_spg$mikro_bedst_spg)
summary(mikro_bedst_sam)
fit_mikro_bedst  <- fitted(mikro_bedst_sam)
cor(pfveakst, fit_mikro_bedst)

