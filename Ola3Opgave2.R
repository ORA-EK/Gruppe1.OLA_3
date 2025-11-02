
##########Forbredelse til opgave2#########################
#######################PCR########################
install.packages("pls")
library("pls")
library("ggplot2")
DI<- uge41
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



pcr_fit <-pcr(pfveakst~spg1+spg2+spg3+spg4+spg5,
              data=fend, scale=TRUE, validation="CV") 
summary(pcr_fit)
loadings_pcr_fit <-pcr_fit$loadings 
w_indikator_1 <- loadings_pcr_fit[1:5]^2
sum(w_indikator_1)

############START OPGAVE 2################################
pcr_fit <-pcr(pfveakst~spg1+spg2+spg3+spg4+spg5+spg6+spg7+spg8+spg9+spg10+spg11+spg12,
              data=fend, scale=TRUE, validation="CV") 
summary(pcr_fit)
loadings_pcr_fit <-pcr_fit$loadings 
w_indikator_1 <- loadings_pcr_fit[1:12]^2
sum(w_indikator_1)

##########################################################
plsr_fit <-plsr(pfveakst~spg1+spg2+spg3+spg4+spg5+spg6+spg7+spg8+spg9+spg10+spg11+spg12,
                data=fend, scale=TRUE, validation="CV") 
summary(plsr_fit)
loadings_pcr_fit <-pcr_fit$loadings 
w_indikator_4 <- loadings_pcr_fit[1:12]^2
sum(w_indikator_4)

#################
####################### Opgave 2.2 – De vigtigste indikatorer #######################

# Hent loadings fra din PCR-model
loadings_pcr_fit <- pcr_fit$loadings

# Tag de første komponenter (typisk 1 eller 2 er nok)
load1 <- as.data.frame(loadings_pcr_fit[, 1])  # første komponent
colnames(load1) <- "Vægt"

# Sorter spørgsmålene efter højeste absolutte vægt
load1$Spørgsmål <- rownames(load1)
load1$Absolut_vægt <- abs(load1$Vægt)
load1 <- load1[order(-load1$Absolut_vægt), ]

# Vis de 3 vigtigste spørgsmål
head(load1, 12)

####### OPGAVE 2.3 #################
##################### PCA-vægtet forbrugertillidsindikator #####################

# Vi henter vægtene fra PCA og navngiver dem efter spørgsmålene
vægte <- load1$Vægt
names(vægte) <- load1$Spørgsmål

# Vi samler vores observationer for de 12 spørgsmål
spg_data <- data.frame(spg1, spg2, spg3, spg4, spg5, spg6, spg7, spg8, spg9, spg10, spg11, spg12)

# Vi skalerer spørgsmålene, så de får samme betydning som i PCA-analysen
# (det gør, at hvert spørgsmål bidrager ligeligt uanset måleenhed)
spg_data_scale <- scale(spg_data, center = TRUE, scale = TRUE)

# Vi beregner den samlede vægtede indikator baseret på PCA-vægtene
pca_indikator <- as.numeric(as.matrix(spg_data_scale) %*% vægte)

# Vi samler alt i et data.frame til regressionen
df_pca <- data.frame(pfveakst = pfveakst, pca_indikator = pca_indikator)

# Vi estimerer en lineær regression mellem forbruget og vores PCA-vægtede indikator
pca_model <- lm(pfveakst ~ pca_indikator, data = df_pca)
summary(pca_model)

# Vi gemmer de forudsagte værdier og beregner korrelationen
fit_pca <- fitted(pca_model)
cor(df_pca$pfveakst, df_pca$pca_indikator)

#######################
###############################
####### OPGAVE 2.3 – Forudsig forbruget med PCA #######
###############################

# Nyt datasæt for forbrugertillid (uge43)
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

# Isoler de enkelte spørgsmål
spg1  <- as.numeric(fend[, 1])
spg2  <- as.numeric(fend[, 2])
spg3  <- as.numeric(fend[, 3])
spg4  <- as.numeric(fend[, 4])
spg5  <- as.numeric(fend[, 5])
spg6  <- -as.numeric(fend[, 6])   
spg7  <-  as.numeric(fend[, 7])
spg8  <- -as.numeric(fend[, 8])
spg9  <-  as.numeric(fend[, 9])
spg10 <-  as.numeric(fend[,10])
spg11 <-  as.numeric(fend[,11])
spg12 <-  as.numeric(fend[,12])

# Saml alle 12 spørgsmål i et datasæt
spg_data <- data.frame(
  spg1, spg2, spg3, spg4, spg5, spg6,
  spg7, spg8, spg9, spg10, spg11, spg12
)

###############################################
### PCA-vægtet indikator og forudsigelse 2025K3 ###
###############################################

# Vi bruger de PCA-vægte, som blev fundet i opgave 2.1
# (de skal allerede ligge i objektet 'load1')
vægte <- load1$Vægt
names(vægte) <- load1$Spørgsmål

# Skil træningsdata (2000K1–2025K2) og ny observation (2025K3)
X_train <- as.matrix(spg_data[1:102, ])
X_new   <- as.matrix(spg_data[103, , drop = FALSE])

# --- Diagnose: tjek om noget mangler i 2025K3 ---
manglende_cols <- colnames(X_new)[is.na(X_new)]
if (length(manglende_cols) > 0) {
  message("Mangler i 2025K3 for: ", paste(manglende_cols, collapse = ", "))
}

# Standardiser træning med egen mean/sd (sd=1 hvis 0-variation)
mu <- colMeans(X_train, na.rm = TRUE)
sd <- apply(X_train, 2, sd, na.rm = TRUE)
sd[sd == 0 | is.na(sd)] <- 1

X_train_z <- sweep(X_train, 2, mu, FUN = "-")
X_train_z <- sweep(X_train_z, 2, sd, FUN = "/")
X_train_z[is.na(X_train_z)] <- 0   # evt. gamle NA i træning nulstilles

# Standardiser 2025K3 med samme skala
X_new_z <- sweep(X_new, 2, mu, FUN = "-")
X_new_z <- sweep(X_new_z, 2, sd, FUN = "/")
X_new_z[is.na(X_new_z)] <- 0       # NA i 2025K3 → 0-bidrag

# PCA-indikator (træning + 2025K3) med dine PCA-vægte
vægte <- load1$Vægt; names(vægte) <- load1$Spørgsmål
pca_train <- as.numeric(X_train_z %*% vægte)
pca_new   <- as.numeric(X_new_z   %*% vægte)

# Regression på træningsperioden
df_pca <- data.frame(pfveakst = pfveakst, pca_indikator = pca_train)
pca_model <- lm(pfveakst ~ pca_indikator, data = df_pca)

summary(pca_model)
# Forudsig 2025K3 (uden interval)
forudsig_2025K3 <- predict(pca_model, newdata = data.frame(pca_indikator = pca_new))

# Resultat
round(forudsig_2025K3, 2)

