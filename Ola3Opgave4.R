#########################################
### Opgave 4.1 – Test af stabilitet ###
#########################################

# 1) Afgræns tidsperioden: 2003K1 til 2019K4
# Vi har i alt 102 kvartaler fra 2000K1 til 2025K2
# Vi skal bruge observationerne fra 2003K1 (kvartal nr. 13) til 2019K4 (kvartal nr. 80)

start_index <- 13   # 2003K1
slut_index  <- 80   # 2019K4

# 2) Skær alle relevante serier til denne periode
pfveakst_sub   <- pfveakst[start_index:slut_index]
spg1_sub  <- spg1[start_index:slut_index]
spg2_sub  <- spg2[start_index:slut_index]
spg3_sub  <- spg3[start_index:slut_index]
spg4_sub  <- spg4[start_index:slut_index]
spg5_sub  <- spg5[start_index:slut_index]
spg6_sub  <- spg6[start_index:slut_index]
spg7_sub  <- spg7[start_index:slut_index]
spg8_sub  <- spg8[start_index:slut_index]
spg9_sub  <- spg9[start_index:slut_index]
spg10_sub <- spg10[start_index:slut_index]
spg11_sub <- spg11[start_index:slut_index]
spg12_sub <- spg12[start_index:slut_index]

# 3) Gentag korrelation for den nye periode
kor_table <- data.frame(
  Spørgsmål = paste0("spg", 1:12),
  Korrelation = c(
    cor(pfveakst_sub, spg1_sub),
    cor(pfveakst_sub, spg2_sub),
    cor(pfveakst_sub, spg3_sub),
    cor(pfveakst_sub, spg4_sub),
    cor(pfveakst_sub, spg5_sub),
    cor(pfveakst_sub, spg6_sub),
    cor(pfveakst_sub, spg7_sub),
    cor(pfveakst_sub, spg8_sub),
    cor(pfveakst_sub, spg9_sub),
    cor(pfveakst_sub, spg10_sub),
    cor(pfveakst_sub, spg11_sub),
    cor(pfveakst_sub, spg12_sub)
  )
)
kor_table

# 4) Genskab "bedste" kombinationer fra opgave 1, men kun på delperioden

# Kombi 6 (spg1+spg3+spg5+spg7+spg9+spg11)
bedst_spg_sub <- (spg1_sub + spg3_sub + spg5_sub + spg7_sub + spg9_sub + spg11_sub)/6
lm_bedst_sub <- lm(pfveakst_sub ~ bedst_spg_sub)
summary(lm_bedst_sub)
cor(pfveakst_sub, bedst_spg_sub)

# Kombi 5 (spg3+spg5+spg7+spg9+spg11)
komb5_spg_sub <- (spg3_sub + spg5_sub + spg7_sub + spg9_sub + spg11_sub)/5
lm_komb5_sub <- lm(pfveakst_sub ~ komb5_spg_sub)
summary(lm_komb5_sub)
cor(pfveakst_sub, komb5_spg_sub)

# Kombi 4 (spg3+spg5+spg7+spg11)
komb4_spg_sub <- (spg3_sub + spg5_sub + spg7_sub + spg11_sub)/4
lm_komb4_sub <- lm(pfveakst_sub ~ komb4_spg_sub)
summary(lm_komb4_sub)
cor(pfveakst_sub, komb4_spg_sub)

# 5) Sammenlign R² og korrelation med den oprindelige periode
kombisub_result <- data.frame(
  Kombination = c("Kombi 6", "Kombi 5", "Kombi 4"),
  R2_oprindelig = c(
    summary(bedst_sam)$r.squared,
    summary(komb5_sam)$r.squared,
    summary(komb4_sam)$r.squared
  ),
  R2_nyperiode = c(
    summary(lm_bedst_sub)$r.squared,
    summary(lm_komb5_sub)$r.squared,
    summary(lm_komb4_sub)$r.squared
  ),
  Kor_oprindelig = c(
    cor(pfveakst, dfbedst_spg$bedst_spg),
    cor(pfveakst, dfkomb5_spg$komb5_spg),
    cor(pfveakst, dfkomb4_spg$komb4_spg)
  ),
  Kor_nyperiode = c(
    cor(pfveakst_sub, bedst_spg_sub),
    cor(pfveakst_sub, komb5_spg_sub),
    cor(pfveakst_sub, komb4_spg_sub)
  )
)
kombisub_result
#########################
###############################################
# Rangliste for NY periode: 2003K1–2019K4
###############################################

# 1) Afgræns data til perioden
pfveakst_sub <- pfveakst[start_index:slut_index]
mat_sub      <- mat[start_index:slut_index, , drop = FALSE]

# 2) Beregn r2/adj_r2/kor for ALLE kombinationer som i opgave 1
res_sub <- do.call(rbind, lapply(kombi_spx, function(spx){
  rm  <- rowMeans(mat_sub[, spx, drop = FALSE])
  fit <- lm(pfveakst_sub ~ rm)
  s   <- summary(fit)
  r2  <- s$r.squared
  r2a <- s$adj.r.squared
  kor <- cor(pfveakst_sub, rm, use = "complete.obs")
  data.frame(
    k       = length(spx),
    set     = paste0("spg", spx, collapse = "+"),
    r2      = r2,
    adj_r2  = r2a,
    kor     = kor,
    abs_kor = abs(kor),
    stringsAsFactors = FALSE
  )
}))

# 3) Sortér (samme logik som før)
resultat_r2_sub <- res_sub[order(-res_sub$r2, -res_sub$abs_kor, res_sub$k), ]

resultat_r2_sub

###Kigger på validilitenen over 5 års tidsperiode ########
###############################################
### Rolling regression – stabilitetstest ###
###############################################
### Rolling regression – Kombi 4/5/6 + DI   ###
###############################################

# Hjælpefunktion for rolling R²
roll_r2 <- function(y, x, win){
  n <- length(y)
  out <- rep(NA_real_, n - win)
  for(i in 1:(n - win)){
    yi <- y[i:(i + win - 1)]
    xi <- x[i:(i + win - 1)]
    out[i] <- summary(lm(yi ~ xi))$r.squared
  }
  out
}

# Vinduestørrelse (fx 28 kvartaler = 6 år)
window_size <- 28

# Serier (antager de er defineret i din kode allerede)
y_pf   <- pfveakst
x_k6   <- dfbedst_spg$bedst_spg      # Kombi 6
x_DI   <- DI_spg                     # DI's 4-spørgs-indikator

# Rolling R² for alle fire
r2_k6 <- roll_r2(y_pf, x_k6, window_size)
r2_DI <- roll_r2(y_pf, x_DI, window_size)

# Saml i ét dataframe
rolling_df <- data.frame(
  Kvartal    = kvartaler[1:(length(y_pf) - window_size)],
  `Kombi 6`  = r2_k6,
  `DI (4-spg)` = r2_DI
)

# Langt format til ggplot
rolling_long <- pivot_longer(
  rolling_df,
  cols = -Kvartal,
  names_to = "Indikator",
  values_to = "R2"
)


ggplot(rolling_long, aes(x = Kvartal, y = R2)) +
  geom_line(linewidth = 1) +
  facet_wrap(~ Indikator, ncol = 1, scales = "free_y") +
  labs(title = "DI’s indikator og Kombi 6 viser ens styrke i konjunkturperioder",
       x = NULL, y = "R²",
       caption = "Danmarks statistik") +
  theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank())
#
