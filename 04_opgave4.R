# OLA 3 – Opgave 4: Stabilitet
#
# Kør først: 02_opgave2.R (scriptet henter den selv nedenfor).
# Trin 26–31 og 38–40, figur 15–18.
# NB: trin 27 kører 165.807 regressioner og tager et par minutter.
# Trin 39 og 40 hører til opgave 1.2 og 1.5, men bruger resultater herfra.
#
# Kilde: Danmarks Statistik (FORV1, NKN1 og DETA212) og egne beregninger.

source("02_opgave2.R")   # henter data og resultater fra de tidligere opgaver


# OPGAVE 4 – STABILITET I JERES FORBRUGERTILLIDSINDIKATOR ================


# 4.1 TEST AF MODEL FRA OPGAVE 1 ------------------------------------------
# Idé: fjern kvartaler og kør alle 2.047 regressioner igen.
# En god indikator ligger højt i ALLE perioder, ikke kun én gang.

# TRIN 26: Lav perioderne (3 metoder)
# Hvor mange kvartaler fjerner vi? Det bestemmer data:
# fra 2020K1 til sidste kvartal = corona og inflation.

n_y <- length(y)
k_fjern <- n_y - which(faelles == "2020K1") + 1
k_fjern   # 26 kvartaler = 2020K1 til 2026K2

# Vi fjerner ét kvartal ad gangen (0, 1, 2, ..., 26):
#   fra slut:    de nyeste kvartaler
#   fra start:   de ældste kvartaler
#   begge ender: lige mange i begge ender
perioder <- rbind(
  data.frame(metode = "fra slut",    start = 1,             slut = n_y - 0:k_fjern),
  data.frame(metode = "fra start",   start = 1 + 0:k_fjern, slut = n_y),
  data.frame(metode = "begge ender", start = 1 + 0:k_fjern, slut = n_y - 0:k_fjern)
)
nrow(perioder)   # 81 = 3 metoder x 27 perioder

# Krydstjek: den korteste periode i hver metode
p_sidst <- c(27, 54, 81)
data.frame(perioder[p_sidst, ],
           fra = faelles[perioder$start[p_sidst]],
           til = faelles[perioder$slut[p_sidst]])
# fra slut:    2000K1–2019K4 (corona og inflation fjernet)
# fra start:   2006K3–2026K2
# begge ender: 2006K3–2019K4 (54 kvartaler)


# TRIN 27: Loop – alle 2.047 regressioner i alle 81 perioder (tager et par minutter)

r2_matrix <- matrix(NA, nrow = ncol(X), ncol = nrow(perioder))
rownames(r2_matrix) <- colnames(X)

for (p in 1:nrow(perioder)) {
  raekker <- perioder$start[p]:perioder$slut[p]
  for (j in 1:ncol(X)) {
    r2_matrix[j, p] <- summary(lm(y[raekker] ~ X[raekker, j]))$r.squared
  }
}

# Krydstjek: periode 1 (intet fjernet) = R² fra trin 11
all.equal(as.numeric(r2_matrix[, 1]), r2)


# TRIN 28: Opsummér hver indikator over de 81 perioder

stabil <- data.frame(
  kombination = rownames(r2_matrix),
  fra_slut    = rowMeans(r2_matrix[, perioder$metode == "fra slut"]),
  fra_start   = rowMeans(r2_matrix[, perioder$metode == "fra start"]),
  begge_ender = rowMeans(r2_matrix[, perioder$metode == "begge ender"]),
  gns_r2      = rowMeans(r2_matrix),           # høj = god i gennemsnit
  sd_r2       = apply(r2_matrix, 1, sd),       # lav = små udsving
  laveste_r2  = apply(r2_matrix, 1, min)       # den værste periode
)
stabil <- stabil[order(stabil$gns_r2, decreasing = TRUE), ]   # sorteret efter gennemsnit
rownames(stabil) <- NULL

head(stabil, 10)

# Hvor ligger den bedste fra trin 11, vores valgte, DI og DST?
match(c(resultat$kombination[1], valgt, di, dst), stabil$kombination)


# TRIN 29: Hvor tit går hvert spørgsmål igen i top 20 i hver periode?

taelling20 <- rep(0, antal_spg)
names(taelling20) <- kort_navne

for (p in 1:ncol(r2_matrix)) {
  top <- rownames(r2_matrix)[rank(-r2_matrix[, p]) <= 20]
  taelling20 <- taelling20 + tabulate(as.numeric(unlist(strsplit(top, "-"))),
                                      nbins = antal_spg)
}

# FIGUR 18 (rapport): antal gange i top 20 (maks. 81 x 20 = 1.620)
sort(taelling20, decreasing = TRUE)

# FIGUR 17 (rapport): de ti indikatorer med højest gennemsnit
top10 <- head(stabil, 10)
cbind(spoergsmaal = sapply(top10$kombination, navn_paa), round(top10[, 2:7], 3))


# TRIN 30: Andre mål for stabilitet end gennemsnittet
# FIGUR 15 (rapport): tabel med vores indikator, DI og DST

stabil$plac_min <- rank(-stabil$laveste_r2)   # placering efter den værste periode
stabil$plac_sd  <- rank(stabil$sd_r2)         # placering efter mindst spredning
stabil[stabil$kombination %in% c(valgt, di, dst),
       c("kombination", "gns_r2", "sd_r2", "laveste_r2", "plac_min", "plac_sd")]
# NB: lav spredning er ikke altid godt. En indikator, der er dårlig
# i alle perioder, har også lav spredning.

# I hvor mange af de 81 perioder slår vores indikator DI?
sum(r2_matrix[valgt, ] > r2_matrix[di, ])


# TRIN 31: Tidsbaseret test (expanding window)
# Modellen laves kun på de tidligere kvartaler og forudsiger det næste.
# Derefter tilføjes ét kvartal, og det gentages. Lavere RMSE = bedre.

foerste_test <- max(40, floor(n_y * 0.6)) + 1
test_kvt     <- foerste_test:n_y
faelles[foerste_test]   # første kvartal, der testes (2015K4)
length(test_kvt)        # antal testede kvartaler (43)

rmse <- function(fejl) sqrt(mean(fejl^2))

fejl <- sapply(c(valgt, di, dst), function(k) {
  pred <- sapply(test_kvt, function(t) {
    traen <- data.frame(y = y[1:(t - 1)], ind = X[1:(t - 1), k])
    m <- lm(y ~ ind, data = traen)
    predict(m, newdata = data.frame(ind = X[t, k]))
  })
  rmse(y[test_kvt] - pred)
})

# Baseline: forudsig bare med gennemsnittet af de tidligere kvartaler
pred0 <- sapply(test_kvt, function(t) mean(y[1:(t - 1)]))

rmse_tabel <- c(vores = fejl[[1]], DI = fejl[[2]], DST = fejl[[3]],
                baseline = rmse(y[test_kvt] - pred0))
round(rmse_tabel, 3)

# Hvor mange % mindre fejl end baseline?
round(100 * (1 - rmse_tabel[1:3] / rmse_tabel["baseline"]), 1)

# FIGUR 16 (rapport): forudsigelsesfejl i den tidsbaserede test
par(oma = c(1.5, 0, 0, 0), mar = c(5, 9, 4, 2))   # plads til navne og kilde
barplot(rev(rmse_tabel), horiz = TRUE, las = 1, xlim = c(0, 3.8),
        names.arg = rev(c("Vores indikator", "DI", "DST", "Baseline")),
        xlab = "RMSE (procentpoint) – lavere er bedre",
        main = "Tidsbaseret validering: 2015K4–2026K2 (43 kvartaler)")
kilde_på_graf()
par(mar = c(5, 4, 4, 2))                          # tilbage til normal
# NB: vores indikator er valgt på hele perioden, så testen er ikke helt uafhængig.


# EKSTRA: Stabilitet for den multiple regression (justeret R²)

r2_multi <- numeric(nrow(perioder))
for (p in 1:nrow(perioder)) {
  raekker <- perioder$start[p]:perioder$slut[p]
  r2_multi[p] <- summary(lm(y ~ ., data = data_multi[raekker, ]))$adj.r.squared
}
c(gns = mean(r2_multi), sd = sd(r2_multi), laveste = min(r2_multi))


# EKSTRA TEST – vi GØR det i stedet for at skrive "man kunne også" ---------
# (Baum: "Gør tingene, snak ikke bare om dem.")

# TRIN 38 (til 4.1): Streng tidsbaseret test
# I trin 31 er vores indikator valgt på HELE perioden. Her vælger vi
# indikatoren på ny i hvert trin – KUN ud fra kvartalerne før.
# I simpel regression er R² = korrelationen i anden, så vi bruger cor() (hurtigt).

valgt_i_trin <- character(length(test_kvt))
pred_streng  <- numeric(length(test_kvt))

for (i in seq_along(test_kvt)) {
  t <- test_kvt[i]
  traen <- 1:(t - 1)
  r2_traen <- as.numeric(cor(X[traen, ], y[traen]))^2   # R² for alle 2.047
  bedste <- colnames(X)[which.max(r2_traen)]            # bedste KUN på fortiden
  valgt_i_trin[i] <- bedste
  m <- lm(y ~ ind, data = data.frame(y = y[traen], ind = X[traen, bedste]))
  pred_streng[i] <- predict(m, newdata = data.frame(ind = X[t, bedste]))
}

# Krydstjek: cor()^2 giver samme R² som lm() (første kombination, alle data)
all.equal(cor(X[, 1], y)^2, r2[1])

# RMSE: streng test sammenlignet med trin 31
round(c(streng = rmse(y[test_kvt] - pred_streng), rmse_tabel), 3)

# Hvilke indikatorer blev valgt undervejs? (oversat til spørgsmål)
sort(table(sapply(valgt_i_trin, navn_paa)), decreasing = TRUE)


# TRIN 39 (til 1.2): Betyder F7 (priser om et år) mere efter 2016?
# Vi sammenligner vores indikator med og uden F7 før og efter 2016K2.

uden_f7 <- "3-5-9-10"          # F4, F9, F10, F12
navn_paa(uden_f7)              # tjek

foer  <- which(faelles <= "2016K2")
efter <- which(faelles >  "2016K2")
r2_periode <- function(k, rk) summary(lm(y[rk] ~ X[rk, k]))$r.squared

f7_tabel <- data.frame(
  periode   = c("2000K1–2016K2", "2016K3–2026K2", "Hele perioden"),
  med_F7    = c(r2_periode(valgt, foer), r2_periode(valgt, efter), r2_periode(valgt, 1:n_y)),
  uden_F7   = c(r2_periode(uden_f7, foer), r2_periode(uden_f7, efter), r2_periode(uden_f7, 1:n_y)),
  kor_F7_y  = c(cor(spg_alle$F7[foer], y[foer]), cor(spg_alle$F7[efter], y[efter]), cor(spg_alle$F7, y))
)
f7_tabel$gevinst_F7 <- f7_tabel$med_F7 - f7_tabel$uden_F7
f7_tabel[, -1] <- round(f7_tabel[, -1], 3)
f7_tabel


# TRIN 40 (til 1.5): Er den bedste mikroindikator (F10) stabil?
# Vi bruger de samme 81 perioder (trin 28) og samme tidsbaserede test (trin 31).

mikro_bedst <- mikro_res$kombination[1]
navn_paa(mikro_bedst)          # tjek: F10

stabil[stabil$kombination %in% c(valgt, mikro_bedst, di, dst),
       c("kombination", "gns_r2", "sd_r2", "laveste_r2", "plac_min")]
match(mikro_bedst, stabil$kombination)   # placering efter gennemsnit (ud af 2.047)

pred_mikro <- sapply(test_kvt, function(t) {
  m <- lm(y ~ ind, data = data.frame(y = y[1:(t - 1)], ind = X[1:(t - 1), mikro_bedst]))
  predict(m, newdata = data.frame(ind = X[t, mikro_bedst]))
})
round(c(mikro_F10 = rmse(y[test_kvt] - pred_mikro), rmse_tabel), 3)



