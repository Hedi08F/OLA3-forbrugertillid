# OLA 3 - Opgave 4: Stabilitet
#
# Kør først: 02_opgave2.R (scriptet henter den selv nedenfor).
# Trin 26-31 og 38-40, figur 15-18.
# NB: trin 27 kører 165.807 regressioner og tager et par minutter.
# Trin 39 og 40 hører til opgave 1.2 og 1.5, men bruger resultater herfra.
#
# Kilde: Danmarks Statistik (FORV1, NKN1 og DETA212) og egne beregninger.

source("02_opgave2.R")   # henter data og resultater fra de tidligere opgaver
library(ggplot2)         # til graferne i præsentationen


# OPGAVE 4 - STABILITET I VORES FORBRUGERTILLIDSINDIKATOR


# 4.1 TEST AF MODEL FRA OPGAVE 1 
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
# NB: den fulde periode (0 fjernet) er med i alle tre metoder,
# så der er 79 forskellige perioder i de 81 beregninger.

# Krydstjek: den korteste periode i hver metode
p_sidst <- c(27, 54, 81)
data.frame(perioder[p_sidst, ],
           fra = faelles[perioder$start[p_sidst]],
           til = faelles[perioder$slut[p_sidst]])
# fra slut:    2000K1-2019K4 (corona og inflation fjernet)
# fra start:   2006K3-2026K2
# begge ender: 2006K3-2019K4 (54 kvartaler)


# TRIN 27: Loop: alle 2.047 regressioner i alle 81 perioder (tager et par minutter)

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


# Graf til slide 41: Hvor tit hvert spørgsmål er i top 20 (81 beregningsvinduer) 

# Andel af alle top 20-pladser (81 vinduer x 20 pladser = 1.620)
andel_top20 <- 100 * taelling20 / (ncol(r2_matrix) * 20)
round(sort(andel_top20, decreasing = TRUE))   # tjek: F7 92, F4 90, F12 80, F10 79, F9 69

# De fem spørgsmål i vores indikator, med kort forklaring
tekst <- c(F7  = "F7 – priser om et år",
           F4  = "F4 – Danmarks økonomi i dag",
           F12 = "F12 – kan spare op",
           F10 = "F10 – større køb næste år",
           F9  = "F9 – større køb nu")

top_data <- data.frame(
  spoergsmaal = tekst[names(tekst)],
  andel       = as.numeric(andel_top20[names(tekst)]),
  type        = ifelse(names(tekst) %in% mikro, "Mikro", "Makro")
)

# Behold rækkefølgen, så den højeste står øverst
top_data$spoergsmaal <- factor(top_data$spoergsmaal, levels = rev(top_data$spoergsmaal))
top_data$type        <- factor(top_data$type, levels = c("Makro", "Mikro"))

# Blå = makro, grå = mikro
farver <- c("Makro" = "steelblue", "Mikro" = "grey65")

graf_slide41 <- ggplot(top_data, aes(x = andel, y = spoergsmaal, fill = type)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = paste0(round(andel), " %")), hjust = -0.15, size = 4) +
  scale_fill_manual(values = farver) +
  scale_x_continuous(limits = c(0, 105), breaks = seq(0, 100, 20)) +
  labs(x = "Andel af top 20-pladserne i de 81 beregningsvinduer (%)",
       y = NULL,
       fill = NULL) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank(),
    legend.position = c(0.88, 0.15)
  )

graf_slide41
ggsave("graf_slide41.png", graf_slide41, width = 8, height = 5, dpi = 300, bg = "white")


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


# Graf til slide 40: Gennemsnitligt og laveste R² over 81 beregningsvinduer 

# Find vores indikator, DI og DST i tabellen fra trin 28
rk <- match(c(valgt, di, dst), stabil$kombination)

# Gennemsnit og laveste R² (%), hentet direkte fra beregningerne
stab_data <- data.frame(
  indikator = rep(c("Vores indikator", "DI", "DST"), each = 2),
  maal      = rep(c("Gennemsnit", "Laveste (dårligste periode)"), times = 3),
  r2        = 100 * as.vector(rbind(stabil$gns_r2[rk], stabil$laveste_r2[rk]))
)
stab_data   # tjek: 49,4/39,2; 41,5/34,1; 31,2/21,6

# Behold rækkefølgen fra tabellen
stab_data$indikator <- factor(stab_data$indikator, levels = unique(stab_data$indikator))
stab_data$maal      <- factor(stab_data$maal,
                              levels = c("Gennemsnit", "Laveste (dårligste periode)"))

# Blå = gennemsnit, grå = laveste
farver <- c("Gennemsnit" = "steelblue", "Laveste (dårligste periode)" = "grey65")

graf_slide40 <- ggplot(stab_data, aes(x = indikator, y = r2, fill = maal)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  # Tallet over hver søjle, med komma som decimaltegn
  geom_text(aes(label = paste0(trimws(format(round(r2, 1), nsmall = 1, decimal.mark = ",")), " %")),
            position = position_dodge(width = 0.8), vjust = -0.5, size = 4) +
  scale_fill_manual(values = farver) +
  scale_y_continuous(limits = c(0, 60), breaks = seq(0, 60, 10)) +
  labs(x = "Forbrugertillidsindikator",
       y = "R² over 81 beregningsvinduer (%)",
       fill = NULL) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    legend.position = c(0.8, 0.9)
  )

graf_slide40
ggsave("graf_slide40.png", graf_slide40, width = 8, height = 5, dpi = 300, bg = "white")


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
round(rmse_tabel, 3)   # baseline = 3,2549, afrundet 3,25

# Hvor mange % mindre fejl end baseline?
round(100 * (1 - rmse_tabel[1:3] / rmse_tabel["baseline"]), 1)

# FIGUR 16 (rapport): forudsigelsesfejl i den tidsbaserede test
par(oma = c(1.5, 0, 0, 0), mar = c(5, 9, 4, 2))   # plads til navne og kilde
barplot(rev(rmse_tabel), horiz = TRUE, las = 1, xlim = c(0, 3.8),
        names.arg = rev(c("Vores indikator", "DI", "DST", "Baseline")),
        xlab = "RMSE (procentpoint), lavere er bedre",
        main = "Tidsbaseret validering: 2015K4-2026K2 (43 kvartaler)")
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


# EKSTRA: STRENG TIDSBASERET TEST 

# TRIN 38 (til 4.1): Streng tidsbaseret test
# I trin 31 er vores indikator valgt på HELE perioden. Her vælger vi
# indikatoren på ny i hvert trin, KUN ud fra kvartalerne før.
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


# Graf til slide 42: Forudsigelsesfejl (RMSE) i den tidsbaserede test 

# RMSE for den strenge test (indikatoren vælges på ny hvert kvartal)
rmse_streng <- rmse(y[test_kvt] - pred_streng)

# Saml alle fem fejl i én tabel, hentet direkte fra beregningerne
rmse_data <- data.frame(
  model  = c("Vores\nindikator", "Streng test\n(valgt på ny)", "DI", "DST", "Gennemsnit\n(baseline)"),
  rmse   = c(rmse_tabel[["vores"]], rmse_streng, rmse_tabel[["DI"]],
             rmse_tabel[["DST"]], rmse_tabel[["baseline"]]),
  gruppe = c("Vores indikator", "Vores indikator",
             "Til sammenligning", "Til sammenligning", "Til sammenligning")
)
rmse_data   # tjek: 2,16; 2,38; 2,71; 2,93; 3,25

# Behold rækkefølgen fra tabellen
rmse_data$model  <- factor(rmse_data$model, levels = rmse_data$model)
rmse_data$gruppe <- factor(rmse_data$gruppe, levels = c("Vores indikator", "Til sammenligning"))

# Blå = vores, grå = sammenligning
farver <- c("Vores indikator" = "steelblue", "Til sammenligning" = "grey65")

graf_slide42 <- ggplot(rmse_data, aes(x = model, y = rmse, fill = gruppe)) +
  geom_col(width = 0.6) +
  # Tallet over hver søjle, med komma som decimaltegn
  geom_text(aes(label = trimws(format(round(rmse, 2), nsmall = 2, decimal.mark = ","))),
            vjust = -0.5, size = 4) +
  scale_fill_manual(values = farver) +
  scale_y_continuous(limits = c(0, 3.6), breaks = seq(0, 3.5, 0.5)) +
  labs(x = "Model (lavere fejl er bedre)",
       y = "Forudsigelsesfejl, RMSE (procentpoint)",
       fill = NULL) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    legend.position = c(0.2, 0.9)
  )

graf_slide42
ggsave("graf_slide42.png", graf_slide42, width = 8, height = 5, dpi = 300, bg = "white")


# TRIN 39 (til 1.2): Betyder F7 (priser om et år) mere efter 2016?
# Vi sammenligner vores indikator med og uden F7 før og efter 2016K2.

uden_f7 <- "3-5-9-10"          # F4, F9, F10, F12
navn_paa(uden_f7)              # tjek

foer  <- which(faelles <= "2016K2")
efter <- which(faelles >  "2016K2")
r2_periode <- function(k, rk) summary(lm(y[rk] ~ X[rk, k]))$r.squared

f7_tabel <- data.frame(
  periode   = c("2000K1-2016K2", "2016K3-2026K2", "Hele perioden"),
  med_F7    = c(r2_periode(valgt, foer), r2_periode(valgt, efter), r2_periode(valgt, 1:n_y)),
  uden_F7   = c(r2_periode(uden_f7, foer), r2_periode(uden_f7, efter), r2_periode(uden_f7, 1:n_y)),
  kor_F7_y  = c(cor(spg_alle$F7[foer], y[foer]), cor(spg_alle$F7[efter], y[efter]), cor(spg_alle$F7, y))
)
f7_tabel$gevinst_F7 <- f7_tabel$med_F7 - f7_tabel$uden_F7
f7_tabel[, -1] <- round(f7_tabel[, -1], 3)
f7_tabel


# Graf til slide 9: R² med og uden F7 før og efter 2016 

# R² i procent for de to perioder, hentet fra f7_tabel ovenfor
f7_data <- data.frame(
  periode = rep(c("Før 2016\n(2000K1–2016K2)", "Efter 2016\n(2016K3–2026K2)"), each = 2),
  model   = rep(c("Med F7 (priser om et år)", "Uden F7"), times = 2),
  r2      = 100 * c(f7_tabel$med_F7[1], f7_tabel$uden_F7[1],
                    f7_tabel$med_F7[2], f7_tabel$uden_F7[2])
)
f7_data   # tjek: 42,0/43,9 og 57,3/47,8

# Behold rækkefølgen fra tabellen
f7_data$periode <- factor(f7_data$periode, levels = unique(f7_data$periode))
f7_data$model   <- factor(f7_data$model, levels = c("Med F7 (priser om et år)", "Uden F7"))

# Blå med F7, grå uden F7
farver <- c("Med F7 (priser om et år)" = "steelblue", "Uden F7" = "grey65")

graf_slide9 <- ggplot(f7_data, aes(x = periode, y = r2, fill = model)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  # Tallet over hver søjle, med komma som decimaltegn
  geom_text(aes(label = paste0(trimws(format(round(r2, 1), nsmall = 1, decimal.mark = ",")), " %")),
            position = position_dodge(width = 0.7), vjust = -0.5, size = 4) +
  scale_fill_manual(values = farver) +
  scale_y_continuous(limits = c(0, 70), breaks = seq(0, 70, 10)) +
  labs(x = "Periode",
       y = "Forklaringsgrad, R² (%)",
       fill = NULL) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    legend.position = c(0.25, 0.92)
  )

graf_slide9
ggsave("graf_slide9.png", graf_slide9, width = 8, height = 5, dpi = 300, bg = "white")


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
