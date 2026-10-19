# OLA 3 – Opgave 2: PCA og PLS
#
# Kør først: 01_opgave1.R (scriptet henter den selv nedenfor).
# Trin 19–25, figur 7–13.
#
# Kilde: Danmarks Statistik (FORV1, NKN1 og DETA212) og egne beregninger.

source("01_opgave1.R")   # henter data og resultater fra de tidligere opgaver


# OPGAVE 2 – PRINCIPAL COMPONENT ANALYSIS ================================


# 2.1 PCA REGRESSION ------------------------------------------------------

# TRIN 19: Multipel regression med alle 11 spørgsmål
# Viser, hvorfor vi har brug for PCA: spørgsmålene ligner hinanden meget
# (multikollinearitet), så koefficienterne bliver ustabile.

spg_alle <- forv1_kvt[match(faelles, forv1_kvt$TID), -1]   # med vendte F6 og F8
colnames(spg_alle) <- kort_navne
data_multi <- data.frame(y = y, spg_alle)

multi <- lm(y ~ ., data = data_multi)
summary(multi)                 # koefficienter og R²
summary(multi)$adj.r.squared   # justeret R² straffer for 11 x'er

# FIGUR 7 (rapport): koefficienter, p-værdier og mikro/makro
koef <- summary(multi)$coefficients[-1, ]   # uden skæringen
multi_tabel <- data.frame(
  spoergsmaal = rownames(koef),
  type        = ifelse(rownames(koef) %in% mikro, "Mikro", "Makro"),
  koefficient = koef[, "Estimate"],
  p_vaerdi    = koef[, "Pr(>|t|)"],
  signifikant = koef[, "Pr(>|t|)"] < 0.05
)
multi_tabel
# Negative koefficienter kan være et tegn på multikollinearitet.

# FIGUR 8 (rapport): korrelation mellem spørgsmålene
round(cor(spg_alle), 2)


# TRIN 20: PCA-regression med alle 11 spørgsmål
# PCA laver først én ny variabel (1. komponent) ud fra, hvordan spørgsmålene
# bevæger sig i forhold til HINANDEN. Forbruget bruges ikke her.
# Bagefter laves en regression af forbruget på komponenten.
# scale = TRUE:      alle spørgsmål på samme skala
# validation = "CV": krydsvalidering. Den er tilfældig, derfor set.seed().

set.seed(1)
pcr_fit <- pcr(y ~ ., data = data_multi, scale = TRUE, validation = "CV")
summary(pcr_fit)   # CV = forudsigelsesfejl, TRAINING = % forklaret i X og y

# FIGUR 9 (rapport): valideringsplot – fejlen for hvert antal komponenter
par(oma = c(1.5, 0, 0, 0))          # plads til kilden nederst
validationplot(pcr_fit, val.type = "MSEP",
               main = "PCA-regression: forudsigelsesfejl efter antal komponenter")
kilde_på_graf()

# R² med 1 komponent
r2_pcr1 <- drop(R2(pcr_fit, estimate = "train", ncomp = 1, intercept = FALSE)$val)
r2_pcr1

# Krydstjek: samme R² som en simpel regression på 1. komponent
pc1 <- scores(pcr_fit)[, 1]
summary(lm(y ~ pc1))$r.squared


# 2.2 DE VIGTIGSTE INDIKATORER --------------------------------------------

# TRIN 21: Vægtene i 1. komponent (kvadrerede loadings)
# De kvadrerede loadings summer altid til 1, så de kan læses som andele.

load1      <- loadings(pcr_fit)[, 1]
vaegte_pcr <- load1^2
sum(vaegte_pcr)                     # tjek: skal give 1

pcr_tabel <- data.frame(
  spoergsmaal = names(vaegte_pcr),
  type        = ifelse(names(vaegte_pcr) %in% mikro, "Mikro", "Makro"),
  vaegt_pct   = 100 * vaegte_pcr,
  fortegn     = sign(load1)         # samme fortegn = trækker samme vej
)
pcr_tabel <- pcr_tabel[order(pcr_tabel$vaegt_pct, decreasing = TRUE), ]
rownames(pcr_tabel) <- NULL
pcr_tabel   # top 3: F2, F10, F3. F7 vejer kun 0,03 %.

# Samlet vægt til mikro og makro (ved lige vægte: 6/11 = 55 % mikro)
tapply(pcr_tabel$vaegt_pct, pcr_tabel$type, sum)

# FIGUR 10 (rapport): vægtene i 1. komponent
par(oma = c(1.5, 0, 0, 0))
barplot(pcr_tabel$vaegt_pct, names.arg = pcr_tabel$spoergsmaal,
        col = ifelse(pcr_tabel$type == "Mikro", "steelblue", "grey70"),
        las = 2, ylab = "Andel af kvadrerede loadings (%)",
        main = "PCA-vægte for de 11 spørgsmål (blå = mikro)")
abline(h = 100 / 11, lty = 2)       # stiplet linje = lige vægte (9,1 %)
kilde_på_graf()


# TRIN 22: PLS – samme idé, men forbruget bruges, når vægtene laves
# NB: brug loading.weights (ikke loadings), så summerer de kvadrerede vægte til 1.

set.seed(1)
pls_fit <- plsr(y ~ ., data = data_multi, scale = TRUE, validation = "CV")
summary(pls_fit)
par(oma = c(1.5, 0, 0, 0))
validationplot(pls_fit, val.type = "MSEP",
               main = "PLS: forudsigelsesfejl efter antal komponenter")
kilde_på_graf()

vaegte_pls <- pls_fit$loading.weights[, 1]^2
sum(vaegte_pls)                     # tjek: skal give 1

r2_pls1 <- drop(R2(pls_fit, estimate = "train", ncomp = 1, intercept = FALSE)$val)

# FIGUR 11 (rapport): PCA- og PLS-vægte side om side
pls_tabel <- data.frame(
  spoergsmaal = names(vaegte_pls),
  type        = ifelse(names(vaegte_pls) %in% mikro, "Mikro", "Makro"),
  pcr_pct     = 100 * vaegte_pcr[names(vaegte_pls)],
  pls_pct     = 100 * vaegte_pls
)
pls_tabel <- pls_tabel[order(pls_tabel$pls_pct, decreasing = TRUE), ]
rownames(pls_tabel) <- NULL
pls_tabel
tapply(pls_tabel$pls_pct, pls_tabel$type, sum)


# TRIN 23: Fair sammenligning af måder at vægte spørgsmålene på (R² i %)
# FIGUR 12 (rapport)
# "Lige vægt, alle 11" og PCA bruger IKKE forbruget, når vægtene laves.
# Vores indikator, multipel regression og PLS gør.

alle11 <- paste(1:antal_spg, collapse = "-")
round(100 * c(
  lige_vaegt_alle_11  = resultat$r2[resultat$kombination == alle11],
  pca_1_komp          = r2_pcr1,
  pls_1_komp          = r2_pls1,
  vores_indikator     = resultat$r2[resultat$kombination == valgt],
  multipel_regression = summary(multi)$r.squared
), 1)


# 2.3 FORUDSIG FORBRUGET --------------------------------------------------

# TRIN 24: Forudsig 2026K3 med vægtene fra 2.1

# Spørgsmålene for kvartalerne uden forbrugstal (samme som i trin 17)
nye_spg <- forv1_kvt[forv1_kvt$TID %in% nye, -1]
colnames(nye_spg) <- kort_navne
rownames(nye_spg) <- forv1_kvt$TID[forv1_kvt$TID %in% nye]
nye_spg

# Metode A (krydstjek): PCA-modellen med 1 komponent forudsiger direkte
predict(pcr_fit, newdata = nye_spg, ncomp = 1)

# Metode B (som opgaven beder om): vægtet indikator = sum(vægt x spørgsmål)
vaegtet_alle <- as.numeric(as.matrix(spg_alle[, names(vaegte_pcr)]) %*% vaegte_pcr)
model_vaegt  <- lm(y ~ vaegtet, data = data.frame(y = y, vaegtet = vaegtet_alle))
summary(model_vaegt)$r.squared

vaegtet_nye <- as.numeric(as.matrix(nye_spg[, names(vaegte_pcr)]) %*% vaegte_pcr)
predict(model_vaegt, newdata = data.frame(vaegtet = vaegtet_nye),
        interval = "prediction")

# FIGUR 13 (rapport): de tre forudsigelser for 2026K3 side om side
data.frame(
  model        = c("Metode A: PCA, 1 komponent", "Metode B: vægtet indikator",
                   "Vores indikator (opgave 1.4)"),
  forudsigelse = round(c(
    drop(predict(pcr_fit, newdata = nye_spg, ncomp = 1)),
    predict(model_vaegt, newdata = data.frame(vaegtet = vaegtet_nye)),
    predict(model_valgt, newdata = data.frame(ind = indikatorer[nye, valgt]))
  ), 2)
)
# Hvorfor forskellige? Se spørgsmålenes værdier i 2026K3 (nye_spg):
# F7 er meget høj, men PCA giver F7 næsten ingen vægt.

# Til diskussionen:
# - Metode B er IKKE det samme som PCA-komponenten, men en anden vægtet indikator.
# - Vi ganger med spørgsmålene, som de er, mens PCA bruger standardiserede spørgsmål.
# - Kvadrerede vægte mister fortegnet. I vores data har alle samme fortegn
#   undtagen F7, som kun vejer 0,03 % (se pcr_tabel), så det betyder næsten intet.


# 2.4 FORUDSIGELSER FRA DI ------------------------------------------------

# TRIN 25: Hvad blev den faktiske realvækst i 2016?
# DI forventede lidt over 2 % realvækst i 2016 (Baum 2016, s. 1).
# NB: tallene er revideret siden 2016, og DI brugte privatforbruget.

aar <- substr(forbrug$TID, 1, 4)
aarsforbrug <- tapply(forbrug$value, aar, sum)
(aarsforbrug["2016"] / aarsforbrug["2015"] - 1) * 100   # hele 2016 mod hele 2015

# Krydstjek: gennemsnit af de fire kvartalers årlige vækst (næsten det samme)
mean(forbrug$vaekst[aar == "2016"])



