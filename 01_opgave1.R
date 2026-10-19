# OLA 3 – Opgave 1: Den bedste forbrugertillidsindikator

# DATA (alle fra Danmarks Statistik via pakken dkstat):
#   FORV1 – Forbrugerforventningsundersøgelsen, månedlig, fra 2000M01.
#           11 af 12 spørgsmål (F2–F13 uden F11, som mangler data efter 2025).
#   NKN1  – P.31 Husholdningernes forbrugsudgifter, 2020-priser kædede,
#           sæsonkorrigeret, kvartalsvis. Vi henter alle år (fra 1990),
#           så 1999 er med. Det skal bruges til den årlige vækst i 2000.
#   Periode i analysen: 2000K1–2026K2 (nyeste data, holdets regel).
#
# ARTIKLER:
#   Baum (2016): "Forbruget fortsætter fremgangen i 2016", DI
#   Jonsson og Lindén (2009): "The quest for the best consumer confidence indicator"
#
# HYPOTESE: Mikrospørgsmål (husholdningens egen økonomi) forklarer
# forbruget bedre end makrospørgsmål (Danmarks økonomi).
#   Mikro: F2, F3, F9, F10, F12, F13
#   Makro: F4, F5, F6, F7, F8
# Vi tester hypotesen med flere metoder: kombinationer, multipel regression,
# PCA, PLS og stabilitet.
#
# Denne fil: pakker, data (FORV1 og NKN1) og opgave 1 (trin 1–18, figur 1–6).
# De andre filer bruger denne fil med source().


# 0 PAKKER ----------------------------------------------------------------

rm(list = ls())   # ryd hukommelsen, så ingen gamle objekter bliver brugt

library(dkstat)   # hent data fra Danmarks Statistik
library(tidyr)    # pivot_wider: fra lang til bred tabel
# install.packages("pls")   # kun én gang
library(pls)      # PCA og PLS i opgave 2

# Kilde under alle grafer. Kald kilde_på_graf() lige efter hver graf.
kilde <- "Kilde: Danmarks Statistik (FORV1 og NKN1) og egne beregninger."
kilde_på_graf <- function() {
  mtext(kilde, side = 1, line = 0.5, outer = TRUE, adj = 0, cex = 0.8)
}



# OPGAVE 1 – DEN BEDSTE FORBRUGERTILLIDSINDIKATOR =========================


# 1.1 KOMBINATIONSALGORITME I R -------------------------------------------

# TRIN 1: Hent forbrugertilliden (FORV1)

forv1_meta <- dst_meta(table = "FORV1", lang = "da")

# Alle spørgsmål undtagen F1 (selve indikatoren) og F11 (mangler data efter 2025)
spoergsmaal <- forv1_meta$values$INDIKATOR$text
spoergsmaal <- spoergsmaal[
  !grepl("Forbrugertillidsindikatoren|Anser det som fornuftigt", spoergsmaal)
]
spoergsmaal   # tjek: 11 spørgsmål

forv1 <- dst_get_data(
  table = "FORV1",
  query = list(INDIKATOR = spoergsmaal, Tid = "*"),
  meta_data = forv1_meta,
  lang = "da",
  parse_dst_tid = FALSE
)

# Behold januar 2000 og frem
forv1 <- forv1[forv1$TID >= "2000M01", ]

# Ét spørgsmål pr. kolonne, én måned pr. række
forv1 <- pivot_wider(forv1, id_cols = TID, names_from = INDIKATOR, values_from = value)
forv1 <- as.data.frame(forv1)
forv1 <- forv1[order(forv1$TID), ]
rownames(forv1) <- NULL


# TRIN 2: Fra måneder til kvartaler (gennemsnit af tre måneder)

maaned  <- as.numeric(substr(forv1$TID, 6, 7))
kvartal <- paste0(substr(forv1$TID, 1, 4), "K", ceiling(maaned / 3))

forv1_kvt <- aggregate(forv1[, -1], by = list(TID = kvartal), FUN = mean)

# Krydstjek: første spørgsmål i 2000K1 = gennemsnittet af jan., feb. og mar. 2000
mean(forv1[1:3, 2])
forv1_kvt[1, 2]

dim(forv1_kvt)     # kvartaler x 12 (TID + 11 spørgsmål)
names(forv1_kvt)   # rækkefølge: F2, F3, F4, F5, F9, F6, F7, F8, F10, F12, F13


# TRIN 3: Vend F6 (priser i dag) og F8 (arbejdsløshed)
# For begge betyder et højt tal noget dårligt for forbruget, og de er
# negativt korreleret med forbruget (se trin 9). Jonsson og Lindén (2009,
# tabel 1, note a) gør det samme. F7 (priser om et år) er positiv og vendes IKKE.

vend <- grepl("^F6 |^F8 ", names(forv1_kvt))
names(forv1_kvt)[vend]   # tjek: priser i dag og arbejdsløshed

# OBS: kør kun denne linje ÉN gang. Ellers vender fortegnet tilbage.
forv1_kvt[, vend] <- -forv1_kvt[, vend]

# Spørgsmålenes navne, lange og korte (F2, F3, ...)
spg_navne  <- names(forv1_kvt)[-1]
kort_navne <- sub(" .*", "", spg_navne)

# Mikrospørgsmål = husholdningens egen økonomi og egne køb (resten er makro)
mikro <- c("F2", "F3", "F9", "F10", "F12", "F13")

# Hjælpefunktion: "3-5-7-9-10" bliver til "F4, F7, F9, F10, F12"
# (tallene er spørgsmålenes placering i tabellen)
navn_paa <- function(k) {
  nr <- as.numeric(strsplit(k, "-")[[1]])
  paste(kort_navne[nr], collapse = ", ")
}


# TRIN 4: Test uden loop (første kvartal, alle kombinationer af 3 spørgsmål)

x <- colMeans(matrix(as.numeric(combn(forv1_kvt[1, -1], 3)), nrow = 3))

# Krydstjek: første kombination = gennemsnittet af spørgsmål 1, 2 og 3
x[1]
mean(as.numeric(forv1_kvt[1, 2:4]))


# TRIN 5: Loop – alle kombinationer for alle kvartaler

antal_spg <- ncol(forv1_kvt) - 1   # 11, tælles fra data

combi_liste <- list()              # ét "hul" pr. antal spørgsmål (1 til 11)
navne <- NULL

for (k in 1:antal_spg) {
  
  # Tom matrix: kvartaler i rækker, kombinationer i kolonner
  z <- matrix(0, nrow = nrow(forv1_kvt), ncol = choose(antal_spg, k))
  
  # Ét kvartal ad gangen
  for (i in 1:nrow(forv1_kvt)) {
    z[i, ] <- colMeans(matrix(as.numeric(combn(forv1_kvt[i, -1], k)), nrow = k))
  }
  
  combi_liste[[k]] <- z                                            # læg i hul nr. k
  navne <- c(navne, combn(1:antal_spg, k, paste, collapse = "-"))  # fx "1-2-5"
}

# Sæt alle hullerne sammen ved siden af hinanden
indikatorer <- do.call(cbind, combi_liste)
colnames(indikatorer) <- navne
rownames(indikatorer) <- forv1_kvt$TID

# Krydstjek
dim(indikatorer)                                 # kvartaler x 2047
stopifnot(ncol(indikatorer) == 2^antal_spg - 1)
sum(is.na(indikatorer))                          # skal være 0
indikatorer[1, "1-2-3"]; x[1]                    # skal være ens


# FIGUR 1 (rapport): de første fem kvartaler med korte navne
figur1 <- forv1_kvt[, -1]
names(figur1)    <- kort_navne
rownames(figur1) <- forv1_kvt$TID
head(round(figur1, 1), 5)

# FIGUR 2 (rapport): eksempler på kombinationer
round(indikatorer[1:5, c("1", "1-2", "1-2-3", "1-2-3-4-5")], 2)


# 1.2 R² OG FORBRUGERTILLIDSINDIKATORER -----------------------------------

# TRIN 6: Hent forbruget (NKN1)
# P.31 Husholdningernes forbrugsudgifter, 2020-priser kædede, sæsonkorrigeret

nkn1_meta <- dst_meta(table = "NKN1", lang = "da")

transakt <- nkn1_meta$values$TRANSAKT$text
transakt <- transakt[grepl("Husholdningernes forbrugsudgifter", transakt)]

pris <- nkn1_meta$values$PRISENHED$text
pris <- pris[grepl("^2020-priser, kædede", pris)]

saeson <- nkn1_meta$values[["SÆSON"]]$text
saeson <- saeson[saeson == "Sæsonkorrigeret"]

transakt; pris; saeson   # tjek: én værdi hver
stopifnot(length(transakt) == 1, length(pris) == 1, length(saeson) == 1)

forbrug <- dst_get_data(
  table = "NKN1",
  query = list(TRANSAKT = transakt, PRISENHED = pris, `SÆSON` = saeson, Tid = "*"),
  meta_data = nkn1_meta,
  lang = "da",
  parse_dst_tid = FALSE
)

forbrug <- as.data.frame(forbrug)
forbrug <- forbrug[order(forbrug$TID), c("TID", "value")]
rownames(forbrug) <- NULL


# TRIN 7: Årlig realvækst = samme kvartal året før (4 kvartaler tilbage)

n_fb <- nrow(forbrug)
forbrug$vaekst <- c(rep(NA, 4),
                    (forbrug$value[5:n_fb] / forbrug$value[1:(n_fb - 4)] - 1) * 100)

# Krydstjek: væksten i 2001K1 = 2001K1 / 2000K1 - 1
forbrug[forbrug$TID %in% c("2000K1", "2001K1"), ]


# TRIN 8: Sæt x og y sammen (kun kvartaler, hvor vi har begge)

faelles <- intersect(rownames(indikatorer), forbrug$TID[!is.na(forbrug$vaekst)])
range(faelles)   # 2000K1 – 2026K2

y <- forbrug$vaekst[match(faelles, forbrug$TID)]
X <- indikatorer[faelles, ]

stopifnot(length(y) == nrow(X), !anyNA(y), !anyNA(X))
length(y)        # 106 kvartaler


# TRIN 9: Begrundelse for trin 3 – korrelation mellem hvert spørgsmål og forbruget
# Her bruger vi data UDEN vendte fortegn. Vi forventer positive tal.
# Negativ = læs spørgsmålet og svarmulighederne igen.

forv1_kvt_org <- aggregate(forv1[, -1], by = list(TID = kvartal), FUN = mean)
spg_org <- forv1_kvt_org[match(faelles, forv1_kvt_org$TID), -1]
names(spg_org) <- kort_navne

round(sort(sapply(spg_org, function(s) cor(s, y))), 2)   # F6 og F8 er negative


# TRIN 10: Test uden loop – én regression

model <- lm(y ~ X[, "1-2-3-4-5"])   # DST's egen indikator (F2, F3, F4, F5, F9)
summary(model)$r.squared            # bør ligne OLA 2 (ca. 26 %)


# TRIN 11: Loop – én regression pr. indikator (2.047 regressioner)

r2 <- numeric(ncol(X))   # tom vektor med én plads pr. indikator

for (j in 1:ncol(X)) {
  model <- lm(y ~ X[, j])
  r2[j] <- summary(model)$r.squared
}

resultat <- data.frame(kombination = colnames(X), r2 = r2)
resultat <- resultat[order(resultat$r2, decreasing = TRUE), ]   # bedste først
rownames(resultat) <- NULL

head(resultat, 10)

# Krydstjek: samme tal som i trin 10?
resultat[resultat$kombination == "1-2-3-4-5", ]


# TRIN 12: Sammenlign med DI og DST (som tabellen i Baum 2016, boks 1)

di  <- "1-3-5-9"     # DI:  F2, F4, F9, F10
dst <- "1-2-3-4-5"   # DST: F2, F3, F4, F5, F9

sammenligning <- data.frame(
  indikator   = c("Bedste kombination", "DI", "DST"),
  kombination = c(resultat$kombination[1], di, dst)
)
sammenligning$spoergsmaal <- sapply(sammenligning$kombination, navn_paa)
sammenligning$r2          <- resultat$r2[match(sammenligning$kombination, resultat$kombination)]
sammenligning$korrelation <- sapply(sammenligning$kombination, function(k) cor(X[, k], y))
sammenligning$placering   <- match(sammenligning$kombination, resultat$kombination)

# FIGUR 3 (rapport)
sammenligning


# TRIN 13: DI's egen periode (2000K1–2016K2)
# Artiklen fik 54 %. Vi får ca. 44,5 % for DI i samme periode.
# Vores indikator (F4, F7, F9, F10, F12) får ca. 42,0 % i samme periode,
# altså lidt mindre end DI. Vores fordel kommer fra årene efter 2016.

p16 <- which(faelles <= "2016K2")
summary(lm(y[p16] ~ X[p16, di]))$r.squared             # DI:    ca. 44,5 %
summary(lm(y[p16] ~ X[p16, "3-5-7-9-10"]))$r.squared   # vores: ca. 42,0 %


# 1.3 SPØRGSMÅL I INDIKATOREN ---------------------------------------------

# TRIN 14: Hvilke spørgsmål er i den bedste indikator?

navn_paa(resultat$kombination[1])


# TRIN 15: Hvor tit går hvert spørgsmål igen i top 100?

top100 <- resultat$kombination[1:100]
taelling100 <- tabulate(as.numeric(unlist(strsplit(top100, "-"))), nbins = antal_spg)
names(taelling100) <- kort_navne

sort(taelling100, decreasing = TRUE)

# Antal gange i alt for mikro og makro (til teksten i 1.3)
sum(taelling100[names(taelling100) %in% mikro])    # mikro: 362
sum(taelling100[!names(taelling100) %in% mikro])   # makro: 225

# FIGUR 4 (rapport): de fem bedste indikatorer
top5 <- head(resultat, 5)
top5$spoergsmaal <- sapply(top5$kombination, navn_paa)
top5[, c("spoergsmaal", "r2")]

# FIGUR 5 (rapport): søjlediagram, blå = mikro
t100 <- sort(taelling100, decreasing = TRUE)
par(oma = c(1.5, 0, 0, 0))
soejler <- barplot(t100, col = ifelse(names(t100) %in% mikro, "steelblue", "grey70"),
                   las = 2, ylim = c(0, 115), ylab = "Antal gange i top 100",
                   main = "Spørgsmål i de 100 bedste kombinationer")
text(soejler, t100, labels = t100, pos = 3, cex = 0.8)   # tallet over hver søjle
legend("topright", fill = c("steelblue", "grey70"), bty = "n",
       legend = c(paste0("Mikro (", sum(t100[names(t100) %in% mikro]), " i alt)"),
                  paste0("Makro (", sum(t100[!names(t100) %in% mikro]), " i alt)")))
kilde_på_graf()


# TRIN 16: Vores valgte indikator
# Nr. 2 er de samme spørgsmål som nr. 1 uden F13. Den forklarer næsten
# det samme med ét spørgsmål mindre og klarer sig bedst i stabilitetstesten.

valgt <- "3-5-7-9-10"
navn_paa(valgt)                                   # tjek: F4, F7, F9, F10, F12
resultat[resultat$kombination == valgt, ]


# 1.4 FORUDSIGELSER MED AFSÆT I JERES INDIKATORER -------------------------

# TRIN 17: Forudsig forbruget med simpel regression + 95 % prædiktionsinterval
# (samme metode som i OLA 2, opgave 2)
# 2026K4: oktober-tallene fra FORV1 udkommer 22. okt. 2026. Kør igen derefter.

model_valgt <- lm(y ~ ind, data = data.frame(y = y, ind = X[, valgt]))
summary(model_valgt)

# Hvilke måneder har vi fra forbrugertilliden i 2026?
forv1$TID[forv1$TID >= "2026M01"]

# Kvartaler med forbrugertillid, men uden forbrug endnu
nye <- setdiff(rownames(indikatorer), faelles)
nye

predict(model_valgt, newdata = data.frame(ind = indikatorer[nye, valgt]),
        interval = "prediction")


# 1.5 SAMMENLIGN MED EN MIKROØKONOMISK INDIKATOR --------------------------

# TRIN 18: Den bedste indikator med kun mikrospørgsmål
# Ingen nye regressioner: vi finder de kombinationer fra trin 11,
# som KUN består af mikrospørgsmål.

# (mikro er defineret i trin 3)
mikro_nr <- which(kort_navne %in% mikro)
mikro_nr                                    # tjek: placeringerne 1 2 5 9 10 11

# Andel mikrospørgsmål i en kombination (fra 0 til 1)
andel_mikro <- function(k) {
  nr <- as.numeric(strsplit(k, "-")[[1]])
  mean(nr %in% mikro_nr)
}

kun_mikro <- sapply(resultat$kombination, andel_mikro) == 1
sum(kun_mikro)                              # tjek: 2^6 - 1 = 63

mikro_res <- resultat[kun_mikro, ]
mikro_res$placering   <- which(kun_mikro)   # placering ud af 2.047
mikro_res$spoergsmaal <- sapply(mikro_res$kombination, navn_paa)
rownames(mikro_res) <- NULL
head(mikro_res, 5)                          # de fem bedste mikroindikatorer

# FIGUR 6 (rapport): mikroindikatoren sammenlignet med de andre
sammenligning2 <- data.frame(
  indikator   = c("Bedste kombination", "Vores valgte", "Bedste mikro", "DI", "DST"),
  kombination = c(resultat$kombination[1], valgt, mikro_res$kombination[1], di, dst)
)
sammenligning2$spoergsmaal <- sapply(sammenligning2$kombination, navn_paa)
sammenligning2$andel_mikro <- sapply(sammenligning2$kombination, andel_mikro)
sammenligning2$r2          <- resultat$r2[match(sammenligning2$kombination, resultat$kombination)]
sammenligning2$placering   <- match(sammenligning2$kombination, resultat$kombination)
sammenligning2

# Andel mikro i top 100 og i alle 2.047 (til teksten i 1.3)
sum(kun_mikro[1:100])                                    # rene mikro i top 100
mean(sapply(resultat$kombination[1:100], andel_mikro))   # top 100
mean(sapply(resultat$kombination, andel_mikro))          # alle



