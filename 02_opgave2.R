# OLA 3 - Opgave 2: PCA og PLS
#
# Kør først: 01_opgave1.R (scriptet henter den selv nedenfor).
# Trin 19-25, figur 7-13.
#
# Kilde: Danmarks Statistik (FORV1, NKN1 og DETA212) og egne beregninger.

source("01_opgave1.R")   # henter data og resultater fra de tidligere opgaver
library(ggplot2)         # til graferne i præsentationen


# OPGAVE 2 - PRINCIPAL COMPONENT ANALYSIS 


# 2.1 PCA REGRESSION 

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


# Graf til slide 20: Korrelation mellem de 11 spørgsmål

# Spørgsmålene i samme rækkefølge som i data
spm <- colnames(spg_alle)

# Beregn korrelationsmatricen (F6 og F8 er allerede vendt)
kor <- cor(spg_alle)

# Fjern diagonalen (et spørgsmål mod sig selv er altid 1)
diag(kor) <- NA

# Lav matricen om til en lang tabel, som ggplot kan bruge
kor_data <- as.data.frame(as.table(kor))
names(kor_data) <- c("spm1", "spm2", "korrelation")

# Behold rækkefølgen (første spørgsmål øverst og til venstre)
kor_data$spm1 <- factor(kor_data$spm1, levels = rev(spm))
kor_data$spm2 <- factor(kor_data$spm2, levels = spm)

# Tallet i hver celle med to decimaler og komma
kor_data$etiket <- ifelse(is.na(kor_data$korrelation), "",
                          format(round(kor_data$korrelation, 2), nsmall = 2, decimal.mark = ","))

# Varmekort: blå = stærk positiv, grå = negativ, hvid = ingen sammenhæng
graf_slide20 <- ggplot(kor_data, aes(x = spm2, y = spm1, fill = korrelation)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = etiket), size = 3.2) +
  scale_fill_gradient2(low = "grey40", mid = "white", high = "steelblue",
                       midpoint = 0, limits = c(-1, 1), na.value = "white") +
  scale_x_discrete(position = "top") +
  labs(x = NULL, y = NULL, fill = "Korrelation") +
  theme_minimal(base_size = 12) +
  theme(panel.grid = element_blank())

graf_slide20
ggsave("graf_slide20.png", graf_slide20, width = 8, height = 6, dpi = 300, bg = "white")


# TRIN 20: PCA-regression med alle 11 spørgsmål
# PCA laver først én ny variabel (1. komponent) ud fra, hvordan spørgsmålene
# bevæger sig i forhold til HINANDEN. Forbruget bruges ikke her.
# Bagefter laves en regression af forbruget på komponenten.
# scale = TRUE:      alle spørgsmål på samme skala
# validation = "CV": krydsvalidering. Den er tilfældig, derfor set.seed().

set.seed(1)
pcr_fit <- pcr(y ~ ., data = data_multi, scale = TRUE, validation = "CV")
summary(pcr_fit)   # CV = forudsigelsesfejl, TRAINING = % forklaret i X og y

# FIGUR 9 (rapport): valideringsplot - fejlen for hvert antal komponenter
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


# 2.2 DE VIGTIGSTE INDIKATORER 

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


# TRIN 22: PLS - samme idé, men forbruget bruges, når vægtene laves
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


# Graf til slide 22: Vægte i 1. komponent for PCA og PLS

# Lav en lang tabel: én række pr. spørgsmål og metode
vaegt_data <- data.frame(
  spoergsmaal = rep(pls_tabel$spoergsmaal, 2),
  type        = rep(pls_tabel$type, 2),
  metode      = rep(c("PCA (uden forbruget)", "PLS (med forbruget)"),
                    each = nrow(pls_tabel)),
  vaegt       = c(pls_tabel$pcr_pct, pls_tabel$pls_pct)
)

# Etiket under hver søjle: spørgsmål og mikro/makro
vaegt_data$etiket <- paste0(vaegt_data$spoergsmaal, "\n", tolower(vaegt_data$type))

# Behold rækkefølgen fra pls_tabel (sorteret efter PLS-vægt)
vaegt_data$etiket <- factor(vaegt_data$etiket,
                            levels = paste0(pls_tabel$spoergsmaal, "\n", tolower(pls_tabel$type)))
vaegt_data$metode <- factor(vaegt_data$metode,
                            levels = c("PCA (uden forbruget)", "PLS (med forbruget)"))

# Grå = uden forbruget, blå = med forbruget (samme som slide 21)
farver <- c("PCA (uden forbruget)" = "grey65", "PLS (med forbruget)" = "steelblue")

graf_slide22 <- ggplot(vaegt_data, aes(x = etiket, y = vaegt, fill = metode)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  # Stiplet linje ved lige vægt (100/11 = 9,1 %)
  geom_hline(yintercept = 100 / 11, linetype = "dashed", colour = "grey30") +
  annotate("text", x = 11.4, y = 100 / 11 + 1.2, label = "Lige vægt 9,1 %",
           hjust = 1, size = 3.5) +
  scale_fill_manual(values = farver) +
  scale_y_continuous(limits = c(0, 22), breaks = seq(0, 20, 5)) +
  labs(x = "Spørgsmål (sorteret efter PLS-vægt)",
       y = "Vægt i 1. komponent (%)",
       fill = NULL) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    legend.position = c(0.8, 0.9)
  )

graf_slide22
ggsave("graf_slide22.png", graf_slide22, width = 9, height = 5, dpi = 300, bg = "white")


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


# Graf til slide 21: R² for fem måder at vægte spørgsmålene på 

# R² i procent, hentet direkte fra beregningerne ovenfor
r2_metoder <- 100 * c(
  "Alle 11 i én regression" = summary(multi)$r.squared,
  "Vores indikator"         = resultat$r2[resultat$kombination == valgt],
  "PLS, 1 komponent"        = r2_pls1,
  "Lige vægt, alle 11"      = resultat$r2[resultat$kombination == alle11],
  "PCA, 1 komponent"        = r2_pcr1
)

# Lav en tabel med metode, R² og om forbruget bruges til vægtene
metode_data <- data.frame(
  metode = names(r2_metoder),
  r2     = as.numeric(r2_metoder),
  vaegte = c("Vægte laves MED forbruget", "Vægte laves MED forbruget",
             "Vægte laves MED forbruget", "Vægte laves UDEN forbruget",
             "Vægte laves UDEN forbruget")
)
metode_data   # tjek: 58,6; 50,0; 41,0; 34,7; 31,4

# Behold rækkefølgen, så den højeste står øverst
metode_data$metode <- factor(metode_data$metode, levels = rev(metode_data$metode))
metode_data$vaegte <- factor(metode_data$vaegte,
                             levels = c("Vægte laves MED forbruget", "Vægte laves UDEN forbruget"))

# Blå = med forbruget, grå = uden forbruget
farver <- c("Vægte laves MED forbruget" = "steelblue",
            "Vægte laves UDEN forbruget" = "grey65")

graf_slide21 <- ggplot(metode_data, aes(x = r2, y = metode, fill = vaegte)) +
  geom_col(width = 0.6) +
  # Tallet efter hver søjle, med komma som decimaltegn
  geom_text(aes(label = paste0(format(round(r2, 1), nsmall = 1, decimal.mark = ","), " %")),
            hjust = -0.15, size = 4) +
  scale_fill_manual(values = farver) +
  scale_x_continuous(limits = c(0, 70), breaks = seq(0, 70, 10)) +
  labs(x = "Forklaringsgrad, R² (%)",
       y = NULL,
       fill = NULL) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank(),
    legend.position = c(0.78, 0.15)
  )

graf_slide21
ggsave("graf_slide21.png", graf_slide21, width = 8, height = 5, dpi = 300, bg = "white")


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


# Graf til slide 23: Forudsigelse af 2026K3 med tre modeller og 95 %-interval ----

# Kun 2026K3
k3 <- grepl("K3", rownames(nye_spg))

# PCA, 1 komponent: samme som en regression på 1. komponent, så vi kan få et interval
pc1_nye   <- predict(pcr_fit, newdata = nye_spg, type = "scores")[, 1]
model_pc1 <- lm(y ~ pc1, data = data.frame(y = y, pc1 = pc1))
pi_pca    <- predict(model_pc1, newdata = data.frame(pc1 = pc1_nye[k3]),
                     interval = "prediction")

# Vægtet indikator (metode B)
pi_vaegt <- predict(model_vaegt, newdata = data.frame(vaegtet = vaegtet_nye[k3]),
                    interval = "prediction")

# Vores indikator fra opgave 1
pi_vores <- predict(model_valgt, newdata = data.frame(ind = indikatorer[nye, valgt][k3]),
                    interval = "prediction")

# Saml i én tabel
prognose23 <- data.frame(
  model = c("PCA, 1 komponent", "Vægtet indikator", "Vores indikator"),
  rbind(pi_pca, pi_vaegt, pi_vores)
)

# R² for hver model, hentet fra beregningerne
prognose23$r2 <- 100 * c(r2_pcr1,
                         summary(model_vaegt)$r.squared,
                         resultat$r2[resultat$kombination == valgt])
prognose23   # tjek: -0,35; -0,42; +1,15 og R² 31,4; 26,7; 50,0

# Hjælpefunktion: tal med to decimaler og komma, uden mellemrum
tal <- function(v) trimws(format(round(v, 2), nsmall = 2, decimal.mark = ","))

# Etiket til venstre: modelnavn og R²
prognose23$etiket <- paste0(prognose23$model, "\nR² ",
                            trimws(format(round(prognose23$r2, 1), nsmall = 1, decimal.mark = ",")), " %")
prognose23$etiket <- factor(prognose23$etiket, levels = rev(prognose23$etiket))

# Vores indikator i blå, de andre i grå
prognose23$farve <- ifelse(prognose23$model == "Vores indikator", "Vores", "Andre")

graf_slide23 <- ggplot(prognose23, aes(x = fit, y = etiket, colour = farve)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
  # 95 %-prædiktionsinterval
  geom_errorbarh(aes(xmin = lwr, xmax = upr), height = 0.15, linewidth = 1) +
  # Forudsigelsen
  geom_point(size = 4) +
  # Tallet over punktet (sort og fed)
  geom_text(aes(label = paste0(ifelse(fit > 0, "+", ""), tal(fit), " %")),
            vjust = -1.2, size = 4.2, colour = "black", fontface = "bold") +
  # Intervallets grænser i hver ende (sort)
  geom_text(aes(x = lwr, label = paste0(tal(lwr), " %")),
            hjust = 1.15, size = 3.6, colour = "black") +
  geom_text(aes(x = upr, label = paste0(tal(upr), " %")),
            hjust = -0.15, size = 3.6, colour = "black") +
  # Pile under nul-linjen: fald til venstre, vækst til højre
  annotate("text", x = -0.3, y = 0.45, label = "\u2190 fald",  hjust = 1, size = 3.6) +
  annotate("text", x =  0.3, y = 0.45, label = "vækst \u2192", hjust = 0, size = 3.6) +
  scale_colour_manual(values = c("Vores" = "steelblue", "Andre" = "grey55"), guide = "none") +
  scale_x_continuous(limits = c(-8, 8), breaks = seq(-8, 8, 2)) +
  scale_y_discrete(expand = expansion(add = c(0.8, 0.5))) +
  labs(x = "Forudsagt årlig realvækst i husholdningernes forbrug, 2026K3 (%)",
       y = NULL) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor = element_blank(),
    axis.text   = element_text(colour = "black"),
    axis.text.y = element_text(colour = "black", face = "bold"),
    axis.title  = element_text(colour = "black")
  )

graf_slide23
ggsave("graf_slide23.png", graf_slide23, width = 9, height = 4.5, dpi = 300, bg = "white")


# 2.4 FORUDSIGELSER FRA DI 

# TRIN 25: Hvad blev den faktiske realvækst i 2016?
# DI forventede lidt over 2 % realvækst i 2016 (DI, 2016, s. 1).
# NB: tallene er revideret siden 2016, og DI brugte privatforbruget.

aar <- substr(forbrug$TID, 1, 4)
aarsforbrug <- tapply(forbrug$value, aar, sum)
(aarsforbrug["2016"] / aarsforbrug["2015"] - 1) * 100   # hele 2016 mod hele 2015

# Krydstjek: gennemsnit af de fire kvartalers årlige vækst (næsten det samme)
mean(forbrug$vaekst[aar == "2016"])
