# OLA 3 - Opgave 3: Julehandel
#
# Kør først: 01_opgave1.R (scriptet henter den selv nedenfor).
# Trin 32-37 og 41, figur 14.
# NB: trin 36 (oktober) giver først et tal for 2026 efter 22. oktober.
#
# Kilde: Danmarks Statistik (FORV1, NKN1 og DETA212) og egne beregninger.

source("01_opgave1.R")   # henter data og resultater fra de tidligere opgaver
library(ggplot2)         # til graferne i præsentationen


# OPGAVE 3 - JULEHANDEL
# Opgaven: forudsig, om julehandlen er større end året før.
# Vi bruger de nyeste data (holdets regel): forudsig 2026 i forhold til 2025.
# 2025 og årene før bruges til at teste modellen (3.2).

# 3.1 FORUDSIGELSE 

# TRIN 32: Ét år pr. række
# y: steg forbruget i 4. kvartal i forhold til 4. kvartal året før? (1 = ja, 0 = nej)
# x: DST's forbrugertillidsindikator, som den er KENDT, før julehandlen starter:
#    3. kvartal (juli-september) samme år. Den er udgivet nu for 2026.
#    (Vi bruger samme regel for alle år, så testen er fair.)

k4 <- forbrug[grepl("K4$", forbrug$TID) & !is.na(forbrug$vaekst), ]
jul <- data.frame(
  aar    = as.numeric(substr(k4$TID, 1, 4)),
  vaekst = k4$vaekst,
  steg   = as.numeric(k4$vaekst > 0)
)
jul <- jul[jul$aar >= 2000, ]

# 2026 tilføjes som en række uden svar (det er det, vi vil forudsige)
jul <- rbind(jul, data.frame(aar = 2026, vaekst = NA, steg = NA))

jul$dst_k3   <- indikatorer[paste0(jul$aar, "K3"), dst]     # DST's indikator, 3. kvartal
jul$vores_k3 <- indikatorer[paste0(jul$aar, "K3"), valgt]   # vores indikator (til sammenligning)
rownames(jul) <- NULL

jul                  # ét år pr. række, 2026 har intet svar endnu
table(jul$steg)      # hvor mange år steg julehandlen (1), og hvor mange faldt den (0)?


# TRIN 33: Tre måder at svare ja (1) eller nej (0)
#   flertal:   gætter bare det, der skete oftest før (sammenligningsgrundlag)
#   logistisk: logistisk regression, giver sandsynligheden for "ja" (hovedmodel)
#   lineaer:   lineær regression på væksten, "ja" hvis forudsagt vækst > 0

modeller <- list(
  flertal = function(traen, ny) {
    as.numeric(mean(traen$steg) >= 0.5)
  },
  logistisk = function(traen, ny) {
    m <- glm(steg ~ x, data = traen, family = binomial)
    as.numeric(predict(m, newdata = ny, type = "response") >= 0.5)
  },
  lineaer = function(traen, ny) {
    m <- lm(vaekst ~ x, data = traen)
    as.numeric(predict(m, newdata = ny) > 0)
  }
)


# TRIN 34: Forudsigelsen for 2026 (logistisk model, trænet på 2000-2025)

d <- data.frame(aar = jul$aar, steg = jul$steg, x = jul$dst_k3)
m_2026 <- glm(steg ~ x, data = d[d$aar <= 2025, ], family = binomial)
summary(m_2026)                                                     # koefficienter
p_2026 <- predict(m_2026, newdata = d[d$aar == 2026, ], type = "response")
p_2026                                                              # sandsynlighed for "ja"
ifelse(p_2026 >= 0.5, "Ja: større julehandel i 2026", "Nej: mindre julehandel i 2026")


# 3.2 VALIDERING AF MODEL 

# TRIN 35: Tidsbaseret test, som en rigtig forudsigelse
# For hvert år fra 2010 til 2025: træn KUN på årene før, og forudsig året.

foerste_aar <- 2010
test_aar    <- jul$aar[jul$aar >= foerste_aar & !is.na(jul$steg)]
faktisk     <- jul$steg[match(test_aar, jul$aar)]

koer_test <- function(x_navn, data = jul) {
  d <- data.frame(aar = data$aar, steg = data$steg, vaekst = data$vaekst, x = data[[x_navn]])
  p <- sapply(modeller, function(model) {
    sapply(test_aar, function(a) model(d[d$aar < a, ], d[d$aar == a, ]))
  })
  rownames(p) <- test_aar
  p
}

pred_dst   <- suppressWarnings(koer_test("dst_k3"))
pred_vores <- suppressWarnings(koer_test("vores_k3"))

# FIGUR 14 (rapport): andel rigtige svar (1 = alle rigtige)
round(rbind(DST   = colMeans(pred_dst   == faktisk),
            vores = colMeans(pred_vores == faktisk)), 2)

# År for år (DST's indikator)
cbind(faktisk, pred_dst)

# Krydstabel (confusion matrix) for den logistiske model med DST's indikator
table(faktisk = faktisk, forudsagt = pred_dst[, "logistisk"])

# TRIN 36 (efter 22. okt.): Samme model med oktober i stedet for 3. kvartal
# Oktober er tættere på julehandlen, men kun én måned. Indtil oktober-tallet
# for 2026 er udgivet (22. okt.), er 2026 tom (NA) her.

dst_spg <- sub(" .*", "", names(forv1)) %in% c("F2", "F3", "F4", "F5", "F9")
names(forv1)[dst_spg]          # tjek: de fem DST-spørgsmål
stopifnot(sum(dst_spg) == 5)   # stopper, hvis der ikke er præcis fem

okt <- forv1[grepl("M10$", forv1$TID), ]
jul$dst_okt <- rowMeans(okt[match(paste0(jul$aar, "M10"), okt$TID), dst_spg])
tail(jul[, c("aar", "steg", "dst_k3", "dst_okt")], 4)

# Tidsbaseret test med oktober (2010-2025), sammenlign med 3. kvartal ovenfor
pred_okt <- suppressWarnings(koer_test("dst_okt"))
round(rbind(DST_k3  = colMeans(pred_dst == faktisk),
            DST_okt = colMeans(pred_okt == faktisk)), 2)

# Sandsynlighed for "ja" i 2026 med oktober (trænet på 2000-2025)
d_okt <- data.frame(aar = jul$aar, steg = jul$steg, x = jul$dst_okt)
m_okt <- glm(steg ~ x, data = d_okt[d_okt$aar <= 2025, ], family = binomial)
predict(m_okt, newdata = d_okt[d_okt$aar == 2026, ], type = "response")


# Graf til slide 31: Andel rigtige svar i den tidsbaserede test 2010-2025 ----

# Andel rigtige svar (%), hentet direkte fra den tidsbaserede test
andel_k3  <- 100 * colMeans(pred_dst == faktisk)   # tillid fra 3. kvartal
andel_okt <- 100 * colMeans(pred_okt == faktisk)   # tillid fra oktober

# Lav en tabel med model, tillidsmåned og andel rigtige
jul_data <- data.frame(
  model  = rep(c("Simpelt gæt \"ja\"", "Logistisk regression", "Lineær regression"), times = 2),
  tillid = rep(c("Tillid fra 3. kvartal", "Tillid fra oktober"), each = 3),
  andel  = c(andel_k3, andel_okt)
)
jul_data   # tjek: 88/88; 75/81; 75/69

# Behold rækkefølgen fra tabellen
jul_data$model  <- factor(jul_data$model, levels = unique(jul_data$model))
jul_data$tillid <- factor(jul_data$tillid, levels = c("Tillid fra 3. kvartal", "Tillid fra oktober"))

# Blå = 3. kvartal (hovedmodel), grå = oktober
farver <- c("Tillid fra 3. kvartal" = "steelblue", "Tillid fra oktober" = "grey65")

graf_slide31 <- ggplot(jul_data, aes(x = model, y = andel, fill = tillid)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  # Tallet over hver søjle, afrundet til helt tal
  geom_text(aes(label = paste0(round(andel), " %")),
            position = position_dodge(width = 0.8), vjust = -0.5, size = 4) +
  scale_fill_manual(values = farver) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(x = "Model",
       y = "Andel rigtige svar, 2010–2025 (%)",
       fill = NULL) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    legend.position = "top"
  )

graf_slide31
ggsave("graf_slide31.png", graf_slide31, width = 8, height = 5, dpi = 300, bg = "white")


# TRIN 37: Definition 2 af julehandel: detailhandlen i november + december
# Dansk Erhverv måler julehandlen som detailomsætningen i november og december.
# DETA212 (afsluttet) går til 2025M12. Den nye DETA212A starter først i 2015.
# Vi bruger DETA212 og kører PRÆCIS samme modeller og test som for definition 1.

deta_meta <- dst_meta(table = "DETA212", lang = "da")
names(deta_meta$values)   # tjek: navnene på variablerne

var_gruppe <- names(deta_meta$values)[1]   # varegruppe
var_indeks <- names(deta_meta$values)[2]   # indekstype

varegruppe <- deta_meta$values[[var_gruppe]]$text
varegruppe <- varegruppe[varegruppe == "Detailhandel i alt"]

indekstype <- deta_meta$values[[var_indeks]]$text
indekstype <- indekstype[indekstype == "Mængdeindeks"]   # mængde = uden prisstigninger
# Ikke sæsonkorrigeret: vi sammenligner nov+dec med nov+dec året før,
# og vi vil netop have julens top med.

varegruppe; indekstype   # tjek: én værdi hver
stopifnot(length(varegruppe) == 1, length(indekstype) == 1)

detail <- dst_get_data(
  table = "DETA212",
  query = setNames(list(varegruppe, indekstype, "*"), c(var_gruppe, var_indeks, "Tid")),
  meta_data = deta_meta,
  lang = "da",
  parse_dst_tid = FALSE
)
detail <- as.data.frame(detail)
range(detail$TID)   # tjek: første og sidste måned

# Summen af november + december for hvert år
novdec <- detail[grepl("M11$|M12$", detail$TID), ]
novdec$aar <- as.numeric(substr(novdec$TID, 1, 4))
julehandel <- tapply(novdec$value, novdec$aar, sum)
julehandel

# Ét år pr. række, samme opbygning som "jul" i trin 32
jul_d <- data.frame(
  aar    = as.numeric(names(julehandel))[-1],
  vaekst = (julehandel[-1] / julehandel[-length(julehandel)] - 1) * 100
)
jul_d$steg <- as.numeric(jul_d$vaekst > 0)
jul_d <- rbind(jul_d, data.frame(aar = 2026, vaekst = NA, steg = NA))   # 2026 = det vi forudsiger
jul_d$dst_k3   <- indikatorer[paste0(jul_d$aar, "K3"), dst]
jul_d$vores_k3 <- indikatorer[paste0(jul_d$aar, "K3"), valgt]
rownames(jul_d) <- NULL
jul_d
table(jul_d$steg)   # hvor mange år steg / faldt detailhandlen i nov+dec?

# Forudsigelse for 2026 (logistisk, trænet på alle år til og med 2025)
d2 <- data.frame(aar = jul_d$aar, steg = jul_d$steg, x = jul_d$dst_k3)
m_2026_d <- glm(steg ~ x, data = d2[d2$aar <= 2025, ], family = binomial)
summary(m_2026_d)
predict(m_2026_d, newdata = d2[d2$aar == 2026, ], type = "response")

# Tidsbaseret test 2010-2025, samme år som for definition 1
faktisk_d <- jul_d$steg[match(test_aar, jul_d$aar)]
pred_dst_d   <- suppressWarnings(koer_test("dst_k3",   data = jul_d))
pred_vores_d <- suppressWarnings(koer_test("vores_k3", data = jul_d))

# Andel rigtige svar: definition 1 (forbrug K4) og definition 2 (detail nov+dec)
round(rbind(forbrug_DST   = colMeans(pred_dst     == faktisk),
            forbrug_vores = colMeans(pred_vores   == faktisk),
            detail_DST    = colMeans(pred_dst_d   == faktisk_d),
            detail_vores  = colMeans(pred_vores_d == faktisk_d)), 2)

# Giver de to definitioner samme ja/nej de samme år?
sammen <- merge(jul[, c("aar", "vaekst", "steg")], jul_d[, c("aar", "vaekst", "steg")],
                by = "aar", suffixes = c("_forbrug", "_detail"))
sammen <- sammen[!is.na(sammen$steg_forbrug) & !is.na(sammen$steg_detail), ]
sammen$vaekst_forbrug <- round(sammen$vaekst_forbrug, 1)
sammen$vaekst_detail  <- round(sammen$vaekst_detail, 1)
sammen
mean(sammen$steg_forbrug == sammen$steg_detail)
table(forbrug_K4 = sammen$steg_forbrug, detail_novdec = sammen$steg_detail)


# TRIN 41 (til 3.2): Samme model med IKKE sæsonkorrigeret forbrug
# Sæsonkorrektion glatter julen ud. Men vi sammenligner K4 med K4 året før,
# så det bør ikke betyde meget. Det tester vi her.

saeson_u <- nkn1_meta$values[["SÆSON"]]$text
saeson_u <- saeson_u[grepl("^Ikke", saeson_u)]
saeson_u                       # tjek: "Ikke sæsonkorrigeret"
stopifnot(length(saeson_u) == 1)

forbrug_u <- dst_get_data(
  table = "NKN1",
  query = list(TRANSAKT = transakt, PRISENHED = pris, `SÆSON` = saeson_u, Tid = "*"),
  meta_data = nkn1_meta,
  lang = "da",
  parse_dst_tid = FALSE
)
forbrug_u <- as.data.frame(forbrug_u)
forbrug_u <- forbrug_u[order(forbrug_u$TID), c("TID", "value")]
n_u <- nrow(forbrug_u)
forbrug_u$vaekst <- c(rep(NA, 4), (forbrug_u$value[5:n_u] / forbrug_u$value[1:(n_u - 4)] - 1) * 100)

# Ét år pr. række, samme opbygning som "jul" i trin 32
k4_u  <- forbrug_u[grepl("K4$", forbrug_u$TID) & !is.na(forbrug_u$vaekst), ]
jul_u <- data.frame(aar = as.numeric(substr(k4_u$TID, 1, 4)), vaekst = k4_u$vaekst)
jul_u$steg <- as.numeric(jul_u$vaekst > 0)
jul_u <- jul_u[jul_u$aar >= 2000, ]
jul_u <- rbind(jul_u, data.frame(aar = 2026, vaekst = NA, steg = NA))
jul_u$dst_k3   <- indikatorer[paste0(jul_u$aar, "K3"), dst]
jul_u$vores_k3 <- indikatorer[paste0(jul_u$aar, "K3"), valgt]
rownames(jul_u) <- NULL

# Giver de to serier samme ja/nej?
sammen_u <- data.frame(aar = jul$aar, korrigeret = jul$steg,
                       ikke_korrigeret = jul_u$steg[match(jul$aar, jul_u$aar)])
sammen_u <- sammen_u[!is.na(sammen_u$korrigeret), ]
sammen_u[sammen_u$korrigeret != sammen_u$ikke_korrigeret, ]   # år med forskelligt svar
mean(sammen_u$korrigeret == sammen_u$ikke_korrigeret)         # andel ens svar

# Forudsigelse for 2026 og tidsbaseret test (samme som trin 34 og 35)
d_u <- data.frame(aar = jul_u$aar, steg = jul_u$steg, x = jul_u$dst_k3)
m_2026_u <- glm(steg ~ x, data = d_u[d_u$aar <= 2025, ], family = binomial)
summary(m_2026_u)$coefficients
predict(m_2026_u, newdata = d_u[d_u$aar == 2026, ], type = "response")

faktisk_u <- jul_u$steg[match(test_aar, jul_u$aar)]
pred_dst_u <- suppressWarnings(koer_test("dst_k3", data = jul_u))
round(rbind(korrigeret      = colMeans(pred_dst   == faktisk),
            ikke_korrigeret = colMeans(pred_dst_u == faktisk_u)), 2)
