# OLA3 – Ekstra validering til Opgave 3: indikatorvalg UDEN test-year leakage
# Kør dit eksisterende OLA3-script FØRST, så indikatorer, forbrug og jul eksisterer.
# Dette er et NYT følsomhedstjek, ikke en erstatning for jeres oprindelige 100 %.
# VIGTIGT: Her vælges den bedste FEM-spørgsmålsindikator i hvert træningsvindue.
# Det er en fast, gennemsigtig udvælgelsesregel; den er ikke helt identisk med
# jeres oprindelige fremgangsmåde (bedste 6 spørgsmål efterfulgt af fravalg af F13).
# Nutidige/reviderede NKN1-vintages benyttes stadig: reel realtime-test kræver historiske vintages.

stopifnot(exists('indikatorer'), exists('forbrug'), exists('jul'))
stopifnot(all(c('aar','steg') %in% names(jul)))
stopifnot(all(c('TID','vaekst') %in% names(forbrug)))

# Kandidater: PRÆCIS fem spørgsmål, navne som '3-5-7-9-10'.
antal_valgte_spoergsmaal <- function(nm) lengths(strsplit(nm, '-', fixed=TRUE))
fem_navn <- colnames(indikatorer)[antal_valgte_spoergsmaal(colnames(indikatorer)) == 5]
stopifnot(length(fem_navn) == choose(11, 5))

# Udvælg på historisk realvækst, uden data fra testår eller senere år.
vaelg_indikator_for_aar <- function(test_aar) {
  tilladte_kvartaler <- rownames(indikatorer)[
    as.integer(substr(rownames(indikatorer), 1, 4)) < test_aar
  ]
  paaforbrug <- match(tilladte_kvartaler, forbrug$TID)
  behold <- !is.na(paaforbrug) & !is.na(forbrug$vaekst[paaforbrug])
  qs <- tilladte_kvartaler[behold]
  yy <- forbrug$vaekst[paaforbrug[behold]]
  xx <- indikatorer[qs, fem_navn, drop=FALSE]
  stopifnot(length(yy)>20, !anyNA(xx), !anyNA(yy))
  # R² i simpel regression med konstantled er cor(X, Y)^2.
  rsq <- as.numeric(cor(xx, yy)^2)
  fem_navn[which.max(rsq)]
}

# For hvert testår: vælg indikator med historiske data, træn kun med
# julehandelsår før teståret, og test på årets Q3-indikator.
# Ingen oplysninger fra testårets Q4 eller senere anvendes til valg/træning.
test_aar_ny <- 2010:2025
ny_resultat <- lapply(test_aar_ny, function(a) {
  valg_a <- vaelg_indikator_for_aar(a)
  train <- jul[!is.na(jul$steg) & jul$aar < a, , drop=FALSE]
  test  <- jul[!is.na(jul$steg) & jul$aar == a, , drop=FALSE]
  stopifnot(nrow(train)>5, nrow(test)==1)
  train_q3 <- paste0(train$aar, 'K3')
  test_q3 <- paste0(a, 'K3')
  stopifnot(all(train_q3 %in% rownames(indikatorer)), test_q3 %in% rownames(indikatorer))
  dtrain <- data.frame(steg=train$steg, x=as.numeric(indikatorer[train_q3,valg_a]))
  dtest  <- data.frame(x=as.numeric(indikatorer[test_q3,valg_a]))
  fit <- suppressWarnings(glm(steg ~ x, data=dtrain, family=binomial()))
  prob <- as.numeric(predict(fit, newdata=dtest, type='response'))
  # Baseline beregnes også udelukkende fra træningsårene.
  baseline <- as.integer(mean(train$steg) >= 0.5)
  data.frame(aar=a, indikator=valg_a, faktisk=test$steg,
             p_ja=prob, forudsagt=as.integer(prob>=0.5), baseline=baseline)
})
ny_resultat <- do.call(rbind, ny_resultat)
ny_resultat$korrekt <- ny_resultat$forudsagt == ny_resultat$faktisk
ny_resultat$baseline_korrekt <- ny_resultat$baseline == ny_resultat$faktisk

print(ny_resultat, row.names=FALSE)
cat('\nNested walk-forward accuracy:',round(100*mean(ny_resultat$korrekt),1),'%\n')
cat('Rolling baseline accuracy:',round(100*mean(ny_resultat$baseline_korrekt),1),'%\n')
cat('Antal korrekte:',sum(ny_resultat$korrekt),'af',nrow(ny_resultat),'\n')
cat('Hvor tit blev samme indikator valgt?\n')
print(sort(table(ny_resultat$indikator), decreasing=TRUE))
cat('Confusion matrix:\n')
print(table(faktisk=ny_resultat$faktisk, forudsagt=ny_resultat$forudsagt))

# OBS: Hvis du vil teste PRÆCIS jeres oprindelige regel (bedst af 2.047,
# derefter begrundet simplificering til 5), skal denne regel skrives som en
# deterministisk funktion og anvendes ens i hvert år – før resultaterne ses.
