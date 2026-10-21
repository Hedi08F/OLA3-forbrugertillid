# OPGAVE 5 – DMI's API (vind i Aarhus og Anholt)

# TRIN 1: Pakker
library(httr)      # sender GET-kald til API'et
library(jsonlite)  # laver JSON om til R-objekter
library(ggplot2)   # grafer

# TRIN 2: Base-URL (ingen API-nøgle siden 2. dec. 2025)
base_url <- "https://opendataapi.dmi.dk/v2/metObs"

# Stationer fundet i stationstabellen (collections/station)
stationer <- c("Århus Syd" = "06074", "Anholt Havn" = "06079")   # Århus Syd som i videoen

# TRIN 3: Funktion der henter én parameter for én station i en periode
hent_dmi <- function(station, parameter, fra, til) {
  res <- GET(paste0(base_url, "/collections/observation/items"),
             query = list(stationId   = station,
                          parameterId = parameter,
                          datetime    = paste0(fra, "/", til),
                          limit       = 10000))
  stop_for_status(res)                                   # stop hvis fejl
  j <- fromJSON(content(res, as = "text", encoding = "UTF-8"))
  if (length(j$features) == 0) return(NULL)              # ingen data
  p <- j$features$properties
  # Tjek: rammer vi grænsen på 10.000, mangler der måske data (så skal perioden deles op)
  if (nrow(p) >= 10000) warning("Grænsen på 10.000 er nået for ", station, " / ", parameter)
  data.frame(tid       = as.POSIXct(p$observed, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"),
             vaerdi    = p$value,
             parameter = parameter,
             station   = names(stationer)[stationer == station])
}

# TRIN 4: Hent vindhastighed og vindretning for begge stationer
hent_storm <- function(fra, til) {
  ud <- NULL
  for (s in stationer) {
    for (par in c("wind_speed", "wind_dir")) {
      ud <- rbind(ud, hent_dmi(s, par, fra, til))
    }
  }
  # lav bred tabel: én række pr. station og tidspunkt
  fart <- subset(ud, parameter == "wind_speed")[, c("station", "tid", "vaerdi")]
  retn <- subset(ud, parameter == "wind_dir")[,   c("station", "tid", "vaerdi")]
  names(fart)[3] <- "fart"
  names(retn)[3] <- "retning"
  d <- merge(fart, retn, by = c("station", "tid"))
  # Tjek: hvor mange målinger forsvinder, fordi kun fart eller kun retning findes?
  cat("Målinger med fart:", nrow(fart), " med retning:", nrow(retn),
      " med begge:", nrow(d), "\n")
  d[order(d$station, d$tid), ]
}

# TRIN 5: Find stormen i november 2022 (hele måneden, så vi ser toppen)
nov22 <- hent_storm("2022-11-01T00:00:00Z", "2022-12-01T00:00:00Z")
nov22$dag <- as.Date(nov22$tid)
top_nov <- aggregate(fart ~ station + dag, data = nov22, FUN = max)
top_nov[order(-top_nov$fart), ][1:10, ]   # dagene med mest vind

# TRIN 6: Hent stormen i oktober 2023 (stormfloden 19.–22. oktober)
okt23 <- hent_storm("2023-10-19T00:00:00Z", "2023-10-22T00:00:00Z")

# TRIN 7: Retning som kompasord (vinden kommer FRA denne retning)
kompas <- function(grader) {
  navne <- c("N", "NØ", "Ø", "SØ", "S", "SV", "V", "NV")
  ud <- navne[(round(grader / 45) %% 8) + 1]
  ud[grader == 0] <- NA            # 0 grader = vindstille ifølge DMI, ikke nord
  ud
}
okt23$kompas <- factor(kompas(okt23$retning),
                       levels = c("N", "NØ", "Ø", "SØ", "S", "SV", "V", "NV"))

# Hvor ofte kom vinden fra hver retning, når det blæste kraftigt (over 10 m/s)?
table(okt23$station[okt23$fart > 10], okt23$kompas[okt23$fart > 10])

# TRIN 8: Graf – vindhastighed med pile for retningen (én pil pr. time)
graf_storm <- function(d, titel) {
  pile <- d[format(d$tid, "%M") == "00", ]                 # kun hele timer
  # pilen peger dertil vinden blæser hen (derfor + 180 grader)
  vinkel <- (pile$retning + 180) * pi / 180
  pile$dx <- sin(vinkel) * 3600 * 2                        # længde i sekunder (x-akse)
  pile$dy <- cos(vinkel) * 2                               # længde i m/s (y-akse)
  # Højeste middelvind for hver station (til den stiplede linje og teksten)
  top <- do.call(rbind, lapply(split(d, d$station), function(x) x[which.max(x$fart), ]))
  top$tekst <- paste0("Max ", format(round(top$fart, 1), decimal.mark = ","), " m/s\n",
                      format(top$tid, "%d.%m. kl. %H:%M"), " (UTC)")
  # teksten står til venstre for linjen, hvis toppen ligger tæt på grafens højre kant
  slut <- max(d$tid); start <- min(d$tid)
  top$hjust <- ifelse(top$tid > start + 0.75 * (slut - start), 1.05, -0.05)
  ggplot(d, aes(x = tid, y = fart)) +
    geom_line(colour = "grey50") +
    geom_vline(data = top, aes(xintercept = tid),              # stiplet linje ved toppen
               linetype = "dashed", colour = "darkgreen") +
    geom_text(data = top, aes(x = tid, y = 20, label = tekst, hjust = hjust), # værdi og tidspunkt
              vjust = 1, size = 3.2, colour = "darkgreen") +
    geom_segment(data = pile,
                 aes(xend = tid + dx, yend = fart + dy, colour = fart),
                 arrow = arrow(length = unit(0.12, "cm"))) +
    scale_colour_gradient(low = "steelblue", high = "red", name = "m/s",
                          limits = c(0, 18),
                          oob = scales::squish) +          # samme farveskala; over 18 bliver rød
    coord_cartesian(ylim = c(0, 21)) +                      # samme y-akse uden at slette data
    facet_wrap(~ station, ncol = 1) +
    labs(title = titel,
         subtitle = "Linje = vindhastighed (10 min.). Pil = hvor vinden blæser hen (én pr. time)",
         x = NULL, y = "Vindhastighed (m/s)",
         caption = "Kilde: DMI, metObs API (wind_speed, wind_dir)") +
    theme_minimal()
}

graf_storm(okt23, "Stormen 19.–22. oktober 2023: Århus Syd og Anholt Havn")

# TRIN 9: Samme graf og tabel for november 2022 – samme periode som grafen i opgaven (14.–21. nov.)
nov_storm <- subset(nov22, tid >= as.POSIXct("2022-11-14", tz = "UTC") &
                           tid <  as.POSIXct("2022-11-21", tz = "UTC"))
nov_storm$kompas <- factor(kompas(nov_storm$retning),
                           levels = c("N", "NØ", "Ø", "SØ", "S", "SV", "V", "NV"))

# Højeste middelvind pr. station i perioden
aggregate(fart ~ station, data = nov_storm, FUN = max)

# Retning i hele perioden og når det blæste over 8 m/s
table(nov_storm$station, nov_storm$kompas)
table(nov_storm$station[nov_storm$fart > 8], nov_storm$kompas[nov_storm$fart > 8])

graf_storm(nov_storm, "Stormen 14.–21. november 2022: Århus Syd og Anholt Havn")   # Figur 20

# TRIN 10: Kontrol af data
# Dubletter: samme station og tidspunkt to gange? (skal give FALSE)
any(duplicated(nov22[, c("station", "tid")]))
any(duplicated(okt23[, c("station", "tid")]))
# Afstand mellem målinger i minutter (skal næsten kun være 10)
table(unlist(tapply(nov22$tid, nov22$station, function(x) diff(sort(as.numeric(x))) / 60)))
# Første og sidste måling pr. station (passer perioden?)
aggregate(tid ~ station, data = nov22, FUN = range)
aggregate(tid ~ station, data = okt23, FUN = range)
# Figur 21 = grafen for oktober 2023 i TRIN 8
