# OPGAVE 5 – DMI's API (vind i Aarhus og Anholt)
#
# 5.2: Hvilken retning kom vinden fra under stormen i november 2022?
#      Hvordan viser vi retningen? Samme graf (bedre) for stormen i oktober 2023.
# Vi bruger timeværdier (middel over den foregående time), ligesom grafen i opgaven.
#
# Kilde: DMI, metObs API (wind_speed_past1h, wind_dir_past1h) og egne beregninger.

# TRIN 1: Pakker
library(httr)      # sender GET-kald til API'et
library(jsonlite)  # laver JSON om til R-objekter
library(ggplot2)   # grafer

# TRIN 2: Base-URL (ingen API-nøgle siden 2. dec. 2025)
base_url <- "https://opendataapi.dmi.dk/v2/metObs"

# Stationer fundet i stationstabellen (collections/station)
stationer <- c("Århus Syd" = "06074", "Anholt Havn" = "06079")   # Århus Syd som i videoen

# Parametre: timemiddel for vindhastighed og vindretning
par_fart  <- "wind_speed_past1h"
par_retn  <- "wind_dir_past1h"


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
  # Tjek: rammer vi grænsen på 10.000, mangler der måske data
  if (nrow(p) >= 10000) warning("Grænsen på 10.000 er nået for ", station, " / ", parameter)
  data.frame(tid       = as.POSIXct(p$observed, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"),
             vaerdi    = p$value,
             parameter = parameter,
             station   = names(stationer)[stationer == station])
}


# TRIN 4: Hent fart og retning for begge stationer og sæt dem sammen
hent_storm <- function(fra, til) {
  ud <- NULL
  for (s in stationer) {
    for (par in c(par_fart, par_retn)) {
      ud <- rbind(ud, hent_dmi(s, par, fra, til))
    }
  }
  fart <- subset(ud, parameter == par_fart)[, c("station", "tid", "vaerdi")]
  retn <- subset(ud, parameter == par_retn)[, c("station", "tid", "vaerdi")]
  names(fart)[3] <- "fart"
  names(retn)[3] <- "retning"
  d <- merge(fart, retn, by = c("station", "tid"))
  # Tjek: forsvinder der målinger, fordi kun fart eller kun retning findes?
  cat("Timer med fart:", nrow(fart), " med retning:", nrow(retn), " med begge:", nrow(d), "\n")
  stopifnot(!anyDuplicated(d[c("station", "tid")]))   # ingen dubletter
  stopifnot(!anyNA(d[c("fart", "retning")]))          # ingen manglende værdier
  d[order(d$station, d$tid), ]
}

nov <- hent_storm("2022-11-14T00:00:00Z", "2022-11-21T00:00:00Z")   # samme periode som opgavens graf
okt <- hent_storm("2023-10-17T00:00:00Z", "2023-10-23T00:00:00Z")   # stormen Babet + dagene omkring


# TRIN 5: Kontrol af data
# Ingen dubletter (skal give FALSE)
any(duplicated(nov[, c("station", "tid")]))
any(duplicated(okt[, c("station", "tid")]))
# Afstand mellem målinger i minutter (skal være 60)
table(unlist(tapply(nov$tid, nov$station, function(x) diff(sort(as.numeric(x))) / 60)))
table(unlist(tapply(okt$tid, okt$station, function(x) diff(sort(as.numeric(x))) / 60)))
# Antal timer pr. station (nov: 7 døgn = 169 med begge ender, okt: 6 døgn = 145)
table(nov$station)
table(okt$station)


# TRIN 6: Retning som kompasord (vinden kommer FRA denne retning)
kompas <- function(grader) {
  navne <- c("N", "NØ", "Ø", "SØ", "S", "SV", "V", "NV")
  ud <- navne[(round(grader / 45) %% 8) + 1]
  ud[grader == 0] <- NA            # 0 grader = vindstille ifølge DMI, ikke nord
  factor(ud, levels = navne)
}
nov$kompas <- kompas(nov$retning)
okt$kompas <- kompas(okt$retning)


# TRIN 7: Svar på "hvilken retning?" – antal timer fra hver retning
# Alle timer, og kun timer med kraftig vind (over 8 m/s, samme grænse for begge storme)
table(nov$station, nov$kompas)
table(nov$station[nov$fart > 8], nov$kompas[nov$fart > 8])
table(okt$station, okt$kompas)
table(okt$station[okt$fart > 8], okt$kompas[okt$fart > 8])

# Højeste timemiddel pr. station og hvornår
top_nov <- do.call(rbind, lapply(split(nov, nov$station), function(x) x[which.max(x$fart), ]))
top_okt <- do.call(rbind, lapply(split(okt, okt$station), function(x) x[which.max(x$fart), ]))
top_nov[, c("station", "tid", "fart", "kompas")]
top_okt[, c("station", "tid", "fart", "kompas")]


# TRIN 8: Graf A – vindhastighed (samme graf som i opgaven, men bedre)
farver <- c("Århus Syd" = "steelblue", "Anholt Havn" = "firebrick")

graf_fart <- function(d, titel) {
  top <- do.call(rbind, lapply(split(d, d$station), function(x) x[which.max(x$fart), ]))
  top$tekst <- paste0(top$station, ": max ", format(top$fart, decimal.mark = ","), " m/s, ",
                      format(top$tid, "%d.%m. kl. %H"), " (UTC)")
  ggplot(d, aes(x = tid, y = fart, colour = station)) +
    geom_line(linewidth = 0.8) +
    geom_vline(data = top, aes(xintercept = tid, colour = station),   # stiplet linje ved toppen
               linetype = "dashed", show.legend = FALSE) +
    geom_point(data = top, size = 2.5, show.legend = FALSE) +
    geom_text(data = top, aes(x = min(d$tid), y = c(19, 17.5), label = tekst),
              hjust = 0, size = 3.2, show.legend = FALSE) +
    scale_colour_manual(values = farver, name = NULL) +
    coord_cartesian(ylim = c(0, 20)) +                                # samme y-akse i begge storme
    labs(title = titel, x = NULL, y = "Vindhastighed (m/s, timemiddel)",
         caption = "Kilde: DMI, metObs API (wind_speed_past1h). Tid i UTC.") +
    theme_minimal() +
    theme(legend.position = "top")
}


# TRIN 9: Graf B – vindretning (hvor vinden kommer FRA), én prik pr. time
# Retningen vises på sin egen akse, så den kan aflæses præcist.
graf_retning <- function(d, titel) {
  d <- d[d$retning > 0, ]                                         # 0 = vindstille
  ggplot(d, aes(x = tid, y = retning, colour = station)) +
    annotate("rect", xmin = min(d$tid), xmax = max(d$tid),           # østlig vind (NØ–SØ)
             ymin = 45, ymax = 135,
             alpha = 0.12, fill = "orange") +
    geom_point(size = 1.2) +
    scale_y_continuous(breaks = c(0, 90, 180, 270, 360),
                       labels = c("N", "Ø", "S", "V", "N"), limits = c(0, 360)) +
    scale_colour_manual(values = farver, name = NULL) +
    facet_wrap(~ station, ncol = 1) +
    labs(title = titel,
         subtitle = "Retningen vinden kommer FRA. Orange felt = østenvind (NØ–SØ)",
         x = NULL, y = "Vindretning",
         caption = "Kilde: DMI, metObs API (wind_dir_past1h). Tid i UTC.") +
    theme_minimal() +
    theme(legend.position = "none")
}

# TRIN 10: Samlet graf – fart OG retning i én graf (til rapport og slides)
# Linjen er orange, når vinden kommer fra øst (NØ–SØ), og grå ellers.
# Bogstaverne øverst viser retningen hver 6. time.
graf_samlet <- function(d, titel) {
  d <- d[order(d$station, d$tid), ]
  # samme inddeling som kompasbogstaverne og tabellerne i trin 7
  d$gruppe <- ifelse(d$kompas %in% c("NØ", "Ø", "SØ"), "Fra øst (NØ–SØ)", "Andre retninger")
  # ét linjestykke pr. time, farvet efter retningen i starten af stykket
  stk <- do.call(rbind, lapply(split(d, d$station), function(x) {
    n <- nrow(x)
    data.frame(station = x$station[-n], tid = x$tid[-n], tid2 = x$tid[-1],
               fart = x$fart[-n], fart2 = x$fart[-1], gruppe = x$gruppe[-n])
  }))
  # forbind kun timer, der følger lige efter hinanden (ingen linje hen over huller)
  stk <- stk[as.numeric(difftime(stk$tid2, stk$tid, units = "hours")) == 1, ]
  top <- do.call(rbind, lapply(split(d, d$station), function(x) x[which.max(x$fart), ]))
  top$tekst <- paste0("Max ", format(top$fart, decimal.mark = ","), " m/s\n",
                      format(top$tid, "%d.%m. kl. %H"), " UTC")
  bogst <- d[as.numeric(format(d$tid, "%H")) %% 6 == 0 & !is.na(d$kompas), ]
  ggplot() +
    geom_segment(data = stk, aes(x = tid, xend = tid2, y = fart, yend = fart2, colour = gruppe),
                 linewidth = 1.1) +
    geom_point(data = top, aes(x = tid, y = fart), size = 2.5) +
    geom_text(data = top, aes(x = tid, y = ifelse(fart + 1 > 16, fart - 4, fart + 1), label = tekst), # over toppen (under, hvis toppen er høj)
              hjust = -0.05, vjust = 0, size = 3.2, lineheight = 0.9) +
    geom_text(data = bogst, aes(x = tid, y = 22.5, label = kompas), size = 2.8, colour = "grey30") +
    scale_colour_manual(values = c("Fra øst (NØ–SØ)" = "darkorange", "Andre retninger" = "grey60"),
                        breaks = c("Fra øst (NØ–SØ)", "Andre retninger"),
                        name = "Vinden kommer:") +
    coord_cartesian(ylim = c(0, 23.5)) +
    facet_wrap(~ station, ncol = 1) +
    labs(title = titel,
         subtitle = "Linje = vindhastighed (timemiddel). Bogstaver øverst = hvor vinden kommer fra (hver 6. time)",
         x = NULL, y = "Vindhastighed (m/s)",
         caption = "Kilde: DMI, metObs API (wind_speed_past1h, wind_dir_past1h). Tid i UTC.") +
    theme_minimal() +
    theme(legend.position = "top", strip.text = element_text(face = "bold", hjust = 0))
}

# Ekstra (ikke i rapporten): hastighed og retning hver for sig
graf_fart(nov, "Vindhastighed under stormen 14.–21. november 2022")
graf_retning(nov, "Vindretning under stormen 14.–21. november 2022")
graf_fart(okt, "Vindhastighed under stormen Babet, 17.–23. oktober 2023")
graf_retning(okt, "Vindretning under stormen Babet, 17.–23. oktober 2023")

# FIGUR 20 og 21 (rapport): de samlede grafer – køres til sidst, så de står øverst i Plots
graf_samlet(nov, "November 2022: Kraftig østenvind på Anholt")                    # Figur 20
graf_samlet(okt, "Stormen Babet, oktober 2023: Vinden drejede fra vest til øst")  # Figur 21
