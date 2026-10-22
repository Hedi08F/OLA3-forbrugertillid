# OLA 3 – Opgave 5: Data Science modellen og DMI's API

# 5.1 Stationslisten hentet direkte fra API'et (bruges til dokumentationen)
# 5.2 Vind fra Århus Syd og Anholt under stormen i november 2022 og i oktober 2023
#
# Stationer: 06074 = Århus Syd, 06079 = Anholt
# Kør hele filen med Source (Ctrl+Shift+S), så kommer alt med i rigtig rækkefølge.
#
# Kilde: DMI (metObs) og egne beregninger.

library(httr)
library(jsonlite)
library(dplyr)
library(ggplot2)
library(patchwork)   # install.packages("patchwork") første gang

baseurl <- "https://opendataapi.dmi.dk/v2/metObs/collections/"


# HJÆLPEFUNKTIONER 

hent_json <- function(url) {
  print(url)
  res <- GET(url)
  if (status_code(res) != 200) {
    stop("DMI svarede ", status_code(res), ": ", content(res, type = "text", encoding = "UTF-8"))
  }
  fromJSON(content(res, type = "text", encoding = "UTF-8"), flatten = TRUE)
}

# wind_speed_past1h = middelvind sidste time (m/s)
# wind_dir_past1h   = retning vinden kommer FRA (grader, 90 = øst, 360 = nord; 0 = vindstille)
hent_obs <- function(param, station, frd, tod) {
  url <- paste0(baseurl, "observation/items?parameterId=", param, "&stationId=", station,
                "&datetime=", frd, "/", tod, "&limit=10000")
  ud <- hent_json(url)$features[, c("properties.observed", "properties.value")]
  names(ud) <- c("observed", "value")
  ud$observed <- as.POSIXct(ud$observed, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  ud
}

hent_vind <- function(station, navn, frd, tod) {
  fart <- rename(hent_obs("wind_speed_past1h", station, frd, tod), fart = value)
  retn <- rename(hent_obs("wind_dir_past1h",   station, frd, tod), retning = value)
  ud <- inner_join(fart, retn, by = "observed") %>% arrange(observed)
  # Kontrol: ingen dubletter, ingen manglende værdier, intet tabt ved sammenkoblingen
  stopifnot(!anyDuplicated(ud$observed), !anyNA(ud$fart), !anyNA(ud$retning))
  cat(navn, "– timer med fart:", nrow(fart), " med retning:", nrow(retn), " med begge:", nrow(ud), "\n")
  ud$station <- navn
  attr(ud$observed, "tzone") <- "Europe/Copenhagen"   # vis dansk tid
  ud
}

# Kompasretning ud fra grader
kompas <- function(grader) {
  c("N", "NØ", "Ø", "SØ", "S", "SV", "V", "NV")[round((grader %% 360) / 45) %% 8 + 1]
}

# Gennemsnitlig retning regnes på cirklen (gennemsnittet af 350° og 10° er 0°, ikke 180°)
retning_gns <- function(grader) {
  rad <- grader * pi / 180
  (atan2(mean(sin(rad), na.rm = TRUE), mean(cos(rad), na.rm = TRUE)) * 180 / pi) %% 360
}

# Hvor kom vinden fra? Under stormens top (de 12 timer med mest vind).
# NB: Et gennemsnit af ALLE timer giver ikke mening, når vinden drejer (fx vest -> øst i oktober),
# fordi modsatte retninger ophæver hinanden. Derfor tæller vi også timer pr. retning (se nedenfor).
opsummer <- function(vind) {
  vind %>%
    group_by(station) %>%
    summarise(
      max_vind      = max(fart, na.rm = TRUE),
      tid_max       = observed[which.max(fart)],
      retning_top12 = round(retning_gns(retning[order(-fart)][1:12])),
      .groups = "drop"
    ) %>%
    mutate(kompas_top12 = kompas(retning_top12))
}


# Antal timer pr. retning – alle timer og kun timer med kraftig vind (over 8 m/s)
timer_pr_retning <- function(vind) {
  sektor <- factor(kompas(vind$retning), levels = c("N", "NØ", "Ø", "SØ", "S", "SV", "V", "NV"))
  print(table(vind$station, sektor))
  print(table(vind$station[vind$fart > 8], sektor[vind$fart > 8]))
}


# STORMGRAF 
# Øverst: vindstyrke for begge stationer. Nederst: et bånd med vindretning,
# én række pile pr. station. Pilene peger, hvor vinden blæser HEN.

storm_plot <- function(vind, titel, dato, filnavn, hver = 4) {
  attr(vind$observed, "tzone") <- "Europe/Copenhagen"
  farver <- c("Århus Syd" = "#2C6FAC", "Anholt" = "#B22222")
  xlim   <- c(as.POSIXct(trunc(min(vind$observed), "days")), max(vind$observed))   # start ved midnat
  x_akse <- scale_x_datetime(limits = xlim, date_breaks = "1 day", date_labels = "%d. %b",
                             expand = expansion(mult = 0.01))

  top <- vind %>% group_by(station) %>% slice_max(fart, n = 1, with_ties = FALSE) %>% ungroup()
  top$tekst <- paste0(format(top$fart, decimal.mark = ","), " m/s")
  y_top <- max(15.5, max(vind$fart) * 1.15)

  # Vindstyrke
  p_vind <- ggplot(vind, aes(x = observed, y = fart, color = station)) +
    geom_hline(yintercept = 13.9, linetype = "dashed", linewidth = 0.4, color = "grey60") +
    annotate("text", x = xlim[1], y = 13.9, label = "Kuling", hjust = 0, vjust = -0.5,
             size = 3.2, color = "grey45") +
    geom_line(linewidth = 1) +
    geom_point(data = top, size = 3, shape = 21, fill = "white", stroke = 1.4) +
    geom_text(data = top, aes(label = tekst), vjust = -1, size = 3.6, fontface = "bold",
              show.legend = FALSE) +
    scale_color_manual(values = farver) +
    x_akse +
    scale_y_continuous(limits = c(0, y_top), breaks = seq(0, 30, 5), expand = c(0, 0)) +
    labs(x = NULL, y = "Vindstyrke (m/s)", color = NULL) +
    theme_minimal(base_size = 11) +
    theme(legend.position = "top", legend.justification = "left",
          legend.text = element_text(size = 11),
          legend.margin = margin(0, 0, 0, 0),
          legend.box.spacing = unit(2, "pt"),
          axis.text.x = element_blank(),
          panel.grid.minor = element_blank())

  # Vindretning
  pile <- vind[as.numeric(format(vind$observed, "%H")) %% hver == 0, ]
  pile$station <- factor(pile$station, levels = c("Århus Syd", "Anholt"))   # Anholt øverst

  p_pil <- ggplot(pile, aes(x = observed, y = station, color = station)) +
    geom_text(aes(label = "↑", angle = -(retning + 180)), size = 5.5, fontface = "bold") +
    scale_color_manual(values = farver, guide = "none") +
    x_akse +
    scale_y_discrete(expand = expansion(add = 0.7)) +
    labs(x = NULL, y = NULL, subtitle = "Vindretning – pilene peger, hvor vinden blæser hen") +
    theme_minimal(base_size = 11) +
    theme(panel.grid = element_blank(),
          panel.background = element_rect(fill = "grey96", color = NA),
          axis.text.y = element_text(face = "bold", size = 11, color = "grey20"),
          axis.text.x = element_text(size = 11),
          plot.subtitle = element_text(size = 10, color = "grey35"))

  p <- (p_vind / p_pil) +
    plot_layout(heights = c(3.6, 1)) +
    plot_annotation(
      title    = titel,
      subtitle = dato,
      caption  = "Kilde: DMI (metObs, timemiddel, dansk tid) og egne beregninger",
      theme    = theme(plot.title    = element_text(face = "bold", size = 15),
                       plot.subtitle = element_text(size = 11, color = "grey40", margin = margin(t = 2, b = 4)),
                       plot.caption  = element_text(size = 9, color = "grey50"),
                       plot.margin   = margin(10, 15, 8, 10)))

  ggsave(filnavn, p, width = 11, height = 7, dpi = 200, bg = "white")
  p
}


# VINDROSE 
# Hvor mange timer vinden kom fra hver retning, farvet efter styrke.
# drop = FALSE beholder alle 8 retninger, også tomme, så N altid står øverst og Ø til højre.

vindrose <- function(vind, titel, dato) {
  vind$sektor <- factor(kompas(vind$retning), levels = c("N", "NØ", "Ø", "SØ", "S", "SV", "V", "NV"))
  vind$styrke <- cut(vind$fart, breaks = c(0, 5, 10, 15, Inf),
                     labels = c("0–5", "5–10", "10–15", "over 15"), right = FALSE)
  ggplot(vind, aes(x = sektor, fill = styrke)) +
    geom_bar(width = 1, color = "white") +
    coord_polar(start = -pi / 8) +
    facet_wrap(~station) +
    scale_x_discrete(drop = FALSE) +
    scale_fill_brewer(palette = "Blues", drop = FALSE) +
    labs(title = titel, subtitle = dato, x = NULL, y = "Antal timer", fill = "Vind (m/s)",
         caption = "Kilde: DMI (metObs, timemiddel) og egne beregninger") +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold", size = 15),
          plot.subtitle = element_text(size = 11, color = "grey40"),
          plot.caption = element_text(size = 9, color = "grey50"),
          strip.text = element_text(face = "bold", size = 12),
          axis.text.x = element_text(face = "bold", size = 11))
}


# 5.1 STATIONSLISTEN 
# Samme tabel som i dokumentationen, men hentet fra API'et selv.

st <- hent_json(paste0(baseurl, "station/items?limit=10000"))$features
names(st)   # tjek kolonnenavnene, fx properties.stationId og properties.name

stationer <- st %>%
  select(any_of(c(stationId = "properties.stationId", navn = "properties.name",
                  type = "properties.type", status = "properties.status"))) %>%
  distinct(stationId, .keep_all = TRUE) %>%
  arrange(stationId)

nrow(stationer)
stationer[stationer$stationId %in% c("06074", "06079"), ]   # tjek: vores to stationer
# NB: En station kan have flere navne i historikken (fx Anholt Havn / Anholt Fyr),
# så vi søger på stationId og ikke på navnet.


# 5.2a STORMEN I NOVEMBER 2022 

nov22 <- rbind(hent_vind("06074", "Århus Syd", "2022-11-14T00:00:00Z", "2022-11-21T00:00:00Z"),
               hent_vind("06079", "Anholt",     "2022-11-14T00:00:00Z", "2022-11-21T00:00:00Z"))

opsummer(nov22)           # top og retning under toppen (dansk tid)
timer_pr_retning(nov22)   # hvor kom vinden fra?
vindrose(nov22, "Vinden kom mest fra øst og sydøst",
         "Århus Syd og Anholt · 14.–21. november 2022")

storm_plot(nov22,
  titel   = "Østenvinden ramte Anholt – Århus Syd slap med frisk vind",
  dato    = "Århus Syd og Anholt · 14.–21. november 2022",
  filnavn = "vind_nov2022.png")


# 5.2b STORMEN I OKTOBER 2023 
# Stormfloden 20.–21. oktober 2023 (stormen Babet) – et par dage før og efter

okt23 <- rbind(hent_vind("06074", "Århus Syd", "2023-10-17T00:00:00Z", "2023-10-24T00:00:00Z"),
               hent_vind("06079", "Anholt",     "2023-10-17T00:00:00Z", "2023-10-24T00:00:00Z"))

opsummer(okt23)
timer_pr_retning(okt23)
vindrose(okt23, "Østenvinden dominerede – og bragte den hårdeste vind",
         "Århus Syd og Anholt · 17.–24. oktober 2023")

storm_plot(okt23,
  titel   = "Østenvinden piskede Anholt op i kuling",
  dato    = "Århus Syd og Anholt · 17.–24. oktober 2023",
  filnavn = "vind_okt2023.png")
