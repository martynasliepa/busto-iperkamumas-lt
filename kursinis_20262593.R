# Kursinis projektas: busto iperkamumas Lietuvoje 2007-2026
# duomenys atsisiusti 2026-12-01/02

library(readxl)
library(tidyverse)
library(forecast)
library(tseries)
library(strucchange)

dir.create("data", showWarnings = FALSE)
dir.create("grafikai", showWarnings = FALSE)
dir.create("rezultatai", showWarnings = FALSE)

tema <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"),
        plot.caption = element_text(colour = "grey40", hjust = 0))

# 1. Duomenys ====

# 1.1. NT kainu indeksas (Eurostat)
url_hpi <- "https://ec.europa.eu/eurostat/api/dissemination/sdmx/2.1/data/prc_hpi_q/Q.TOTAL.I15_Q.LT?format=SDMX-CSV"
if (!file.exists("data/hpi_raw.csv")) {
  read.csv(url_hpi) |> write.csv("data/hpi_raw.csv", row.names = FALSE)
}
hpi_raw <- read.csv("data/hpi_raw.csv")

# 1.2. SVKI (Eurostat)
url_svki <- "https://ec.europa.eu/eurostat/api/dissemination/sdmx/3.0/data/dataflow/ESTAT/prc_hicp_minr/1.0/*.*.*.*?c%5Bfreq%5D=M&c%5Bunit%5D=I15&c%5Bcoicop18%5D=TOTAL&c%5Bgeo%5D=LT&format=csvdata&formatVersion=1.0"
if (!file.exists("data/svki_raw.csv")) {
  read.csv(url_svki) |> write.csv("data/svki_raw.csv", row.names = FALSE)
}
svki_raw <- read.csv("data/svki_raw.csv")

# 1.3. Neto DU (VDA), is https://osp.stat.gov.lt/statistiniu-rodikliu-analize?indicator=S3R0050
du_raw <- read.csv("data/du_neto_raw.csv", fileEncoding = "UTF-8")
names(du_raw) <- c("laikotarpis", "rodiklis", "teritorija", "tipas",
                   "lytis", "sektorius", "vienetai", "reiksme")

# 1.4. USD/EUR kursas (ECB)
url_kursas <- "https://data-api.ecb.europa.eu/service/data/EXR/M.USD.EUR.SP00.A?format=csvdata"
if (!file.exists("data/kursas_raw.csv")) {
  read.csv(url_kursas) |> write.csv("data/kursas_raw.csv", row.names = FALSE)
}
kursas_raw <- read.csv("data/kursas_raw.csv")

# 1.5. aukso ir naftos kainos (Pasaulio bankas)
wb_raw <- read_excel("data/aukso_kursas.xlsx", sheet = "Monthly Prices", skip = 4)
wb_raw <- wb_raw[-1, ]
names(wb_raw)[1] <- "laikotarpis"

zal <- wb_raw[, c("laikotarpis", "Crude oil, Brent", "Gold")]
names(zal) <- c("laikotarpis", "brent_usd", "auksas_usd")
zal$brent_usd  <- as.numeric(zal$brent_usd)
zal$auksas_usd <- as.numeric(zal$auksas_usd)

# 2. Duomenu paruosimas ====

# 2.1. HPI
hpi <- data.frame(
  ketvirtis = sub("-Q", "K", hpi_raw$TIME_PERIOD),
  hpi       = hpi_raw$OBS_VALUE
)

# 2.2. neto DU
du <- du_raw[du_raw$teritorija == "Lietuvos Respublika" &
               grepl("be individuali", du_raw$sektorius),
             c("laikotarpis", "reiksme")]
names(du) <- c("ketvirtis", "du_neto")

# 2.3. menesiniai -> ketvirtiniai
i_ketvirti <- function(metai, menuo) {
  paste0(metai, "K", (menuo - 1) %/% 3 + 1)
}

svki_raw$ketvirtis <- i_ketvirti(substr(svki_raw$TIME_PERIOD, 1, 4),
                                 as.integer(substr(svki_raw$TIME_PERIOD, 6, 7)))
svki <- aggregate(OBS_VALUE ~ ketvirtis, data = svki_raw, FUN = mean)
names(svki) <- c("ketvirtis", "svki")

kursas_raw$ketvirtis <- i_ketvirti(substr(kursas_raw$TIME_PERIOD, 1, 4),
                                   as.integer(substr(kursas_raw$TIME_PERIOD, 6, 7)))
kursas <- aggregate(OBS_VALUE ~ ketvirtis, data = kursas_raw, FUN = mean)
names(kursas) <- c("ketvirtis", "usd_uz_eur")

zal$ketvirtis <- i_ketvirti(substr(zal$laikotarpis, 1, 4),
                            as.integer(substr(zal$laikotarpis, 6, 7)))
zal_k <- aggregate(cbind(brent_usd, auksas_usd) ~ ketvirtis, data = zal, FUN = mean)

# 2.4. sujungimas
duom <- hpi |>
  merge(du,     by = "ketvirtis") |>
  merge(svki,   by = "ketvirtis") |>
  merge(kursas, by = "ketvirtis") |>
  merge(zal_k,  by = "ketvirtis")

stopifnot(nrow(duom) == 78)

# 2.5. auksas ir nafta eurais
duom$auksas_eur_g <- duom$auksas_usd / duom$usd_uz_eur / 31.1035  # uncija -> gramai
duom$brent_eur    <- duom$brent_usd  / duom$usd_uz_eur

# 2.6. indeksai (2015=100) ir rodikliai
duom$metai <- as.integer(substr(duom$ketvirtis, 1, 4))
duom$data  <- as.Date(paste(duom$metai,
                            (as.integer(substr(duom$ketvirtis, 6, 6)) - 1) * 3 + 1,
                            1, sep = "-"))

i_indeksa <- function(x) {
  x / mean(x[duom$metai == 2015]) * 100
}

duom$du_i     <- i_indeksa(duom$du_neto)
duom$auksas_i <- i_indeksa(duom$auksas_eur_g)
duom$brent_i  <- i_indeksa(duom$brent_eur)

duom$hpi_realus  <- duom$hpi / duom$svki     * 100
duom$iperkamumas <- duom$hpi / duom$du_i     * 100
duom$hpi_auksu   <- duom$hpi / duom$auksas_i * 100
duom$hpi_nafta   <- duom$hpi / duom$brent_i  * 100

write.csv(duom, "data/duomenys_ketvirtiniai.csv", row.names = FALSE)

# 3. Aprasomoji analize ====

# 3.1. rodikliu grafikas
ilgas <- duom |>
  select(data, iperkamumas, hpi_realus, hpi_auksu, hpi_nafta) |>
  pivot_longer(-data, names_to = "rodiklis", values_to = "reiksme") |>
  mutate(rodiklis = factor(rodiklis,
                           levels = c("iperkamumas", "hpi_realus", "hpi_auksu", "hpi_nafta"),
                           labels = c("Atlyginimais (įperkamumas)", "Realiai (pagal SVKI)",
                                      "Auksu", "Brent nafta")))

ggplot(ilgas, aes(x = data, y = reiksme)) +
  geom_hline(yintercept = 100, linetype = "dashed", colour = "grey60") +
  geom_line(colour = "#257de0", linewidth = 0.8) +
  facet_wrap(~ rodiklis, ncol = 2, scales = "free_y") +
  labs(title = "Būsto kaina, išreikšta skirtingais matais, 2007–2026 m.",
       subtitle = "Indeksas, 2015 = 100; virš 100 – brangiau nei 2015 m.",
       x = NULL, y = "Indeksas, 2015 = 100",
       caption = "Šaltinis: Eurostat, VDA, ECB, Pasaulio bankas; autoriaus skaičiavimai") +
  tema
ggsave("grafikai/1_rodikliai.png", width = 9, height = 6, dpi = 300)

# 3.2. iperkamumo grafikas
ggplot(duom, aes(x = data, y = iperkamumas)) +
  geom_hline(yintercept = 100, linetype = "dashed", colour = "grey60") +
  geom_vline(xintercept = as.Date("2019-01-01"), linetype = "dotted", colour = "grey40") +
  geom_line(colour = "#257de0", linewidth = 0.9) +
  labs(title = "Būsto įperkamumo indeksas, 2007–2026 m.",
       subtitle = "Kiek mėnesio atlyginimų reikia būstui, palyginti su 2015 m. (daugiau = sunkiau įsigyti)",
       x = NULL, y = "Indeksas, 2015 = 100",
       caption = "Šaltinis: Eurostat (prc_hpi_q), VDA; autoriaus skaičiavimai") +
  tema
ggsave("grafikai/2_iperkamumas.png", width = 9, height = 5, dpi = 300)

# 3.3. aprasomoji statistika
pavadinimai <- tibble(
  kintamasis = c("du_neto", "auksas_eur_g", "brent_eur", "hpi", "svki",
                 "hpi_realus", "iperkamumas", "hpi_auksu", "hpi_nafta"),
  pavadinimas = c("Neto darbo užmokestis", "Aukso kaina", "Brent naftos kaina",
                  "Būsto kainų indeksas", "SVKI",
                  "Reali būsto kaina", "Įperkamumo indeksas",
                  "Būsto kaina auksu", "Būsto kaina nafta"),
  vienetai = c("€/mėn.", "€/g", "€/bbl", rep("2015 = 100", 6))
)

apr <- duom |>
  select(all_of(pavadinimai$kintamasis)) |>
  pivot_longer(everything(), names_to = "kintamasis", values_to = "reiksme") |>
  group_by(kintamasis) |>
  summarise(n        = n(),
            vidurkis = mean(reiksme),
            mediana  = median(reiksme),
            st_nuokr = sd(reiksme),
            min      = min(reiksme),
            max      = max(reiksme))

apr <- pavadinimai |>
  left_join(apr, by = "kintamasis") |>
  mutate(var_koef = st_nuokr / vidurkis) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

print(apr)
write.csv(apr, "rezultatai/aprasomoji_statistika.csv", row.names = FALSE)

# 3.4. ketvirtiniai pokyciai %
pokyciai <- duom |>
  arrange(data) |>
  mutate(across(c(hpi, du_neto, svki, auksas_eur_g, brent_eur),
                ~ 100 * (log(.x) - log(lag(.x))))) |>
  select(hpi, du_neto, svki, auksas_eur_g, brent_eur) |>
  pivot_longer(everything(), names_to = "kintamasis", values_to = "pokytis") |>
  group_by(kintamasis) |>
  summarise(vidurkis = mean(pokytis, na.rm = TRUE),
            st_nuokr = sd(pokytis, na.rm = TRUE),
            min      = min(pokytis, na.rm = TRUE),
            max      = max(pokytis, na.rm = TRUE)) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

print(pokyciai)
write.csv(pokyciai, "rezultatai/ketvirtiniai_pokyciai.csv", row.names = FALSE)

# 4. Laiko eiluciu analize ====

# 4.1. laiko eilutes (log)
du_ts   <- ts(log(duom$du_neto),     start = c(2007, 1), frequency = 4)
hpi_ts  <- ts(log(duom$hpi),         start = c(2007, 1), frequency = 4)
iper_ts <- ts(log(duom$iperkamumas), start = c(2007, 1), frequency = 4)

# 4.2. STL
du_stl <- stl(du_ts, s.window = "periodic")

autoplot(du_stl, range.bars = FALSE) +
  labs(title = "Neto darbo užmokesčio STL dekompozicija, 2007–2026 m.",
       subtitle = "Logaritmuota eilutė: duomenys, sezoninė dalis, trendas ir likutis",
       x = NULL,
       caption = "Šaltinis: VDA; autoriaus skaičiavimai") +
  tema
ggsave("grafikai/3_du_stl.png", width = 9, height = 7, dpi = 300)

sezoniskumo_stiprumas <- function(x) {
  d <- stl(x, s.window = "periodic")$time.series
  max(0, 1 - var(d[, "remainder"]) / var(d[, "seasonal"] + d[, "remainder"]))
}

sezonas <- tibble(
  eilute    = c("Darbo užmokestis", "HPI", "Įperkamumas"),
  stiprumas = sapply(list(du_ts, hpi_ts, iper_ts), sezoniskumo_stiprumas)
) |> mutate(stiprumas = round(stiprumas, 2))

sezonas
round(100 * du_stl$time.series[1:4, "seasonal"], 2)
write.csv(sezonas, "rezultatai/sezoniskumas.csv", row.names = FALSE)

# 4.3. ADF ir KPSS
stacionarumas <- function(x) {
  c(ADF_p  = adf.test(x)$p.value,
    KPSS_p = kpss.test(x, null = "Trend")$p.value)
}

eilutes <- list(
  "HPI (log)"          = hpi_ts,
  "DU (log)"           = du_ts,
  "Įperkamumas (log)"  = iper_ts,
  "HPI pokytis"        = diff(hpi_ts),
  "DU pokytis"         = diff(du_ts),
  "Įperkamumo pokytis" = diff(iper_ts)
)

stac <- round(t(sapply(eilutes, stacionarumas)), 3)
stac
write.csv(stac, "rezultatai/stacionarumas.csv")

# 4.4. luziai (Bai-Perron)
laikas <- seq_along(iper_ts)
bp <- breakpoints(iper_ts ~ laikas, h = 0.15)

summary(bp)
breakdates(bp)

duom$iper_trendas <- exp(fitted(bp))

ggplot(duom, aes(x = data)) +
  geom_line(aes(y = iperkamumas), colour = "#257de0", linewidth = 0.8) +
  geom_line(aes(y = iper_trendas), colour = "grey30", linewidth = 0.7, linetype = "dashed") +
  geom_vline(xintercept = duom$data[bp$breakpoints], linetype = "dotted", colour = "grey40") +
  labs(title = "Būsto įperkamumo indeksas ir struktūriniai lūžiai, 2007–2026 m.",
       subtitle = "Ištisinė linija – indeksas; punktyrinė – atskirų laikotarpių trendai (Bai–Perron)",
       x = NULL, y = "Indeksas, 2015 = 100",
       caption = "Šaltinis: Eurostat (prc_hpi_q), VDA; autoriaus skaičiavimai") +
  tema
ggsave("grafikai/4_iperkamumas_luziai.png", width = 9, height = 5, dpi = 300)

# pokytis per metus %
koef <- coef(bp)
luziai <- tibble(
  laikotarpis       = rownames(koef),
  pokytis_per_metus = round(100 * (exp(4 * koef[, "laikas"]) - 1), 2)
)
luziai
write.csv(luziai, "rezultatai/strukturiniai_luziai.csv", row.names = FALSE)

# 4.5. ARIMA (nuo 2010)
iper_lygis_ts <- ts(duom$iperkamumas, start = c(2007, 1), frequency = 4)
iper_po2010   <- window(iper_lygis_ts, start = c(2010, 1))

modelis <- auto.arima(iper_po2010, lambda = 0)
summary(modelis)
ljung_box <- checkresiduals(modelis)

prog <- forecast(modelis, h = 10)
prog_lent <- round(as.data.frame(prog), 1)
prog_lent
write.csv(prog_lent, "rezultatai/arima_prognoze.csv")

autoplot(prog) +
  labs(title = "Būsto įperkamumo indekso prognozė iki 2028 m.",
       subtitle = "ARIMA modelis (2010–2026 m. duomenys); tamsesnė sritis – 80 %, šviesesnė – 95 % prognozės intervalai",
       x = NULL, y = "Indeksas, 2015 = 100",
       caption = "Šaltinis: Eurostat (prc_hpi_q), VDA; autoriaus skaičiavimai") +
  tema
ggsave("grafikai/5_iperkamumas_prognoze.png", width = 9, height = 5, dpi = 300)

# 5. Hipoteziu tikrinimas ====

# 5.1. pokyciai ir laikotarpiai
pok <- duom |>
  arrange(data) |>
  mutate(eurais_nom = 100 * (log(hpi)         - log(lag(hpi))),
         realiai    = 100 * (log(hpi_realus)  - log(lag(hpi_realus))),
         auksu      = 100 * (log(hpi_auksu)   - log(lag(hpi_auksu))),
         nafta      = 100 * (log(hpi_nafta)   - log(lag(hpi_nafta))),
         du_aug     = 100 * (log(du_neto)     - log(lag(du_neto))),
         laikotarpis = case_when(
           data < as.Date("2010-01-01") ~ "2007–2009",
           data < as.Date("2019-01-01") ~ "2010–2018",
           TRUE                         ~ "2019–2026")) |>
  filter(!is.na(eurais_nom))

# 5.2. H1, H2
testai <- function(x) {
  c(vid_pokytis = mean(x),
    mediana     = median(x),
    t_p         = t.test(x, mu = 0)$p.value,
    wilcoxon_p  = wilcox.test(x, mu = 0)$p.value)
}

h12 <- round(t(sapply(pok[, c("eurais_nom", "realiai", "auksu", "nafta")], testai)), 3)
h12
write.csv(h12, "rezultatai/h1_h2_testai.csv")

# 5.3. H3
poriniai <- function(a, b) {
  tibble(n          = length(a),
         hpi_vid    = mean(a),
         du_vid     = mean(b),
         skirtumas  = mean(a - b),
         t_p        = t.test(a, b, paired = TRUE)$p.value,
         wilcoxon_p = wilcox.test(a, b, paired = TRUE)$p.value)
}

h3 <- bind_rows(
  pok |> group_by(laikotarpis) |> summarise(poriniai(eurais_nom, du_aug)),
  pok |> summarise(laikotarpis = "Visas (2007–2026)", poriniai(eurais_nom, du_aug))
) |>
  mutate(across(where(is.numeric), ~ round(.x, 3)))
h3
write.csv(h3, "rezultatai/h3_testai.csv", row.names = FALSE)

# 5.4. H4 kointegracija
po_visas <- suppressWarnings(po.test(cbind(hpi_ts, du_ts)))
po_2010  <- suppressWarnings(po.test(window(cbind(hpi_ts, du_ts), start = c(2010, 1))))

koint <- tibble(
  laikotarpis = c("2007–2026", "2010–2026"),
  statistika  = round(c(po_visas$statistic, po_2010$statistic), 3),
  p           = c(po_visas$p.value, po_2010$p.value)
)
koint
write.csv(koint, "rezultatai/h4_kointegracija.csv", row.names = FALSE)

ilg <- lm(hpi_ts ~ du_ts)
summary(ilg)

writeLines(capture.output(sessionInfo()), "rezultatai/sessionInfo.txt")
