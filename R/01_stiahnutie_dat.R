# 01_stiahnutie_dat.R
# Stiahnutie ročných dát (2014–2023) pre 27 krajín EÚ z Eurostat API a World Bank API

library(tidyverse)
library(eurostat)
library(WDI)
library(conflicted)

conflicts_prefer(dplyr::filter, dplyr::lag)

# Priečinok na dáta a dátum stiahnutia snímky
dir.create("data", showWarnings = FALSE)
datum_stiahnutia <- Sys.Date()

# Kódy 27 krajín EÚ (Grécko má v Eurostate kód EL, v World Bank kód GR)
kody_es <- c(
  "AT", "BE", "BG", "CY", "CZ", "DE", "DK", "EE", "EL",
  "ES", "FI", "FR", "HR", "HU", "IE", "IT", "LT", "LU",
  "LV", "MT", "NL", "PL", "PT", "RO", "SE", "SI", "SK"
)
kody_wb <- if_else(kody_es == "EL", "GR", kody_es)

# 1. Krádeže na 100 000 obyvateľov (Eurostat API: crim_off_cat, ICCS0502 = Theft)
es_kradeze <- get_eurostat(
  "crim_off_cat",
  filters = list(geo = kody_es, iccs = "ICCS0502", unit = "P_HTHAB"),
  time_format = "num"
) |>
  filter(time >= 2014, time <= 2023) |>
  mutate(
    rok          = as.integer(time),
    kradeze_100k = round(values, 1)
  ) |>
  select(geo, rok, kradeze_100k)

# 2. Ekonomické a demografické ukazovatele (World Bank API: balík WDI)
wdi_makro <- WDI(
  country = kody_wb,
  indicator = c(
    hdp_na_obyv    = "NY.GDP.PCAP.PP.KD",  # HDP na obyvateľa PPP (stále ceny)
    nezamestnanost = "SL.UEM.TOTL.ZS",     # miera nezamestnanosti (%)
    urbanizacia    = "SP.URB.TOTL.IN.ZS",  # podiel mestského obyvateľstva (%)
    inflacia       = "FP.CPI.TOTL.ZG",     # ročná inflácia CPI (%)
    hustota_obyv   = "EN.POP.DNST"         # hustota obyvateľstva (obyv./km2)
  ),
  start = 2014,
  end   = 2023
) |>
  as_tibble() |>
  mutate(
    geo            = if_else(iso2c == "GR", "EL", iso2c),
    rok            = as.integer(year),
    hdp_na_obyv    = round(hdp_na_obyv, 0),
    nezamestnanost = round(nezamestnanost, 2),
    urbanizacia    = round(urbanizacia, 2),
    inflacia       = round(inflacia, 2),
    hustota_obyv   = round(hustota_obyv, 1)
  ) |>
  select(geo, krajina = country, rok, hdp_na_obyv, nezamestnanost,
         urbanizacia, inflacia, hustota_obyv)

# Kontrola jedinečnosti kľúčov (geo, rok) a zhody pred spojením
duplicity_es <- es_kradeze |> count(geo, rok) |> filter(n > 1)
duplicity_wb <- wdi_makro  |> count(geo, rok) |> filter(n > 1)
nesparovane  <- anti_join(es_kradeze, wdi_makro, by = join_by(geo, rok))
stopifnot(nrow(duplicity_es) == 0, nrow(duplicity_wb) == 0, nrow(nesparovane) == 0)

# 3. Spojenie oboch datasetov podľa kľúča (geo + rok)
kriminalita_eu <- es_kradeze |>
  left_join(wdi_makro, by = join_by(geo, rok), relationship = "many-to-one") |>
  mutate(datum_stiahnutia = datum_stiahnutia) |>
  select(geo, krajina, rok, kradeze_100k, hdp_na_obyv, nezamestnanost,
         urbanizacia, inflacia, hustota_obyv, datum_stiahnutia) |>
  arrange(geo, rok)

# Kontrola, že spojenie nepridalo ani nestratilo riadky
stopifnot(nrow(kriminalita_eu) == nrow(es_kradeze))

# 4. Uloženie snímky (CSV pre odovzdanie, RDS so zachovanými typmi pre prácu v R)
write_csv(kriminalita_eu, file.path("data", "kriminalita_eu_snimka.csv"))
write_rds(kriminalita_eu, file.path("data", "kriminalita_eu_snimka.rds"))

dim(kriminalita_eu)
colSums(is.na(kriminalita_eu))
