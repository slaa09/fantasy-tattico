# =====================================================================
# 02_join.R — složení stažených dat do jedné čisté databáze (Tattico).
# Žádné modelování, žádné váhy, žádné projekce.
#
# Vstup:  data/*.rds  (z 01_stahovani.R a 04_update.R)
# Výstup: data/db_*.rds
#
# Klíč hráče je ID Tattica (`id`). Historie 25/26 z API-Football má
# vlastní ID (`api_id`); most mezi nimi je data/mapa_hracu.rds, kterou
# vyrábí 04_update.R párováním podle jména a klubu. Hráči z historie,
# kteří v Tatticu nejsou (odešli z ligy), zůstávají s id = NA.
# Týmy se všude značí zkratkou Tattica (INT, MIL, …).
# =====================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(purrr); library(tibble); library(stringr)
})

hraci       <- readRDS("data/hraci.rds")
zive        <- readRDS("data/zive.rds")
program     <- readRDS("data/program.rds")
kluby       <- readRDS("data/kluby.rds")
hist_kola   <- readRDS("data/hist_kola.rds")
hist_hraci  <- readRDS("data/hist_hraci.rds")
hist_tymy   <- readRDS("data/hist_tymy.rds")
hist_zapasy <- readRDS("data/hist_zapasy.rds")
mapa        <- if (file.exists("data/mapa_hracu.rds")) readRDS("data/mapa_hracu.rds") else
                 tibble(id = integer(), api_id = integer())

# =====================================================================
# 0) TÝMY
# =====================================================================
db_tymy <- full_join(
  kluby |> transmute(kod, nazev, v_lize_letos = TRUE),
  hist_tymy |> transmute(kod, nazev_api = api_nazev, v_lize_loni = TRUE),
  by = "kod"
) |>
  mutate(nazev = coalesce(nazev, nazev_api),
         v_lize_letos = coalesce(v_lize_letos, FALSE),
         v_lize_loni  = coalesce(v_lize_loni, FALSE))

stopifnot(sum(db_tymy$v_lize_letos) == 20, sum(db_tymy$v_lize_loni) == 20)

# --- dědění: nováček dostane koeficienty sestupujícího ---------------
# PÁROVÁNÍ je arbitrární — nemáme informaci, kterému sestupujícímu je
# který nováček podobný. (app.R to řeší průměrem všech sestupujících.)
# >>> PROJDI OČIMA a případně přepiš ručně. <<<
novacci     <- db_tymy |> filter(!v_lize_loni)  |> pull(kod) |> sort()
sestupujici <- db_tymy |> filter(!v_lize_letos) |> pull(kod) |> sort()
stopifnot(length(novacci) == length(sestupujici))
db_dedeni <- tibble(tym_novy = novacci, tym_stary = sestupujici)
message("Dědění koeficientů (ARBITRÁRNÍ PÁROVÁNÍ, zkontroluj):")
print(db_dedeni)

# =====================================================================
# 1) db_vysledky — odehrané zápasy (vstup pro Poissonův model)
# =====================================================================
db_vysledky <- bind_rows(
  hist_zapasy |> transmute(sezona = "hist", match_date, home, away, home_goals, away_goals),
  program |> filter(finished) |>
    transmute(sezona = "akt", match_date = as.Date(vykop, tz = "Europe/Rome"),
              home = home_kod, away = away_kod, home_goals, away_goals)
) |>
  filter(!is.na(home_goals), !is.na(away_goals))
stopifnot(nrow(db_vysledky) >= 380, !any(is.na(db_vysledky$home)))

# =====================================================================
# 2) db_program — rozpis 26/27
# =====================================================================
db_program <- program |>
  transmute(kolo, match_date = as.Date(vykop, tz = "Europe/Rome"), vykop,
            home = home_kod, away = away_kod, dohrano = finished)

# =====================================================================
# 3) BODOVACÍ PRAVIDLA TATTICA (stejná jako app.R / 04_update.R)
# =====================================================================
BODY_GOL     <- c(GK = 8, DEF = 6, MID = 5, FWD = 4)
BODY_CISTE_K <- c(GK = 5, DEF = 5, MID = 1, FWD = 0)

rozloz_body <- function(d) d |> mutate(
  b_nastup      = 2 * started + 1 * subbed_on,
  b_goly        = goals * unname(BODY_GOL[pozice]),
  b_asistence   = 3 * assists,
  b_ciste_konto = clean_sheets * unname(BODY_CISTE_K[pozice]),
  b_vyhra       = victories,
  b_karty       = -if_else(red_cards > 0, 0L, yellow_cards) - 3 * red_cards,
  b_penalty     = -3 * missed_penalties,
  b_chytane     = 5 * saved_penalties,
  body_slozky   = b_nastup + b_goly + b_asistence + b_ciste_konto + b_vyhra +
                  b_karty + b_penalty + b_chytane
)

# =====================================================================
# 4) db_hraci_kola — hráč × ZÁPAS se složkami bodů
# =====================================================================
# Obě sezony jsou po zápasech (ne po kolech), takže prahy (45 minut pro
# čisté konto) platí správně i ve dvojkolech.
# Historie se rozkládá s LETOŠNÍ pozicí Tattica, kde je hráč spárovaný —
# podle ní se boduje (gól obránce 6, záložníka 5 …).
hist_slozky <- hist_kola |>
  left_join(mapa |> select(api_id, id), by = "api_id") |>
  left_join(hraci |> select(id, pozice_t = pozice), by = "id") |>
  mutate(pozice = coalesce(pozice_t, pozice), sezona = "hist",
         datum = match_date, GW = kolo) |>
  select(-pozice_t) |>
  rozloz_body()

akt_slozky <- zive |>
  select(-datum) |>                      # text "28 Nov" bez roku; datum se vezme z rozpisu
  inner_join(hraci |> select(id, pozice, tym), by = "id") |>
  left_join(program |> transmute(GW = kolo, tym_h = home_kod, tym_a = away_kod,
                                 datum = as.Date(vykop, tz = "Europe/Rome")) |>
              pivot_longer(c(tym_h, tym_a), values_to = "tym") |> select(-name) |>
              distinct(GW, tym, .keep_all = TRUE),
            by = c("GW", "tym")) |>
  # hráč, který v sezoně přestoupil, má starší zápasy za jiný klub ->
  # datum z rozpisu nenajde; vezme se medián data kola
  left_join(program |> group_by(GW = kolo) |>
              summarise(datum_kola = median(as.Date(vykop, tz = "Europe/Rome")), .groups = "drop"),
            by = "GW") |>
  mutate(datum = coalesce(datum, datum_kola), sezona = "akt") |>
  select(-datum_kola) |>
  rozloz_body()

stopifnot(!any(is.na(akt_slozky$datum)))

db_hraci_kola <- bind_rows(hist_slozky, akt_slozky) |>
  select(sezona, id, api_id, GW, datum, tym, pozice, played, started, subbed_on,
         minutes, goals, assists, clean_sheets, yellow_cards, red_cards, victories,
         missed_penalties, saved_penalties, any_of(c("xg", "xa")), points,
         starts_with("b_"), body_slozky)

# --- KONTROLA rozkladu proti publikovaným bodům (jen letošek; loňské
#     body jsme sami spočítali z týchž pravidel, kontrola by nic neřekla)
kontrola <- db_hraci_kola |> filter(sezona == "akt") |> mutate(residuum = points - body_slozky)
nesedi   <- kontrola |> filter(residuum != 0)
message("Kontrola rozkladu bodů (letošek): ", nrow(kontrola) - nrow(nesedi), " / ",
        nrow(kontrola), " řádků sedí přesně")
if (nrow(nesedi) > 0) {
  warning("Rozklad bodů nesedí u ", nrow(nesedi), " řádků — Tattico pravděpodobně ",
          "změnilo pravidla. Zkontroluj objekt `nesedi`.")
  print(nesedi |> count(pozice, residuum) |> arrange(desc(n)) |> head(15))
}

# =====================================================================
# 5) db_hraci — kartotéka 26/27, jeden řádek na hráče
# =====================================================================
P_STATUS <- c(fit = 1, suspension_risk = 1, injured = 0, suspended = 0)

db_hraci <- hraci |>
  filter(!is.na(tym)) |>
  transmute(id, hrac = jmeno, tym, pozice, cena, cena_start, status = zdravi,
            p_hraje = coalesce(unname(P_STATUS[zdravi]), 1),
            zprava = zdravi_detail, vlastni_pct = vlastnictvi, body_celkem) |>
  left_join(mapa |> select(id, api_id), by = "id") |>
  left_join(hist_hraci |> select(api_id, tym_loni = tym, pozice_loni = pozice), by = "api_id") |>
  left_join(db_hraci_kola |> filter(sezona == "hist", !is.na(id)) |>
              group_by(id) |>
              summarise(zapasu_v_historii = sum(played), minut_loni = sum(minutes),
                        body_loni = sum(points), .groups = "drop"),
            by = "id") |>
  mutate(
    zapasu_v_historii = coalesce(zapasu_v_historii, 0L),
    minut_loni     = coalesce(minut_loni, 0L),
    ma_historii    = !is.na(api_id),
    prestoupil     = ma_historii & !is.na(tym_loni) & tym_loni != tym,
    zmenil_pozici  = ma_historii & !is.na(pozice_loni) & pozice_loni != pozice
  )

stopifnot(!anyDuplicated(db_hraci$id))

# =====================================================================
# Uložení + diagnostika
# =====================================================================
walk2(
  list(db_tymy, db_dedeni, db_vysledky, db_program, db_hraci, db_hraci_kola),
  c("db_tymy", "db_dedeni", "db_vysledky", "db_program", "db_hraci", "db_hraci_kola"),
  ~ saveRDS(.x, file.path("data", paste0(.y, ".rds")))
)

message("\n--- DIAGNOSTIKA ---")
message("hráčů v kádru 26/27        : ", nrow(db_hraci))
message("  s historií 25/26         : ", sum(db_hraci$ma_historii))
message("  bez historie             : ", sum(!db_hraci$ma_historii))
message("  přestoupilo v rámci ligy : ", sum(db_hraci$prestoupil))
message("  jiná pozice než loni     : ", sum(db_hraci$zmenil_pozici),
        "   <- pozice Tattica vs. API-Football, ovlivňuje body za gól")
message("  zraněných / s trestem    : ", sum(db_hraci$p_hraje < 1))
message("řádků hráč × zápas         : ", nrow(db_hraci_kola))
message("odehraných zápasů celkem   : ", nrow(db_vysledky))
message("\n>>> PROJDI OČIMA: db_dedeni (párování nováčků je arbitrární)")
