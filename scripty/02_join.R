# =====================================================================
# 02_join.R — složení stažených dat do jedné čisté databáze.
# Žádné modelování, žádné váhy, žádné projekce.
#
# Vstup:  data/*.rds  (z 01_stahovani.R)
# Výstup: data/db_*.rds
#
# CO PROTI SERII A ZMIZELO A PROČ:
#   - pětivrstvé párování jmen, fuzzy join, kolize klíčů, oprava mojibake
#     -> hráč se joinuje přes `code`, což je celočíselné ID stabilní
#        napříč sezonami. Nula fuzzy logiky.
#   - mapy kanonických názvů týmů (openfootball / Tattico / API / fd)
#     -> jediný zdroj, joinuje se přes team `code`.
#   - ruční rekonstrukce bodů z událostí
#     -> FPL publikuje `total_points`; my body jen ROZKLÁDÁME na složky
#        a proti publikovanému součtu se KONTROLUJEME (viz sekce 4).
# =====================================================================

library(dplyr); library(tidyr); library(purrr); library(tibble); library(stringr)

`%||%` <- function(a, b) if (is.null(a)) b else a

hist_kola   <- readRDS("data/hist_kola.rds")
hist_hraci  <- readRDS("data/hist_hraci.rds")
hist_tymy   <- readRDS("data/hist_tymy.rds")
hist_zapasy <- readRDS("data/hist_zapasy.rds")
boot        <- readRDS("data/boot.rds")
program     <- readRDS("data/program.rds")
zive        <- readRDS("data/zive.rds")

POZICE <- c(`1` = "GK", `2` = "DEF", `3` = "MID", `4` = "FWD")

# =====================================================================
# 0) TÝMY — jeden registr, klíč je `code` (stabilní napříč sezonami)
# =====================================================================
# `id` se každou sezonu přečísluje podle abecedy, takže loňské a letošní
# id téhož klubu se liší. Kanonickým názvem je letošní short_name;
# u sestupujících (letos nejsou) se použije loňský.
db_tymy <- full_join(
  hist_tymy |> transmute(code, id_hist = id, nazev_hist = short_name),
  boot$teams |> transmute(code, id_akt = id, nazev_akt = short_name),
  by = "code"
) |>
  mutate(nazev = coalesce(nazev_akt, nazev_hist),
         v_lize_letos = !is.na(id_akt),
         v_lize_loni  = !is.na(id_hist)) |>
  select(code, nazev, id_hist, id_akt, v_lize_loni, v_lize_letos)

stopifnot(sum(db_tymy$v_lize_letos) == 20, sum(db_tymy$v_lize_loni) == 20,
          !anyDuplicated(db_tymy$nazev))

tym_hist <- setNames(db_tymy$nazev, db_tymy$id_hist)
tym_akt  <- setNames(db_tymy$nazev, db_tymy$id_akt)

# --- dědění: nováček dostane koeficienty sestupujícího ---------------
# Sady se odvodí automaticky, PÁROVÁNÍ je ale arbitrární — nemáme
# informaci, kterému sestupujícímu je který nováček podobný.
# >>> PROJDI OČIMA a případně přepiš ručně. <<<
novacci     <- db_tymy |> filter(!v_lize_loni)  |> pull(nazev) |> sort()
sestupujici <- db_tymy |> filter(!v_lize_letos) |> pull(nazev) |> sort()
stopifnot(length(novacci) == length(sestupujici))

db_dedeni <- tibble(tym_novy = novacci, tym_stary = sestupujici)
message("Dědění koeficientů (ARBITRÁRNÍ PÁROVÁNÍ, zkontroluj):")
print(db_dedeni)

# =====================================================================
# 1) db_vysledky — odehrané zápasy (vstup pro Poissonův model)
# =====================================================================
# Loňská sezona kompletní + letošní dohraná kola. Poisson tak plynule
# přechází z loňska na letošek, váhy podle stáří zápasu to zařídí samy.
vysledky_hist <- hist_zapasy |>
  transmute(match_date = as.Date(substr(kickoff_time, 1, 10)),
            home = unname(tym_hist[as.character(team_h)]),
            away = unname(tym_hist[as.character(team_a)]),
            home_goals = team_h_score, away_goals = team_a_score)

vysledky_akt <- program |>
  filter(finished) |>
  transmute(match_date = as.Date(substr(kickoff_time, 1, 10)),
            home = unname(tym_akt[as.character(team_h)]),
            away = unname(tym_akt[as.character(team_a)]),
            home_goals = team_h_score, away_goals = team_a_score)

db_vysledky <- bind_rows(vysledky_hist, vysledky_akt) |>
  filter(!is.na(home_goals), !is.na(away_goals))

stopifnot(nrow(db_vysledky) >= 380, !any(is.na(db_vysledky$home)))

# =====================================================================
# 2) db_program — rozpis 26/27
# =====================================================================
db_program <- program |>
  filter(!is.na(event)) |>
  transmute(kolo = event,
            match_date = as.Date(substr(kickoff_time, 1, 10)),
            home = unname(tym_akt[as.character(team_h)]),
            away = unname(tym_akt[as.character(team_a)]),
            dohrano = finished)

stopifnot(!any(is.na(db_program$home)), !any(is.na(db_program$away)))

odlozene <- sum(is.na(program$event))
if (odlozene > 0) message("Zápasů bez přiřazeného kola (odložené): ", odlozene)

# =====================================================================
# 3) BODOVACÍ PRAVIDLA FPL
# =====================================================================
# OVĚŘENO: tento rozklad sedí na 29 757 / 29 757 řádků sezony 25/26
# (residuum total_points - součet složek == 0 pro každý řádek).
# Pokud FPL pro 26/27 něco změnilo, kontrola v sekci 4 to okamžitě
# ukáže jako nenulové residuum.
BODY_GOL     <- c(GK = 6, DEF = 6, MID = 5, FWD = 4)
BODY_CISTE_K <- c(GK = 4, DEF = 4, MID = 1, FWD = 0)
PRAH_DEFCON  <- c(GK = Inf, DEF = 10, MID = 12, FWD = 12)  # akcí na +2 body

rozloz_body <- function(d) {
  sl <- function(x) if (x %in% names(d)) coalesce(d[[x]], 0) else rep(0, nrow(d))
  poz <- d$pozice
  minuty <- sl("minutes")

  d |> mutate(
    b_nastup      = case_when(minuty >= 60 ~ 2, minuty > 0 ~ 1, TRUE ~ 0),
    b_goly        = sl("goals_scored") * unname(BODY_GOL[poz]),
    b_asistence   = sl("assists") * 3,
    b_ciste_konto = sl("clean_sheets") * unname(BODY_CISTE_K[poz]),
    b_obdrzene    = if_else(poz %in% c("GK", "DEF"),
                            -(sl("goals_conceded") %/% 2), 0),
    b_zakroky     = if_else(poz == "GK", sl("saves") %/% 3, 0),
    b_penalty     = -2 * sl("penalties_missed") + 5 * sl("penalties_saved"),
    b_karty       = -1 * sl("yellow_cards") - 3 * sl("red_cards"),
    b_vlastni     = -2 * sl("own_goals"),
    b_defcon      = if_else(sl("defensive_contribution") >= unname(PRAH_DEFCON[poz]), 2, 0),
    b_bonus       = sl("bonus"),
    body_slozky   = b_nastup + b_goly + b_asistence + b_ciste_konto +
                    b_obdrzene + b_zakroky + b_penalty + b_karty +
                    b_vlastni + b_defcon + b_bonus
  )
}

# =====================================================================
# 4) db_hraci_kola — hráč × kolo se složkami bodů
# =====================================================================
# Cílová granularita je KOLO (živý endpoint FPL jinou nedává).
#
# ALE: rozklad se u historie počítá na úrovni ZÁPASU a teprve pak se
# SČÍTAJÍ BODY, ne statistiky. Ve dvojkole má hráč 2×90 minut, což je
# 2+2 = 4 body za nástup; kdyby se sečetly minuty na 180 a teprve pak
# se aplikovala pravidla, vyšly by 2 body. Totéž u prahu defenzivního
# příspěvku (2×8 akcí NENÍ prémie, sečtených 16 by ji falešně spustilo).
# Týká se to ~1,4 % řádků, ale je to systematická chyba u nejlepších
# hráčů v dvojkolech, tedy přesně tam, kde na tom záleží.
#
# Letošní data z /event/{gw}/live/ zápasovou granularitu nemají, takže
# u nich tahle chyba ve dvojkolech zůstává — sloupec `zapasu` ji označí.

STATY <- c("minutes", "goals_scored", "assists", "clean_sheets",
           "goals_conceded", "saves", "penalties_missed", "penalties_saved",
           "yellow_cards", "red_cards", "own_goals", "bonus", "bps",
           "defensive_contribution", "tackles", "recoveries",
           "clearances_blocks_interceptions", "expected_goals",
           "expected_assists", "starts", "total_points")

SLOZKY <- c("b_nastup", "b_goly", "b_asistence", "b_ciste_konto", "b_obdrzene",
            "b_zakroky", "b_penalty", "b_karty", "b_vlastni", "b_defcon",
            "b_bonus", "body_slozky")

hist_slozky <- hist_kola |>
  select(element, GW, pozice = position, value, any_of(STATY)) |>
  filter(pozice %in% names(BODY_GOL)) |>
  rozloz_body() |>                                    # <- na úrovni ZÁPASU
  group_by(element, GW) |>
  summarise(zapasu = n(), pozice = first(pozice),
            cena_tehdy = first(value) / 10,
            across(any_of(c(STATY, SLOZKY)), ~ sum(.x, na.rm = TRUE)),
            .groups = "drop") |>
  mutate(sezona = "hist") |>
  left_join(hist_hraci |> select(element = id, code), by = "element")

stopifnot(!any(is.na(hist_slozky$code)))

akt_slozky <- if (nrow(zive) > 0) {
  zive |>
    left_join(boot$elements |> transmute(element = id, code,
                                         pozice = unname(POZICE[as.character(element_type)])),
              by = "element") |>
    filter(pozice %in% names(BODY_GOL)) |>
    # FPL API vrací xG/xA jako text ("0.45"), archiv jako číslo.
    mutate(across(any_of(c("expected_goals", "expected_assists")), as.numeric)) |>
    mutate(zapasu = 1L, sezona = "akt", cena_tehdy = NA_real_) |>
    select(element, code, GW, pozice, zapasu, cena_tehdy, sezona, any_of(STATY)) |>
    rozloz_body()                                     # <- na úrovni KOLA
} else tibble()

db_hraci_kola <- bind_rows(hist_slozky, akt_slozky)

# --- KONTROLA rozkladu proti publikovaným bodům ---------------------
# Teď musí sedět VŠECHNY řádky včetně dvojkol, protože se sčítaly body,
# ne statistiky. Nenulové residuum = FPL změnilo pravidla.
kontrola <- db_hraci_kola |> mutate(residuum = total_points - body_slozky)
nesedi   <- kontrola |> filter(residuum != 0)

message("Kontrola rozkladu bodů: ", nrow(kontrola) - nrow(nesedi), " / ",
        nrow(kontrola), " řádků sedí přesně")
if (nrow(nesedi) > 0) {
  warning("Rozklad bodů nesedí u ", nrow(nesedi), " řádků — pravidla FPL se ",
          "pravděpodobně změnila. Zkontroluj objekt `nesedi`.")
  print(nesedi |> count(sezona, pozice, zapasu, residuum) |> arrange(desc(n)) |> head(15))
}

# --- datum kola (pro exponenciální váhy podle STÁŘÍ, ne čísla kola) --
# Loňská a letošní kola musí mít různá data, jinak by váhy míchaly
# sezony dohromady.
datum_kola <- bind_rows(
  hist_zapasy |> transmute(sezona = "hist", GW = event,
                           datum = as.Date(substr(kickoff_time, 1, 10))),
  program |> filter(!is.na(event)) |>
    transmute(sezona = "akt", GW = event,
              datum = as.Date(substr(kickoff_time, 1, 10)))
) |>
  group_by(sezona, GW) |> summarise(datum = median(datum), .groups = "drop")

db_hraci_kola <- db_hraci_kola |> left_join(datum_kola, by = c("sezona", "GW"))
stopifnot(!any(is.na(db_hraci_kola$datum)))

# =====================================================================
# 5) db_hraci — kartotéka pro sezonu 26/27, jeden řádek na hráče
# =====================================================================
# status: a=k dispozici, d=nejistý, i=zraněný, s=stop, u/n=mimo kádr.
# chance_of_playing_next_round je NA, když FPL nehlásí problém -> 100 %.
# Místo tvrdého vyloučení zraněných (Serie A) tady necháváme
# PRAVDĚPODOBNOST a 03 s ní násobí projekci. Zraněný hráč tak nezmizí,
# jen se propadne v žebříčku.
db_hraci <- boot$elements |>
  transmute(
    code, element = id, hrac = web_name,
    jmeno_plne = paste(first_name, second_name),
    pozice = unname(POZICE[as.character(element_type)]),
    tym    = unname(tym_akt[as.character(team)]),
    tym_code = team_code,
    cena   = now_cost / 10,
    status,
    p_hraje = case_when(
      !is.na(chance_of_playing_next_round) ~ chance_of_playing_next_round / 100,
      status == "a" ~ 1, TRUE ~ 0),
    vlastni_pct = as.numeric(selected_by_percent)
  ) |>
  filter(!is.na(pozice)) |>          # odfiltruje případný element_type 5 (manažer)
  left_join(hist_hraci |> select(code, tym_code_loni = team_code,
                                 pozice_loni_id = element_type),
            by = "code") |>
  left_join(db_hraci_kola |> filter(sezona == "hist") |>
              group_by(code) |>
              summarise(kol_v_historii = n(),
                        minut_loni = sum(minutes), .groups = "drop"),
            by = "code") |>
  left_join(db_tymy |> select(tym_code_loni = code, tym_loni = nazev),
            by = "tym_code_loni") |>
  mutate(
    kol_v_historii = coalesce(kol_v_historii, 0L),
    minut_loni     = coalesce(minut_loni, 0),
    ma_historii    = kol_v_historii > 0,
    prestoupil     = ma_historii & !is.na(tym_loni) & tym_loni != tym,
    zmenil_pozici  = ma_historii & !is.na(pozice_loni_id) &
                     unname(POZICE[as.character(pozice_loni_id)]) != pozice
  ) |>
  select(code, element, hrac, jmeno_plne, tym, tym_loni, pozice, cena,
         status, p_hraje, vlastni_pct, kol_v_historii, minut_loni,
         ma_historii, prestoupil, zmenil_pozici)

stopifnot(!anyDuplicated(db_hraci$code), !any(is.na(db_hraci$tym)))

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
message("  bez historie (nováčci)   : ", sum(!db_hraci$ma_historii))
message("  přestoupilo v rámci ligy : ", sum(db_hraci$prestoupil))
message("  změnilo pozici           : ", sum(db_hraci$zmenil_pozici),
        "   <- FPL pozice ovlivňuje body za gól i čisté konto")
message("  zraněných / nejistých    : ", sum(db_hraci$p_hraje < 1))
message("řádků hráč × kolo          : ", nrow(db_hraci_kola))
message("odehraných zápasů celkem   : ", nrow(db_vysledky))
message("\n>>> PROJDI OČIMA: db_dedeni (párování nováčků je arbitrární)")
