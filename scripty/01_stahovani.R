# =====================================================================
# 01_stahovani.R — HISTORIE (prior) pro Tattico, jednorázově.
#
# Tattico existuje teprve od sezony 26/27, takže loňské body podle jeho
# pravidel nikde nejsou. Rekonstruují se z archivu API-Football
# (data/detail/detail_<rok>.rds — zápasy Serie A se sestavami,
# událostmi a statistikami hráčů), který už leží v repozitáři.
# Žádné stahování, žádný API klíč.
#
# Výstup (data/):
#   hist_zapasy.rds  zápasy sezony se skóre (pro Poissonův model týmů)
#   hist_kola.rds    hráč × zápas se statistikami a body podle Tattica
#   hist_hraci.rds   hráč API-Football: id, jméno, poslední tým, pozice
#   hist_tymy.rds    tým API-Football -> zkratka Tattica
#
# JAK SE REKONSTRUUJÍ BODY (pravidla https://tattico.com/rules):
#   start +2 / střídání +1, gól GK 8 / DEF 6 / MID 5 / FWD 4, asistence 3,
#   čisté konto GK/DEF 5, MID 1 (jen při >= 45 min a když tým neinkasoval,
#   DOKUD BYL HRÁČ NA HŘIŠTI — ne za celý zápas), výhra týmu +1 (jen kdo
#   nastoupil), ŽK -1, ČK -3 (při ŽK i ČK platí jen ČK), neproměněná
#   penalta -3, chycená penalta +5.
#   Čas na hřišti: střídání z událostí (`player` = odchází, `assist` =
#   přichází — ověřeno proti sestavám), červená karta = odchod.
#
# Body se počítají s pozicí z API-Football (G/D/M/F). Appka si je stejně
# rozkládá znovu s LETOŠNÍ pozicí z Tattica, protože podle ní se boduje.
# =====================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(purrr); library(tibble); library(stringr)
})

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

SEZONA_HIST <- 2025L                  # 2025 = sezona 25/26
DETAIL <- file.path("data", "detail", sprintf("detail_%d.rds", SEZONA_HIST))
if (!file.exists(DETAIL)) stop("Chybí ", DETAIL, " — spouštěj z adresáře data/")

# Názvy klubů v API-Football -> zkratky Tattica (sezony 23/24–26/27).
# Kluby, které v Tattiku nejsou (sestoupily), dostanou vlastní zkratku;
# v modelu vystupují jen jako soupeři v loňských zápasech.
TYM_KOD <- c(
  "AC Milan" = "MIL", "AS Roma" = "ROM", "Atalanta" = "ATA", "Bologna" = "BOL",
  "Cagliari" = "CAG", "Como" = "COM", "Cremonese" = "CRE", "Empoli" = "EMP",
  "Fiorentina" = "FIO", "Frosinone" = "FRO", "Genoa" = "GEN",
  "Hellas Verona" = "VER", "Inter" = "INT", "Juventus" = "JUV", "Lazio" = "LAZ",
  "Lecce" = "LEC", "Monza" = "MON", "Napoli" = "NAP", "Parma" = "PAR",
  "Pisa" = "PIS", "Salernitana" = "SAL", "Sassuolo" = "SAS", "Torino" = "TOR",
  "Udinese" = "UDI", "Venezia" = "VEN"
)
POZ_API <- c(G = "GK", D = "DEF", M = "MID", F = "FWD")
BODY_GOL     <- c(GK = 8, DEF = 6, MID = 5, FWD = 4)
BODY_CISTE_K <- c(GK = 5, DEF = 5, MID = 1, FWD = 0)

zapasy_raw <- unlist(readRDS(DETAIL), recursive = FALSE)
zapasy_raw <- keep(zapasy_raw, ~ (.x$fixture$status$short %||% "") %in% c("FT", "AET", "PEN"))
message("zápasů v archivu ", SEZONA_HIST, ": ", length(zapasy_raw))

cas_ud <- function(e) (e$time$elapsed %||% NA_integer_) + (e$time$extra %||% 0L) / 100

# =====================================================================
# 1) ZÁPASY
# =====================================================================
hist_zapasy <- map_dfr(zapasy_raw, function(m) tibble(
  fixture_id = m$fixture$id,
  kickoff = as.POSIXct(m$fixture$date, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"),
  kolo = as.integer(str_extract(m$league$round %||% "", "\\d+$")),
  home_api = m$teams$home$name, away_api = m$teams$away$name,
  home_id = m$teams$home$id, away_id = m$teams$away$id,
  home_goals = m$goals$home, away_goals = m$goals$away
)) |>
  mutate(match_date = as.Date(kickoff),
         home = unname(TYM_KOD[home_api]), away = unname(TYM_KOD[away_api]))

chybi <- setdiff(c(hist_zapasy$home_api, hist_zapasy$away_api), names(TYM_KOD))
if (length(chybi)) stop("Doplň zkratky do TYM_KOD: ", paste(unique(chybi), collapse = ", "))
stopifnot(nrow(hist_zapasy) >= 370, !anyDuplicated(hist_zapasy$fixture_id))

hist_tymy <- hist_zapasy |>
  distinct(api_id = home_id, api_nazev = home_api, kod = home) |>
  arrange(kod)
stopifnot(nrow(hist_tymy) == 20)

# =====================================================================
# 2) HRÁČ × ZÁPAS
# =====================================================================
hrac_zapas <- function(m) {
  tymy <- c(m$teams$home$id, m$teams$away$id)
  skore <- setNames(c(m$goals$home, m$goals$away), tymy)
  ev <- m$events %||% list()

  goly <- map_dfr(keep(ev, ~ .x$type == "Goal" && (.x$detail %||% "") != "Missed Penalty"),
                  ~ tibble(tym = .x$team$id, t = cas_ud(.x)))
  if (!nrow(goly)) goly <- tibble(tym = integer(), t = numeric())
  stridani <- map_dfr(keep(ev, ~ .x$type == "subst"),
                      ~ tibble(ven = .x$player$id %||% NA_integer_,
                               dovnitr = .x$assist$id %||% NA_integer_, t = cas_ud(.x)))
  if (!nrow(stridani)) stridani <- tibble(ven = integer(), dovnitr = integer(), t = numeric())
  cervene <- map_dfr(keep(ev, ~ .x$type == "Card" && grepl("Red", .x$detail %||% "")),
                     ~ tibble(hrac = .x$player$id %||% NA_integer_, t = cas_ud(.x)))
  if (!nrow(cervene)) cervene <- tibble(hrac = integer(), t = numeric())

  map_dfr(m$players %||% list(), function(tb) {
    tym <- tb$team$id
    souper <- setdiff(tymy, tym)[1]
    inkasovane <- goly$t[goly$tym != tym]
    map_dfr(tb$players, function(p) {
      s <- p$statistics[[1]]
      pid <- p$player$id
      minuty <- s$games$minutes %||% 0L
      nahradnik <- isTRUE(s$games$substitute)
      t_in  <- if (nahradnik) stridani$t[which(stridani$dovnitr == pid)[1]] else 0
      hral  <- minuty > 0 || (nahradnik && !is.na(t_in))
      if (nahradnik && is.na(t_in) && minuty > 0) t_in <- 90 - minuty
      t_out <- min(c(stridani$t[stridani$ven %in% pid], cervene$t[cervene$hrac %in% pid], Inf))
      na_hristi <- hral & any(inkasovane > t_in & inkasovane <= t_out)
      tibble(
        fixture_id = m$fixture$id, api_id = pid, jmeno = p$player$name %||% NA_character_,
        tym_api = tym,
        pozice_api = s$games$position %||% NA_character_,
        played = hral, started = hral & !nahradnik, subbed_on = hral & nahradnik,
        minutes = as.integer(minuty),
        goals = s$goals$total %||% 0L, assists = s$goals$assists %||% 0L,
        clean_sheets = as.integer(hral && minuty >= 45 && !na_hristi),
        yellow_cards = s$cards$yellow %||% 0L, red_cards = s$cards$red %||% 0L,
        victories = as.integer(hral && skore[[as.character(tym)]] > skore[[as.character(souper)]]),
        missed_penalties = s$penalty$missed %||% 0L,
        saved_penalties = s$penalty$saved %||% 0L,
        rating = suppressWarnings(as.numeric(s$games$rating %||% NA))
      )
    })
  })
}

message("rozkládám hráče po zápasech…")
v_kadru <- map_dfr(zapasy_raw, hrac_zapas) |>
  mutate(across(c(goals, assists, yellow_cards, red_cards, missed_penalties,
                  saved_penalties), ~ coalesce(as.integer(.x), 0L))) |>
  left_join(hist_zapasy |> select(fixture_id, match_date, kolo), by = "fixture_id") |>
  left_join(hist_tymy |> select(tym_api = api_id, tym = kod), by = "tym_api")

# --- doplnění zápasů, kdy hráč NEBYL v kádru -------------------------
# API-Football zná jen hráče v zápasové nominaci. Zraněný hráč tak nemá
# řádek vůbec a průměr na zápas by ho nadhodnotil. Tattico (i FPL) mají
# řádek za každý zápas klubu, takže se doplní nulové řádky za zápasy
# klubu mezi prvním a posledním výskytem hráče v nominaci.
zapasy_tymu <- bind_rows(
  hist_zapasy |> transmute(fixture_id, match_date, kolo, tym = home),
  hist_zapasy |> transmute(fixture_id, match_date, kolo, tym = away)
)
obdobi <- v_kadru |>
  group_by(api_id, tym) |>
  summarise(od = min(match_date), do = max(match_date), .groups = "drop")
doplnene <- obdobi |>
  inner_join(zapasy_tymu, by = "tym", relationship = "many-to-many") |>
  filter(match_date >= od, match_date <= do) |>
  anti_join(v_kadru, by = c("api_id", "fixture_id")) |>
  transmute(fixture_id, api_id, tym, match_date, kolo,
            played = FALSE, started = FALSE, subbed_on = FALSE)

# pozice hráče = nejčastější pozice z nominací
hist_hraci <- v_kadru |>
  filter(!is.na(pozice_api)) |>
  count(api_id, pozice_api) |>
  group_by(api_id) |> slice_max(n, n = 1, with_ties = FALSE) |> ungroup() |>
  transmute(api_id, pozice = unname(POZ_API[pozice_api])) |>
  right_join(
    v_kadru |> count(api_id, jmeno) |> group_by(api_id) |>
      slice_max(n, n = 1, with_ties = FALSE) |> ungroup() |> select(api_id, jmeno),
    by = "api_id") |>
  left_join(v_kadru |> group_by(api_id) |> slice_max(match_date, n = 1, with_ties = FALSE) |>
              ungroup() |> select(api_id, tym), by = "api_id") |>
  left_join(v_kadru |> group_by(api_id) |>
              summarise(zapasu = sum(played), minut = sum(minutes), .groups = "drop"),
            by = "api_id") |>
  mutate(pozice = coalesce(pozice, "MID"))

hist_kola <- bind_rows(v_kadru, doplnene) |>
  select(-tym_api, -jmeno, -pozice_api) |>
  mutate(across(c(minutes, goals, assists, clean_sheets, yellow_cards, red_cards,
                  victories, missed_penalties, saved_penalties), ~ coalesce(.x, 0L))) |>
  left_join(hist_hraci |> select(api_id, pozice), by = "api_id") |>
  mutate(
    points = 2L * started + 1L * subbed_on +
      goals * unname(BODY_GOL[pozice]) + 3L * assists +
      clean_sheets * unname(BODY_CISTE_K[pozice]) + victories -
      if_else(red_cards > 0, 0L, yellow_cards) - 3L * red_cards -
      3L * missed_penalties + 5L * saved_penalties
  ) |>
  arrange(match_date, fixture_id, api_id)

stopifnot(!anyDuplicated(hist_kola[c("api_id", "fixture_id")]),
          !any(is.na(hist_kola$tym)), !any(is.na(hist_kola$points)))

# =====================================================================
saveRDS(hist_zapasy, "data/hist_zapasy.rds")
saveRDS(hist_kola,   "data/hist_kola.rds")
saveRDS(hist_hraci,  "data/hist_hraci.rds")
saveRDS(hist_tymy,   "data/hist_tymy.rds")

message("\n--- HOTOVO ---")
message("zápasů ", SEZONA_HIST, "            : ", nrow(hist_zapasy))
message("hráčů                 : ", nrow(hist_hraci))
message("řádků hráč × zápas    : ", nrow(hist_kola), "  (z toho doplněných mimo nominaci: ",
        nrow(doplnene), ")")
message("čistých kont (GK/DEF) : ", sum(hist_kola$clean_sheets[hist_kola$pozice %in% c("GK", "DEF")]))
message("průměr bodů na start  : ",
        round(mean(hist_kola$points[hist_kola$started]), 2))
message("\nDalší krok: Rscript ../scripty/04_update.R (stáhne letošek a spáruje hráče)")
