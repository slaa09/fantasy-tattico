# =====================================================================
# app.R — Fantasy Premier League: rozhodovací pomůcka
#
# Jeden soubor. Spustitelný přes shiny::runApp() nebo tlačítkem
# "Run App" v RStudiu, z adresáře, kde leží složka data/.
#
# ARCHITEKTURA (stejná jako u Serie A): appka čte RAW výstup stahovacích
# skriptů a join i model si počítá sama při startu / refreshi.
# 02_join.R ani 03_model.R se pro appku spouštět NEMUSÍ.
#
# Vstupní data z 04_update.R (POVINNÉ):
#   data/boot.rds        bootstrap-static (hráči, týmy, kola)
#   data/program.rds     fixtures 26/27
#   data/zive.rds        hráč × kolo, letošní sezona
#   data/cena_log.rds    log změn cen            (volitelné)
#   data/stav_log.rds    log dostupnosti         (volitelné)
#
# Prior z 01_stahovani.R (VOLITELNÉ — bez nich se jede jen na letošku):
#   data/hist_kola.rds, hist_hraci.rds, hist_tymy.rds, hist_zapasy.rds
#
# Balíčky: shiny DT dplyr tidyr purrr tibble stringr
#          ompr ompr.roi ROI.plugin.glpk
# =====================================================================

library(shiny); library(DT)
library(dplyr); library(tidyr); library(purrr); library(tibble); library(stringr)
library(ompr); library(ompr.roi); library(ROI.plugin.glpk)

options(shiny.maxRequestSize = 50 * 1024^2)

# =====================================================================
# PARAMETRY
# =====================================================================
# Všechny jsou ODHADY, ne kalibrované hodnoty. Až bude odehráno 10+ kol,
# dají se doladit křížovou validací: predikuj body v kole t+1 ze stavu
# k t a minimalizuj chybu přes mřížku hodnot. Do té doby výchozí hodnoty.
PAR <- list(
  # --- váhy letošních pozorování ---
  hl_kol       = 4,      # poločas rozpadu vah letošních kol (v kolech)

  # --- váha prioru z 25/26, klesá s odehranými zápasy hráče ---
  # w0(k) = start * max(0, 1 - k/K)^p
  prior_start  = 8,      # váha v ekvivalentu zápasů, při 0 odehraných
  prior_konec  = 19L,    # od tohoto počtu zápasů je váha prioru nulová
  prior_tvar   = 1.5,    # >1 = drží dlouho vysoko, pak spadne rychle

  # --- totéž pro Poissonův model týmů, podle čísla kola ---
  tym_start    = 0.6,    # relativní váha zápasu 25/26 v kole 0
  tym_konec    = 19L,
  tym_tvar     = 1.5,
  hl_tym_dny   = 90,     # poločas rozpadu podle STÁŘÍ zápasu, ve dnech

  # --- horizont ---
  horizont     = 5L,     # kolik nadcházejících kol se agreguje
  rozpad_kolo  = 0.6,    # váha kola v horizontu: rozpad_kolo^offset
  elasticita_ck = 1.0,   # jak silně sílu soupeře promítat do čistých kont

  # --- pravidla FPL ---
  rozpocet     = 100.0,  # £m
  kadr         = c(GK = 2L, DEF = 5L, MID = 5L, FWD = 3L),
  xi_velikost  = 11L,
  max_z_klubu  = 3L,
  cena_hitu    = 4,      # FPL: -4 body za přestup nad rámec volných
                         # (Tattico má -5; tohle je jiná hra, nepřebírat)

  # --- řazení návrhů přestupů ---
  # Přestupy se řadí podle zisku přes celý horizont (XI přepočtené na vážené
  # body horizontu), ne podle jednoho kola. Zisk za příští kolo je jen
  # informativní sloupec.
  n_alt            = 12L,  # kolik alternativ nabídnout pod každým slotem
  max_kandidatu    = 25L,  # ořez na pozici, ať je přepočet XI únosný
  min_kol          = 0L    # práh odehraných kol pro vstup do poolu
)

BODY_GOL     <- c(GK = 6, DEF = 6, MID = 5, FWD = 4)
BODY_CISTE_K <- c(GK = 4, DEF = 4, MID = 1, FWD = 0)
PRAH_DEFCON  <- c(GK = Inf, DEF = 10, MID = 12, FWD = 12)
POZICE       <- c(`1` = "GK", `2` = "DEF", `3` = "MID", `4` = "FWD")
POZ_PORADI   <- c("GK", "DEF", "MID", "FWD")

# Všechny legální formace XI (bez brankáře, ten je vždy právě jeden).
FORMACE <- expand_grid(DEF = 3:5, MID = 2:5, FWD = 1:3) |>
  filter(DEF + MID + FWD == 10L)

# =====================================================================
# POMOCNÉ FUNKCE
# =====================================================================
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Doplní chybějící sloupce výchozí hodnotou. Chybějící sloupec má padnout
# na kontrole rozkladu bodů, ne na "object not found" uprostřed mutate().
doplnit <- function(d, sloupce, vychozi = 0) {
  for (s in setdiff(sloupce, names(d))) d[[s]] <- vychozi
  d
}

SLOTY    <- unlist(lapply(POZ_PORADI, function(p) paste0(p, seq_len(PAR$kadr[[p]]))))
slot_poz <- function(s) str_remove(s, "[0-9]+$")

# Pravděpodobnosti výsledku zápasu ze dvou nezávislých Poissonů. Nezávislost
# je aproximace (nízké remízy jsou ve skutečnosti o trochu častější), pro
# porovnání rozpisu to nehraje roli.
pravdepodobnosti_zapasu <- function(lh, la, maxg = 12L) {
  if (is.na(lh) || is.na(la)) return(list(h = NA_real_, d = NA_real_, a = NA_real_))
  m <- outer(dpois(0:maxg, lh), dpois(0:maxg, la))   # řádky = góly domácích
  list(h = sum(m[lower.tri(m)]), d = sum(diag(m)), a = sum(m[upper.tri(m)]))
}

# Nastavení DataTables pro telefon. `prio` = priorita sloupce (1 = zůstane
# viditelný nejdéle, vyšší se na úzké obrazovce schová dřív).
resp_options <- function(prio, pageLength = 15) {
  list(
    responsive = TRUE, dom = "tip", pageLength = pageLength,
    pagingType = "simple", order = list(),
    columnDefs = lapply(seq_along(prio), function(i)
      list(responsivePriority = prio[i], targets = i - 1))
  )
}

dny_cs <- c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")
fmt_cas <- function(t) {
  l <- as.POSIXlt(t, tz = "Europe/Prague")
  sprintf("%s %d %s, %02d:%02d", dny_cs[l$wday + 1], l$mday, month.abb[l$mon + 1], l$hour, l$min)
}
fmt_zbyva <- function(t) {
  s <- as.numeric(difftime(t, Sys.time(), units = "secs"))
  if (is.na(s)) return("")
  if (s <= 0) return("already passed")
  sprintf("in %d d %d h %d min", as.integer(s %/% 86400),
          as.integer((s %% 86400) %/% 3600), as.integer((s %% 3600) %/% 60))
}

# Váha prioru v závislosti na počtu odehraných zápasů / kol.
vaha_prioru <- function(k, start, K, p) start * pmax(0, 1 - k / K)^p

# Prodejní cena podle pravidel FPL: z NÁRŮSTU ceny dostaneš jen polovinu
# zaokrouhlenou dolů na 0,1; proti poklesu ochranu nemáš.
# Pozor: tohle je rozdíl proti Tatticu, kde se prodává za aktuální cenu.
prodejni_cena <- function(nakup, nyni) {
  n10 <- round(nakup * 10); a10 <- round(nyni * 10)
  ifelse(a10 > n10, n10 + (a10 - n10) %/% 2L, a10) / 10
}

# Rozklad bodů FPL na složky. Ověřeno na 29 757 řádcích sezony 25/26
# (residuum total_points - body_slozky == 0 na každém řádku).
STATY_BODY <- c("minutes", "goals_scored", "assists", "clean_sheets",
                "goals_conceded", "saves", "penalties_missed",
                "penalties_saved", "yellow_cards", "red_cards",
                "own_goals", "bonus", "defensive_contribution")

rozloz_body <- function(d) {
  d <- doplnit(d, c(STATY_BODY, "total_points"))
  d |>
    mutate(across(all_of(c(STATY_BODY, "total_points")),
                  ~ coalesce(as.numeric(.x), 0))) |>
    mutate(
      b_nastup      = case_when(minutes >= 60 ~ 2, minutes > 0 ~ 1, TRUE ~ 0),
      b_goly        = goals_scored * unname(BODY_GOL[pozice]),
      b_asistence   = assists * 3,
      b_ciste_konto = clean_sheets * unname(BODY_CISTE_K[pozice]),
      b_obdrzene    = if_else(pozice %in% c("GK", "DEF"), -(goals_conceded %/% 2), 0),
      b_zakroky     = if_else(pozice == "GK", saves %/% 3, 0),
      b_penalty     = -2 * penalties_missed + 5 * penalties_saved,
      b_karty       = -1 * yellow_cards - 3 * red_cards,
      b_vlastni     = -2 * own_goals,
      b_defcon      = if_else(defensive_contribution >= unname(PRAH_DEFCON[pozice]), 2, 0),
      b_bonus       = bonus,
      body_slozky   = b_nastup + b_goly + b_asistence + b_ciste_konto +
                      b_obdrzene + b_zakroky + b_penalty + b_karty +
                      b_vlastni + b_defcon + b_bonus
    )
}

# Složky, které se v modelu průměrují z historie. Čisté konto a obdržené
# góly tu NEJSOU — ty jdou přímo z Poissonova modelu, protože jsou to
# primárně týmové události.
SLOZKY_HRAC <- c("b_nastup", "b_goly", "b_asistence", "b_penalty",
                 "b_karty", "b_vlastni", "b_defcon", "b_bonus", "b_zakroky")

# =====================================================================
# NAČTENÍ DAT
# =====================================================================
nacti_data <- function() {
  vyzaduj <- function(f) {
    p <- file.path("data", f)
    if (!file.exists(p)) stop("Missing ", p, " — run 04_update.R first", call. = FALSE)
    readRDS(p)
  }
  volitelne <- function(f) {
    p <- file.path("data", f)
    if (file.exists(p)) readRDS(p) else NULL
  }

  boot    <- vyzaduj("boot.rds")
  program <- vyzaduj("program.rds")
  zive    <- vyzaduj("zive.rds")

  if (!is.data.frame(boot$elements) || nrow(boot$elements) == 0)
    stop("boot.rds contains no players — re-run 04_update.R", call. = FALSE)
  if (!is.data.frame(zive) || !all(c("GW", "element") %in% names(zive)))
    zive <- tibble(GW = integer(), element = integer())

  list(
    boot = boot, program = program, zive = zive,
    stazeno = file.mtime(file.path("data", "boot.rds")),
    cena_log = volitelne("cena_log.rds"),
    stav_log = volitelne("stav_log.rds"),
    hist_kola  = volitelne("hist_kola.rds"),
    hist_hraci = volitelne("hist_hraci.rds"),
    hist_tymy  = volitelne("hist_tymy.rds"),
    hist_zapasy = volitelne("hist_zapasy.rds")
  )
}

# =====================================================================
# PŘÍPRAVA — join + model, vše live
# =====================================================================
priprav <- function(RAW, par = PAR) {
  boot <- RAW$boot; program <- RAW$program; zive <- RAW$zive
  zpravy <- character()

  # -------------------------------------------------------------------
  # 0) TÝMY — klíč je `code`, stabilní napříč sezonami.
  #    `id` se každou sezonu přečísluje podle abecedy.
  # -------------------------------------------------------------------
  ma_hist <- !is.null(RAW$hist_kola) && !is.null(RAW$hist_hraci) &&
             !is.null(RAW$hist_tymy) && !is.null(RAW$hist_zapasy)

  db_tymy <- if (ma_hist) {
    full_join(
      RAW$hist_tymy |> transmute(code, id_hist = id, nazev_hist = short_name),
      boot$teams    |> transmute(code, id_akt = id, nazev_akt = short_name),
      by = "code"
    )
  } else {
    boot$teams |> transmute(code, id_akt = id, nazev_akt = short_name,
                            id_hist = NA_integer_, nazev_hist = NA_character_)
  }

  db_tymy <- db_tymy |>
    mutate(nazev = coalesce(nazev_akt, nazev_hist),
           v_lize_loni = !is.na(id_hist), v_lize_letos = !is.na(id_akt))

  tym_akt  <- setNames(db_tymy$nazev, db_tymy$id_akt)
  tym_hist <- setNames(db_tymy$nazev, db_tymy$id_hist)

  # Dědění: o podobnosti konkrétního nováčka a konkrétního sestupujícího
  # nevíme nic, takže nováček nedědí po jednom týmu. Každý zápas
  # sestupujícího v loňské sezoně se rozpočítá rovným dílem mezi všechny
  # nováčky (viz rozprostri_dedeni níže) — nováček tak vstupuje do Poissona
  # s PRŮMĚREM sestupujících a s menší vahou než plnohodnotný tým.
  novacci     <- db_tymy |> filter(v_lize_letos, !v_lize_loni)  |> pull(nazev) |> sort()
  sestupujici <- db_tymy |> filter(!v_lize_letos, v_lize_loni) |> pull(nazev) |> sort()

  rozprostri_dedeni <- function(v) {
    if (!length(novacci) || !length(sestupujici)) return(mutate(v, vaha_dedeni = 1))
    v |>
      mutate(.id = row_number(),
             home_n = map(home, \(x) if (x %in% sestupujici) novacci else x),
             away_n = map(away, \(x) if (x %in% sestupujici) novacci else x)) |>
      unnest(home_n) |> unnest(away_n) |>
      filter(home_n != away_n) |>                     # zápas nováčka sám se sebou nedává smysl
      group_by(.id) |> mutate(vaha_dedeni = 1 / n()) |> ungroup() |>
      mutate(home = home_n, away = away_n) |>
      select(-home_n, -away_n, -.id)
  }

  # -------------------------------------------------------------------
  # 1) KOLA — které je aktuální, které příští
  # -------------------------------------------------------------------
  udalosti <- boot$events |>
    doplnit("data_checked", NA) |> doplnit("deadline_time", NA_character_) |>
    doplnit(c("is_current", "is_next", "finished"), FALSE)
  kola_hotova <- udalosti |>
    mutate(uzavreno = coalesce(as.logical(data_checked), finished)) |>
    filter(uzavreno) |> pull(id)
  akt_kolo <- if (length(kola_hotova)) max(kola_hotova) else 0L

  pristi_kolo <- {
    k <- udalosti |> filter(coalesce(is_next, FALSE)) |> pull(id)
    if (length(k)) min(k) else min(akt_kolo + 1L, 38L)
  }

  # Uzávěrky: deadline_time je v UTC, zobrazuje se v pražském čase.
  cas_uzaverky <- function(k) {
    t <- as.POSIXct(udalosti$deadline_time[udalosti$id == k][1],
                    format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    t
  }
  bezici <- udalosti |> filter(coalesce(is_current, FALSE), !coalesce(finished, FALSE)) |> pull(id)
  bezici_kolo <- if (length(bezici)) min(bezici) else NA_integer_
  uzaverka_pristi <- cas_uzaverky(pristi_kolo)
  uzaverka_bezici <- if (is.na(bezici_kolo)) as.POSIXct(NA) else cas_uzaverky(bezici_kolo)

  # -------------------------------------------------------------------
  # 2) VÝSLEDKY — letošní dohrané + loňská sezona jako prior
  # -------------------------------------------------------------------
  vysledky_akt <- program |>
    filter(coalesce(finished, FALSE), !is.na(team_h_score)) |>
    transmute(match_date = as.Date(substr(kickoff_time, 1, 10)),
              home = unname(tym_akt[as.character(team_h)]),
              away = unname(tym_akt[as.character(team_a)]),
              home_goals = team_h_score, away_goals = team_a_score,
              prior = FALSE, vaha_dedeni = 1)

  w_minula <- vaha_prioru(akt_kolo, par$tym_start, par$tym_konec, par$tym_tvar)

  vysledky_hist <- if (ma_hist && w_minula > 0) {
    RAW$hist_zapasy |>
      filter(!is.na(team_h_score)) |>
      transmute(match_date = as.Date(substr(kickoff_time, 1, 10)),
                home = unname(tym_hist[as.character(team_h)]),
                away = unname(tym_hist[as.character(team_a)]),
                home_goals = team_h_score, away_goals = team_a_score,
                prior = TRUE) |>
      filter(!is.na(home), !is.na(away)) |>
      rozprostri_dedeni()
  } else tibble()

  db_vysledky <- bind_rows(vysledky_akt, vysledky_hist) |>
    filter(!is.na(home), !is.na(away))

  if (nrow(db_vysledky) < 20)
    stop("Too few played matches (", nrow(db_vysledky),
         ") for the Poisson model. Without 2025/26 data this works only after a few gameweeks.", call. = FALSE)

  # -------------------------------------------------------------------
  # 3) POISSONŮV MODEL SÍLY TÝMŮ
  # -------------------------------------------------------------------
  # goals ~ attack + defence + home, váhy = exponenciální rozpad podle
  # STÁŘÍ ZÁPASU (ne čísla kola — dohrávky by jinak dostaly váhu podle
  # kola, ke kterému formálně patří), u loňských zápasů ještě × w_minula.
  tymy <- sort(unique(c(db_vysledky$home, db_vysledky$away)))
  DNES <- Sys.Date()

  goal_frame <- bind_rows(
    db_vysledky |> transmute(match_date, prior, vaha_dedeni, attack_id = home,
                             defence_id = away, home = 1L, goals = home_goals),
    db_vysledky |> transmute(match_date, prior, vaha_dedeni, attack_id = away,
                             defence_id = home, home = 0L, goals = away_goals)
  ) |>
    mutate(
      weight = 0.5 ^ (as.numeric(DNES - match_date) / par$hl_tym_dny),
      weight = weight * if_else(prior, w_minula, 1) * coalesce(vaha_dedeni, 1),
      weight = weight / max(weight),
      across(c(attack_id, defence_id), ~ factor(.x, levels = tymy))
    ) |>
    filter(weight > 1e-8)

  poiss <- glm(goals ~ attack_id + defence_id + home,
               family = poisson(), weights = weight, data = goal_frame)

  # --- horizont nadcházejících kol ---
  horizont <- program |>
    filter(!is.na(event), event >= pristi_kolo,
           event < pristi_kolo + par$horizont) |>
    transmute(kolo = event,
              match_date = as.Date(substr(kickoff_time, 1, 10)),
              home = unname(tym_akt[as.character(team_h)]),
              away = unname(tym_akt[as.character(team_a)]))

  if (nrow(horizont) == 0)
    stop("No upcoming gameweeks in the fixture list — is the season over?", call. = FALSE)

  fx <- bind_rows(
    horizont |> transmute(kolo, match_date, tym = home, souper = away, home = 1L),
    horizont |> transmute(kolo, match_date, tym = away, souper = home, home = 0L)
  ) |>
    mutate(attack_id  = factor(tym,    levels = tymy),
           defence_id = factor(souper, levels = tymy))

  if (any(is.na(fx$attack_id)) || any(is.na(fx$defence_id)))
    stop("A team from the fixture list is missing from the Poisson model — check promoted-team inheritance.",
         call. = FALSE)

  fx$xg <- predict(poiss, newdata = fx, type = "response")

  prognoza <- fx |>
    left_join(fx |> select(kolo, match_date, tym, souper, xg_souper = xg),
              by = c("kolo", "match_date", "tym" = "souper", "souper" = "tym")) |>
    transmute(
      tym, souper, kolo, match_date, doma = home == 1L,
      xgf = xg, xga = xg_souper,
      p_ciste_konto = dpois(0, xg_souper),
      # Očekávaná srážka za obdržené góly: -1 bod za každé DVA obdržené.
      # E[floor(GC/2)] pod Poissonem, NE floor(E[GC]/2) — Jensen.
      e_srazka_gc = map_dbl(xg_souper, ~ sum((0:15 %/% 2) * dpois(0:15, .x)))
    ) |>
    mutate(vaha_kolo = par$rozpad_kolo ^ (kolo - pristi_kolo))

  # Normalizační konstanta, aby `zapasu_h` vyšlo 1 u týmu s jedním
  # zápasem v každém kole horizontu.
  norma <- sum(par$rozpad_kolo ^ (0:(par$horizont - 1L)))

  zapasy_view <- prognoza |>
    filter(doma) |>
    transmute(kolo, match_date, home = tym, away = souper,
              xg_home = xgf, xg_away = xga) |>
    rowwise() |>
    mutate(p = list(pravdepodobnosti_zapasu(xg_home, xg_away)),
           p_home = p$h, p_draw = p$d, p_away = p$a) |>
    ungroup() |>
    select(-p) |>
    mutate(total_xg = xg_home + xg_away) |>
    arrange(kolo, desc(total_xg))

  tym_metriky <- prognoza |>
    group_by(tym) |>
    summarise(zapasu_h = sum(vaha_kolo) / norma,
              xgf_h = weighted.mean(xgf, vaha_kolo),
              xga_h = weighted.mean(xga, vaha_kolo),
              pck_h = weighted.mean(p_ciste_konto, vaha_kolo),
              egc_h = weighted.mean(e_srazka_gc, vaha_kolo),
              .groups = "drop") |>
    left_join(
      prognoza |> filter(kolo == pristi_kolo) |>
        group_by(tym) |>
        summarise(zapasu_n = n(),
                  souper_n = paste0(souper, if_else(doma, " (D)", " (V)"), collapse = " + "),
                  xgf_n = mean(xgf), xga_n = mean(xga),
                  pck_n = mean(p_ciste_konto), egc_n = mean(e_srazka_gc),
                  .groups = "drop"),
      by = "tym"
    ) |>
    mutate(zapasu_n = coalesce(zapasu_n, 0L),          # volné kolo = 0 zápasů
           souper_n = coalesce(souper_n, "—"))

  # -------------------------------------------------------------------
  # 4) HRÁČI — kartotéka 26/27
  # -------------------------------------------------------------------
  el <- boot$elements |> doplnit(c("news", "selected_by_percent"), NA_character_)

  db_hraci <- el |>
    transmute(
      code, element = id, hrac = web_name,
      jmeno = paste(first_name, second_name),
      pozice = unname(POZICE[as.character(element_type)]),
      tym    = unname(tym_akt[as.character(team)]),
      cena   = now_cost / 10,
      status,
      p_hraje = case_when(
        !is.na(chance_of_playing_next_round) ~ chance_of_playing_next_round / 100,
        status == "a" ~ 1, TRUE ~ 0),
      zprava = coalesce(str_squish(news), ""),
      vlastni_pct = suppressWarnings(as.numeric(selected_by_percent))
    ) |>
    filter(!is.na(pozice), !is.na(tym))        # vyhodí i element_type 5 (manažer)

  # -------------------------------------------------------------------
  # 5) LETOŠNÍ FORMA — složky bodů na ZÁPAS, exponenciálně vážené
  # -------------------------------------------------------------------
  # /event/{gw}/live/ dává statistiky sečtené za KOLO. Normalizace na
  # zápas je v DENOMINÁTORU: do `w_sum` se přičítá w × počet zápasů týmu
  # v kole, zatímco do čitatele jde součet za celé kolo. Pro aditivní
  # složky (góly, asistence) to dá správný průměr na zápas.
  #
  # U dvojkol je to u PRAHOVÝCH složek aproximace: FPL dá za dva starty
  # 2+2 = 4 body za nástup, ale endpoint vrátí sečtené minuty (180), z
  # nichž rozklad spočítá jen 2. Stejně u prahu DEFCON. Postihuje to
  # ~1,4 % řádků. Loňská data tím netrpí — archiv je per zápas.
  zapasu_v_kole <- bind_rows(
    program |> filter(!is.na(event)) |> transmute(GW = event, tym_id = team_h),
    program |> filter(!is.na(event)) |> transmute(GW = event, tym_id = team_a)
  ) |> count(GW, tym_id, name = "zapasu_kolo")

  akt <- if (nrow(zive) > 0) {
    zive |>
      inner_join(el |> transmute(element = id, code, tym_id = team,
                                 pozice = unname(POZICE[as.character(element_type)])),
                 by = "element") |>
      filter(pozice %in% names(BODY_GOL)) |>
      left_join(zapasu_v_kole, by = c("GW", "tym_id")) |>
      mutate(zapasu_kolo = pmax(coalesce(zapasu_kolo, 1L), 1L)) |>
      rozloz_body() |>
      mutate(w = 0.5 ^ ((akt_kolo - GW) / par$hl_kol)) |>
      group_by(code) |>
      summarise(
        kol      = n(),
        odehral  = sum(minutes > 0),
        w_sum    = sum(w * zapasu_kolo),
        across(all_of(SLOZKY_HRAC), ~ sum(w * .x), .names = "s_{.col}"),
        s_minuty = sum(w * minutes),
        body_letos = sum(total_points),
        .groups  = "drop"
      )
  } else {
    tibble(code = integer(), kol = integer(), odehral = integer(), w_sum = numeric())
  }

  # -------------------------------------------------------------------
  # 6) PRIOR z 25/26 — složky na zápas
  # -------------------------------------------------------------------
  # Archiv je per ZÁPAS (ne per kolo), takže tady žádná aproximace není.
  prior <- if (ma_hist) {
    RAW$hist_kola |>
      select(element, GW, pozice = position, any_of(c(STATY_BODY, "total_points"))) |>
      filter(pozice %in% names(BODY_GOL)) |>
      rozloz_body() |>
      inner_join(RAW$hist_hraci |> select(element = id, code), by = "element") |>
      group_by(code) |>
      summarise(across(all_of(SLOZKY_HRAC), ~ mean(.x), .names = "p_{.col}"),
                p_minuty = mean(minutes),
                p_n = n(), .groups = "drop")
  } else {
    tibble(code = integer(), p_n = integer())
  }

  # Nováčci bez vlastní historie dostanou PRŮMĚR POZICE, ne nulu —
  # smršťování k nule je systematicky podceňovalo.
  # Zdroj průměru: primárně 25/26; když loňská data chybí, spočítá se
  # z letošních (převedených na zápas). Bez obojího prior neexistuje
  # a w0 se nastaví na nulu, aby se nesmršťovalo k nule.
  zdroj_poz <- if (nrow(prior) > 0) {
    prior |> select(code, starts_with("p_b_"), p_minuty)
  } else if (nrow(akt) > 0 && "w_sum" %in% names(akt)) {
    akt |>
      filter(w_sum > 0) |>
      mutate(across(c(starts_with("s_b_"), s_minuty), ~ .x / w_sum)) |>
      select(code, starts_with("s_b_"), s_minuty) |>
      rename_with(~ str_replace(.x, "^s_", "p_"), -code)
  } else tibble(code = integer())

  prior_poz <- if (ncol(zdroj_poz) > 1) {
    zdroj_poz |>
      inner_join(db_hraci |> select(code, pozice), by = "code") |>
      group_by(pozice) |>
      summarise(across(-code, ~ mean(.x, na.rm = TRUE)), .groups = "drop") |>
      rename_with(~ paste0(.x, "_poz"), -pozice)
  } else {
    db_hraci |> distinct(pozice)
  }

  ma_prior <- ncol(prior_poz) > 1

  # -------------------------------------------------------------------
  # 7) SMRŠŤOVÁNÍ A PROJEKCE
  # -------------------------------------------------------------------
  smrst <- function(suma, w_sum, prior_hod, w0) {
    den <- w0 + w_sum
    if_else(den > 0, (w0 * coalesce(prior_hod, 0) + coalesce(suma, 0)) / den, 0)
  }

  pool <- db_hraci |>
    left_join(akt, by = "code") |>
    left_join(prior, by = "code") |>
    left_join(prior_poz, by = "pozice") |>
    mutate(
      kol     = coalesce(kol, 0L),
      odehral = coalesce(odehral, 0L),
      w_sum   = coalesce(w_sum, 0),
      ma_historii = !is.na(p_n),
      w0 = if (ma_prior)
             vaha_prioru(odehral, par$prior_start, par$prior_konec, par$prior_tvar)
           else 0
    )

  # Fallback každé priorové složky na průměr pozice + smrštění.
  for (s in c(SLOZKY_HRAC, "minuty")) {
    p_col  <- if (s == "minuty") "p_minuty" else paste0("p_", s)
    pp_col <- paste0(p_col, "_poz")
    s_col  <- if (s == "minuty") "s_minuty" else paste0("s_", s)
    e_col  <- if (s == "minuty") "e_minuty" else paste0("e_", s)
    if (!p_col  %in% names(pool)) pool[[p_col]]  <- NA_real_
    if (!pp_col %in% names(pool)) pool[[pp_col]] <- NA_real_
    if (!s_col  %in% names(pool)) pool[[s_col]]  <- 0
    pool[[p_col]] <- coalesce(pool[[p_col]], pool[[pp_col]])
    pool[[e_col]] <- smrst(pool[[s_col]], pool$w_sum, pool[[p_col]], pool$w0)
  }

  liga_xgf_h <- mean(tym_metriky$xgf_h); liga_xgf_n <- mean(tym_metriky$xgf_n)
  liga_xga_h <- mean(tym_metriky$xga_h); liga_xga_n <- mean(tym_metriky$xga_n)

  pool <- pool |>
    inner_join(tym_metriky, by = "tym") |>
    mutate(
      af_h = xgf_h / liga_xgf_h, af_n = xgf_n / liga_xgf_n,   # škála útoku
      sf_h = xga_h / liga_xga_h, sf_n = xga_n / liga_xga_n,   # škála zákroků GK

      ck_h = unname(BODY_CISTE_K[pozice]) * pck_h ^ par$elasticita_ck,
      ck_n = unname(BODY_CISTE_K[pozice]) * pck_n ^ par$elasticita_ck,
      gc_h = if_else(pozice %in% c("GK", "DEF"), -egc_h, 0),
      gc_n = if_else(pozice %in% c("GK", "DEF"), -egc_n, 0),

      # body na ZÁPAS
      zap_h = e_b_nastup + e_b_karty + e_b_vlastni + e_b_defcon + e_b_bonus +
              ck_h + gc_h + (e_b_goly + e_b_asistence + e_b_penalty) * af_h +
              e_b_zakroky * sf_h,
      zap_n = e_b_nastup + e_b_karty + e_b_vlastni + e_b_defcon + e_b_bonus +
              ck_n + gc_n + (e_b_goly + e_b_asistence + e_b_penalty) * af_n +
              e_b_zakroky * sf_n,

      # body na KOLO = na zápas x počet zápasů v kole x p(nastoupí)
      proj_h = zap_h * zapasu_h * p_hraje,
      proj_n = zap_n * zapasu_n * p_hraje,
      hodnota = if_else(cena > 0, proj_h / cena, 0),
      kod = as.character(code),
      nedostupny = status != "a"
    ) |>
    filter(kol >= par$min_kol)

  # -------------------------------------------------------------------
  # 8) Kontrola rozkladu bodů na letošních datech
  # -------------------------------------------------------------------
  kontrola <- if (nrow(zive) > 0) {
    k <- zive |>
      inner_join(el |> transmute(element = id, tym_id = team,
                                 pozice = unname(POZICE[as.character(element_type)])),
                 by = "element") |>
      filter(pozice %in% names(BODY_GOL)) |>
      left_join(zapasu_v_kole, by = c("GW", "tym_id")) |>
      rozloz_body() |>
      mutate(dvojkolo = coalesce(zapasu_kolo, 1L) > 1L,
             residuum = total_points - body_slozky)
    list(radku = nrow(k), sedi = sum(k$residuum == 0),
         nesedi_dvojkolo = sum(k$residuum != 0 & k$dvojkolo),
         nesedi_skutecne = sum(k$residuum != 0 & !k$dvojkolo))
  } else list(radku = 0, sedi = 0, nesedi_dvojkolo = 0, nesedi_skutecne = 0)

  if (kontrola$nesedi_skutecne > 0)
    zpravy <- c(zpravy, sprintf(
      "Point breakdown does not match on %d rows outside double gameweeks — FPL probably changed the rules. Projections still use last season's constants.",
      kontrola$nesedi_skutecne))
  if (!ma_hist)
    zpravy <- c(zpravy, "2025/26 data (hist_*.rds) missing — running on this season only, no prior.")
  if (length(novacci) > 0 && length(sestupujici) == 0)
    zpravy <- c(zpravy, "Promoted teams found but no relegated ones in the data — the Poisson model has no prior for them.")

  list(
    pool = pool, tym_metriky = tym_metriky, prognoza = prognoza,
    zapasy_view = zapasy_view, norma_h = norma,
    db_hraci = db_hraci, novacci = novacci, sestupujici = sestupujici, poiss = poiss,
    akt_kolo = akt_kolo, pristi_kolo = pristi_kolo,
    bezici_kolo = bezici_kolo, uzaverka_pristi = uzaverka_pristi,
    uzaverka_bezici = uzaverka_bezici, stazeno = RAW$stazeno,
    w_minula = w_minula, ma_historii = ma_hist,
    kontrola = kontrola, zpravy = zpravy,
    cena_log = RAW$cena_log, stav_log = RAW$stav_log
  )
}

# =====================================================================
# OPTIMALIZACE
# =====================================================================
# Kádr: MIP (knapsack s limitem na pozice i kluby, ručně neřešitelné).
vyber_kadr <- function(pool, kriterium = "proj_h", rozpocet = PAR$rozpocet,
                       fixni = NULL, vyloucit = integer(0)) {
  fix <- if (is.null(fixni)) pool[0, ] else fixni
  d <- pool |>
    filter(!is.na(cena), !is.na(.data[[kriterium]]),
           !code %in% fix$code, !code %in% vyloucit)

  zbyv_rozp <- rozpocet - sum(fix$cena)
  if (zbyv_rozp < 0) stop("Locked players alone exceed the budget.", call. = FALSE)

  zbyv_kadr <- PAR$kadr - table(factor(fix$pozice, levels = names(PAR$kadr)))
  if (any(zbyv_kadr < 0)) stop("Too many locked players in one position.", call. = FALSE)
  if (sum(zbyv_kadr) == 0) return(fix)

  kluby <- unique(c(d$tym, fix$tym))
  poc_fix <- table(factor(fix$tym, levels = kluby))

  n <- nrow(d)
  if (n == 0) stop("Player pool is empty.", call. = FALSE)
  val <- d[[kriterium]]; cena <- d$cena; poz <- d$pozice; klub <- d$tym

  m <- MIPModel() |>
    add_variable(x[i], i = 1:n, type = "binary") |>
    set_objective(sum_over(val[i] * x[i], i = 1:n), "max") |>
    add_constraint(sum_over(cena[i] * x[i], i = 1:n) <= zbyv_rozp) |>
    add_constraint(sum_over(x[i], i = 1:n, poz[i] == p) == as.integer(zbyv_kadr[[p]]),
                   p = names(PAR$kadr)) |>
    add_constraint(sum_over(x[i], i = 1:n, klub[i] == cl) <=
                     PAR$max_z_klubu - as.integer(poc_fix[cl]), cl = kluby)

  res <- solve_model(m, with_ROI(solver = "glpk"))
  if (solver_status(res) != "success")
    stop("No feasible squad. Try a higher budget or release some locked players.",
         call. = FALSE)
  bind_rows(fix, d[get_solution(res, x[i]) |> filter(value > 0.5) |> pull(i), ])
}

# XI + kapitán: ÚPLNÝM VÝČTEM, ne MIP.
# Formací je jen 8 a v rámci formace je optimální vzít nejlepší hráče na
# každé pozici, takže výčet dává PŘESNĚ stejné řešení jako MIP a je
# řádově rychlejší. To je podstatné, protože záložka Přestupy tuhle
# funkci volá stokrát za sebou.
vyber_xi <- function(kadr, kriterium = "proj_n") {
  v <- kadr[[kriterium]]
  kadr <- kadr |> mutate(.v = v)
  gk <- kadr |> filter(pozice == "GK") |> slice_max(.v, n = 1, with_ties = FALSE)
  if (nrow(gk) == 0) stop("The squad has no goalkeeper.", call. = FALSE)

  nej <- function(p, k) if (k <= 0) kadr[0, ] else
    kadr |> filter(pozice == p) |> slice_max(.v, n = k, with_ties = FALSE)

  nej_val <- -Inf; nej_xi <- NULL
  for (r in seq_len(nrow(FORMACE))) {
    f <- FORMACE[r, ]
    d <- nej("DEF", f$DEF); m <- nej("MID", f$MID); u <- nej("FWD", f$FWD)
    if (nrow(d) < f$DEF || nrow(m) < f$MID || nrow(u) < f$FWD) next
    xi <- bind_rows(gk, d, m, u)
    val <- sum(xi$.v) + max(xi$.v)              # kapitán = 2x
    if (val > nej_val) { nej_val <- val; nej_xi <- xi }
  }
  if (is.null(nej_xi)) stop("No legal XI can be formed from this squad.", call. = FALSE)

  kap <- nej_xi |> slice_max(.v, n = 1, with_ties = FALSE)
  lav <- kadr |> filter(!code %in% nej_xi$code)

  list(
    sestava = nej_xi |> arrange(factor(pozice, POZ_PORADI), desc(.v)) |> select(-.v),
    # lavička: brankář zvlášť, pak pořadí automatického střídání
    lavicka = bind_rows(lav |> filter(pozice == "GK"),
                        lav |> filter(pozice != "GK") |> arrange(desc(.v))) |> select(-.v),
    kapitan = kap |> select(-.v),
    body    = nej_val
  )
}

# Value of the best XI + captain from position/value vectors. Same result as
# vyber_xi()$body but without dplyr — it is called thousands of times in the
# transfer search.
F_DEF <- FORMACE$DEF; F_MID <- FORMACE$MID; F_FWD <- FORMACE$FWD
xi_body <- function(poz, v) {
  g <- sort(v[poz == "GK"],  decreasing = TRUE)
  d <- sort(v[poz == "DEF"], decreasing = TRUE)
  m <- sort(v[poz == "MID"], decreasing = TRUE)
  u <- sort(v[poz == "FWD"], decreasing = TRUE)
  if (!length(g)) return(NA_real_)
  cd <- c(0, cumsum(d)); cm <- c(0, cumsum(m)); cu <- c(0, cumsum(u))
  nej <- -Inf
  for (r in seq_along(F_DEF)) {
    if (F_DEF[r] > length(d) || F_MID[r] > length(m) || F_FWD[r] > length(u)) next
    nej <- max(nej, g[1] + cd[F_DEF[r] + 1] + cm[F_MID[r] + 1] + cu[F_FWD[r] + 1])
  }
  if (!is.finite(nej)) return(NA_real_)
  # captain = best player of the XI; the best of each position is always in it
  nej + max(g[1], d[1], m[1], u[1], na.rm = TRUE)
}

# Transfer suggestions: every legal 1-for-1 swap, scored by recomputing the
# whole XI. RANKING is by gain over the HORIZON (criterion proj_h, i.e. an XI
# built from weighted points of the upcoming gameweeks), converted to points:
# proj_h is a weighted AVERAGE per gameweek, so it is multiplied by the sum of
# the horizon weights (`norma`). Only then is it comparable with the one-off
# -4 for a hit.
navrhni_prestupy <- function(kadr, pool, banka = 0, norma = 1, par = PAR) {
  poz <- kadr$pozice
  zaklad_n <- xi_body(poz, kadr$proj_n)
  zaklad_h <- xi_body(poz, kadr$proj_h)
  poc_klub <- kadr |> count(tym, name = "n_klub")

  flag <- function(status, p) if_else(p < 1, sprintf(" · ⚠ %s %d%%", toupper(status), round(100 * p)), "")

  map_dfr(seq_len(nrow(kadr)), function(i) {
    ven <- kadr[i, ]
    # coalesce, not %||% — the `nakup` column may exist and be NA
    nakup <- if ("nakup" %in% names(ven)) coalesce(ven$nakup, ven$cena) else ven$cena
    cena_ven <- prodejni_cena(nakup, ven$cena)

    kand <- pool |>
      filter(pozice == ven$pozice, !code %in% kadr$code,
             cena <= cena_ven + banka) |>
      left_join(poc_klub, by = "tym") |>
      mutate(n_klub = coalesce(n_klub, 0L)) |>
      # max 3 per club; an outgoing player from the same club frees the slot
      filter(n_klub - (tym == ven$tym) < par$max_z_klubu) |>
      slice_max(proj_h, n = par$max_kandidatu)

    if (nrow(kand) == 0) return(NULL)

    zisk_n <- map_dbl(seq_len(nrow(kand)), function(j) {
      v <- kadr$proj_n; v[i] <- kand$proj_n[j]; xi_body(poz, v) - zaklad_n })
    zisk_h <- map_dbl(seq_len(nrow(kand)), function(j) {
      v <- kadr$proj_h; v[i] <- kand$proj_h[j]; (xi_body(poz, v) - zaklad_h) * norma })

    # one dense label per player keeps the table usable on a phone
    tibble(
      Pos = ven$pozice,
      Out = sprintf("%s — %s · £%.1fm · %d min%s", ven$hrac, ven$tym, cena_ven,
                    round(ven$e_minuty), flag(ven$status, ven$p_hraje)),
      `In` = sprintf("%s — %s · £%.1fm · %d min%s", kand$hrac, kand$tym, kand$cena,
                     round(kand$e_minuty), flag(kand$status, kand$p_hraje)),
      `Δ £` = round(kand$cena - cena_ven, 1),
      Bank = round(banka + cena_ven - kand$cena, 1),
      `Δ horizon` = round(zisk_h, 2),
      `Δ hit` = round(zisk_h - par$cena_hitu, 2),
      `Δ next GW` = round(zisk_n, 2)
    )
  }) |>
    filter(!is.na(`Δ horizon`)) |>
    arrange(desc(`Δ horizon`))
}

# =====================================================================
# UI
# =====================================================================
ui <- fluidPage(
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    # Tables in a hidden tab are laid out at width 0; re-measure when a tab opens
    # so Responsive hides/shows the right columns.
    tags$script(HTML("$(document).on('shown.bs.tab', function(){
      setTimeout(function(){ $(window).trigger('resize'); }, 80); });")),
    tags$style(HTML("
    body{font-size:13px}
    .slot{border:1px solid #e0e0e0;border-radius:5px;margin-bottom:4px;background:#fff}
    .slot summary{padding:5px 8px;cursor:pointer;list-style:none;
                  display:flex;align-items:center;gap:8px}
    .slot summary::-webkit-details-marker{display:none}
    .slot[open] summary{border-bottom:1px solid #eee;background:#f7f7f7}
    .tag{font-weight:700;color:#777;min-width:42px;font-size:11px}
    .nm{font-weight:600;flex:1;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
    .meta{color:#888;font-size:11px;white-space:nowrap}
    .pinned{background:#eef7ee;border-color:#bcd9bc}
    .alts{padding:4px 8px 8px 8px}
    .alts label{font-weight:400;font-size:12px}
    .hdr{display:flex;gap:18px;flex-wrap:wrap;padding:8px 12px;
         background:#f4f6f8;border-radius:5px;margin-bottom:10px;font-size:12px}
    .warn{color:#a00;font-weight:600}
    .manual{background:#fff6e5;border:1px solid #e8c98a;padding:6px 10px;
            border-radius:5px;margin-bottom:8px;font-size:12px}
    .deadline{background:#eef4fb;border:1px solid #b9d0ea;padding:8px 12px;
              border-radius:5px;margin-bottom:10px;font-size:12px;line-height:1.5}
    .xi td, .xi th{padding:3px 6px !important;font-size:12px}
    .box{border:1px solid #dde;border-radius:6px;padding:10px;margin-bottom:12px;background:#fcfcfe}
    h4{margin-top:18px}

    /* ---------- mobile ---------- */
    @media (max-width: 767px){
      body{font-size:14px}
      .container-fluid{padding-left:8px;padding-right:8px}
      h2{font-size:20px}
      h4{font-size:15px;margin-top:14px}
      .slot summary{flex-wrap:wrap;padding:9px 10px;gap:6px}
      .nm{flex:1 1 60%;white-space:normal;font-size:15px}
      .meta{flex:1 1 100%;white-space:normal;font-size:11px;line-height:1.35}
      .tag{min-width:38px}
      .alts label{font-size:13px;line-height:1.4;padding:4px 0;display:block}
      .alts .radio{margin:2px 0}
      .alts input[type=radio]{transform:scale(1.15);margin-right:6px}
      .btn{padding:8px 12px}
      .btn-sm, .btn-xs{padding:6px 10px;font-size:13px}
      .actions .btn{width:100%;margin-bottom:6px}
      .hdr{gap:8px;font-size:12px;padding:8px}
      .hdr span{flex:1 1 46%}
      .xi-panel{margin-top:18px;border-top:2px solid #e8e8e8;padding-top:6px}
      .xi td, .xi th{font-size:12px;padding:5px 6px !important}
    }
    .dataTables_wrapper{overflow-x:auto}
  "))),

  titlePanel("Fantasy Premier League — decision aid"),

  tabsetPanel(
    id = "taby",
    tabPanel(
      "Squad", br(),
      uiOutput("hlavicka"),
      uiOutput("zpravy"),
      fluidRow(
        column(9, uiOutput("uzaverka")),
        column(3, div(class = "actions",
                      actionButton("nacti", "Reload data", class = "btn-default btn-sm")))
      ),
      fluidRow(
        column(7,
          fluidRow(
            column(6, numericInput("rozpocet", "Budget (£m) — type it in", min = 50, max = 120,
                                   value = PAR$rozpocet, step = 0.1, width = "100%")),
            column(6, uiOutput("souhrn"))
          ),
          checkboxInput("rucni", strong("Manual mode — don't re-optimise on every change"),
                        value = FALSE),
          uiOutput("rucni_pozn"),
          br(),
          div(class = "actions",
            actionButton("reset_all", "Release locks & build from scratch", class = "btn-default btn-sm"),
            actionButton("optimise_now", "Optimise now", class = "btn-primary btn-sm")
          ),
          helpText("Expand a slot to swap the player, or search the whole pool at the",
                   "bottom of the slot. ↺ releases a locked slot."),
          uiOutput("sloty")
        ),
        column(5, class = "xi-panel",
          h4("Best XI for the next gameweek"),
          uiOutput("xi_info"),
          DTOutput("xi_tbl"),
          h4("Bench (in priority order)"),
          DTOutput("bench_tbl")
        )
      )
    ),
    tabPanel(
      "Transfers", br(),
      helpText("Every legal 1-for-1 swap, ranked by the gain ", strong("over the whole horizon"),
               " (the next 5 gameweeks, nearer ones weighted more). The gain is the change in",
               " projected points of the best XI you could field, captain included — not the",
               " difference between two players. Selling prices follow the FPL rule that only",
               " half of a price rise is returned.",
               tags$br(),
               tags$small(tags$b("Δ horizon"), " = gain in points over the horizon · ",
                          tags$b("Δ hit"), " = same after the -4 point hit · ",
                          tags$b("Δ next GW"), " = for information only · ",
                          tags$b("Bank"), " = money left after the swap")),
      fluidRow(
        column(3, numericInput("banka", "Bank (£m)", value = 0, min = 0, max = 50, step = 0.1)),
        column(3, numericInput("volne", "Free transfers", value = 1, min = 0, max = 5, step = 1)),
        column(3, div(class = "actions", style = "margin-top:25px",
                      actionButton("spocitej", "Compute", class = "btn-primary btn-sm")))
      ),
      uiOutput("prestupy_pozn"),
      DTOutput("prestupy_tbl")
    ),
    tabPanel(
      "Fixtures", br(),
      helpText("What the goal model expects from every upcoming match in the planning",
               "horizon. Rows are sorted by total expected goals, so the liveliest games",
               "come first."),
      fluidRow(
        column(4, uiOutput("gw_filtr")),
        column(4, checkboxInput("jen_moje", "Only matches involving my squad", FALSE)),
        column(4, uiOutput("zapasy_pozn"))
      ),
      DTOutput("zapasy_tbl"),
      br(),
      h4("Team view — how kind is the run of fixtures?"),
      helpText("Expected goals scored (xGF) and conceded (xGA) per match, averaged over the",
               "upcoming gameweeks and weighted so the nearest gameweek counts most."),
      DTOutput("tymy_tbl")
    ),
    tabPanel(
      "Injured", br(),
      helpText("Players currently flagged by FPL as injured or doubtful, sorted by total",
               "points scored this season."),
      DTOutput("zraneni_tbl")
    ),
    tabPanel(
      "About the model", br(),
      div(style = "max-width:820px", htmlOutput("o_modelu"), htmlOutput("diag"))
    )
  )
)

# =====================================================================
# SERVER
# =====================================================================
server <- function(input, output, session) {

  RAW <- eventReactive(input$nacti, nacti_data(), ignoreNULL = FALSE)

  D <- reactive({
    r <- RAW(); req(r)
    withProgress(message = "Running the model…", value = 0.5, priprav(r))
  })

  # --- player pool offered in the UI ---------------------------------
  # Suggestions never include unavailable players (status != "a"); manual
  # search in each slot still covers the whole pool.
  volby <- reactive({
    d <- D(); req(d)
    d$pool |> filter(!nedostupny)
  })

  zamky    <- reactiveVal(setNames(as.list(rep(NA_character_, length(SLOTY))), SLOTY))
  slot_map <- reactiveVal(NULL)          # named chr vector: slot -> kod (all 15)
  opt_rozpocet <- reactiveVal(NA_real_)  # budget the current squad was optimised for

  priznak <- function(status, p) ifelse(status == "a" & p >= 1, "",
                                        paste0(toupper(status), " ", round(100 * p), "%"))

  prirad_sloty <- function(kadr, zam) {
    out <- tibble(slot = SLOTY, pos = slot_poz(SLOTY), kod = NA_character_)
    for (s in names(zam)) {
      if (!is.na(zam[[s]]) && zam[[s]] %in% kadr$kod) out$kod[out$slot == s] <- zam[[s]]
    }
    for (p in POZ_PORADI) {
      volne <- which(out$pos == p & is.na(out$kod))
      zbyva <- kadr |> filter(pozice == p, !kod %in% out$kod) |> arrange(desc(proj_h))
      if (length(volne)) out$kod[volne] <- zbyva$kod[seq_along(volne)]
    }
    setNames(out$kod, out$slot)
  }

  # ---- re-optimise: keep locked slots, fill the rest -----------------
  reoptimise <- function(notify_fail = TRUE) {
    d <- isolate(D()); if (is.null(d)) return(invisible(NULL))
    b <- isolate(input$rozpocet)
    if (is.null(b) || is.na(b)) {
      if (notify_fail) showNotification("Enter a budget first.", type = "error")
      return(invisible(FALSE))
    }
    b <- round(b, 1)   # step arrows can produce 98.30000000000001
    p <- unlist(isolate(zamky())); p <- unname(p[!is.na(p)])
    fix <- if (length(p)) d$pool |> filter(kod %in% p) else NULL
    s <- tryCatch(vyber_kadr(isolate(volby()), "proj_h", b, fixni = fix),
                  error = function(e) {
                    if (notify_fail) showNotification(conditionMessage(e), type = "error")
                    NULL
                  })
    if (is.null(s)) return(invisible(FALSE))
    slot_map(prirad_sloty(s, isolate(zamky())))
    opt_rozpocet(b)
    invisible(TRUE)
  }

  # Nothing is optimised on start-up and changing the budget does NOT trigger a
  # solve (a blocking MIP plus a re-render of all 15 slots). The squad is built
  # only on the button.
  observeEvent(input$optimise_now, { reoptimise() })

  kadr <- reactive({
    d <- D(); sm <- slot_map(); req(d, sm)
    d$pool |> filter(kod %in% sm)
  })

  rozlozeni <- reactive({
    d <- D(); sm <- slot_map(); req(d, sm)
    tibble(slot = names(sm), pos = slot_poz(names(sm)), kod = unname(sm)) |>
      left_join(d$pool |> select(kod, hrac, tym, pozice, cena, proj_n, proj_h, souper_n,
                                 e_minuty, status, p_hraje, nedostupny),
                by = "kod")
  })

  # --- header and deadline -------------------------------------------
  output$hlavicka <- renderUI({
    d <- D(); req(d)
    div(class = "hdr",
        span(strong("GWs played: "), d$akt_kolo),
        span(strong("Optimising for GW "), d$pristi_kolo),
        span(strong("Pool: "), nrow(d$pool), " players (", sum(!d$pool$nedostupny), " available)"),
        span(strong("Last-season weight: "), round(d$w_minula, 2)))
  })

  output$zpravy <- renderUI({
    d <- D(); req(d)
    if (length(d$zpravy) == 0) return(NULL)
    tagList(lapply(d$zpravy, function(z) div(class = "manual", z)))
  })

  output$uzaverka <- renderUI({
    invalidateLater(60 * 1000, session)
    d <- D(); req(d)
    bezi <- if (!is.na(d$bezici_kolo))
      sprintf("GW %d is in progress (its deadline was %s).", d$bezici_kolo,
              fmt_cas(d$uzaverka_bezici))
    else if (d$akt_kolo > 0) sprintf("GW %d is finished.", d$akt_kolo)
    else "The season has not started yet."
    po_kole <- if (!is.na(d$bezici_kolo)) d$bezici_kolo else d$akt_kolo
    div(class = "deadline",
        bezi, tags$br(),
        strong(sprintf("Next deadline: GW %d — %s", d$pristi_kolo, fmt_cas(d$uzaverka_pristi))),
        sprintf(" (%s).", fmt_zbyva(d$uzaverka_pristi)), tags$br(),
        sprintf("Data downloaded: %s. ",
                if (is.na(d$stazeno)) "unknown" else fmt_cas(d$stazeno)),
        sprintf("Download fresh data after GW %d finishes, and again shortly before the deadline ", po_kole),
        "(prices and injury news change right up to it) — run 04_update.R, then click Reload data.")
  })

  output$rucni_pozn <- renderUI({
    if (!isTRUE(input$rucni)) return(NULL)
    div(class = "manual",
        "Manual mode is on. Your picks replace players one by one and nothing is ",
        "re-optimised — budget and club limits are still checked and shown, but not ",
        "enforced. Press ", strong("Optimise now"), " when you want the model to take over again.")
  })

  output$souhrn <- renderUI({
    l <- rozlozeni(); req(l)
    spent <- sum(l$cena, na.rm = TRUE)
    bud   <- input$rozpocet; req(!is.null(bud), !is.na(bud))
    bud   <- round(bud, 1)
    over  <- spent > bud + 1e-9
    kluby <- l |> count(tym) |> filter(n > PAR$max_z_klubu)
    stale <- !isTRUE(all.equal(bud, opt_rozpocet()))
    tagList(
      if (stale) div(class = "manual", "Budget changed — press ", strong("Optimise now"), "."),
      strong("Value: "), sprintf("£%.1fm", spent), br(),
      span(class = if (over) "warn" else "", strong("Free: "), sprintf("£%.1fm", bud - spent)), br(),
      strong("Locked: "), sum(!is.na(unlist(zamky()))), " / 15",
      if (nrow(kluby)) div(class = "warn",
                           paste0(">3 from ", paste(kluby$tym, collapse = ", ")))
    )
  })

  # ---- slots ---------------------------------------------------------
  output$sloty <- renderUI({
    d <- D(); req(d)
    if (is.null(slot_map()))
      return(div(class = "manual",
                 "No squad yet. Set the budget, then press ", strong("Optimise now"),
                 " to build it. The solve takes a few seconds."))
    l <- rozlozeni(); req(l)
    zam <- zamky()
    nabidka <- volby()

    map(seq_len(nrow(l)), function(i) {
      r <- l[i, ]
      zamceny <- !is.na(zam[[r$slot]])

      alt <- nabidka |>
        filter(pozice == r$pos, !kod %in% unname(slot_map())) |>
        arrange(desc(proj_h)) |> head(PAR$n_alt) |>
        mutate(lab = sprintf("%s · %s · £%.1fm · next %.2f · horiz %.2f (%+.2f) · %d min%s",
                             hrac, tym, cena, proj_n, proj_h, proj_h - r$proj_h,
                             round(e_minuty),
                             if_else(priznak(status, p_hraje) == "", "",
                                     paste0(" [", priznak(status, p_hraje), "]"))))

      volby_radio <- setNames(c(r$kod, alt$kod),
                              c(sprintf("%s · %s · £%.1fm · next %.2f · horiz %.2f  ← current",
                                        r$hrac, r$tym, r$cena, r$proj_n, r$proj_h),
                                alt$lab))

      cely <- d$pool |> filter(pozice == r$pos) |>
        arrange(hrac) |>
        mutate(label = sprintf("%s (%s, %s, £%.1fm)", hrac, pozice, tym, cena))
      pz <- priznak(r$status, r$p_hraje)

      tags$details(class = paste("slot", if (zamceny) "pinned"),
        tags$summary(
          span(class = "tag", r$slot),
          span(class = "nm", r$hrac %||% "—"),
          span(class = "meta", sprintf("£%.1fm · %s · %.2f · %d min",
                                       r$cena, r$souper_n, r$proj_n, round(r$e_minuty %||% 0))),
          if (nzchar(pz)) span(class = "warn", pz),
          if (zamceny) actionButton(paste0("unpin_", r$slot), "↺",
                                    class = "btn-xs btn-default", title = "Release this slot")
        ),
        div(class = "alts",
          radioButtons(paste0("pick_", r$slot), NULL,
                       choices = volby_radio, selected = r$kod, width = "100%"),
          tags$hr(style = "margin:6px 0"),
          selectizeInput(paste0("any_", r$slot), "…or search any player:",
                         choices = setNames(cely$kod, cely$label),
                         selected = character(0), width = "100%",
                         options = list(placeholder = "type a name…",
                                        onInitialize = I('function(){this.setValue("");}')))
        )
      )
    })
  })

  # ---- applying a pick -----------------------------------------------
  apply_pick <- function(s, v) {
    if (is.null(v) || v == "") return()
    sm <- isolate(slot_map()); if (is.null(sm)) return()
    if (identical(v, unname(sm[s]))) return()
    if (v %in% sm[names(sm) != s]) {
      showNotification("That player is already in the squad.", type = "warning"); return()
    }
    stare_zamky <- isolate(zamky())
    z <- stare_zamky; z[[s]] <- v
    zamky(z)

    if (isTRUE(isolate(input$rucni))) {
      sm[s] <- v
      slot_map(sm)                       # swap in place, no re-optimisation
    } else {
      stara_mapa <- sm
      if (!isTRUE(reoptimise(notify_fail = FALSE))) {
        zamky(stare_zamky); slot_map(stara_mapa)
        showNotification("That pick leaves no feasible squad — reverted.", type = "error")
      }
    }
  }

  walk(SLOTY, function(s) {
    observeEvent(input[[paste0("pick_", s)]], apply_pick(s, input[[paste0("pick_", s)]]),
                 ignoreInit = TRUE)
    observeEvent(input[[paste0("any_", s)]],  apply_pick(s, input[[paste0("any_", s)]]),
                 ignoreInit = TRUE)
    observeEvent(input[[paste0("unpin_", s)]], {
      z <- zamky(); z[[s]] <- NA_character_; zamky(z)
      if (!isTRUE(input$rucni)) reoptimise()
    }, ignoreInit = TRUE)
  })

  observeEvent(input$reset_all, {
    zamky(setNames(as.list(rep(NA_character_, length(SLOTY))), SLOTY))
    reoptimise()
  })

  # ---- best XI -------------------------------------------------------
  xi_res <- reactive({
    k <- kadr(); req(k)
    validate(need(nrow(k) == 15, "Squad is not complete."))
    tryCatch(vyber_xi(k), error = function(e) NULL)
  })

  output$xi_info <- renderUI({
    v <- xi_res(); req(v)
    div(class = "hdr",
        span(strong("Captain: "), v$kapitan$hrac, " (2×)"),
        span(strong("Projected: "), round(v$body, 1), " pts"))
  })

  xi_fmt <- function(x, kap_kod = NULL) x |>
    transmute(Pos = pozice,
              Player = ifelse(kod %in% kap_kod, paste0(hrac, " (C)"), hrac),
              Opp = souper_n, `£` = cena, Proj = round(proj_n, 2),
              Min = round(e_minuty),
              Flag = priznak(status, p_hraje))

  output$xi_tbl <- renderDT({
    v <- xi_res(); req(v)
    xi_fmt(v$sestava, v$kapitan$kod)
  }, options = list(dom = "t", pageLength = 11, ordering = FALSE, scrollX = TRUE),
     rownames = FALSE, class = "compact stripe xi")

  output$bench_tbl <- renderDT({
    v <- xi_res(); req(v)
    xi_fmt(v$lavicka)
  }, options = list(dom = "t", ordering = FALSE, scrollX = TRUE),
     rownames = FALSE, class = "compact stripe xi")

  # ---- transfers -----------------------------------------------------
  prestupy_df <- eventReactive(input$spocitej, {
    validate(need(!is.null(slot_map()), "Build a squad first (Squad tab → Optimise now)."))
    d <- D(); k <- kadr(); req(d, k)
    validate(need(nrow(k) == 15, "Squad is not complete."))
    withProgress(message = "Evaluating every legal swap…", {
      navrhni_prestupy(k, volby(), input$banka %||% 0, norma = d$norma_h)
    })
  })

  output$prestupy_pozn <- renderUI({
    p <- prestupy_df(); if (is.null(p) || nrow(p) == 0) return(NULL)
    v <- as.integer(input$volne %||% 1)
    vyplati <- sum(p$`Δ hit` > 0, na.rm = TRUE)
    div(class = "manual",
        sprintf("Free transfers: %d — the first %d cost nothing, transfer %d costs %d points. ",
                v, v, v + 1L, PAR$cena_hitu),
        sprintf("Suggestions worth it even as a hit (Δ hit > 0): %d of %d.", vyplati, nrow(p)))
  })

  output$prestupy_tbl <- renderDT({
    p <- prestupy_df()
    validate(need(nrow(p) > 0, "No legal transfer found within the bank and the 3-per-club limit."))
    p
  }, extensions = "Responsive",
     options = resp_options(c(6, 1, 2, 5, 7, 3, 4, 8), pageLength = 20),
     rownames = FALSE, class = "compact stripe")

  # ---- fixtures ------------------------------------------------------
  output$gw_filtr <- renderUI({
    d <- D(); req(d)
    ks <- sort(unique(d$zapasy_view$kolo))
    selectInput("gw_pick", "Gameweek",
                choices = c("All in horizon" = "all", setNames(ks, paste("GW", ks))),
                selected = "all")
  })

  output$zapasy_pozn <- renderUI({
    d <- D(); req(d)
    em(sprintf("Horizon: GW %d–%d.", min(d$zapasy_view$kolo), max(d$zapasy_view$kolo)))
  })

  output$zapasy_tbl <- renderDT({
    d <- D(); req(d)
    sm <- slot_map()
    moje <- if (!is.null(sm)) d$pool |> filter(kod %in% sm) else d$pool[0, ]

    fv <- d$zapasy_view
    if (!is.null(input$gw_pick) && input$gw_pick != "all")
      fv <- fv |> filter(kolo == as.integer(input$gw_pick))
    if (isTRUE(input$jen_moje)) fv <- fv |> filter(home %in% moje$tym | away %in% moje$tym)
    validate(need(nrow(fv) > 0, "No fixtures match this filter."))

    fv |>
      transmute(
        GW = kolo,
        Match = sprintf("%s v %s", home, away),
        xG = sprintf("%.2f – %.2f", xg_home, xg_away),
        `1 / X / 2` = sprintf("%.0f / %.0f / %.0f%%", 100 * p_home, 100 * p_draw, 100 * p_away)
      )
  }, extensions = "Responsive",
     options = resp_options(c(3, 1, 2, 4), pageLength = 15),
     rownames = FALSE, class = "compact stripe")

  output$tymy_tbl <- renderDT({
    d <- D(); req(d)
    d$tym_metriky |>
      arrange(desc(xgf_h - xga_h)) |>
      transmute(Team = tym, `Next opponent` = souper_n,
                `xGF horizon` = round(xgf_h, 2), `xGA horizon` = round(xga_h, 2),
                `P(clean sheet)` = round(pck_h, 3))
  }, extensions = "Responsive",
     options = resp_options(c(1, 4, 2, 3, 5), pageLength = 20),
     rownames = FALSE, class = "compact stripe")

  # ---- bank defaults to the free money of the current squad ---------
  # Updates only when the squad or budget changes, so a value typed into the
  # Bank field stays until the squad changes again.
  volno <- reactive({
    l <- rozlozeni(); bud <- input$rozpocet
    req(l, !is.null(bud), !is.na(bud))
    max(0, round(round(bud, 1) - sum(l$cena, na.rm = TRUE), 1))
  })
  observeEvent(volno(), updateNumericInput(session, "banka", value = volno()))

  # ---- injured -------------------------------------------------------
  output$zraneni_tbl <- renderDT({
    d <- D(); req(d)
    z <- d$pool |>
      filter(status %in% c("i", "d")) |>
      arrange(desc(coalesce(body_letos, 0)), hrac)
    validate(need(nrow(z) > 0, "Nobody is currently flagged as injured or doubtful."))
    z |>
      transmute(Player = hrac, Team = tym, Pos = pozice, `£` = cena,
                Status = if_else(status == "i", "Injured", "Doubtful"),
                `Chance of playing` = ifelse(is.na(p_hraje), "", paste0(round(100 * p_hraje), "%")),
                `Points` = coalesce(body_letos, 0),
                News = zprava)
  }, extensions = "Responsive",
     options = resp_options(c(1, 4, 5, 6, 2, 3, 2, 7), pageLength = 20),
     rownames = FALSE, class = "compact stripe")

  # ---- about ---------------------------------------------------------
  output$o_modelu <- renderUI({
    d <- D(); req(d)
    HTML(paste0("
<h4>What this tool is</h4>
<p>It estimates how many points each player is likely to score in the coming
gameweeks, then picks the squad and starting eleven that maximise the total —
subject to the real rules of the game (£100m budget, 2/5/5/3, at most three
players from one club, captain scores double).</p>
<p>It is a <b>decision aid, not an oracle</b>. Treat the numbers as a starting
point and override them whenever you know something the model doesn't.</p>

<h4>How a player's score is estimated</h4>
<ul>
<li><b>The player's own form</b> — this season's points broken into components
(appearance, goals, assists, bonus, DEFCON, saves…), with older gameweeks counting
less (a gameweek from ", PAR$hl_kol, " gameweeks ago counts half as much as the latest one).</li>
<li><b>Who he plays</b> — attacking components are scaled by the attacking strength
of the team in that run of fixtures; clean sheets and the deduction for goals
conceded come straight from the team's Poisson model (using the correct
E[floor(GC/2)]), because they are team events.</li>
<li><b>Availability</b> — the projection is multiplied by the probability of playing
taken from the FPL status. A doubtful player drops down the list; he doesn't vanish.</li>
</ul>
<p>Only ", d$akt_kolo, " gameweeks have been played, which is far too few to judge anyone
on their own. So form is <b>blended with last season</b>: the prior's weight falls with the
number of matches a player has played and is zero by match ", PAR$prior_konec, ". Players
with no history are shrunk toward the average of their position.</p>

<h4>Team strength and promoted teams</h4>
<p>A weighted Poisson model separates every club's attack from its defence and
includes home advantage. A promoted team has no top-flight record, and we know
nothing about which relegated side it resembles, so it <b>inherits the average of
all relegated teams</b>: every last-season match of a relegated team is split equally
among the promoted teams. They therefore get a pooled profile — and less weight than
an established club.</p>

<h4>How transfers are ranked</h4>
<p>By the gain <b>over the whole horizon</b> (", PAR$horizont, " gameweeks, each ",
PAR$rozpad_kolo, "× as important as the one before): the best XI with captain is recomputed
with the incoming and outgoing player, and the difference is converted to weighted horizon
points. That makes it comparable with the one-off hit of -", PAR$cena_hitu, ". The gain for
the next gameweek alone is shown for information. Build-from-scratch (a wildcard)
maximises the same horizon projections.</p>

<h4>What it deliberately ignores</h4>
<ul>
<li><b>Chips</b> (wildcard, free hit, triple captain, bench boost).</li>
<li><b>Multi-period transfer planning</b> — suggestions are single swaps, not a five-week
plan that banks free transfers.</li>
<li><b>Purchase prices</b> — the app assumes you bought at the current price, so the
real selling price of a player who has risen is lower than shown.</li>
<li><b>Automatic substitutions</b> — the risk of not playing is only modelled by
multiplying by the probability of playing.</li>
<li><b>Rotation</b>, new managers, press-conference news.</li>
</ul>
<p class='warn'>The settings that control how fast old form is forgotten, how quickly
last season stops mattering and how fast the horizon decays are <b>educated guesses</b>,
not calibrated. After ten or so gameweeks they can be checked properly. Until then,
treat differences of a tenth of a point as noise.</p>
"))
  })

  output$diag <- renderUI({
    d <- D(); req(d)
    k <- d$kontrola
    HTML(sprintf(
      "<h4>Diagnostics</h4>
       <div class='box'><b>Point breakdown check (this season)</b><br>
       %d of %d rows match. Mismatches from double gameweeks: %d (expected — /event/live sums
       the statistics of both matches, so the 60-minute and DEFCON thresholds apply to the sum).
       Real mismatches: <b>%d</b>.</div>

       <div class='box'><b>Prior from 2025/26</b><br>
       %s<br>
       Weight of last-season matches in the Poisson model after %d gameweeks: <b>%.3f</b>
       (reaches zero in gameweek %d).<br>
       Prior weight for a player with 0 appearances: <b>%.1f</b>, with 10: <b>%.1f</b>,
       with %d or more: 0.</div>

       <div class='box'><b>Promoted teams</b><br>
       %s</div>",
      k$sedi, k$radku, k$nesedi_dvojkolo, k$nesedi_skutecne,
      if (d$ma_historii) "Loaded from hist_*.rds." else
        "<b>Missing</b> — running on this season only.",
      d$akt_kolo, d$w_minula, PAR$tym_konec,
      vaha_prioru(0, PAR$prior_start, PAR$prior_konec, PAR$prior_tvar),
      vaha_prioru(10, PAR$prior_start, PAR$prior_konec, PAR$prior_tvar),
      PAR$prior_konec,
      if (length(d$novacci) && length(d$sestupujici))
        sprintf("Promoted <b>%s</b> inherit the <b>average</b> of the relegated teams (%s); each gets an equal share of their last-season matches.",
                paste(d$novacci, collapse = ", "), paste(d$sestupujici, collapse = ", "))
      else "No promoted teams to fill in."
    ))
  })
}

shinyApp(ui, server)
