# =====================================================================
# 04_update.R — týdenní aktualizace z FPL API.
#
# Spouštěj po každém dokončeném kole. Nahrazuje sekce 2-4 z 01_stahovani.R;
# 01 je od teď potřeba jen na jednorázový backfill historie 25/26.
# Zapisuje do stejných souborů, které čte 02_join.R, takže po doběhnutí
# stačí spustit 02 a 03.
#
# PROTI TATTICU JSOU TU TŘI ROZDÍLY:
#
# 1) Zpoždění není problém. /event/{gw}/live/ funguje zpětně pro celou
#    sezonu, takže i kdybys skript nespustil měsíc, dobere všechna
#    zmeškaná kola najednou. Nic se neodečítá od předchozího kola,
#    nic se neprůměruje.
#
# 2) Cachovat podle `finished` je CHYBA. Bonusové body jsou po zápase
#    provizorní a FPL je dolaďuje až do "lockdown" v 09:00 UK ráno po
#    posledním zápase kola (od 26/27; dřív hodinu po utkání). Zacachované
#    kolo s provizorními bonusy by se už nikdy neopravilo. Cachuje se
#    proto podle `data_checked` = FPL kolo uzavřelo. Kolo bez něj se
#    stáhne a použije, ale NEULOŽÍ do cache.
#
# 3) Ceny a zranění jsou SNAPSHOT, ne historie — stejná past, na kterou
#    jsme narazili u Tattica. FPL nedává ani jedno zpětně: jakmile se
#    hráč uzdraví, status se vrátí na "a" a po zranění nezbude nic.
#    Vede se tu proto přírůstkový log. Co nezachytíš, je ztracené.
# =====================================================================

library(httr2); library(jsonlite)
library(dplyr); library(tidyr); library(purrr); library(tibble); library(stringr)

dir.create("data", showWarnings = FALSE)

FPL <- "https://fantasy.premierleague.com/api"

# TRUE = stáhni znovu i kola, která už jsou v cache. Potřeba jen když
# FPL zpětně opraví statistiky (stává se, typicky asistence a bonusy).
PREPSAT_CACHE <- FALSE

fpl_get <- function(path) {
  request(paste0(FPL, path)) |>
    req_headers(`User-Agent` = "Mozilla/5.0 (R fantasy model)") |>
    req_retry(max_tries = 3, backoff = ~ 2) |>
    req_throttle(rate = 30 / 60) |>
    req_perform() |>
    resp_body_string() |>
    fromJSON(simplifyVector = TRUE)
}

nacti_nebo <- function(cesta, prazdne) if (file.exists(cesta)) readRDS(cesta) else prazdne

# Cache živých dat čteme zvlášť. Prázdný `tibble()` má nula SLOUPCŮ, takže
# by na něm filter(GW) spadl na "object 'GW' not found" — a přesně takový
# soubor uloží 01_stahovani.R, když se pustí před startem sezony.
# Jakákoli cache bez sloupců GW/element se proto zahodí a dobere se znovu.
nacti_zive <- function(cesta) {
  skelet <- tibble(GW = integer(), element = integer())
  if (!file.exists(cesta)) return(skelet)
  x <- readRDS(cesta)
  if (!is.data.frame(x) || !all(c("GW", "element") %in% names(x))) {
    message("  cache data/zive.rds je prázdná/bez sloupců — stáhnu kola znovu")
    return(skelet)
  }
  x
}

# Doplní chybějící sloupce výchozí hodnotou. Živý endpoint může mít
# jinou sadu než archiv, a chybějící sloupec má padnout na kontrole
# v sekci 6, ne na "object not found" uprostřed mutate().
doplnit <- function(d, sloupce, vychozi = 0) {
  chybi <- setdiff(sloupce, names(d))
  for (s in chybi) d[[s]] <- vychozi
  attr(d, "doplneno") <- chybi
  d
}

POZICE <- c(`1` = "GK", `2` = "DEF", `3` = "MID", `4` = "FWD")
DNES   <- Sys.Date()

# =====================================================================
# 1) bootstrap-static — VŽDY znovu, nikdy se necachuje
# =====================================================================
# Ceny se mění denně o půlnoci UK, stavy zranění průběžně.
message("[1/6] bootstrap-static")
boot <- fpl_get("/bootstrap-static/")

stopifnot(is.data.frame(boot$elements), nrow(boot$elements) > 400,
          is.data.frame(boot$events), nrow(boot$teams) == 20)
saveRDS(boot, "data/boot.rds")

udalosti <- boot$events |>
  doplnit("data_checked", NA) |>
  transmute(GW = id,
            deadline = as.POSIXct(deadline_time, tz = "UTC"),
            finished,
            uzavreno = coalesce(as.logical(data_checked), finished),
            aktualni = is_current, dalsi = is_next)

kolo_akt       <- udalosti |> filter(aktualni) |> pull(GW)
kolo_dalsi     <- udalosti |> filter(dalsi)    |> pull(GW)
kola_hotova    <- udalosti |> filter(uzavreno) |> pull(GW)
kola_rozdelana <- udalosti |> filter(finished, !uzavreno) |> pull(GW)

message("  uzavřených kol: ", length(kola_hotova),
        if (length(kola_rozdelana))
          paste0("  |  dohraná, ale neuzavřená: ", paste(kola_rozdelana, collapse = ", "))
        else "")

# =====================================================================
# 2) fixtures — VŽDY znovu
# =====================================================================
# Mění se přiřazení ke kolům (odklady, dvojkola) i výsledky.
message("[2/6] fixtures")
program <- fpl_get("/fixtures/")
stopifnot(nrow(program) == 380)
saveRDS(program, "data/program.rds")

presunute <- sum(is.na(program$event))
if (presunute > 0)
  message("  zápasů bez přiřazeného kola (odložené): ", presunute,
          "  -> 02_join.R je z db_program vyhodí")

# =====================================================================
# 3) Živá data po kolech — cache podle `uzavreno`
# =====================================================================
message("[3/6] /event/{gw}/live/")

zive_cache   <- nacti_zive("data/zive.rds")
kola_v_cache <- sort(unique(zive_cache$GW))

# Stahuje se: uzavřené kolo chybějící v cache (nebo vše při PREPSAT_CACHE)
# + VŽDY znovu každé dohrané, ale neuzavřené kolo.
ke_stazeni <- sort(unique(c(
  if (PREPSAT_CACHE) kola_hotova else setdiff(kola_hotova, kola_v_cache),
  kola_rozdelana
)))

if (length(ke_stazeni) == 0) {
  message("  nic nového — cache aktuální (kola ",
          if (length(kola_v_cache)) paste(range(kola_v_cache), collapse = "-") else "žádná", ")")
} else {
  message("  stahuji kola: ", paste(ke_stazeni, collapse = ", "))
}

nove <- map_dfr(ke_stazeni, function(gw) {
  r  <- fpl_get(sprintf("/event/%d/live/", gw))
  st <- r$elements$stats
  if (is.null(st) || nrow(st) == 0) {
    warning("Kolo ", gw, " vrátilo prázdné statistiky")
    return(NULL)
  }
  bind_cols(tibble(GW = gw, element = r$elements$id), as_tibble(st))
})

# Na disk jdou jen uzavřená kola. Rozdělaná se použijí v tomhle běhu,
# ale příště se stáhnou znovu — jinak by v datech navždy zůstaly
# provizorní bonusy.
zive_uloz <- bind_rows(
  zive_cache |> filter(!GW %in% ke_stazeni),
  if (nrow(nove)) nove |> filter(GW %in% kola_hotova) else NULL
) |> arrange(GW, element)

saveRDS(zive_uloz, "data/zive.rds")

zive <- bind_rows(
  zive_uloz,
  if (nrow(nove)) nove |> filter(GW %in% kola_rozdelana) else NULL
) |> arrange(GW, element)

if (length(kola_rozdelana))
  message("  kolo ", paste(kola_rozdelana, collapse = ", "),
          " NEuloženo do cache (bonusy zatím provizorní)")

# =====================================================================
# 4) Log cen — přírůstkový
# =====================================================================
# Ukládá se jen ZMĚNA, ne snapshot každý běh. Podklad pro prodejní cenu:
# z růstu vrací FPL jen polovinu zaokrouhlenou dolů, takže reálná hodnota
# kádru závisí na tom, za kolik jsi kterého hráče koupil.
message("[4/6] log cen")

ceny_ted <- boot$elements |> transmute(code, cena = now_cost / 10)

cena_log <- nacti_nebo("data/cena_log.rds",
                       tibble(code = integer(), datum = as.Date(character()),
                              cena_stara = numeric(), cena_nova = numeric()))

posledni_cena <- if (nrow(cena_log)) {
  cena_log |> group_by(code) |> slice_max(datum, n = 1, with_ties = FALSE) |>
    ungroup() |> select(code, cena_stara = cena_nova)
} else tibble(code = integer(), cena_stara = numeric())

zmeny_cen <- ceny_ted |>
  left_join(posledni_cena, by = "code") |>
  filter(is.na(cena_stara) | abs(cena - cena_stara) > 1e-9) |>
  transmute(code, datum = DNES, cena_stara, cena_nova = cena)

if (nrow(zmeny_cen)) {
  cena_log <- bind_rows(cena_log, zmeny_cen) |> arrange(datum, code)
  saveRDS(cena_log, "data/cena_log.rds")
}

prvni <- sum(is.na(zmeny_cen$cena_stara))
message("  změn ceny: ", nrow(zmeny_cen) - prvni,
        if (prvni) paste0("   (+ ", prvni, " hráčů poprvé v logu)") else "")

# =====================================================================
# 5) Log dostupnosti — taky přírůstkový
# =====================================================================
# status: a=hraje, d=nejistý, i=zraněný, s=stop, u=nedostupný, n=mimo kádr.
message("[5/6] log dostupnosti")

stav_ted <- boot$elements |>
  doplnit(c("news", "news_added"), NA_character_) |>
  transmute(code, status,
            sance = chance_of_playing_next_round,
            zprava = coalesce(str_squish(news), ""),
            zprava_kdy = as.Date(substr(news_added, 1, 10)))

stav_log <- nacti_nebo("data/stav_log.rds",
                       stav_ted[0, ] |> mutate(datum = as.Date(character())))

posledni_stav <- if (nrow(stav_log)) {
  stav_log |> group_by(code) |> slice_max(datum, n = 1, with_ties = FALSE) |>
    ungroup() |> select(code, status_p = status, sance_p = sance, zprava_p = zprava)
} else tibble(code = integer(), status_p = character(),
              sance_p = integer(), zprava_p = character())

zmeny_stavu <- stav_ted |>
  left_join(posledni_stav, by = "code") |>
  # NA je legitimní hodnota `sance` (= FPL nic nehlásí), takže porovnání
  # musí přes coalesce, jinak NA != NA shodí každý řádek do "změnilo se".
  filter(is.na(status_p) | status != status_p | zprava != zprava_p |
           coalesce(sance, -1L) != coalesce(sance_p, -1L)) |>
  mutate(datum = DNES) |>
  select(code, datum, status, sance, zprava, zprava_kdy)

if (nrow(zmeny_stavu)) {
  stav_log <- bind_rows(stav_log, zmeny_stavu) |> arrange(datum, code)
  saveRDS(stav_log, "data/stav_log.rds")
}

message("  změn stavu: ", nrow(zmeny_stavu),
        "   |  aktuálně nedostupných/nejistých: ", sum(stav_ted$status != "a"))

# =====================================================================
# 6) KONTROLA — sedí rozklad bodů i letos?
# =====================================================================
# Stejná pravidla jako v 02_join.R, ověřená na 29 757 řádcích sezony
# 25/26. Pouštím je i tady, aby se změna pravidel nebo přejmenovaný
# sloupec ukázaly hned při stahování, ne až v modelu.
message("[6/6] kontrola rozkladu bodů")

BODY_GOL     <- c(GK = 6, DEF = 6, MID = 5, FWD = 4)
BODY_CISTE_K <- c(GK = 4, DEF = 4, MID = 1, FWD = 0)
PRAH_DEFCON  <- c(GK = Inf, DEF = 10, MID = 12, FWD = 12)

if (nrow(zive) > 0) {
  z <- zive |>
    doplnit(c("minutes", "goals_scored", "assists", "clean_sheets",
              "goals_conceded", "saves", "penalties_missed", "penalties_saved",
              "yellow_cards", "red_cards", "own_goals", "bonus",
              "defensive_contribution", "total_points"))
  
  chybi <- attr(z, "doplneno")
  if (length(chybi))
    warning("Živý endpoint nevrátil sloupce (brány jako 0): ",
            paste(chybi, collapse = ", "))
  
  kontrola <- z |>
    left_join(boot$elements |>
                transmute(element = id, tym = team,
                          pozice = unname(POZICE[as.character(element_type)])),
              by = "element") |>
    filter(pozice %in% names(BODY_GOL)) |>
    mutate(across(all_of(c("minutes", "goals_scored", "assists", "clean_sheets",
                           "goals_conceded", "saves", "penalties_missed",
                           "penalties_saved", "yellow_cards", "red_cards",
                           "own_goals", "bonus", "defensive_contribution",
                           "total_points")),
                  ~ coalesce(as.numeric(.x), 0))) |>
    mutate(
      ocek = case_when(minutes >= 60 ~ 2, minutes > 0 ~ 1, TRUE ~ 0) +
        goals_scored * unname(BODY_GOL[pozice]) +
        assists * 3 +
        clean_sheets * unname(BODY_CISTE_K[pozice]) +
        if_else(pozice %in% c("GK", "DEF"), -(goals_conceded %/% 2), 0) +
        if_else(pozice == "GK", saves %/% 3, 0) +
        -2 * penalties_missed + 5 * penalties_saved +
        -1 * yellow_cards - 3 * red_cards +
        -2 * own_goals +
        if_else(defensive_contribution >= unname(PRAH_DEFCON[pozice]), 2, 0) +
        bonus,
      residuum = total_points - ocek
    )
  
  # Dvojkolo: /event/live sčítá statistiky za obě utkání, takže prahy
  # (60 minut, DEFCON) se aplikují na součet a residuum vyjde nenulové
  # OPRÁVNĚNĚ. Rozliším to podle počtu zápasů týmu v daném kole.
  # (V archivu 25/26 to problém není — tam má 02_join.R data po zápasech.)
  zapasu_v_kole <- bind_rows(
    program |> filter(!is.na(event)) |> transmute(GW = event, tym = team_h),
    program |> filter(!is.na(event)) |> transmute(GW = event, tym = team_a)
  ) |> count(GW, tym, name = "zapasu")
  
  nesedi <- kontrola |>
    filter(residuum != 0) |>
    left_join(zapasu_v_kole, by = c("GW", "tym")) |>
    mutate(dvojkolo = coalesce(zapasu, 1L) > 1L)
  
  message("  sedí: ", nrow(kontrola) - nrow(nesedi), " / ", nrow(kontrola), " řádků")
  
  if (nrow(nesedi) > 0) {
    skutecne <- nesedi |> filter(!dvojkolo)
    message("  nesedí: ", nrow(nesedi), "  (z toho ", sum(nesedi$dvojkolo),
            " z dvojkola = očekávané, ", nrow(skutecne), " skutečných)")
    if (nrow(skutecne) > 0) {
      warning("ROZKLAD BODŮ NESEDÍ u ", nrow(skutecne), " řádků mimo dvojkola — ",
              "FPL pravděpodobně změnilo pravidla. Oprav BODY_*/PRAH_DEFCON ",
              "tady i v 02_join.R, jinak model počítá podle loňských pravidel.")
      print(skutecne |> count(GW, pozice, residuum) |> arrange(desc(n)) |> head(15))
    }
  }
} else {
  message("  přeskočeno (žádná odehraná kola)")
}

# =====================================================================
message("\n--- HOTOVO ---")
message("aktuální kolo              : ", if (length(kolo_akt)) kolo_akt else "-",
        "   |  nejbližší deadline: kolo ", if (length(kolo_dalsi)) kolo_dalsi else "-")
message("kol v cache                : ", length(unique(zive_uloz$GW)))
message("řádků hráč × kolo          : ", nrow(zive))
message("hráčů v bootstrapu         : ", nrow(boot$elements))
message("záznamů v logu cen         : ", nrow(cena_log))
message("záznamů v logu dostupnosti : ", nrow(stav_log))
message("\nDalší krok: source(\"02_join.R\"); source(\"03_model.R\")")
