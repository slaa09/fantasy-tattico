# =====================================================================
# 04_update.R — aktualizace dat z Tattico Fantasy Serie A (tattico.com).
#
# Spouštěj z adresáře data/ po každém dohraném kole a ideálně ještě
# jednou těsně před deadlinem (ceny a zranění se mění až do něj).
#
# ZDROJ: Tattico nemá veřejné API pro hráče (oficiální /api/v1 umí jen
# tabulky lig), takže se čte to, co čte i jejich vlastní web:
#   /players?page=N            seznam hráčů (jen kvůli ID)
#   /players/{id}/info         JSON: cena, vlastnictví, zdraví a hlavně
#                              statistiky PO ZÁPASECH včetně bodů Tattica
#   /fixtures-and-results      rozpis + výsledky (HTML, dál se dotahuje
#   /fixtures-and-results/more   po blocích kol přes JSON)
#   /injuries-and-suspensions  datum předpokládaného návratu ("Out Until")
#
# Proti FPL verzi:
#   - Nic se necachuje po kolech. /players/{id}/info vrací vždy celou
#     sezonu, takže každý běh stáhne všechno znovu (~600 požadavků,
#     s brzdou 3 req/s asi 3–4 minuty). Zpětné opravy bodů se tak
#     propíšou samy a zmeškaný běh nic neztratí — KROMĚ logů cen
#     a dostupnosti (sekce 5 a 6), ty jsou jen snapshot.
#   - Data jsou PO ZÁPASECH, ne po kolech, takže kontrola rozkladu bodů
#     musí sedět na každém řádku včetně dvojkol.
#
# Výstup (data/):
#   hraci.rds      hráč: id, jméno, klub, pozice, cena, vlastnictví, zdraví
#   zive.rds       hráč × zápas letošní sezony (statistiky + body Tattica)
#   program.rds    rozpis 26/27 s výsledky
#   kluby.rds      klub: plný název, zkratka, slug
#   kola.rds       kolo: první výkop, deadline (výkop − 90 min), stav
#   zraneni.rds    zranění/tresty se stránky Injuries & Suspensions
#   cena_log.rds   přírůstkový log změn cen
#   stav_log.rds   přírůstkový log zdravotního stavu
# =====================================================================

suppressPackageStartupMessages({
  library(httr2); library(jsonlite); library(xml2)
  library(dplyr); library(tidyr); library(purrr); library(tibble); library(stringr)
})

dir.create("data", showWarnings = FALSE)

TATTICO <- "https://tattico.com"
SEZONA  <- "2026-27"
TZ      <- "Europe/Rome"     # Tattico zobrazuje časy v CET/CEST
DEADLINE_PRED_VYKOPEM <- 90  # minut — kolo se zamyká 90 min před 1. výkopem

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

tt_req <- function(path, json = FALSE) {
  r <- request(paste0(TATTICO, path)) |>
    req_headers(`User-Agent` = "Mozilla/5.0 (R fantasy model)") |>
    req_retry(max_tries = 4, backoff = ~ 3) |>
    req_throttle(rate = 3, realm = "tattico")
  if (json) r <- r |> req_headers(Accept = "application/json",
                                  `X-Requested-With` = "XMLHttpRequest")
  r
}
tt_html <- function(path) tt_req(path) |> req_perform() |> resp_body_string()
tt_json <- function(path) tt_req(path, json = TRUE) |> req_perform() |>
  resp_body_string() |> fromJSON(simplifyVector = TRUE)

nacti_nebo <- function(cesta, prazdne) if (file.exists(cesta)) readRDS(cesta) else prazdne
cisti <- function(x) str_squish(str_replace_all(x, " ", " "))

MESICE <- setNames(1:12, month.abb)
# "04 Dec 2026, 20:45", "07 Dec 2026 20:45" i "17 Jan 2027" -> POSIXct v Římě.
# Vzdálená kola mají jen datum (čas výkopu ještě není určený) -> 12:00;
# na deadline to vliv nemá, ten se počítá jen pro nejbližší kola.
parsuj_cas <- function(s) {
  m <- str_match(cisti(s), "(\\d{1,2}) ([A-Z][a-z]{2}) (\\d{4})(?:,? (\\d{1,2}):(\\d{2}))?")
  ISOdatetime(as.integer(m[, 4]), MESICE[m[, 3]], as.integer(m[, 2]),
              coalesce(as.integer(m[, 5]), 12L), coalesce(as.integer(m[, 6]), 0L),
              0, tz = TZ)
}

POZICE <- c(goalkeeper = "GK", defender = "DEF", midfielder = "MID", striker = "FWD")
TED    <- Sys.time()
DNES   <- Sys.Date()

# =====================================================================
# 1) ROZPIS A VÝSLEDKY
# =====================================================================
message("[1/7] rozpis a výsledky")

# Jeden blok = jedno kolo: <h2>Gameweek N</h2>, čas prvního výkopu
# v hlavičce, pak řádky zápasů. Odehraný zápas má skóre "1 – 0" a odkaz
# "Report" (s ID zápasu), neodehraný má místo skóre datum a čas výkopu.
parsuj_rozpis <- function(html) {
  doc <- read_html(paste0("<div>", html, "</div>"))
  bloky <- xml_find_all(doc, "//div[contains(@class,'rounded-xl')][.//h2[contains(., 'Gameweek')]]")
  map_dfr(bloky, function(b) {
    kolo <- as.integer(str_extract(xml_text(xml_find_first(b, ".//h2")), "\\d+"))
    hlav <- xml_find_first(b, ".//h2/following-sibling::span//span[contains(@class,'sm:inline')]")
    prvni_vykop <- if (inherits(hlav, "xml_missing")) as.POSIXct(NA) else parsuj_cas(xml_text(hlav))
    radky <- xml_find_all(b, ".//div[contains(@class,'divide-y')]/div")
    map_dfr(radky, function(r) {
      kluby <- xml_find_all(r, ".//a[contains(@href,'/clubs/')]")
      if (length(kluby) < 2) return(NULL)
      kod   <- cisti(xml_text(xml_find_first(kluby, ".//span[contains(@class,'sm:hidden')]")))
      nazev <- cisti(xml_text(xml_find_first(kluby, ".//span[contains(@class,'sm:inline')]")))
      slug  <- str_extract(xml_attr(kluby, "href"), "[^/]+$")
      skore <- cisti(xml_text(xml_find_first(r, ".//span[contains(@class,'font-mono')]")))
      cas   <- xml_find_first(r, ".//div[contains(@class,'text-center')]//span[contains(@class,'sm:inline')]")
      report <- xml_attr(xml_find_first(r, ".//a[contains(@href,'/fixtures/')]"), "href")
      g <- str_match(skore %||% "", "^(\\d+)\\s*[–-]\\s*(\\d+)$")
      tibble(
        kolo, prvni_vykop,
        home_kod = kod[1], away_kod = kod[2],
        home = nazev[1], away = nazev[2],
        home_slug = slug[1], away_slug = slug[2],
        vykop = if (inherits(cas, "xml_missing")) as.POSIXct(NA, tz = TZ) else parsuj_cas(xml_text(cas)),
        home_goals = as.integer(g[, 2]), away_goals = as.integer(g[, 3]),
        zapas_id = as.integer(str_extract(report, "\\d+$")),
        stav_text = if (is.na(g[, 2]) && inherits(cas, "xml_missing"))
                      cisti(xml_text(xml_find_first(r, ".//div[contains(@class,'text-center')]")))
                    else NA_character_
      )
    })
  })
}

prvni <- tt_html("/fixtures-and-results")
rozpis <- list(parsuj_rozpis(prvni))
od <- str_match(prvni, 'data-from="(\\d+)"')[, 2]
dalsi <- str_detect(prvni, 'data-has-more="1"')
while (isTRUE(dalsi) && !is.na(od)) {
  j <- tt_json(paste0("/fixtures-and-results/more?from=", od))
  rozpis[[length(rozpis) + 1]] <- parsuj_rozpis(j$html)
  od <- as.character(j$nextFrom %||% NA); dalsi <- isTRUE(j$hasMore)
}

program <- bind_rows(rozpis) |>
  distinct(kolo, home, away, .keep_all = TRUE) |>
  mutate(
    finished = !is.na(home_goals) & !is.na(zapas_id),
    # u odehraných zápasů Tattico čas výkopu neukazuje -> čas 1. výkopu kola
    vykop = coalesce(vykop, prvni_vykop)
  ) |>
  arrange(kolo, vykop)

stopifnot(nrow(program) >= 370, n_distinct(program$kolo) == 38,
          n_distinct(c(program$home, program$away)) == 20)
if (any(!is.na(program$stav_text)))
  message("  zápasy bez skóre i času (odložené?): ",
          paste(program$home[!is.na(program$stav_text)], "-",
                program$away[!is.na(program$stav_text)], collapse = "; "))
saveRDS(program, "data/program.rds")

kluby <- bind_rows(
  program |> transmute(nazev = home, kod = home_kod, slug = home_slug),
  program |> transmute(nazev = away, kod = away_kod, slug = away_slug)
) |> distinct()
stopifnot(nrow(kluby) == 20, !anyDuplicated(kluby$kod), !anyDuplicated(kluby$nazev))
saveRDS(kluby, "data/kluby.rds")

# --- kola: deadline = 90 min před prvním výkopem kola ---------------
kola <- program |>
  group_by(GW = kolo) |>
  summarise(prvni_vykop = min(coalesce(prvni_vykop, vykop), na.rm = TRUE),
            zapasu = n(), dohrano = sum(finished), .groups = "drop") |>
  mutate(deadline = prvni_vykop - DEADLINE_PRED_VYKOPEM * 60,
         zacalo   = deadline <= TED,
         finished = zacalo & dohrano == zapasu)
pristi_kolo <- kola |> filter(!zacalo) |> pull(GW) |> min(Inf)
bezici_kolo <- kola |> filter(zacalo, !finished) |> pull(GW) |> max(-Inf)
kola <- kola |> mutate(is_next = GW == pristi_kolo, is_current = GW == bezici_kolo)
saveRDS(kola, "data/kola.rds")

message("  zápasů: ", nrow(program), " | odehraných: ", sum(program$finished),
        " | příští kolo: ", pristi_kolo,
        if (is.finite(bezici_kolo)) paste0(" | právě běží kolo ", bezici_kolo) else "")

# =====================================================================
# 2) SEZNAM HRÁČŮ — jen ID, data přijdou z /info
# =====================================================================
message("[2/7] seznam hráčů")
ids <- integer(); strana <- 1L
repeat {
  h <- tt_html(sprintf("/players?sort_by=name&sort_dir=asc&page=%d", strana))
  nove <- as.integer(str_match_all(h, "openPlayerInfo\\((\\d+)\\)")[[1]][, 2])
  nove <- setdiff(nove, ids)
  if (!length(nove)) break
  ids <- c(ids, nove); strana <- strana + 1L
  if (strana > 60) stop("Stránkování hráčů se nezastavilo — změnil se web?")
}
celkem <- as.integer(str_match(tt_html("/players"), "(\\d+) players")[, 2])
message("  hráčů: ", length(ids), if (!is.na(celkem)) paste0(" (web hlásí ", celkem, ")") else "")
if (!is.na(celkem) && length(ids) < celkem)
  warning("Stáhlo se méně hráčů (", length(ids), ") než web hlásí (", celkem, ").")

# =====================================================================
# 3) DETAIL HRÁČŮ — /players/{id}/info
# =====================================================================
message("[3/7] detail hráčů (", length(ids), " požadavků, pár minut)")

info <- vector("list", length(ids))
for (i in seq_along(ids)) {
  info[[i]] <- tryCatch(tt_json(sprintf("/players/%d/info", ids[i])),
                        error = function(e) { warning("hráč ", ids[i], ": ", conditionMessage(e)); NULL })
  if (i %% 100 == 0) message("  ", i, " / ", length(ids))
}
info <- compact(info)

hraci <- map_dfr(info, function(p) tibble(
  id = p$id, jmeno = cisti(p$name), slug = p$slug, klub = cisti(p$club),
  pozice = unname(POZICE[p$position]),
  cena = p$current_price %||% NA_real_, cena_start = p$starting_price %||% NA_real_,
  dostupny = isTRUE(p$available_for_selection),
  body_celkem = p$total_points %||% 0L,
  vlastnictvi = round(as.numeric(p$ownership %||% NA), 2),
  zdravi = p$fitness_status %||% "fit",
  zdravi_detail = cisti(p$fitness_detail %||% "")
)) |>
  left_join(kluby |> select(klub = nazev, tym = kod), by = "klub")

stopifnot(nrow(hraci) > 400, !anyDuplicated(hraci$id), !any(is.na(hraci$pozice)))
if (any(is.na(hraci$tym)))
  message("  hráčů s klubem mimo Serii A (odešli?): ", sum(is.na(hraci$tym)))
saveRDS(hraci, "data/hraci.rds")

STATY <- c("played", "started", "subbed_on", "minutes", "goals", "assists",
           "clean_sheets", "yellow_cards", "red_cards", "victories",
           "missed_penalties", "saved_penalties", "xg", "xa", "points")

zive <- map_dfr(info, function(p) {
  s <- p$stats
  if (is.null(s) || !is.data.frame(s) || !nrow(s)) return(NULL)
  for (k in setdiff(STATY, names(s))) s[[k]] <- NA
  as_tibble(s) |>
    transmute(id = p$id, GW = as.integer(gameweek), datum = date,
              souper = cisti(opponent), doma = home_away == "H",
              across(all_of(STATY)))
}) |>
  mutate(across(c(played, started, subbed_on), ~ coalesce(as.logical(.x), FALSE)),
         across(c(minutes, goals, assists, clean_sheets, yellow_cards, red_cards,
                  victories, missed_penalties, saved_penalties, points),
                ~ coalesce(as.integer(.x), 0L)),
         across(c(xg, xa), as.numeric)) |>
  arrange(GW, id)

saveRDS(zive, "data/zive.rds")
message("  řádků hráč × zápas: ", nrow(zive), " | kol: ",
        if (nrow(zive)) paste(range(zive$GW), collapse = "–") else "—")

# =====================================================================
# 3b) SPÁROVÁNÍ S HISTORIÍ (API-Football 25/26 z 01_stahovani.R)
# =====================================================================
# Společné ID neexistuje, páruje se podle jména a klubu, postupně od
# nejpřísnějšího pravidla. Každé pravidlo bere jen DOSUD nespárované
# hráče na obou stranách a jen JEDNOZNAČNÉ shody.
# Ruční opravy: data/mapa_rucne.csv se sloupci id,api_id (api_id = NA
# znamená "nepárovat"). Má přednost před vším automatickým.
if (file.exists("data/hist_hraci.rds")) {
  message("[3b] párování s historií")
  hist_hraci <- readRDS("data/hist_hraci.rds")

  norm <- function(x) x |> stringi::stri_trans_general("Latin-ASCII") |> tolower() |>
    str_replace_all("[^a-z ]", " ") |> str_squish()
  tokeny <- function(x) str_split(x, " ")

  T_ <- hraci |> transmute(id, tym, n = norm(jmeno)) |>
    mutate(tok = tokeny(n), prijm = map_chr(tok, last), inic = substr(n, 1, 1))
  A_ <- hist_hraci |> transmute(api_id, tym_a = tym, n = norm(jmeno), minut) |>
    mutate(tok = tokeny(n), prijm = map_chr(tok, last), inic = substr(n, 1, 1))

  podmnozina <- function(a, b) all(a %in% b) || all(b %in% a)

  rucne <- if (file.exists("data/mapa_rucne.csv"))
    readr::read_csv("data/mapa_rucne.csv", show_col_types = FALSE,
                    col_types = readr::cols(id = "i", api_id = "i")) else
    tibble(id = integer(), api_id = integer())
  mapa <- rucne |> mutate(pravidlo = "ručně")

  pravidla <- list(
    "celé jméno + klub" = function(t, a) t$n == a$n & t$tym == a$tym_a,
    "celé jméno"        = function(t, a) t$n == a$n,
    "jméno bez mezer"   = function(t, a) str_remove_all(t$n, " ") == str_remove_all(a$n, " "),
    "části jména + klub" = function(t, a) t$tym == a$tym_a & map2_lgl(t$tok, a$tok, podmnozina),
    "příjmení + klub"   = function(t, a) t$tym == a$tym_a & t$prijm == a$prijm & t$inic == a$inic,
    "příjmení + iniciála" = function(t, a) t$prijm == a$prijm & t$inic == a$inic,
    "části jména"       = function(t, a) map2_lgl(t$tok, a$tok, podmnozina) &
                                          pmin(lengths(t$tok), lengths(a$tok)) >= 2
  )
  for (nm in names(pravidla)) {
    t <- T_ |> filter(!id %in% mapa$id)
    a <- A_ |> filter(!api_id %in% mapa$api_id)
    kand <- cross_join(t, a, suffix = c("", ".a"))
    kand <- kand[coalesce(pravidla[[nm]](
      list(n = kand$n, tym = kand$tym, tok = kand$tok, prijm = kand$prijm, inic = kand$inic),
      list(n = kand$n.a, tym_a = kand$tym_a, tok = kand$tok.a, prijm = kand$prijm.a, inic = kand$inic.a)
    ), FALSE), ]
    nove <- kand |> add_count(id, name = "n_t") |> add_count(api_id, name = "n_a") |>
      filter(n_t == 1, n_a == 1) |> transmute(id, api_id, pravidlo = nm)
    mapa <- bind_rows(mapa, nove)
  }
  mapa <- mapa |> filter(!is.na(api_id))
  stopifnot(!anyDuplicated(mapa$id), !anyDuplicated(mapa$api_id))
  saveRDS(mapa, "data/mapa_hracu.rds")

  # kontrola: kdo hraje letos hodně a historii nenašel
  minut_letos <- zive |> group_by(id) |> summarise(min = sum(minutes), .groups = "drop")
  bez <- hraci |> filter(!id %in% mapa$id) |> left_join(minut_letos, by = "id") |>
    arrange(desc(min))
  message("  spárováno: ", nrow(mapa), " / ", nrow(hraci), "  (",
          paste(names(table(mapa$pravidlo)), table(mapa$pravidlo), collapse = ", "), ")")
  message("  nespárovaní s nejvíc letošními minutami (nováčci v lize, nebo jiný zápis jména —",
          " ten oprav v data/mapa_rucne.csv):")
  print(bez |> select(id, jmeno, tym, pozice, min) |> head(12))
} else {
  message("[3b] data/hist_hraci.rds chybí — bez párování s historií (spusť 01_stahovani.R)")
}

# =====================================================================
# 4) ZRANĚNÍ A TRESTY — datum návratu
# =====================================================================
message("[4/7] zranění a tresty")
zraneni <- tryCatch({
  doc <- read_html(tt_html("/injuries-and-suspensions"))
  sekce <- xml_find_all(doc, "//h2[contains(., 'Injured') or contains(., 'Suspended') or contains(., 'Suspension Risk')]")
  map_dfr(sekce, function(h) {
    nadpis <- cisti(xml_text(h))
    tab <- xml_find_first(h, "following::table[1]")
    radky <- xml_find_all(tab, ".//tbody/tr")
    map_dfr(radky, function(r) {
      td <- cisti(xml_text(xml_find_all(r, "./td")))
      tibble(
        sekce = nadpis,
        id = as.integer(str_match(xml_attr(xml_find_first(r, ".//button"), "onclick"), "\\((\\d+)\\)")[, 2]),
        popis = if (length(td) >= 6) td[6] else NA_character_,
        navrat_text = if (length(td) >= 7) td[7] else NA_character_
      )
    })
  }) |>
    mutate(navrat = as.Date(parsuj_cas(paste(navrat_text, "12:00")), tz = TZ))
}, error = function(e) {
  warning("Stránku zranění se nepodařilo zpracovat: ", conditionMessage(e))
  tibble(sekce = character(), id = integer(), popis = character(),
         navrat_text = character(), navrat = as.Date(character()))
})
saveRDS(zraneni, "data/zraneni.rds")
message("  záznamů: ", nrow(zraneni), " (", paste(names(table(zraneni$sekce)),
                                               table(zraneni$sekce), collapse = ", "), ")")

# =====================================================================
# 5) LOG CEN — přírůstkový
# =====================================================================
# Tattico se prodává za AKTUÁLNÍ cenu, takže log není potřeba pro
# prodejní cenu (jako u FPL), ale je to jediná historie cen, kterou máme.
message("[5/7] log cen")
ceny_ted <- hraci |> transmute(id, cena)
cena_log <- nacti_nebo("data/cena_log.rds",
                       tibble(id = integer(), datum = as.Date(character()),
                              cena_stara = numeric(), cena_nova = numeric()))
posledni_cena <- if (nrow(cena_log)) {
  cena_log |> group_by(id) |> slice_max(datum, n = 1, with_ties = FALSE) |>
    ungroup() |> select(id, cena_stara = cena_nova)
} else tibble(id = integer(), cena_stara = numeric())
zmeny_cen <- ceny_ted |>
  left_join(posledni_cena, by = "id") |>
  filter(is.na(cena_stara) | abs(cena - cena_stara) > 1e-9) |>
  transmute(id, datum = DNES, cena_stara, cena_nova = cena)
if (nrow(zmeny_cen)) {
  cena_log <- bind_rows(cena_log, zmeny_cen) |> arrange(datum, id)
  saveRDS(cena_log, "data/cena_log.rds")
}
poprve <- sum(is.na(zmeny_cen$cena_stara))
message("  změn ceny: ", nrow(zmeny_cen) - poprve,
        if (poprve) paste0("   (+ ", poprve, " hráčů poprvé v logu)") else "")

# =====================================================================
# 6) LOG DOSTUPNOSTI — přírůstkový
# =====================================================================
message("[6/7] log dostupnosti")
stav_ted <- hraci |>
  left_join(zraneni |> group_by(id) |> slice(1) |> ungroup() |> select(id, navrat), by = "id") |>
  transmute(id, zdravi, zprava = zdravi_detail, navrat)
stav_log <- nacti_nebo("data/stav_log.rds",
                       stav_ted[0, ] |> mutate(datum = as.Date(character())))
posledni_stav <- if (nrow(stav_log)) {
  stav_log |> group_by(id) |> slice_max(datum, n = 1, with_ties = FALSE) |>
    ungroup() |> select(id, zdravi_p = zdravi, zprava_p = zprava, navrat_p = navrat)
} else tibble(id = integer(), zdravi_p = character(), zprava_p = character(),
              navrat_p = as.Date(character()))
zmeny_stavu <- stav_ted |>
  left_join(posledni_stav, by = "id") |>
  filter(is.na(zdravi_p) | zdravi != zdravi_p | zprava != coalesce(zprava_p, "") |
           coalesce(navrat, as.Date("1900-01-01")) != coalesce(navrat_p, as.Date("1900-01-01"))) |>
  mutate(datum = DNES) |>
  select(id, datum, zdravi, zprava, navrat)
if (nrow(zmeny_stavu)) {
  stav_log <- bind_rows(stav_log, zmeny_stavu) |> arrange(datum, id)
  saveRDS(stav_log, "data/stav_log.rds")
}
message("  změn stavu: ", nrow(zmeny_stavu), "   |  aktuálně ne-fit: ",
        sum(hraci$zdravi != "fit"), " (", paste(names(table(hraci$zdravi)),
                                               table(hraci$zdravi), collapse = ", "), ")")

# =====================================================================
# 7) KONTROLA — sedí rozklad bodů?
# =====================================================================
# Pravidla z https://tattico.com/rules. Stejné konstanty jsou v app.R
# a 02_join.R — při změně pravidel je oprav všude.
message("[7/7] kontrola rozkladu bodů")

BODY_GOL     <- c(GK = 8, DEF = 6, MID = 5, FWD = 4)
BODY_CISTE_K <- c(GK = 5, DEF = 5, MID = 1, FWD = 0)

kontrola <- zive |>
  inner_join(hraci |> select(id, pozice), by = "id") |>
  mutate(
    ocek = 2L * started + 1L * subbed_on +
      goals * unname(BODY_GOL[pozice]) + 3L * assists +
      clean_sheets * unname(BODY_CISTE_K[pozice]) + victories -
      if_else(red_cards > 0, 0L, yellow_cards) - 3L * red_cards -
      3L * missed_penalties + 5L * saved_penalties,
    residuum = points - ocek
  )
nesedi <- kontrola |> filter(residuum != 0)
message("  sedí: ", nrow(kontrola) - nrow(nesedi), " / ", nrow(kontrola), " řádků")
if (nrow(nesedi)) {
  warning("ROZKLAD BODŮ NESEDÍ u ", nrow(nesedi), " řádků — Tattico pravděpodobně ",
          "změnilo pravidla. Oprav BODY_* tady, v 02_join.R i v app.R.")
  print(nesedi |> count(pozice, residuum) |> arrange(desc(n)) |> head(15))
}

# =====================================================================
message("\n--- HOTOVO ---")
message("příští kolo                : ", pristi_kolo, "  (deadline ",
        format(kola$deadline[kola$GW == pristi_kolo], "%a %d.%m. %H:%M", tz = TZ), " CET)")
message("hráčů                      : ", nrow(hraci))
message("řádků hráč × zápas         : ", nrow(zive))
message("záznamů v logu cen         : ", nrow(cena_log))
message("záznamů v logu dostupnosti : ", nrow(stav_log))
message("\nDalší krok: Rscript ../scripty/05_export_web.R")
