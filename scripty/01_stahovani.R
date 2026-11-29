# =====================================================================
# 01_stahovani.R — POUZE stahování dat (verze pro Fantasy Premier League).
# Výstup: soubory v adresáři data/
#
# ZDROJE — oproti Serii A se změnily úplně:
#   (a) HISTORIE 25/26 = archiv vaastav/Fantasy-Premier-League na GitHubu.
#       Zmražená, kompletní (380 zápasů, 38 kol, 29 757 řádků hráč×zápas),
#       obsahuje i BODY spočítané samotným FPL včetně bonusů.
#   (b) AKTUÁLNÍ SEZONA 26/27 = oficiální FPL API, bez klíče, bez limitu.
#   (c) VÝSLEDKY ZÁPASŮ pro Poissona = fixtures.csv z téhož archivu,
#       tedy ve stejném ID prostoru jako všechno ostatní.
#
# Žádné API-Football, žádný football-data.co.uk, žádný openfootball,
# žádný scraping cen. Vše se joinuje přes stabilní FPL `code`.
# =====================================================================

library(httr2); library(jsonlite)
library(dplyr); library(purrr); library(tibble); library(stringr); library(readr)

dir.create("data", showWarnings = FALSE)

`%||%` <- function(a, b) if (is.null(a)) b else a

# TRUE = stáhni znovu i to, co už v data/ leží.
# POZOR: aktuální sezona (bootstrap, fixtures, live) se mění každý týden,
# takže na začátku každého kola pouštěj s FORCE <- TRUE.
FORCE <- FALSE

SEZONA_HIST <- "2025-26"   # zdroj historie
REPO <- paste0("https://raw.githubusercontent.com/vaastav/",
               "Fantasy-Premier-League/master/data/", SEZONA_HIST, "/")
FPL  <- "https://fantasy.premierleague.com/api"

cached <- function(soubor, expr) {
  cesta <- file.path("data", soubor)
  if (!FORCE && file.exists(cesta)) {
    message("[cache] ", soubor)
    return(readRDS(cesta))
  }
  message("[stahuji] ", soubor)
  x <- expr
  saveRDS(x, cesta)
  x
}

fpl_get <- function(path) {
  request(paste0(FPL, path)) |>
    req_headers(`User-Agent` = "Mozilla/5.0 (R fantasy model)") |>
    req_retry(max_tries = 3) |>
    req_throttle(rate = 30 / 60) |>
    req_perform() |>
    resp_body_string() |>
    fromJSON(simplifyVector = TRUE)
}

# =====================================================================
# 1) HISTORIE 25/26 — čtyři CSV z archivu
# =====================================================================
# hist_kola: jeden řádek na hráč × zápas. Sloupec `element` je ID hráče
#            V RÁMCI SEZONY 25/26 — mezi sezonami se přečísluje, takže
#            se na něj nesmí navazovat. Most přes sezony je `code`
#            v hist_hraci (viz níže).
hist_kola <- cached("hist_kola.rds", {
  read_csv(paste0(REPO, "gws/merged_gw.csv"), show_col_types = FALSE)
})
stopifnot(nrow(hist_kola) > 25000, max(hist_kola$GW) == 38)

# hist_hraci: 841 hráčů 25/26. Klíčové sloupce: id (= element), code
#             (STABILNÍ napříč sezonami), team_code.
hist_hraci <- cached("hist_hraci.rds", {
  read_csv(paste0(REPO, "players_raw.csv"), show_col_types = FALSE)
})
stopifnot(all(c("id", "code", "team_code", "element_type") %in% names(hist_hraci)),
          !anyDuplicated(hist_hraci$code))

hist_tymy <- cached("hist_tymy.rds", {
  read_csv(paste0(REPO, "teams.csv"), show_col_types = FALSE)
})
stopifnot(nrow(hist_tymy) == 20, !anyDuplicated(hist_tymy$code))

# hist_zapasy: 380 zápasů se skóre. Nahrazuje football-data.co.uk —
#              stejná data, ale v ID prostoru FPL, takže odpadá celé
#              mapování názvů týmů mezi zdroji.
hist_zapasy <- cached("hist_zapasy.rds", {
  read_csv(paste0(REPO, "fixtures.csv"), show_col_types = FALSE)
})
stopifnot(nrow(hist_zapasy) == 380, all(hist_zapasy$finished))

# =====================================================================
# 2) AKTUÁLNÍ SEZONA 26/27 — bootstrap-static
# =====================================================================
# Jediný request. Obsahuje: hráče (elements) s cenou, pozicí, klubem,
# statusem zranění a stabilním `code`; týmy; kola (events).
boot <- cached("boot.rds", fpl_get("/bootstrap-static/"))

stopifnot(is.data.frame(boot$elements), nrow(boot$elements) > 400)
stopifnot(all(c("code", "now_cost", "element_type", "team", "status",
                "chance_of_playing_next_round", "web_name") %in% names(boot$elements)))
stopifnot(nrow(boot$teams) == 20, !anyDuplicated(boot$teams$code))

# element_type 1=GKP 2=DEF 3=MID 4=FWD. Pokud FPL drží i typ 5 (manažer
# kvůli chipu Assistant Manager), 02_join.R ho odfiltruje — sem to jen
# vypíšeme, ať je vidět, s čím se pracuje.
message("element_types: ",
        paste(boot$element_types$singular_name_short, collapse = ", "))

# =====================================================================
# 3) ROZPIS 26/27 — fixtures
# =====================================================================
# Nahrazuje openfootball. `event` = číslo kola, NA = zápas zatím
# nepřiřazený ke kolu (odložený). team_h/team_a jsou ID z boot$teams.
program <- cached("program.rds", fpl_get("/fixtures/"))
stopifnot(nrow(program) == 380)

kola_dohrana <- program |> filter(finished) |> pull(event) |> unique() |> sort()
message("dohraných kol 26/27: ", length(kola_dohrana))

# =====================================================================
# 4) LETOŠNÍ VÝKONY — /event/{gw}/live/
# =====================================================================
# Jeden request na kolo (ne na hráče). Vrací pro každého hráče součet
# statistik za celé kolo, tedy ve stejné granularitě, do jaké v 02
# agregujeme i historii.
#
# NEOVĚŘENO: nemám odsud přístup na fantasy.premierleague.com, takže
# přesné názvy sloupců v `stats` (hlavně defenzivní příspěvek) ověř při
# prvním běhu — kontrola v 02 to odchytí, ale radši se podívej sám.
zive <- cached("zive.rds", {
  if (length(kola_dohrana) == 0) {
    tibble()
  } else {
    map_dfr(kola_dohrana, function(gw) {
      r <- fpl_get(sprintf("/event/%d/live/", gw))
      st <- r$elements$stats
      if (is.null(st)) return(NULL)
      bind_cols(tibble(GW = gw, element = r$elements$id), as_tibble(st))
    })
  }
})

# =====================================================================
message("\n--- HOTOVO ---")
message("historie hráč×zápas 25/26 : ", nrow(hist_kola))
message("hráčů v historii 25/26    : ", nrow(hist_hraci))
message("zápasů 25/26              : ", nrow(hist_zapasy))
message("hráčů v kádru 26/27       : ", nrow(boot$elements))
message("zápasů v rozpisu 26/27    : ", nrow(program))
message("dohraných kol 26/27       : ", length(kola_dohrana))
message("řádků z živých dat 26/27  : ", nrow(zive))
