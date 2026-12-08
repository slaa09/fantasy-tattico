# =====================================================================
# 05_export_web.R — export modelu (Tattico) pro statickou stránku na GitHub Pages.
#
# Spouštěj z adresáře data/ (stejně jako 04_update.R), po něm:
#   cd data && Rscript ../scripty/04_update.R && Rscript ../scripty/05_export_web.R
# pak commit + push souboru docs/data.json.
#
# Model se NEDUPLIKUJE: skript načte definice z app.R (PAR, priprav(), ...)
# a vynechá jen Shiny UI/server. Změna modelu v app.R se tak promítne
# i do webu. Optimalizace sestavy a přestupy počítá až prohlížeč z
# proj_n / proj_h, protože závisí na kádru konkrétního uživatele.
# =====================================================================

suppressPackageStartupMessages({
  library(jsonlite)
})

najdi_app <- function() {
  kand <- c("../scripty/app.R", "scripty/app.R", "app.R")
  p <- kand[file.exists(kand)][1]
  if (is.na(p)) stop("app.R nenalezen — spouštěj z adresáře data/")
  p
}

# Vyhodnotí app.R kromě ui <- ..., server <- ... a shinyApp(...).
exprs <- parse(najdi_app(), encoding = "UTF-8")
for (e in exprs) {
  if (is.call(e)) {
    hlava <- as.character(e[[1]])
    if (identical(hlava, "shinyApp")) next
    if (hlava %in% c("<-", "=") && as.character(e[[2]]) %in% c("ui", "server")) next
  }
  suppressPackageStartupMessages(eval(e, envir = globalenv()))
}

message("Počítám model…")
RAW <- nacti_data()
D   <- priprav(RAW)

iso <- function(t) if (length(t) == 0 || is.na(t)) NA_character_ else
  format(as.POSIXct(t), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

tymy_nazvy <- RAW$kluby |> transmute(tym = kod, nazev)

# app.R značí soupeře česky (D = doma, V = venku); web je anglicky.
D$pool$souper_n        <- str_replace_all(D$pool$souper_n,        c(" \\(D\\)" = " (H)", " \\(V\\)" = " (A)"))
D$tym_metriky$souper_n <- str_replace_all(D$tym_metriky$souper_n, c(" \\(D\\)" = " (H)", " \\(V\\)" = " (A)"))

hraci <- D$pool |>
  transmute(
    id = element, code, name = hrac, full = jmeno, team = tym, pos = pozice,
    price = cena, proj_n = round(proj_n, 3), proj_h = round(proj_h, 3),
    mins = round(e_minuty), status, p_play = round(p_hraje, 2),
    p_play_h = round(p_hraje_h, 2),
    news = zprava, opp = souper_n, sel = vlastni_pct,
    pts = coalesce(body_letos, 0L), avail = !nedostupny
  ) |>
  arrange(desc(proj_n))

zapasy <- D$zapasy_view |>
  transmute(gw = kolo, date = format(match_date), home, away,
            xg_h = round(xg_home, 2), xg_a = round(xg_away, 2),
            p_h = round(p_home, 3), p_d = round(p_draw, 3), p_a = round(p_away, 3))

tymy <- D$tym_metriky |>
  left_join(tymy_nazvy, by = "tym") |>
  transmute(team = tym, name = nazev, opp = souper_n, games_n = zapasu_n,
            xgf_n = round(xgf_n, 2), xga_n = round(xga_n, 2), cs_n = round(pck_n, 3),
            win_n = round(pvy_n, 3),
            xgf_h = round(xgf_h, 2), xga_h = round(xga_h, 2), cs_h = round(pck_h, 3),
            win_h = round(pvy_h, 3)) |>
  arrange(desc(xgf_n - xga_n))

out <- list(
  meta = list(
    generated   = iso(Sys.time()),
    data_from   = iso(RAW$stazeno),
    last_gw     = D$akt_kolo,
    running_gw  = D$bezici_kolo,   # NA -> null (NULL by se zapsalo jako {})
    next_gw     = D$pristi_kolo,
    deadline    = iso(D$uzaverka_pristi),
    horizon     = PAR$horizont,
    horizon_gws = range(D$zapasy_view$kolo),
    decay       = PAR$rozpad_kolo,
    norma_h     = round(D$norma_h, 4),
    hit         = PAR$cena_hitu,
    max_club    = PAR$max_z_klubu,
    max_cand    = PAR$max_kandidatu,
    budget      = PAR$rozpocet,
    squad       = as.list(PAR$kadr),
    formations  = unname(split(as.matrix(FORMACE), seq_len(nrow(FORMACE)))),
    warnings    = as.list(D$zpravy),
    diag        = list(
      check_ok   = D$kontrola$sedi,
      check_rows = D$kontrola$radku,
      matched    = D$sparovano,
      players    = nrow(D$db_hraci),
      w_last     = round(D$w_minula, 4),
      promoted   = as.list(D$novacci),
      relegated  = as.list(D$sestupujici)
    )
  ),
  players  = hraci,
  fixtures = zapasy,
  teams    = tymy
)

cil <- if (dir.exists("../docs") || dir.exists("../scripty")) "../docs" else "docs"
dir.create(cil, showWarnings = FALSE)
soubor <- file.path(cil, "data.json")
write_json(out, soubor, dataframe = "rows", auto_unbox = TRUE, na = "null",
           digits = NA, pretty = FALSE)

message("Zapsáno: ", normalizePath(soubor), "  (", round(file.size(soubor) / 1024), " kB)")
message("hráčů: ", nrow(hraci), "  |  zápasů v horizontu: ", nrow(zapasy),
        "  |  příští kolo: ", D$pristi_kolo)
message("Další krok: git add docs/data.json && git commit -m 'Data GW", D$akt_kolo,
        "' && git push")
