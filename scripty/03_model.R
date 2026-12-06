# =====================================================================
# 03_model.R — modelová část (Tattico Fantasy Serie A).
#   A) Poissonův model síly týmů + projekce nadcházejících kol
#   B) Vážená projekce bodů hráčů po složkách
#   C) Optimalizace kádru (15 hráčů, £100.0m) a sestavy + kapitána
#
# Vstup:  data/db_*.rds  (z 02_join.R)
# Výstup: vystup/*.csv + objekty v paměti
#
# Zjednodušená, samostatná verze modelu pro práci v R. Appka a web
# počítají podle app.R (prior s klesající vahou, dědění nováčků
# průměrem sestupujících, datum návratu zraněných) — tady je prior
# jen exponenciální rozpad podle stáří zápasu přes obě sezony.
#
# BODOVÁNÍ TATTICA v modelu:
#   - čisté konto a výhra týmu jsou TÝMOVÉ události -> jdou z Poissona
#     (P(neinkasuje), P(výhra)), od hráče se bere jen, jak často odehraje
#     >= 45 min (podmínka čistého konta) a jak často nastoupí (výhra)
#   - start/střídání, góly, asistence, karty, penalty -> z historie hráče
#   - žádné bonusy, DEFCON, zákroky ani srážky za obdržené góly
#   - KAPITÁN (dvojnásobek bodů) se řeší uvnitř MILP sestavy
#   - zranění se nevylučují tvrdě, ale násobí projekci pravděpodobností
#     nastoupení (p_hraje ze zdravotního stavu Tattica)
# =====================================================================

library(dplyr); library(tidyr); library(purrr); library(tibble); library(stringr)
library(ompr); library(ompr.roi); library(ROI.plugin.glpk)

dir.create("vystup", showWarnings = FALSE)

db_vysledky   <- readRDS("data/db_vysledky.rds")
db_program    <- readRDS("data/db_program.rds")
db_dedeni     <- readRDS("data/db_dedeni.rds")
db_hraci      <- readRDS("data/db_hraci.rds")
db_hraci_kola <- readRDS("data/db_hraci_kola.rds")

# =====================================================================
# LADICÍ PARAMETRY
# Všechny jsou ODHADY, ne odvozené hodnoty. Zaslouží si křížovou
# validaci na 25/26 (predikuj kolo t+1 ze stavu k t, minimalizuj chybu
# přes mřížku hodnot). Do té doby ber jako výchozí nastavení.
# =====================================================================
PAR <- list(
  hl_tym_dny    = 90,     # poločas rozpadu vah u zápasů pro sílu týmů
  hl_hrac_dny   = 90,     # poločas rozpadu vah u kol hráčů
  horizont      = 5L,     # kolik nadcházejících kol se agreguje
  rozpad_kolo   = 0.6,    # váha kola v horizontu: rozpad_kolo^offset
  elasticita_ck = 1.0,    # jak silně sílu soupeře promítat do čistých kont
  rozpocet      = 100.0,  # £m
  kadr          = c(GK = 2L, DEF = 5L, MID = 5L, FWD = 3L),
  xi_min        = c(DEF = 3L, MID = 3L, FWD = 1L),  # GK je přesně 1
  xi_max_fwd    = 3L,
  xi_velikost   = 11L,
  max_z_klubu   = 3L,
  min_kol       = 8L,     # práh historie (zápasů); pod ním je průměr jen šum
  min_p_hraje   = 0.0     # 0 = nikoho nevyřazuj, jen mu sniž projekci
)

DNES <- Sys.Date()

# =====================================================================
# A) SÍLA TÝMŮ — vážený Poissonův model gólů
# =====================================================================
# goals ~ attack_id + defence_id + home, váhy = exponenciální rozpad
# podle STÁŘÍ ZÁPASU. Vstupuje loňská sezona i letošní dohraná kola;
# rozpad se o přechod mezi sezonami postará sám.
tymy_v_datech <- sort(unique(c(db_vysledky$home, db_vysledky$away)))

goal_frame <- bind_rows(
  db_vysledky |> transmute(match_date, attack_id = home, defence_id = away,
                           home = 1L, goals = home_goals),
  db_vysledky |> transmute(match_date, attack_id = away, defence_id = home,
                           home = 0L, goals = away_goals)
) |>
  mutate(
    age_days = as.numeric(DNES - match_date),
    weight   = 0.5 ^ (age_days / PAR$hl_tym_dny),
    weight   = weight / max(weight),
    across(c(attack_id, defence_id), ~ factor(.x, levels = tymy_v_datech))
  )

poiss <- glm(goals ~ attack_id + defence_id + home,
             family = poisson(), weights = weight, data = goal_frame)

# --- nejbližší kolo a horizont -------------------------------------
# Tattico zamyká kolo 90 minut před prvním výkopem; "nejbližší" je
# první kolo, jehož deadline je ještě před námi.
nejblizsi_kolo <- db_program |>
  group_by(kolo) |> summarise(deadline = min(vykop) - 90 * 60, .groups = "drop") |>
  filter(deadline > Sys.time()) |> pull(kolo) |> min()

horizont <- db_program |>
  filter(kolo >= nejblizsi_kolo, kolo < nejblizsi_kolo + PAR$horizont)

message("Nejbližší kolo: ", nejblizsi_kolo,
        "   horizont: ", nejblizsi_kolo, "-", nejblizsi_kolo + PAR$horizont - 1L)

# --- dědění nováčků po sestupujících -------------------------------
# MODELOVÝ PŘEDPOKLAD: nováček vstupuje s koeficienty týmu, který loni
# sestoupil. Hrubé, ale lepší než nic; po pár odehraných kolech to
# přepíší jeho vlastní zápasy (jsou už v db_vysledky).
na_modelovy <- function(x) {
  m <- setNames(db_dedeni$tym_stary, db_dedeni$tym_novy)
  ifelse(x %in% tymy_v_datech, x, coalesce(unname(m[x]), x))
}

fx <- bind_rows(
  horizont |> transmute(kolo, match_date, tym = home, souper = away, home = 1L),
  horizont |> transmute(kolo, match_date, tym = away, souper = home, home = 0L)
) |>
  mutate(
    attack_id  = factor(na_modelovy(tym),    levels = tymy_v_datech),
    defence_id = factor(na_modelovy(souper), levels = tymy_v_datech)
  )

stopifnot(!any(is.na(fx$attack_id)), !any(is.na(fx$defence_id)))

fx$xg <- predict(poiss, newdata = fx, type = "response")

tym_prognoza <- fx |>
  left_join(fx |> select(kolo, match_date, tym, souper, xg_souper = xg),
            by = c("kolo", "match_date", "tym" = "souper", "souper" = "tym")) |>
  transmute(
    tym, souper, kolo, match_date,
    doma  = home == 1L,
    xgf   = xg,
    xga   = xg_souper,
    p_ciste_konto = dpois(0, xg_souper),
    # P(výhra) ze dvou nezávislých Poissonů
    p_vyhra = map2_dbl(xg, xg_souper, function(a, b) {
      m <- outer(dpois(0:12, a), dpois(0:12, b)); sum(m[lower.tri(m)]) })
  ) |>
  arrange(tym, kolo)

stopifnot(!any(is.na(tym_prognoza$xga)))

tym_prognoza <- tym_prognoza |>
  mutate(vaha_kolo = PAR$rozpad_kolo ^ (kolo - nejblizsi_kolo))

# Dvojkolo / volné kolo: sečteme počet zápasů, protože hráč týmu se
# dvěma zápasy v kole boduje dvakrát. Metriky jsou vážené průměry,
# `zapasu_h` je pak násobič objemu.
tym_metriky <- tym_prognoza |>
  group_by(tym) |>
  summarise(
    zapasu_h = sum(vaha_kolo) / sum(unique(PAR$rozpad_kolo ^ (0:(PAR$horizont - 1)))),
    xgf_h  = weighted.mean(xgf, vaha_kolo),
    xga_h  = weighted.mean(xga, vaha_kolo),
    pck_h  = weighted.mean(p_ciste_konto, vaha_kolo),
    pvy_h  = weighted.mean(p_vyhra, vaha_kolo),
    .groups = "drop"
  ) |>
  left_join(
    tym_prognoza |> filter(kolo == nejblizsi_kolo) |>
      group_by(tym) |>
      summarise(zapasu_n = n(),
                souper_n = paste(souper, collapse = "+"),
                xgf_n = mean(xgf), xga_n = mean(xga),
                pck_n = mean(p_ciste_konto), pvy_n = mean(p_vyhra),
                .groups = "drop"),
    by = "tym"
  ) |>
  mutate(zapasu_n = coalesce(zapasu_n, 0L))   # volné kolo = 0 zápasů

stopifnot(nrow(tym_metriky) == 20)

# =====================================================================
# B) PROJEKCE BODŮ HRÁČŮ
# =====================================================================
# Rozklad na složky je nutný, protože každá reaguje na soupeře jinak:
#   - start/střídání, karty            -> na soupeři nezávisí (bereme průměr)
#   - góly, asistence, neprom. penalty -> škálují útočnou silou týmu
#   - chycené penalty (GK)             -> škálují silou soupeřova útoku
#   - čisté konto, výhra               -> PŘÍMO z Poissona × četnost hráče
BODY_CISTE_K <- c(GK = 5, DEF = 5, MID = 1, FWD = 0)

hraci_slozky <- db_hraci_kola |>
  filter(!is.na(id)) |>
  mutate(w = 0.5 ^ (as.numeric(DNES - datum) / PAR$hl_hrac_dny),
         r_hral = as.numeric(played | minutes > 0),
         r_45   = as.numeric(minutes >= 45)) |>
  group_by(id) |>
  summarise(
    kol         = n(),
    minuty_prum = weighted.mean(minutes, w),
    across(c(b_nastup, b_goly, b_asistence, b_penalty, b_karty, b_chytane,
             r_hral, r_45),
           ~ weighted.mean(.x, w), .names = "{.col}_avg"),
    .groups = "drop"
  )

# Historie je v 02_join.R rozložená už s LETOŠNÍ pozicí Tattica,
# takže body za gól odpovídají letošní sazbě.
projekce <- db_hraci |>
  mutate(code = id) |>
  inner_join(hraci_slozky, by = "id") |>
  inner_join(tym_metriky, by = "tym") |>
  mutate(
    af_h  = xgf_h / mean(tym_metriky$xgf_h),
    af_n  = xgf_n / mean(tym_metriky$xgf_n, na.rm = TRUE),
    sf_h  = xga_h / mean(tym_metriky$xga_h),   # škála pro chycené penalty
    sf_n  = xga_n / mean(tym_metriky$xga_n, na.rm = TRUE),

    ck_h  = unname(BODY_CISTE_K[pozice]) * pck_h ^ PAR$elasticita_ck * r_45_avg,
    ck_n  = unname(BODY_CISTE_K[pozice]) * pck_n ^ PAR$elasticita_ck * r_45_avg,
    vy_h  = pvy_h * r_hral_avg,
    vy_n  = pvy_n * r_hral_avg,

    # body na ZÁPAS
    zap_h = b_nastup_avg + b_karty_avg + ck_h + vy_h +
            (b_goly_avg + b_asistence_avg + b_penalty_avg) * af_h +
            b_chytane_avg * sf_h,
    zap_n = b_nastup_avg + b_karty_avg + ck_n + vy_n +
            (b_goly_avg + b_asistence_avg + b_penalty_avg) * af_n +
            b_chytane_avg * sf_n,

    # body na KOLO = body na zápas × počet zápasů v kole × p(nastoupí)
    proj_h = zap_h * zapasu_h * p_hraje,
    proj_n = coalesce(zap_n, 0) * zapasu_n * p_hraje,
    hodnota = proj_h / cena
  )

# --- kdo do optimalizace nevstupuje ---------------------------------
# 1) hráči bez historie i bez letošních zápasů (nemáme z čeho projektovat)
# 2) hráči pod prahem odehraných kol — jeden gól v jednom startu by je
#    jinak vystřelil na špičku žebříčku
# 3) hráči pod prahem pravděpodobnosti nastoupení (default 0 = nikdo)
pool <- projekce |>
  filter(kol >= PAR$min_kol, p_hraje > PAR$min_p_hraje, !is.na(cena))

message("Do optimalizace vstupuje ", nrow(pool), " hráčů z ", nrow(db_hraci),
        " v kádru (vyřazeno: ", nrow(db_hraci) - nrow(pool), ")")

# =====================================================================
# C) OPTIMALIZACE
# =====================================================================
# Verze s podporou FIXNÍCH hráčů (už rozhodnutých) a TRVALE VYLOUČENÝCH
# (nesmí se vrátit, typicky vyměněný hráč). Prázdné = plná optimalizace.
vyber_kadr <- function(pool, kriterium = "proj_h",
                       fixni = pool[0, ], vyloucit_code = integer(0)) {

  stopifnot(all(c("code", "pozice", "cena", "tym") %in% names(fixni)))

  d <- pool |>
    filter(!is.na(cena), !is.na(.data[[kriterium]]),
           !code %in% fixni$code, !code %in% vyloucit_code)

  zbyv_rozpocet <- PAR$rozpocet - sum(fixni$cena)
  if (zbyv_rozpocet < 0) stop("Fixní hráči sami přesahují rozpočet")

  zbyv_kadr <- PAR$kadr - table(factor(fixni$pozice, levels = names(PAR$kadr)))
  if (any(zbyv_kadr < 0)) stop("Fixní hráči přesahují počet slotů na pozici")

  poc_klub_fix <- table(factor(fixni$tym, levels = unique(c(d$tym, fixni$tym))))

  n <- nrow(d); val <- d[[kriterium]]
  cena <- d$cena; poz <- d$pozice; klub <- d$tym

  m <- MIPModel() |>
    add_variable(x[i], i = 1:n, type = "binary") |>
    set_objective(sum_over(val[i] * x[i], i = 1:n), "max") |>
    add_constraint(sum_over(cena[i] * x[i], i = 1:n) <= zbyv_rozpocet) |>
    add_constraint(sum_over(x[i], i = 1:n, poz[i] == p) == as.integer(zbyv_kadr[[p]]),
                   p = names(PAR$kadr)) |>
    add_constraint(sum_over(x[i], i = 1:n, klub[i] == cl) <=
                     PAR$max_z_klubu - as.integer(poc_klub_fix[cl]),
                   cl = unique(klub))

  res <- solve_model(m, with_ROI(solver = "glpk"))
  if (solver_status(res) != "success") stop("Kádr: řešení nenalezeno")
  bind_rows(fixni, d[get_solution(res, x[i]) |> filter(value > 0.5) |> pull(i), ])
}

# --- sestava + kapitán ----------------------------------------------
# Kapitán se řeší v TÉŽE úloze, ne až po ní: binární c[i] přidá hráči
# jeho body ještě jednou, takže optimalizace může kvůli kapitánovi
# záměrně nasadit hráče, který by jinak zůstal na lavičce.
vyber_sestavu <- function(kadr, kriterium = "proj_n") {
  n <- nrow(kadr); val <- kadr[[kriterium]]; poz <- kadr$pozice

  m <- MIPModel() |>
    add_variable(x[i], i = 1:n, type = "binary") |>
    add_variable(cp[i], i = 1:n, type = "binary") |>
    set_objective(sum_over(val[i] * x[i], i = 1:n) +
                  sum_over(val[i] * cp[i], i = 1:n), "max") |>
    add_constraint(sum_over(x[i], i = 1:n) == PAR$xi_velikost) |>
    add_constraint(sum_over(x[i], i = 1:n, poz[i] == "GK") == 1) |>
    add_constraint(sum_over(x[i], i = 1:n, poz[i] == p) >= PAR$xi_min[[p]],
                   p = names(PAR$xi_min)) |>
    add_constraint(sum_over(x[i], i = 1:n, poz[i] == "FWD") <= PAR$xi_max_fwd) |>
    add_constraint(sum_over(cp[i], i = 1:n) == 1) |>
    add_constraint(cp[i] <= x[i], i = 1:n)

  res <- solve_model(m, with_ROI(solver = "glpk"))
  if (solver_status(res) != "success") stop("Sestava: řešení nenalezeno")

  sel <- get_solution(res, x[i])  |> filter(value > 0.5) |> pull(i)
  kap <- get_solution(res, cp[i]) |> filter(value > 0.5) |> pull(i)

  lav <- kadr[-sel, ]
  list(sestava  = kadr[sel, ],
       kapitan  = kadr[kap, ],
       # lavička: brankář zvlášť, poli hráči v pořadí náhradování
       lavicka  = bind_rows(lav |> filter(pozice == "GK"),
                            lav |> filter(pozice != "GK") |>
                              arrange(desc(.data[[kriterium]]))))
}

kadr <- vyber_kadr(pool)
stopifnot(sum(kadr$cena) <= PAR$rozpocet + 1e-9)

# =====================================================================
# MOŽNOSTI — N variant na každý slot kádru
# =====================================================================
N_VARIANT  <- 5L
POZ_PORADI <- c("GK", "DEF", "MID", "FWD")

kadr_sloty <- kadr |>
  arrange(factor(pozice, POZ_PORADI), desc(proj_h)) |>
  group_by(pozice) |> mutate(slot = paste0(pozice, row_number())) |> ungroup()

moznosti <- map_dfr(seq_len(nrow(kadr_sloty)), function(i) {
  h <- kadr_sloty[i, ]
  alt <- pool |>
    filter(pozice == h$pozice, cena <= h$cena, !code %in% kadr_sloty$code) |>
    slice_max(proj_h, n = N_VARIANT - 1L)
  bind_rows(h, alt) |>
    transmute(slot = h$slot, poradi = row_number(),
              code, hrac, tym, pozice, cena,
              proj_h = round(proj_h, 2), proj_n = round(proj_n, 2),
              p_hraje)
}) |>
  mutate(slot = factor(slot, levels = kadr_sloty$slot)) |>
  arrange(slot, poradi)

# =====================================================================
# sestav_tym() — druhá optimalizace z ručně zvolené kombinace
# =====================================================================
#   sestav_tym()                          # vše na variantě 1
#   sestav_tym(c(DEF2 = 3, MID1 = 2))     # změní jen dva sloty
#   sestav_tym(c(MID3 = "Nico Paz"))      # hráč mimo nabídku, dle jména v Tatticu
# Při shodném jménu ve víc klubech uveď "Jméno / Klub".
najdi_hrace_podle_jmena <- function(vstup) {
  casti <- str_split(vstup, "\\s*/\\s*", n = 2)[[1]]
  jmeno <- str_trim(casti[1])
  klub  <- if (length(casti) > 1) str_trim(casti[2]) else NA_character_

  kand <- db_hraci |> filter(hrac == jmeno)
  if (!is.na(klub)) kand <- kand |> filter(tym == klub)

  if (nrow(kand) == 0)
    stop("Hráč '", vstup, "' nenalezen. Zkontroluj zápis (viz db_hraci$hrac).")
  if (nrow(kand) > 1)
    stop("Jméno '", jmeno, "' není jednoznačné (kluby: ",
         paste(kand$tym, collapse = ", "), "). Uveď 'Jméno / Klub'.")
  kand
}

sestav_tym <- function(volba = NULL) {
  sloty <- levels(moznosti$slot)

  v <- setNames(rep("1", length(sloty)), sloty)
  if (!is.null(volba)) {
    volba <- as.character(volba)
    if (!is.null(names(volba))) {
      nezname <- setdiff(names(volba), sloty)
      if (length(nezname)) stop("Neznámé sloty: ", paste(nezname, collapse = ", "))
      v[names(volba)] <- volba
    } else {
      if (length(volba) != length(sloty))
        stop("Nepojmenovaná volba musí mít délku ", length(sloty),
             " (pořadí: ", paste(sloty, collapse = ", "), ")")
      v[] <- volba
    }
  }

  vyber <- imap_dfr(v, function(rv, s) {
    poz_slotu <- str_remove(s, "[0-9]+$")

    if (str_detect(rv, "^[0-9]+$")) {
      p <- as.integer(rv)
      kand <- moznosti |> filter(slot == s)
      if (p < 1 || p > nrow(kand))
        stop("Slot ", s, ": varianta ", p, " neexistuje (k dispozici 1-", nrow(kand), ")")
      kand[p, ] |> select(slot, code, hrac, tym, pozice, cena, proj_h, proj_n, p_hraje)
    } else {
      h <- najdi_hrace_podle_jmena(rv)
      if (h$pozice != poz_slotu)
        stop("Hráč '", h$hrac, "' hraje na pozici ", h$pozice,
             ", ale slot ", s, " je pro ", poz_slotu)
      pr <- pool |> filter(code == h$code)
      if (nrow(pr) == 1) {
        proj_h <- round(pr$proj_h, 2); proj_n <- round(pr$proj_n, 2)
      } else {
        warning("Hráč '", h$hrac, "' nemá projekci (chybí historie nebo je pod ",
                "prahem ", PAR$min_kol, " kol) — proj_h i proj_n = 0")
        proj_h <- 0; proj_n <- 0
      }
      tibble(slot = s, code = h$code, hrac = h$hrac, tym = h$tym,
             pozice = h$pozice, cena = h$cena,
             proj_h = proj_h, proj_n = proj_n, p_hraje = h$p_hraje)
    }
  })

  # --- validace ---
  if (anyDuplicated(vyber$code)) {
    dupl <- vyber |> group_by(code) |> filter(n() > 1) |> ungroup()
    stop("Stejný hráč vybrán ve víc slotech:\n", paste(unique(dupl$hrac), collapse = ", "))
  }
  if (sum(vyber$cena) > PAR$rozpocet)
    stop("Rozpočet překročen o ", round(sum(vyber$cena) - PAR$rozpocet, 1),
         "m (", sum(vyber$cena), " > ", PAR$rozpocet, ")")

  prekroc <- vyber |> count(tym) |> filter(n > PAR$max_z_klubu)
  if (nrow(prekroc))
    stop("Limit ", PAR$max_z_klubu, " hráčů z klubu překročen: ",
         paste0(prekroc$tym, " (", prekroc$n, ")", collapse = ", "))

  vysl <- vyber_sestavu(vyber)
  body_ocek <- sum(vysl$sestava$proj_n) + vysl$kapitan$proj_n

  cat("\nRozpočet:", sum(vyber$cena), "/", PAR$rozpocet,
      "  |  zbývá:", round(PAR$rozpocet - sum(vyber$cena), 1), "\n")
  cat("Očekávané body kola", nejblizsi_kolo, "(vč. kapitána):", round(body_ocek, 2), "\n")
  cat("\n--- ZÁKLADNÍ SESTAVA ---\n")
  print(vysl$sestava |> arrange(factor(pozice, POZ_PORADI), desc(proj_n)) |>
          select(hrac, tym, pozice, cena, proj_n, proj_h, p_hraje))
  cat("\n--- LAVIČKA (GK, pak pořadí náhradování) ---\n")
  print(vysl$lavicka |> select(hrac, tym, pozice, cena, proj_n, proj_h, p_hraje))
  cat("\n--- KAPITÁN ---\n")
  print(vysl$kapitan |> select(hrac, tym, pozice, proj_n))

  invisible(list(kadr = vyber, sestava = vysl$sestava,
                 lavicka = vysl$lavicka, kapitan = vysl$kapitan,
                 body_ocek = body_ocek))
}

# výchozí běh: všechny sloty na variantě 1 = čistý výstup optimalizace
vysledek <- sestav_tym()

cat("\n===== MOŽNOSTI NA KAŽDÝ SLOT =====\n")
print(moznosti, n = nrow(moznosti))

# =====================================================================
# VÝSTUPY
# =====================================================================
write.csv(moznosti, "vystup/moznosti.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(vysledek$sestava |> arrange(factor(pozice, POZ_PORADI), desc(proj_n)) |>
            mutate(across(where(is.numeric), ~ round(.x, 2))),
          "vystup/sestava.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(vysledek$lavicka |> mutate(across(where(is.numeric), ~ round(.x, 2))),
          "vystup/lavicka.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tym_metriky |> mutate(across(where(is.numeric), ~ round(.x, 3))),
          "vystup/tym_metriky.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(pool |> arrange(desc(proj_h)) |>
            select(hrac, tym, pozice, cena, proj_h, proj_n, hodnota,
                   p_hraje, kol, minuty_prum) |>
            mutate(across(where(is.numeric), ~ round(.x, 2))),
          "vystup/pool.csv", row.names = FALSE, fileEncoding = "UTF-8")

# =====================================================================
# CO TENHLE MODEL JEŠTĚ NEUMÍ (vědomě, ne omylem)
# =====================================================================
# 1) PŘESTUPY. Optimalizuje kádr od nuly, jako by byl každý týden
#    Tactical Overhaul. Reálně máš 1 volný přestup (bankovatelný do 5) a -5 bodů
#    za každý další. Správně je to víceperiodická úloha přes horizont,
#    ne 15krát jednoperiodický knapsack. Tohle je největší díra.
# 2) PRODEJNÍ CENA. U Tattica se prodává za aktuální cenu, tady
#    žádná díra není (na rozdíl od FPL).
# 3) CHIPY (Tactical Overhaul, Underdog, Fortress, Total Football).
# 4) VARIANCE. Optimalizuje střední hodnotu. Pro honbu na rank v miniligách
#    je relevantní i rozptyl a vlastnictví hráče (`vlastni_pct` je v datech).
# 5) AUTOMATICKÉ STŘÍDÁNÍ. Lavička je seřazená, ale očekávané body
#    z autosubů se do cíle nezapočítávají.
