# fantasy-tattico

Model pro [Tattico Fantasy Serie A](https://tattico.com): predikce bodů hráčů,
síla týmů (xG / xGA, šance na čisté konto a výhru) a doporučení sestavy
a přestupů. Obdoba projektu fantasy-pl, jen s daty a pravidly Tattica.

- **Web (GitHub Pages):** statická stránka v `docs/`, čte předpočítaný
  `docs/data.json`. Tým se načte ze zdrojového kódu stránky *Points* na
  Tatticu (`view-source:https://tattico.com/points/<ID>`), nebo se poskládá
  ručně (funguje i na telefonu).
- **Shiny appka:** `scripty/app.R` (plná verze s ručním skládáním kádru).

## Struktura

| Soubor | K čemu je |
|---|---|
| `scripty/00_setup.R` | instalace R balíčků (jednorázově) |
| `scripty/01_stahovani.R` | jednorázově — z archivu `data/data/detail/` (API-Football) postaví historii 25/26 s body **podle pravidel Tattica** |
| `scripty/04_update.R` | **každé kolo** — stáhne aktuální data z tattico.com a spáruje hráče s historií |
| `scripty/02_join.R`, `03_model.R` | analytické tabulky a zjednodušený model pro práci v R (pro web nejsou potřeba) |
| `scripty/05_export_web.R` | **každé kolo** — spočítá model a zapíše `docs/data.json` |
| `scripty/app.R` | Shiny appka; zároveň zdroj modelu, který používá i web |
| `data/data/*.rds` | stažená data a logy cen a dostupnosti |
| `data/data/detail/` | archiv API-Football Serie A 2010–2026 (zápasy, sestavy, události, statistiky hráčů) |
| `docs/` | webová stránka |

## Odkud jsou data

Tattico nemá veřejné API pro hráče (oficiální `/api/v1` umí jen tabulky lig),
takže `04_update.R` čte totéž, co jejich web:

- `/players?page=N` — seznam hráčů (jen ID),
- `/players/{id}/info` — JSON s cenou, vlastnictvím, zdravotním stavem
  a **statistikami po zápasech včetně bodů Tattica**,
- `/fixtures-and-results` (+ `/more?from=N`) — rozpis a výsledky,
- `/injuries-and-suspensions` — předpokládané datum návratu.

Tattico běží teprve od sezony 26/27, takže loňské body neexistují. Prior se
proto **rekonstruuje** z archivu API-Football 25/26 (`01_stahovani.R`): start /
střídání, góly, asistence, karty, penalty, výhra týmu a čisté konto podle
času hráče na hřišti (střídání a červené karty z událostí). Hráči se s historií
párují podle jména a klubu (`data/data/mapa_hracu.rds`); chybné nebo chybějící
páry jde opravit v `data/data/mapa_rucne.csv` (sloupce `id,api_id`, ID Tattica
a ID API-Football; `api_id` prázdné = nepárovat).

## Bodování Tattica (v modelu)

| Událost | GK | DEF | MID | FWD |
|---|---|---|---|---|
| Start v základu | +2 | +2 | +2 | +2 |
| Střídání | +1 | +1 | +1 | +1 |
| Gól | +8 | +6 | +5 | +4 |
| Asistence | +3 | +3 | +3 | +3 |
| Čisté konto (≥ 45 min) | +5 | +5 | +1 | 0 |
| Výhra týmu (kdo nastoupil) | +1 | +1 | +1 | +1 |
| ŽK / ČK (při obou jen ČK) | −1 / −3 | | | |
| Neproměněná penalta | −3 | | | |
| Chycená penalta | +5 | | | |

Dále: kádr 2/5/5/3 za £100m, max. 3 hráči z klubu, XI = 1 GK, aspoň 3 DEF,
aspoň 3 MID, 1–3 FWD, kapitán 2×, přestup navíc −5 bodů, nákup i prodej za
aktuální cenu, deadline 90 min před prvním výkopem kola (časy v CET).
Pravidla jsou ověřená: rozklad sedí na všech letošních řádcích hráč × zápas.

## Aktualizace dat každé kolo

Ideálně **ráno po posledním zápase kola** a případně ještě jednou **těsně
před deadlinem**, protože ceny a zprávy o zraněních se mění až do něj.

```bash
cd data                                   # skripty se spouštějí z adresáře data/
Rscript ../scripty/04_update.R            # 1) stáhne nová data (~4 min, ~600 požadavků)
Rscript ../scripty/05_export_web.R        # 2) spočítá model, zapíše docs/data.json
cd ..
git add docs/data.json data/              # 3) zveřejní
git commit -m "Data GW14"                 #    (číslo kola podle výpisu skriptu)
git push
```

Na začátku nové sezony (nebo kdykoli se změní archiv v `data/data/detail/`)
nejdřív `Rscript ../scripty/01_stahovani.R` — v něm se nastavuje i
`SEZONA_HIST`.

### Co kontrolovat ve výpisu

- **`04_update.R`**
  - `hráčů: N (web hlásí N)` — obě čísla se mají shodovat.
  - `spárováno: X / N` a seznam nespárovaných s nejvíc minutami — nováčci
    v lize jsou v pořádku, jinak zápis jména oprav v `mapa_rucne.csv`.
  - `sedí: X / X řádků` — pokud ne, Tattico změnilo pravidla bodování a je
    potřeba upravit konstanty `BODY_*` v `04_update.R`, `02_join.R`,
    `01_stahovani.R` i `app.R`.
  - `příští kolo` a deadline.
- **`05_export_web.R`**
  - `příští kolo: N` — kolo, pro které web predikuje.

### Ověření před pushnutím (volitelné)

```bash
cd docs && python3 -m http.server 8000    # pak otevři http://localhost:8000
```

### Když něco nejde

- Body i statistiky se při každém běhu stahují celé znovu, takže zmeškaný běh
  nevadí — **kromě logů cen a zranění** (`cena_log.rds`, `stav_log.rds`), ty
  zachytí jen stav v okamžiku spuštění.
- Stahování spadne na parsování HTML → Tattico změnilo web; podívej se na
  sekci 1 (rozpis) nebo 4 (zranění) v `04_update.R`.
- `there is no package called …` → `Rscript scripty/00_setup.R`. Optimalizér
  v `03_model.R` / `app.R` potřebuje systémovou knihovnu GLPK
  (`sudo apt-get install -y libglpk-dev`).
- Model se mění **jen v `scripty/app.R`** (funkce `priprav()` a `PAR`);
  `05_export_web.R` ho odtamtud načítá, takže web i appka počítají stejně.
