# fantasy-pl

Model pro Fantasy Premier League: predikce bodů hráčů, síla týmů (xG / xGA)
a doporučení sestavy a přestupů.

- **Web (GitHub Pages):** https://slaa09.github.io/fantasy-pl/ — statická
  stránka v `docs/`, čte předpočítaný `docs/data.json`.
- **Shiny appka:** `scripty/app.R` (plná verze s ručním skládáním kádru).

## Struktura

| Soubor | K čemu je |
|---|---|
| `scripty/00_setup.R` | instalace R balíčků (jednorázově) |
| `scripty/01_stahovani.R` | jednorázové stažení historie 25/26 |
| `scripty/04_update.R` | **každé kolo** — stáhne aktuální data z FPL API |
| `scripty/02_join.R`, `03_model.R` | analytické tabulky a model pro práci v R (pro web nejsou potřeba) |
| `scripty/05_export_web.R` | **každé kolo** — spočítá model a zapíše `docs/data.json` |
| `scripty/app.R` | Shiny appka; zároveň zdroj modelu, který používá i web |
| `data/data/*.rds` | stažená data a logy cen a dostupnosti |
| `docs/` | webová stránka |

## Aktualizace dat každé kolo

Ideálně **ráno po posledním zápase kola** (FPL kolo uzavře až po dopočítání
bonusů) a případně ještě jednou **těsně před deadlinem**, protože ceny
a zprávy o zraněních se mění až do něj.

```bash
cd data                                   # skripty se spouštějí z adresáře data/
Rscript ../scripty/04_update.R            # 1) stáhne nová data
Rscript ../scripty/05_export_web.R        # 2) spočítá model, zapíše docs/data.json
cd ..
git add docs/data.json data/              # 3) zveřejní
git commit -m "Data GW13"                 #    (číslo kola podle výpisu skriptu)
git push
```

GitHub Pages stránku přenasadí sám, obvykle do minuty.

### Co kontrolovat ve výpisu

- **`04_update.R`**
  - `stahuji kola: …` — měla by tam být všechna nově dohraná kola. Kolo, které
    je dohrané, ale FPL ho ještě neuzavřelo, se použije, ale neuloží do cache
    (bonusy jsou provizorní); při dalším spuštění se stáhne znovu.
  - `kontrola rozkladu bodů: sedí X / X` — pokud nesedí řádky mimo dvojkola,
    FPL změnilo pravidla bodování a je potřeba upravit konstanty
    `BODY_*` / `PRAH_DEFCON` v `04_update.R`, `02_join.R` i `app.R`.
- **`05_export_web.R`**
  - `příští kolo: N` — kolo, pro které web predikuje.

### Ověření před pushnutím (volitelné)

```bash
cd docs && python3 -m http.server 8000    # pak otevři http://localhost:8000
```

### Když něco nejde

- Skript nespouštěj vynechaně déle: `04_update.R` sice dobere zmeškaná kola
  zpětně, ale **logy cen a zranění** (`cena_log.rds`, `stav_log.rds`) zachytí
  jen stav v okamžiku spuštění — co se mezi tím změnilo, je ztracené.
- `there is no package called …` → `Rscript scripty/00_setup.R`. Optimalizér
  v `03_model.R` / `app.R` potřebuje systémovou knihovnu GLPK
  (`sudo apt-get install -y libglpk-dev`).
- Model se mění **jen v `scripty/app.R`** (funkce `priprav()` a `PAR`);
  `05_export_web.R` ho odtamtud načítá, takže web i appka počítají stejně.
