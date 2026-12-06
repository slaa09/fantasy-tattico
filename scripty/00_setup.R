# Jednorázová kontrola a instalace balíčků pro Tattico projekt
potreba <- c("shiny", "dplyr", "tidyr", "purrr", "readr", "tibble", "stringr",
             "stringi", "jsonlite", "httr2", "xml2", "DT", "ompr", "ompr.roi",
             "ROI", "ROI.plugin.glpk", "lubridate")
chybi <- setdiff(potreba, rownames(installed.packages()))
if (length(chybi)) {
  message("Instaluji: ", paste(chybi, collapse = ", "))
  install.packages(chybi, repos = "https://cloud.r-project.org")
} else message("Všechny balíčky jsou nainstalovány.")

soubory <- c("01_stahovani.R", "04_update.R", "app.R")
chybi_s <- soubory[!file.exists(soubory)]
if (length(chybi_s)) warning("Chybí skripty: ", paste(chybi_s, collapse = ", "))
dir.create("data", showWarnings = FALSE)
