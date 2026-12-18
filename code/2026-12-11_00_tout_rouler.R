#### 00. Tout rouler, dans l'ordre ####
# 02 enrichissement IA (reprend où il était : seuls les prénoms absents du cache sont envoyés, environ 130 appels
#    pour compléter les ~5700 prénoms du site)
# 04 popularité en France, en Ontario et aux États-Unis
# 11 jeux de mots possibles (règle de prononciation, en Python, sans IA; il faut espeak-ng : brew install espeak-ng)
# 05 faits saillants du carrousel (les faits IA s'ajoutent si l'enrichissement couvre 80 % des naissances)
# 06 traduction anglaise des notes de l'IA (seuls les prénoms absents du cache sont envoyés)
# 10 inspirations probables (références culturelles sourcées, en Python, sans appel à l'IA)
# 03 construction du site (site/index.html)
# 07 une page par prénom (site/prenom/...), l'index, sitemap.xml et robots.txt
# Ensuite, hors R : python code/2026-12-16_08_images_partage.py (images de partage, environ 15 min)
# Ensuite : vérifications rapides de l'enrichissement, affichées à la fin.

racine <- path.expand("~/Desktop/IA_BabyNames")
Sys.setenv(RACINE_BABYNAMES = racine)
stopifnot("Clé ANTHROPIC_API_KEY absente de ~/.Renviron" = nchar(Sys.getenv("ANTHROPIC_API_KEY")) > 0)
setwd(racine)   # les scripts Python lisent et écrivent dans donnees/

etapes <- c("2026-12-10_02_enrichir_claude.R", "2026-12-11_04_sources_externes.R",
            "2026-12-11_05_faits_saillants.R", "2026-12-15_06_traduire_claude.R",
            "2026-12-10_03_construire_site.R", "2026-12-16_07_pages_prenoms.R")
for (f in etapes) {
  if (f == "2026-12-11_05_faits_saillants.R") {   # le 11 est en Python : il roule juste avant le 05, qui s'en sert
    cat("\n===== 2026-12-18_11_jeux_de_mots.py =====\n")
    system2("python3", file.path(racine, "code", "2026-12-18_11_jeux_de_mots.py"))
  }
  if (f == "2026-12-10_03_construire_site.R") {   # le 10 est en Python : il roule juste avant le 03
    cat("\n===== 2026-12-17_10_inspirations_pilote.py =====\n")
    system2("python3", file.path(racine, "code", "2026-12-17_10_inspirations_pilote.py"))
  }
  cat("\n=====", f, "=====\n")
  t0 <- Sys.time()
  source(file.path(racine, "code", f), local = new.env(), encoding = "UTF-8")
  cat("Durée :", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
}

#### Vérifications ####
library(dplyr); library(readr)
setwd(racine)
S <- read_csv("donnees/2026-12-10_prenoms_resume.csv", show_col_types = FALSE)
L0 <- read_csv("donnees/2026-12-10_prenoms_long.csv", show_col_types = FALSE)
mx <- L0 %>% group_by(prenom, sexe) %>% summarise(mx = suppressWarnings(max(n, na.rm = TRUE)), .groups = "drop")
attendus <- S %>% left_join(mx, by = c("prenom", "sexe")) %>% filter(a_enrichir | coalesce(mx, 0) >= 5) %>% pull(prenom) %>% unique()
f_e <- sort(list.files("donnees", pattern = "_prenoms_enrichis\\.csv$", full.names = TRUE), decreasing = TRUE)[1]
E <- read_csv(f_e, col_types = cols(.default = "c"))
num <- c("quebecitude", "son_dur", "facilite_fr_en", "facilite_multi", "syllabes_fr")
hors <- sapply(num, function(v) { x <- suppressWarnings(as.numeric(E[[v]])); sum(is.na(x) | x < -10 | x > 10) })
cat("\n===== Vérifications =====\n")
cat("Prénoms attendus :", length(attendus), "| enrichis :", sum(attendus %in% E$prenom),
    "| manquants :", sum(!attendus %in% E$prenom), "\n")
cat("Valeurs manquantes ou hors échelle par variable :\n"); print(hors)
cat("Confiance :\n"); print(table(E$confiance, useNA = "ifany"))
cat("\nSi des prénoms manquent, relancer ce fichier : seuls les manquants seront refaits.\n")
