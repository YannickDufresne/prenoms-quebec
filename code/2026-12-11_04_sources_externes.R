#### 04. Popularité ailleurs : France et Ontario ####
# Sources :
#   France  : INSEE, Fichier des prénoms (État civil), édition juillet 2026, naissances 1900-2025
#             https://www.insee.fr/fr/statistiques/8595130  (sexe 1 = garçon, 2 = fille)
#   Ontario : Ontario top baby names (female, male), data.ontario.ca, naissances jusqu'en 2024,
#             Licence du gouvernement ouvert de l'Ontario; effectifs de moins de 5 supprimés.
#   États-Unis : Social Security Administration, names.zip (fichier yob2025.txt), consulté le 2026-12-11.
#             Le site bloque les téléchargements automatisés : le fichier a été ouvert dans le navigateur,
#             le rang calculé sur l'ensemble des prénoms de 2025 (par sexe, rang « min » en cas d'égalité),
#             et seuls les prénoms présents dans la sélection québécoise ont été conservés
#             (archives/documents/2026-12-11_etatsunis_ssa_yob2025_extrait.csv). Prénoms donnés au moins 5 fois.
# Appariement : prénom en majuscules sans accents (comme la banque de Retraite Québec) et sexe.
# Les graphies qui ne diffèrent que par les accents (LÉA, LEA) sont additionnées, puis le rang est recalculé.

library(dplyr)
library(readr)
library(stringi)

racine <- Sys.getenv("RACINE_BABYNAMES", "~/Desktop/IA_BabyNames")
setwd(racine)
d_ext <- "2026-12-11"

sans_accents <- function(x) toupper(stri_trans_general(x, "Latin-ASCII"))

classer <- function(df) {
  df %>%
    group_by(prenom, sexe, annee) %>% summarise(n = sum(n), .groups = "drop") %>%
    group_by(sexe, annee) %>% mutate(rang = min_rank(desc(n))) %>% ungroup()
}

#### France ####
FR <- read_delim(unz(file.path("archives/documents", paste0(d_ext, "_france_insee_prenoms-2025-nat_csv.zip")),
                     "prenoms-2025-nat.csv"),
                 delim = ";", col_types = cols(.default = "c")) %>%
  transmute(prenom = sans_accents(prenom), sexe = if_else(sexe == "2", "F", "M"),
            annee = as.integer(periode), n = as.integer(valeur)) %>%
  filter(!is.na(annee), !is.na(n), !grepl("^_", prenom)) %>%   # _PRENOMS_RARES exclu
  classer()

#### Ontario ####
lire_on <- function(f, sexe) {
  read_csv(f, col_types = cols(.default = "c")) %>%
    setNames(c("annee", "prenom", "n")) %>%
    transmute(prenom = sans_accents(prenom), sexe = sexe, annee = as.integer(annee), n = as.integer(n))
}
ON <- bind_rows(lire_on(file.path("archives/documents", paste0(d_ext, "_ontario_filles.csv")), "F"),
                lire_on(file.path("archives/documents", paste0(d_ext, "_ontario_garcons.csv")), "M")) %>%
  classer()

#### Dernière année de chaque source ####
dernier <- function(df, pref) {
  a <- max(df$annee)
  df %>% filter(annee == a) %>%
    transmute(prenom, sexe, !!paste0(pref, "_n") := n, !!paste0(pref, "_rang") := rang) %>%
    mutate(!!paste0(pref, "_annee") := a)
}

US <- read_csv(file.path("archives/documents", paste0(d_ext, "_etatsunis_ssa_yob2025_extrait.csv")),
               col_types = "ccii") %>%
  transmute(prenom, sexe, us_n = n, us_rang = rang, us_annee = 2025L)

A <- full_join(dernier(FR, "fr"), dernier(ON, "on"), by = c("prenom", "sexe")) %>%
  full_join(US, by = c("prenom", "sexe"))
write_csv(A, file.path("donnees", paste0(d_ext, "_prenoms_ailleurs.csv")))
cat("France", max(FR$annee), ":", sum(!is.na(A$fr_n)), "| Ontario", max(ON$annee), ":", sum(!is.na(A$on_n)),
    "| États-Unis 2025 :", sum(!is.na(A$us_n)), "\n")
