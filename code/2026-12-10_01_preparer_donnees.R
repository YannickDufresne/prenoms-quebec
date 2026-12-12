#### 01. Préparer la banque de prénoms 1980-2025 ####
# Source : Retraite Québec, Banque de prénoms (Filles, Garçons), Données Québec, CC-BY 4.0
#   https://www.donneesquebec.ca/recherche/dataset/banque-de-prenoms-filles
#   https://www.donneesquebec.ca/recherche/dataset/banque-de-prenoms-garcons
# Codes du fichier source : "." = 0 enfant; "<5" = entre 1 et 4 enfants (masqué).
# Depuis la diffusion 2025, les prénoms attribués une seule fois sur toute la période sont retirés.

library(dplyr)
library(tidyr)
library(readr)
library(stringr)
# Le nombre de syllabes est demandé à l'IA (script 02) : une règle orthographique échoue sur LÉA, SOFIA, BÉATRICE.

racine <- Sys.getenv("RACINE_BABYNAMES", "~/Desktop/IA_BabyNames")
setwd(racine)
date_jour <- "2026-12-10"   # date de téléchargement des fichiers sources

lire_banque <- function(fichier, sexe) {
  read_csv(fichier, col_types = cols(.default = "c")) %>%
    rename(prenom = 1) %>%
    pivot_longer(-prenom, names_to = "annee", values_to = "brut") %>%
    mutate(annee  = as.integer(str_remove(annee, "A_")),
           masque = brut == "<5",
           n      = case_when(brut == "." ~ 0L,
                              masque      ~ NA_integer_,
                              TRUE        ~ suppressWarnings(as.integer(brut))),
           sexe   = sexe) %>%
    select(prenom, sexe, annee, n, masque)
}

L <- bind_rows(
  lire_banque(file.path("archives/documents", paste0(date_jour, "_filles1980-2025.csv")),  "F"),
  lire_banque(file.path("archives/documents", paste0(date_jour, "_garcons1980-2025.csv")), "M")
) %>%
  mutate(prenom = str_squish(prenom))

an_max <- max(L$annee)

#### Variables calculées (sans IA) ####
# Totaux : les années « <5 » sont comptées à 0 (borne inférieure), et dénombrées à part.

S <- L %>%
  group_by(prenom, sexe) %>%
  summarise(
    total            = sum(n, na.rm = TRUE),
    annees_masquees  = sum(masque),
    n_dernier        = sum(n[annee == an_max], na.rm = TRUE),
    n_5ans           = sum(n[annee > an_max - 5], na.rm = TRUE),
    n_5ans_avant     = sum(n[annee > an_max - 10 & annee <= an_max - 5], na.rm = TRUE),
    max_10ans        = max(c(0L, n[annee > an_max - 10]), na.rm = TRUE),
    # Année médiane de naissance des porteurs nés depuis 1980 (années masquées exclues)
    annee_mediane    = { w <- replace_na(n, 0L); if (sum(w) == 0) NA_integer_ else annee[which(cumsum(w) >= sum(w) / 2)[1]] },
    annee_pointe     = if (all(is.na(n) | n == 0)) NA_integer_ else annee[which.max(replace_na(n, 0L))],
    .groups = "drop"
  ) %>%
  group_by(sexe) %>%
  mutate(rang_dernier = if_else(n_dernier > 0, min_rank(desc(n_dernier)), NA_integer_)) %>%
  ungroup() %>%
  mutate(
    decennie_pointe = 10L * (annee_pointe %/% 10L),
    tendance = case_when(
      n_5ans + n_5ans_avant < 25          ~ "trop rare",
      n_5ans >= 1.5 * n_5ans_avant        ~ "en hausse",
      n_5ans <= n_5ans_avant / 1.5        ~ "en baisse",
      TRUE                                ~ "stable"),
    nb_lettres  = nchar(str_remove_all(prenom, "[^A-Z]")),
    compose     = str_detect(prenom, "[- ']")
  )

# Mixité : part des filles parmi tous les enfants portant la même graphie (1980-2025)
mix <- S %>%
  select(prenom, sexe, total) %>%
  pivot_wider(names_from = sexe, values_from = total, values_fill = 0) %>%
  transmute(prenom, part_filles = if_else(F + M > 0, F / (F + M), NA_real_))

S <- left_join(S, mix, by = "prenom")

#### Sélection pour l'enrichissement IA ####
# Seuil : au moins 5 enfants une même année entre an_max-9 et an_max (valeur publiée, non masquée),
# prénoms simples seulement (pas de composés, d'espaces ni d'apostrophes), comme en 2024.
S <- S %>% mutate(a_enrichir = max_10ans >= 5 & !compose)

# Format long allégé : les années à 0 sont omises (le script 03 les remet).
write_csv(filter(L, masque | n > 0), file.path("donnees", paste0(date_jour, "_prenoms_long.csv")))
write_csv(S, file.path("donnees", paste0(date_jour, "_prenoms_resume.csv")))

cat("Prénoms (prénom × sexe) :", nrow(S), "\n")
cat("À enrichir :", sum(S$a_enrichir), " | prénoms distincts :",
    n_distinct(S$prenom[S$a_enrichir]), "\n")
print(count(filter(S, a_enrichir), sexe))
