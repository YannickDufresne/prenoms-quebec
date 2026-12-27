#### 03. Construire le site interactif ####
# Assemble les séries annuelles, les variables calculées et l'enrichissement IA en un seul
# fichier HTML autonome (site/index.html), à partir du gabarit site/gabarit.html.
# Enrichissement utilisé : le plus récent donnees/AAAA-MM-JJ_prenoms_enrichis.csv (script 02),
# sinon le pilote donnees/2026-12-10_enrichissement_pilote.csv.

library(dplyr)
library(tidyr)
library(readr)
library(purrr)
library(jsonlite)

racine <- Sys.getenv("RACINE_BABYNAMES", "~/Desktop/IA_BabyNames")
setwd(racine)

L <- read_csv("donnees/2026-12-10_prenoms_long.csv", show_col_types = FALSE) %>%
  # Quelques prénoms composés (ex. MARC ANDRE, 20 cas) ont deux lignes pour la même année dans la source, une graphie
  # masquée « <5 » et une chiffrée : on les fusionne pour garder une série d'une valeur par année.
  group_by(prenom, sexe, annee) %>%
  summarise(masque = all(masque), n = if (all(is.na(n))) NA_integer_ else as.integer(sum(n, na.rm = TRUE)), .groups = "drop")
S <- read_csv("donnees/2026-12-10_prenoms_resume.csv", show_col_types = FALSE)
# Prénoms retenus pour le site : donnés à au moins 5 enfants d'un même sexe une même année depuis 1980
# (simples ou composés), plus ceux enrichis par l'IA. Le curseur de période du site permet ainsi de
# remonter aux prénoms des années 1980, même s'ils ne sont plus donnés.
max_an <- L %>% group_by(prenom, sexe) %>% summarise(mx = max(n, na.rm = TRUE), .groups = "drop") %>% suppressWarnings()
S <- S %>% left_join(max_an, by = c("prenom", "sexe")) %>% mutate(ok = a_enrichir | coalesce(mx, 0) >= 5)
retenus <- unique(S$prenom[S$ok])
# On garde les deux sexes d'un prénom retenu (pour les courbes F/M de la fiche);
# ok = la combinaison prénom × sexe passe elle-même le seuil (affichée dans la liste).
S <- filter(S, prenom %in% retenus, total > 0)

fichiers_ia <- sort(list.files("donnees", pattern = "_prenoms_enrichis\\.csv$", full.names = TRUE),
                    decreasing = TRUE)
fichier_ia  <- if (length(fichiers_ia) > 0) fichiers_ia[1] else "donnees/2026-12-10_enrichissement_pilote.csv"
E <- read_csv(fichier_ia, col_types = cols(.default = "c")) %>%
  # Caractères de remplacement (U+FFFD) parfois laissés par le modèle : retirés.
  mutate(across(everything(), ~ gsub("\uFFFD", "", .x, fixed = TRUE))) %>%
  mutate(
    # Garde-fou : si la graphie proposée par l'IA ne correspond pas au prénom (ex. CLEA -> « Léa »),
    # on revient au prénom de la banque, en casse normale.
    # Les traits d'union, espaces et points ajoutés aux composés (JULIEN PIERRE -> Julien-Pierre) sont acceptés.
    graphie_usuelle = if_else(gsub("[- .']", "", toupper(stringi::stri_trans_general(graphie_usuelle, "Latin-ASCII"))) == gsub("[- .']", "", prenom),
                              graphie_usuelle, stringr::str_to_title(stringr::str_to_lower(prenom))),
    # La banque distingue CHARLES-ALEXANDRE et CHARLES ALEXANDRE : on garde le séparateur d'origine.
    graphie_usuelle = case_when(grepl(" ", prenom) & !grepl("-", prenom) ~ gsub("-", " ", graphie_usuelle),
                                grepl("-", prenom) & !grepl(" ", prenom) ~ gsub(" ", "-", graphie_usuelle),
                                TRUE ~ graphie_usuelle),
    origine_categorie = stringr::str_to_upper(substr(origine_categorie, 1, 1)) %>% paste0(substring(origine_categorie, 2)),
    origine_categorie = if_else(origine_categorie == "Celtique", "Anglo-saxonne ou celtique", origine_categorie))
cat("Enrichissement :", fichier_ia, "(", nrow(E), "prénoms )\n")

# Traduction anglaise du texte de l'IA (script 06), si disponible : version anglaise du site.
# Un prénom sans traduction garde son texte français.
f_trad <- sort(list.files("donnees", pattern = "_prenoms_traduits\\.csv$", full.names = TRUE), decreasing = TRUE)
if (length(f_trad) > 0) {
  TR <- read_csv(f_trad[1], col_types = cols(.default = "c")) %>%
    mutate(across(everything(), ~ gsub("\uFFFD", "", .x, fixed = TRUE))) %>%
    select(prenom, any_of(c("origine_detail_en", "signification_en")))
  E <- left_join(E, TR, by = "prenom")
  cat("Traduction :", f_trad[1], "(", sum(E$prenom %in% TR$prenom), "prénoms )\n")
}

annees <- 1980:max(L$annee)

# Séries annuelles : null = « <5 » (masqué par Retraite Québec)
series <- L %>%
  semi_join(S, by = c("prenom", "sexe")) %>%
  complete(nesting(prenom, sexe), annee = annees, fill = list(n = 0L, masque = FALSE), explicit = FALSE) %>%
  arrange(prenom, sexe, annee) %>%
  group_by(prenom, sexe) %>%
  summarise(y = list(n), .groups = "drop")

# Popularité ailleurs (script 04), si disponible
f_ailleurs <- sort(list.files("donnees", pattern = "_prenoms_ailleurs\\.csv$", full.names = TRUE), decreasing = TRUE)
AIL <- if (length(f_ailleurs) > 0) read_csv(f_ailleurs[1], show_col_types = FALSE) else
  tibble(prenom = character(), sexe = character())

P <- S %>%
  left_join(series, by = c("prenom", "sexe")) %>%
  left_join(AIL, by = c("prenom", "sexe")) %>%
  transmute(n = prenom, s = sexe, y, t = total, d = n_dernier, r = rang_dernier, c = n_5ans,
            tr = tendance, pk = annee_pointe, pf = round(part_filles, 3), l = nb_lettres,
            am = annee_mediane, ok = ok,
            frn = if ("fr_n" %in% names(.)) fr_n else NA, frr = if ("fr_rang" %in% names(.)) fr_rang else NA,
            onn = if ("on_n" %in% names(.)) on_n else NA, onr = if ("on_rang" %in% names(.)) on_rang else NA,
            usn = if ("us_n" %in% names(.)) us_n else NA, usr = if ("us_rang" %in% names(.)) us_rang else NA)

# « Marqué par une époque » (sans IA, remplace l'ancien « risque de moquerie » estimé par IA).
# Score de 0 à 10 = chute depuis le sommet × concentration des naissances sur 10 ans.
#   chute : 1 - (moyenne des 5 dernières années / sommet de la moyenne mobile sur 5 ans)
#   concentration : part des naissances 1980-2025 tombées dans la meilleure décennie, ramenée de 0
#                   (répartition égale, 10/46) à 1 (toutes dans la même décennie)
# Les « <5 » comptent pour 2. Non calculé sous 150 naissances, ni pour les composés écrits avec une espace
# ou une initiale (J FRANCOIS), dont la chute vers 1990 vient d'un changement d'écriture au registre.
epoque <- function(y, nom) {
  v <- ifelse(is.na(y), 2, y); tot <- sum(v); k <- length(v)
  if (tot < 150 || grepl(" ", nom)) return(NULL)
  roll <- sapply(seq_len(k), function(i) mean(v[max(1, i - 2):min(k, i + 2)]))
  chute <- max(0, 1 - mean(tail(v, 5)) / max(roll))
  dec <- sapply(1:(k - 9), function(i) sum(v[i:(i + 9)])); i0 <- which.max(dec)
  conc <- max(0, (max(dec) / tot - 10 / k) / (1 - 10 / k))
  list(ep = round(10 * chute * conc, 1), de = annees[i0], pa = round(100 * max(dec) / tot), re = round(100 * (1 - chute)))
}
P$ep <- map2(P$y, P$n, epoque)

# « Jeu de mots possible » (script 11) : règle de prononciation et liste courte d'associations, sans IA.
f_jm <- sort(list.files("donnees", pattern = "_jeux_de_mots\\.csv$", full.names = TRUE), decreasing = TRUE)
JM <- if (length(f_jm) > 0) read_csv(f_jm[1], col_types = cols(.default = "c")) %>%
  filter(prenom %in% S$prenom) %>%
  split(.$prenom) %>%
  map(~ list(niv = .x$niveau, mot = coalesce(.x$affiche, ""), cat = .x$categorie, langue = .x$langue, raison = coalesce(.x$raison, ""), raison_en = coalesce(.x$raison_en, ""))) else list()

num <- c("syllabes_fr", "facilite_fr_en", "facilite_multi", "quebecitude", "son_dur")
E_liste <- E %>%
  filter(prenom %in% S$prenom) %>%
  select(-any_of(c("risque_moquerie", "moquerie_detail", "moquerie_detail_en"))) %>%   # remplacé par jm et ep
  mutate(across(all_of(num), as.integer)) %>%
  select(-source) %>%
  split(.$prenom) %>%
  map(~ as.list(select(.x, -prenom)))

# Faits saillants (script 05), si disponibles
f_faits <- sort(list.files("donnees", pattern = "_faits\\.json$", full.names = TRUE), decreasing = TRUE)
FAITS <- if (length(f_faits) > 0) fromJSON(f_faits[1], simplifyVector = FALSE) else list()
# Faits tirés du livre de Duchesne (script 15), ajoutés à la suite
f_fd <- sort(list.files("donnees", pattern = "_faits_duchesne\\.json$", full.names = TRUE), decreasing = TRUE)
if (length(f_fd) > 0) {   # un fait Duchesne qui porte l'identifiant d'un fait du script 05 le remplace (ex. prenoms_parents, revu avec l'âge estimé)
  FD <- fromJSON(f_fd[1], simplifyVector = FALSE); ids <- vapply(FD, `[[`, "", "id")
  FAITS <- c(Filter(function(f) !(f$id %in% ids), FAITS), FD)
}

# Inspirations probables (pilote du 17 décembre 2026 : références culturelles sourcées et pics inexpliqués)
f_insp <- sort(list.files("donnees", pattern = "_inspirations\\.json$", full.names = TRUE), decreasing = TRUE)
INSP <- if (length(f_insp) > 0) fromJSON(f_insp[1], simplifyVector = FALSE) else list()

# Personnes célèbres par prénom (script 12, Wikidata, version compacte)
f_celeb <- sort(list.files("donnees", pattern = "_celebrites_site\\.json$", full.names = TRUE), decreasing = TRUE)
CELEB <- if (length(f_celeb) > 0) fromJSON(f_celeb[1], simplifyVector = FALSE) else list()
# Courbes d'avant 1980 numérisées du livre de Louis Duchesne (1997), en centièmes de % (script 14)
f_duch <- sort(list.files("donnees", pattern = "_duchesne_site\\.json$", full.names = TRUE), decreasing = TRUE)
DUCH <- if (length(f_duch) > 0) fromJSON(f_duch[1], simplifyVector = FALSE) else list()

donnees <- list(
  meta = list(annees = annees,
              source = "Retraite Québec, Banque de prénoms (Filles, Garçons), Données Québec, CC-BY 4.0, mise à jour du 4 novembre 2026",
              source_en = "Retraite Québec, Banque de prénoms (Girls, Boys), Données Québec, CC-BY 4.0, updated November 4, 2026",
              enrichissement = unique(E$source)[1],
              n_enrichis = length(E_liste),
              annee_fr = if ("fr_annee" %in% names(AIL)) max(AIL$fr_annee, na.rm = TRUE) else NA,
              annee_on = if ("on_annee" %in% names(AIL)) max(AIL$on_annee, na.rm = TRUE) else NA,
              annee_us = if ("us_annee" %in% names(AIL)) max(AIL$us_annee, na.rm = TRUE) else NA),
  p = P,
  e = E_liste,
  faits = FAITS,
  insp = INSP,
  celeb = CELEB,
  duch = DUCH,
  jm = JM
)

json <- toJSON(donnees, auto_unbox = TRUE, na = "null", null = "null", digits = NA)
gabarit <- paste(readLines("site/gabarit.html", encoding = "UTF-8"), collapse = "\n")
html <- sub("/*__DONNEES__*/", paste0("const DONNEES = ", json, ";"), gabarit, fixed = TRUE)
con <- file("site/index.html", open = "w", encoding = "UTF-8")
writeLines(enc2utf8(html), con)
close(con)
cat("site/index.html :", round(file.size("site/index.html") / 1e6, 2), "Mo,", nrow(P), "prénoms\n")
