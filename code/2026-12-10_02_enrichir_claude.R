#### 02. Enrichir les prénoms avec l'API Claude ####
# Reprend la logique de NomsFilles.R (2024), avec trois changements :
#   1. un appel par lot de 20 prénoms (et non un appel par prénom et par variable);
#   2. réponse structurée (outil JSON imposé) plutôt que du texte libre à nettoyer;
#   3. cache par lot : si le script plante, on le relance et il reprend où il était.
#
# Clé API : ajouter ANTHROPIC_API_KEY=sk-ant-... dans ~/.Renviron (usethis::edit_r_environ()),
# puis redémarrer R. Clé : https://console.anthropic.com/settings/keys
#
# Test d'abord : n_max <- 40. Puis n_max <- Inf pour tous les prénoms du site (~5700, simples ou composés).

library(dplyr)
library(readr)
library(purrr)
library(httr2)
library(jsonlite)

racine <- Sys.getenv("RACINE_BABYNAMES", "~/Desktop/IA_BabyNames")
setwd(racine)

modele    <- "claude-sonnet-5-5"   # bon rapport qualité/prix; claude-haiku-5-5 pour moins cher
taille_lot <- 20
n_max     <- Inf                     # Inf pour tout traiter
dossier_cache <- "donnees/cache_enrichissement"
dir.create(dossier_cache, showWarnings = FALSE, recursive = TRUE)

S <- read_csv("donnees/2026-12-10_prenoms_resume.csv", show_col_types = FALSE)
L <- read_csv("donnees/2026-12-10_prenoms_long.csv", show_col_types = FALSE)

# Prénoms du site : donnés à au moins 5 enfants d'un même sexe une même année depuis 1980
# (simples ou composés), plus ceux déjà retenus par l'ancien seuil. Même règle que le script 03.
max_an <- L %>% group_by(prenom, sexe) %>% summarise(mx = suppressWarnings(max(n, na.rm = TRUE)), .groups = "drop")
S <- S %>% left_join(max_an, by = c("prenom", "sexe")) %>% mutate(ok = a_enrichir | coalesce(mx, 0) >= 5)

# Un prénom = une ligne, peu importe le sexe; on transmet la mixité comme contexte.
A <- S %>%
  filter(prenom %in% prenom[ok]) %>%
  group_by(prenom) %>%
  summarise(part_filles = first(part_filles), n_5ans = sum(n_5ans), total = sum(total), .groups = "drop") %>%
  arrange(desc(n_5ans), desc(total))

deja <- list.files(dossier_cache, full.names = TRUE) %>%
  map(read_csv, col_types = cols(.default = "c")) %>%
  bind_rows()
if (nrow(deja) > 0) A <- filter(A, !prenom %in% deja$prenom)
A <- head(A, n_max)
cat("Prénoms à traiter :", nrow(A), "\n")

#### Schéma de réponse ####
categories <- c("Française", "Latine", "Grecque", "Germanique", "Anglo-saxonne ou celtique",
                "Hébraïque", "Arabe, persane ou turque", "Hispanique ou portugaise",
                "Italienne", "Slave", "Scandinave", "Africaine", "Asie de l'Est",
                "Asie du Sud", "Autochtone", "Création moderne", "Incertaine")

entier <- function(min, max, desc) list(type = "integer", minimum = min, maximum = max, description = desc)
texte  <- function(desc) list(type = "string", description = desc)

schema_prenom <- list(
  type = "object",
  properties = list(
    prenom          = texte("Le prénom exactement tel que reçu (majuscules)."),
    graphie_usuelle = texte("Graphie usuelle au Québec, avec accents et casse normale (ex. Éloïse)."),
    origine_categorie = list(type = "string", enum = categories),
    origine_detail  = texte("Langue ou culture d'origine précise, en un à trois mots."),
    signification   = texte("Sens ou étymologie, 12 mots au maximum, en français. Vide si inconnu."),
    syllabes_fr     = entier(1, 8, "Nombre de syllabes prononcées en français québécois."),
    api_fr          = texte("Prononciation en alphabet phonétique international, français québécois."),
    api_en          = texte("Prononciation la plus probable par un anglophone nord-américain, en API."),
    facilite_fr_en  = entier(-10, 10, "Facilité à lire et prononcer le prénom de la même façon à la fois pour un francophone québécois et pour un anglophone nord-américain (le plus difficile des deux l'emporte). -10 = très difficile; +10 = très facile."),
    facilite_multi  = entier(-10, 10, "Facilité de prononciation dans toutes les langues, y compris le français et l'anglais, mais aussi l'espagnol, l'arabe, le mandarin, etc. -10 = très difficile; +10 = très facile."),
    quebecitude     = entier(-10, 10, "Proximité avec les prénoms traditionnels du Québec francophone (racines anciennes, pas la popularité actuelle). Repères : Jeanne, Gérard, Réjean, Ginette = +9 ou +10; Kayden, Aaliyah = -8. Un prénom très donné aujourd'hui mais sans racines québécoises anciennes, comme William ou Liam, n'est pas traditionnel."),
    son_dur         = entier(-10, 10, "-10 = sonorité très douce (sons S, L); +10 = très dure (sons K, R)."),
    risque_moquerie = entier(0, 10, "Risque de moqueries ou de malaises : rimes faciles, jeux de mots, sens fâcheux en anglais ou dans une autre langue répandue. 0 = aucun; 10 = très élevé."),
    moquerie_detail = texte("Si risque_moquerie >= 2 : la raison en 15 mots au maximum, en français. Sinon, vide."),
    diminutifs      = texte("Jusqu'à trois diminutifs courants au Québec, séparés par des virgules. Vide s'il n'y en a pas."),
    confiance       = list(type = "string", enum = c("faible", "moyenne", "élevée"),
                           description = "Confiance dans l'origine et la signification.")
  ),
  required = c("prenom", "graphie_usuelle", "origine_categorie", "origine_detail", "signification",
               "syllabes_fr", "api_fr", "api_en", "facilite_fr_en", "facilite_multi",
               "quebecitude", "son_dur", "risque_moquerie", "moquerie_detail", "diminutifs", "confiance")
)

outil <- list(
  name = "enregistrer_prenoms",
  description = "Enregistre les caractéristiques de chaque prénom du lot.",
  input_schema = list(type = "object",
                      properties = list(prenoms = list(type = "array", items = schema_prenom)),
                      required = list("prenoms"))
)

systeme <- paste(
  "Tu es spécialiste en onomastique et en sociolinguistique du Québec.",
  "Pour chaque prénom, donne des informations factuelles et prudentes.",
  "Si l'origine est inconnue ou contestée, choisis « Incertaine » et une confiance faible plutôt que d'inventer.",
  "Les échelles sont des jugements comparatifs : utilise toute leur étendue.",
  "Certains prénoms sont composés (MARIE-EVE, JEAN FRANCOIS) : traite-les comme un tout, avec leur graphie usuelle."
)

#### Appel ####
# Claude Sonnet 5.5 refuse le choix d'outil forcé (tool_choice « tool » ou « any ») et le paramètre
# temperature (erreur 400). On laisse donc le modèle choisir l'outil (tool_choice « auto »), on lui
# demande explicitement de l'utiliser, et on désactive la réflexion préalable (thinking « between_tools »).
appeler_claude <- function(lot) {
  contexte <- sprintf("%s (part de filles parmi les porteurs au Québec : %d %%)",
                      lot$prenom, round(100 * lot$part_filles))
  message <- paste0("Voici ", nrow(lot), " prénoms donnés au Québec entre 1980 et 2025. ",
                    "Réponds uniquement en appelant l'outil enregistrer_prenoms, une seule fois, ",
                    "avec une entrée par prénom.\n\n",
                    paste(contexte, collapse = "\n"))

  rep <- request("https://api.anthropic.com/v1/messages") %>%
    req_headers("x-api-key" = Sys.getenv("ANTHROPIC_API_KEY"),
                "anthropic-version" = "2023-06-01") %>%
    req_body_json(list(
      model = modele, max_tokens = 16000,
      thinking = list(type = "between_tools"),
      system = systeme,
      tools = list(outil),
      tool_choice = list(type = "auto"),
      messages = list(list(role = "user", content = message))
    ), auto_unbox = TRUE) %>%
    req_retry(max_tries = 4, backoff = ~ 10) %>%
    req_error(body = function(r) tryCatch(resp_body_json(r)$error$message, error = function(e) "")) %>%
    req_perform() %>%
    resp_body_json(simplifyVector = FALSE)

  blocs <- keep(rep$content, ~ .x$type == "tool_use" && .x$name == "enregistrer_prenoms")
  if (length(blocs) == 0) stop("Le modèle n'a pas appelé l'outil (stop_reason : ", rep$stop_reason, ")")
  map_dfr(blocs[[1]]$input$prenoms, ~ as_tibble(map(.x, as.character))) %>%
    mutate(source = paste0("API ", modele, ", ", Sys.Date()))
}

#### Boucle sur les lots ####
lots <- split(A, ceiling(seq_len(nrow(A)) / taille_lot))

for (i in seq_along(lots)) {
  fichier <- file.path(dossier_cache, sprintf("lot_%s_%03d.csv", format(Sys.time(), "%Y%m%d%H%M%S"), i))
  res <- tryCatch(appeler_claude(lots[[i]]), error = function(e) { message(e$message); NULL })
  if (is.null(res)) next                      # le lot sera repris au prochain lancement
  res <- filter(res, prenom %in% lots[[i]]$prenom)
  write_csv(res, fichier)
  cat(sprintf("Lot %d/%d : %d prénoms\n", i, length(lots), nrow(res)))
  Sys.sleep(0.5)
}

#### Assemblage ####
fichiers_lots <- list.files(dossier_cache, full.names = TRUE)
if (length(fichiers_lots) == 0) stop("Aucun lot réussi : voir les messages d'erreur ci-dessus.")
E <- fichiers_lots %>%
  map(read_csv, col_types = cols(.default = "c")) %>%
  bind_rows() %>%
  distinct(prenom, .keep_all = TRUE)

nouveau <- file.path("donnees", paste0(Sys.Date(), "_prenoms_enrichis.csv"))
write_csv(E, nouveau)
# Les versions précédentes sont contenues dans la nouvelle (même cache) : on les retire.
anciens <- setdiff(list.files("donnees", pattern = "_prenoms_enrichis\\.csv$", full.names = TRUE), nouveau)
if (length(anciens)) { file.remove(anciens); cat("Ancienne version retirée :", basename(anciens), "\n") }
cat("Prénoms enrichis au total :", nrow(E), "\n")
