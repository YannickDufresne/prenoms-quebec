#### 06. Traduire en anglais le texte produit par l'IA ####
# Pour la version anglaise du site : origine détaillée, signification et raison du risque de moquerie.
# Même mécanique que le script 02 : lots, réponse par outil JSON, cache par lot (on relance, ça reprend).
# Les échelles (-10 à +10) ne changent pas : seul le texte est traduit.
#
# Clé API : ANTHROPIC_API_KEY dans ~/.Renviron (comme pour le script 02).

library(dplyr)
library(readr)
library(purrr)
library(httr2)

racine <- Sys.getenv("RACINE_BABYNAMES", "~/Desktop/IA_BabyNames")
setwd(racine)

modele     <- "claude-sonnet-5-5"
taille_lot <- 50
dossier_cache <- "donnees/cache_traduction"
dir.create(dossier_cache, showWarnings = FALSE, recursive = TRUE)

vide <- function(x) is.na(x) | x %in% c("", "NA")
fichier_enr <- tail(sort(list.files("donnees", pattern = "_prenoms_enrichis\\.csv$", full.names = TRUE)), 1)
E <- read_csv(fichier_enr, col_types = cols(.default = "c")) %>%
  transmute(prenom, graphie_usuelle,
            origine_detail = ifelse(vide(origine_detail), "", origine_detail),
            signification  = ifelse(vide(signification), "", signification),
            moquerie_detail = ifelse(vide(moquerie_detail), "", moquerie_detail))

deja <- list.files(dossier_cache, full.names = TRUE) %>%
  map(read_csv, col_types = cols(.default = "c")) %>%
  bind_rows()
A <- if (nrow(deja) > 0) filter(E, !prenom %in% deja$prenom) else E
cat("Prénoms à traduire :", nrow(A), "\n")

#### Schéma de réponse ####
texte <- function(desc) list(type = "string", description = desc)
outil <- list(
  name = "enregistrer_traductions",
  description = "Enregistre la traduction anglaise des champs de chaque prénom du lot.",
  input_schema = list(type = "object", required = list("prenoms"), properties = list(
    prenoms = list(type = "array", items = list(
      type = "object",
      required = c("prenom", "origine_detail_en", "signification_en", "moquerie_detail_en"),
      properties = list(
        prenom             = texte("Le prénom exactement tel que reçu (majuscules)."),
        origine_detail_en  = texte("Traduction anglaise de l'origine. Vide si l'original est vide."),
        signification_en   = texte("Traduction anglaise de la signification. Vide si l'original est vide."),
        moquerie_detail_en = texte("Traduction anglaise de la raison du risque de moquerie. Vide si l'original est vide.")
      )
    ))
  ))
)

systeme <- paste(
  "Tu traduis du français vers l'anglais nord-américain des notes courtes sur des prénoms.",
  "Traduis fidèlement, sans rien ajouter ni retrancher, dans un style concis.",
  "Garde les prénoms, les mots cités et les termes étrangers tels quels (ex. un jeu de mots en français reste cité en français, avec sa traduction entre parenthèses si utile).",
  "Un champ vide reste vide."
)

appeler_claude <- function(lot) {
  lignes <- sprintf("%s | origine : %s | signification : %s | moquerie : %s",
                    lot$prenom, lot$origine_detail, lot$signification, lot$moquerie_detail)
  message <- paste0("Voici ", nrow(lot), " prénoms. Réponds uniquement en appelant l'outil ",
                    "enregistrer_traductions, une seule fois, avec une entrée par prénom.\n\n",
                    paste(lignes, collapse = "\n"))
  rep <- request("https://api.anthropic.com/v1/messages") %>%
    req_headers("x-api-key" = Sys.getenv("ANTHROPIC_API_KEY"), "anthropic-version" = "2023-06-01") %>%
    req_body_json(list(
      model = modele, max_tokens = 16000,
      thinking = list(type = "between_tools"),     # voir script 02 : Sonnet 5.5 refuse l'outil forcé
      system = systeme, tools = list(outil), tool_choice = list(type = "auto"),
      messages = list(list(role = "user", content = message))
    ), auto_unbox = TRUE) %>%
    req_retry(max_tries = 4, backoff = ~ 10) %>%
    req_error(body = function(r) tryCatch(resp_body_json(r)$error$message, error = function(e) "")) %>%
    req_perform() %>%
    resp_body_json(simplifyVector = FALSE)
  blocs <- keep(rep$content, ~ .x$type == "tool_use" && .x$name == "enregistrer_traductions")
  if (length(blocs) == 0) stop("Le modèle n'a pas appelé l'outil (stop_reason : ", rep$stop_reason, ")")
  map_dfr(blocs[[1]]$input$prenoms, ~ as_tibble(map(.x, as.character)))
}

#### Boucle sur les lots ####
lots <- split(A, ceiling(seq_len(nrow(A)) / taille_lot))
for (i in seq_along(lots)) {
  fichier <- file.path(dossier_cache, sprintf("lot_%s_%03d.csv", format(Sys.time(), "%Y%m%d%H%M%S"), i))
  res <- tryCatch(appeler_claude(lots[[i]]), error = function(e) { message(e$message); NULL })
  if (is.null(res)) next
  res <- filter(res, prenom %in% lots[[i]]$prenom)
  write_csv(res, fichier)
  cat(sprintf("Lot %d/%d : %d prénoms\n", i, length(lots), nrow(res)))
  Sys.sleep(0.5)
}

#### Assemblage ####
fichiers_lots <- list.files(dossier_cache, full.names = TRUE)
if (length(fichiers_lots) == 0) stop("Aucun lot réussi : voir les messages d'erreur ci-dessus.")
Tr <- fichiers_lots %>%
  map(read_csv, col_types = cols(.default = "c")) %>%
  bind_rows() %>%
  distinct(prenom, .keep_all = TRUE)

nouveau <- file.path("donnees", paste0(Sys.Date(), "_prenoms_traduits.csv"))
write_csv(Tr, nouveau)
anciens <- setdiff(list.files("donnees", pattern = "_prenoms_traduits\\.csv$", full.names = TRUE), nouveau)
if (length(anciens)) { file.remove(anciens); cat("Ancienne version retirée :", basename(anciens), "\n") }
cat("Prénoms traduits :", nrow(Tr), "sur", nrow(E), "\n")
