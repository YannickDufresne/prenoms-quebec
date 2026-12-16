# Petit nom : le petit guide des prénoms d'ici

Site : [petitnom.quebec](https://petitnom.quebec) (version anglaise : [petitnom.quebec/?lang=en](https://petitnom.quebec/?lang=en))

Tous les prénoms donnés au Québec depuis 1980, à explorer par popularité, sonorité, origine et facilité de prononciation.
On peut choisir la période, filtrer, comparer des prénoms et ouvrir la fiche de chacun.

Les naissances viennent de la Banque de prénoms de Retraite Québec (Données Québec, CC-BY 4.0).
La popularité ailleurs vient de l'INSEE (France), du gouvernement de l'Ontario et de la Social Security Administration (États-Unis).
Les facteurs comme la tradition québécoise, la sonorité ou le risque de moquerie ont été estimés par un modèle de langue (Claude Sonnet 5.5) pour les 5754 prénoms du site.
Ce sont des jugements de modèle, pas des mesures. Ils servent à explorer, pas à trancher.

## Refaire le site

Les scripts R du dossier `code/` s'exécutent dans l'ordre :

1. `01_preparer_donnees.R` : format long et résumé par prénom et sexe.
2. `02_enrichir_claude.R` : enrichissement par l'API d'Anthropic (clé `ANTHROPIC_API_KEY` dans `~/.Renviron`).
3. `04_sources_externes.R` : France, Ontario, États-Unis.
4. `05_faits_saillants.R` : les « Saviez-vous que... ».
5. `03_construire_site.R` : assemble `site/index.html` à partir de `site/gabarit.html`.

`00_tout_rouler.R` enchaîne les étapes 2 à 5.

Yannick Dufresne, Université Laval
