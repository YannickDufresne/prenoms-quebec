#### 05. Faits saillants pour le carrousel « Saviez-vous que… » ####
# Calcule des faits à partir des données (Québec 1980-2025, France INSEE, enrichissement IA si complet),
# avec un petit graphique par fait. Sortie : donnees/AAAA-MM-JJ_faits.json, lu par le script 03.
# Chaque texte est construit à partir des chiffres : relancer le script après une mise à jour suffit.
# Les années « <5 » comptent pour 0. Les faits fondés sur l'IA ne sont produits que si au moins 80 %
# des naissances récentes ont un prénom enrichi (sinon, ils seraient biaisés vers les prénoms populaires).

library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(stringi)
library(purrr)
library(jsonlite)

racine <- Sys.getenv("RACINE_BABYNAMES", "~/Desktop/IA_BabyNames")
setwd(racine)

L <- read_csv("donnees/2026-12-10_prenoms_long.csv", show_col_types = FALSE) %>%
  mutate(n = replace_na(n, 0L)) %>%
  group_by(prenom, sexe, annee) %>% summarise(n = sum(n), .groups = "drop")
AN <- min(L$annee):max(L$annee); A0 <- min(AN); A1 <- max(AN)
simple <- function(d) filter(d, !str_detect(prenom, "[- ']"))
pct <- function(x) paste0(format(round(100 * x), big.mark = " "), " %")
nbr <- function(x) ifelse(x >= 10000, format(x, big.mark = " "), as.character(x))
fr  <- function(x, d = 1) format(round(x, d), decimal.mark = ",", nsmall = d)
# Versions anglaises (site bilingue) : point décimal, virgule des milliers, % collé.
pcte <- function(x) paste0(round(100 * x), "%")
nbre <- function(x) ifelse(x >= 10000, format(x, big.mark = ","), as.character(x))
en  <- function(x, d = 1) format(round(x, d), nsmall = d)
ordinal_en <- function(r) paste0(r, ifelse(r %% 100 %in% 11:13, "th", c("th", "st", "nd", "rd", rep("th", 6))[r %% 10 + 1]))
et_en <- function(x) paste(x, collapse = ", ") %>% sub(", ([^,]*)$", " and \\1", .)
# Graphie affichée : celle de l'enrichissement IA si disponible, sinon quelques accents courants, sinon casse simple
f_graph <- c(sort(list.files("donnees", pattern = "_prenoms_enrichis\\.csv$", full.names = TRUE), decreasing = TRUE),
             "donnees/2026-12-10_enrichissement_pilote.csv")
GRAPHIE <- read_csv(f_graph[file.exists(f_graph)][1], col_types = cols(.default = "c")) %>% select(prenom, graphie_usuelle)
ACCENTS <- c(ERIC = "Éric", STEPHANIE = "Stéphanie", EMILIE = "Émilie", MELANIE = "Mélanie", JEREMIE = "Jérémie",
             VALERIE = "Valérie", MELISSA = "Mélissa", FREDERIC = "Frédéric", SEBASTIEN = "Sébastien", MEGANE = "Mégane",
             ELOISE = "Éloïse", ZOE = "Zoé", CHLOE = "Chloé", LEA = "Léa", LEO = "Léo", THEO = "Théo", NOEMIE = "Noémie",
             ESMEE = "Esmée", ELODIE = "Élodie", ANDREANNE = "Andréanne", GENEVIEVE = "Geneviève")
propre <- function(x) {
  g <- GRAPHIE$graphie_usuelle[match(x, GRAPHIE$prenom)]
  ifelse(!is.na(g), g, ifelse(x %in% names(ACCENTS), ACCENTS[x], str_to_title(str_to_lower(x))))
}

# Graphiques : série annuelle par sexe, en pourcentage ou en valeur
serie <- function(d, var, nom_f = "Filles", nom_m = "Garçons", unite = "%", nom_f_en = NULL, nom_m_en = NULL) {
  d <- complete(d, sexe = c("F", "M"), annee = AN)
  list(type = "ligne", x = AN, unite = unite,
       series = map(c("F", "M"), function(s) {
         v <- d[[var]][d$sexe == s]
         list(nom = if (s == "F") nom_f else nom_m, sexe = s,
              nom_en = if (s == "F") (nom_f_en %||% (if (nom_f == "Filles") "Girls" else nom_f)) else (nom_m_en %||% (if (nom_m == "Garçons") "Boys" else nom_m)),
              y = if (unite == "%") round(100 * v, 1) else round(v, 2))
       }) %>% keep(~ any(!is.na(.x$y))))
}
barres <- function(libelles, valeurs, sexes, avant = NULL) {
  list(type = "barres", libelles = libelles, valeurs = valeurs, sexes = sexes, avant = avant)
}

faits <- list()
# en : texte et note en anglais (site bilingue).
ajouter <- function(id, texte, graphique = NULL, note = NULL, texte_en = NULL, note_en = NULL) {
  faits[[length(faits) + 1]] <<- list(id = id, texte = texte, graphique = graphique, note = note,
                                       texte_en = texte_en, note_en = note_en)
}

#### 1. Concentration : le no 1 et le top 10 ####
top1 <- L %>% group_by(sexe, annee) %>% slice_max(n, n = 1, with_ties = FALSE) %>% ungroup()
t0F <- filter(top1, sexe == "F", annee == A0); t1F <- filter(top1, sexe == "F", annee == A1)
t0M <- filter(top1, sexe == "M", annee == A0); t1M <- filter(top1, sexe == "M", annee == A1)
# Les nos 1 d'une époque à l'autre (premier fait du carrousel)
ans_no1 <- unique(c(seq(A0, A1, by = 10), A1))
no1 <- top1 %>% filter(annee %in% ans_no1) %>% select(annee, sexe, prenom, n) %>%
  tidyr::pivot_wider(names_from = sexe, values_from = c(prenom, n)) %>% arrange(annee)
ajouter("numeros_un",
  sprintf("Les prénoms no 1 au Québec ont bien changé : %s et %s en %d, %s et %s en %d. Ils sont aussi beaucoup moins dominants : %s a été donné à %d filles en %d, %s à %d en %d.",
          propre(no1$prenom_F[1]), propre(no1$prenom_M[1]), no1$annee[1],
          propre(no1$prenom_F[nrow(no1)]), propre(no1$prenom_M[nrow(no1)]), no1$annee[nrow(no1)],
          propre(no1$prenom_F[1]), no1$n_F[1], no1$annee[1], propre(no1$prenom_F[nrow(no1)]), no1$n_F[nrow(no1)], no1$annee[nrow(no1)]),
  list(type = "tableau", colonnes = c("Année", "Filles", "Garçons"), colonnes_en = c("Year", "Girls", "Boys"),
       lignes = lapply(seq_len(nrow(no1)), function(i) list(no1$annee[i],
         sprintf("%s (%s)", propre(no1$prenom_F[i]), nbr(no1$n_F[i])), sprintf("%s (%s)", propre(no1$prenom_M[i]), nbr(no1$n_M[i]))))),
  "Prénom le plus donné de l'année, par sexe; naissances entre parenthèses.",
  sprintf("Quebec's no. 1 names have changed a lot: %s and %s in %d, %s and %s in %d. They are also far less dominant: %s was given to %d girls in %d, %s to %d in %d.",
          propre(no1$prenom_F[1]), propre(no1$prenom_M[1]), no1$annee[1],
          propre(no1$prenom_F[nrow(no1)]), propre(no1$prenom_M[nrow(no1)]), no1$annee[nrow(no1)],
          propre(no1$prenom_F[1]), no1$n_F[1], no1$annee[1], propre(no1$prenom_F[nrow(no1)]), no1$n_F[nrow(no1)], no1$annee[nrow(no1)]),
  "Most popular name of the year, by sex; births in parentheses.")

conc <- L %>% group_by(sexe, annee) %>% arrange(desc(n)) %>%
  summarise(top10 = sum(head(n, 10)) / sum(n), .groups = "drop")
c0 <- filter(conc, sexe == "F", annee == A0)$top10; c1 <- filter(conc, sexe == "F", annee == A1)$top10
ajouter("concentration",
  sprintf("En %d, le prénom le plus populaire, %s, a été donné à %d filles, et %s à %d garçons. En %d, le no 1, %s, n'a été donné qu'à %d filles. Les 10 prénoms les plus populaires couvraient %s des filles en %d, contre %s aujourd'hui : les parents choisissent des prénoms bien plus variés.",
          A0, propre(t0F$prenom), t0F$n, propre(t0M$prenom), t0M$n, A1, propre(t1F$prenom), t1F$n, pct(c0), A0, pct(c1)),
  serie(conc, "top10"), "Part des naissances portant l'un des 10 prénoms les plus donnés de l'année.",
  sprintf("In %d, the most popular name, %s, was given to %d girls, and %s to %d boys. In %d, the no. 1, %s, was given to only %d girls. The 10 most popular names covered %s of girls in %d, compared with %s today: parents choose far more varied names.",
          A0, propre(t0F$prenom), t0F$n, propre(t0M$prenom), t0M$n, A1, propre(t1F$prenom), t1F$n, pcte(c0), A0, pcte(c1)),
  "Share of births with one of the year's 10 most popular names.")

#### 2. Les plus longs règnes au no 1 ####
regne <- top1 %>% count(sexe, prenom, name = "annees") %>%
  left_join(top1 %>% group_by(sexe, prenom) %>% summarise(de = min(annee), a = max(annee), .groups = "drop"),
            by = c("sexe", "prenom")) %>%
  arrange(desc(annees)) %>% head(5)
r1 <- regne[1, ]; r2 <- regne[2, ]
ajouter("regnes",
  sprintf("%s a été le prénom de garçon le plus donné %d années entre %d et %d, un record depuis %d. Chez les filles, %s a occupé la première place %d fois depuis %d.",
          propre(r1$prenom), r1$annees, r1$de, r1$a, A0, propre(r2$prenom), r2$annees, r2$de),
  barres(propre(regne$prenom), regne$annees, regne$sexe),
  "Nombre d'années au premier rang, de 1980 à aujourd'hui.",
  sprintf("%s was the most popular boy's name for %d years between %d and %d, a record since %d. For girls, %s held first place %d times since %d.",
          propre(r1$prenom), r1$annees, r1$de, r1$a, A0, propre(r2$prenom), r2$annees, r2$de),
  "Number of years at no. 1, from 1980 to today.")

#### 3. La fin des prénoms composés ####
comp <- L %>% group_by(sexe, annee) %>%
  summarise(part = sum(n[str_detect(prenom, "[- ]")]) / sum(n),
            marie = sum(n[str_detect(prenom, "^MARIE[- ]")]) / sum(n), .groups = "drop")
k0 <- filter(comp, annee == A0); k1 <- filter(comp, annee == A1)
ajouter("composes",
  sprintf("Les prénoms composés ont presque disparu : environ %s des bébés en portaient un en %d, contre %s des filles et %s des garçons en %d. Les « Marie-quelque chose » représentaient à elles seules %s des filles en %d.",
          pct(mean(k0$part)), A0, fr(100 * k1$part[k1$sexe == "F"]), fr(100 * k1$part[k1$sexe == "M"]), A1,
          pct(k0$marie[k0$sexe == "F"]), A0) %>% str_replace_all(" %s", "") %>%
    str_replace(paste0(fr(100 * k1$part[k1$sexe == "F"]), " des"), paste0(fr(100 * k1$part[k1$sexe == "F"]), " % des")) %>%
    str_replace(paste0(fr(100 * k1$part[k1$sexe == "M"]), " des"), paste0(fr(100 * k1$part[k1$sexe == "M"]), " % des")),
  serie(comp, "part"), "Part des naissances avec un prénom à trait d'union ou à deux mots.",
  sprintf("Compound names have almost disappeared: about %s of babies had one in %d, compared with %s%% of girls and %s%% of boys in %d. \"Marie-something\" names alone accounted for %s of girls in %d.",
          pcte(mean(k0$part)), A0, en(100 * k1$part[k1$sexe == "F"]), en(100 * k1$part[k1$sexe == "M"]), A1,
          pcte(k0$marie[k0$sexe == "F"]), A0),
  "Share of births with a hyphenated or two-word name.")

#### 4. Le triomphe du « a » final chez les filles ####
fin <- simple(L) %>% filter(sexe == "F") %>% group_by(sexe, annee) %>%
  summarise(a = sum(n[str_detect(prenom, "A$")]) / sum(n), ie = sum(n[str_detect(prenom, "IE$")]) / sum(n), .groups = "drop")
f0 <- filter(fin, annee == A0); f1 <- filter(fin, annee == A1)
ajouter("finale_a",
  sprintf("Le « a » final a conquis les prénoms de filles : %s des filles en portaient un en %d (comme Olivia ou Emma), contre %s en %d. Les finales en « ie », comme Mélanie ou Stéphanie, sont passées de %s à %s.",
          pct(f1$a), A1, pct(f0$a), A0, pct(f0$ie), pct(f1$ie)),
  serie(fin, "a", nom_f = "Finale en a", nom_f_en = "Ending in a"), "Prénoms simples de filles terminés par la lettre a.",
  sprintf("The final \"a\" has taken over girls' names: %s of girls had one in %d (like Olivia or Emma), compared with %s in %d. Endings in \"ie\", like Mélanie or Stéphanie, went from %s to %s.",
          pcte(f1$a), A1, pcte(f0$a), A0, pcte(f0$ie), pcte(f1$ie)),
  "Single girls' names ending in the letter a.")

#### 5. Des prénoms plus courts ####
lon <- simple(L) %>% group_by(sexe, annee) %>% summarise(lettres = weighted.mean(nchar(prenom), n), .groups = "drop")
l0 <- filter(lon, annee == A0); l1 <- filter(lon, annee == A1)
ajouter("longueur",
  sprintf("Les prénoms raccourcissent : en moyenne %s lettres chez les filles en %d, contre %s en %d. Chez les garçons, on est passé de %s à %s lettres.",
          fr(l1$lettres[l1$sexe == "F"]), A1, fr(l0$lettres[l0$sexe == "F"]), A0,
          fr(l0$lettres[l0$sexe == "M"]), fr(l1$lettres[l1$sexe == "M"])),
  serie(lon, "lettres", unite = "lettres"), "Nombre moyen de lettres, pondéré par les naissances (prénoms simples).",
  sprintf("Names are getting shorter: %s letters on average for girls in %d, compared with %s in %d. For boys, from %s to %s letters.",
          en(l1$lettres[l1$sexe == "F"]), A1, en(l0$lettres[l0$sexe == "F"]), A0,
          en(l0$lettres[l0$sexe == "M"]), en(l1$lettres[l1$sexe == "M"])),
  "Average number of letters, weighted by births (single names).")

#### 6. Les sons durs reculent, surtout chez les filles ####
# Approximation orthographique du son /k/ : K, Q, X, C devant a, o, u, C final, CL, CR.
dur <- function(x) str_detect(x, "K|Q|X|C[AOU]|C$|CH?L|CR")
sd <- simple(L) %>% group_by(sexe, annee) %>% summarise(part = sum(n[dur(prenom)]) / sum(n), .groups = "drop")
s0 <- filter(sd, annee == A0); s1 <- filter(sd, annee == A1)
ajouter("sons_durs",
  sprintf("Les prénoms au son dur, comme le « k » de Karine ou de Caroline, ont perdu la cote chez les filles : %s d'entre elles en portaient un en %d, contre %s en %d. Chez les garçons (Patrick, Marc, Éric), la baisse est moins forte : de %s à %s.",
          pct(s0$part[s0$sexe == "F"]), A0, pct(s1$part[s1$sexe == "F"]), A1, pct(s0$part[s0$sexe == "M"]), pct(s1$part[s1$sexe == "M"])),
  serie(sd, "part"), "Approximation par l'orthographe (k, q, x, c dur). Voir aussi la sonorité estimée par IA.",
  sprintf("Names with a hard sound, like the \"k\" in Karine or Caroline, have fallen out of favour among girls: %s of them had one in %d, compared with %s in %d. Among boys (Patrick, Marc, Éric), the drop is smaller: from %s to %s.",
          pcte(s0$part[s0$sexe == "F"]), A0, pcte(s1$part[s1$sexe == "F"]), A1, pcte(s0$part[s0$sexe == "M"]), pcte(s1$part[s1$sexe == "M"])),
  "Approximated from spelling (k, q, x, hard c). See also the AI-estimated sound.")

#### 7. Québec et France : pas de convergence ####
sa <- function(x) toupper(stri_trans_general(x, "Latin-ASCII"))
f_insee <- list.files("archives/documents", pattern = "france_insee.*nat_csv\\.zip$", full.names = TRUE)
if (length(f_insee) > 0) {
  csv <- unzip(f_insee[1], list = TRUE)$Name[1]
  FRd <- read_delim(unz(f_insee[1], csv), delim = ";", col_types = cols(.default = "c")) %>%
    transmute(prenom = sa(prenom), sexe = if_else(sexe == "2", "F", "M"), annee = as.integer(periode), n = as.integer(valeur)) %>%
    filter(!is.na(annee), annee >= A0, !grepl("^_", prenom)) %>%
    group_by(prenom, sexe, annee) %>% summarise(n = sum(n), .groups = "drop")
  topFR <- simple(FRd) %>% group_by(sexe, annee) %>% slice_max(n, n = 100, with_ties = FALSE) %>% mutate(dansFR = TRUE) %>% select(sexe, annee, prenom, dansFR)
  qf <- simple(L) %>% left_join(topFR, by = c("sexe", "annee", "prenom")) %>% group_by(sexe, annee) %>%
    summarise(part = sum(n[!is.na(dansFR)]) / sum(n), .groups = "drop") %>% filter(annee <= max(FRd$annee))
  q0 <- qf %>% filter(annee == A0) %>% summarise(p = mean(part)) %>% pull(p)
  q1 <- qf %>% filter(annee == max(annee)) %>% summarise(p = mean(part)) %>% pull(p)
  ajouter("quebec_france",
    sprintf("Les prénoms du Québec ne ressemblent pas davantage à ceux de la France qu'avant, au contraire : en %d, %s des bébés québécois portaient un prénom du top 100 français de la même année, contre %s en %d.",
            A0, pct(q0), pct(q1), max(qf$annee)),
    serie(qf, "part"), "Part des bébés du Québec dont le prénom figure parmi les 100 plus donnés en France la même année (INSEE).",
    sprintf("Quebec names are not becoming more like those in France, quite the opposite: in %d, %s of Quebec babies had a name from that year's French top 100, compared with %s in %d.",
            A0, pcte(q0), pcte(q1), max(qf$annee)),
    "Share of Quebec babies whose name is among the 100 most given in France the same year (INSEE).")
}

#### 8. Les montées fulgurantes ####
a_ref <- A1 - 10
mv <- L %>% filter(annee %in% c(a_ref, A1)) %>%
  pivot_wider(names_from = annee, values_from = n, values_fill = 0, names_prefix = "a") %>%
  rename(avant = !!paste0("a", a_ref), apres = !!paste0("a", A1)) %>%
  filter(apres >= 60) %>% mutate(r = (apres + 1) / (avant + 1)) %>% arrange(desc(r)) %>% head(5)
ajouter("montees",
  sprintf("Certains prénoms ont explosé en dix ans : %s est passé de %d naissances en %d à %d en %d, et %s de %d à %d.",
          propre(mv$prenom[1]), mv$avant[1], a_ref, mv$apres[1], A1, propre(mv$prenom[2]), mv$avant[2], mv$apres[2]),
  barres(propre(mv$prenom), mv$apres, mv$sexe, avant = mv$avant),
  sprintf("Naissances en %d (et en %d, entre parenthèses), parmi les prénoms donnés au moins 60 fois en %d.", A1, a_ref, A1),
  sprintf("Some names have soared in ten years: %s went from %d births in %d to %d in %d, and %s from %d to %d.",
          propre(mv$prenom[1]), mv$avant[1], a_ref, mv$apres[1], A1, propre(mv$prenom[2]), mv$avant[2], mv$apres[2]),
  sprintf("Births in %d (and in %d, in parentheses), among names given at least 60 times in %d.", A1, a_ref, A1))

#### 9. Les vedettes de 1990 ####
v90 <- L %>% filter(annee %in% c(1990, A1)) %>%
  pivot_wider(names_from = annee, values_from = n, values_fill = 0, names_prefix = "a") %>%
  rename(avant = a1990, apres = !!paste0("a", A1)) %>%
  group_by(sexe) %>% slice_max(avant, n = 3, with_ties = FALSE) %>% ungroup() %>% arrange(desc(avant))
st <- v90 %>% filter(sexe == "F") %>% slice(1); mx <- v90 %>% filter(sexe == "M") %>% slice(1)
nb <- function(x) if (x < 5) "moins de 5 bébés" else paste(x, "bébés")
nb_en <- function(x) if (x < 5) "fewer than 5 babies" else paste(x, "babies")
ajouter("vedettes_1990",
  sprintf("En 1990, %s était le prénom le plus donné aux filles (%d naissances) et %s aux garçons (%d). En %d : %s pour %s, et %s pour %s.",
          propre(st$prenom), st$avant, propre(mx$prenom), mx$avant, A1, nb(st$apres), propre(st$prenom), nb(mx$apres), propre(mx$prenom)),
  barres(propre(v90$prenom), v90$avant, v90$sexe),
  sprintf("Naissances en 1990. Les années à moins de 5 naissances sont masquées par Retraite Québec."),
  sprintf("In 1990, %s was the most popular girl's name (%d births) and %s the most popular boy's name (%d). In %d: %s for %s, and %s for %s.",
          propre(st$prenom), st$avant, propre(mx$prenom), mx$avant, A1, nb_en(st$apres), propre(st$prenom), nb_en(mx$apres), propre(mx$prenom)),
  "Births in 1990. Years with fewer than 5 births are masked by Retraite Québec.")

#### 10. Les prénoms épicènes ####
mix <- L %>% group_by(prenom, sexe) %>% summarise(t = sum(n), .groups = "drop") %>%
  pivot_wider(names_from = sexe, values_from = t, values_fill = 0) %>% transmute(prenom, pf = F / (F + M))
ep <- L %>% filter(annee == A1) %>% left_join(mix, by = "prenom") %>% filter(pf >= .2, pf <= .8) %>%
  group_by(prenom) %>% summarise(n = sum(n), pf = first(pf), .groups = "drop") %>% arrange(desc(n)) %>% head(5)
ajouter("epicenes",
  sprintf("%s est le prénom épicène le plus donné en %d : %s de ses porteurs depuis 1980 sont des filles. Suivent %s et %s.",
          propre(ep$prenom[1]), A1, pct(ep$pf[1]), propre(ep$prenom[2]), propre(ep$prenom[3])),
  barres(propre(ep$prenom), ep$n, rep("X", nrow(ep))),
  sprintf("Naissances en %d (filles et garçons). Épicène : entre 20 %% et 80 %% de filles parmi les porteurs depuis 1980.", A1),
  sprintf("%s is the most popular gender-neutral name in %d: %s of those given it since 1980 are girls. Next come %s and %s.",
          propre(ep$prenom[1]), A1, pcte(ep$pf[1]), propre(ep$prenom[2]), propre(ep$prenom[3])),
  sprintf("Births in %d (girls and boys). Gender-neutral: 20%% to 80%% girls among those given the name since 1980.", A1))

#### 11. Faits fondés sur l'IA (années où l'enrichissement couvre au moins 90 % des naissances) ####
#### 11. Superlatifs sans IA ####
# L'indémodable : le prénom courant dont les naissances varient le moins d'une année à l'autre
stab <- L %>% filter(annee %in% AN) %>% complete(nesting(prenom, sexe), annee = AN, fill = list(n = 0)) %>%
  group_by(prenom, sexe) %>% summarise(m = mean(n), cv = sd(n) / mean(n), mn = min(n), mx = max(n), .groups = "drop") %>%
  filter(m >= 100) %>% arrange(cv)
ind <- stab[1, ]
rang_an <- L %>% filter(sexe == ind$sexe) %>% group_by(annee) %>% mutate(r = rank(-n, ties.method = "min")) %>%
  ungroup() %>% filter(prenom == ind$prenom)
d_ind <- bind_rows(L %>% filter(prenom == ind$prenom, sexe == ind$sexe) %>% mutate(sexe = "M"),
                   L %>% filter(prenom == "JULIE", sexe == "F") %>% mutate(sexe = "F")) %>% select(sexe, annee, n)
ajouter("indemodable",
  sprintf("%s, l'indémodable : de tous les prénoms courants, c'est celui dont la popularité a le moins bougé depuis %d. Entre %s et %s bébés chaque année, toujours entre le %de et le %de rang, pendant que Julie passait de %s naissances à presque rien.",
          propre(ind$prenom), A0, nbr(ind$mn), nbr(ind$mx), min(rang_an$r), max(rang_an$r),
          nbr(L$n[L$prenom == "JULIE" & L$sexe == "F" & L$annee == A0])),
  serie(d_ind, "n", nom_f = "Julie", nom_m = propre(ind$prenom), unite = "naissances"),
  sprintf("Naissances par année, %d-%d. Prénoms donnés en moyenne au moins 100 fois par année; stabilité mesurée par le coefficient de variation.", A0, A1),
  sprintf("%s, the timeless one: of all common names, its popularity has moved the least since %d. Between %s and %s babies every year, always between %s and %s place, while Julie went from %s births to almost none.",
          propre(ind$prenom), A0, nbre(ind$mn), nbre(ind$mx), ordinal_en(min(rang_an$r)), ordinal_en(max(rang_an$r)),
          nbre(L$n[L$prenom == "JULIE" & L$sexe == "F" & L$annee == A0])),
  sprintf("Births per year, %d-%d. Names given at least 100 times a year on average; stability measured by the coefficient of variation.", A0, A1))

# Des prénoms de parents donnés à des bébés
RES <- read_csv("donnees/2026-12-10_prenoms_resume.csv", show_col_types = FALSE)
ref <- as.integer(format(Sys.Date(), "%Y"))
par <- RES %>% filter(n_dernier >= 10, !str_detect(prenom, "[- ']")) %>% arrange(annee_mediane, desc(n_dernier)) %>% head(6)
ajouter("prenoms_parents",
  sprintf("Certains bébés de %d portent des prénoms de parents : %s ont un âge médian d'environ %d ans au Québec, et pourtant chacun a encore été donné au moins 10 fois en %d.",
          A1, paste(propre(par$prenom), collapse = ", ") %>% sub(", ([^,]*)$", " et \\1", .), ref - max(par$annee_mediane), A1),
  barres(propre(par$prenom), par$n_dernier, par$sexe),
  sprintf("Naissances en %d. Âge médian : âge aujourd'hui de la moitié des personnes nées depuis %d qui portent ce prénom.", A1, A0),
  sprintf("Some babies born in %d have their parents' generation's names: %s have a median age of about %d in Quebec, yet each was still given at least 10 times in %d.",
          A1, et_en(propre(par$prenom)), ref - max(par$annee_mediane), A1),
  sprintf("Births in %d. Median age: today's age of half the people born since %d who have this name.", A1, A0))

# Jeux de mots (script 11) : règle de prononciation, sans IA
f_jm <- sort(list.files("donnees", pattern = "_jeux_de_mots\\.csv$", full.names = TRUE), decreasing = TRUE)
if (length(f_jm) > 0) {
  JM <- read_csv(f_jm[1], col_types = cols(.default = "c")) %>% filter(!categorie %in% c("association", "mème", "argot"))
  if (all(c("CALIE", "FANNY") %in% JM$prenom)) {
    n_jm <- L %>% filter(annee == A1, prenom %in% JM$prenom) %>% summarise(n = sum(n, na.rm = TRUE)) %>% pull(n)
    jm6 <- L %>% filter(prenom %in% JM$prenom) %>% group_by(prenom, sexe) %>% summarise(n = sum(n, na.rm = TRUE), .groups = "drop") %>%
      group_by(prenom) %>% summarise(sexe = sexe[which.max(n)], n = sum(n)) %>% arrange(desc(n)) %>% head(6)
    ajouter("jeux_de_mots",
      sprintf("Une règle de prononciation, sans IA, repère les prénoms qui se disent comme un sacre ou un mot vulgaire. Le plus québécois : %s, qui se prononce presque comme « câlisse ». Le plus donné : %s, qui a un sens vulgaire en anglais. Ils sont rares : seulement %s bébés nés en %d portent un prénom signalé.",
              propre("CALIE"), propre("FANNY"), nbr(n_jm), A1),
      barres(propre(jm6$prenom), jm6$n, jm6$sexe),
      sprintf("Naissances %d-%d des prénoms signalés. Prononciation comparée à une liste de sacres, d'insultes et de mots vulgaires (français, anglais).", A0, A1),
      sprintf("A pronunciation rule, with no AI, flags names that sound like a swear word or a vulgar word. The most Québécois: %s, which sounds almost like « câlisse », a Quebec swear word. The most common: %s, which has a vulgar meaning in English. They are rare: only %s babies born in %d have a flagged name.",
              propre("CALIE"), propre("FANNY"), nbre(n_jm), A1),
      sprintf("Births %d-%d of flagged names. Pronunciation compared with a list of swear words, insults and vulgar words (French, English).", A0, A1))
  }
}

# Les prénoms anciens qui ne sont plus donnés n'ont pas été enrichis : avant 1990, la couverture
# tombe sous 90 % et les moyennes seraient biaisées. On ne garde que les années bien couvertes.
f_ia <- sort(list.files("donnees", pattern = "_prenoms_enrichis\\.csv$", full.names = TRUE), decreasing = TRUE)
if (length(f_ia) > 0) {
  E <- read_csv(f_ia[1], col_types = cols(.default = "c")) %>%
    mutate(across(c(son_dur, quebecitude), as.numeric),
           origine_categorie = paste0(toupper(substr(origine_categorie, 1, 1)), substring(origine_categorie, 2)),
           origine_categorie = if_else(origine_categorie == "Celtique", "Anglo-saxonne ou celtique", origine_categorie))
  couv <- simple(L) %>% group_by(annee) %>% summarise(c = sum(n[prenom %in% E$prenom]) / sum(n))
  AN_IA <- couv$annee[couv$c >= .9]; B0 <- min(AN_IA)
  LE <- simple(L) %>% filter(annee %in% AN_IA) %>% inner_join(E, by = "prenom")
  serie_ia <- function(d, var, unite = "points") {
    g <- serie(d, var, unite = unite); g$x <- AN_IA
    g$series <- map(g$series, function(t) { t$y <- t$y[AN %in% AN_IA]; t }); g
  }
  if (length(AN_IA) >= 10 && max(AN_IA) == A1) {
    sdi <- LE %>% group_by(sexe, annee) %>%
      summarise(son = weighted.mean(son_dur, n), qc = weighted.mean(quebecitude, n), .groups = "drop")
    i0 <- filter(sdi, annee == B0); i1 <- filter(sdi, annee == A1)
    ajouter("sonorite_ia",
      sprintf("Les prénoms de filles sont de plus en plus doux à l'oreille : selon la sonorité estimée par IA (de -10, très doux, à +10, très dur), leur moyenne est passée de %s en %d à %s en %d. Ceux des garçons restent neutres (%s à %s) : l'écart entre les deux se creuse.",
              fr(i0$son[i0$sexe == "F"]), B0, fr(i1$son[i1$sexe == "F"]), A1, fr(i0$son[i0$sexe == "M"]), fr(i1$son[i1$sexe == "M"])),
      serie_ia(sdi, "son"), sprintf("Moyenne pondérée par les naissances, %d-%d; jugements d'un modèle de langue.", B0, A1),
      sprintf("Girls' names sound softer and softer: on the AI-estimated sound scale (from -10, very soft, to +10, very hard), their average went from %s in %d to %s in %d. Boys' names stay neutral (%s to %s): the gap between the two is widening.",
              en(i0$son[i0$sexe == "F"]), B0, en(i1$son[i1$sexe == "F"]), A1, en(i0$son[i0$sexe == "M"]), en(i1$son[i1$sexe == "M"])),
      sprintf("Average weighted by births, %d-%d; judgments of a language model.", B0, A1))
    ajouter("quebecitude_ia",
      sprintf("Les prénoms traditionnels québécois reculent : sur une échelle de tradition québécoise estimée par IA (de -10 à +10), la moyenne est passée de %s en %d à %s en %d chez les filles, et de %s à %s chez les garçons.",
              fr(i0$qc[i0$sexe == "F"]), B0, fr(i1$qc[i1$sexe == "F"]), A1, fr(i0$qc[i0$sexe == "M"]), fr(i1$qc[i1$sexe == "M"])),
      serie_ia(sdi, "qc"), sprintf("Moyenne pondérée par les naissances, %d-%d; jugements d'un modèle de langue.", B0, A1),
      sprintf("Traditional Quebec names are declining: on an AI-estimated Quebec tradition scale (from -10 to +10), the average went from %s in %d to %s in %d for girls, and from %s to %s for boys.",
              en(i0$qc[i0$sexe == "F"]), B0, en(i1$qc[i1$sexe == "F"]), A1, en(i0$qc[i0$sexe == "M"]), en(i1$qc[i1$sexe == "M"])),
      sprintf("Average weighted by births, %d-%d; judgments of a language model.", B0, A1))

    # Les plus et les moins traditionnels parmi les prénoms courants
    tq <- LE %>% filter(annee == A1) %>% group_by(prenom) %>% summarise(n = sum(n), qc = first(quebecitude), .groups = "drop") %>% filter(n >= 100)
    haut <- tq %>% arrange(desc(qc), desc(n)) %>% head(4); bas <- tq %>% arrange(qc, desc(n)) %>% head(3)
    ajouter("traditionnels_ia",
      sprintf("Les prénoms traditionnels n'ont pas dit leur dernier mot : parmi les prénoms donnés au moins 100 fois en %d, %s sont jugés parmi les plus traditionnels du Québec, alors que %s, %s et %s sont parmi les moins traditionnels.",
              A1, paste(propre(haut$prenom), collapse = ", ") %>% sub(", ([^,]*)$", " et \\1", .), propre(bas$prenom[1]), propre(bas$prenom[2]), propre(bas$prenom[3])),
      barres(propre(c(haut$prenom, bas$prenom)), c(haut$n, bas$n), c(rep("s4", nrow(haut)), rep("s3", nrow(bas)))),
      sprintf("Naissances en %d. En vert : tradition québécoise de +9 ou +10; en jaune : -7 ou moins (estimations par IA).", A1),
      sprintf("Traditional names are not done yet: among names given at least 100 times in %d, %s are judged among the most traditional in Quebec, while %s, %s and %s are among the least traditional.",
              A1, et_en(propre(haut$prenom)), propre(bas$prenom[1]), propre(bas$prenom[2]), propre(bas$prenom[3])),
      sprintf("Births in %d. Green: Quebec tradition of +9 or +10; yellow: -7 or less (AI estimates).", A1))

    # Origines
    o <- LE %>% group_by(annee, origine_categorie) %>% summarise(n = sum(n), .groups = "drop") %>%
      group_by(annee) %>% mutate(p = n / sum(n)) %>% ungroup()
    cats <- c("Hébraïque", "Arabe, persane ou turque", "Création moderne", "Française")
    po <- function(cc, a) o$p[o$origine_categorie == cc & o$annee == a]
    cats_en <- c("Hebrew", "Arabic, Persian or Turkish", "Modern creation", "French")
    g_or <- list(type = "ligne", x = AN_IA, unite = "%", series = map2(cats, c("s1", "s2", "s3", "s4"), function(cc, sx)
      list(nom = cc, nom_en = cats_en[match(cc, cats)], sexe = sx, y = round(100 * map_dbl(AN_IA, ~ { v <- po(cc, .x); if (length(v)) v else 0 }), 1))))
    ajouter("origines_ia",
      sprintf("Les prénoms d'origine hébraïque (Noah, Gabriel, Élie...) restent les plus donnés, mais ils reculent : %s des bébés en %d, %s en %d. Les prénoms d'origine arabe, persane ou turque sont passés de %s à %s, et les créations modernes de %s à %s.",
              pct(po("Hébraïque", B0)), B0, pct(po("Hébraïque", A1)), A1, pct(po("Arabe, persane ou turque", B0)), pct(po("Arabe, persane ou turque", A1)),
              pct(po("Création moderne", B0)), pct(po("Création moderne", A1))),
      g_or, "Origine estimée par IA, pondérée par les naissances (prénoms simples et composés).",
      sprintf("Names of Hebrew origin (Noah, Gabriel, Élie...) remain the most common, but they are declining: %s of babies in %d, %s in %d. Names of Arabic, Persian or Turkish origin went from %s to %s, and modern creations from %s to %s.",
              pcte(po("Hébraïque", B0)), B0, pcte(po("Hébraïque", A1)), A1, pcte(po("Arabe, persane ou turque", B0)), pcte(po("Arabe, persane ou turque", A1)),
              pcte(po("Création moderne", B0)), pcte(po("Création moderne", A1))),
      "Origin estimated by AI, weighted by births (single and compound names).")

    # Sens : thèmes repérés par mots-clés dans la signification fournie par l'IA
    theme <- function(x) case_when(
      str_detect(x, regex("dieu|divin|seigneur|yahv|sacr|béni|saint", ignore_case = TRUE)) ~ "Religieux",
      str_detect(x, regex("lumi|lune|soleil|étoile|ciel|aube", ignore_case = TRUE)) ~ "Lumière et astres",
      str_detect(x, regex("fleur|rose|olivier|laurier|lys|violette|plante|arbre|jade|pierre", ignore_case = TRUE)) ~ "Nature",
      TRUE ~ "Autre")
    se <- LE %>% mutate(t = theme(coalesce(signification, ""))) %>% group_by(annee, t) %>% summarise(n = sum(n), .groups = "drop") %>%
      group_by(annee) %>% mutate(p = n / sum(n)) %>% ungroup()
    ps <- function(tt, a) { v <- se$p[se$t == tt & se$annee == a]; if (length(v)) v else 0 }
    themes <- c("Religieux", "Nature", "Lumière et astres")
    themes_en <- c("Religious", "Nature", "Light and stars")
    g_se <- list(type = "ligne", x = AN_IA, unite = "%", series = map2(themes, c("s1", "s4", "s3"), function(tt, sx)
      list(nom = tt, nom_en = themes_en[match(tt, themes)], sexe = sx, y = round(100 * map_dbl(AN_IA, ~ ps(tt, .x)), 1))))
    ajouter("sens_ia",
      sprintf("Le sens des prénoms change aussi : ceux qui évoquent Dieu ou le sacré sont passés de %s des bébés en %d à %s en %d, tandis que ceux qui évoquent la nature (fleurs, plantes, pierres) ont grimpé de %s à %s, et la lumière ou les astres de %s à %s.",
              pct(ps("Religieux", B0)), B0, pct(ps("Religieux", A1)), A1, pct(ps("Nature", B0)), pct(ps("Nature", A1)),
              fr(100 * ps("Lumière et astres", B0)), fr(100 * ps("Lumière et astres", A1))) %>%
        sub("astres de ([0-9,]+) à ([0-9,]+)\\.$", "astres de \\1 % à \\2 %.", .),
      g_se, "Thèmes repérés par mots-clés dans le sens fourni par l'IA; approximation.",
      sprintf("The meaning of names is changing too: those evoking God or the sacred went from %s of babies in %d to %s in %d, while those evoking nature (flowers, plants, stones) rose from %s to %s, and light or the stars from %s%% to %s%%.",
              pcte(ps("Religieux", B0)), B0, pcte(ps("Religieux", A1)), A1, pcte(ps("Nature", B0)), pcte(ps("Nature", A1)),
              en(100 * ps("Lumière et astres", B0)), en(100 * ps("Lumière et astres", A1))),
      "Themes found by keywords in the meaning provided by the AI; an approximation.")

    # Superlatifs IA parmi les prénoms donnés au moins 10 fois l'an dernier
    d1 <- LE %>% filter(annee == A1) %>% group_by(prenom) %>%
      summarise(n = sum(n), sexe = sexe[which.max(n)], across(c(son_dur, facilite_multi), first), .groups = "drop") %>%
      mutate(facilite_multi = as.numeric(facilite_multi)) %>% filter(n >= 10)
    dur <- d1 %>% arrange(desc(son_dur), desc(n)) %>% head(3); doux <- d1 %>% arrange(son_dur, desc(n)) %>% head(3)
    et <- function(x) paste(x, collapse = ", ") %>% sub(", ([^,]*)$", " et \\1", .)
    ajouter("sons_extremes",
      sprintf("Les plus durs à l'oreille, selon l'IA : %s. Les plus doux : %s.%s",
              et(propre(dur$prenom)), et(propre(doux$prenom)), {
                rg <- L %>% filter(annee == A1, sexe == "M") %>% mutate(r = rank(-n, ties.method = "min")) %>% filter(prenom %in% doux$prenom, r <= 10)
                if (nrow(rg)) sprintf(" Surprise : %s, %de prénom le plus donné aux garçons, est l'un des plus doux du palmarès.", propre(rg$prenom[1]), rg$r[1]) else ""
              }),
      barres(propre(c(dur$prenom, doux$prenom)), c(dur$n, doux$n), c(rep("s3", 3), rep("s4", 3))),
      sprintf("Naissances en %d. En jaune : les plus durs; en vert : les plus doux. Prénoms donnés au moins 10 fois; sonorité estimée par IA, de -10 à +10.", A1),
      sprintf("The hardest-sounding names, according to the AI: %s. The softest: %s.%s",
              et_en(propre(dur$prenom)), et_en(propre(doux$prenom)), {
                rg <- L %>% filter(annee == A1, sexe == "M") %>% mutate(r = rank(-n, ties.method = "min")) %>% filter(prenom %in% doux$prenom, r <= 10)
                if (nrow(rg)) sprintf(" Surprise: %s, the %s most popular boy's name, is one of the softest on the list.", propre(rg$prenom[1]), ordinal_en(rg$r[1])) else ""
              }),
      sprintf("Births in %d. Yellow: the hardest; green: the softest. Names given at least 10 times; sound estimated by AI, from -10 to +10.", A1))
    fac <- d1 %>% arrange(desc(facilite_multi), desc(n)) %>% head(4); dif <- d1 %>% arrange(facilite_multi, desc(n)) %>% head(3)
    ajouter("passe_partout",
      sprintf("Les passe-partout : %s se prononcent sans difficulté dans à peu près toutes les langues. À l'inverse, %s sont jugés parmi les plus difficiles à prononcer hors du français.",
              et(propre(fac$prenom)), et(propre(dif$prenom))),
      barres(propre(c(fac$prenom, dif$prenom)), c(fac$n, dif$n), c(rep("s4", 4), rep("s3", 3))),
      sprintf("Naissances en %d. En vert : les plus faciles; en jaune : les plus difficiles. Prénoms donnés au moins 10 fois; facilité estimée par IA, de -10 à +10.", A1),
      sprintf("The all-rounders: %s are easy to pronounce in just about any language. Conversely, %s are judged among the hardest to pronounce outside French.",
              et_en(propre(fac$prenom)), et_en(propre(dif$prenom))),
      sprintf("Births in %d. Green: the easiest; yellow: the hardest. Names given at least 10 times; ease estimated by AI, from -10 to +10.", A1))
    fa <- d1 %>% filter(prenom %in% c("LOAN", "MEO", "LOU"))
    if (nrow(fa) >= 3) ajouter("faux_amis",
      sprintf("Gare aux voyages : certains prénoms ont un double sens en anglais. Selon l'IA, %s rappelle « loan » (un prêt), %s le « meow » du chat, et %s le « loo » des toilettes britanniques. Ils restent donnés à %s bébés en %d.",
              propre("LOAN"), propre("MEO"), propre("LOU"), nbr(sum(fa$n[fa$prenom %in% c("LOAN", "MEO", "LOU")])), A1),
      { f3 <- fa %>% filter(prenom %in% c("LOU", "LOAN", "MEO")) %>% arrange(desc(n)); barres(propre(f3$prenom), f3$n, f3$sexe) },
      sprintf("Naissances en %d. Double sens relevés par IA.", A1),
      sprintf("Watch out when travelling: some names have a double meaning in English. According to the AI, %s sounds like \"loan\", %s like a cat's \"meow\", and %s like the British \"loo\". They were still given to %s babies in %d.",
              propre("LOAN"), propre("MEO"), propre("LOU"), nbre(sum(fa$n[fa$prenom %in% c("LOAN", "MEO", "LOU")])), A1),
      sprintf("Births in %d. Double meanings flagged by AI.", A1))
  } else {
    message("Faits IA non produits : couverture insuffisante de l'enrichissement.")
  }
}

#### 12. Inspirations culturelles (pilote du 17 décembre 2026, voir donnees/*_inspirations.json) ####
# Une ligne par prénom (graphies d'un même son additionnées); les années masquées (<5) comptent pour 0.
ligne_prenoms <- function(liste, ans, reperes = NULL) {
  list(type = "ligne", x = ans, unite = "", reperes = reperes,
       series = map(liste, function(p) {
         v <- L %>% filter(prenom %in% p$g, sexe == p$s, annee %in% ans) %>% group_by(annee) %>% summarise(n = sum(n), .groups = "drop") %>%
           right_join(tibble(annee = ans), by = "annee") %>% arrange(annee) %>% mutate(n = replace_na(n, 0L))
         list(nom = p$nom, nom_en = p$nom, sexe = p$s, y = v$n)
       }))
}
nb_an <- function(g, s, a) sum(L$n[L$prenom %in% g & L$sexe == s & L$annee == a])
NOTE_PETITS <- "Naissances par année. Les années à moins de 5 naissances apparaissent à 0."
NOTE_PETITS_EN <- "Births per year. Years with fewer than 5 births show as 0."
kar <- c("KARIANNE", "KARIANE")
ajouter("insp_karianne",
  sprintf("Une chanson peut lancer un prénom. En 1990, « Karianne » de Marc Gabriel atteint la 2e place du palmarès québécois. En 1991, %d bébés reçoivent ce prénom, presque inconnu jusque-là.", nb_an(kar, "F", 1991)),
  ligne_prenoms(list(list(g = kar, s = "F", nom = "Karianne")), 1984:2005, list(list(an = 1990, lab = "la chanson", lab_en = "the song"))), NOTE_PETITS,
  sprintf("A song can launch a name. In 1990, \"Karianne\" by Marc Gabriel reached no. 2 on the Quebec charts. In 1991, %d babies were given the name, which was almost unknown until then.", nb_an(kar, "F", 1991)),
  NOTE_PETITS_EN)
meg <- c("MEGGIE", "MEGGY")
ajouter("insp_meggie",
  sprintf("Meggie a eu deux vies : un premier pic en 1984 (%d bébés), après la minisérie Les oiseaux se cachent pour mourir, puis un second en 2004 (%d), l'année où Meggie Lagacé était finaliste à Star Académie.", nb_an(meg, "F", 1984), nb_an(meg, "F", 2004)),
  ligne_prenoms(list(list(g = meg, s = "F", nom = "Meggie")), 1980:2012, list(list(an = 1983, lab = "minisérie", lab_en = "miniseries"), list(an = 2004, lab = "Star Académie", lab_en = "Star Académie"))), NOTE_PETITS,
  sprintf("Meggie had two lives: a first spike in 1984 (%d babies), after the miniseries The Thorn Birds, then a second in 2004 (%d), the year Meggie Lagacé was a Star Académie finalist.", nb_an(meg, "F", 1984), nb_an(meg, "F", 2004)),
  NOTE_PETITS_EN)
bob <- c("BOBBY", "BOBY")
ajouter("insp_dallas",
  sprintf("Dallas arrive en français à Radio-Canada en septembre 1984. En 1985, Bobby passe de %d à %d bébés, et Pamela, sa femme dans la série, de %d à %d.",
          nb_an(bob, "M", 1984), nb_an(bob, "M", 1985), nb_an("PAMELA", "F", 1984), nb_an("PAMELA", "F", 1985)),
  ligne_prenoms(list(list(g = "PAMELA", s = "F", nom = "Pamela"), list(g = bob, s = "M", nom = "Bobby")), 1980:1995, list(list(an = 1984, lab = "Dallas en français", lab_en = "Dallas in French"))), NOTE_PETITS,
  sprintf("Dallas arrived in French on Radio-Canada in September 1984. In 1985, Bobby went from %d to %d babies, and Pamela, his wife on the show, from %d to %d.",
          nb_an(bob, "M", 1984), nb_an(bob, "M", 1985), nb_an("PAMELA", "F", 1984), nb_an("PAMELA", "F", 1985)),
  NOTE_PETITS_EN)
ajouter("insp_90210",
  "Prudence avec les séries télé : Kelly, Dylan et Brandon montent dès 1990 à 1992, alors que Beverly Hills 90210 n'arrive en français à TVA qu'en 1994. Les médias amplifient souvent une mode déjà lancée, comme l'a montré le sociologue Stanley Lieberson.",
  ligne_prenoms(list(list(g = c("KELLY", "KELLIE"), s = "F", nom = "Kelly"), list(g = c("DYLAN", "DYLANN", "DYLANE"), s = "M", nom = "Dylan"), list(g = "BRANDON", s = "M", nom = "Brandon")), 1985:2000, list(list(an = 1990, lab = "série en anglais", lab_en = "English show"), list(an = 1994, lab = "en français", lab_en = "in French"))),
  "Naissances par année. Version française de la série sur TVA dès le 1er septembre 1994.",
  "Be careful with TV shows: Kelly, Dylan and Brandon were rising from 1990 to 1992, while Beverly Hills, 90210 only aired in French on TVA from 1994. Media often amplify a trend already under way, as sociologist Stanley Lieberson showed.",
  "Births per year. French version of the show on TVA from September 1, 1994.")
ajouter("insp_starac",
  sprintf("Star Académie 2003 a laissé des traces dans les pouponnières : %d Marie-Mai et %d Maritza cette année-là, deux prénoms donnés à moins de 5 bébés l'année précédente.", nb_an(c("MARIE-MAI", "MARIE MAI"), "F", 2003), nb_an("MARITZA", "F", 2003)),
  NULL, NULL,
  sprintf("Star Académie 2003 left its mark in the nurseries: %d Marie-Mai and %d Maritza that year, two names given to fewer than 5 babies the year before.", nb_an(c("MARIE-MAI", "MARIE MAI"), "F", 2003), nb_an("MARITZA", "F", 2003)),
  NULL)

ms <- c("MARIE-SOLEIL", "MARIE SOLEIL")
ajouter("insp_tougas",
  sprintf("Marie-Soleil Tougas, comédienne et animatrice adorée, meurt dans l'écrasement d'un avion le 10 août 1997. L'année suivante, %d bébés reçoivent son prénom, contre %d en 1996.", nb_an(ms, "F", 1998), nb_an(ms, "F", 1996)),
  ligne_prenoms(list(list(g = ms, s = "F", nom = "Marie-Soleil")), 1988:2008, list(list(an = 1997, lab = "décès", lab_en = "death"))), NOTE_PETITS,
  sprintf("Marie-Soleil Tougas, a beloved actress and TV host, died in a plane crash on August 10, 1997. The following year, %d babies were given her first name, compared with %d in 1996.", nb_an(ms, "F", 1998), nb_an(ms, "F", 1996)),
  NOTE_PETITS_EN)

insp <- keep(faits, ~ startsWith(.x$id, "insp_")); autres <- discard(faits, ~ startsWith(.x$id, "insp_"))
pos <- c(2, 5, 8, 11, 14, 17)   # après le 1er fait, puis un sur trois (le site mélange ensuite l'ordre à chaque visite)
faits <- autres
for (i in seq_along(insp)) faits <- append(faits, list(insp[[i]]), after = min(pos[i] - 1, length(faits)))
write_json(faits, file.path("donnees", paste0(Sys.Date(), "_faits.json")), auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")
cat(length(faits), "faits écrits.\n")
walk(faits, ~ cat("-", .x$texte, "\n\n"))
