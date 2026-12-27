#### 07. Une page par prénom, pour Google et le partage ####
# petitnom.quebec/prenom/mika/ : chiffres clés, courbe 1980-2025, origine, sens, prénoms de même son ou de même origine,
# et un bouton vers le site interactif (/?q=Mika). Aussi : l'index de tous les prénoms, le sitemap et robots.txt.
# Lit les données du site déjà construit (site/index.html, script 03) : rouler le 03 avant.
# Deux graphies qui ne diffèrent que par le séparateur (CHARLES-ALEXANDRE, CHARLES ALEXANDRE) partagent une page.

library(dplyr)
library(purrr)
library(jsonlite)

racine <- Sys.getenv("RACINE_BABYNAMES", "~/Desktop/IA_BabyNames")
setwd(racine)
site_url <- "https://petitnom.quebec"

html <- paste(readLines("site/index.html", encoding = "UTF-8"), collapse = "\n")
json <- strsplit(strsplit(html, "const DONNEES = ", fixed = TRUE)[[1]][2], ";\n", fixed = TRUE)[[1]][1]
D <- fromJSON(json, simplifyVector = FALSE)
AN <- unlist(D$meta$annees); DER <- max(AN); REF <- as.integer(format(Sys.Date(), "%Y"))

esc <- function(x) { x <- ifelse(is.na(x) | is.null(x), "", x)
  x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE); gsub("\"", "&quot;", x, fixed = TRUE) }
val <- function(x) if (is.null(x) || length(x) == 0) NA else x
vide <- function(x) is.null(x) || length(x) == 0 || is.na(x) || x %in% c("", "NA")
nbr <- function(x) ifelse(x >= 10000, format(x, big.mark = " "), as.character(x))
slug <- function(n) gsub("^-|-$", "", gsub("[^a-z0-9]+", "-", tolower(n)))
propre <- function(n) { e <- D$e[[n]]; if (!is.null(e) && !vide(e$graphie_usuelle)) e$graphie_usuelle else tools::toTitleCase(tolower(n)) }

P <- map_dfr(D$p, ~ tibble(n = .x$n, s = .x$s, t = .x$t, d = val(.x$d), r = val(.x$r), c = .x$c,
                           pk = val(.x$pk), pf = val(.x$pf), am = val(.x$am), y = list(map_dbl(.x$y, ~ if (is.null(.x)) NA else .x))))
P <- P %>% mutate(sl = slug(n))
total <- P %>% group_by(sl) %>% summarise(tt = sum(t), cc = sum(c), .groups = "drop")
# Prénom principal d'une page : la graphie et le sexe les plus donnés
princ <- P %>% group_by(sl) %>% arrange(desc(t)) %>% slice(1) %>% ungroup() %>% left_join(total, by = "sl")
# Inspirations probables (pilote) : références culturelles sourcées et pics inexpliqués
INSP <- D$insp$items %||% list(); INEXPL <- D$insp$inexpliques %||% list()
insp_html <- function(n, s) {
  its <- keep(INSP, ~ n %in% unlist(.x$g) && .x$s == s)
  if (length(its)) return(paste0(if (any(map_lgl(its, ~ !is.null(.x$a)))) "<h2>Inspiration probable</h2>" else "<h2>D'où vient ce pic?</h2>", paste(map_chr(its, function(it)
    sprintf('<p>%s : %s.%s <a href="%s" rel="noopener">%s</a></p>',
            if (is.null(it$a)) paste("Pic de", it$pic) else paste0("Pic après ", it$a), esc(it$fr),
            if (it$v == "B" && !is.null(it$a)) " Le prénom montait déjà avant." else "", esc(it$src), esc(it$srcn))), collapse = "")))
  x <- keep(INEXPL, ~ n %in% unlist(.x$g) && .x$s == s)
  if (length(x)) sprintf("<h2>Un pic inexpliqué</h2><p>Pic en %s : aucune référence trouvée pour l'instant. Une idée? Écrivez-moi à partir de <a href=\"/\">Petit nom</a>.</p>", paste(unlist(x[[1]]$a), collapse = " et ")) else ""
}
# Personnes célèbres du même prénom (script 12, Wikidata) : fleur de lys pour la plus connue née au Québec
LYS <- '<svg width="13" height="13" viewBox="0 0 24 24" style="vertical-align:-1px;margin-right:4px" aria-label="Personne née au Québec"><path d="M12 1.6C14.3 4.2 15 7 14.3 9.6 13.9 11 13.1 12.1 12.6 12.9H11.4C10.9 12.1 10.1 11 9.7 9.6 9 7 9.7 4.2 12 1.6ZM11.2 12.9C10.4 10.4 8.5 8.5 6.4 8.3 4.6 8.1 3.4 9.6 4.1 11.1 4.6 12.1 6 12.3 6.6 11.5 7 10.9 6.7 10.1 6 10 7.9 9.8 9.9 11 10.3 12.9ZM12.8 12.9C13.6 10.4 15.5 8.5 17.6 8.3 19.4 8.1 20.6 9.6 19.9 11.1 19.4 12.1 18 12.3 17.4 11.5 17 10.9 17.3 10.1 18 10 16.1 9.8 14.1 11 13.7 12.9ZM6.8 13.3H17.2V14.9H6.8ZM10.9 15.3H13.1L12.9 16.6C13.8 17.2 15.3 17.1 16 16.2 16.5 18 15.2 19.4 13.5 19 12.8 18.8 12.3 18.3 12 17.6 11.7 18.3 11.2 18.8 10.5 19 8.8 19.4 7.5 18 8 16.2 8.7 17.1 10.2 17.2 11.1 16.6Z"/></svg>'
celeb_html <- function(n, s, nom) {
  L <- D$celeb[[paste0(n, "|", s)]]
  if (is.null(L)) return("")
  li <- map_chr(L, function(x) {
    nai <- x[[4]]; dec <- x[[5]]
    vie <- if (nai != 0 && dec != 0) paste0(nai, "-", dec) else if (nai != 0) paste0(if (s == "F") "née en " else "né en ", nai) else ""
    desc <- paste(c(if (nzchar(x[[2]])) x[[2]], if (nzchar(vie)) vie), collapse = ", ")
    art <- if (nzchar(x[[6]])) c("fr", x[[6]]) else c("en", x[[7]])
    url <- sprintf("https://%s.wikipedia.org/wiki/%s", art[1], URLencode(gsub(" ", "_", art[2]), reserved = TRUE))
    sprintf('<li>%s<a href="%s" rel="noopener">%s</a>%s</li>', if (x[[8]] == 1) LYS else "", url, esc(x[[1]]), if (nzchar(desc)) paste0(", ", esc(desc)) else "") })
  sprintf('<h2>%s s\'appellent aussi %s</h2><ul>%s</ul><p class="sous">Source : Wikidata, personnes classées par nombre d\'articles Wikipédia.</p>',
          if (s == "F") "Elles" else "Ils", esc(nom), paste(li, collapse = ""))
}
info <- function(n, k) { e <- D$e[[n]]; if (is.null(e) || vide(e[[k]])) NA else e[[k]] }
princ <- princ %>% mutate(nom = map_chr(n, propre), orig = map_chr(n, info, "origine_categorie"), api = map_chr(n, info, "api_fr"))

#### Courbe depuis 1890 : Duchesne (1997) en pointillés jusqu'en 1980, raccordé à Retraite Québec (même méthode que le site) ####
TOTS <- list(F = Reduce(`+`, map(P$y[P$s == "F"], ~ coalesce(.x, 0))), M = Reduce(`+`, map(P$y[P$s == "M"], ~ coalesce(.x, 0))))
# Âge médian estimé avec Duchesne (même méthode que le site) : personnes vivantes; avant 1980, part raccordée
# × naissances au Québec (moyennes par décennie, ISQ; 51,2 % de garçons); pondéré par la survie (Québec, 2019, StatCan)
NAIS_DEC <- list(a = c(1905.5, 1915.5, 1925.5, 1935.5, 1945.5, 1955.5, 1965.5, 1975.5), n = c(67816, 82950, 84902, 78698, 106974, 136642, 118578, 94786))
SURV <- list(a = c(0, 1, seq(5, 110, 5)),
  M = c(100, 99.5, 99.4, 99.4, 99.4, 99.2, 98.9, 98.6, 98.3, 97.9, 97.4, 96.5, 95.1, 92.9, 89.4, 83.9, 75.4, 63.0, 46.0, 26.3, 9.6, 1.802, .144, .005),
  F = c(100, 99.7, 99.6, 99.6, 99.6, 99.5, 99.4, 99.3, 99.1, 98.9, 98.6, 97.9, 97.0, 95.4, 93.0, 89.1, 82.9, 73.3, 58.8, 39.3, 18.5, 4.874, .577, .027))
age_estime <- function(n, sx, y) {
  du <- D$duch[[paste0(n, "|", sx)]]; if (is.null(du)) return(NA)
  an <- du$a + seq_along(du$v) - 1; v <- unlist(du$v) / 100; rq <- 100 * y / TOTS[[sx]]
  w <- 1980:1982; sR <- sum(rq[match(w, AN)], na.rm = TRUE); sD <- sum(v[match(w, an)], na.rm = TRUE)
  k <- if (sD > 0.04 && sR > 0.04) min(3, max(1/3, sR / sD)) else 1
  g <- an < 1980; ps <- if (sx == "M") .512 else .488
  A <- c(an[g], AN); N <- c(k * v[g] / 100 * ps * approx(NAIS_DEC$a, NAIS_DEC$n, an[g], rule = 2)$y, ifelse(is.na(y), 2.5, y))
  N <- N * approx(SURV$a, SURV[[sx]], REF - A, rule = 2)$y / 100
  if (sum(N) <= 0) return(NA)
  REF - A[which(cumsum(N) >= sum(N) / 2)[1]]
}
# Sommet depuis 1890 (part des naissances, Duchesne raccordé jusqu'en 1980 puis Retraite Québec), comme sur le site
sommet_1890 <- function(n, sx, y, defaut) {
  du <- D$duch[[paste0(n, "|", sx)]]; if (is.null(du)) return(defaut)
  an <- du$a + seq_along(du$v) - 1; v <- unlist(du$v) / 100; rq <- 100 * ifelse(is.na(y), 2.5, y) / TOTS[[sx]]
  w <- 1980:1982; sR <- sum(rq[match(w, AN)], na.rm = TRUE); sD <- sum(v[match(w, an)], na.rm = TRUE)
  k <- if (sD > 0.04 && sR > 0.04) min(3, max(1/3, sR / sD)) else 1
  A <- c(an[an <= 1980], AN[AN > 1980]); V <- c(k * v[an <= 1980], rq[AN > 1980]); A[which.max(V)]
}
courbe1890 <- function(n, L) {
  ser <- map(seq_len(nrow(L)), function(i) {
    sx <- L$s[i]; y <- L$y[[i]]; rq <- 100 * y / TOTS[[sx]]
    du <- D$duch[[paste0(n, "|", sx)]]
    if (is.null(du)) return(list(s = sx, rq = rq, an = NULL, v = NULL))
    an <- du$a + seq_along(du$v) - 1; v <- unlist(du$v) / 100
    w <- 1980:1982; sR <- sum(rq[match(w, AN)], na.rm = TRUE); sD <- sum(v[match(w, an)], na.rm = TRUE)
    k <- if (sD > 0.04 && sR > 0.04) min(3, max(1/3, sR / sD)) else 1
    garde <- an <= 1980
    list(s = sx, rq = rq, an = an[garde], v = k * v[garde]) })
  if (all(map_lgl(ser, ~ is.null(.x$an)))) return("")
  W <- 640; H <- 210; g <- 54; b <- 28
  ymax <- max(unlist(map(ser, ~ c(.x$rq, .x$v))), na.rm = TRUE); ymax <- if (ymax >= 2) ceiling(ymax) else ceiling(ymax * 10) / 10
  X <- function(a) g + (a - 1890) / (DER - 1890) * (W - g - 8)
  Y <- function(v) H - b - v / ymax * (H - b - 26)
  axes <- paste0(sprintf('<line x1="%d" y1="%d" x2="%d" y2="%d" stroke="#efe2df"/>', g, H - b, W - 8, H - b),
    paste(sprintf('<text x="%.0f" y="%d" text-anchor="%s">%d</text>', X(c(1890, 1920, 1950, 1980, DER)), H - 4, c("start", "middle", "middle", "middle", "end"), c(1890, 1920, 1950, 1980, DER)), collapse = ""),
    sprintf('<text x="%d" y="%.0f" text-anchor="end">%s %%</text><text x="%d" y="%.0f" text-anchor="end">0</text>', g - 6, Y(ymax) + 4, sub("\\.", ",", format(ymax)), g - 6, Y(0) + 4))
  lignes <- map_chr(ser, function(z) {
    col <- if (z$s == "F") "#d0567f" else "#3b78bd"
    ok <- !is.na(z$rq)
    plein <- sprintf('<polyline fill="none" stroke="%s" stroke-width="2.5" stroke-linejoin="round" points="%s"/>', col, paste(sprintf("%.1f,%.1f", X(AN[ok]), Y(z$rq[ok])), collapse = " "))
    pt <- if (!is.null(z$an)) sprintf('<polyline fill="none" stroke="%s" stroke-width="2.8" stroke-linecap="round" stroke-dasharray="0.1 5" points="%s"/>', col, paste(sprintf("%.1f,%.1f", X(z$an), Y(z$v)), collapse = " ")) else ""
    # sommet : trait fin jusqu'à l'axe, point sur la courbe et année au-dessus
    A <- c(z$an, AN[AN > 1980 & ok]); V <- c(z$v, z$rq[AN > 1980 & ok]); j <- which.max(V)
    som <- if (length(j) && !is.null(z$an)) sprintf('<line x1="%1$.1f" y1="%2$.1f" x2="%1$.1f" y2="%3$.1f" stroke="#3a3340" stroke-opacity=".35"/><circle cx="%1$.1f" cy="%3$.1f" r="4.5" fill="%4$s" stroke="#fff" stroke-width="2"/><text x="%7$.1f" y="%5$.1f" text-anchor="%8$s" style="font-size:13px;fill:#3a3340">sommet <tspan style="font-weight:700">%6$d</tspan></text>',
      X(A[j]), Y(0), Y(V[j]), col, max(12, Y(V[j]) - 9), A[j],
      X(A[j]) + c(end = 6, start = -6, middle = 0)[[anc <- if (A[j] > 1890 + .82 * (DER - 1890)) "end" else if (A[j] < 1890 + .18 * (DER - 1890)) "start" else "middle"]], anc) else ""
    paste0(pt, plein, som) })
  paste0(sprintf('<svg viewBox="0 0 %d %d" role="img" aria-label="Part des naissances, 1890-%d">%s%s</svg>', W, H, DER, axes, paste(lignes, collapse = "")),
    '<p class="sous">Pointillés, de 1890 à 1980 : Louis Duchesne, <i>Les prénoms</i> (1997), francophones nés au Québec, ajusté au niveau de Retraite Québec sur 1980-1982. Trait plein : Retraite Québec, tous les bébés.</p>')
}

#### Courbe en SVG (filles en rose, garçons en bleu; années masquées à 2,5) ####
courbe <- function(L) {
  W <- 640; H <- 210; g <- 44; b <- 28
  ymax <- max(c(5, unlist(map(L$y, ~ ifelse(is.na(.x), 2.5, .x)))))
  X <- function(a) g + (a - min(AN)) / (max(AN) - min(AN)) * (W - g - 8)
  Y <- function(v) H - b - v / ymax * (H - b - 10)
  axes <- paste0(sprintf('<line x1="%d" y1="%d" x2="%d" y2="%d" stroke="#efe2df"/>', g, H - b, W - 8, H - b),
    paste(sprintf('<text x="%.0f" y="%d" text-anchor="%s">%d</text>', X(c(1980, 1990, 2000, 2010, DER)), H - 4, c("start", "middle", "middle", "middle", "end"), c(1980, 1990, 2000, 2010, DER)), collapse = ""),
    sprintf('<text x="%d" y="%.0f" text-anchor="end">%s</text><text x="%d" y="%.0f" text-anchor="end">0</text>', g - 6, Y(ymax) + 4, nbr(round(ymax)), g - 6, Y(0) + 4))
  lignes <- map_chr(seq_len(nrow(L)), function(i) {
    v <- ifelse(is.na(L$y[[i]]), 2.5, L$y[[i]])
    sprintf('<polyline fill="none" stroke="%s" stroke-width="2.5" stroke-linejoin="round" points="%s"/>',
            if (L$s[i] == "F") "#d0567f" else "#3b78bd", paste(sprintf("%.1f,%.1f", X(AN), Y(v)), collapse = " ")) })
  legende <- if (nrow(L) > 1) '<text x="60" y="16" fill="#d0567f">● Filles</text><text x="150" y="16" fill="#3b78bd">● Garçons</text>' else ""
  sprintf('<svg viewBox="0 0 %d %d" role="img" aria-label="Naissances par année, %d-%d">%s%s%s</svg>', W, H, min(AN), DER, axes, paste(lignes, collapse = ""), legende)
}

lien <- function(r) sprintf('<a href="/prenom/%s/">%s</a>', r$sl, esc(r$nom))
liste_liens <- function(R) paste(map_chr(seq_len(nrow(R)), ~ lien(R[.x, ])), collapse = " · ")

css <- 'body{margin:0;background:#fffaf7;color:#3a3640;font:17px/1.55 Nunito,system-ui,sans-serif}
a{color:#3a3640}header{background:#dff2e9;padding:22px clamp(16px,4vw,48px) 30px;border-radius:0 0 30px 30px}
header .site{font-family:"Zen Maru Gothic",sans-serif;font-size:18px;text-decoration:none}
h1{font-family:"Zen Maru Gothic",sans-serif;font-weight:500;font-size:clamp(44px,8vw,76px);margin:14px 0 0;line-height:1.05}
.sous{margin:6px 0 0;color:#6d6670}main{max-width:760px;padding:24px clamp(16px,4vw,48px) 48px}
.chiffres{display:grid;grid-template-columns:repeat(auto-fit,minmax(150px,1fr));gap:12px;margin:0 0 22px}
.chiffres div{background:#f7efed;border-radius:18px;padding:12px 16px}.chiffres b{display:block;font-size:26px;font-family:"Zen Maru Gothic",sans-serif;font-weight:500}
.chiffres span{font-size:14px;color:#6d6670}svg{width:100%;height:auto;font-size:16px;fill:#6d6670}
h2{font-family:"Zen Maru Gothic",sans-serif;font-weight:500;font-size:22px;margin:28px 0 8px}
dl{display:grid;grid-template-columns:max-content 1fr;gap:6px 18px;margin:0}dt{color:#6d6670}dd{margin:0}
.bouton{display:inline-block;margin:26px 0 8px;background:#3a3640;color:#fffaf7;text-decoration:none;border-radius:999px;padding:12px 22px}
.note{font-size:13px;color:#6d6670;border-top:1px solid #efe2df;margin-top:34px;padding-top:12px}
.lettres a{display:inline-block;margin:0 6px 6px 0}'
tete <- function(titre, desc, url, image = paste0(site_url, "/og-image.png")) sprintf('<!DOCTYPE html>
<html lang="fr-CA"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">
<title>%s</title><meta name="description" content="%s"><link rel="canonical" href="%s">
<meta property="og:type" content="website"><meta property="og:url" content="%s"><meta property="og:site_name" content="Petit nom">
<meta property="og:title" content="%s"><meta property="og:description" content="%s">
<meta property="og:image" content="%s"><meta property="og:image:width" content="1200"><meta property="og:image:height" content="630">
<meta property="og:locale" content="fr_CA"><meta name="twitter:card" content="summary_large_image">
<link rel="icon" href="/favicon.svg" type="image/svg+xml"><link rel="apple-touch-icon" href="/apple-touch-icon.png">
<link rel="preconnect" href="https://fonts.googleapis.com"><link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>
<link href="https://fonts.googleapis.com/css2?family=Nunito:wght@400;700&family=Zen+Maru+Gothic:wght@500&display=swap" rel="stylesheet">
<style>%s</style>
<script async src="https://gc.zgo.at/count.js" data-goatcounter="https://ydufresne.goatcounter.com/count"></script>
</head><body>', esc(titre), esc(desc), url, url, esc(titre), esc(desc), image, css)
pied <- sprintf('<p class="note">Données : Retraite Québec, Banque de prénoms (Filles, Garçons), Données Québec, CC-BY 4.0. Les années à moins de 5 naissances sont masquées par Retraite Québec (placées à 2,5 sur la courbe). Origine, signification et prononciation : estimations d\'un modèle d\'IA, à prendre comme indication. <a href="/prenom/">Tous les prénoms</a> · <a href="/">Petit nom</a></p></main></body></html>')

# Prénoms mixtes : une graphie donnée aux deux sexes, avec au moins 50 naissances et 5 % pour le sexe le moins fréquent
# (même règle que le choix Fille / Garçon du site). Ils ont aussi une page par sexe : /prenom/<prénom>/filles/ et /garcons/.
mixtes <- P %>% group_by(n) %>% filter(n_distinct(s) == 2, min(t) >= 50, min(t) / sum(t) >= .05) %>% ungroup() %>% distinct(sl) %>% pull(sl)
DOSS <- c(F = "filles", M = "garcons")

#### Pages des prénoms ####
dir.create("site/prenom", showWarnings = FALSE)
for (i in seq_len(nrow(princ))) {
  pr <- princ[i, ]; L <- P %>% filter(sl == pr$sl, t >= 0.05 * sum(P$t[P$sl == pr$sl]))
  nom <- pr$nom; n <- pr$n
  genre <- if (!is.na(pr$pf) && pr$pf >= .2 && pr$pf <= .8) "Prénom épicène" else if (pr$s == "F") "Prénom de fille" else "Prénom de garçon"
  graphies <- setdiff(unique(map_chr(P$n[P$sl == pr$sl], propre)), nom)
  sexe_txt <- if (pr$s == "F") "filles" else "garçons"
  rang <- if (!is.na(pr$d) && pr$d > 0 && !is.na(pr$r)) sprintf("%s<sup>e</sup> chez les %s", pr$r, sexe_txt) else "moins de 5 bébés"
  v <- ifelse(is.na(pr$y[[1]]), 2.5, pr$y[[1]]); tronq <- v[1] >= .5 * max(v)
  ae <- age_estime(n, pr$s, pr$y[[1]])
  age <- if (!is.na(ae)) paste0("environ ", ae, " ans") else if (!is.na(pr$am)) paste0(REF - pr$am, " ans", if (tronq) " ou plus" else "") else "n.d."
  chiffres <- sprintf('<div class="chiffres"><div><b>%s</b><span>bébés depuis %d</span></div><div><b>%s</b><span>en %d (%s)</span></div><div><b>%s</b><span>sommet</span></div><div><b>%s</b><span>âge médian</span></div></div>',
    nbr(pr$tt), min(AN), if (!is.na(pr$d) && pr$d > 0) nbr(pr$d) else "&lt; 5", DER, rang, sommet_1890(n, pr$s, pr$y[[1]], ifelse(is.na(pr$pk), "n.d.", pr$pk)), age)
  e <- D$e[[n]]
  fiche <- if (!is.null(e)) sprintf('<h2>Origine et sens</h2><dl>%s%s%s%s%s</dl>',
    if (!vide(e$origine_categorie)) sprintf("<dt>Origine</dt><dd>%s%s</dd>", esc(e$origine_categorie), if (!vide(e$origine_detail)) paste0(" : ", esc(e$origine_detail)) else "") else "",
    if (!vide(e$signification)) sprintf("<dt>Sens</dt><dd>%s</dd>", esc(e$signification)) else "",
    if (!vide(e$api_fr)) sprintf("<dt>Se prononce</dt><dd>/%s/</dd>", esc(e$api_fr)) else "",
    if (!vide(e$diminutifs)) sprintf("<dt>Diminutifs</dt><dd>%s</dd>", esc(e$diminutifs)) else "",
    if (!is.na(pr$pf)) sprintf("<dt>Part de filles</dt><dd>%d %%</dd>", round(100 * pr$pf)) else "") else ""
  meme_son <- if (!is.na(pr$api)) princ %>% filter(api == pr$api, sl != pr$sl) %>% arrange(desc(tt)) %>% head(8) else princ[0, ]
  meme_or <- if (!is.na(pr$orig)) princ %>% filter(orig == pr$orig, s == pr$s, sl != pr$sl) %>% arrange(desc(cc)) %>% head(8) else princ[0, ]
  liens <- paste0(
    if (nrow(meme_son)) sprintf("<h2>Même prononciation</h2><p>%s</p>", liste_liens(meme_son)) else "",
    if (nrow(meme_or)) sprintf("<h2>Autres prénoms d'origine %s</h2><p>%s</p>", esc(tolower(pr$orig)), liste_liens(meme_or)) else "")
  desc <- sprintf("%s au Québec : %s bébés depuis %d, dont %s en %d. %s%s Courbe de %d à %d, origine et prénoms semblables.",
    nom, nbr(pr$tt), min(AN), if (!is.na(pr$d) && pr$d > 0) nbr(pr$d) else "moins de 5", DER,
    if (!is.null(e) && !vide(e$origine_categorie)) paste0("Origine ", tolower(e$origine_categorie), ". ") else "",
    if (!is.null(e) && !vide(e$signification)) paste0("Sens : ", e$signification, ". ") else "", min(AN), DER)
  url <- sprintf("%s/prenom/%s/", site_url, pr$sl)
  # Image de partage propre au prénom (script 08 : site/prenom/<prénom>/apercu.png)
  page <- paste0(tete(sprintf("%s : popularité du prénom au Québec, origine et sens · Petit nom", nom), desc, url, paste0(url, "apercu.png")),
    sprintf('<header><a class="site" href="/">Petit nom</a><h1>%s</h1><p class="sous">%s%s</p></header><main>', esc(nom), genre,
            if (length(graphies)) paste0(" · aussi écrit ", esc(paste(graphies, collapse = ", "))) else ""),
    chiffres, (function(c9) if (nzchar(c9)) paste0("<h2>Part des naissances au Québec depuis 1890</h2>", c9) else "")(courbe1890(n, L)),
    "<h2>Naissances par année au Québec</h2>", courbe(L), insp_html(n, pr$s), celeb_html(n, pr$s, nom), fiche, liens,
    sprintf('<a class="bouton" href="/?q=%s">Explorer %s dans Petit nom →</a>', URLencode(nom, reserved = TRUE), esc(nom)), pied)
  if (pr$sl %in% mixtes) page <- sub("<h2>Naissances par année au Québec</h2>", sprintf('<p>Voir seulement : <a href="/prenom/%s/filles/">les filles</a> · <a href="/prenom/%s/garcons/">les garçons</a></p><h2>Naissances par année au Québec</h2>', pr$sl, pr$sl), page, fixed = TRUE)
  dir.create(file.path("site/prenom", pr$sl), showWarnings = FALSE)
  con <- file(file.path("site/prenom", pr$sl, "index.html"), open = "w", encoding = "UTF-8"); writeLines(enc2utf8(page), con); close(con)

  # Pages par sexe des prénoms mixtes : chiffres et courbe de ce sexe seulement (graphies du même sexe additionnées)
  if (pr$sl %in% mixtes) for (sx in c("F", "M")) {
    Ls <- P %>% filter(sl == pr$sl, s == sx); p1 <- Ls %>% arrange(desc(t)) %>% slice(1)
    y <- reduce(Ls$y, function(a, b) ifelse(is.na(a) & is.na(b), NA, coalesce(a, 0) + coalesce(b, 0)))
    ts <- sum(Ls$t); ds <- sum(Ls$d, na.rm = TRUE); mot <- if (sx == "F") "filles" else "garçons"; autre <- if (sx == "F") "garçons" else "filles"
    vs <- ifelse(is.na(y), 2.5, y); tq <- vs[1] >= .5 * max(vs)
    rg <- if (ds > 0 && !is.na(p1$r)) sprintf("%s<sup>e</sup> chez les %s", p1$r, mot) else "moins de 5 bébés"
    ch <- sprintf('<div class="chiffres"><div><b>%s</b><span>%s depuis %d</span></div><div><b>%s</b><span>en %d (%s)</span></div><div><b>%s</b><span>sommet</span></div><div><b>%s</b><span>âge médian</span></div></div>',
      nbr(ts), mot, min(AN), if (ds > 0) nbr(ds) else "&lt; 5", DER, rg, sommet_1890(p1$n, sx, p1$y[[1]], ifelse(is.na(p1$pk), "n.d.", p1$pk)),
      if (!is.na(ae <- age_estime(p1$n, sx, p1$y[[1]]))) paste0("environ ", ae, " ans") else if (!is.na(p1$am)) paste0(REF - p1$am, " ans", if (tq) " ou plus" else "") else "n.d.")
    us <- sprintf("%s/prenom/%s/%s/", site_url, pr$sl, DOSS[[sx]])
    ds_txt <- sprintf("%s, prénom de %s au Québec : %s %s depuis %d, dont %s en %d. Aussi donné aux %s.", nom, if (sx == "F") "fille" else "garçon",
                      nbr(ts), mot, min(AN), if (ds > 0) nbr(ds) else "moins de 5", DER, autre)
    ps <- paste0(tete(sprintf("%s (%s) : popularité au Québec · Petit nom", nom, mot), ds_txt, us, paste0(us, "apercu.png")),
      sprintf('<header><a class="site" href="/">Petit nom</a><h1>%s</h1><p class="sous">Prénom de %s · aussi donné aux %s</p></header><main>', esc(nom), if (sx == "F") "fille" else "garçon", autre),
      ch, (function(c9) if (nzchar(c9)) paste0(sprintf("<h2>Part des naissances au Québec depuis 1890, %s</h2>", mot), c9) else "")(courbe1890(p1$n, tibble(s = sx, y = list(y)))),
      sprintf("<h2>Naissances par année au Québec, %s</h2>", mot), courbe(tibble(s = sx, y = list(y))), insp_html(p1$n, sx), celeb_html(p1$n, sx, nom), fiche,
      sprintf('<p><a href="/prenom/%s/">Tout sur %s (filles et garçons)</a></p>', pr$sl, esc(nom)),
      sprintf('<a class="bouton" href="/?q=%s">Explorer %s dans Petit nom →</a>', URLencode(nom, reserved = TRUE), esc(nom)), pied)
    dir.create(file.path("site/prenom", pr$sl, DOSS[[sx]]), showWarnings = FALSE)
    con <- file(file.path("site/prenom", pr$sl, DOSS[[sx]], "index.html"), open = "w", encoding = "UTF-8"); writeLines(enc2utf8(ps), con); close(con)
  }
}

#### Index, sitemap, robots ####
lettre <- toupper(substr(princ$sl, 1, 1))
blocs <- map_chr(sort(unique(lettre)), function(l) { R <- princ[lettre == l, ] %>% arrange(sl)
  sprintf('<h2 id="%s">%s</h2><p>%s</p>', l, l, liste_liens(R)) })
index <- paste0(tete("Tous les prénoms donnés au Québec depuis 1980 · Petit nom",
  sprintf("Les %s prénoms donnés aux enfants du Québec de %d à %d, de A à Z.", nbr(nrow(princ)), min(AN), DER), paste0(site_url, "/prenom/")),
  sprintf('<header><a class="site" href="/">Petit nom</a><h1>Tous les prénoms</h1><p class="sous">%s prénoms donnés au Québec de %d à %d</p></header><main><p class="lettres">%s</p>',
          nbr(nrow(princ)), min(AN), DER, paste(sprintf('<a href="#%s">%s</a>', sort(unique(lettre)), sort(unique(lettre))), collapse = "")),
  paste(blocs, collapse = "\n"), pied)
con <- file("site/prenom/index.html", open = "w", encoding = "UTF-8"); writeLines(enc2utf8(index), con); close(con)

jour <- format(Sys.Date())
urls <- c(paste0(site_url, "/"), paste0(site_url, "/prenom/"), sprintf("%s/prenom/%s/", site_url, princ$sl),
          sprintf("%s/prenom/%s/%s/", site_url, rep(mixtes, each = 2), DOSS))
writeLines(c('<?xml version="1.0" encoding="UTF-8"?>', '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
             sprintf("<url><loc>%s</loc><lastmod>%s</lastmod></url>", urls, jour), "</urlset>"), "site/sitemap.xml")
writeLines(c("User-agent: *", "Allow: /", paste0("Sitemap: ", site_url, "/sitemap.xml")), "site/robots.txt")
cat("Pages de prénoms :", nrow(princ), "| sitemap :", length(urls), "adresses\n")
