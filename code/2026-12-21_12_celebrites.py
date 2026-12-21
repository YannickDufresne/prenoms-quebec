# Personnes célèbres portant chaque prénom, tirées de Wikidata (sans IA).
# Pour chaque entrée prénom + sexe : les personnes (humains, P31 = Q5) dont le prénom (P735) porte ce libellé,
# du même sexe, classées par notoriété = nombre de Wikipédias qui leur consacrent un article (wikibase:sitelinks),
# l'indicateur du projet Pantheon (Yu et al., 2016, Scientific Data).
# Exclusions : personnes condamnées (P1399), actrices et acteurs de films pour adultes, nées après 2008,
# sans article Wikipédia en français ou en anglais, ou dont le nom connu ne contient pas le prénom.
# On garde jusqu'à 8 candidats; le site en affiche 3 : la plus connue née au Québec d'abord (s'il y en a une), puis les plus connues.
# Complément : recherche plein texte par nom affiché, pour les fiches dont le prénom inscrit est incomplet.
# Usage : python3 code/2026-12-21_12_celebrites.py [--pilote]
import csv, json, os, re, sys, time, unicodedata, urllib.parse, urllib.request

RAC = os.environ.get("RACINE_BABYNAMES", os.getcwd())
SORTIE = f"{RAC}/donnees/2026-12-21_celebrites.json"
UA = "PetitNom/1.0 (https://petitnom.quebec; projet universitaire sans but lucratif)"
SEXE = {"Q6581072": "F", "Q6581097": "M"}
EXCLUS_METIER = "wd:Q488111 wd:Q728711 wd:Q1141526"  # acteur pornographique, Playmate, modèle érotique
PAQUET = 30
# Exclus nommément : dictateurs dont le prénom est courant (Staline, Hitler, Mussolini, Franco, Pinochet).
EXCLUS_Q = {"Q855", "Q352", "Q23559", "Q29179", "Q5932"}
MOTS_EXCLUS = re.compile(r"nazi|terroris|criminel|tueur|meurtri|assassin|génocid|dictat|serial killer|murderer|war criminal|mass shooter", re.I)

def sparql(q, essais=4):
    data = urllib.parse.urlencode({"query": q, "format": "json"}).encode()
    for i in range(essais):
        try:
            req = urllib.request.Request("https://query.wikidata.org/sparql", data=data, headers={"User-Agent": UA})
            with urllib.request.urlopen(req, timeout=90) as r:
                return json.load(r)["results"]["bindings"]
        except Exception:
            time.sleep(10 * (i + 1))
    print("échec :", q[:100], file=sys.stderr); return None

sans_acc = lambda s: "".join(c for c in unicodedata.normalize("NFD", s) if unicodedata.category(c) != "Mn")
cle = lambda s: sans_acc(s).upper()

def libelles(paquet):
    return " ".join(f'"{f}"@{l}' for _, _, g in paquet for f in sorted({g, sans_acc(g)}) for l in ("fr", "en", "mul"))

def candidats(paquet, filtre):
    q = f"""SELECT DISTINCT ?lab ?sx ?p ?sl WHERE {{ VALUES ?lab {{ {libelles(paquet)} }}
      ?gn rdfs:label ?lab . ?p wdt:P735 ?gn ; wdt:P31 wd:Q5 ; wdt:P21 ?sx ; wikibase:sitelinks ?sl . {filtre} }}"""
    r = sparql(q)
    if r is None: return None
    out = {}
    for b in r:
        sx = SEXE.get(b["sx"]["value"].rsplit("/", 1)[1])
        if sx: out.setdefault((cle(b["lab"]["value"]), sx), {})[b["p"]["value"].rsplit("/", 1)[1]] = int(b["sl"]["value"])
    return out

def details(qids, canadiens):
    # Trois requêtes séparées : les combiner multiplie les lignes et fait expirer le service.
    out = {q: {} for q in qids}
    for i in range(0, len(qids), 150):
        vals = " ".join("wd:" + q for q in qids[i:i + 150])
        r = sparql(f"""SELECT ?p ?nom ?nomen ?dfr ?den ?nais ?deces ?fr ?en ?sx ?sl ?ca WHERE {{ VALUES ?p {{ {vals} }}
          OPTIONAL {{ ?p wdt:P21 ?sx }} OPTIONAL {{ ?p wikibase:sitelinks ?sl }} OPTIONAL {{ ?p wdt:P27 wd:Q16 . BIND(true AS ?ca) }}
          OPTIONAL {{ ?p rdfs:label ?nom FILTER(LANG(?nom) = "fr") }} OPTIONAL {{ ?p rdfs:label ?nomen FILTER(LANG(?nomen) = "en") }}
          OPTIONAL {{ ?p schema:description ?dfr FILTER(LANG(?dfr) = "fr") }}
          OPTIONAL {{ ?p schema:description ?den FILTER(LANG(?den) = "en") }}
          OPTIONAL {{ ?p wdt:P569 ?nais }} OPTIONAL {{ ?p wdt:P570 ?deces }}
          OPTIONAL {{ ?fr schema:about ?p ; schema:isPartOf <https://fr.wikipedia.org/> }}
          OPTIONAL {{ ?en schema:about ?p ; schema:isPartOf <https://en.wikipedia.org/> }} }}""")
        ex = sparql(f"""SELECT DISTINCT ?p WHERE {{ VALUES ?p {{ {vals} }}
          {{ ?p wdt:P1399 [] }} UNION {{ VALUES ?m {{ {EXCLUS_METIER} }} ?p wdt:P106 ?m }} }}""")
        if r is None or ex is None: return None
        for b in r:
            g = lambda k: b.get(k, {}).get("value")
            d = out[g("p").rsplit("/", 1)[1]]
            for k in ("nom", "nomen", "dfr", "den", "fr", "en"):
                if g(k) and k not in d: d[k] = g(k)
            for k in ("nais", "deces"):
                m = re.match(r"^([+-]?\d+)-", g(k) or "")
                if m and k not in d: d[k] = int(m.group(1))
            if g("sx") and "sx" not in d: d["sx"] = SEXE.get(g("sx").rsplit("/", 1)[1])
            if g("sl"): d["sl"] = int(g("sl"))
            if g("ca"): d["ca"] = True
        for b in ex: out[b["p"]["value"].rsplit("/", 1)[1]]["exclu"] = True
    can = [q for q in qids if q in canadiens or out[q].get("ca")]
    for i in range(0, len(can), 60):
        vals = " ".join("wd:" + q for q in can[i:i + 60])
        r = sparql(f"SELECT DISTINCT ?p WHERE {{ VALUES ?p {{ {vals} }} ?p wdt:P19 ?l . ?l wdt:P131* wd:Q176 . }}")
        if r is None: return None
        for b in r: out[b["p"]["value"].rsplit("/", 1)[1]]["qc"] = True
    return out

def recherche(g, n=15):
    # Recherche plein texte de Wikidata (humains seulement), triée par liens entrants : rattrape les personnes
    # dont le prénom inscrit est incomplet (Marie-Soleil Tougas est inscrite au prénom « Marie »).
    u = "https://www.wikidata.org/w/api.php?" + urllib.parse.urlencode({"action": "query", "list": "search", "format": "json",
        "srsearch": f'"{g}" haswbstatement:P31=Q5', "srlimit": n, "srsort": "incoming_links_desc"})
    for i in range(3):
        try:
            with urllib.request.urlopen(urllib.request.Request(u, headers={"User-Agent": UA}), timeout=30) as r:
                return [x["title"] for x in json.load(r)["query"]["search"]]
        except Exception:
            time.sleep(5 * (i + 1))
    return None  # échec : le paquet sera repris au prochain passage

def traiter(paquet):
    tous = candidats(paquet, "FILTER(?sl >= 3)")
    can = candidats(paquet, "?p wdt:P27 wd:Q16 .")
    if tous is None or can is None: return None
    choix = {}
    for p, s, g in paquet:
        k = (cle(g), s)
        a = sorted(tous.get(k, {}).items(), key=lambda x: -x[1])[:12]
        c = sorted(can.get(k, {}).items(), key=lambda x: -x[1])[:8]
        choix[(p, s, g)] = dict(a + c)
        trouves = recherche(g)
        if trouves is None: return None
        for q in trouves:
            choix[(p, s, g)].setdefault(q, None)  # notoriété lue plus bas, dans les détails
        time.sleep(0.5)
    d = details(sorted({q for v in choix.values() for q in v}), {q for v in can.values() for q in v})
    if d is None: return None
    res = {}
    for (p, s, g), cands in choix.items():
        gardes = []
        cands = {q: (n if n is not None else d.get(q, {}).get("sl", 0)) for q, n in cands.items()}
        for q, n in sorted(cands.items(), key=lambda x: -x[1]):
            x = d.get(q, {})
            if x.get("sx") != s: continue
            nom = x.get("nom") or x.get("nomen") or ""
            if x.get("exclu") or q in EXCLUS_Q or not (x.get("fr") or x.get("en")) or (x.get("nais") or 0) > 2008: continue
            if MOTS_EXCLUS.search((x.get("dfr") or "") + " " + (x.get("den") or "")): continue
            # Le prénom doit être le premier mot du nom connu (pas un deuxième prénom : « Dwight David Eisenhower »).
            if not re.match(re.escape(cle(g)) + r"($|[\s,])", cle(nom)): continue
            if any((y.get("nom") or y.get("nomen")) == nom for y in gardes): continue  # homonymes (Dumas père et fils)
            gardes.append({"q": q, "n": n, **{k: v for k, v in x.items() if k not in ("exclu", "sx", "sl", "ca")}})
        res[f"{p}|{s}"] = gardes[:8] + [x for x in gardes[8:] if x.get("qc")][:2]  # en réserve; le site en affiche 3 (le plus connu né au Québec d'abord)
    return res

def entrees(pilote):
    # Toutes les entrées prénom + sexe du site (pas seulement les prénoms enrichis : Marie-Soleil n'en fait pas partie),
    # lues dans les données du site; graphie usuelle de l'enrichissement, sinon chaque partie avec une majuscule.
    graphie = {r["prenom"]: r["graphie_usuelle"] for r in csv.DictReader(open(f"{RAC}/donnees/2026-12-12_prenoms_enrichis.csv")) if r["graphie_usuelle"] not in ("", "NA")}
    h = open(f"{RAC}/index.html" if os.path.exists(f"{RAC}/index.html") else f"{RAC}/site/index.html").read()
    i = h.index("const DONNEES = ") + len("const DONNEES = ")
    D = json.JSONDecoder().raw_decode(h[i:])[0]
    res = sorted(D["p"], key=lambda d: -d["t"])
    if pilote:
        res = res[:40] + res[800:1600:27] + res[2400::23][:30]
    propre = lambda n: re.sub(r"[A-Za-z]+", lambda m: m.group(0).capitalize(), n.lower())
    vus, out = set(), []
    for d in res:
        k = (d["n"], d["s"])
        if k in vus or d["t"] <= 0: continue
        vus.add(k); out.append((d["n"], d["s"], graphie.get(d["n"], propre(d["n"]))))
    return out

if __name__ == "__main__" and "--site" not in sys.argv:
    pilote = "--pilote" in sys.argv
    sortie = SORTIE.replace(".json", "_pilote.json") if pilote else SORTIE
    deja = json.load(open(sortie)) if os.path.exists(sortie) else {}

    def sauver():  # écriture atomique : un arrêt brutal ne corrompt pas le fichier
        json.dump(deja, open(sortie + ".tmp", "w"), ensure_ascii=False, indent=0); os.replace(sortie + ".tmp", sortie)
    # À faire : les entrées absentes, et celles restées vides (une recherche a pu échouer en silence avant le 21 décembre)
    a_faire = [e for e in entrees(pilote) if not deja.get(f"{e[0]}|{e[1]}")]
    for i in range(0, len(a_faire), PAQUET):
        r = traiter(a_faire[i:i + PAQUET])
        if r is None: continue  # réessayé au prochain passage
        deja.update(r); sauver()
        print(len(deja), "entrées", flush=True); time.sleep(2)
    print("fini :", len(deja), "entrées,", sum(1 for v in deja.values() if v), "avec au moins une personne")


# ---------- Version compacte pour le site (python3 code/2026-12-21_12_celebrites.py --site) ----------
# Par entrée « PRENOM|S » : jusqu'à 3 personnes [nom, description fr, description en, naissance, décès, article fr, article en, né au Québec],
# la plus connue née au Québec d'abord, puis les plus connues. Les articles sont les titres Wikipédia (sans le domaine).
def abreger(t):
    t = re.sub(r"\s*\([^)]*\d{3,4}[^)]*\)", "", (t or "").strip()).strip().rstrip(".")
    return t if len(t) <= 60 else t.split(",")[0].strip()

def titre(url):
    return urllib.parse.unquote(url.rsplit("/wiki/", 1)[1]) if url else ""

def compacter():
    d = json.load(open(SORTIE)); out = {}
    for k, v in d.items():
        qc = [x for x in v if x.get("qc")][:1]
        choix = qc + [x for x in v if x not in qc][:3 - len(qc)]
        if choix:
            out[k] = [[x.get("nom") or x.get("nomen"), abreger(x.get("dfr")), abreger(x.get("den")), x.get("nais") or 0, x.get("deces") or 0,
                       titre(x.get("fr")), titre(x.get("en")), 1 if x.get("qc") else 0] for x in choix]
    f = SORTIE.replace(".json", "_site.json")
    json.dump(out, open(f, "w"), ensure_ascii=False, separators=(",", ":"))
    print(f, len(out), "entrées,", os.path.getsize(f) // 1024, "ko")

if __name__ == "__main__" and "--site" in sys.argv:
    compacter()
