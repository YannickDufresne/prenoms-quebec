"""Données publiques de petitnom.quebec tirées de GoatCounter (anonymes, sans témoins).

Écrit deux fichiers lus par le site :
- plus-cherches.json : prénoms cherchés au moins 2 fois dans les 7 derniers jours (palmarès sous la recherche);
- coulisses.json : depuis le lancement, visites, recherches, partages, prénoms les plus partagés,
  d'où arrivent les visiteurs (sources, Google, pays). Affiché dans « Les coulisses », au bas du site.
Roulé toutes les 6 heures par .github/workflows/plus-cherches.yml. Le jeton GOATCOUNTER_TOKEN
(lecture des statistiques seulement) vit dans les secrets du dépôt GitHub, jamais dans le code.
On n'écrit un fichier que s'il a changé, pour ne pas multiplier les commits.
"""
import datetime, json, os, sys, time, urllib.error, urllib.parse, urllib.request

JETON = os.environ.get("GOATCOUNTER_TOKEN")
if not JETON:
    sys.exit("GOATCOUNTER_TOKEN absent : rien à faire.")
API = "https://ydufresne.goatcounter.com/api/v0/stats/"
LANCEMENT = datetime.datetime(2026, 12, 1, tzinfo=datetime.timezone.utc)
fin = datetime.datetime.now(datetime.timezone.utc).replace(minute=0, second=0, microsecond=0)
iso = lambda d: d.strftime("%Y-%m-%dT%H:%M:%SZ")

def panne(message):
    """GoatCounter répond parfois 404 ou 5xx quelques minutes (vu le 18 et le 20 déc.). On garde alors les fichiers
    précédents sans faire échouer l'action, sauf si les chiffres affichés ont plus de deux jours : là, l'échec
    (et le courriel de GitHub) signale un vrai problème, comme un jeton expiré."""
    try:
        maj = datetime.datetime.fromisoformat(json.load(open("coulisses.json", encoding="utf-8"))["maj"].replace("Z", "+00:00"))
        vieux = datetime.datetime.now(datetime.timezone.utc) - maj > datetime.timedelta(days=2)
    except Exception:
        vieux = True
    print(message)
    sys.exit(1 if vieux else 0)

def lire(page, **params):
    req = urllib.request.Request(API + page + "?" + urllib.parse.urlencode(params),
                                 headers={"Authorization": "Bearer " + JETON, "Content-Type": "application/json", "User-Agent": "petitnom-palmares"})
    for essai, attente in enumerate([20, 60, None]):   # trois essais : maintenant, dans 20 s, puis dans 60 s
        try:
            with urllib.request.urlopen(req, timeout=30) as r:
                return json.load(r)
        except urllib.error.HTTPError as e:  # le message de GoatCounter, jamais le jeton
            message = f"GoatCounter {e.code} : {e.read().decode('utf-8', 'replace')[:300]} ({page}, essai {essai + 1})"
            if e.code in (401, 403):
                sys.exit(message)   # jeton refusé : inutile de réessayer
        except (urllib.error.URLError, TimeoutError) as e:
            message = f"GoatCounter injoignable : {e} ({page}, essai {essai + 1})"
        print(message)
        if attente:
            time.sleep(attente)
    panne(message + " : fichiers précédents gardés.")

def chemins(debut):
    """Tous les chemins (pages et événements) avec leur nombre de visiteurs."""
    tout, vus = [], []
    for _ in range(50):  # pagination : 100 chemins à la fois
        p = {"start": iso(debut), "end": iso(fin), "limit": "100"}
        if vus:
            p["exclude_paths"] = ",".join(map(str, vus))
        d = lire("hits", **p)
        for h in d.get("hits", []):
            vus.append(h["path_id"]); tout.append(h)
        if not d.get("more"):
            break
    return tout

def ecrire(fichier, sortie, cle):
    ancien = None
    if os.path.exists(fichier):
        with open(fichier, encoding="utf-8") as f:
            ancien = {k: v for k, v in json.load(f).items() if k != "maj"}
    if ancien != {k: v for k, v in sortie.items() if k != "maj"}:
        with open(fichier, "w", encoding="utf-8") as f:
            json.dump(sortie, f, ensure_ascii=False, indent=1)
        print("écrit :", fichier)

dossier = sys.argv[1] if len(sys.argv) > 1 else "."

# 1. Palmarès de la semaine
semaine = chemins(fin - datetime.timedelta(days=7))
pr = {h["path"][7:]: h["count"] for h in semaine if h.get("event") and h["path"].startswith("prenom/")}
liste = [{"n": n, "c": c} for n, c in sorted(pr.items(), key=lambda x: (-x[1], x[0])) if c >= 2][:20]
ecrire(os.path.join(dossier, "plus-cherches.json"), {"periode": "7 derniers jours", "maj": fin.strftime("%Y-%m-%dT%H:%MZ"), "prenoms": liste}, "prenoms")

# 2. Coulisses, depuis le lancement
tout = chemins(LANCEMENT)
pages = [h for h in tout if not h.get("event")]
ev = [h for h in tout if h.get("event")]
partages = sorted(((h["path"][8:], h["count"]) for h in ev if h["path"].startswith("partage/")), key=lambda x: -x[1])
# Clés d'événement : un prénom (fiche), « fait-<id> » (Saviez-vous que), « nuage » (constellation) ou « site ».
def type_partage(n):
    return "site" if n == "site" else "constellation" if n == "nuage" else "faits" if n.startswith("fait-") else "fiches"
SOURCES = {"": "Lien direct ou application", "(unknown)": "Lien direct ou application", "Slack Chat": "Slack", "www.facebook.com": "Facebook", "m.facebook.com": "Facebook",
           "l.facebook.com": "Facebook", "lm.facebook.com": "Facebook", "Facebook": "Facebook", "Google": "Google", "partage": "Liens partagés"}
# Sources et pays : pages seulement (sinon chaque recherche de prénom compterait comme une visite « sans source »).
# Au-delà de 300 pages, l'adresse deviendrait trop longue : on garde alors tous les chemins.
filtre = {"include_paths": ",".join(str(h["path_id"]) for h in pages)} if len(pages) <= 300 else {}
src = {}
for s in lire("toprefs", start=iso(LANCEMENT), end=iso(fin), limit="50", **filtre).get("stats", []):
    nom = SOURCES.get(s["name"], s["name"])
    if "petitnom.quebec" in nom or "github.io" in nom:
        continue  # navigation interne
    src[nom] = src.get(nom, 0) + s["count"]
pays = [(s["name"], s["count"]) for s in lire("locations", start=iso(LANCEMENT), end=iso(fin), limit="100", **filtre).get("stats", []) if s["name"] and s["name"] != "(unknown)"]
coulisses = {
    "maj": fin.strftime("%Y-%m-%dT%H:%MZ"), "depuis": LANCEMENT.strftime("%Y-%m-%d"),
    "visites": sum(h["count"] for h in pages),
    "recherches": sum(h["count"] for h in ev if h["path"].startswith("prenom/")),
    "partages": sum(c for _, c in partages),
    "plus_partages": [{"n": n, "c": c} for n, c in partages if type_partage(n) == "fiches" and c >= 2][:6],
    "partages_site": next((c for n, c in partages if n == "site"), 0),
    "partages_types": {k: sum(c for n, c in partages if type_partage(n) == k) for k in ("fiches", "faits", "constellation", "site")},
    "sources": [{"nom": n, "c": c} for n, c in sorted(src.items(), key=lambda x: -x[1]) if c >= 3][:7],
    "google": src.get("Google", 0),
    "pays": [{"nom": n, "c": c} for n, c in pays[:6]], "nb_pays": len(pays),
}
ecrire(os.path.join(dossier, "coulisses.json"), coulisses, None)
print(coulisses["visites"], "visites,", coulisses["partages"], "partages,", coulisses["nb_pays"], "pays")
