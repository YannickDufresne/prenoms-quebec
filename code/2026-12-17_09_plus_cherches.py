"""Palmarès « Les plus cherchés cette semaine » pour petitnom.quebec.

Lit les événements prenom/NOM de GoatCounter des 7 derniers jours et écrit plus-cherches.json
(prénoms cherchés au moins 2 fois, du plus au moins cherché). Roulé toutes les 6 heures par
.github/workflows/plus-cherches.yml. Le jeton GOATCOUNTER_TOKEN (lecture des statistiques seulement)
vit dans les secrets du dépôt GitHub, jamais dans le code.
"""
import datetime, json, os, sys, urllib.error, urllib.parse, urllib.request

JETON = os.environ.get("GOATCOUNTER_TOKEN")
if not JETON:
    sys.exit("GOATCOUNTER_TOKEN absent : rien à faire.")
API = "https://ydufresne.goatcounter.com/api/v0/stats/hits"
fin = datetime.datetime.now(datetime.timezone.utc).replace(minute=0, second=0, microsecond=0)
debut = fin - datetime.timedelta(days=7)

prenoms, vus = {}, []
for _ in range(20):  # pagination : 100 chemins à la fois
    params = {"start": debut.strftime("%Y-%m-%dT%H:%M:%SZ"), "end": fin.strftime("%Y-%m-%dT%H:%M:%SZ"), "limit": "100"}
    if vus:
        params["exclude_paths"] = ",".join(map(str, vus))
    req = urllib.request.Request(API + "?" + urllib.parse.urlencode(params),
                                 headers={"Authorization": "Bearer " + JETON, "Content-Type": "application/json", "User-Agent": "petitnom-palmares"})
    try:
        with urllib.request.urlopen(req, timeout=30) as r:
            d = json.load(r)
    except urllib.error.HTTPError as e:  # le message de GoatCounter, jamais le jeton
        sys.exit(f"GoatCounter {e.code} : {e.read().decode('utf-8', 'replace')[:300]} ({API}?{urllib.parse.urlencode(params)[:200]})")
    for h in d.get("hits", []):
        vus.append(h["path_id"])
        if h.get("event") and h["path"].startswith("prenom/"):
            prenoms[h["path"][len("prenom/"):]] = h["count"]
    if not d.get("more"):
        break

liste = [{"n": n, "c": c} for n, c in sorted(prenoms.items(), key=lambda x: (-x[1], x[0])) if c >= 2][:20]
sortie = {"periode": "7 derniers jours", "maj": fin.strftime("%Y-%m-%dT%H:%MZ"), "prenoms": liste}
fichier = sys.argv[1] if len(sys.argv) > 1 else "plus-cherches.json"
ancien = None
if os.path.exists(fichier):
    with open(fichier, encoding="utf-8") as f:
        ancien = json.load(f).get("prenoms")
if ancien != liste:  # on n'écrit (et ne commet) que si le palmarès a changé
    with open(fichier, "w", encoding="utf-8") as f:
        json.dump(sortie, f, ensure_ascii=False, indent=1)
print(len(liste), "prénoms :", ", ".join(x["n"] for x in liste[:8]))
