# Pistes d'inspiration, sans IA : un pic de naissances qui suit la mort d'une personne connue du même prénom.
# Pour chaque entrée prénom + sexe et chaque personne retenue par le script 12 (Wikidata) morte entre 1981 et 2023,
# on compare les naissances des deux années qui suivent le décès (D+1, D+2) à ce qu'on attendait : le plus grand de la moyenne
# des trois années d'avant et du prolongement de la tendance des cinq années d'avant (droite des moindres carrés), pour ne pas
# confondre un prénom qui montait déjà avec un effet du décès. Piste retenue si les naissances font au moins 1,8 fois l'attendu
# et le dépassent d'au moins 8 bébés par an. Personnes considérées : nées au Québec, ou très connues (40 Wikipédias ou plus). Ce n'est qu'une coïncidence
# de dates : chaque piste est relue et sourcée avant d'être ajoutée aux inspirations du site.
# Usage : python3 code/2026-12-21_13_pistes_inspiration.py  ->  donnees/2026-12-21_pistes_inspiration.csv
import csv, json, os
RAC = os.environ.get("RACINE_BABYNAMES", os.getcwd())
N = {}
for r in csv.DictReader(open(f"{RAC}/donnees/2026-12-10_prenoms_long.csv")):
    N[(r["prenom"], r["sexe"], int(r["annee"]))] = 0 if r["n"] in ("NA", "") else int(r["n"])
C = json.load(open(f"{RAC}/donnees/2026-12-21_celebrites.json"))
out = []
for k, pers in C.items():
    p, s = k.split("|")
    for x in pers:
        D = x.get("deces")
        if not D or not (1981 <= D <= 2023): continue
        if not (x.get("qc") or x.get("n", 0) >= 40): continue
        av = sum(N.get((p, s, a), 0) for a in (D - 3, D - 2, D - 1)) / 3
        xs = list(range(D - 5, D)); ys = [N.get((p, s, a), 0) for a in xs]
        mx, my = sum(xs) / 5, sum(ys) / 5
        pente = sum((a - mx) * (b - my) for a, b in zip(xs, ys)) / sum((a - mx) ** 2 for a in xs)
        attendu = max(av, my + pente * (D + 1.5 - mx))
        ap = sum(N.get((p, s, a), 0) for a in (D + 1, D + 2)) / 2
        if ap >= 1.8 * attendu and ap - attendu >= 8:
            out.append({"prenom": p, "sexe": s, "personne": x.get("nom") or x.get("nomen"), "deces": D, "quebec": "oui" if x.get("qc") else "",
                        "attendu": round(attendu, 1), "apres": round(ap, 1), "ratio": round(ap / max(attendu, 0.5), 1), "description": x.get("dfr") or x.get("den") or "",
                        "wikipedia": x.get("fr") or x.get("en") or ""})
out.sort(key=lambda r: -r["ratio"])
f = f"{RAC}/donnees/2026-12-21_pistes_inspiration.csv"
with open(f, "w", newline="") as o:
    w = csv.DictWriter(o, fieldnames=list(out[0].keys()) if out else ["prenom"]); w.writeheader(); w.writerows(out)
print(len(out), "pistes ->", f)
