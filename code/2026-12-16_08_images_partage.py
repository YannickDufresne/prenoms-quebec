"""08. Une image de partage par prénom (site/prenom/<prénom>/apercu.png, 1200 x 630).

C'est l'image qui s'affiche quand on partage la page d'un prénom (Slack, Messages, Facebook, LinkedIn) :
le prénom en grand, ses chiffres clés et sa courbe 1980-2025, sur le fond de son genre (rose, bleu ou jaune).
À rouler après les scripts 03 et 07. Lit les données du site construit (site/index.html).

Exige Python 3 avec Playwright et Pillow :
    pip install playwright pillow && python -m playwright install chromium
Usage : python code/2026-12-16_08_images_partage.py [dossier du projet]
Environ 15 minutes pour 5548 prénoms; ~25 Ko par image (palette réduite à 96 couleurs).
"""
import json, re, sys, time
from pathlib import Path
from playwright.sync_api import sync_playwright
from PIL import Image

RACINE = Path(sys.argv[1] if len(sys.argv) > 1 else Path(__file__).resolve().parent.parent)
html = (RACINE / "site/index.html").read_text(encoding="utf-8")
debut = html.index("const DONNEES = ") + len("const DONNEES = ")
D = json.loads(html[debut:html.index(";\n", debut)])
AN = D["meta"]["annees"]

def slug(n):  # même règle que le script 07 et le site
    return re.sub(r"[^a-z0-9]+", "-", n.lower()).strip("-")

groupes = {}
for p in D["p"]:
    groupes.setdefault(slug(p["n"]), []).append(p)

def carte(lignes, sexe=None):
    """sexe = "F" ou "M" : version par sexe d'un prénom mixte (dossier filles/ ou garcons/)."""
    if sexe:
        lignes = [x for x in lignes if x["s"] == sexe]
    tt = sum(x["t"] for x in lignes)
    p = max(lignes, key=lambda x: x["t"])
    e = D["e"].get(p["n"], {})
    nom = e.get("graphie_usuelle") or p["n"].title()
    g = sexe or ("E" if p["pf"] is not None and .2 <= p["pf"] <= .8 else p["s"])
    series = []
    for s in ("F", "M"):  # deux graphies du même sexe (Charles-Alexandre, Charles Alexandre) : additionnées
        L = [x for x in lignes if x["s"] == s]
        if not L or sum(x["t"] for x in L) < .05 * tt:
            continue
        y = []
        for i in range(len(AN)):
            v = [x["y"][i] for x in L if x["y"][i] is not None]
            y.append(sum(v) if v else 2.5)  # année masquée « <5 » : 2,5, comme sur le site
        series.append({"s": s, "y": y})
    d = sum(x["d"] or 0 for x in lignes if x["s"] == p["s"])
    genre = {"E": "Prénom épicène", "F": "Prénom de fille", "M": "Prénom de garçon"}[g] + " au Québec"
    if sexe:
        genre = {"F": "Prénom de fille, aussi donné aux garçons", "M": "Prénom de garçon, aussi donné aux filles"}[sexe]
    return {"nom": nom, "g": g, "genre": genre, "unite": {"F": "filles", "M": "garçons"}.get(sexe, "bébés"),
            "tt": tt, "dtxt": str(d) if d else "&lt; 5", "der": AN[-1], "series": series}

GABARIT = r"""<!DOCTYPE html><html><head><meta charset="utf-8">
<link href="https://fonts.googleapis.com/css2?family=Nunito:wght@400;700&family=Zen+Maru+Gothic:wght@500&display=block" rel="stylesheet">
<style>
html,body{margin:0}
.c{width:1200px;height:630px;box-sizing:border-box;position:relative;overflow:hidden;font-family:Nunito,sans-serif;color:#3a3640;padding:56px 72px}
.marque{font-family:"Zen Maru Gothic",sans-serif;font-size:28px}
h1{font-family:"Zen Maru Gothic",sans-serif;font-weight:500;margin:22px 0 0;line-height:1;letter-spacing:-1px;white-space:nowrap}
.g{font-size:30px;margin:14px 0 0}
.chiffres{display:flex;gap:16px;margin-top:26px}
.chiffres div{background:#fffaf7;border-radius:22px;padding:14px 22px}
.chiffres b{display:block;font-family:"Zen Maru Gothic",sans-serif;font-weight:500;font-size:40px;line-height:1.1}
.chiffres span{font-size:20px;color:#6d6670}
svg.courbe{position:absolute;right:56px;bottom:84px;width:500px;height:300px}
.url{position:absolute;left:72px;bottom:44px;background:#3a3640;color:#fffaf7;border-radius:999px;padding:10px 24px;font-size:24px;font-weight:700}
.leg{position:absolute;right:60px;bottom:44px;font-size:20px;color:#6d6670}
svg.lapin{position:absolute;right:64px;top:-8px;width:120px}
</style></head><body><div class="c" id="c"></div><script>
const lapin=`<svg class="lapin" viewBox="0 0 160 130"><g fill="#fff" stroke="#3a3640" stroke-width="2.4" stroke-linecap="round" stroke-linejoin="round"><path d="M56 70 C44 40 42 12 54 8 C66 4 72 36 70 66"/><path d="M100 66 C100 36 108 6 120 10 C132 14 124 44 110 72"/><path d="M24 152 C24 98 50 64 82 64 C114 64 140 98 140 152"/></g><path d="M56 58 C51 40 51 20 56 16 C61 13 64 34 63 56" fill="#f6b8c8"/><path d="M106 56 C107 36 112 18 117 19 C122 21 117 42 111 60" fill="#f6b8c8"/><circle cx="66" cy="104" r="3.6" fill="#3a3640"/><circle cx="98" cy="104" r="3.6" fill="#3a3640"/><ellipse cx="56" cy="116" rx="8" ry="4.5" fill="#f6b8c8"/><ellipse cx="108" cy="116" rx="8" ry="4.5" fill="#f6b8c8"/><path d="M77 112 Q82 117 87 112" fill="none" stroke="#3a3640" stroke-width="2.2" stroke-linecap="round"/></svg>`;
const nb=x=>x>=10000?x.toLocaleString("fr-CA"):String(x);
function rendre(d){
  const W=500,H=300,A0=1980,A1=d.der;let ym=5;d.series.forEach(s=>s.y.forEach(v=>{if(v>ym)ym=v}));
  const X=a=>(a-A0)/(A1-A0)*W,Y=v=>H-10-v/ym*(H-40);
  let svg=`<svg class="courbe" viewBox="0 0 ${W} ${H}"><line x1="0" y1="${H-10}" x2="${W}" y2="${H-10}" stroke="#3a3640" stroke-opacity=".15" stroke-width="2"/>`;
  d.series.forEach(s=>{const c=s.s==="F"?"#d0567f":"#3b78bd",pts=s.y.map((v,i)=>`${X(A0+i).toFixed(1)},${Y(v).toFixed(1)}`).join(" ");
    svg+=`<polygon fill="${c}" fill-opacity=".12" points="0,${H-10} ${pts} ${W},${H-10}"/><polyline fill="none" stroke="${c}" stroke-width="5" stroke-linejoin="round" stroke-linecap="round" points="${pts}"/>`;});
  svg+="</svg>";
  const taille=Math.min(150,Math.floor(1000/Math.max(4,d.nom.length*.62))),c=document.getElementById("c");
  c.style.background={F:"#fbe3e9",M:"#e1eefa",E:"#fbf1d0"}[d.g];
  c.innerHTML=`<div class="marque">Petit nom</div>${lapin}<h1 style="font-size:${taille}px">${d.nom}</h1><div class="g">${d.genre}</div>
    <div class="chiffres"><div><b>${nb(d.tt)}</b><span>${d.unite} depuis 1980</span></div><div><b>${d.dtxt}</b><span>en ${d.der}</span></div></div>
    ${svg}<div class="url">petitnom.quebec</div><div class="leg">Naissances par année, 1980 à ${d.der}</div>`;}
</script></body></html>"""

dossiers = sorted(p.name for p in (RACINE / "site/prenom").iterdir() if p.is_dir())
SEULS = set(sys.argv[2].split(",")) if len(sys.argv) > 2 else None  # optionnel : ne refaire que ces prénoms
gab = RACINE / "site/prenom/_gabarit_apercu.html"
gab.write_text(GABARIT, encoding="utf-8")
t0 = time.time()
try:
    with sync_playwright() as pw:
        nav = pw.chromium.launch()
        page = nav.new_page(viewport={"width": 1200, "height": 630})
        page.goto(gab.as_uri()); page.evaluate("document.fonts.ready")
        for i, sl in enumerate(dossiers, 1):
            if sl not in groupes or (SEULS and sl not in SEULS):
                continue
            versions = [(None, RACINE / "site/prenom" / sl)]
            versions += [(sx, RACINE / "site/prenom" / sl / doss) for sx, doss in (("F", "filles"), ("M", "garcons"))
                         if (RACINE / "site/prenom" / sl / doss).is_dir()]
            for sx, dossier in versions:
                page.evaluate("d => rendre(d)", carte(groupes[sl], sx))
                f = dossier / "apercu.png"
                page.screenshot(path=str(f))
                Image.open(f).convert("RGB").quantize(colors=96, method=Image.Quantize.MEDIANCUT).save(f)
            if i % 500 == 0:
                print(f"{i}/{len(dossiers)} ({time.time() - t0:.0f} s)", flush=True)
        nav.close()
finally:
    gab.unlink(missing_ok=True)
print(f"Images de partage : {len(dossiers)} en {time.time() - t0:.0f} s")
