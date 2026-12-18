# Indicateur « Jeu de mots possible » : règle explicite, sans IA.
# On transcrit chaque prénom en API avec espeak-ng (voix française et voix anglaise),
# puis on le compare à un lexique de sacres, d'insultes et de mots vulgaires ou scatologiques.
#   fort     : prononciation identique à un mot du lexique (après simplification des voyelles)
#   possible : le prénom est le début du mot, ou le mot suivi d'un seul son (Calie pour « câlisse »,
#              Krissy pour « crisse »); mot d'au moins 4 sons, sacres et mots vulgaires seulement.
#              Une différence ailleurs dans le mot (Alice, Danny) ne déclenche rien : on n'y entend pas le mot.
# Chaque signalement garde le mot en cause, pour qu'on puisse le vérifier ou le contester.
# Les prénoms de moins de 3 lettres et les faux positifs revus à la main sont dans EXCEPTIONS.
# Usage : python3 code/2026-12-18_11_jeux_de_mots.py   (racine du projet)

import csv, re, subprocess, unicodedata, datetime, glob

# Lexique : (mot, langue, catégorie). Les catégories « insulte » à caractère haineux
# ne sont jamais affichées mot pour mot sur le site (champ « affiche »).
LEXIQUE = [
    # Sacres québécois et leurs variantes
    *[(m, "fr", "sacre") for m in [
        "câlisse", "câlice", "câline", "tabarnak", "tabarnac", "tabarnouche", "tabarouette", "hostie", "ostie",
        "estie", "crisse", "christ", "calvaire", "calvince", "ciboire", "cibole", "sacrament", "viarge",
        "torrieu", "baptême", "batince", "simonaque", "maudit", "mautadit", "bout d'viarge"]],
    # Vulgaire, corps, scatologie (français, québécois)
    *[(m, "fr", "vulgaire") for m in [
        "merde", "chier", "cul", "bite", "zizi", "nichon", "pipi", "caca", "prout", "crotte", "pisse",
        "fesse", "foufoune", "zézette", "quéquette", "pénis", "vagin", "anus", "téton", "plotte", "noune",
        "botche", "chnoute", "morve", "vomi", "pet", "pète", "pétasse", "pute", "putain", "salope", "guidoune",
        "fourrer", "zob", "teub", "chatte", "couille", "branleur", "suce", "suçon"]],
    # Insultes et moqueries courantes
    *[(m, "fr", "insulte") for m in [
        "con", "conne", "connard", "crétin", "débile", "niaiseux", "niaiseuse", "tarla", "épais", "cave",
        "idiot", "imbécile", "nounoune", "nouille", "bouffon", "cochon", "grosse vache", "poche", "pou",
        "morue", "taré", "nul", "nulle", "loser", "pouilleux", "teigne", "minable"]],
    *[(m, "fr", "injure haineuse") for m in ["fif", "tapette", "gouine", "nègre"]],
    # Anglais
    *[(m, "en", "vulgaire") for m in [
        "fanny", "dick", "willy", "wiener", "pussy", "cock", "ass", "butt", "booty", "poop", "pee", "fart",
        "puke", "randy", "horny", "slut", "whore", "hoe", "bitch", "cunt", "twat", "prick", "knob", "tit",
        "titty", "boob", "boobie", "bum", "booger", "turd", "piss", "shit", "crap", "fuck", "screw", "boner",
        "nipple", "anal", "kinky", "dildo", "condom", "loo", "potty", "toilet", "vomit"]],
    *[(m, "en", "insulte") for m in [
        "dork", "nerd", "loser", "dummy", "moron", "creep", "idiot", "stupid", "dumb", "jerk", "freak",
        "geek", "wimp", "sissy", "pig", "cow", "fatty", "lame", "weirdo", "sucker", "dope", "dumbo"]],
    *[(m, "en", "injure haineuse") for m in ["fag", "faggot", "dyke", "retard", "spaz"]],
]

# Associations établies qui ne passent pas par le son : le prénom lui-même renvoie à autre chose.
# Liste courte et volontairement prudente. On n'y met pas un prénom courant d'une communauté
# à cause d'une personne (Oussama), ni les simples homonymes de marques ou de personnages.
ASSOCIATIONS = {
    "KAREN": ("Karen", "en", "mème", "« Karen » est devenu, en anglais, un mème pour désigner une femme qui se plaint au gérant",
              "“Karen” has become an English-language meme for a woman who asks to speak to the manager"),
    "ISIS": ("ISIS", "en", "association", "sigle anglais de l'État islamique depuis 2014", "English acronym for the Islamic State since 2014"),
    "MARYJANE": ("Mary Jane", "en", "argot", "« Mary Jane » désigne le cannabis en argot anglais", "“Mary Jane” is English slang for cannabis"),
    "MARY-JANE": ("Mary Jane", "en", "argot", "« Mary Jane » désigne le cannabis en argot anglais", "“Mary Jane” is English slang for cannabis"),
    "MARIE JEANNE": ("Marie-Jeanne", "fr", "argot", "« marie-jeanne » désigne le cannabis en argot", "“marie-jeanne” is French slang for cannabis"),
    "MARIE-JEANNE": ("Marie-Jeanne", "fr", "argot", "« marie-jeanne » désigne le cannabis en argot", "“marie-jeanne” is French slang for cannabis"),
    "LOLITA": ("Lolita", "fr", "association", "évoque le roman de Nabokov et une image sexualisée de jeune fille",
               "evokes Nabokov's novel and a sexualized image of a young girl"),
}

# Faux positifs revus à la main (prénom, mot) : le son est proche, mais personne ne fait le rapprochement.
EXCEPTIONS = {("AINA", "anal"), ("CALVIN", "calvince"), ("KALVIN", "calvince"), ("KALINA", "câline"), ("KALYNA", "câline"),
              ("MEIR", "merde"), ("PARIS", "potty"), ("SIMONA", "simonaque"), ("WILL", "willy"), ("LOU", "loo"),
              ("BOBBY", "boobie"), ("BOBY", "boobie"), ("PENNY", "pénis"), ("CARLY", "câlisse"), ("KARLY", "câlisse"),
              *[(p, "christ") for p in ["CHRISTOS", "KRISTIN", "KRISTA", "KRISTY", "CHRISTIE", "KRYSTELE", "KRISTIE"]]}

def ipa(texte, voix):
    sortie = subprocess.run(["espeak-ng", "-v", voix, "-q", "--ipa", texte], capture_output=True, text=True).stdout
    return re.sub(r"\([a-z-]+\)", "", sortie).strip()   # espeak signale les changements de langue : (en), (fr)

SIMPLE = str.maketrans({"ɑ": "a", "æ": "a", "ɐ": "a", "ʌ": "a", "ɛ": "e", "ɔ": "o", "ɒ": "o", "ə": "e",
                        "œ": "e", "ø": "e", "ɪ": "i", "ʏ": "y", "ʊ": "u", "ɹ": "r", "ʁ": "r", "ɾ": "r", "ɡ": "g", "ᵻ": "i"})

def sons(t):
    """Liste de sons simplifiés : sans accent tonique, longueur, syllabation ni espaces."""
    t = re.sub(r"[ˈˌːˑ.\-‿ ']", "", t)
    t = unicodedata.normalize("NFD", t.translate(SIMPLE))
    out = []
    for c in t:
        if unicodedata.combining(c) and out:
            out[-1] += c          # voyelle nasale, etc. : un seul son
        else:
            out.append(c)
    return out

def graphie(t):
    """Orthographe simplifiée : sans accents ni lettres doublées, finale -ie/-ey/-i ramenée à -y (Fany = Fanny = Fannie)."""
    t = "".join(c for c in unicodedata.normalize("NFD", t.lower()) if c.isalpha())
    t = re.sub(r"(.)\1+", r"\1", t)
    return re.sub(r"(ie|ey|i)$", "y", t)

def main():
    lex = [(m, l, c, sons(ipa(m, "fr-fr" if l == "fr" else "en-us"))) for m, l, c in LEXIQUE]
    par_graphie = {graphie(m): (m, l, c) for m, l, c in LEXIQUE if len(graphie(m)) >= 4}
    fichier = sorted(glob.glob("donnees/*_prenoms_enrichis.csv"))[-1]
    prenoms = [r["prenom"] for r in csv.DictReader(open(fichier, encoding="utf-8"))]
    lignes = []
    for p in prenoms:
        if len(p) < 3:
            continue
        nom = p.capitalize()
        voix = {"fr": sons(ipa(nom, "fr-fr")), "en": sons(ipa(nom, "en-us"))}
        meilleur = None
        for m, l, c, w in lex:
            n = voix[l]
            if n == w or (voix["fr"] == w and c == "vulgaire" and len(w) >= 4):   # mot anglais lu à la française (Fanie)
                niveau = "fort"
            elif c in ("sacre", "vulgaire") and len(w) >= 4 and len(n) >= 3 and abs(len(n) - len(w)) == 1 \
                    and (w[:len(n)] == n or n[:len(w)] == w):
                niveau = "possible"
            else:
                niveau = None
            if niveau and (meilleur is None or (niveau == "fort") > (meilleur[0] == "fort")):
                meilleur = (niveau, m, l, c)
        if meilleur is None or meilleur[0] != "fort":
            g = par_graphie.get(graphie(nom))
            if g:   # même mot à l'orthographe près (Fany pour « fanny »)
                meilleur = ("fort", *g)
        if p in ASSOCIATIONS:
            m, l, c, raison, raison_en = ASSOCIATIONS[p]
            lignes.append({"prenom": p, "niveau": "fort", "mot": m, "langue": l, "categorie": c, "affiche": m,
                           "raison": raison, "raison_en": raison_en, "api_prenom": ""})
        elif meilleur and (p, meilleur[1]) not in EXCEPTIONS:
            niveau, m, l, c = meilleur
            lignes.append({"prenom": p, "niveau": niveau, "mot": m, "langue": l, "categorie": c,
                           "affiche": "" if c == "injure haineuse" else m, "raison": "", "raison_en": "",
                           "api_prenom": "".join(voix[l])})
    jour = datetime.date.today().isoformat()
    sortie = f"donnees/{jour}_jeux_de_mots.csv"
    with open(sortie, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=list(lignes[0].keys()))
        w.writeheader(); w.writerows(lignes)
    print(sortie, len(lignes), "signalements;", sum(l["niveau"] == "fort" for l in lignes), "forts")

if __name__ == "__main__":
    main()
