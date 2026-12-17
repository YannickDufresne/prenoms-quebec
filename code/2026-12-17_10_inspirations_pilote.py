"""Inspirations probables des parents : pilote du 17 décembre 2026 (30 pics de prénoms).

Les références et leurs dates viennent d'une recherche documentaire sourcée (dates de diffusion au Québec
quand elles ont été trouvées). Le verdict suit le test de Lieberson (2000) : A = le prénom décolle juste après
la référence; B = la montée avait commencé avant. Les pics sans piste solide sont listés à part.
Sorties : donnees/AAAA-MM-JJ_inspirations.json (lu par le script 03 et le script 07)
          donnees/AAAA-MM-JJ_inspirations_pilote_brut.json (chiffres autour de chaque référence, pour relecture)
Rapport de relecture : 2026-12-17_inspirations_pilote.md (et .pdf).
"""
import datetime, json, os
import numpy as np, pandas as pd

RACINE = os.environ.get("RACINE_BABYNAMES", ".")
L = pd.read_csv(os.path.join(RACINE, "donnees/2026-12-10_prenoms_long.csv"))
L["v"] = np.where(L.masque, 2.5, L.n.fillna(0))

# (id, graphies, sexe, année de la référence, référence, date au Québec, type, sources)
# (id, graphies, sexe, annee_ref, annee_pic_attendue, reference, date_qc, type, sources)
ENTREES = [
 ("karianne", ["KARIANNE","KARIANE"], "F", 1990, "La chanson « Karianne » de Marc Gabriel, 2e au palmarès québécois", "1990", "chanson", ["https://www.philouzone.com/post/palmar%C3%A8s-qu%C3%A9b%C3%A9cois-de-1990-atteint-2-%C3%A0-4-vol-02-vid%C3%A9oclips-des-chansons-les-plus-populaires","https://www.deezer.com/fr/artist/5328259"]),
 ("meggie84", ["MEGGIE","MEGGY"], "F", 1983, "Meggie Cleary, héroïne de la minisérie Les oiseaux se cachent pour mourir (The Thorn Birds)", "ABC, mars 1983; date de diffusion en français au Québec non trouvée", "série", ["https://www.wikiwand.com/en/articles/The_Thorn_Birds_(miniseries)","https://www.allocine.fr/series/ficheserie-864/casting/saison-2705/"]),
 ("meggie04", ["MEGGIE","MEGGY"], "F", 2004, "Meggie Lagacé, finaliste de Star Académie 2004", "TVA, hiver 2004", "téléréalité", ["https://www.lapresse.ca/arts/television/201304/22/01-4643193-participants-des-telerealites-que-sont-ils-devenus.php","https://fr.wikipedia.org/wiki/Star_Acad%C3%A9mie"]),
 ("noelie", ["NOELIE","NOELY"], "F", 2018, "Noélie St-Hilaire (Catherine St-Laurent) dans District 31", "Radio-Canada, saison 3 (2018)", "série", ["https://www.narcity.com/fr/prnoms-populaires-qubec-noelie","https://pro.imdb.com/title/tt9395012/airdates"]),
 ("mariemai", ["MARIE-MAI","MARIE MAI"], "F", 2003, "Marie-Mai à Star Académie 2003", "TVA, hiver 2003", "téléréalité", ["https://www.narcity.com/fr/prenoms-devenus-populaires-quebec-apres-un-phenomene-marquant"]),
 ("wilfred", ["WILFRED"], "M", 2003, "Wilfred Le Bouthillier, gagnant de Star Académie 2003", "TVA, hiver 2003", "téléréalité", ["https://www.narcity.com/fr/prenoms-devenus-populaires-quebec-apres-un-phenomene-marquant"]),
 ("maritza", ["MARITZA"], "F", 2003, "Maritza Bossé-Pelchat, académicienne de Star Académie 2003", "TVA, hiver 2003", "téléréalité", ["https://m.imdb.com/title/tt0412235/fullcredits/cast"]),
 ("emily", ["EMILY"], "F", 2003, "Émily Bégin, académicienne de Star Académie 2003", "TVA, hiver 2003", "téléréalité", ["https://m.imdb.com/title/tt0412235/fullcredits/cast"]),
 ("laurianne", ["LAURIANNE"], "F", 1984, "Laurianne Bernier, héroïne du téléroman Entre chien et loup", "TVA, dès le 17 septembre 1984", "série", ["https://quijouequi.com/oeuvre/103/entre-chien-et-loup"]),
 ("bobby", ["BOBBY","BOBY"], "M", 1984, "Bobby Ewing dans Dallas", "Radio-Canada, dès le 25 septembre 1984", "série", ["https://fr.wikipedia.org/wiki/Dallas_(s%C3%A9rie_t%C3%A9l%C3%A9vis%C3%A9e,_1978)"]),
 ("pamela", ["PAMELA"], "F", 1984, "Pamela Ewing dans Dallas", "Radio-Canada, dès le 25 septembre 1984", "série", ["https://fr.wikipedia.org/wiki/Dallas_(s%C3%A9rie_t%C3%A9l%C3%A9vis%C3%A9e,_1978)"]),
 ("krystel", ["KRYSTEL","KRISTEL","KRYSTELLE","CHRISTEL","CHRISTELLE"], "F", 1984, "Krystle Carrington dans Dynastie", "TVA (saison 3 dès septembre 1985; date des premières saisons non trouvée)", "série", ["https://fr.wikipedia.org/wiki/Saison_3_de_Dynastie_(1981)"]),
 ("joanie", ["JOANIE","JOHANNIE","JOANNY","JOHANNY","JOANNIE","JOHANIE","JOANY"], "F", 1982, "Joanie Cunningham, de Happy Days à sa propre série Joanie Loves Chachi", "ABC, 23 mars 1982; diffusion québécoise non vérifiée", "série", ["https://en.wikipedia.org/wiki/Joanie_Loves_Chachi"]),
 ("kelly", ["KELLY","KELLIE"], "F", 1990, "Kelly Taylor dans Beverly Hills 90210", "Fox, octobre 1990; en français sur TVA seulement dès le 1er septembre 1994", "série", ["https://fr.wikipedia.org/wiki/Beverly_Hills_90210"]),
 ("dylan", ["DYLAN","DYLANN","DYLANE"], "M", 1990, "Dylan McKay dans Beverly Hills 90210", "Fox, octobre 1990; en français sur TVA seulement dès le 1er septembre 1994", "série", ["https://fr.wikipedia.org/wiki/Beverly_Hills_90210"]),
 ("brandon", ["BRANDON"], "M", 1990, "Brandon Walsh dans Beverly Hills 90210", "Fox, octobre 1990; en français sur TVA seulement dès le 1er septembre 1994", "série", ["https://fr.wikipedia.org/wiki/Beverly_Hills_90210"]),
 ("tristan", ["TRISTAN","TRYSTAN"], "M", 1995, "Tristan Ludlow (Brad Pitt) dans Légendes d'automne", "en salles en 1995 (France : 5 avril 1995; date québécoise non trouvée)", "film", ["https://www.allocine.fr/film/fichefilm_gen_cfilm=12076.html"]),
 ("selena", ["SELENA"], "F", 1997, "Le film Selena (Jennifer Lopez), sur la chanteuse tejana morte en 1995", "États-Unis, 21 mars 1997", "film", ["https://en.wikipedia.com/wiki/Selena_(film)"]),
 ("edward", ["EDWARD"], "M", 2008, "Edward Cullen dans Twilight : La fascination", "Québec, 20 novembre 2008", "film", ["https://actualitte.com/article/91851/adaptation/twilight-le-film-sort-au-quebec-une-journee-avant-la-date-officielle"]),
 ("elsa", ["ELSA","HELSA"], "F", 2013, "Elsa dans La Reine des neiges", "novembre 2013", "film", ["https://www.narcity.com/fr/prenoms-devenus-populaires-quebec-apres-phenomene-marquant-2026"]),
 ("tiffany", ["TIFFANY"], "F", 1987, "La chanteuse Tiffany, no 1 avec « I Think We're Alone Now »", "palmarès américain, novembre 1987", "chanson", ["https://stereogum.com/2121697/the-number-ones-tiffanys-i-think-were-alone-now/columns/the-number-ones"]),
 ("arielle", ["ARIELLE","ARIEL","ARYELLE","ARYEL"], "F", 1989, "Ariel dans La petite sirène de Disney", "États-Unis, 17 novembre 1989", "film", ["https://d23.com/a-to-z/little-mermaid-the-film/"]),
 ("lorie", ["LORIE","LORY","LORI"], "F", 2001, "La chanteuse française Lorie (« Près de moi », « Je serai ta meilleure amie »)", "2001", "chanson", ["https://www.narcity.com/fr/la-chanteuse-lorie-pester-voici-ce-quelle-est-devenue","https://en.wikipedia.org/wiki/Lorie_(singer)"]),
 ("adamo", ["ADAMO"], "M", 2017, "Adamo Marinacci, gagnant d'Occupation Double Bali", "Noovo, décembre 2017", "téléréalité", ["https://www.narcity.com/fr/prenoms-devenus-populaires-quebec-apres-un-phenomene-marquant"]),
 ("cole", ["COLE"], "M", 2021, "Cole Caufield, attaquant du Canadien", "premier match en avril 2021, puis la course aux séries de 2021", "sport", ["https://www.narcity.com/fr/prenoms-devenus-populaires-quebec-apres-phenomene-marquant-2026","https://www.nhl.com/news/montreal-canadiens-cole-caufield-to-play-in-game-3-324961592"]),
 ("billie", ["BILLIE"], "F", 2019, "Billie Eilish, premier album et « Bad Guy »", "29 mars 2019", "chanson", ["https://en.wikipedia.org/wiki/Bad_Guy_(Billie_Eilish_song)"]),
 ("jordan", ["JORDAN"], "M", 1989, "Jordan Knight des New Kids on the Block, au sommet en 1989", "1989 (phénomène américain; écho québécois non vérifié)", "chanson", ["https://encyclopedia.com/education/news-wires-white-papers-and-books/new-kids-block"]),
 ("roxanne", ["ROXANNE","ROXANE"], "F", 1990, "Roxane dans Cyrano de Bergerac (Depardieu)", "France, 28 mars 1990; date québécoise non trouvée", "film", ["https://www.unifrance.org/film/8478/cyrano-de-bergerac"]),
 ("zachary", ["ZACHARY","ZACKARY","ZAKARY","ZACHARIE"], "M", 1997, "Zachary Richard, double platine avec Cap Enragé, Félix en 1997 et 1999", "1996 à 2000", "chanson", ["https://wikipedia.com/wiki/Zachary_Richard"]),
 ("mathis", ["MATHIS","MATHYS","MATYS","MATISSE","MATIS","MATTIS"], "M", 2001, "Aucune référence précise retenue : montée déjà en cours, mode parallèle en France", "", "mode", ["https://www.geneanet.org/prenom/Mathis"]),
]

# id : [verdict, étiquette FR, étiquette EN, texte FR, texte EN, nom de la source]
TEXTES = {
 "karianne": [
  "A",
  "Karianne",
  "Karianne",
  "la chanson « Karianne » de Marc Gabriel, 2e au palmarès québécois en 1990",
  "the song \"Karianne\" by Marc Gabriel, no. 2 on the Quebec charts in 1990",
  "Palmarès québécois 1990"
 ],
 "laurianne": [
  "A",
  "Entre chien et loup",
  "Entre chien et loup",
  "Laurianne Bernier, héroïne du téléroman Entre chien et loup (TVA, dès septembre 1984)",
  "Laurianne Bernier, heroine of the TVA soap Entre chien et loup (from September 1984)",
  "Qui joue qui"
 ],
 "bobby": [
  "A",
  "Dallas",
  "Dallas",
  "Bobby Ewing dans Dallas, arrivé en français à Radio-Canada en septembre 1984",
  "Bobby Ewing in Dallas, which arrived in French on Radio-Canada in September 1984",
  "Wikipédia"
 ],
 "meggie84": [
  "A",
  "Les oiseaux…",
  "The Thorn Birds",
  "Meggie Cleary, héroïne de la minisérie Les oiseaux se cachent pour mourir (1983)",
  "Meggie Cleary, heroine of the miniseries The Thorn Birds (1983)",
  "Wikipédia"
 ],
 "meggie04": [
  "A",
  "Star Académie",
  "Star Académie",
  "Meggie Lagacé, finaliste de Star Académie en 2004",
  "Meggie Lagacé, a Star Académie finalist in 2004",
  "La Presse"
 ],
 "joanie": [
  "A",
  "Happy Days",
  "Happy Days",
  "Joanie Cunningham, de Happy Days à sa propre série Joanie Loves Chachi (1982)",
  "Joanie Cunningham, from Happy Days to her own spin-off, Joanie Loves Chachi (1982)",
  "Wikipedia"
 ],
 "mariemai": [
  "A",
  "Star Académie",
  "Star Académie",
  "Marie-Mai, révélée par Star Académie à l'hiver 2003",
  "Marie-Mai, discovered on Star Académie in winter 2003",
  "Narcity"
 ],
 "maritza": [
  "A",
  "Star Académie",
  "Star Académie",
  "Maritza Bossé-Pelchat, académicienne de Star Académie 2003",
  "Maritza Bossé-Pelchat, a Star Académie 2003 contestant",
  "IMDb"
 ],
 "wilfred": [
  "A",
  "Star Académie",
  "Star Académie",
  "Wilfred Le Bouthillier, gagnant de Star Académie 2003",
  "Wilfred Le Bouthillier, winner of Star Académie 2003",
  "Narcity"
 ],
 "emily": [
  "A",
  "Star Académie",
  "Star Académie",
  "Émily Bégin, académicienne de Star Académie 2003",
  "Émily Bégin, a Star Académie 2003 contestant",
  "IMDb"
 ],
 "noelie": [
  "A",
  "District 31",
  "District 31",
  "Noélie St-Hilaire (Catherine St-Laurent), arrivée dans District 31 en 2018",
  "Noélie St-Hilaire (Catherine St-Laurent), who joined District 31 in 2018",
  "Narcity"
 ],
 "adamo": [
  "A",
  "OD Bali",
  "OD Bali",
  "Adamo Marinacci, gagnant d'Occupation Double Bali (décembre 2017)",
  "Adamo Marinacci, winner of Occupation Double Bali (December 2017)",
  "Narcity"
 ],
 "cole": [
  "A",
  "Caufield",
  "Caufield",
  "Cole Caufield, attaquant du Canadien depuis 2021",
  "Cole Caufield, a Canadiens forward since 2021",
  "Narcity"
 ],
 "tiffany": [
  "A",
  "Tiffany",
  "Tiffany",
  "la chanteuse Tiffany, no 1 en novembre 1987 avec « I Think We're Alone Now »",
  "the singer Tiffany, no. 1 in November 1987 with \"I Think We're Alone Now\"",
  "Stereogum"
 ],
 "jordan": [
  "A",
  "New Kids",
  "New Kids",
  "Jordan Knight, chanteur des New Kids on the Block, au sommet en 1989",
  "Jordan Knight, lead singer of New Kids on the Block, at their peak in 1989",
  "Encyclopedia.com"
 ],
 "arielle": [
  "A",
  "La petite sirène",
  "The Little Mermaid",
  "Ariel, héroïne de La petite sirène de Disney (novembre 1989)",
  "Ariel, heroine of Disney's The Little Mermaid (November 1989)",
  "D23"
 ],
 "tristan": [
  "A",
  "Légendes d'automne",
  "Legends of the Fall",
  "Tristan (Brad Pitt) dans le film Légendes d'automne (1995)",
  "Tristan (Brad Pitt) in the film Legends of the Fall (1995)",
  "AlloCiné"
 ],
 "selena": [
  "A",
  "Selena",
  "Selena",
  "le film Selena (1997), sur la chanteuse tejana morte en 1995",
  "the film Selena (1997), about the Tejano singer who died in 1995",
  "Wikipedia"
 ],
 "lorie": [
  "A",
  "Lorie",
  "Lorie",
  "la chanteuse française Lorie (« Près de moi », 2001)",
  "the French singer Lorie (\"Près de moi\", 2001)",
  "Narcity"
 ],
 "edward": [
  "A",
  "Twilight",
  "Twilight",
  "Edward Cullen dans Twilight, sorti au Québec le 20 novembre 2008",
  "Edward Cullen in Twilight, released in Quebec on November 20, 2008",
  "ActuaLitté"
 ],
 "elsa": [
  "A",
  "Reine des neiges",
  "Frozen",
  "Elsa dans La Reine des neiges (novembre 2013)",
  "Elsa in Frozen (November 2013)",
  "Narcity"
 ],
 "kelly": [
  "B",
  "90210",
  "90210",
  "Kelly dans Beverly Hills 90210 (1990), arrivée en français sur TVA seulement en 1994",
  "Kelly in Beverly Hills, 90210 (1990), which only aired in French on TVA from 1994",
  "Wikipédia"
 ],
 "dylan": [
  "B",
  "90210",
  "90210",
  "Dylan dans Beverly Hills 90210 (1990), arrivée en français sur TVA seulement en 1994",
  "Dylan in Beverly Hills, 90210 (1990), which only aired in French on TVA from 1994",
  "Wikipédia"
 ],
 "brandon": [
  "B",
  "90210",
  "90210",
  "Brandon dans Beverly Hills 90210 (1990), arrivée en français sur TVA seulement en 1994",
  "Brandon in Beverly Hills, 90210 (1990), which only aired in French on TVA from 1994",
  "Wikipédia"
 ],
 "pamela": [
  "B",
  "Dallas",
  "Dallas",
  "Pamela Ewing dans Dallas, arrivé en français à Radio-Canada en septembre 1984",
  "Pamela Ewing in Dallas, which arrived in French on Radio-Canada in September 1984",
  "Wikipédia"
 ],
 "krystel": [
  "B",
  "Dynastie",
  "Dynasty",
  "Krystle Carrington dans Dynastie (1981, puis en français sur TVA)",
  "Krystle Carrington in Dynasty (1981, later in French on TVA)",
  "Wikipédia"
 ],
 "roxanne": [
  "B",
  "Cyrano",
  "Cyrano",
  "Roxane dans Cyrano de Bergerac, avec Gérard Depardieu (1990)",
  "Roxane in Cyrano de Bergerac, starring Gérard Depardieu (1990)",
  "Unifrance"
 ],
 "billie": [
  "B",
  "Billie Eilish",
  "Billie Eilish",
  "Billie Eilish, dont le premier album sort en mars 2019",
  "Billie Eilish, whose first album came out in March 2019",
  "Wikipedia"
 ],
 "zachary": [
  "B",
  "Zachary Richard",
  "Zachary Richard",
  "Zachary Richard, double platine au Canada avec Cap Enragé (1996)",
  "Zachary Richard, double platinum in Canada with Cap Enragé (1996)",
  "Wikipedia"
 ],
 "mathis": [
  "B",
  None,
  None,
  "aucune référence précise; le prénom était aussi à la mode en France à la même époque",
  "no specific reference; the name was also fashionable in France at the same time",
  "Geneanet"
 ]
}

# Pics sans référence solide : (graphies, sexe, années)
INEXPLIQUES = [[["FREDERIQUE", "FREDERIK", "FREDERICK", "FREDERICKE"], "F", [1991]], [["CASSANDRA", "KASSANDRA", "KASANDRA", "KASSENDRA"], "F", [1983, 1989]], [["CHLOE", "CLOE", "KLOE", "CHLOEE"], "F", [1991]], [["ROSALIE", "ROSALY", "ROSALYE", "ROSA-LEE"], "F", [1992]], [["NAOMI"], "F", [1994]], [["MEGANE"], "F", [1995, 1998]], [["JULIETTE", "JULIET"], "F", [1999]], [["MAIKA"], "F", [1999]], [["OCEANE"], "F", [2001]], [["MYA", "MIYA"], "F", [2002]], [["RAYAN"], "M", [2002]], [["MAEVA"], "F", [2003]], [["MALIK", "MALYK", "MALIC"], "M", [2007]], [["DELPHINE", "DELPHYNE"], "F", [2008]], [["ROMY", "ROMIE", "ROMI", "ROMMY"], "F", [2009, 2015]], [["LIAM", "LYAM"], "M", [2012]], [["JACKSON", "JAXSON", "JAXON", "JAXXON"], "M", [2013]], [["LOGAN"], "M", [2013]], [["ROBIN"], "M", [2022]]]

def serie(noms, sexe):
    return L[L.prenom.isin(noms) & (L.sexe == sexe)].groupby("annee").v.sum().reindex(range(1980, 2026), fill_value=0)

auj = datetime.date.today().isoformat()
brut, items = [], []
for (i, noms, sx, ar, ref, dqc, typ, src) in ENTREES:
    s = serie(noms, sx)
    brut.append(dict(id=i, graphies=noms, sexe=sx, annee_ref=ar, reference=ref, date_qc=dqc, type=typ, sources=src,
                     serie={int(k): float(v) for k, v in s.loc[ar-6:min(ar+6, 2025)].items()}))
    v, lf, le, tf, te, sn = TEXTES[i]
    items.append(dict(id=i, g=noms, s=sx, a=None if i == "mathis" else ar, pic=2002 if i == "mathis" else None, v=v,
                      lab=lf, lab_en=le, fr=tf, en=te, src="https://www.geneanet.org/prenom/Mathis" if i == "mathis" else src[0], srcn=sn))
json.dump(brut, open(os.path.join(RACINE, f"donnees/{auj}_inspirations_pilote_brut.json"), "w"), ensure_ascii=False, indent=1)
json.dump(dict(items=items, inexpliques=[dict(g=g, s=s, a=a) for g, s, a in INEXPLIQUES]),
          open(os.path.join(RACINE, f"donnees/{auj}_inspirations.json"), "w"), ensure_ascii=False, indent=1)
print(len(items), "références,", len(INEXPLIQUES), "pics inexpliqués")
