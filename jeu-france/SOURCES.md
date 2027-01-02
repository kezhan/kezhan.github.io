# Sources des données — Le tour de France des explorateurs

## Contours, fleuves, massifs, villes : Natural Earth

Toute la géographie du jeu (fichier `donnees.js`) vient de **Natural Earth** — <https://www.naturalearthdata.com/> —,
récupéré depuis le dépôt <https://github.com/nvkelso/natural-earth-vector> (dossier `geojson/`, branche `master`).

**Licence : domaine public.** Natural Earth précise : « All versions of Natural Earth raster + vector map data found on
this website are in the public domain. You may use the maps in any manner […] No permission is needed. »
(<https://www.naturalearthdata.com/about/terms-of-use/>). Aucune mention n'est obligatoire ; on la donne ici par honnêteté :
*Made with Natural Earth.*

| Ce que montre le jeu | Couche Natural Earth | Traitement |
|---|---|---|
| Les 13 régions de métropole | `ne_10m_admin_1_states_provinces` (les 96 départements, champ `region`) | départements fusionnés par région, contours simplifiés (tolérance 1,5 km) |
| Les pays voisins | `ne_10m_admin_0_countries` | découpés au cadre de la carte, simplifiés (1,5 km) |
| La Seine, la Loire, la Garonne, le Rhône | `ne_10m_rivers_lake_centerlines` | tronçons recollés de la source à la mer, simplifiés |
| Alpes, Pyrénées, Massif central, Vosges, Jura | `ne_10m_geography_regions_polys` | découpés au cadre, simplifiés (4 km) ; les petits sommets sont semés dans ces contours |
| Les villes | `ne_10m_populated_places_simple` | latitude et longitude reprises telles quelles |
| La carte du monde (étape « L'outre-mer ») | `ne_110m_admin_0_countries` | pays fusionnés en terres, simplifiés |
| Guadeloupe, Martinique, Guyane, La Réunion, Mayotte | `ne_10m_admin_1_states_provinces` | silhouettes simplifiées (300 m) |

La projection est une équirectangulaire resserrée à la latitude 46,5° N (le milieu de la France) : le nord est exactement
en haut, l'est exactement à droite, ce qui compte pour les étapes sur les points cardinaux.

### Refaire `donnees.js`

```
# 1. télécharger les sept couches ci-dessus (fichiers .geojson) dans un dossier
# 2. installer mapshaper quelque part (outil de préparation seulement, licence MPL-2.0) : npm install mapshaper
node outils/preparer.js <dossier des geojson> <chemin>/node_modules/.bin/mapshaper
node verifier.js
```

## Ce qui est posé à la main (dans `missions.js` et `outils/preparer.js`)

Ces repères ne viennent pas de Natural Earth ; ils sont saisis en latitude / longitude d'après des connaissances
géographiques courantes, puis contrôlés par `verifier.js` (chaque repère doit tomber dans la bonne région, la bonne mer…).

- **Monuments et spécialités** (étape « Trésors de France ») : tour Eiffel, Mont-Saint-Michel, château de Chambord, menhirs de
  Carnac, pont du Gard, mont Blanc, dune du Pilat, bretzel (Strasbourg), camembert (village de Camembert).
  L'épingle du mont Blanc est posée 5 km à l'ouest du sommet : le sommet est sur la frontière, et le contour simplifié le
  ferait tomber en Italie.
- **Embouchures** des quatre fleuves, et les deux derniers points du Rhône : Natural Earth arrête le Grand Rhône au sud
  d'Arles ; le tracé est prolongé jusqu'à Port-Saint-Louis-du-Rhône. La Garonne s'arrête au bec d'Ambès : au-delà, c'est
  l'estuaire de la Gironde, que le petit bateau traverse en ligne droite jusqu'à l'océan.
- **Zones des mers** (Manche, océan Atlantique, mer Méditerranée) : trois rectangles en latitude / longitude ; la limite
  Manche / Atlantique est fixée à 48,45° N (la pointe de la Bretagne), la mer du Nord n'est pas une cible.
- **Repères de l'aide pour les Alpes et le Jura** (`REPERES.centres`) : le contour Natural Earth de ces massifs déborde sur
  la Suisse et l'Italie, et son milieu tombe hors de France ; le halo de l'aide est donc posé à la main du côté français
  (Alpes : 45,0° N 6,35° E, vers le massif des Écrins ; Jura : 47,14° N 6,65° E, dans le Doubs). `verifier.js` contrôle
  que ces repères sont en France et dans leur massif.
- **Positions des noms** sur la carte (dont « mer du Nord », simple étiquette au large de Dunkerque) et du petit décor
  des 4 ans (arbres, voiliers, poissons).

## Faits enseignés

Les longueurs et hauteurs citées sont arrondies pour des enfants : Loire « environ 1 000 kilomètres » (1 006 km),
mont Blanc « environ 4 800 mètres » (4 806 m), tour Eiffel « environ 330 mètres », Carnac « près de 3 000 pierres ».
Les noms des régions sont ceux en vigueur depuis 2016.

Quelques précisions voulues : le Mont-Saint-Michel n'est entouré par la mer que « lors des grandes marées » (et non à
chaque marée haute) ; la dune du Pilat est située « près d'Arcachon, au sud-ouest de Bordeaux » (à une soixantaine de
kilomètres de Bordeaux) ; la Seine « naît en Bourgogne » (à Source-Seine, en Côte-d'Or : `verifier.js` contrôle que le
premier point du tracé est en Bourgogne-Franche-Comté) ; la Loire naît dans le Massif central (au mont Gerbier de Jonc) ;
les Vosges séparent la Lorraine de l'Alsace.

## Les étapes « grands » et les premiers pas (`grands.js`, `petits.js`)

- **Rhin, Marne, Saône, Allier, Dordogne, Durance, Tarn** (`donnees-grands.js`) : `ne_10m_rivers_lake_centerlines` et
  `ne_10m_rivers_europe`, même projection et même simplification que le reste. Pour les refaire :
  `node outils/preparer-grands.js <dossier des geojson>`. Le vérificateur contrôle que chaque affluent rejoint son fleuve.
- **Chefs-lieux** : les treize chefs-lieux de région depuis 2016.
- **Distances** : calculées entre les villes de la carte (grand cercle), arrondies ; le trait de l'échelle vaut 200 km.
- **Altitudes** arrondies à la centaine : mont Blanc 4 800 m (4 806), Vignemale 3 300 (3 298), puy de Sancy 1 900 (1 886),
  crêt de la Neige 1 700 (1 720), Grand Ballon 1 400 (1 424). « 6 °C de moins pour 1 000 m » est la baisse moyenne enseignée.
  La coupe d'ouest en est est un dessin : les hauteurs sont exagérées.
- **Climats** : normales 1991-2020 arrondies (dizaine ou centaine de millimètres). Brest 7 et 17 °C, 1 230 mm ; Strasbourg 3 et
  21 °C, 636 mm ; Nice 10 et 24 °C, 791 mm ; Chamonix −2 et 17 °C, environ 1 280 mm. Valeurs lues sur des sites qui reprennent
  les relevés (Infoclimat, climate-zone, nicetrotter, climatsetvoyages), pas dans les fiches de Météo-France elles-mêmes.
- **Population et superficie des régions** : Insee, populations 2022, arrondies (Île-de-France 12 millions, Nouvelle-Aquitaine
  6 113 384, Bretagne 3 422 845, Corse 351 276). Les superficies sont recoupées par le vérificateur avec la carte.
- **Heures** : écart avec le temps universel, sans heure d'été outre-mer : Guadeloupe et Martinique −4, Guyane −3, Mayotte +3,
  La Réunion +4 ; Paris +1 l'hiver, +2 l'été.

`outils/preuves-grands.js`, appelé par `verifier.js`, refait chaque calcul et cherche une seconde bonne réponse à chaque question.

## Typographie

Les textes de `missions.js` s'écrivent avec des espaces ordinaires ; la fonction `typo` y met une espace insécable avant
`? ! : ;`, à l'intérieur des guillemets « » et dans les nombres (1 000). C'est l'espace insécable ordinaire (U+00A0) partout :
l'espace fine (U+202F), plus juste avant `? ! ;`, n'est pas dessinée par la police du jeu. `verifier.js` relit tous les
textes (apostrophes courbes, guillemets, espaces, points de suspension).

## Illustrations, sons, police

Tous les dessins (`dessins.js`, carte comprise) sont originaux, tracés en SVG pour ce jeu. Les sons sont synthétisés
par WebAudio. La police Baloo 2 (SIL Open Font License) est rangée dans le site (`polices/`), comme dans les autres jeux du site.
