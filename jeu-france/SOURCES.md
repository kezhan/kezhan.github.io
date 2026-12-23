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
- **Positions des noms** sur la carte et du petit décor des 4 ans (arbres, voiliers, poissons).

## Faits enseignés

Les longueurs et hauteurs citées sont arrondies pour des enfants : Loire « environ 1 000 kilomètres » (1 006 km),
mont Blanc « environ 4 800 mètres » (4 806 m), tour Eiffel « environ 330 mètres », Carnac « près de 3 000 pierres ».
Les noms des régions sont ceux en vigueur depuis 2016.

## Illustrations, sons, police

Tous les dessins (`dessins.js`, carte comprise) sont originaux, tracés en SVG pour ce jeu. Les sons sont synthétisés
par WebAudio. La police Baloo 2 (SIL Open Font License) est chargée depuis Google Fonts, comme dans les autres jeux du site.
