# Avant / après le contrôle qualité

Mêmes scènes, mêmes tailles, image la plus belle (`?q=0`), rendu logiciel de Chromium.
`…-avant.jpg` : le jeu avant le contrôle ; `…-apres.jpg` : après.

- `tablette-4ans-lion`, `tablette-4ans-nuit`, `tablette-7ans-journuit` (1180 × 820) : l'ours ne passe plus sous la
  carte, les animaux sont plus gros ; dans les missions du jour et de la nuit, la nuit couvre la moitié du globe.
- `telephone-couche-7ans-question`, `telephone-couche-7ans-saisons` (844 × 390) : boutons plus hauts, texte plus gros,
  la bulle ne recouvre plus les mois.
- `telephone-debout-4ans-france`, `telephone-debout-7ans-question` (390 × 844) : la carte de mission passe sous les
  boutons du haut, la France est approchée, texte plus gros.

## Chiffres (1180 × 820, `renderer.info`)

| scène | appels avant | appels après | triangles avant | triangles après |
|---|---|---|---|---|
| accueil | 35 | 13 | 105 588 | 105 588 |
| 4 ans, mission 1 (animaux, avion, bateaux) | 73 | 15 | 125 232 | 119 328 |
| 4 ans, la France | 77 | 19 | 125 936 | 120 032 |
| 7 ans, mission 1 | 35 | 13 | 105 588 | 105 588 |
| 7 ans, les fleuves | 43 | 21 | 106 100 | 106 100 |
| 7 ans, une question | 39 | 16 | 106 292 | 104 914 |

Textures : 5 (une de 2048 × 1024, quatre de 1024 × 512), inchangées. Pas d'ombres portées dans ce jeu.

Délai entre le lever du doigt et la réaction du jeu (médiane de 12 touchers, image la plus légère, rendu logiciel sur
une machine partagée : chiffres bruités, à lire comme un ordre de grandeur) : processeur normal 221 ms avant, 164 à
192 ms après ; processeur ralenti 4 fois 266 ms avant, 187 à 208 ms après. Au premier relevé, avant toute correction :
227 et 340 ms.
