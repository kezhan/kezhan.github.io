# Le globe des explorateurs : d'où viennent les données

- **Côtes et frontières** : Natural Earth (https://www.naturalearthdata.com), domaine public, via le paquet npm
  `world-atlas`. Elles servent à dessiner `textures/terre.jpg`, `textures/lieux.png` et les contours de `terre.js`.
- **Tout le reste** (relief, couleurs, nuages, lumières des villes, fleuves, modèles 3D, sons) est fabriqué pour ce jeu :
  voir `outils/LISEZMOI.md`.
- **three.js** : licence MIT (`moteur/LICENSE-three.txt`).
