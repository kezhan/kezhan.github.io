# La grande plongée : essais et sources

    node jeu-3d-ocean/verifier.js                 # sans navigateur : textes, missions réalisables, calculs de la série difficile
    node jeu-3d-ocean/outils/jouer.js             # les deux premières séries au doigt (outils-jeux/robot.js)
    node jeu-3d-ocean/outils/jouer9.js 390 844    # la série difficile au doigt, à la vraie vitesse (son propre serveur)
    node outils-jeux/ages.js jeu-3d-ocean         # la série ouverte à chaque âge
    outils/jouer.mjs                              # cas limites (mode d'emploi en tête du fichier)

`?age=9&m=3` ouvre une série à une mission.

## La série difficile (`donnees9.js`)

La seconde porte l'ouvre quand le niveau du joueur le permet, ou quand la série 7 est finie. « Plus facile » et « Plus difficile » sont dans le carnet et à la fin.
On n'est jugé que lorsqu'on touche « C'est ici ! » : s'arrêter pour réfléchir n'est pas une erreur. Le haut-parleur répète la consigne et réécrit les nombres utiles.

| Dit dans le jeu | Vérification, simplification |
|---|---|
| 1 bar de plus tous les 10 m | 1 025 kg/m³ × 9,81 × 10 m = 1,006 bar. |
| La lumière bleue perd la moitié tous les 30 m | Eau du large très claire : coefficient d'environ 0,023 par mètre. En eau côtière, bien plus vite. |
| Plancton, crevettes, poisson-lanterne, calmar, cachalot | Une chaîne parmi d'autres ; les « crevettes » sont surtout du krill et des copépodes. |
| 1 °C de moins tous les 80 m sous 200 m | Le profil du jeu : 15 °C à 200 m, 5 °C à 1 000 m. Les vraies courbes ne sont pas droites. |
| Cachalot : 80 m par minute, 50 minutes | Ordres de grandeur mesurés par balise : 1 à 1,5 m/s, plongées de 40 à 60 minutes. |
| Sous-marin habité : 50 m par minute | Les engins actuels font de 30 à 60 m par minute. |
| Son : 1 500 m par seconde | Vitesse moyenne dans l'eau de mer. Le dessin n'est pas à l'échelle. |
| La neige marine tombe pendant des semaines | De quelques jours à plusieurs semaines selon la taille des flocons. |
| Fosse des Mariannes 10 900 m, Everest 8 850 m | 10 935 m et 8 849 m, arrondis. |
