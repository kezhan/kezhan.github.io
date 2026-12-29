/* The plan of the village, to scale: one unit is one metre, x to the east, z to the south. The only place where anything has an address:
 * outils/modeliser.py (Blender), monde.js (3D), carte.js (2D map) and the robots all read it. Everything between the two braces is plain JSON.
 * batiments: c centre, l length of the front, p depth, h wall height, a the way the front looks (0 south, 90 east, 180 north, -90 west), porte [offset along the front, distance out], jeux in the order of ages */
window.VILLAGE = {
  "limites": [-84, -60, 108, 58],
  "depart": [-31, -1.2, 88],
  "routes": {
    "grande": {"nom": "la grande rue", "l": 5.6, "t": 1.7, "de": -37, "a": 33.5, "pts": [[-104, 78], [-88, 62], [-74, 47], [-62, 32], [-50, 16], [-37, 5], [-22, 0], [-8, 0], [10, 0], [24, 0], [39, 0], [54, 0], [72, -1], [88, -7], [104, -17], [124, -34]]},
    "ecole": {"nom": "la rue de l’école", "l": 4.8, "t": 1.7, "de": -99, "a": 99, "pts": [[-8, 0], [-8, -10], [-8, -20], [-8, -29]]},
    "gare": {"nom": "la rue de la gare", "l": 4.8, "t": 1.7, "de": -99, "a": 99, "pts": [[-8, 0], [-8, 8], [-8, 16], [-8, 23]]},
    "arts": {"nom": "la rue des arts", "l": 4.4, "t": 0, "pts": [[-37, 5], [-43, -6], [-48, -20], [-56, -36], [-68, -52], [-84, -70]]},
    "moulin": {"nom": "le chemin du moulin", "l": 3, "t": 0, "terre": 1, "pts": [[51, 0], [51, -5], [51, -9.5]]},
    "ferme": {"nom": "le chemin de la ferme", "l": 3.2, "t": 0, "terre": 1, "pts": [[75, -2], [75, -8], [75, -13]]},
    "stade": {"nom": "le chemin du stade", "l": 3.2, "t": 0, "terre": 1, "pts": [[88, -7], [92, 6], [98, 22], [108, 40], [122, 56]]}
  },
  "carrefour": [-8, 0],
  "place": [5.4, -25.6, 24.6, -4.4],
  "riviere": {"l": 8, "pts": [[56, -110], [50, -78], [51, -52], [46, -30], [41.6, -14], [39, 0], [38, 14], [34, 30], [27, 48], [20, 70], [16, 95]]},
  "pont": [32.6, 45.4],
  "rail": {"l": 1.5, "pts": [[-130, 52], [-90, 47], [-50, 40], [-20, 37.6], [-8, 37.5], [8, 37.6], [32, 41], [60, 54], [90, 74]]},
  "champ": [48, 5, 81, 31],
  "potager": [59, -14.5, 67, -5.5],
  "pre": [90, -34, 106, -20],
  "batiments": [
    {"id": "ecole", "nom": "L’école", "genre": "ecole", "c": [-8, -40.5], "l": 19, "p": 9, "h": 5.4, "a": 0, "porte": [0, 1.3], "jeux": ["jeu-lettres", "jeu-ecriture", "jeu-lecture", "jeu-calcul", "jeu-tables", "jeu-orthographe"]},
    {"id": "mairie", "nom": "La mairie", "genre": "mairie", "c": [15, -30.6], "l": 13, "p": 8.4, "h": 6.2, "a": 0, "porte": [0, 2.6], "jeux": ["jeu-calendrier", "jeu-horloge", "jeu-village"]},
    {"id": "boulangerie", "nom": "La boulangerie", "genre": "boulangerie", "c": [29.4, -9.6], "l": 9, "p": 8, "h": 5.2, "a": -90, "porte": [1.5, 1.3], "jeux": ["jeu-patisserie"]},
    {"id": "pizzeria", "nom": "La pizzeria", "genre": "pizzeria", "c": [29.4, -19.4], "l": 8.6, "p": 8, "h": 4.9, "a": -90, "porte": [2.2, 1.3], "jeux": ["jeu-fractions"]},
    {"id": "poste", "nom": "La poste", "genre": "poste", "c": [0.8, -8.8], "l": 7.6, "p": 7.4, "h": 4.9, "a": 0, "porte": [1.3, 1.3], "jeux": ["jeu-poste"]},
    {"id": "docteur", "nom": "Le docteur", "genre": "docteur", "c": [0.1, -20], "l": 7.6, "p": 6.8, "h": 4.7, "a": -90, "porte": [0, 1.3], "jeux": ["jeu-sante", "jeu-corps", "jeu-3d-corps"]},
    {"id": "epicerie", "nom": "L’épicerie", "genre": "epicerie", "c": [1.2, 9], "l": 8.4, "p": 7.8, "h": 4.9, "a": 180, "porte": [0, 1.3], "jeux": ["jeu-monnaie"]},
    {"id": "pompiers", "nom": "Les pompiers", "genre": "pompiers", "c": [13.4, 10.2], "l": 12, "p": 10, "h": 5, "a": 180, "porte": [4.4, 1.3], "jeux": ["jeu-pompiers"]},
    {"id": "chantier", "nom": "Le chantier", "genre": "chantier", "c": [26.8, 12.4], "l": 10, "p": 11, "h": 3, "a": 180, "porte": [0, 1.8], "jeux": ["jeu-3d-chantier", "jeu-ponts"]},
    {"id": "gare", "nom": "La gare", "genre": "gare", "c": [-8, 30], "l": 16, "p": 6.4, "h": 4.6, "a": 180, "porte": [0, 1.5], "jeux": ["jeu-train", "jeu-metro"]},
    {"id": "maison", "nom": "La maison jaune", "genre": "maison", "teinte": 0, "c": [-16.2, -10.2], "l": 7, "p": 6.6, "h": 4.9, "a": 0, "porte": [0.9, 1.3], "jeux": ["jeu-emotions", "jeu-cuisine", "jeu-maison"]},
    {"id": "maison2", "genre": "maison", "teinte": 1, "c": [-24.6, -9.6], "l": 6.6, "p": 6.6, "h": 4.7, "a": 0, "porte": [-0.9, 1.3]},
    {"id": "maison3", "genre": "maison", "teinte": 2, "c": [-32.6, -7.4], "l": 6.4, "p": 6.4, "h": 4.9, "a": -14, "porte": [0.9, 1.3]},
    {"id": "maison4", "genre": "maison", "teinte": 3, "c": [-16.4, 10], "l": 7, "p": 6.6, "h": 4.8, "a": 180, "porte": [0.9, 1.3]},
    {"id": "maison5", "genre": "maison", "teinte": 4, "c": [-25.4, 11.6], "l": 6.6, "p": 6.6, "h": 4.9, "a": 168, "porte": [-0.9, 1.3]},
    {"id": "maison6", "genre": "maison", "teinte": 5, "c": [-37.4, 19.6], "l": 7, "p": 6.4, "h": 3.2, "a": -139, "porte": [0.9, 1.3]},
    {"id": "maison7", "genre": "maison", "teinte": 6, "c": [-56.6, -12], "l": 7, "p": 6.4, "h": 3.2, "a": 70, "porte": [0.9, 1.3]},
    {"id": "moulin", "nom": "Le moulin", "genre": "moulin", "c": [50.6, -14.4], "l": 7.6, "p": 7.4, "h": 6, "a": 0, "porte": [0.4, 1.3], "jeux": ["jeu-engrenages"]},
    {"id": "grange", "nom": "La ferme", "genre": "grange", "c": [73, -21], "l": 9.6, "p": 8, "h": 4.6, "a": 0, "porte": [0, 1.6], "jeux": ["jeu-potager", "jeu-ferme", "jeu-plante"]},
    {"id": "fermier", "genre": "fermier", "c": [83.6, -19], "l": 7.6, "p": 6.4, "h": 4.4, "a": -22, "porte": [0.9, 1.3]}
  ],
  "lieux": [
    {"id": "carrefour", "nom": "Le carrefour", "p": [-12.6, -4.6], "r": 3.6, "jeux": ["jeu-route"]},
    {"id": "champ", "nom": "Le champ de blé", "p": [60, 3.7], "r": 8, "jeux": []},
    {"id": "fournil", "nom": "Le fournil du boulanger", "p": [30.4, -4.2], "r": 2, "jeux": []}
  ],
  "sorties": [
    {"nom": "Le port", "p": [-63, 34.5]}, {"nom": "La place des arts", "p": [-69, -51.500]}, {"nom": "La forêt", "p": [100, -13.5]}, {"nom": "Le stade", "p": [98, 22]}
  ]
};
