# GR2. Des accueils qui racontent un lieu

Vu le 27 décembre : jeu-poste, jeu-metro, jeu-maison, jeu-aeroport et jeu-olympiades ouvrent sur deux cartes blanches dans un décor vide. Leur donner une vraie scène vivante, comme jeu-ferme ou jeu-pompiers, où l’on touche le lieu pour jouer.

## Ce qui faisait pauvre
- Le même accueil cinq fois : un titre encadré, une phrase, deux cartes blanches avec un âge, la mascotte au milieu, sur un fond vide (nuages, pois, carreaux).
- Aucun lieu : ni avant-plan, ni lumière, ni heure. Rien à toucher, rien qui bouge.
- Derrière, le menu était une grille de cartes blanches sur ce même vide, chaque activité flottait sur un fond bleu ou beige, et la fête était une carte blanche.

## Ce qui est fait
- Accueils (jeu-X/accueil.js, accueil.css ; ce qui est commun est dans joueurs/lieu.js, lieu.css) : la salle de tri à sept heures ; la rame qui entre en gare ; la maison en coupe au soleil couchant ; le tarmac à l’aube avec son tableau des départs ; le stade à midi, huit couloirs, le 1 à la corde. Les entrées sont dans la scène, sans âge. Le reste se touche et répond.
- Dedans (jeu-X/dedans.js, dedans.css) : le menu est un casier de tri, une ligne sur le plan du métro, les pièces de la maison (la lampe s’allume quand c’est réussi), des portes d’embarquement, des médailles (bronze, argent, or selon les étoiles). Le lieu continue derrière chaque activité. La fête est une lettre, un ticket, un mot sur le frigo, une carte d’embarquement, un diplôme.
- Les paysages de l’aéroport ont des collines et de l’herbe tondue.
- « Le secret des champions » : les réponses se voient sans défiler en 667x375.
- Règles, questions, points et sauvegardes : inchangés.
- Poste : onglet caché, le son se ferme et se rouvre au retour.
- Contrôles : robots des cinq jeux aux quatre tailles, deux tours (séries 4 et 7 ; la 9 à la poste, au métro et à l’aéroport ; à la maison et aux olympiades la 9 passe par ages.js, leur robot ne la connaît pas), verifier.js, tous, voix, petits-ecrans, ages, fluidite.
- Reste : le terrain des épreuves des olympiades (GR9).
