/* The monuments of the large map: [drawing, latitude, longitude, name, year, what to know, the 3D place to visit when there is one: the folder of a game, or the name of another district (villes/liste.js)]. LOIN: further away than the map. */
export const MONUMENTS = {
  paris: [
    ['tour', 48.85837, 2.29448, 'La tour Eiffel', 1889, '330 mètres de fer, bâtis pour une fête qui devait durer vingt ans. La radio l’a sauvée : une très bonne antenne ! En été, elle grandit de quelques centimètres, car le fer chaud s’allonge.', 'eiffel'],
    ['eglise', 48.85296, 2.3499, 'Notre-Dame de Paris', 1163, 'Presque deux siècles de travaux : ceux qui ont posé la première pierre n’ont jamais vu la fin. Après l’incendie de 2019, elle a rouvert en décembre 2024.', 'jeu-3d-notredame'],
    ['arche', 48.89265, 2.236, 'La Grande Arche, à La Défense', 1989, 'Un cube presque parfait, vide au milieu. On dit que Notre-Dame, sans sa flèche, tiendrait dessous. Trace une ligne : la Grande Arche, l’Arc de Triomphe, la Concorde et le Louvre sont presque alignés !', 'jeu-3d-tour/?lieu=defense'],
    ['arc', 48.87379, 2.29504, 'L’Arc de Triomphe', 1836, 'Douze avenues partent de la place : vue du ciel, c’est une étoile. Zoome pour les compter !', ''],
    ['dome', 48.8867, 2.3431, 'Le Sacré-Cœur', 1914, 'Pourquoi reste-t-il si blanc dans une ville grise ? Sa pierre se nettoie presque toute seule sous la pluie. Il est posé sur la butte Montmartre, à 130 mètres d’altitude.', ''],
    ['dome', 48.855, 2.31255, 'Les Invalides', 1706, 'Un hôpital pour les vieux soldats, voulu par Louis XIV. Son dôme est couvert d’une douzaine de kilos d’or, en feuilles plus fines qu’un cheveu. Le tombeau de Napoléon est dessous.', ''],
    ['dome', 48.84622, 2.34641, 'Le Panthéon', 1790, 'En 1851, Foucault y a suspendu un pendule de 67 mètres. Il semblait tourner lentement… mais c’était le sol, avec toute la Terre ! Marie Curie repose ici.', ''],
    ['pyramide', 48.86106, 2.33587, 'Le Louvre et sa pyramide', 1989, 'D’abord château fort, puis palais, puis musée. Regarder chaque œuvre dix secondes prendrait des jours. Personne ne voit tout : on choisit.', ''],
    ['obelisque', 48.86547, 2.32115, 'L’obélisque de la Concorde', 1836, 'Il a environ 3 300 ans et vient de Louxor, en Égypte. 23 mètres, d’un seul bloc de granit. C’est le plus vieux monument de Paris, et il a dû prendre le bateau.', ''],
    ['dome', 48.87197, 2.3316, 'L’Opéra Garnier', 1875, 'Sous la scène, il y a une grande citerne d’eau. Elle a fait naître la légende du lac et du Fantôme de l’Opéra. Les pompiers, eux, s’y entraînent à plonger.', ''],
    ['colonne', 48.85319, 2.36914, 'La place de la Bastille', 1789, 'Le 14 juillet 1789, le peuple prend la prison. Il n’y avait que sept prisonniers ! Ce n’est pas le nombre qui comptait, c’est le symbole. La prison a disparu ; la colonne raconte une autre révolution, celle de 1830.', ''],
    ['arene', 48.8452, 2.3529, 'Les arènes de Lutèce', 100, 'Un théâtre romain, oublié sous terre jusqu’en 1869. Des milliers de spectateurs y venaient. Aujourd’hui, on y joue à la pétanque et au ballon : le public est moins exigeant.', ''],
    ['boule', 48.8945, 2.3883, 'La Géode', 1985, 'Une boule miroir de 36 mètres, faite de plus de 6 000 triangles d’acier. Avec des petits morceaux droits, on peut presque faire une courbe. C’est une grande idée des mathématiques !', ''],
    ['tombe', 48.8614, 2.3933, 'Le Père-Lachaise', 1804, 'Un cimetière grand comme un quartier, avec de vraies rues. Molière, La Fontaine et Chopin y reposent. C’est un des plus grands jardins de la ville.', ''],
    ['os', 48.8437, 2.356, 'Le Jardin des plantes', 1635, 'D’abord le jardin de plantes qui soignent, pour le roi. En 1827, une girafe est arrivée ici à pied depuis Marseille ! Tout Paris a voulu la voir.', '']],
  luxembourg: [
    ['pont', 49.60845, 6.1269, 'Le pont Adolphe', 1903, 'Une seule arche de pierre au milieu, presque 85 mètres : un record du monde à l’époque. Sous la route, un chemin est accroché pour les vélos.', 'jeu-3d-luxembourg/?lieu=pont'],
    ['chateau', 49.6118, 6.1367, 'Le rocher du Bock', 963, 'Tout a commencé sur ce rocher. Dedans, des galeries ; dessous, la rivière ; autour, le vide. Le meilleur mur, c’est parfois celui qui n’existe pas.', 'jeu-3d-luxembourg/?lieu=bock'],
    ['musee', 49.61865, 6.1415, 'La Philharmonie', 2005, '823 colonnes blanches font le tour de la salle de concert. On passe entre elles comme entre des arbres. Compte-les, si tu as l’après-midi.', ''],
    ['chateau', 49.6188, 6.1403, 'Les Trois Glands', 1732, 'Trois tours du fort Thüngen, avec un gland doré sur chaque toit. Le musée d’art moderne, juste derrière, suit la forme de l’ancienne forteresse. Le vieux et le neuf se tiennent la main.', ''],
    ['eglise', 49.60945, 6.13185, 'La cathédrale Notre-Dame', 1613, 'Elle a été bâtie pour le collège des jésuites, et est devenue cathédrale en 1870. Au printemps, l’Octave y amène des marcheurs venus de tout le pays.', ''],
    ['pont', 49.616, 6.132, 'Le pont Rouge', 1966, 'Il s’appelle pont Grande-Duchesse Charlotte, mais tout le monde dit « le pont Rouge ». 74 mètres au-dessus de la vallée. Les ponts ont deux noms, comme les gens : le vrai et celui des amis.', ''],
    ['gare', 49.60005, 6.1343, 'La gare', 1859, 'Le premier train est arrivé en 1859. La gare était en bois : devant une forteresse, les militaires ne voulaient pas de murs solides. Celle d’aujourd’hui a une grande tour avec une horloge.', '']]
};
export const LOIN = {
  paris: [],
  luxembourg: [
    ['chateau', 49.935, 6.201, 'Le château de Vianden', 1100, 'Un château sur sa montagne, tout près de l’Allemagne. Victor Hugo a habité en bas.', 'jeu-3d-luxembourg/?lieu=vianden'],
    ['foret', 49.787, 6.301, 'Le Mullerthal', 0, 'Des rochers hauts comme des maisons, et des chemins pour s’y perdre un peu.', 'jeu-3d-luxembourg/?lieu=mullerthal'],
    ['eglise', 49.812, 6.422, 'Echternach', 698, 'La plus vieille ville du pays. Une fois par an, on y danse en procession, et on peut entrer dans ses boutiques.', 'jeu-3d-luxembourg/?lieu=echternach']]
};
