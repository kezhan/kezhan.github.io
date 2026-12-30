/* The money of Curiopolis: the curio. One point of the player = one curio, worth about one euro, so that a price in the game teaches a price in life. It is not a real money: it is never bought and never paid back.
 * Amounts are in cents of a curio. dit(110) → '1,10 curio' ; vrai(110, 'GBP') → '≈ 0,92 £' ; MONNAIES: what one euro is worth (European Central Bank, 24 December 2026).
 * BIENS: what each kind of shop sells: [id, name, price in cents, how much it feeds (0 not eaten, 1 a snack, 2 a small meal, 3 a meal), a word about it]. Price levels of France, in 2025 and 2026, rounded to 10 cents: where they come from is in outils-jeux/sources.md. */
export const MONNAIES = { EUR: ['€', 1, 2, 'L’euro', 'France, Luxembourg'], GBP: ['£', .83718, 2, 'La livre', 'Royaume-Uni'], CHF: ['CHF', .9249, 2, 'Le franc', 'Suisse'], USD: ['$', 1.0695, 2, 'Le dollar', 'États-Unis'], CNY: ['yuans', 7.1433, 1, 'Le yuan', 'Chine'], JPY: ['yens', 173.21, 0, 'Le yen', 'Japon'] };
const nb = (x, d) => (Math.abs(x - Math.round(x)) < .005 ? String(Math.round(x)) : x.toFixed(d)).replace('.', ',');
export const chiffre = c => nb(c / 100, 2);
export const dit = c => (c >= 200 ? '{n} curios' : '{n} curio').replace('{n}', chiffre(c));
export const vrai = (c, m) => { const [s, t, d] = MONNAIES[m] || MONNAIES.EUR; return '≈ ' + nb(c / 100 * t, d) + ' ' + s; };
export const arrondi = (c, n) => n < 2 ? Math.max(100, Math.round(c / 100) * 100) : c;      // the small ones count in whole curios
export const BIENS = {
  pain: [['baguette', 'Une baguette', 120, 2, 'Farine, eau, levure, sel : quatre choses, et une odeur qui fait tourner la tête.'], ['croissant', 'Un croissant', 130, 1, 'Il est plié et replié avec du beurre. Compte ses couches, si tu en as le courage.'], ['sandwich', 'Un sandwich', 480, 3, 'Le comte de Sandwich, dit-on, voulait manger sans quitter son jeu. Toi aussi ?']],
  epicerie: [['pomme', 'Une pomme', 50, 1, 'Coupe-la en travers : une étoile est cachée dedans.'], ['banane', 'Une banane', 40, 1, 'Une banane a déjà son emballage, et il se composte.'], ['lait', 'Un litre de lait', 120, 1, 'Un litre de lait pèse un peu plus d’un kilo.'], ['pates', 'Un paquet de pâtes', 110, 3, 'Cinq assiettes pour le prix d’un petit gâteau. Divise : une assiette coûte presque rien.']],
  fromage: [['comte', 'Un morceau de comté', 460, 2, 'Deux cents grammes. Il a fallu à peu près deux litres de lait.'], ['chevre', 'Un petit chèvre', 290, 2, 'La chèvre n’est pas dedans. Son lait, oui.'], ['raclette', 'Du fromage à raclette', 650, 3, 'On le racle quand il fond : son nom, c’est son mode d’emploi.']],
  chocolat: [['carre', 'Un chocolat', 100, 1, 'Il fond juste sous la température de ta bouche. Quelle politesse.'], ['tablette', 'Une tablette', 550, 1, 'Un rectangle à partager : combien de carrés chacun ?'], ['orangette', 'Un sachet d’orangettes', 700, 1, 'De l’écorce d’orange : la partie que d’habitude on jette.']],
  glace: [['boule', 'Une boule', 300, 1, 'Deux boules coûtent souvent moins que deux fois une boule. Vérifie, en vrai.'], ['deux', 'Deux boules', 500, 1, 'La grosse surprise d’une glace : elle contient surtout de l’eau et de l’air.'], ['pot', 'Un pot à emporter', 900, 1, 'Cours !']],
  livres: [['poche', 'Un livre de poche', 830, 0], ['album', 'Un album illustré', 1450, 0], ['bd', 'Une bande dessinée', 1250, 0]],
  fleurs: [['rose', 'Une rose', 400, 0], ['bouquet', 'Un bouquet', 1800, 0], ['cactus', 'Un petit cactus', 550, 0]],
  jouets: [['billes', 'Un sac de billes', 450, 0], ['cartes', 'Un jeu de cartes', 700, 0], ['briques', 'Une boîte de briques', 2500, 0]],
  chaussures: [['lacets', 'Des lacets', 400, 0], ['chaussettes', 'Des chaussettes', 500, 0], ['cirage', 'Du cirage', 650, 0]],
  lunettes: [['etui', 'Un étui', 800, 0], ['chiffon', 'Un chiffon doux', 300, 0], ['soleil', 'Des lunettes de soleil', 1900, 0]],
  bijoux: [['perles', 'Des perles à enfiler', 600, 0], ['bracelet', 'Un bracelet', 1200, 0], ['barrette', 'Une barrette', 450, 0]],
  pharmacie: [['pansements', 'Des pansements', 450, 0], ['savon', 'Un savon', 350, 0], ['brosse', 'Une brosse à dents', 320, 0]],
  coiffeur: [['peigne', 'Un peigne', 350, 0], ['coupe', 'Une coupe d’enfant', 1800, 0], ['elastiques', 'Des élastiques', 300, 0]],
  musique: [['mediator', 'Un médiator', 100, 0], ['flute', 'Une flûte à bec', 1200, 0], ['cahier', 'Un cahier de musique', 400, 0]],
  galerie: [['carte', 'Une carte postale', 150, 0], ['affiche', 'Une affiche', 1500, 0], ['crayons', 'Des crayons de couleur', 700, 0]],
  sport: [['balle', 'Une balle', 350, 0], ['corde', 'Une corde à sauter', 600, 0], ['ballon', 'Un ballon', 1500, 0]]
};
export const VIVRES = {}; Object.values(BIENS).forEach(l => l.forEach(b => { if (b[3]) VIVRES[b[0]] = b; }));
/* Hunger, in seconds of play in the street: nothing to fear, nobody faints. A small hollow after eight minutes, hungry after fourteen: one walks a little less fast. */
export const CREUX = 480, FAIM = 840;
