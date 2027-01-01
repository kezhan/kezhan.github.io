/* Le marché de Noël (jeu-marche-noel) : tenir un stand, compter les objets, additionner les prix, rendre la monnaie.
 * La phrase du client se compose : « Je voudrais 3 étoiles et une boule, s’il te plaît ! » ; chaque objet a sa clé, avec son article ou son nombre. */
Langues.textes('en', 'jeu-marche-noel', {
  "Le marché de Noël": "The Christmas market",
  "Le marché": "The Christmas", "de Noël": "market",
  "Tiens le chalet du marché de Noël : compte les objets pour commencer, additionne les prix et rends la monnaie pour aller plus loin.": "Run the stall at the Christmas market: count things to begin with, then add up the prices and give change to go further.",
  "ans": "years",

  // l'accueil
  "Jouer à {n} ans : compter les objets": "Play at age {n}: count the things",
  "Jouer à {n} ans : calculer et rendre la monnaie": "Play at age {n}: do sums and give change",
  "Jouer de 3 à 5 ans : compter les objets": "Play, ages 3 to 5: count the things",
  "Jouer à 6 ans et plus : calculer et rendre la monnaie": "Play, 6 and over: do sums and give change",
  "Jouer à ton niveau : compter les objets": "Play at your level: count the things",
  "Jouer à ton niveau : calculer et rendre la monnaie": "Play at your level: do sums and give change",
  "Meilleur résultat : {n} étoile sur 3": "Best result: {n} star out of 3",
  "Meilleur résultat : {n} étoiles sur 3": "Best result: {n} stars out of 3",

  // les boutons
  "Ventes": "Sales",
  "C’est prêt !": "It’s ready!",
  "Effacer": "Delete",
  "Rejouer": "Play again",
  "Retour aux jeux": "Back to the games",
  "Revenir à l’accueil": "Back to the start",
  "Couper le son": "Turn the sound off",
  "Remettre le son": "Turn the sound back on",
  "Jeux": "Games",

  // les objets
  "sucre d’orge": "candy cane", "un sucre d’orge": "a candy cane", "1 sucre d’orge": "1 candy cane", "{n} sucres d’orge": "{n} candy canes",
  "pomme d’amour": "toffee apple", "une pomme d’amour": "a toffee apple", "1 pomme d’amour": "1 toffee apple", "{n} pommes d’amour": "{n} toffee apples",
  "chocolat chaud": "hot chocolate", "un chocolat chaud": "a hot chocolate", "1 chocolat chaud": "1 hot chocolate", "{n} chocolats chauds": "{n} hot chocolates",
  "pain d’épices": "gingerbread man", "un pain d’épices": "a gingerbread man", "1 pain d’épices": "1 gingerbread man", "{n} pains d’épices": "{n} gingerbread men",
  "boule": "bauble", "une boule": "a bauble", "1 boule": "1 bauble", "{n} boules": "{n} baubles",
  "étoile": "star", "une étoile": "a star", "1 étoile": "1 star", "{n} étoiles": "{n} stars",
  "bonnet": "Santa hat", "un bonnet": "a Santa hat", "1 bonnet": "1 Santa hat", "{n} bonnets": "{n} Santa hats",
  "cadeau": "present", "un cadeau": "a present", "1 cadeau": "1 present", "{n} cadeaux": "{n} presents",
  "bougie": "candle", "clochette": "little bell", "sapin": "Christmas tree", "nounours": "teddy bear",

  // la commande, dite et montrée
  "Je voudrais {x}, s’il te plaît !": "I’d like {x}, please!",
  "Je voudrais {x} et {x2}, s’il te plaît !": "I’d like {x} and {x2}, please!",
  "Mets tout dans le panier, puis touche la cloche.": "Put everything in the basket, then touch the bell.",
  "Commande : {x}": "Order: {x}",
  "Commande : {x} et {x2}": "Order: {x} and {x2}",
  "Commande : {x}, {x2}": "Order: {x}, {x2}",
  "Commande : {x}, {x2}, {x3}": "Order: {x}, {x2}, {x3}",
  "Commande : {x}, {x2}, {x3}, {x4}": "Order: {x}, {x2}, {x3}, {x4}",
  "{x} à {n} euro": "{x} for {n} euro",
  "{x} à {n} euros": "{x} for {n} euros",
  "Réécouter": "Listen again",

  // prendre, rendre
  "Retirer : {x}": "Take out: {x}",
  "Prendre : {x}": "Take: {x}",
  "Prendre {n} euro": "Take {n} euro", "Prendre {n} euros": "Take {n} euros",
  "Reprendre {n} euro": "Take back {n} euro", "Reprendre {n} euros": "Take back {n} euros",
  "{n} euro": "{n} euro", "{n} euros": "{n} euros",
  "{n} €": "€{n}",

  // le calcul
  "Combien ça coûte en tout ?": "How much is it altogether?",
  "Rends la monnaie !": "Give the change!",
  "TOTAL": "TOTAL",
  "Le client donne": "Customer pays",
  "Tu rends": "Change",

  // l'erreur, dite aux petits
  "Il en manque !": "Some are missing!", "Regarde les places vides.": "Look at the empty places.",
  "Il y en avait trop.": "There were too many.", "Maintenant, touche la cloche.": "Now touch the bell.",
  "Ce n’est pas ça.": "Not quite.", "Regarde ce qu’il manque.": "Look at what’s missing.",

  // la fête
  "Bravo !": "Well done!",
  "{n} étoile sur 3": "{n} star out of 3", "{n} étoiles sur 3": "{n} stars out of 3",
  "{n} clients servis, tous du premier coup : ton chalet est le plus beau du marché !": "{n} customers served, all right first time: your stall is the finest in the market!",
  "{n} clients servis, dont {n2} du premier coup !": "{n} customers served, {n2} of them right first time!",
  "{n} clients servis !": "{n} customers served!",
  "Tu gagnes un paquet": "You win a pack", "de cartes !": "of cards!"
}, { css: '.ecran output { order: 2 } .ecran span { order: 1 }', composes: ['^Commande', '^Jouer ', '^Je voudrais', '^(un|une|1|{n}) ', 'étoiles? sur 3$', ' à {n} euros?$', '^(Re)?[Pp]rendre', '^Retirer'], ignore: ['class="touche"'], pareil: ['TOTAL', '{n} euro', '{n} euros'] });
