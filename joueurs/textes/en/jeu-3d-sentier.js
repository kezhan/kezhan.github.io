/* Le sentier des calculs. Les questions et les méthodes viennent de calcul.js. */
Langues.textes('en', 'jeu-3d-sentier', {
  "Le sentier des calculs": "The number trail", "Avancée": "Progress", "Choisir mon personnage": "Choose my character", "Continuer le sentier": "Carry on along the trail",
  "Un calcul nouveau rapporte beaucoup.": "A new sum earns lots of points.", "Un calcul que tu sais déjà ne rapporte plus rien, mais s’y tromper fait perdre des points.": "A sum you already know earns nothing more, but getting it wrong costs you points.",
  "Vaut {n} point": "Worth {n} point", "Vaut {n} points": "Worth {n} points", "Déjà su : 0 point": "You know this one: 0 points", "Rien de perdu": "Nothing lost", "Pas tout à fait.": "Not quite.", "Compte encore, en touchant les étoiles.": "Count again, touching each star.",
  "Les enquêtes de la forêt": "Forest investigations",
  "OK": "OK", "0 point": "0 points", "Virgule": "Decimal point", "Barre de fraction": "Fraction line", "Sans faute, {=x} !": "Not a single mistake, {x}!", "Bravo, {=x} !": "Well done, {x}!", "Étape finie, {=x} !": "Stage finished, {x}!", "justes": "right", "gagnés": "won", "perdus": "lost",
  "Maintenant, tu sais : {x}": "Now you know: {x}", "Maintenant, tu sais": "Now you know", "{x} · {x2}": "{x} · {x2}", "Tu as {n} point": "You have {n} point", "Tu as {n} points": "You have {n} points", "Encore {n} à gagner pour {x}": "{n} more to win for {x}",
  "Bonjour {=x} !": "Hello, {x}!", "On y va pour dix calculs ?": "Ready for ten sums?", "Touche le bouton jaune.": "Tap the yellow button.",
  "Choisis d’abord ton personnage : c’est lui qui saute d’île en île.": "Choose your character first: they’re the one who jumps from island to island.", "Ce navigateur refuse de garder les parties : il n’y a pas de personnage ici.": "This browser won’t save games, so there is no character here."
}, { avec: ['calcul'], sources: ['jeu-3d-sentier/index.html', 'jeu-3d-sentier/jeu.js', 'jeu-3d-sentier/monde.js'], css: 'html #retour { white-space: nowrap; }', pareil: ["OK", "{x} · {x2}"], ignore: ['Prêt pour', '^On y va pour$'], composes: ['^Bonjour ', '^On y va'] });
