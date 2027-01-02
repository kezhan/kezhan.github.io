/* The circus of words (jeu-grammaire) : la page anglaise a son propre cours de grammaire anglaise (jeu-grammaire/english.js), déjà en anglais.
 * Ici, seulement l'habillage de la page. Le cours de français, offert par un bouton, reste tout entier en français : ses zones portent lang="fr". */
(function () {
  Langues.textes('en', 'jeu-grammaire', {
    "Le cirque des mots": "The circus of words", "Le cirque <1>des mots</1>": "The circus <1>of words</1>", "ans": "years", "Grammaire et conjugaison": "Grammar and verbs",
    "Capucine la renarde prépare le grand spectacle. Sous son chapiteau, ce sont les mots qui font les numéros !": "Capucine the fox is getting the big show ready. In her big top, it’s the words that do the tricks!",
    "Un ou une, les rimes, les contraires": "Rhymes, opposites, one or lots", "Le verbe, le sujet, les accords": "Nouns, verbs and sentences",
    "Revenir au programme du cirque": "Back to the circus programme", "Réécouter la consigne": "Listen again", "Couper le son": "Turn the sound off",
    "Changer de programme": "Change programme", "Le programme": "The programme", "Les six étapes": "The six steps", "Continuer": "Go on",
    "Tu as gagné un paquet de cartes !": "You’ve won a pack of cards!", "Ouvrir mon paquet": "Open my pack", "Numéro suivant": "Next act", "Rejouer": "Play again"
  }, { sources: ['jeu-grammaire/index.html'], ignore: ['^La grammaire du français$', '^des mots$', '^Le cirque$'] });
})();
