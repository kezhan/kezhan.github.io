/* The word hunt (jeu-orthographe) : la page anglaise a son propre cours d'orthographe anglaise (jeu-orthographe/english.js), déjà en anglais.
 * Ici, seulement l'habillage de la page. Le cours de français, offert par un bouton, reste tout entier en français : ses zones portent lang="fr". */
(function () {
  Langues.textes('en', 'jeu-orthographe', {
    "La chasse aux mots": "The word hunt", "La chasse <1>aux mots</1>": "The word <1>hunt</1>", "Mon entraînement": "My training", "ans": "years", "Orthographe et vocabulaire": "Spelling and words",
    "Pépin l’écureuil attrape des mots avec son filet. Viens l’aider à les lire et à les écrire !": "Pépin the squirrel catches words with his net. Come and help him to read them and write them!",
    "Les lettres, les sons, les syllabes": "Letters, sounds and beats", "Écrire les mots sans se tromper": "Spelling words without a slip",
    "Revenir en arrière": "Go back", "Questions de la mission": "Questions in this mission", "Écouter la consigne": "Listen again", "Couper le son": "Turn the sound off",
    "Question suivante": "Next question", "Les mots attrapés": "The words you caught", "Les missions": "The missions", "Les six étapes": "The six steps",
    "Tu as gagné un paquet de cartes !": "You’ve won a pack of cards!", "Ouvrir mon paquet": "Open my pack", "Autre jeu": "Another game", "Mission réussie !": "Mission done!", "Mission suivante": "Next mission"
  }, { avec: ['ecriture'], sources: ['jeu-orthographe/index.html'], ignore: ['^L’orthographe du français$', '^aux mots$', '^La chasse$'] });
})();
