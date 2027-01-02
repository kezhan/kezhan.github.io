/* Word Island (ile-aux-mots) teaches English, Chinese, German and Luxembourgish, and already shows everything in the language being learned (ile-aux-mots/js/textes.js): index.html marks those parts translate="no".
 * This file opens the page to English, so that what is shared (the way back to the games, the character, the points) follows the language of the site.
 * The words below are not French here: German and Luxembourgish write them the same way, and they must not change. */
Langues.textes("en", "ile-aux-mots", { "Mai": "Mai", "Mars": "Mars", "Rose": "Rose", "rose": "rose", "violet": "violet", "plus": "plus" },
  { pages: ["ile-aux-mots/"], avec: ["ailleurs"], sansManques: true, pareil: ["Mai", "Mars", "Rose", "rose", "violet", "plus"], composes: ["^(Mai|Mars|Rose|rose|violet|plus)$"] });
