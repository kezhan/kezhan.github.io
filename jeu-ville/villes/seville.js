/* Seville: the Giralda, the Torre del Oro, narrow streets that keep their shade and walls of tiles. Everything the game says about this city is here. Facts: outils-jeux/sources.md, « Curiopolis : Séville ». */
export default {
  nom: 'Séville', pays: 'Espagne', iso: 'es', langues: ['es'], restes: ['es', 'es', 'en', 'fr'], gauche: false, centre: [37.3845, -5.9925], regard: [37.38619, -5.99256],
  dit: 'la chaleur et l’ombre, les carreaux et les motifs', hop: 'Hop ! Séville. Ici, l’été, il fait très chaud. Regarde comment la ville se fait de l’ombre.', portail: 'paris', credit: 'Terrain Tiles',
  drapeau: ['0 0 6 4', '<path fill="#AA151B" d="M0 0h6v4H0z"/><path fill="#F1BF00" d="M0 1h6v2H0z"/>'],
  // the Giralda: a tall square shaft, a narrower belfry, a lantern and the weathervane
  dessin: '<path d="M22 58V20h20v38z" fill="#e0b47e" stroke="#1d2340" stroke-width="2.400" stroke-linejoin="round"/><path d="M25 20v-9h14v9z" fill="#f0e2c8" stroke="#1d2340" stroke-width="2.400" stroke-linejoin="round"/><path d="M28 11V6h8v5z" fill="#f0e2c8" stroke="#1d2340" stroke-width="2" stroke-linejoin="round"/><path d="M32 6V2M30 3h4" fill="none" stroke="#1d2340" stroke-width="2" stroke-linecap="round"/><path d="M29 28h6M29 36h6M29 44h6M29 52h6" fill="none" stroke="#1d2340" stroke-width="2" stroke-linecap="round"/>',
  // the large map: [drawing, latitude, longitude, name, year, what to know, the 3D place to visit when there is one]
  monuments: [
    ['tour', 37.38609, -5.99256, 'La Giralda', 1198, 'Une tour de près de 100 mètres. Elle a été finie en 1198 : c’était alors la tour d’une mosquée. Plus tard, on lui a ajouté des cloches et, tout en haut, une girouette de bronze.', ''],
    ['tour', 37.3824, -5.99633, 'La Torre del Oro', 1220, 'Une tour à douze côtés, au bord du fleuve. Elle a été bâtie en 1220 pour surveiller les bateaux qui entraient dans la ville.', '']],
  loin: [],
  // the panels in the street: a small true story where it happened. ou: latitude and longitude ; three answers, ok: the right one
  panneaux: {
    'sev-rampes': { ou: [37.38605, -5.99218], t: 'Une tour sans escalier', q: 'Comment montait-on en haut de la Giralda ?', c: ['À cheval, par des rampes', 'Par un escalier de pierre', 'Par une échelle de bois'], ok: 0, r: 'À cheval ! Dans la tour, il n’y a pas de marches mais des rampes en pente douce, 35 en tout. On pouvait monter sur un cheval ou sur un âne. La tour a été finie en 1198.' },
    'sev-girouette': { ou: [37.38576, -5.99227], t: 'La girouette', q: 'Tout en haut de la Giralda, la statue de bronze sert à…', c: ['Montrer d’où vient le vent', 'Donner l’heure', 'Éclairer la nuit'], ok: 0, r: 'C’est une girouette : elle tourne avec le vent. On l’a posée en 1568. En espagnol, son nom veut dire girouette, et il a donné son nom à toute la tour.' },
    'sev-mosquee': { ou: [37.38513, -5.99267], t: 'Avant la cathédrale', q: 'Qu’y avait-il ici avant la cathédrale ?', c: ['Une mosquée', 'Un palais', 'Un marché'], ok: 0, r: 'Une mosquée. La Giralda était sa tour, et la cour des orangers était sa cour : on s’y lavait les mains et les pieds avant la prière. La cathédrale d’aujourd’hui est la plus grande église gothique du monde.' },
    'sev-oranges': { ou: [37.38594, -5.99395], t: 'Des oranges dans la rue', q: 'Les oranges des rues de Séville sont…', c: ['Amères : on en fait de la marmelade', 'Sucrées : on les mange sur place', 'Sans jus : on n’en fait rien'], ok: 0, r: 'Amères ! On ne les croque pas, on en fait de la marmelade. La ville compte plus de 25 000 orangers. Ils restent verts toute l’année et donnent de l’ombre en été.' },
    'sev-or': { ou: [37.38234, -5.99614], t: 'La tour à douze côtés', q: 'Combien de côtés a la Torre del Oro ?', c: ['Douze', 'Huit', 'Six'], ok: 0, r: 'Douze ! Elle a été bâtie en 1220, au bord du fleuve, pour surveiller les bateaux. Elle mesure environ 36 mètres. Aujourd’hui, c’est un musée de la marine.' },
    // Three plates on heat and shade, tiles and patterns (they were the plates of a mission one read ; the mission is now one that one does: « faire », below).
    'sev-m1': { ou: [37.38630, -5.99007], t: 'La plaque de l’ombre : les rues', q: 'En juillet, à Séville, il fait environ 36 degrés l’après-midi. Les vieilles rues sont étroites. Pourquoi est-ce utile ?', c: ['Les maisons se font de l’ombre', 'Les maisons coûtent moins cher', 'Les voitures roulent moins vite'], ok: 0, r: 'Les maisons se font de l’ombre ! Dans une rue étroite, le soleil touche à peine le sol.' },
    'sev-m2': { ou: [37.38900, -5.99418], t: 'La plaque de l’ombre : les toiles', q: 'L’été, au-dessus de cette rue de boutiques, on tend de grandes toiles d’un toit à l’autre. À quoi servent-elles ?', c: ['À faire de l’ombre', 'À arrêter la pluie', 'À décorer la rue'], ok: 0, r: 'À faire de l’ombre à ceux qui marchent dessous. Une toile tendue au-dessus de la rue, et l’on marche au frais.' },
    'sev-m3': { ou: [37.38466, -5.99225], t: 'La plaque des carreaux', q: 'Sur les murs du palais, des carreaux d’une seule couleur sont coupés en formes, puis assemblés comme un puzzle. Que dessinent-ils ?', c: ['Des motifs qui se répètent', 'Des portraits de rois', 'Des cartes de la ville'], ok: 0, r: 'Des motifs géométriques qui se répètent, sans laisser de trou. Chaque carreau a une seule couleur, et c’est l’assemblage qui fait le dessin. On en fabriquait beaucoup à Triana, de l’autre côté du fleuve.' } },
  // The mission of Seville is one that one DOES (faire.js, GR74): carry an ice cream from the seller's cart to Archimedes, along Calle Mateos Gago. Nothing is asked: in the sun it melts, in the shade it holds.
  // glacier: the cart, on the north side of the lane ; chez: where Archimedes waits, on the south side, in the shade at 9 h and at 13 h. At 5 one carries once, at 13 h ; at 8 and 11 twice, at 9 h then at 13 h:
  // measured in the game (outils/histoires.js, ticket GR74): at 9 h the houses shade the north side of the lane, at 13 h the south side. The ice cream, the seller and the second order are invented.
  jourAn: 172,      // in Seville it is always the 21st of June: the ice-cream mission is a summer's day, and its ways through the shade were laid out under that sun (in winter the shade falls elsewhere and the mission cannot be done)
  faire: { sorte: 'ombre', qui: 'archimede', nom: 'Archimède', fait: 'seville-ombre', glacier: [37.386121, -5.991064], chez: [37.386065, -5.991522], heures: [[13], [9, 13], [9, 13]],
    textes: {
      demande: 'Quelle chaleur ! Je rêve d’une glace. Le glacier est là-bas, sous son parasol rouge et blanc. Tu m’en apportes une ? Je t’attends ici, à l’ombre.',
      encore: 'Le glacier t’en donne une autre. Je t’attends ici, à l’ombre.', deja: 'Merci encore pour la glace ! Quand le soleil tape, je reste à l’ombre.',
      barre: 'Pour Archimède', barreGlacier: 'Retourne au glacier',
      prise0: 'Voilà ta glace ! Porte-la à Archimède. Elle n’aime pas le soleil.', prise: 'Voilà ta glace. Porte-la à Archimède avant qu’elle ne fonde.',
      prise13: 'Il est 13 heures. Voilà ta glace. Regarde bien où est l’ombre, maintenant.', prise13b: 'Il est 13 heures. Voilà ta glace.',
      coule0: 'Elle coule ! Le soleil la fait fondre. Vite, à l’ombre !', coule: 'Elle coule : le soleil la fait fondre.', tient: 'À l’ombre, elle ne coule presque plus.',
      fondue0: 'Oh ! Toute la glace a fondu au soleil. Retourne voir le glacier : il t’en donne une autre. Cette fois, marche dans l’ombre.', fondue: 'Toute la glace a fondu au soleil. Le glacier t’en donne une autre. Par où passer pour qu’elle tienne ?',
      merci: 'Ma glace ! Merci !', resteBeaucoup: 'Elle est presque entière : tu as marché à l’ombre.', restePeu: 'Il en reste un peu : elle a pris du soleil en chemin.',
      regle: 'Quand le soleil tape fort, fais comme la glace : cherche l’ombre.',
      merci1: 'Ce matin, tu as trouvé l’ombre. Apporte-m’en une autre à 13 heures : on verra si l’ombre est restée là.', oui: 'D’accord', plusTard: 'Plus tard… Il est 13 heures.',
      fin1: 'Ce matin, l’ombre des maisons était d’un côté de la rue. À 13 heures, elle est en face : le soleil avance dans le ciel, et les ombres tournent avec lui.',
      mesure9: 'Glace restante à 9 heures :', mesure13: 'À 13 heures :', pari: 'J’en voudrais une autre à 13 heures. À ton avis, l’ombre sera-t-elle au même endroit que ce matin ?', pariMeme: 'Au même endroit', pariAilleurs: 'Ailleurs',
      tourne: 'Entre 9 heures et 13 heures, le soleil a avancé dans le ciel : l’ombre des maisons a changé de côté, et le bon chemin aussi.',
      pariJuste: 'Ton pari était le bon.', pariFaux: 'Ton pari disait l’inverse : maintenant, tu l’as vu de tes yeux.', cadran: 'Chez toi, regarde l’ombre d’un arbre le matin, puis l’après-midi : elle aura tourné.' } },
  // where the names of the streets come from: r the names (as in seville-rues.json), q, c, ok, d what is told, p one step further
  rues: [
    { r: ['Calle Sierpes'], q: 'L’été, que tend-on au-dessus de cette rue ?', c: ['De grandes toiles', 'Des lampions', 'Des branches de palmier'], ok: 0, d: 'De grandes toiles, d’un toit à l’autre.', p: 'Dessous, on fait ses courses à l’ombre.' }]
};
