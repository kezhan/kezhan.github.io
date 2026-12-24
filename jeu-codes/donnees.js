// L'agence des codes secrets : les dessins et les enquêtes. Lu par le jeu (jeu.js) et par le script de contrôle
// (node verifier.js), qui prouve que chaque enquête a une seule bonne réponse.
(function (racine) {
  'use strict';

  function poly(n, R, r, tour) {
    var p = [], k = r ? n * 2 : n, i, a, ray;
    for (i = 0; i < k; i++) {
      a = Math.PI * 2 * i / k + (tour || 0) - Math.PI / 2; ray = r && i % 2 ? r : R;
      p.push((50 + ray * Math.cos(a)).toFixed(1) + ',' + (50 + ray * Math.sin(a)).toFixed(1));
    }
    return '<polygon points="' + p.join(' ') + '"/>';
  }
  var B = ' class="b"';   // un détail clair, dessiné par-dessus

  // Chaque dessin a une forme ET une couleur qui vont toujours ensemble : la couleur ne décide jamais seule.
  // sens : true si le dessin n'est pas symétrique (on peut le retourner pour faire un intrus).
  var GLYPHES = {
    rond:       { n: 'le rond', c: '#e5503f', d: '<circle cx="50" cy="50" r="38"/>' },
    carre:      { n: 'le carré', c: '#3b7bd6', d: '<rect x="15" y="15" width="70" height="70" rx="8"/>' },
    triangle:   { n: 'le triangle', c: '#2ea36c', d: '<path d="M50 12 90 84H10z"/>' },
    etoile:     { n: 'l’étoile', c: '#f2b01e', d: poly(5, 42, 18) },
    coeur:      { n: 'le cœur', c: '#e7639c', d: '<path d="M50 85C12 58 8 32 27 21c11-6 20 0 23 9 3-9 12-15 23-9 19 11 15 37-23 64z"/>' },
    lune:       { n: 'la lune', c: '#8468d4', sens: true, d: '<path d="M62 10A41 41 0 1 0 90 66 33 33 0 0 1 62 10z"/>' },
    losange:    { n: 'le losange', c: '#19a7b8', d: '<path d="M50 8 86 50 50 92 14 50z"/>' },
    goutte:     { n: 'la goutte', c: '#4aa3ea', d: '<path d="M50 9C50 9 19 45 19 62a31 31 0 0 0 62 0C81 45 50 9 50 9z"/>' },
    eclair:     { n: 'l’éclair', c: '#f08a24', sens: true, d: '<path d="M60 7 22 56h23l-8 37 41-52H55z"/>' },
    fleur:      { n: 'la fleur', c: '#d85bb5', d: '<circle cx="50" cy="26" r="15"/><circle cx="73" cy="43" r="15"/><circle cx="64" cy="70" r="15"/><circle cx="36" cy="70" r="15"/><circle cx="27" cy="43" r="15"/><circle' + B + ' cx="50" cy="51" r="11"/>' },
    nuage:      { n: 'le nuage', c: '#7f93b8', d: '<path d="M27 76a18 18 0 0 1 0-36 24 24 0 0 1 44-6 21 21 0 0 1 4 42z"/>' },
    cle:        { n: 'la clé', c: '#a4552b', sens: true, d: '<circle cx="29" cy="50" r="20"/><circle' + B + ' cx="27" cy="50" r="7"/><path d="M47 45h44v11h-8v11H73V56H47z"/>' },
    poisson:    { n: 'le poisson', c: '#1fb39a', sens: true, d: '<ellipse cx="43" cy="50" rx="32" ry="22"/><path d="M70 50 93 29v42z"/><circle' + B + ' cx="27" cy="44" r="5"/>' },
    champignon: { n: 'le champignon', c: '#d9533b', d: '<path d="M10 54a40 40 0 0 1 80 0z"/><rect x="38" y="54" width="24" height="33" rx="8"/><circle' + B + ' cx="34" cy="38" r="6"/><circle' + B + ' cx="60" cy="30" r="5"/>' },
    feuille:    { n: 'la feuille', c: '#5bab3e', sens: true, d: '<path d="M14 86C14 41 44 14 88 12 86 56 60 86 14 86z"/><path class="t" d="M24 76 66 34"/>' },
    soleil:     { n: 'le soleil', c: '#f4a81c', d: '<circle cx="50" cy="50" r="21"/><path class="r" d="M50 8v12M50 80v12M8 50h12M80 50h12M20 20l9 9M71 71l9 9M80 20l-9 9M29 71l-9 9"/>' },
    croix:      { n: 'la croix', c: '#e04848', d: '<path d="M38 12h24v26h26v24H62v26H38V62H12V38h26z"/>' },
    hexagone:   { n: 'l’hexagone', c: '#3f9c8f', d: poly(6, 42, 0, Math.PI / 6) },
    fleche:     { n: 'la flèche', c: '#5a78d8', sens: true, d: '<path d="M8 40h48V20l38 30-38 30V60H8z"/>' },
    maison:     { n: 'la maison', c: '#b56a3c', d: '<path d="M50 10 92 47H80v41H20V47H8z"/><rect' + B + ' x="42" y="60" width="16" height="28"/>' },
    anneau:     { n: 'l’anneau', c: '#e5503f', d: '<circle cx="50" cy="50" r="38"/><circle' + B + ' cx="50" cy="50" r="17"/>' },
    sablier:    { n: 'le sablier', c: '#9a6b4b', d: '<path d="M18 10h64L57 50l25 40H18l25-40z"/>' },
    zigzag:     { n: 'le zigzag', c: '#3aa0c8', d: '<path class="r" style="stroke-width:13" d="M10 66 30 34l20 32 20-32 20 32"/>' },
    trefle:     { n: 'le trèfle', c: '#3d9a4a', d: '<circle cx="50" cy="30" r="19"/><circle cx="31" cy="56" r="19"/><circle cx="69" cy="56" r="19"/><path d="M45 56h10l6 34H39z"/>' },
    cloche:     { n: 'la cloche', c: '#e0a020', d: '<path d="M50 10c-22 0-24 30-28 52l-10 13h76L78 62C74 40 72 10 50 10z"/><circle cx="50" cy="84" r="8"/>' },
    escalier:   { n: 'l’escalier', c: '#7d70c2', sens: true, d: '<path d="M10 90V66h26V42h26V18h28v72z"/>' }
  };

  // L'alphabet en dessins (code des symboles) : une lettre, un dessin.
  var SYMBOLES = {
    A: 'etoile', B: 'maison', C: 'lune', D: 'carre', E: 'rond', F: 'fleche', G: 'goutte', H: 'hexagone', I: 'eclair',
    J: 'champignon', K: 'cle', L: 'triangle', M: 'nuage', N: 'coeur', O: 'soleil', P: 'poisson', Q: 'anneau', R: 'croix',
    S: 'losange', T: 'fleur', U: 'feuille', V: 'sablier', W: 'zigzag', X: 'escalier', Y: 'trefle', Z: 'cloche'
  };

  var MORSE = {
    A: '.-', B: '-...', C: '-.-.', D: '-..', E: '.', F: '..-.', G: '--.', H: '....', I: '..', J: '.---', K: '-.-', L: '.-..',
    M: '--', N: '-.', O: '---', P: '.--.', Q: '--.-', R: '.-.', S: '...', T: '-', U: '..-', V: '...-', W: '.--', X: '-..-',
    Y: '-.--', Z: '--..'
  };

  // Le carré de Polybe : ligne puis colonne. Le W n'y a pas de place (25 cases) : aucun message ne s'en sert.
  var CARRE = 'ABCDEFGHIJKLMNOPQRSTUVXYZ';

  var Q = null;   // la case à trouver dans une suite

  var QUATRE = [
    { titre: 'Le collier de la reine', etapes: [
      { type: 'suite', p: 2, ligne: ['rond', 'carre', 'rond', 'carre', 'rond', Q], choix: ['triangle', 'carre', 'rond'], reponse: 'carre' },
      { type: 'suite', p: 2, ligne: ['etoile', 'lune', 'etoile', 'lune', 'etoile', 'lune', Q], choix: ['lune', 'coeur', 'etoile'], reponse: 'etoile' }
    ] },
    { titre: 'Qui s’est déguisé ?', etapes: [
      { type: 'intrus', cartes: [{ g: 'etoile' }, { g: 'etoile' }, { g: 'lune' }, { g: 'etoile' }], reponse: 2 },
      { type: 'intrus', cartes: [{ g: 'coeur' }, { g: 'coeur' }, { g: 'coeur' }, { g: 'losange' }, { g: 'coeur' }], reponse: 3 }
    ] },
    { titre: 'Le coffre aux biscuits', etapes: [
      { type: 'coffre', code: ['cle', 'etoile', 'poisson'], touches: ['etoile', 'poisson', 'cle', 'lune'] },
      { type: 'coffre', code: ['soleil', 'coeur', 'soleil'], touches: ['coeur', 'nuage', 'soleil', 'fleur'] }
    ] },
    { titre: 'Les traces de pas', etapes: [
      { type: 'suite', p: 3, ligne: ['coeur', 'coeur', 'nuage', 'coeur', 'coeur', 'nuage', 'coeur', Q], choix: ['nuage', 'coeur', 'soleil'], reponse: 'coeur' },
      { type: 'suite', p: 3, ligne: ['triangle', 'rond', 'rond', 'triangle', 'rond', 'rond', Q], choix: ['rond', 'carre', 'triangle'], reponse: 'triangle' }
    ] },
    { titre: 'Le poisson pressé', etapes: [
      { type: 'intrus', cartes: [{ g: 'poisson' }, { g: 'poisson', t: 0.55 }, { g: 'poisson' }, { g: 'poisson' }], reponse: 1 },
      { type: 'intrus', cartes: [{ g: 'poisson' }, { g: 'poisson' }, { g: 'poisson' }, { g: 'poisson', s: -1 }], reponse: 3 }
    ] },
    { titre: 'Le coffre du capitaine', etapes: [
      { type: 'coffre', code: ['poisson', 'goutte', 'nuage', 'poisson'], touches: ['nuage', 'poisson', 'soleil', 'goutte', 'feuille'] },
      { type: 'coffre', code: ['maison', 'cle', 'fleur', 'lune'], touches: ['lune', 'fleur', 'maison', 'etoile', 'cle'] }
    ] },
    { titre: 'La guirlande de la fête', etapes: [
      { type: 'suite', p: 3, ligne: ['rond', 'carre', 'triangle', 'rond', 'carre', 'triangle', 'rond', Q], choix: ['triangle', 'rond', 'carre'], reponse: 'carre' },
      { type: 'suite', p: 3, ligne: ['fleur', 'feuille', 'soleil', 'fleur', Q, 'soleil', 'fleur', 'feuille'], choix: ['soleil', 'feuille', 'fleur'], reponse: 'feuille' }
    ] },
    { titre: 'Le bal masqué', etapes: [
      { type: 'intrus', cartes: [{ g: 'anneau' }, { g: 'rond' }, { g: 'rond' }, { g: 'rond' }], reponse: 0 },
      { type: 'intrus', cartes: [{ g: 'fleche' }, { g: 'fleche' }, { g: 'fleche', s: -1 }, { g: 'fleche' }, { g: 'fleche' }], reponse: 2 }
    ] },
    { titre: 'Le train des indices', etapes: [
      { type: 'suite', p: 2, ligne: ['carre', 'coeur', 'carre', Q, 'carre', 'coeur'], choix: ['coeur', 'carre', 'rond'], reponse: 'coeur' },
      { type: 'suite', p: 4, ligne: ['lune', 'lune', 'etoile', 'etoile', 'lune', 'lune', 'etoile', Q], choix: ['lune', 'etoile', 'soleil'], reponse: 'etoile' }
    ] },
    { titre: 'Le grand coffre de l’agence', etapes: [
      { type: 'suite', p: 3, ligne: ['cle', 'cle', 'etoile', 'cle', 'cle', 'etoile', 'cle', 'cle', Q], choix: ['cle', 'coeur', 'etoile'], reponse: 'etoile' },
      { type: 'intrus', cartes: [{ g: 'lune' }, { g: 'lune' }, { g: 'lune' }, { g: 'lune' }, { g: 'lune', s: -1 }], reponse: 4 },
      { type: 'coffre', code: ['cle', 'lune', 'etoile', 'poisson', 'coeur'], touches: ['coeur', 'etoile', 'cle', 'soleil', 'lune', 'poisson'] }
    ] }
  ];

  var SEPT = [
    { titre: 'Le mot dans le poulailler', etapes: [
      { type: 'symboles', clair: 'LA POULE DANSE LE ROCK', legende: 'ACDEIKLNOPRSTU',
        dit: 'Un mot en dessins traîne dans le poulailler. Chaque dessin cache une lettre : regarde la clé !',
        chute: 'Voilà pourquoi les œufs sont tout secoués !',
        variantes: [{ clair: 'LE COQ CHANTE DU RAP', legende: 'ACDEHLNOPQRSTU', chute: 'Voilà pourquoi les poules se bouchent les oreilles !' },
          { clair: 'LE POUSSIN FAIT DU SKI', legende: 'ADEFIKLNOPRSTU', chute: 'Voilà pourquoi il y a de la paille partout !' }] }
    ] },
    { titre: 'Le cadenas du vestiaire', etapes: [
      { type: 'nombres', termes: [3, 6, 9, 12], reponse: 15, sauts: ['+3', '+3', '+3', '+3'],
        dit: 'Le cadenas veut le nombre qui suit. Cherche la règle : que fait-on à chaque bond ?',
        chute: 'Clic ! On ajoute 3 à chaque fois.',
        variantes: [{ termes: [2, 4, 6, 8], reponse: 10, sauts: ['+2', '+2', '+2', '+2'], chute: 'Clic ! On ajoute 2 à chaque fois.' },
          { termes: [5, 10, 15, 20], reponse: 25, sauts: ['+5', '+5', '+5', '+5'], chute: 'Clic ! On ajoute 5 à chaque fois.' },
          { termes: [4, 8, 12, 16], reponse: 20, sauts: ['+4', '+4', '+4', '+4'], chute: 'Clic ! On ajoute 4 à chaque fois.' }] }
    ] },
    { titre: 'Le reflet dans l’aquarium', etapes: [
      { type: 'miroir', clair: 'UN POISSON EN PYJAMA',
        dit: 'Ce message est écrit comme dans un miroir. Lis-le à l’envers, de droite à gauche !',
        chute: 'Il est prêt pour aller au lit… de la rivière.',
        variantes: [{ clair: 'UN CRABE AVEC UN CHAPEAU', chute: 'Très chic, pour marcher de travers.' },
          { clair: 'UNE TORTUE EN PATINS', chute: 'Cette fois, elle va gagner la course.' }] }
    ] },
    { titre: 'Défi : le coffre à trois chiffres', etapes: [
      { type: 'deduction', symboles: ['1', '2', '3', '4', '5', '6'], code: ['5', '4', '6'],
        indices: [{ essai: ['1', '2', '3'], bien: 0, mal: 0 }, { essai: ['4', '5', '6'], bien: 1, mal: 2 }, { essai: ['5', '1', '2'], bien: 1, mal: 0 }],
        dit: 'Trois chiffres différents ouvrent le coffre. Un autre agent a déjà fait trois essais : sers-toi de ses indices.',
        chute: 'Dans le coffre : la réserve secrète de croquettes du commissaire.',
        variantes: [{ code: ['5', '2', '6'], indices: [{ essai: ['4', '1', '6'], bien: 1, mal: 0 }, { essai: ['2', '6', '5'], bien: 0, mal: 3 }, { essai: ['5', '3', '4'], bien: 1, mal: 0 }] },
          { code: ['5', '6', '3'], indices: [{ essai: ['2', '4', '3'], bien: 1, mal: 0 }, { essai: ['3', '2', '1'], bien: 0, mal: 1 }, { essai: ['5', '2', '1'], bien: 1, mal: 0 }] }] }
    ] },
    { titre: 'La roue du facteur', etapes: [
      { type: 'cesar', clair: 'MON CHIEN RONFLE FORT', cle: 1,
        dit: 'Chaque lettre a glissé d’un cran dans l’alphabet. Tourne la roue : mets le A du milieu sous le B.',
        chute: 'Le facteur n’ose plus sonner.',
        variantes: [{ clair: 'UNE LETTRE POUR LE CHIEN', chute: 'C’est la facture de ses croquettes.' },
          { clair: 'LE CHAT DORT SUR LE COLIS', chute: 'Le facteur attend qu’il se réveille.' }] }
    ] },
    { titre: 'La lampe dans la nuit', etapes: [
      { type: 'morse', clair: 'MIAOU',
        dit: 'Une lampe clignote dans la nuit : c’est du morse ! Un point est court, un trait est long.',
        chute: 'C’était le commissaire Moustache qui réclamait son dîner.',
        variantes: [{ clair: 'DODO', chute: 'C’était le commissaire Moustache : il éteint la lampe et va se coucher.' },
          { clair: 'MIAM', chute: 'C’était le commissaire Moustache : son dîner est enfin servi !' }] }
    ] },
    { titre: 'L’escalier qui grandit', etapes: [
      { type: 'nombres', termes: [1, 2, 4, 7, 11], reponse: 16, sauts: ['+1', '+2', '+3', '+4', '+5'],
        dit: 'Attention, les bonds ne sont pas tous pareils. Regarde comment ils grandissent.',
        chute: 'Les bonds grandissent : +1, +2, +3, +4, puis +5.',
        variantes: [{ termes: [2, 3, 5, 8, 12], reponse: 17, sauts: ['+1', '+2', '+3', '+4', '+5'], chute: 'Les bonds grandissent : +1, +2, +3, +4, puis +5.' },
          { termes: [1, 3, 6, 10, 15], reponse: 21, sauts: ['+2', '+3', '+4', '+5', '+6'], chute: 'Les bonds grandissent : +2, +3, +4, +5, puis +6.' }] }
    ] },
    { titre: 'Qui a pris les bonbons ?', etapes: [
      { type: 'cesar', clair: 'LE VOLEUR EST PAPA', cle: 3,
        dit: 'Cette fois les lettres ont glissé de trois crans. Tourne la roue : mets le A du milieu sous le D.',
        chute: 'Il avait encore du sucre sur la moustache.',
        variantes: [{ clair: 'LE VOLEUR EST MAMIE', chute: 'Elle en avait plein les poches.' },
          { clair: 'LE VOLEUR EST LE CHIEN', chute: 'Il a même mangé les papiers.' }] }
    ] },
    { titre: 'Défi : le coffre à dessins', etapes: [
      { type: 'deduction', symboles: ['etoile', 'lune', 'coeur', 'cle', 'poisson'], code: ['etoile', 'coeur', 'poisson'],
        indices: [{ essai: ['poisson', 'lune', 'cle'], bien: 0, mal: 1 }, { essai: ['etoile', 'cle', 'coeur'], bien: 1, mal: 1 },
          { essai: ['etoile', 'poisson', 'lune'], bien: 1, mal: 1 }],
        dit: 'Le dernier coffre s’ouvre avec trois dessins différents. Lis bien les trois indices.',
        chute: 'À l’intérieur : ton stylo d’agent secret.',
        variantes: [{ code: ['poisson', 'cle', 'coeur'], indices: [{ essai: ['poisson', 'etoile', 'lune'], bien: 1, mal: 0 }, { essai: ['coeur', 'etoile', 'cle'], bien: 0, mal: 2 }, { essai: ['lune', 'coeur', 'etoile'], bien: 0, mal: 1 }] },
          { code: ['poisson', 'lune', 'etoile'], indices: [{ essai: ['coeur', 'etoile', 'poisson'], bien: 0, mal: 2 }, { essai: ['poisson', 'coeur', 'lune'], bien: 1, mal: 1 }, { essai: ['poisson', 'cle', 'coeur'], bien: 1, mal: 0 }] }] }
    ] },
    { titre: 'À toi d’écrire !', etapes: [
      { type: 'ecrire', max: 18,
        dit: 'Choisis un code, écris ton message secret, puis fais-le deviner à quelqu’un.',
        chute: 'Ton message est parti. Tu sais coder comme un vrai agent !' }
    ] }
  ];

  // Les grandes enquêtes, de 9 à 12 ans : un second tableau, pour un joueur dont l'âge (ou les réussites) s'y prête.
  var NEUF = [
    { titre: 'Le carré des espions', etapes: [
      { type: 'polybe', clair: 'LE CHAT OUVRE LE FRIGO',
        dit: 'Chaque lettre est cachée derrière deux chiffres : d’abord sa ligne, ensuite sa colonne. Cherche-la dans le carré !',
        chute: 'Voilà donc où passait le jambon.',
        variantes: [{ clair: 'LE HIBOU DORT LA NUIT', chute: 'Il s’est trompé d’horaire.' },
          { clair: 'LA VACHE JOUE AU LOTO', chute: 'Elle a gagné une botte de foin.' }] }
    ] },
    { titre: 'Les bonds du kangourou', etapes: [
      { type: 'nombres', termes: [4, 9, 7, 12, 10], reponse: 15, sauts: ['+5', '−2', '+5', '−2', '+5'],
        dit: 'Ce kangourou saute en avant, puis recule un peu. Quel est le nombre suivant ?', chute: 'Deux bonds différents, l’un après l’autre : il fallait les suivre tous les deux.',
        variantes: [{ termes: [2, 8, 5, 11, 8], reponse: 14, sauts: ['+6', '−3', '+6', '−3', '+6'] }, { termes: [1, 8, 5, 12, 9], reponse: 16, sauts: ['+7', '−3', '+7', '−3', '+7'] }] },
      { type: 'nombres', termes: [1, 2, 3, 5, 8], reponse: 13, sauts: ['+1', '+1', '+2', '+3', '+5'],
        dit: 'Ici, chaque nombre se fabrique avec les deux qui le précèdent. Trouve comment !', chute: 'On ajoute les deux derniers nombres pour avoir le suivant. C’est la suite de Fibonacci.',
        variantes: [{ termes: [2, 3, 5, 8, 13], reponse: 21, sauts: ['+1', '+2', '+3', '+5', '+8'] }, { termes: [3, 4, 7, 11, 18], reponse: 29, sauts: ['+1', '+3', '+4', '+7', '+11'] }] }
    ] },
    { titre: 'La grille du facteur', etapes: [
      { type: 'grille', lignes: 4, clair: 'RENDEZ VOUS SOUS LE PONT',
        dit: 'Toutes les lettres sont là, mais la grille ne se lit pas de gauche à droite. Trouve dans quel sens la lire !',
        chute: 'Prends des bottes : la rivière déborde.',
        variantes: [{ clair: 'LE TRESOR EST SOUS LE LIT', chute: 'On y a surtout trouvé des chaussettes.' },
          { clair: 'LA CLE EST DANS LE GATEAU', chute: 'Attention à tes dents !' }] }
    ] },
    { titre: 'Le coffre à quatre chiffres', etapes: [
      { type: 'deduction', symboles: ['1', '2', '3', '4', '5', '6'], code: ['3', '5', '4', '1'], indices: [{ essai: ['4', '6', '1', '3'], bien: 0, mal: 3 }, { essai: ['5', '3', '2', '1'], bien: 1, mal: 2 }, { essai: ['5', '2', '3', '6'], bien: 0, mal: 2 }, { essai: ['3', '5', '1', '2'], bien: 2, mal: 1 }],
        dit: 'Quatre chiffres différents ouvrent ce coffre. Croise les quatre essais : chacun est utile.', chute: 'Dans le coffre : la recette secrète des croquettes.',
        variantes: [{ code: ['1', '2', '3', '5'], indices: [{ essai: ['2', '3', '5', '1'], bien: 0, mal: 4 }, { essai: ['2', '4', '1', '5'], bien: 1, mal: 2 }, { essai: ['2', '3', '6', '5'], bien: 1, mal: 2 }, { essai: ['5', '6', '2', '3'], bien: 0, mal: 3 }] },
          { code: ['2', '4', '5', '3'], indices: [{ essai: ['6', '4', '3', '2'], bien: 1, mal: 2 }, { essai: ['2', '1', '5', '6'], bien: 2, mal: 0 }, { essai: ['1', '5', '2', '6'], bien: 0, mal: 2 }, { essai: ['1', '5', '3', '4'], bien: 0, mal: 3 }] }] }
    ] },
    { titre: 'La roue sans clé', etapes: [
      { type: 'cesar', clair: 'AGENT ZERO DORT DEBOUT', cle: 5, connu: 'AGENT',
        dit: 'Personne ne connaît la clé ! Un seul indice : le premier mot est AGENT. À toi de régler la roue.',
        chute: 'C’est pratique, dans le bus.',
        variantes: [{ clair: 'AGENT ZERO A PEUR DU NOIR', cle: 11, chute: 'Il dort avec sa lampe de poche.' },
          { clair: 'AGENT ZERO MANGE LE PLAN', cle: 8, chute: 'Au moins, personne ne le volera.' }] }
    ] },
    { titre: 'Les cinq lampes', etapes: [
      { type: 'binaire', clair: 'SOURIS',
        dit: 'Les lampes valent 16, 8, 4, 2 et 1. Ajoute celles qui sont allumées : tu obtiens le numéro de la lettre.',
        chute: 'Le commissaire Moustache est déjà parti en courant. Les ordinateurs comptent comme ces lampes : c’est le binaire.',
        variantes: [{ clair: 'FROMAGE', chute: 'La souris a laissé un mot d’excuse. Les ordinateurs comptent comme ces lampes : c’est le binaire.' },
          { clair: 'PATATE', chute: 'C’était la liste des courses du commissaire. Les ordinateurs comptent comme ces lampes : c’est le binaire.' }] }
    ] },
    { titre: 'La machine à doubler', etapes: [
      { type: 'nombres', termes: [1, 3, 7, 15], reponse: 31, sauts: ['+2', '+4', '+8', '+16'],
        dit: 'Les bonds grandissent très vite. Compare chaque bond avec le précédent.', chute: 'Chaque bond est le double du bond d’avant.',
        variantes: [{ termes: [2, 5, 11, 23], reponse: 47, sauts: ['+3', '+6', '+12', '+24'] }, { termes: [3, 5, 9, 17], reponse: 33, sauts: ['+2', '+4', '+8', '+16'] }] },
      { type: 'nombres', termes: [1, 4, 9, 16], reponse: 25, sauts: ['+3', '+5', '+7', '+9'],
        dit: 'Regarde les bonds : ils grandissent toujours pareil. Quel nombre arrive ensuite ?', chute: 'Les bonds grandissent de 2 à chaque fois.',
        variantes: [{ termes: [4, 9, 16, 25], reponse: 36, sauts: ['+5', '+7', '+9', '+11'] }, { termes: [2, 5, 10, 17], reponse: 26, sauts: ['+3', '+5', '+7', '+9'] }] }
    ] },
    { titre: 'Le mot-clé', etapes: [
      { type: 'vigenere', clair: 'TOP SECRET', mot: 'BAC',
        dit: 'La clé est un mot ! Chacune de ses lettres règle la roue pour une lettre du message. Arrivé au bout du mot, on recommence.',
        chute: 'Tellement secret que personne ne s’en souvient.',
        variantes: [{ clair: 'MISSION GATEAU', mot: 'BEC', chute: 'Il n’en reste que des miettes.' },
          { clair: 'PLAN DES CREPES', mot: 'CAFE', chute: 'Apporte la confiture !' }] }
    ] },
    { titre: 'Le coffre du musée', etapes: [
      { type: 'deduction', symboles: ['etoile', 'lune', 'coeur', 'cle', 'poisson', 'maison'], code: ['maison', 'coeur', 'lune', 'poisson'], indices: [{ essai: ['poisson', 'maison', 'lune', 'cle'], bien: 1, mal: 2 }, { essai: ['lune', 'maison', 'etoile', 'poisson'], bien: 1, mal: 2 }, { essai: ['poisson', 'coeur', 'maison', 'etoile'], bien: 1, mal: 2 }, { essai: ['coeur', 'etoile', 'poisson', 'maison'], bien: 0, mal: 3 }],
        dit: 'Quatre dessins différents, quatre essais ratés. Cherche ce qui est impossible, puis ce qui est sûr.', chute: 'À l’intérieur : le portrait du commissaire, en chaussettes.',
        variantes: [{ code: ['lune', 'maison', 'etoile', 'poisson'], indices: [{ essai: ['coeur', 'etoile', 'lune', 'poisson'], bien: 1, mal: 2 }, { essai: ['cle', 'lune', 'maison', 'etoile'], bien: 0, mal: 3 }, { essai: ['poisson', 'coeur', 'cle', 'lune'], bien: 0, mal: 2 }, { essai: ['cle', 'coeur', 'lune', 'maison'], bien: 0, mal: 2 }] },
          { code: ['poisson', 'lune', 'coeur', 'etoile'], indices: [{ essai: ['poisson', 'coeur', 'lune', 'cle'], bien: 1, mal: 2 }, { essai: ['lune', 'etoile', 'cle', 'coeur'], bien: 0, mal: 3 }, { essai: ['coeur', 'maison', 'cle', 'etoile'], bien: 1, mal: 1 }, { essai: ['etoile', 'cle', 'maison', 'poisson'], bien: 0, mal: 2 }] }] }
    ] },
    { titre: 'Défi : le maître espion', etapes: [
      { type: 'polybe', clair: 'COFFRE',
        dit: 'Le maître espion a laissé trois verrous. Premier verrou : deux chiffres par lettre, la ligne puis la colonne.',
        variantes: [{ clair: 'TIROIR' }, { clair: 'GRENIER' }] },
      { type: 'nombres', termes: [5, 15, 12, 22, 19], reponse: 29, sauts: ['+10', '−3', '+10', '−3', '+10'],
        dit: 'Deuxième verrou : quel nombre vient ensuite ?',
        variantes: [{ termes: [3, 11, 9, 17, 15], reponse: 23, sauts: ['+8', '−2', '+8', '−2', '+8'] }, { termes: [20, 32, 28, 40, 36], reponse: 48, sauts: ['+12', '−4', '+12', '−4', '+12'] }] },
      { type: 'deduction', symboles: ['1', '2', '3', '4', '5', '6'], code: ['6', '1', '4', '5'], indices: [{ essai: ['3', '1', '5', '4'], bien: 1, mal: 2 }, { essai: ['5', '6', '1', '4'], bien: 0, mal: 4 }, { essai: ['2', '5', '4', '6'], bien: 1, mal: 2 }, { essai: ['1', '4', '5', '3'], bien: 0, mal: 3 }],
        dit: 'Dernier verrou ! Quatre chiffres différents, et quatre essais pour les trouver.', chute: 'Le maître espion, c’était le chat du voisin. Quelle enquête !',
        variantes: [{ code: ['2', '1', '4', '6'], indices: [{ essai: ['5', '2', '1', '6'], bien: 1, mal: 2 }, { essai: ['1', '4', '5', '2'], bien: 0, mal: 3 }, { essai: ['4', '5', '6', '1'], bien: 0, mal: 3 }, { essai: ['6', '3', '2', '4'], bien: 0, mal: 3 }] },
          { code: ['1', '6', '3', '2'], indices: [{ essai: ['3', '5', '1', '2'], bien: 1, mal: 2 }, { essai: ['4', '3', '5', '2'], bien: 1, mal: 1 }, { essai: ['3', '4', '2', '5'], bien: 0, mal: 2 }, { essai: ['1', '2', '5', '3'], bien: 1, mal: 2 }] }] }
    ] }
  ];

  // L'âge habituel de chaque enquête : choisit la fiche proposée d'abord à un joueur. À 7 ans et plus, les grandes suivent les premières.
  var AGES = { '4': [3.1, 3.3, 3.5, 3.8, 4.1, 4.3, 4.5, 4.7, 4.9, 5.2],
    '7': [6.1, 6.3, 6.6, 6.8, 7, 7.2, 7.4, 7.6, 7.8, 8, 9.3, 9.5, 9.7, 9.9, 10.1, 10.3, 10.6, 10.9, 11.2, 11.5] };

  // À trois ans : le même jeu en tout petit. Deux réponses, trois cartes, un code de deux dessins, et deux exercices par enquête.
  function petit(q) {
    return { titre: q.titre, memo: q.memo, etapes: q.etapes.slice(0, 2).map(function (e) {
      var a, b, i, o, autres;
      if (e.type === 'suite') {
        a = e.ligne[0]; b = e.ligne.concat(e.choix).filter(function (g) { return g && g !== a; })[0];
        return { type: 'suite', p: 2, ligne: [a, b, a, b, a, null], choix: e.choix.indexOf(e.reponse) % 2 ? [a, b] : [b, a], reponse: b };
      }
      if (e.type === 'intrus') {
        i = e.reponse % 3; a = e.cartes[e.reponse].g; b = e.cartes[e.reponse ? 0 : 1].g;
        if (b === 'fleche') b = 'maison';
        if (a === b || a === 'anneau' || a === 'fleche') a = b === 'etoile' || b === 'croix' ? 'poisson' : 'etoile';
        o = [{ g: b }, { g: b }, { g: b }]; o[i] = { g: a }; return { type: 'intrus', cartes: o, reponse: i };
      }
      o = e.code.slice(0, 2); autres = e.touches.filter(function (g) { return o.indexOf(g) < 0; }).slice(0, o[0] === o[1] ? 2 : 1);
      return { type: 'coffre', code: o, touches: e.touches.filter(function (g) { return o.indexOf(g) >= 0 || autres.indexOf(g) >= 0; }) };
    }) };
  }

  // L'ordre du jeu, du plus simple au plus difficile. « memo » garde la place d'origine : la sauvegarde s'en sert, une réussite déjà notée reste donc la bonne.
  // Les deux coffres à déduire (plusieurs indices à croiser) viennent après les codes et les suites.
  var ORDRE = { '4': [0, 1, 2, 3, 4, 5, 6, 7, 8, 9], '7': [0, 1, 2, 4, 5, 6, 7, 3, 8, 9] };
  QUATRE.forEach(function (q, i) { q.memo = i; }); SEPT.forEach(function (q, i) { q.memo = i; }); NEUF.forEach(function (q, i) { q.memo = i; });
  QUATRE = ORDRE['4'].map(function (i) { return QUATRE[i]; }); SEPT = ORDRE['7'].map(function (i) { return SEPT[i]; });

  // ---------- d'une série à l'autre, les enquêtes changent ----------
  // La série 0 est celle écrite ci-dessus. Ensuite : à 4 ans les dessins, leur ordre et la place de l'intrus sont
  // retirés au sort (la forme de l'exercice, elle, ne change pas : il garde sa seule bonne réponse) ;
  // à 7 ans chaque enquête passe à sa variante suivante. Le tirage dépend seulement de la graine : recharger
  // la page en pleine série redonne les mêmes enquêtes.
  function alea(graine) {
    var s = (graine >>> 0) || 1;
    return function () { s = (s + 0x6D2B79F5) >>> 0; var t = Math.imul(s ^ (s >>> 15), 1 | s); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; };
  }
  function melanger(t, r) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(r() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  // dessins simples à reconnaître pour un enfant de 4 ans ; deux dessins trop proches ne sont jamais tirés ensemble
  var FACILES = ['rond', 'carre', 'triangle', 'etoile', 'coeur', 'lune', 'losange', 'goutte', 'fleur', 'nuage', 'cle', 'poisson', 'champignon', 'feuille', 'soleil', 'maison', 'croix', 'cloche'];
  var PROCHES = [['rond', 'soleil'], ['fleur', 'soleil'], ['goutte', 'feuille'], ['losange', 'carre'], ['etoile', 'croix'], ['cloche', 'champignon']];
  function proches(a, b) { return PROCHES.some(function (p) { return (p[0] === a && p[1] === b) || (p[0] === b && p[1] === a); }); }
  function tirer(n, r, filtre) {
    for (var essai = 0; essai < 200; essai++) {
      var t = melanger(FACILES.filter(filtre || function () { return true; }), r).slice(0, n), ok = true, i, j;
      for (i = 0; i < n; i++) for (j = i + 1; j < n; j++) if (proches(t[i], t[j])) ok = false;
      if (ok) return t;
    }
    return FACILES.slice(0, n);
  }
  function varier(e, graine) {
    var r = alea(graine), vus = [], table = {}, neufs, o = {}, k, i, n, place;
    for (k in e) o[k] = e[k];
    function noter(g) { if (g && vus.indexOf(g) < 0) vus.push(g); }
    function echange() { neufs = tirer(vus.length, r); vus.forEach(function (g, j) { table[g] = neufs[j]; }); }
    if (e.type === 'suite') {
      e.ligne.concat(e.choix).forEach(noter); echange();
      o.ligne = e.ligne.map(function (g) { return g ? table[g] : null; }); o.choix = melanger(e.choix.map(function (g) { return table[g]; }), r); o.reponse = table[e.reponse];
    } else if (e.type === 'coffre') {
      e.touches.forEach(noter); echange();
      o.touches = melanger(e.touches.map(function (g) { return table[g]; }), r);
      // le code garde sa longueur et ses répétitions, dans un autre ordre
      o.code = melanger(e.code.map(function (g) { return table[g]; }), r);
    } else if (e.type === 'intrus') {
      n = e.cartes.length; place = Math.floor(r() * n);
      var a = e.cartes[e.reponse], b = e.cartes[e.reponse === 0 ? 1 : 0], pareil, autre;
      if (a.g !== b.g && !a.t && !a.s && !b.t && !b.s) {            // l'intrus est un autre dessin
        if (proches(a.g, b.g) || a.g === 'anneau' || b.g === 'anneau') { pareil = { g: b.g }; autre = { g: a.g }; }   // une différence fine, voulue : on la garde
        else { neufs = tirer(2, r); pareil = { g: neufs[0] }; autre = { g: neufs[1] }; }
      } else if (a.t || b.t) {                                         // l'intrus est plus petit
        neufs = tirer(1, r); pareil = { g: neufs[0] }; autre = { g: neufs[0], t: a.t || b.t };
      } else {                                                         // l'intrus regarde de l'autre côté
        neufs = tirer(1, r, function (g) { return GLYPHES[g].sens; }); pareil = { g: neufs[0] }; autre = { g: neufs[0], s: -1 };
      }
      o.cartes = []; for (i = 0; i < n; i++) o.cartes.push(i === place ? autre : pareil);
      o.reponse = place;
    }
    return o;
  }
  // les enquêtes de la série n (0, 1, 2…) pour un âge
  function serie(age, n) {
    n = Math.max(0, Math.floor(n) || 0);
    return DONNEES.enquetes[age].map(function (q, i) {
      return { titre: q.titre, memo: q.memo, etapes: q.etapes.map(function (e, j) {
        var o = {}, k, v;
        if (age === '4') return n ? varier(e, n * 7919 + i * 131 + j * 17 + 1) : e;
        v = e.variantes ? [null].concat(e.variantes)[n % (e.variantes.length + 1)] : null;
        for (k in e) if (k !== 'variantes') o[k] = e[k];
        if (v) for (k in v) o[k] = v[k];
        return o;
      }) };
    });
  }

  var DONNEES = { glyphes: GLYPHES, symboles: SYMBOLES, morse: MORSE, carre: CARRE, ages: AGES, petit: petit, enquetes: { '4': QUATRE, '7': SEPT, '9': NEUF }, serie: serie, varier: varier };
  if (typeof module !== 'undefined' && module.exports) module.exports = DONNEES;
  else racine.CODES_DONNEES = DONNEES;
})(typeof window !== 'undefined' ? window : this);
