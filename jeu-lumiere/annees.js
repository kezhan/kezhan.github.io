// Le phare et les ombres : six étapes, une par année d'école (K52). Chargé après grands.js ; node jeu-lumiere/verifier.js le relit.
// Un défi garde pour toujours sa série (4, 7 ou 9) et son numéro : c'est ainsi que la progression est enregistrée. Les nouveaux vont à la fin d'une série.
// Les nouveaux défis, tous à faire avec le doigt (dessin : gestes.js) :
//   chercher  une pièce noire et une lampe ; caisses : dégager le chemin du rayon ; ranger : glisser chaque chose à sa place
//   trous     des plaques percées à aligner ; symetrie : l'image dans un miroir, sur un quadrillage ; stenope : la chambre noire
(function (racine, fabrique) {
  if (typeof module === 'object' && module.exports) module.exports = fabrique(require('./lumiere.js'), (require('./grands.js'), require('./defis.js')));
  else fabrique(racine.Lum, racine.Defis);
})(this, function (Lum, D) {
  'use strict';
  function entre(alea, a, b) { return a + Math.floor(alea() * (b - a + 1)); }
  function melange(t, alea) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var k = Math.floor(alea() * (i + 1)), x = t[i]; t[i] = t[k]; t[k] = x; } return t; }

  D['4'].push(
    { type: 'chercher', titre: 'Dans le noir', dire: 'Promène la lampe et trouve les quatre animaux.',
      betes: ['lapin', 'chat', 'ours', 'canard'], places: [[170, 250], [390, 235], [610, 245], [830, 235], [200, 440], [420, 455], [640, 445], [850, 430]], poses: [],
      preparer: function (d, mots, alea) { var p = melange(d.places, alea); d.poses = melange(d.betes, alea).map(function (b, i) { return { b: b, x: p[i][0] + entre(alea, -22, 22), y: p[i][1] + entre(alea, -18, 18) }; }); },
      aides: { defaut: 'La lampe éclaire seulement là où tu la diriges. Pose ton doigt sur la lumière et promène-la partout.' },
      bravo: 'Tu les as tous trouvés ! Sans lumière, nos yeux ne voient rien.' },
    { type: 'caisses', titre: 'Le chemin de la lumière', dire: 'Pousse les caisses pour laisser passer la lumière !',
      lampe: { x: 120, y: 300, a: 0 }, cible: { x: 800, y: 300, r: 46 }, caisse: [96, 112], caisses: [[285, 300], [440, 290], [595, 310]],
      preparer: function (d, mots, alea) { d.caisses = [285, 440, 595].map(function (x) { return [x + entre(alea, -25, 25), 300 + entre(alea, -32, 32)]; }); },
      aides: { defaut: 'Une caisse est encore sur le chemin de la lumière. Glisse-la en haut ou en bas.' },
      bravo: 'La lumière passe ! Elle va tout droit, et une caisse suffit à l’arrêter.' },
    { type: 'ranger', mode: 'ombres', titre: 'Chacun son ombre', dire: 'Glisse chaque chose sur son ombre.',
      formes: ['lapin', 'chat', 'ours', 'canard', 'maison', 'sapin'], choses: ['lapin', 'chat', 'ours', 'canard'], cibles: ['ours', 'canard', 'lapin', 'chat'],
      preparer: function (d, mots, alea) { d.choses = melange(['chat', 'ours'].concat(melange(['lapin', 'canard', 'maison', 'sapin'], alea).slice(0, 2)), alea); do { d.cibles = melange(d.choses, alea); } while (d.cibles.some(function (x, i) { return x === d.choses[i]; })); },
      aides: { defaut: 'Glisse une image du bas jusque sur une ombre. L’ombre a le même contour que la chose.' },
      bravo: 'Chaque chose a retrouvé son ombre ! L’ombre a le même contour, mais elle est toute noire.' });

  D['7'].push(
    { type: 'ranger', mode: 'sources', titre: 'Qui fabrique de la lumière ?', dire: 'Glisse dans la bonne boîte : ce qui fabrique sa lumière, et ce qui renvoie celle des autres.',
      boites: [['source', 'Fabrique sa lumière'], ['eclaire', 'Renvoie la lumière']], formes: { soleil: 'source', bougie: 'source', luciole: 'source', etoile: 'source', lune: 'eclaire', miroir: 'eclaire', reflecteur: 'eclaire', livre: 'eclaire' },
      choses: ['soleil', 'lune', 'bougie', 'miroir', 'luciole', 'reflecteur'],
      preparer: function (d, mots, alea) { d.choses = melange(['lune'].concat(melange(['soleil', 'bougie', 'luciole', 'etoile'], alea).slice(0, 3), melange(['miroir', 'reflecteur', 'livre'], alea).slice(0, 2)), alea); },
      aides: { defaut: 'Imagine une pièce toute noire : est-ce que cette chose brillerait encore, sans aucune autre lumière ?',
        soleil: 'Le Soleil est une énorme boule brûlante : il fabrique sa lumière, et il éclaire tous les autres.', bougie: 'La flamme d’une bougie brille toute seule dans le noir : elle fabrique sa lumière.', luciole: 'La luciole brille la nuit : son ventre fabrique de la lumière !', etoile: 'Une étoile est un soleil très lointain : elle fabrique sa lumière.',
        lune: 'La Lune est une boule de roche. Elle ne brille pas toute seule : elle renvoie la lumière du Soleil.', miroir: 'Dans une pièce toute noire, un miroir ne brille pas. Il renvoie seulement la lumière qui arrive.', reflecteur: 'Le réflecteur du vélo brille quand les phares d’une voiture l’éclairent : il renvoie leur lumière.', livre: 'Dans le noir, on ne peut pas lire un livre : il faut une lampe pour l’éclairer.' },
      bravo: 'Le Soleil, une flamme, une luciole fabriquent leur lumière : ce sont des sources. La Lune renvoie la lumière du Soleil. Presque tout ce que l’on voit fait comme elle : il faut l’éclairer pour le voir.' },
    { type: 'trous', titre: 'Les trois plaques percées', dire: 'Glisse les plaques, l’une après l’autre, pour que la lumière passe par les trois trous.',
      lampe: { x: 110, y: 400 }, cible: { x: 830, y: 210, r: 40 }, plaques: [290, 465, 640], trou: 20, hauts: [180, 440, 160],
      preparer: function (d, mots, alea) {
        var monte = alea() < 0.5, a = entre(alea, 380, 430), b = entre(alea, 190, 240); d.lampe.y = monte ? a : b; d.cible.y = monte ? b : a;
        d.hauts = d.plaques.map(function (x) { var y; do { y = entre(alea, 130, 440); } while (Math.abs(y - D.ligne(d, x)) < 75); return y; });
      },
      aides: { defaut: 'Commence par la plaque la plus proche de la lampe. La tache de lumière montre où mettre le trou de la plaque suivante.' },
      bravo: 'Les trois trous sont sur une même ligne droite. C’est une preuve : la lumière va tout droit, elle ne fait pas de détour pour trouver un trou.' });

  D['9'].push(
    { type: 'symetrie', titre: 'L’image dans le miroir', dire: 'La bougie est devant le miroir. Glisse son image à l’endroit où on la voit, derrière le miroir.',
      depart: [13, 7], etapes: [{ axe: 'debout', objet: [4, 2], bravo: 'Oui : l’image est aussi loin derrière le miroir que la bougie est devant.', dire: 'Maintenant le miroir est couché, comme l’eau d’un lac. Où voit-on l’image ?' },
        { axe: 'couche', objet: [5, 2], bravo: 'Dans l’eau calme d’un lac, l’image des arbres est à l’envers, aussi profonde que l’arbre est haut.', dire: 'Dernier miroir : il est penché. Place l’image de la bougie.' },
        { axe: 'penche', objet: [6, 6] }],
      preparer: function (d, mots, alea) {
        d.etapes[0].objet = [entre(alea, 2, 6), entre(alea, 1, 6)]; d.etapes[1].objet = [entre(alea, 2, 13), entre(alea, 1, 3)];
        var q; do { q = [entre(alea, 5, 11), entre(alea, 1, 7)]; } while (Math.abs(q[0] - 8 - (q[1] - 4)) < 2); d.etapes[2].objet = q;
        do { d.depart = [entre(alea, 9, 15), entre(alea, 1, 7)]; } while (D.regles.symetrie('debout', d.etapes[0].objet, d.depart).gagne);
      },
      aides: { debout: 'L’image est aussi loin derrière le miroir que la bougie est devant, et à la même hauteur. Compte les carreaux.', couche: 'Descends tout droit de la bougie jusqu’au miroir en comptant les carreaux, puis compte-en autant de l’autre côté.', penche: 'Pour aller au miroir penché, avance en diagonale d’un coin de carreau à l’autre. Puis fais autant de diagonales derrière.' },
      bravo: 'L’image est le symétrique de la bougie : même distance, de l’autre côté du miroir. Pourtant, il n’y a rien derrière ! La lumière rebondit, et ton œil croit qu’elle vient de là.' },
    { type: 'stenope', titre: 'La chambre noire', dire: 'Une boîte percée d’un petit trou : l’image de la bougie apparaît au fond. Glisse l’écran pour que l’image mesure {b1} cm.',
      bougie: 20, px: 7, depart: 20, etapes: [{ D: 40, but: 15, bravo: 'L’image est à l’envers ! La lumière va tout droit : ce qui vient du haut passe par le trou et arrive en bas.', dire: 'La bougie est à {D2} cm du trou. Calcule où mettre l’écran pour une image de {b2} cm : elle apparaîtra quand tu lâcheras.' },
        { D: 60, but: 10, cache: true, bravo: '{e2}', dire: 'La bougie est maintenant à {D3} cm. Où mettre l’écran pour une image de {b3} cm ?' }, { D: 80, but: 5, cache: true }],
      preparer: function (d, mots, alea) {
        var cas = [melange([[40, 15], [40, 5], [60, 10]], alea)[0], melange([[60, 5], [60, 12], [80, 10], [40, 10]], alea)[0], null];      // distance de la bougie, taille de l'image : l'écran tombe sur un nombre entier de centimètres, 40 au plus
        cas[2] = melange([[80, 5], [80, 8], [40, 20], [60, 8]], alea).filter(function (c) { return c[0] * c[1] !== cas[1][0] * cas[1][1]; })[0];      // jamais à la place où l'écran est déjà
        cas.forEach(function (c, i) { d.etapes[i].D = c[0]; d.etapes[i].but = c[1]; mots['D' + (i + 1)] = c[0]; mots['b' + (i + 1)] = c[1]; });
        var x = cas[1]; mots.e2 = 'Oui : ' + x[1] + ' cm d’image pour 20 cm de bougie, comme ' + x[0] * x[1] / 20 + ' cm d’écran pour ' + x[0] + ' cm de distance. Ce sont les mêmes proportions.';
      },
      aides: { petit: 'L’image est trop petite. Éloigne l’écran du trou : les rayons ont plus de place pour s’écarter.', grand: 'L’image est trop grande. Rapproche l’écran du trou.' },
      bravo: 'Image ÷ bougie = distance de l’écran ÷ distance de la bougie. Les appareils photo viennent de cette boîte. Et au fond de ton œil aussi, l’image est à l’envers : c’est ton cerveau qui la comprend à l’endroit.' });

  /* les règles des nouveaux défis : le jeu et le vérificateur posent la question ici */
  D.ligne = function (d, x) { return d.lampe.y + (d.cible.y - d.lampe.y) * (x - d.lampe.x) / (d.cible.x - d.lampe.x); };     // la droite de la lampe à la lanterne
  D.GRILLE = { x: 100, y: 100, pas: 50, nx: 16, ny: 8 };
  D.regles.caisses = function (d, lieux) {
    var w = d.caisse[0], h = d.caisse[1], murs = (lieux || d.caisses).map(function (c) { return { x: c[0] - w / 2, y: c[1] - h / 2, w: w, h: h }; });
    var r = Lum.tracer({ lampe: d.lampe, miroirs: [], murs: murs, cible: d.cible });
    r.gagne = r.cible; r.genent = murs.filter(function (m) { return m.y <= d.lampe.y && m.y + m.h >= d.lampe.y; }).length; return r;
  };
  // la lampe éclaire partout ; chaque trou ne garde qu'un pinceau de lumière : pentes [a, b] encore permises après chaque plaque
  D.regles.trous = function (d, hauts) {
    var a = -2, b = 2, pinceaux = [[a, b]], vu;
    (hauts || d.hauts).forEach(function (y, i) { var dx = d.plaques[i] - d.lampe.x; a = Math.max(a, (y - d.trou - d.lampe.y) / dx); b = Math.min(b, (y + d.trou - d.lampe.y) / dx); pinceaux.push(a < b ? [a, b] : null); });
    vu = (d.cible.y - d.lampe.y) / (d.cible.x - d.lampe.x); return { pinceaux: pinceaux, gagne: a < vu && b > vu };
  };
  D.symetrique = function (axe, p) { return axe === 'debout' ? [16 - p[0], p[1]] : axe === 'couche' ? [p[0], 8 - p[1]] : [8 + p[1] - 4, 4 + p[0] - 8]; };
  D.regles.symetrie = function (axe, objet, p) { var s = D.symetrique(axe, objet); return { juste: s, gagne: s[0] === p[0] && s[1] === p[1] }; };
  // où l'image attend au début d'une étape : un coin qui n'est pas la bonne place
  D.coinSym = function (axe, objet) { return [[15, 7], [1, 7], [15, 1]].filter(function (p) { return !D.regles.symetrie(axe, objet, p).gagne && (p[0] !== objet[0] || p[1] !== objet[1]); })[0]; };
  D.regles.stenope = function (d, etape, ecran) { var e = d.etapes[etape], image = d.bougie * ecran / e.D; return { image: image, juste: e.but * e.D / d.bougie, ecart: Math.round(image * 10) / 10 - e.but, gagne: Math.abs(image - e.but) < 0.01 }; };
  D.regles.ranger = function (d, chose) { return d.mode === 'ombres' ? chose : d.formes[chose]; };

  // les six étapes : l'étoile (maternelle), puis 1 à 5 (du CP au CM2). [série, numéro]
  D.ETAPES = [
    { l: [['4', 0], ['4', 10], ['4', 1], ['4', 11], ['4', 4], ['4', 7], ['4', 6]] },
    { l: [['4', 2], ['4', 12], ['4', 3], ['4', 5], ['4', 9], ['4', 8]] },
    { l: [['7', 0], ['7', 10], ['7', 3], ['7', 1], ['7', 2]] },
    { l: [['7', 4], ['7', 11], ['7', 5], ['7', 6], ['7', 9]] },
    { l: [['7', 7], ['9', 10], ['9', 1], ['9', 0], ['7', 8], ['9', 7]] },
    { l: [['9', 2], ['9', 11], ['9', 3], ['9', 4], ['9', 5], ['9', 6], ['9', 8], ['9', 9]] }
  ];
  return D;
});
