/* Le village qui décide : cinq lieux et seize situations. Tout y est inventé, sauf les petites histoires, sourcées dans outils-jeux/sources.md.
 * Une situation : { id, lieu (0 à 4 ; 5 : toute la carte), niv (jamais affiché), titre, ico, init(n), scene(e), etapes, retenir, cartes: [[question, réponse]], methode, maison, jeux }
 *   poser(e, pièce, endroit, Z) : ce que fait une pièce posée ; elle rend un conseil si ce n'est pas là (la pièce revient, rien n'est perdu). toucher : { partie: f }. outils(e) : les boutons.
 *   une étape : { dit, pari } (on dit ce qu'on croit, sans note), { dit, ouvre, si, oui } (on agit), ou { dit, choix, oui, non } (la première réponse est la bonne ; elles sont mélangées à l'écran). aussi : ce que la voix ajoute. */
(function (R) {
  'use strict';
  var N = typeof require !== 'undefined' && typeof window === 'undefined', D = R.Dessins || (N && require('./dessins.js')), P = R.Compte || (N && require('./compte.js'));
  var a = D.a, p = D.p, t = D.t, c = D.c, r = D.r, x = D.x, el = D.e, S2 = D.S2, S3 = D.S3, V = {}, L = V.liste = [];
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function point(t) { return /[.!?]( »)?$/.test(t) ? t : t + '.'; }
  function ico(k, z) { return function () { return D.objet(k, 0, 0, z || 1.5); }; }
  function tete(k, X, Y, z, h) { return a(X, Y, D.tete(k, h, z)); }
  function mix(u, v, k) { return u + (v - u) * k; }
  V.LIEUX = [
    { id: 'ecole', nom: 'Les règles', dit: 'Pourquoi des règles ?', ton: '#f2a93b', x: 78, y: 122 },
    { id: 'phare', nom: 'Les droits', dit: 'À quoi chacun a-t-il droit ?', ton: '#e8607a', x: 284, y: 120 },
    { id: 'mairie', nom: 'Décider', dit: 'Comment choisir à plusieurs ?', ton: '#7657c4', x: 180, y: 172 },
    { id: 'pont', nom: 'Partager', dit: 'Qui paie ce qui sert à tous ?', ton: '#3b93cf', x: 72, y: 246 },
    { id: 'place', nom: 'Ensemble', dit: 'Comment vivre avec des gens différents ?', ton: '#3d9a4a', x: 286, y: 250 }
  ];

  /* ---------- ranger des cartes, l'une après l'autre : quatre situations s'en servent ----------
   * cartes : [texte, numéro de l'endroit, pourquoi pas ailleurs, dessin] ; endroits : { nom, x, y, l, h, dessin } */
  function trieur(o) {
    return {
      init: function (n) { var l = o.cartes.slice(0, n !== null && n < 6 && o.petit ? o.petit : undefined); return { l: P.melange(l.map(function (_, i) { return i; })), i: 0, mis: o.endroits.map(function () { return 0; }), o: {} }; },
      dessin: function (e) {
        var s = o.fond ? o.fond(e) : D.dedans(), q = e.o.trier && e.i < e.l.length ? o.cartes[e.l[e.i]] : null, C = o.carte;
        s += o.endroits.map(function (z, i) { var m = '', j; for (j = 0; j < e.mis[i]; j++) m += c(z.x + z.l / 2 + (j - (e.mis[i] - 1) / 2) * 13, z.y + z.h - 9, 4.500, '#ffc445', S2); return D.zone('z' + i, z.nom, z.x, z.y, z.l, z.h, r(z.x, z.y, z.l, z.h, 14, z.f || 'url(#vPapier)', S3) + (z.dessin ? a(z.x + z.l / 2 + (z.dx || 0), z.y + z.h / 2 + (z.dy || 0), z.dessin()) : '') + x(z.x + z.l / 2, z.y + (z.ty || 20), z.t || 15, z.nom) + m); }).join('');
        if (q) s += a(C.x + 4, C.y + 6, D.fiche(C.l, C.h, '#f3e2bd'), 1, 2) + D.piece('carte', q[0], C.x, C.y, D.fiche(C.l, C.h) + (q[3] ? a(C.haut ? 0 : -C.l / 2 + 30, C.haut ? -14 : 0, typeof q[3] === 'string' ? D.O[q[3]] ? D.O[q[3]]() : D.tete(q[3], 'content', 0.42) : q[3]()) : '') + D.ecrit(C.haut ? 0 : q[3] ? 24 : 0, C.haut ? 21 : 0, C.t || 16, q[0], C.max), C.l, C.h);
        else if (e.i >= e.l.length) s += o.fini ? o.fini(e) : a(C.x, C.y, D.fiche(C.l, C.h, '#d3f3d6') + D.coche(0, 0, 1, 16));
        return s;
      },
      poser: function (e, q, z, Z) { var k = +z.slice(1), f = o.cartes[e.l[e.i]]; if (!f) return; if (f[1] !== k) return f[2]; e.mis[k]++; e.i++; Z.bruit('pose'); if (e.i < e.l.length) Z.dire('Oui ! Et celle-ci ? ' + point(o.cartes[e.l[e.i]][0]), 'content'); },
      etape: function (dit, oui) { return { dit: dit, ouvre: 'trier', si: function (e) { return e.i >= e.l.length; }, oui: oui, aussi: function (e) { return e.i < e.l.length ? point(o.cartes[e.l[e.i]][0]) : ''; } }; }
    };
  }

  /* ════════ 1. LES RÈGLES ════════ */
  var FILE = ['ours', 'canard', 'lapin', 'souris'], SPOT = [[196, 270], [142, 270], [88, 270], [34, 270]], EPARS = [[40, 176], [98, 160], [152, 178], [204, 158]];
  function toboggan() { return t('M242 262L252 112M264 262L268 112', 5, '#8a5a30') + [136, 160, 184, 208, 232].map(function (y) { return t('M' + (251 - (y - 112) * 0.066) + ' ' + y + 'H267', 4, '#b97a40'); }).join('') + p('M248 112H284C300 128 300 206 350 244L346 258C286 226 284 144 272 126H248Z', '#e8607a', S3) + p('M276 118C292 140 292 210 346 246', 'none', ' stroke="#ffb3c2" stroke-width="4" stroke-linecap="round"') + t('M250 112V84Q268 74 284 84V112', 4, '#4a8fd6'); }
  L.push({ id: 'file', lieu: 0, niv: 4, titre: 'Le toboggan', ico: function () { return a(0, 0, p('M-22-18H-8C2-12 0 12 24 16V24C-6 22-8-2-14-8H-22Z', '#e8607a', S3) + t('M-20-14V24M-10-6V24M-20 2H-10M-20 13H-10', 3.500, '#8a5a30') + a(4, -10, D.tete('souris', 'bravo', 0.3)), 1.250); },
    init: function () { return { ou: [-1, -1, -1, -1], boum: 0, k: 0, o: {} }; },
    scene: function (e) {
      var s = D.dehors(196) + toboggan(), ec = e.o.file || e.boum;
      if (!ec) return s + FILE.map(function (k, i) { return D.hab(k, 196 + [0, 14, -26, 22][i], 262 + i * 5, 0.62, 'ruse'); }).join('') + D.panneau(110, 60, 160, 'Moi d’abord !', '#fff', 17);
      if (e.o.file && !e.o.glisse) s += SPOT.map(function (q, i) { return D.zone('f' + i, 'Place ' + (i + 1), q[0] - 27, q[1] - 56, 54, 76, el(q[0], q[1] + 8, 23, 9, '#fff', S2 + ' stroke-dasharray="5 6"') + (e.simple ? '' : x(q[0], q[1] + 13, 14, i + 1))); }).join('');
      if (!e.o.file) s += a(222, 214, D.O.fete(), 2.300);
      return s + FILE.map(function (k, i) {
        var pl = e.ou[i], q = pl < 0 ? EPARS[i] : SPOT[pl], h = pl < 0 ? 'oh' : 'content', u, X = q[0], Y = q[1] + (pl < 0 ? 24 : 6);
        if (e.o.glisse) { u = Math.max(0, Math.min(1, e.k * 2.200 - pl * 0.400)); h = u > 0 && u < 1 ? 'bravo' : 'content2'; if (u < 0.25) X = mix(X, 256, u * 4); else if (u < 0.5) { X = 258; Y = mix(276, 114, (u - 0.25) * 4); } else if (u < 0.9) { u = (u - 0.5) * 2.5; X = mix(272, 338, u * u); Y = mix(118, 250, Math.pow(u, 0.75)); } else { X = 330 - pl * 26; Y = 282; } return D.hab(k, X, Y, 0.55, h); }
        return e.o.file ? D.piece('b' + i, maj(D.nom(k)), X, Y - 28, a(0, 28, D.bete(k, h), 0.55 * D.BETES[k].t), 54, 64) : D.hab(k, X, Y, 0.55, h);
      }).join('');
    },
    poser: function (e, q, z, Z) { var i = +q.slice(1), k = +z.slice(1), j = e.ou.indexOf(k); if (j >= 0 && j !== i) e.ou[j] = e.ou[i]; e.ou[i] = k; Z.bruit('pose'); },
    outils: function (e) { return e.o.file && !e.o.glisse || e.boum && !e.o.glisse || e.k ? [] : e.o.glisse ? [{ nom: 'Glisser !', cl: 'un', f: function (e, Z) { Z.anime(3200, function (k) { e.k = k; }); } }] : e.o.partir ? [{ nom: 'Tous en même temps !', cl: 'un', f: function (e, Z) { Z.bruit('non'); e.boum = 1; } }] : []; },
    etapes: [{ dit: 'Chacun crie « Moi d’abord ! » Que va-t-il se passer ?', pari: ['Ils vont se cogner', 'Tout ira bien'] },
      { dit: 'Essaie : fais-les partir tous en même temps.', ouvre: 'partir', si: function (e) { return e.boum; }, oui: 'Boum ! Personne n’a glissé.' },
      { dit: 'Aide-les ! Fais glisser chaque ami sur un rond, l’un derrière l’autre.', ouvre: 'file', si: function (e) { return e.ou.indexOf(-1) < 0; }, oui: 'Une belle file !' },
      { dit: 'Et maintenant ?', ouvre: 'glisse', si: function (e) { return e.k >= 1; }, oui: 'Youpi ! Tout le monde a glissé.' },
      { dit: 'Qu’est-ce qui a tout changé ?', choix: ['Chacun son tour', 'Crier plus fort', 'Être le plus gros'], oui: 'Oui ! « Chacun son tour », c’est une règle.', non: 'Regarde la file : personne ne crie, et tous ont glissé.' }],
    retenir: 'Une règle, c’est ce qui permet à tout le monde de jouer.',
    cartes: [['La règle du jeu et la règle pour tracer un trait : est-ce le même mot ?', 'Oui ! En latin, « regula » était une barre bien droite. La règle guide ton crayon, et elle guide aussi nos gestes.']],
    methode: 'Devant une dispute, cherche la règle qui manque.', maison: 'Invente avec ta famille une règle pour le matin. Dessine-la et accroche-la.', jeux: [['jeu-ludotheque', 'Des jeux et leurs règles'], ['jeu-route', 'Les règles de la route']] });

  var BONNE = trieur({ petit: 4, carte: { x: 180, y: 76, l: 250, h: 92, max: 20, t: 17 }, fond: function () { return D.dehors(150); },
    endroits: [{ nom: 'Elle protège', x: 14, y: 156, l: 160, h: 128, ty: 24, t: 18, f: '#dff5d3', dy: 14, dessin: ico('abri', 1.600) }, { nom: 'Elle embête', x: 186, y: 156, l: 160, h: 128, ty: 24, t: 18, f: '#ffe0d6', dy: 12, dessin: function () { return a(0, 0, D.tete('poule', 'triste', 0.62)); } }],
    cartes: [['On ne court pas au bord de la piscine.', 0, 'Le bord est mouillé : si l’on court, on glisse. Cette règle protège.', 'piscine'], ['Interdit de porter du bleu !', 1, 'Qui serait en danger, avec un pull bleu ? Personne !', 'loup'], ['On parle doucement quand un bébé dort.', 0, 'Pense au bébé : cette règle protège son sommeil.', 'repos'], ['Les petits n’ont pas le droit de rire.', 1, 'Rire ne fait de mal à personne. Et pourquoi seulement les petits ?', 'souris'], ['En voiture, on attache sa ceinture.', 0, 'En cas de choc, la ceinture te retient. Elle protège.', 'abri'], ['Le mardi, on marche à reculons.', 1, 'Marcher à reculons n’aide personne, et l’on risque de tomber !', 'canard']] });
  L.push({ id: 'bonne', lieu: 0, niv: 6, titre: 'Bonne règle ?', ico: function () { return a(-14, 2, D.O.abri(), 1.100) + a(20, 4, D.tete('poule', 'triste', 0.42)); }, init: BONNE.init, scene: BONNE.dessin, poser: BONNE.poser,
    etapes: [{ dit: 'Le loup veut écrire toutes les règles. Une règle est-elle toujours bonne ?', pari: ['Oui, toujours', 'Non, pas toujours'] },
      BONNE.etape('Qui cette règle protège-t-elle ? Pose la carte du bon côté.', 'Tout est rangé !'),
      { dit: 'Comment reconnaître une bonne règle ?', choix: ['On sait dire qui elle protège', 'Elle est très longue', 'C’est le plus fort qui l’a dite'], oui: 'Oui ! Et si elle ne protège personne, on peut demander à la changer.', non: 'Souviens-toi : pour la piscine, qui était protégé ?' }],
    retenir: 'Une bonne règle protège quelqu’un, et elle est la même pour tous.',
    cartes: [['Peut-on changer une règle ?', 'Oui, à plusieurs ! On explique ce qui ne va pas, on en propose une autre, et l’on décide ensemble. En attendant, on respecte celle qui existe.'], ['Et une loi, c’est quoi ?', 'C’est une règle pour tout un pays. Elle est votée, écrite, et publiée : chacun peut la lire.']],
    methode: 'Devant une règle, pose toujours la même question : qui protège-t-elle ?', maison: 'Choisis une règle de la maison. Demande à un grand : qui protège-t-elle ?', jeux: [['jeu-route', 'Les panneaux de la route'], ['jeu-philo', 'De grandes questions']] });

  var ETAPES = [['On écrit le texte', 'Tout commence par quelqu’un qui écrit le texte.'], ['On en discute', 'On ne discute que d’un texte déjà écrit, et avant de voter.'], ['On vote le même texte', 'On vote après avoir discuté, et avant la signature.'], ['Le Président signe', 'Il ne signe qu’un texte déjà voté.'], ['On le publie', 'C’est la fin : tout le monde doit pouvoir la lire.']];
  L.push({ id: 'loi', lieu: 0, niv: 9, titre: 'Le voyage d’une loi', ico: ico('parchemin', 1.600),
    init: function () { return { ou: P.melange([0, 1, 2, 3, 4]).map(function (q) { return { q: q, mis: 0 }; }), tour: 0, o: {} }; },
    scene: function (e) {
      var s;
      if (e.o.navette) {
        s = D.dehors(206); var X = e.tour % 2 ? 276 : 84;
        s += [[84, 'Assemblée', 0], [276, 'Sénat', 1]].map(function (q) { return D.zone('n' + q[2], q[1], q[0] - 76, 104, 152, 150, a(q[0], 232, D.LIEUX.mairie(), 1.300) + D.panneau(q[0], 254, 116, q[1], 0, 16)); }).join('');
        s += r(20, 10, 320, 70, 12, 'url(#vPapier)', S3) + D.ecrit(180, 45, 17, '« ' + ['À vélo, on porte un casque.', 'À vélo et en trottinette, on porte un casque.', 'À vélo et en trottinette, les enfants portent un casque.', 'À vélo et en trottinette, les enfants portent un casque.'][e.tour] + ' »', 34);
        return s + (e.tour < 3 ? D.piece('texte', 'Le texte', X, 176, D.objet('parchemin', 0, 0, 1.250), 58, 58) : a(180, 176, D.objet('parchemin', 0, 0, 1.250)) + D.coche(204, 156, 1, 13));
      }
      s = D.dedans(); var lib = 0;
      s += ETAPES.map(function (_, i) { return D.zone('s' + i, 'Étape ' + (i + 1), 10, 8 + i * 57, 162, 50, r(10, 8 + i * 57, 162, 50, 12, '#fff', S2 + ' stroke-dasharray="6 6"') + c(32, 33 + i * 57, 14, '#ffc445', S2) + x(32, 38.500 + i * 57, 16, i + 1)) + (i < 4 ? t('M32 ' + (50 + i * 57) + 'v12', 3) : ''); }).join('');
      return s + e.ou.map(function (q, i) { return q.mis ? a(110, 33 + q.q * 57, D.ecrit(0, 0, 15, ETAPES[q.q][0], 14)) : e.o.ordre ? D.piece('e' + q.q, ETAPES[q.q][0], 270, 33 + i * 57, D.fiche(156, 48) + D.ecrit(0, 0, 15.500, ETAPES[q.q][0], 17), 156, 50) : a(270, 33 + i * 57, D.fiche(156, 48) + D.ecrit(0, 0, 15.500, ETAPES[q.q][0], 17)); }).join('');
    },
    poser: function (e, q, z, Z) {
      if (q === 'texte') { if (+z.slice(1) === e.tour % 2) return 'Le texte est déjà là. Porte-le en face !'; e.tour++; Z.bruit('pose'); if (e.tour < 3) Z.dire(e.tour === 1 ? 'Le Sénat ajoute la trottinette. Le texte a changé : il repart en face !' : 'L’Assemblée change encore un mot. Renvoie-le au Sénat !', 'cherche'); return; }
      var i = +q.slice(1); if (+z.slice(1) !== i) return ETAPES[i][1]; e.ou.forEach(function (y) { if (y.q === i) y.mis = 1; }); Z.bruit('pose');
    },
    etapes: [{ dit: 'En France, une seule personne peut-elle écrire une loi le matin, et l’imposer le soir ?', pari: ['Oui', 'Non'] },
      { dit: 'Une loi fait un voyage. Range ses cinq étapes, de la première à la dernière.', ouvre: 'ordre', si: function (e) { return e.ou.every(function (q) { return q.mis; }); }, oui: 'C’est le bon chemin.', aussi: function () { return ETAPES.map(function (q) { return q[0]; }).sort().join(', ') + '.'; } },
      { dit: 'Deux maisons doivent voter les mêmes mots. Porte le texte de l’une à l’autre.', ouvre: 'navette', si: function (e) { return e.tour >= 3; }, oui: 'Cette fois, le Sénat ne change rien : les deux maisons ont le même texte !' },
      { dit: 'Pourquoi tant d’étapes ?', choix: ['Pour relire et corriger à plusieurs', 'Pour perdre du temps', 'Pour que personne ne la lise'], oui: 'Oui ! À chaque passage, d’autres yeux voient ce qui manque.', non: 'Regarde ton texte : en route, il est devenu plus précis.' }],
    retenir: 'Une loi est écrite, discutée, votée, signée, puis publiée.',
    cartes: [['Ce va-et-vient s’appelle « la navette ». Pourquoi ?', 'La navette est l’outil du tisserand : elle passe et repasse entre les fils. Le texte fait pareil entre les deux assemblées.'], ['Des enfants ont-ils déjà fait une loi ?', 'Oui. Depuis 1994, des classes proposent des lois au Parlement des enfants, et quatre sont devenues de vraies lois. L’une, en 1996, protège le lien entre frères et sœurs.'], ['Et si les deux assemblées ne tombent jamais d’accord ?', 'Sept députés et sept sénateurs cherchent un texte commun. S’ils n’y arrivent pas, le gouvernement peut laisser le dernier mot à l’Assemblée nationale.']],
    methode: 'Pour bien écrire, fais comme une loi : un premier jet, un autre lecteur, une correction, puis au propre.', maison: 'Écris une règle avec quelqu’un. Passez-vous la feuille jusqu’à ce que plus personne ne change un mot.', jeux: [['jeu-frise', 'Quand les lois ont changé'], ['jeu-poste', 'Écris une vraie lettre']] });

  /* ════════ 2. LES DROITS ════════ */
  var CHOSES = [['eau', 'L’eau', 1], ['couronne', 'La couronne', 0, 'Sans couronne, on grandit très bien !'], ['repas', 'Le repas', 1], ['ballon', 'Le ballon, pour jouer', 1], ['toit', 'La maison', 1], ['tele', 'La télé géante', 0, 'C’est amusant, mais on grandit très bien sans elle.'], ['soin', 'La trousse de soins', 1], ['livre', 'Le livre, pour apprendre', 1]];
  L.push({ id: 'valise', lieu: 1, niv: 4, titre: 'Pour bien grandir', ico: ico('valise', 1.700),
    init: function () { return { mis: CHOSES.map(function () { return 0; }), o: {} }; },
    scene: function (e) {
      var s = D.dehors(150) + r(-700, 214, 1760, 900, 0, 'url(#vEau)') + t('M-40 232q10-6 20 0t20 0M300 236q10-6 20 0t20 0M20 288q10-6 20 0t20 0M250 290q10-6 20 0t20 0', 3, '#d9f3ff'), b = '', q = 0;
      CHOSES.forEach(function (k, i) { if (e.mis[i]) { b += D.objet(k[0], 104 + q * 29, 226 - (q % 2) * 7, 0.74); q++; } });
      s += D.zone('bateau', 'Le bateau', 30, 178, 300, 104, D.hab('lapin', 66, 246, 0.58, q > 5 ? 'bravo' : 'content') + D.hab('souris', 298, 246, 0.62, q > 5 ? 'bravo' : 'content') + b + p('M36 232H324C318 262 300 278 270 278H92C60 278 42 262 36 232Z', 'url(#vBois)', S3) + t('M50 250H310', 3, '#8a5a30') + p('M36 232H324L322 242H38Z', '#fff3da', S2));
      return s + CHOSES.map(function (k, i) { var X = 48 + (i % 4) * 88, Y = 42 + Math.floor(i / 4) * 72, d = c(0, 0, 31, '#fffaf0', S2) + D.objet(k[0], 0, 0, 1.100); return e.mis[i] ? '' : e.o.charger ? D.piece('o' + i, k[1], X, Y, d, 64, 64) : a(X, Y, d); }).join('');
    },
    poser: function (e, q, z, Z) { var i = +q.slice(1), k = CHOSES[i]; if (!k[2]) return k[3]; e.mis[i] = 1; Z.bruit('pose'); },
    etapes: [{ dit: 'Deux enfants partent vivre sur une île. Une couronne ou de l’eau : que prendre d’abord ?', pari: ['La couronne', 'L’eau'] },
      { dit: 'Mets dans le bateau tout ce qu’il faut pour bien grandir.', ouvre: 'charger', si: function (e) { return CHOSES.every(function (k, i) { return !k[2] || e.mis[i]; }); }, oui: 'Le bateau est prêt !' },
      { dit: 'Et le ballon, était-ce utile ?', choix: ['Oui, jouer fait grandir', 'Non, jouer ne sert à rien'], oui: 'Oui ! Jouer est même un droit, écrit pour tous les enfants.', non: 'En jouant, on bouge, on invente, on se fait des amis !' }],
    retenir: 'Boire, manger, être soigné, apprendre, jouer : chaque enfant y a droit.',
    cartes: [['Jouer, c’est vraiment écrit quelque part ?', 'Oui ! Dans un grand texte pour tous les enfants du monde, il y a un article sur le repos et le jeu : le numéro 31.']],
    methode: 'Avant de demander, trie : de quoi ai-je besoin ? de quoi ai-je envie ?', maison: 'Trouve chez toi trois choses dont tu as besoin, et trois qui te font seulement envie.', jeux: [['jeu-sante', 'Prendre soin de soi'], ['jeu-maison', 'La vie à la maison']] });

  var DROITS = [['soin', 'soins', 'Être soigné', 'souris', 'Souris a très mal au ventre.'], ['nom', 'nom', 'Avoir un nom', 'canard', 'Ce caneton est né hier. Personne ne l’a encore écrit sur le grand livre.'], ['livre', 'école', 'Aller à l’école', 'lapin', 'Lapin ne sait pas encore lire.'], ['repos', 'repos', 'Se reposer et jouer', 'chat', 'Chat travaille du matin au soir. Il tombe de fatigue.'], ['parole', 'parole', 'Donner son avis', 'grenouille', 'On décide tout pour Grenouille, et personne ne lui demande rien.'], ['abri', 'abri', 'Être protégé', 'renard', 'Quelqu’un fait du mal à Renardeau.']];
  L.push({ id: 'fenetres', lieu: 1, niv: 6, titre: 'Les fenêtres éteintes', ico: ico('lampe', 1.500),
    init: function () { return { l: P.melange([0, 1, 2, 3, 4, 5]), i: 0, o: {} }; },
    scene: function (e) {
      var s = D.dehors(110, 1), fini = e.i >= 6;
      s += e.l.map(function (k, i) { var X = 62 + (i % 3) * 118, Y = 104 + Math.floor(i / 3) * 104, on = i < e.i, ici = i === e.i && e.o.lampes, m = (on ? c(X, Y - 26, 56, 'url(#vHalo)') : '') + D.maison(X, Y, 1.150, on ? 1 : 0, on ? 'url(#vMur)' : '#8f93c0', on ? 0 : '#5a5f98') + (on ? a(X - 14, Y - 14, D.tete(DROITS[k][3], 'bravo', 0.24)) : '') + (on || ici ? a(X + 30, Y - 74, r(-19, -17, 38, 34, 11, '#fff', S2) + (on ? D.objet(DROITS[k][0], 0, 0, 0.640) : D.tete(DROITS[k][3], 'triste', 0.25))) : ''); return D.zone('m' + i, 'Maison ' + (i + 1), X - 48, Y - 88, 96, 94, (ici ? r(X - 48, Y - 88, 96, 94, 14, '#ffe27a', ' class="clin" opacity=".28"') : '') + m); }).join('');
      s += r(-700, 226, 1760, 700, 0, '#231f4d', ' opacity=".55"');
      return s + DROITS.map(function (q, i) { var X = 31 + i * 59.600, d = r(-26, -34, 52, 68, 12, '#fff3c9', S2) + D.objet(q[0], 0, -11, 0.900) + x(0, 26, 14.500, q[1]); return e.l.indexOf(i) < e.i ? '' : e.o.lampes ? D.piece('d' + i, q[2], X, 262, d, 54, 70) : a(X, 262, d); }).join('') + (fini ? a(180, 262, D.panneau(0, 0, 250, 'Tout le village est éclairé !', 0, 17)) : '');
    },
    poser: function (e, q, z, Z) { var k = +q.slice(1), m = +z.slice(1); if (m !== e.i) return 'Regarde la maison qui clignote : c’est elle qui attend.'; if (e.l[e.i] !== k) return DROITS[e.l[e.i]][4] + ' Quel droit lui manque ?'; e.i++; Z.bruit('droit'); Z.dire(DROITS[k][2] + ' : la fenêtre s’allume !' + (e.i < 6 ? ' ' + DROITS[e.l[e.i]][4] : ''), 'bravo'); },
    etapes: [{ dit: 'La nuit tombe. Dans six maisons, il manque quelque chose d’important. Un enfant peut-il avoir des droits, comme un grand ?', pari: ['Oui', 'Non, il est trop petit'] },
      { dit: 'Pose la bonne lampe sur la maison qui clignote.', ouvre: 'lampes', si: function (e) { return e.i >= 6; }, oui: 'Toutes les fenêtres brillent !', aussi: function (e) { return e.i < 6 ? DROITS[e.l[e.i]][4] : ''; } },
      { dit: 'Ces droits sont pour quels enfants ?', choix: ['Pour tous les enfants', 'Pour ceux qui sont sages', 'Pour ceux qui sont riches'], oui: 'Oui, tous, sans exception. Un droit ne se gagne pas : on l’a.', non: 'As-tu éteint une seule maison ? Non : la lumière est pour toutes.' }],
    retenir: 'Un droit, on l’a sans devoir le mériter. Et les autres ont exactement le même.',
    cartes: [['Qui a écrit les droits des enfants ?', 'Une Anglaise, Eglantyne Jebb, a rédigé un premier texte. En 1924, à Genève, les pays l’ont adopté. Le grand texte d’aujourd’hui date du 20 novembre 1989 : il a 54 articles.'], ['Et si quelqu’un fait du mal à un enfant ?', 'On le dit à un adulte de confiance, tout de suite. En France, on peut aussi appeler le 119, jour et nuit, c’est gratuit. L’enfant n’a rien fait de mal en parlant.'], ['Pourquoi le 20 novembre revient-il chaque année ?', 'C’est le jour où ce texte a été adopté, en 1989. On en profite pour parler des droits qui ne sont pas encore respectés.']],
    methode: 'Pour savoir si une chose est un droit, demande : tous les enfants devraient-ils l’avoir ?', maison: 'Demande à un grand-parent : à ton âge, quel droit n’avais-tu pas ?', jeux: [['jeu-emotions', 'Dire ce que l’on ressent'], ['jeu-frise', 'Le ruban des époques']] });

  var VOIENT = [['ours', 62, 1.700], ['lapin', 180, 1.420], ['souris', 298, 1]];
  V.oeil = function (i, nb) { return VOIENT[i][2] * 73 + nb * 27; };      // la hauteur des yeux, une caisse vaut 27
  V.voit = function (i, nb) { return V.oeil(i, nb) > 120; };
  L.push({ id: 'caisses', lieu: 1, niv: 8, titre: 'Trois caisses', ico: ico('caisse', 1.600),
    init: function () { return { ou: [0, 1, 2], grille: 0, o: {} }; },
    scene: function (e) {
      var s = D.dehors(210), nb = [0, 1, 2].map(function (i) { return e.ou.filter(function (q) { return q === i; }).length; }), pile = [0, 0, 0];
      if (e.grille) nb = [0, 0, 0];
      s += D.panneau(180, 26, 220, 'Le spectacle, c’est toi !', '#fff', 17) + VOIENT.map(function (q, i) { return a(q[1], 284 - nb[i] * 27, D.bete(q[0], e.grille || V.voit(i, nb[i]) ? 'bravo' : 'triste'), q[2]); }).join('');
      s += [10, 121, 239, 350].map(function (X) { return r(X - 5, 154, 10, 132, 2, 'url(#vBois)', S2); }).join('');
      if (e.grille) { s += r(-60, 164, 480, 56, 3, 'none', S3); for (var X = -60; X < 420; X += 16) s += t('M' + X + ' 164l56 56M' + (X + 56) + ' 164l-56 56', 1.300, '#6a6890', ' opacity=".55"'); return s; }
      for (X = -60; X < 416; X += 20) s += r(X, 164, 20, 56, 2, X % 40 ? '#d9a566' : '#cf9856', S2);
      s += [0, 1, 2].map(function (i) { return D.zone('p' + i, 'Sous ' + D.nom(VOIENT[i][0]), VOIENT[i][1] - 56, 160, 112, 128, a(VOIENT[i][1] + 40, 148, D.coche(0, 0, V.voit(i, nb[i]), 11))); }).join('');
      return s + e.ou.map(function (i, k) { var Y = 284 - 13.500 - 27 * pile[i]++, d = r(-34, -13.500, 68, 27, 3, 'url(#vBois)', S2) + t('M-34 0H34M-20-13V13M20-13V13', 2, '#8a5a30'); return e.o.bouger ? D.piece('c' + k, 'Une caisse', VOIENT[i][1], Y, d, 68, 46) : a(VOIENT[i][1], Y, d); }).join('');
    },
    poser: function (e, q, z, Z) { e.ou[+q.slice(1)] = +z.slice(1); Z.bruit('pose'); },
    outils: function (e) { return e.o.mur && !e.grille ? [{ nom: 'Changer la palissade', cl: 'un', f: function (e, Z) { e.grille = 1; Z.bruit('droit'); } }] : []; },
    etapes: [{ dit: 'Chacun a reçu une caisse. Est-ce que tout le monde voit le spectacle ?', pari: ['Oui, c’est pareil pour tous', 'Non, pas tout le monde'] },
      { dit: 'Souris ne voit rien ! Déplace les caisses pour que les trois amis voient.', ouvre: 'bouger', si: function (e) { return [0, 1, 2].every(function (i) { return V.voit(i, e.ou.filter(function (q) { return q === i; }).length); }); }, oui: 'Les trois voient !' },
      { dit: 'Ont-ils reçu la même chose ?', choix: ['Non : chacun a ce qu’il lui faut', 'Oui : une caisse chacun', 'Non : le plus grand a tout'], oui: 'Oui. Ours n’en avait pas besoin, Souris en voulait deux.', non: 'Compte les caisses sous chaque ami.' },
      { dit: 'Et si le problème venait de la palissade ? Change-la.', ouvre: 'mur', si: function (e) { return e.grille; }, oui: 'Plus besoin de caisses : tout le monde voit !' },
      { dit: 'Laquelle de ces idées est la plus juste, d’après toi ?', pari: ['Une caisse chacun', 'Plus de caisses pour Souris', 'Changer la palissade'] }],
    retenir: 'Donner pareil à tous, ou donner à chacun ce qu’il lui faut : ce n’est pas la même chose.',
    cartes: [['Existe-t-il deux mots pour cela ?', 'Oui. Égalité : tous reçoivent la même chose, ou ont les mêmes droits. Équité : chacun reçoit ce qu’il lui faut pour arriver au même point.'], ['Dans la vraie vie, où change-t-on la palissade ?', 'Une rampe à la place des marches : elle sert au fauteuil roulant, à la poussette et à la valise. On n’aide pas une personne : on change le lieu, pour tous.']],
    methode: 'Avant d’ajouter des caisses, regarde s’il ne faut pas changer le mur.', maison: 'Dans ta rue, cherche une marche qui gêne quelqu’un. Que faudrait-il changer ?', jeux: [['jeu-philo', 'Qu’est-ce qui est juste ?'], ['jeu-fractions', 'Partager en parts égales']] });

  /* ════════ 3. DÉCIDER ════════ */
  var JEUX = [['sac', 'La course en sac'], ['cache', 'Le cache-cache'], ['ballon', 'Le ballon']];
  L.push({ id: 'urne', lieu: 2, niv: 5, titre: 'Le jeu de la fête', ico: function () { return a(0, 28, D.urne(8), 0.9); },
    init: function (n) { return { l: P.bulletins(n !== null && n < 6 ? [4, 2, 1] : n !== null && n >= 8 ? [5, 4, 3] : [4, 3, 2]), i: 0, main: 0, tas: [0, 0, 0], vu: 0, o: {} }; },
    scene: function (e) {
      var s = D.dedans(), reste = e.l.length - e.i - e.main;
      s += JEUX.map(function (q, i) { var X = 172 + i * 64, b = '', j, d; for (j = 0; j < e.tas[i]; j++) b += a(X, 262 - j * 33, r(-22, -15, 44, 30, 4, 'url(#vPapier)', S2) + D.objet(q[0], 0, 0, 0.560)); d = r(X - 29, 14, 58, 270, 14, e.vu && P.gagnant(e.tas) === i ? '#ffe9a8' : '#fff', S2) + r(X - 29, 14, 58, 58, 14, ['#f7d9b0', '#cdeec3', '#cfe2f8'][i], S2) + D.objet(q[0], X, 43, 1) + b + (e.o.gagne ? c(X + 20, 78, 13, '#ffc445', S2) + x(X + 20, 83.500, 16, e.tas[i]) : ''); return e.o.gagne && !e.vu ? D.g('t' + i, q[1], d) : D.zone('j' + i, q[1], X - 29, 14, 58, 270, d); }).join('');
      s += r(-60, 176, 196, 14, 4, 'url(#vBois)', S2) + r(18, 188, 12, 96, 2, 'url(#vBois)', S2) + r(100, 188, 12, 96, 2, 'url(#vBois)', S2);
      var u = a(66, 172, D.urne(reste), 1.350); s += e.o.sortir && !e.main && reste ? D.g('urne', 'L’urne', u) + a(66, 60, p('M-9-20H9V-4H20L0 18L-20-4H-9Z', '#ffc445', S2), 0.8) : u;
      return s + (e.main ? D.piece('b', 'Le bulletin : ' + JEUX[e.l[e.i]][1], 66, 232, r(-34, -38, 68, 76, 6, 'url(#vPapier)', S3) + D.objet(JEUX[e.l[e.i]][0], 0, 0, 1.350), 68, 76) : '');
    },
    toucher: { urne: function (e, Z) { e.main = 1; Z.bruit('enleve'); }, t0: function (e, Z) { V.elu(e, 0, Z); }, t1: function (e, Z) { V.elu(e, 1, Z); }, t2: function (e, Z) { V.elu(e, 2, Z); } },
    poser: function (e, q, z, Z) { var k = +z.slice(1), v = e.l[e.i]; if (k !== v) return 'Ce bulletin dit : « ' + JEUX[v][1] + ' ». Cherche la même image en haut.'; e.tas[k]++; e.i++; e.main = 0; Z.bruit('pose'); },
    etapes: [{ dit: 'Le village choisit un seul jeu pour la fête. Chacun a glissé un bulletin dans l’urne. Lequel va gagner ?', pari: JEUX.map(function (q) { return q[1]; }) },
      { dit: 'Touche l’urne, puis pose chaque bulletin sous la bonne image.', ouvre: 'sortir', si: function (e) { return e.i >= e.l.length; }, oui: 'Tous les bulletins sont comptés.' },
      { dit: 'Quel jeu a gagné ? Touche sa colonne.', ouvre: 'gagne', si: function (e) { return e.vu; }, oui: function (e) { return JEUX[P.gagnant(e.tas)][1] + ', avec ' + Math.max.apply(null, e.tas) + ' voix !'; } },
      { dit: 'Canard avait voté pour un autre jeu. Que peut-il faire ?', choix: ['Jouer avec tous, et reproposer son jeu une autre fois', 'Cacher l’urne', 'Dire que ce vote ne compte pas'], oui: 'Oui. Perdre un vote n’est pas avoir tort : on pourra en reparler.', non: 'Chacun a voté une fois, et tout a été compté devant tous. Alors ?' }],
    retenir: 'Une personne, une voix. On compte devant tout le monde, et l’on accepte le résultat.',
    cartes: [['D’où vient le mot « vote » ?', 'Du latin « votum » : un vœu, une promesse. Il nous est arrivé par l’anglais. Voter, c’est dire son vœu.'], ['Pourquoi l’urne est-elle transparente ?', 'Pour que chacun voie qu’elle est vide au début, et que personne n’y ajoute de bulletins. En France, c’est écrit dans la loi.']],
    methode: 'Pour compter sans erreur, fais des tas. Un tas se vérifie d’un coup d’œil.', maison: 'Ce soir, votez pour le dessert ou le jeu, avec des petits papiers et un saladier.', jeux: [['jeu-gazette', 'Compter et sonder'], ['jeu-hasard', 'Lire un diagramme']] });
  V.elu = function (e, i, Z) { if (P.gagnant(e.tas) !== i) return Z.dire('Compare les tas : il y en a un plus haut que les autres.', 'cherche'); e.vu = 1; Z.bruit('juste'); };

  var VOTANTS = ['souris', 'canard', 'lapin', 'grenouille', 'chat'];
  V.PEUR = [0, 0, 1, 0, 0]; V.VRAI = [1, 1, 1, 0, 1];      // 0 : loup, 1 : poule ; rideau ouvert, puis fermé
  L.push({ id: 'isoloir', lieu: 2, niv: 7, titre: 'Le rideau', ico: function () { return r(-24, -26, 48, 52, 4, '#fff3da', S3) + p('M-22-20H22V24Q16 18 11 24T0 24T-11 24T-22 24Z', 'url(#vRideau)', S2) + t('M-26-22H26', 5, '#8a5a30'); },
    init: function () { return { ferme: 0, k: 0, res: [], o: {} }; },
    scene: function (e) {
      var s = D.dedans(), i = Math.min(4, Math.floor(e.k * 5)), marche = e.k > 0 && e.k < 1, u = marche ? e.k * 5 - i : 0, l = e.ferme ? V.VRAI : V.PEUR, vus = e.k >= 1 ? 5 : e.k ? i + (u > 0.7 ? 1 : 0) : 0;
      s += D.pancarte(3, 26, 142, 46, '#ffe0d6') + D.ecrit(74, 49, 16.5, 'Votez pour MOI !', 20) + D.hab('loup', 62, 236, 1, 'ruse');
      s += r(166, 40, 184, 196, 6, '#fff3da', S3) + r(176, 54, 164, 178, 3, '#f0dcb4') + r(222, 178, 72, 9, 3, 'url(#vBois)', S2) + r(230, 187, 7, 46, 1, 'url(#vBois)', S2) + r(279, 187, 7, 46, 1, 'url(#vBois)', S2);
      if (marche) s += a(258 + (u < 0.3 ? (0.3 - u) * 300 : 0), 232, D.bete(VOTANTS[i], e.ferme ? 'content' : 'oh'), 0.86 * D.BETES[VOTANTS[i]].t) + a(258, 172, r(-13, -16, 26, 32, 3, '#fff', S2));
      s += e.ferme ? p('M174 50H342V222Q331 230 321 222T300 222T279 222T258 222T237 222T216 222T195 222T174 222Z', 'url(#vRideau)', S3) + t('M195 56V214M216 56V214M237 56V214M258 56V214M279 56V214M300 56V214M321 56V214', 3, '#3c3385', ' opacity=".45"') : '';
      s += t('M168 48H348', 7, '#8a5a30');
      if (!e.ferme) { var rid = p('M-16-88H16V82Q8 90 0 82T-16 82Z', 'url(#vRideau)', S3) + t('M-6-82V76M6-82V76', 3, '#3c3385', ' opacity=".45"'); s += e.o.fermer ? D.zone('bout', 'L’autre bout', 290, 44, 58, 190, r(296, 60, 48, 160, 10, '#ffe27a', ' opacity=".5" class="clin"')) + D.piece('rideau', 'Le rideau', 190, 138, rid, 52, 176) : a(190, 138, rid); }
      s += r(-700, 242, 1760, 700, 0, '#4a2f63') + [0, 1].map(function (q) { var m = l.slice(0, vus).filter(function (v) { return v === q; }).length, j, b = ''; for (j = 0; j < m; j++) b += a(52 + q * 176 + j * 23, 270, r(-10, -13, 20, 26, 3, '#fff', S2) + c(0, 0, 4, q ? '#2b8f86' : '#c2483d')); return a(22 + q * 176, 270, c(0, 0, 21, '#fff3da', S2) + D.tete(q ? 'poule' : 'loup', 'content', 0.300)) + b; }).join('');
      return s;
    },
    poser: function (e, q, z, Z) { e.ferme = 1; e.k = 0; Z.bruit('roule'); },
    outils: function (e) { return (e.o.vote1 && !e.ferme && e.k < 1) || (e.o.vote2 && e.k < 1) ? [{ nom: 'Faire voter', cl: 'un', f: function (e, Z) { Z.bruit('part'); Z.anime(4200, function (k) { e.k = k; }); } }] : []; },
    etapes: [{ dit: 'Loup regarde chacun voter, et il a l’air fâché. Les habitants vont-ils dire ce qu’ils pensent ?', pari: ['Oui, bien sûr', 'Non, ils ont peur'] },
      { dit: 'Fais-les voter, sans rideau.', ouvre: 'vote1', si: function (e) { return e.k >= 1; }, oui: 'Quatre voix pour Loup, une pour Poule. Est-ce vraiment leur avis ?' },
      { dit: 'Tire le rideau jusqu’à l’autre bout.', ouvre: 'fermer', si: function (e) { return e.ferme; }, oui: 'Loup ne voit plus rien !' },
      { dit: 'Fais-les voter encore, bien cachés.', ouvre: 'vote2', si: function (e) { return e.k >= 1; }, oui: 'Une voix pour Loup, quatre pour Poule !' },
      { dit: 'À quoi sert le rideau ?', choix: ['À voter sans avoir peur', 'À faire plus joli', 'À cacher les tricheurs'], oui: 'Oui. Caché, chacun ose dire ce qu’il pense vraiment.', non: 'Les habitants sont les mêmes. Seul le rideau a changé.' }],
    retenir: 'Un vote est secret : personne ne peut te forcer, ni te punir pour ton choix.',
    cartes: [['Comment s’appelle ce coin à rideau ?', 'L’isoloir : il t’isole, un petit moment. En France, une loi de 1913 l’a créé, avec l’enveloppe. Les premiers ont été essayés à Ivry et à Villejuif.'], ['Qui n’avait pas le droit de voter, il n’y a pas si longtemps ?', 'Les femmes ! La Nouvelle-Zélande leur a ouvert le vote en 1893. En France, il a fallu attendre 1944, et elles ont voté pour la première fois le 29 avril 1945.'], ['Pourquoi dit-on « un candidat » ?', 'En latin, « candidus » veut dire blanc brillant. À Rome, celui qui voulait être élu portait une toge blanchie.']],
    methode: 'Pour connaître l’avis de quelqu’un, demande-lui sans que les autres écoutent.', maison: 'Demandez à chacun son plat préféré, à voix haute, puis sur un papier secret. Est-ce pareil ?', jeux: [['jeu-gazette', 'Sonder un village'], ['jeu-emotions', 'La peur, et comment l’apaiser']] });

  var SORTIES = [['piscine', 'La piscine'], ['cine', 'Le cinéma'], ['foret', 'La forêt']];
  L.push({ id: 'tours', lieu: 2, niv: 9, titre: 'Trois façons de compter', ico: function () { return D.objet('piscine', -20, -12, 0.95) + D.objet('cine', 20, -12, 0.95) + D.objet('foret', 0, 18, 0.95); },
    init: function () { return { ou: P.VOIX.map(function (v) { return v[0]; }), duel: 0, d1: 0, d2: 0, o: {} }; },
    scene: function (e) {
      var s = D.dehors(120), n = P.compter(e.ou, 3), rang = [0, 0, 0], hors = e.o.second && !e.o.duels ? 2 : e.duel === 1 ? 1 : e.duel === 2 ? 0 : -1;
      s += SORTIES.map(function (q, i) { var X = 62 + i * 118, m = r(X - 55, 12, 110, 274, 16, hors === i ? '#c9c6d8' : '#fff', S3) + r(X - 55, 12, 110, 60, 16, hors === i ? '#b3b0c6' : ['#cfeaf8', '#ded4f5', '#d3eeca'][i], S2) + D.objet(q[0], X - 20, 42, 1.050) + (e.o.voir ? c(X + 26, 42, 17, hors === i ? '#e4e2ee' : n[i] === Math.max.apply(null, n) ? '#ffc445' : '#fff', S2) + x(X + 26, 49, 20, n[i]) : ''); return D.zone('s' + i, q[1], X - 55, 12, 110, 274, m); }).join('');
      return s + e.ou.map(function (o, i) { var k = rang[o]++, X = 62 + o * 118 + (k % 2 ? 26 : -26), Y = 104 + Math.floor(k / 2) * 62, bouge = e.o.second && !e.o.duels && P.VOIX[i][0] === 2 && o === 2, d = c(0, 0, 24, '#fff8e6', S2) + D.tete(P.QUI[i], bouge ? 'oh' : 'content', 0.340) + (bouge ? a(16, -20, c(0, 0, 13, '#fff', S2) + D.objet(SORTIES[P.VOIX[i][1]][0], 0, 0, 0.420)) : ''); return bouge ? D.piece('v' + i, maj(D.nom(P.QUI[i])), X, Y, d, 52, 56) : a(X, Y, d); }).join('');
    },
    poser: function (e, q, z, Z) { var i = +q.slice(1), k = +z.slice(1), v = P.VOIX[i]; if (k !== v[1]) return k === 2 ? 'La forêt est sortie du vote. Regarde sa petite bulle.' : 'Regarde sa petite bulle : c’est son deuxième choix.'; e.ou[i] = k; Z.bruit('pose'); },
    outils: function (e) { function duel(k, s) { return function (e, Z) { e.duel = k; e['d' + k] = 1; e.ou = P.VOIX.map(function (v) { return v.filter(function (y) { return y !== s; })[0]; }); Z.bruit('roule'); }; } return e.o.fin ? [] : e.o.duels ? [{ nom: 'La forêt contre la piscine', cl: 'un', f: duel(1, 1) }, { nom: 'La forêt contre le cinéma', cl: 'un', f: duel(2, 0) }] : []; },
    etapes: [{ dit: 'Neuf habitants choisissent une sortie. Celle qui a le plus de voix est-elle celle que le village préfère ?', pari: ['Oui, forcément', 'Pas forcément'] },
      { dit: 'Compte chaque colonne. Une seule fois, qui gagne ?', debut: function (e) { e.o.voir = 1; }, choix: ['La piscine', 'Le cinéma', 'La forêt'], oui: 'Oui, 4 voix. Mais 5 habitants sur 9 voulaient autre chose !', non: 'Regarde les nombres, en haut des colonnes.' },
      { dit: 'Deuxième façon : la dernière, la forêt, s’en va. Porte ses deux amis vers leur deuxième choix.', ouvre: 'second', si: function (e) { return e.ou.indexOf(2) < 0; }, oui: '5 voix contre 4 : cette fois, le cinéma gagne !' },
      { dit: 'Troisième façon : la forêt, seule contre chacune. Essaie les deux duels.', ouvre: 'duels', si: function (e) { return e.d1 && e.d2; }, oui: 'La forêt gagne ses deux duels, 5 à 4, puis 6 à 3 !' },
      { dit: 'Mêmes habitants, mêmes goûts, trois gagnants ! Que faut-il faire ?', debut: function (e) { e.o.fin = 1; }, choix: ['Choisir la façon de compter avant de voter', 'Choisir la façon après, selon le résultat', 'Ne plus jamais voter'], oui: 'Oui ! Changer la règle après coup, ce serait choisir le gagnant.', non: 'Si l’on choisit après, celui qui choisit décide seul du gagnant.' }],
    retenir: 'La façon de compter peut changer le gagnant. On la choisit donc avant.',
    cartes: [['Qui a étudié ce piège ?', 'Condorcet, un mathématicien français, y a consacré tout un livre en 1785. Il a même trouvé pire : parfois, chaque choix est battu par un autre, comme à pierre, feuille, ciseaux.'], ['Et pour élire le président, en France ?', 'On vote en deux tours. Si personne n’a plus de la moitié des voix au premier, les deux premiers se retrouvent au second.'], ['Pourquoi la forêt gagnait-elle tous ses duels ?', 'Presque personne ne la mettait en premier, mais presque tous la mettaient en deuxième. Elle plaît un peu à tout le monde.']],
    methode: 'Devant un résultat, demande toujours : comment a-t-on compté ?', maison: 'Chacun range trois desserts, du préféré au moins aimé. Comptez des trois façons.', jeux: [['jeu-frise', 'Un vote de 1789'], ['jeu-foire', 'Des données et du hasard']] });

  /* le grand pré : cinq envies, six carrés, douze pièces. Trois plans contentent tout le monde (verifier.js les compte) */
  function manege() { return e0(0, 16, 20, 4) + r(-17, 8, 34, 7, 2, '#7657c4', S2) + t('M-12 8V-6M0 8V-6M12 8V-6', 2.600, '#8a5a30') + p('M-20-5L0-20L20-5Z', '#e8607a', S2) + p('M-7-5L0-20L7-5Z', '#fff'); }
  function e0(X, Y, l, h) { return el(X, Y, l, h, 'rgba(30,20,60,.18)'); }
  function potager() { return r(-20, -3, 40, 17, 4, '#9a6236', S2) + [-12, 0, 12].map(function (X) { return t('M' + X + ' 6V-6', 2.400, '#3f9150') + p('M' + X + '-4Q' + (X - 8) + '-6 ' + (X - 6) + '-13Q' + X + '-12 ' + X + '-4Q' + X + '-12 ' + (X + 6) + '-13Q' + (X + 8) + '-6 ' + X + '-4Z', '#5fae57', S2); }).join(''); }
  function banc() { return t('M-14 4V15M14 4V15', 3.400) + r(-19, 1, 38, 6, 2, 'url(#vBois)', S2) + r(-19, -12, 38, 7, 2, 'url(#vBois)', S2) + t('M-12-5V1M12-5V1', 3); }
  function mare() { return el(0, 5, 20, 11, 'url(#vEau)', S2) + el(-7, 4, 5, 2.600, '#5fae57', S2) + t('M12 2V-15M17 4V-9', 2.600, '#3f9150') + el(12, -13, 2.400, 5, '#94602f', S2); }
  var PROJETS = [['Le terrain de ballon', 5, 3, D.O.ballon], ['Le potager', 3, 2, potager], ['Les bancs', 2, 1, banc], ['La mare', 4, 2, mare], ['Le manège', 6, 3, manege]], ENVIES = [['lapin', 0, 3], ['poule', 1, 2], ['ours', 2, 4], ['grenouille', 1, 3], ['loup', 0, 4]], BOURSE = 12, CARRES = 6;
  V.PROJETS = PROJETS; V.ENVIES = ENVIES; V.BOURSE = BOURSE; V.CARRES = CARRES;
  V.prix = function (l) { return P.somme(l.map(function (i) { return PROJETS[i][1]; })); }; V.carres = function (l) { return P.somme(l.map(function (i) { return PROJETS[i][2]; })); };
  V.contents = function (l) { return ENVIES.map(function (q) { return l.indexOf(q[1]) >= 0 || l.indexOf(q[2]) >= 0; }); };
  var AVIS = trieur({ carte: { x: 180, y: 76, l: 270, h: 92, max: 20, t: 17 }, fond: function () { return D.dehors(150); },
    endroits: [{ nom: 'On peut vérifier', x: 14, y: 156, l: 160, h: 128, ty: 24, t: 17, f: '#dcecfb', dy: 12, dessin: function () { return c(-4, -4, 17, '#fff', S3) + t('M9 9L22 22', 6) + t('M-11-4l5 6 9-12', 3.400, '#2c9a55'); } }, { nom: 'C’est un avis', x: 186, y: 156, l: 160, h: 128, ty: 24, t: 17, f: '#fff0c9', dy: 12, dessin: ico('parole', 1.800) }],
    cartes: [['Le terrain de ballon coûte 5 pièces.', 0, 'Un prix se lit sur un devis : tout le monde trouvera le même.', 'lapin'], ['Un potager, c’est plus beau qu’un manège.', 1, 'Peut-on mesurer « plus beau » ? Un autre peut trouver le contraire.', 'poule'], ['Le pré fait six carrés.', 0, 'Il suffit de les compter. Chacun trouvera six.', 'ours'], ['Il y a déjà une mare au village d’à côté.', 0, 'On peut aller voir si c’est vrai.', 'grenouille'], ['Les bancs, personne n’aime ça.', 1, 'Personne ? Loup parle surtout pour lui.', 'loup'], ['On devrait penser aux plus vieux d’abord.', 1, '« On devrait » : c’est une idée à discuter, avec des raisons.', 'souris']] });
  L.push({ id: 'pre', lieu: 2, niv: 10.5, titre: 'Le grand pré', ico: function () { return a(-15, -12, D.O.ballon(), 0.800) + a(17, -10, manege(), 0.800) + a(0, 18, potager(), 0.900); },
    init: function (n) { var e = AVIS.init(n); e.pre = []; return e; },
    scene: function (e) {
      if (e.o.trier && !e.o.plan) return AVIS.dessin(e);
      var s = D.dehors(104), ok = V.contents(e.pre), X0 = 18, fige = e.o.plan !== 1;
      s += ENVIES.map(function (q, i) { var X = 38 + i * 71; return r(X - 33, 5, 66, 92, 14, ok[i] ? '#d3f3d6' : '#fffaf0', S2) + a(X, 34, D.tete(q[0], ok[i] ? 'bravo' : 'content', 0.420)) + a(X - 15, 78, PROJETS[q[1]][3](), 0.620) + a(X + 15, 78, PROJETS[q[2]][3](), 0.620) + (ok[i] ? D.coche(X + 24, 14, 1, 9) : ''); }).join('');
      s += D.zone('pre', 'Le pré', 10, 104, 340, 92, r(10, 104, 340, 92, 14, '#8ccb68', S3) + [0, 1, 2, 3, 4, 5].map(function (i) { return r(X0 + i * 54 + 2, 112, 50, 50, 8, '#a8dc78', ' stroke="#fff" stroke-width="2" stroke-dasharray="5 5"'); }).join(''));
      s += a(36, 179, D.piecette(0.900)) + x(64, 185, 17, BOURSE - V.prix(e.pre));
      var x0 = X0; s += e.pre.map(function (i) { var q = PROJETS[i], l = q[2] * 54, X = x0 + l / 2, d = r(-l / 2 + 3, -24, l - 6, 48, 9, '#fffaf0', S2) + a(0, 0, q[3](), 1.050); x0 += l; return fige ? a(X, 137, d) : D.piece('p' + i, q[0], X, 137, d, l - 4, 50); }).join('');
      if (fige) return s;
      s += D.zone('res', 'Les projets', 4, 204, 352, 94, r(4, 204, 352, 94, 14, 'rgba(255,250,236,.94)', S2));
      return s + PROJETS.map(function (q, i) { var X = 38 + i * 70.500, k, m = ''; if (e.pre.indexOf(i) >= 0) return ''; for (k = 0; k < q[2]; k++) m += r(-q[2] * 6.500 + k * 13, 29, 11, 11, 2, '#a8dc78', S2); return D.piece('p' + i, q[0], X, 250, r(-32, -42, 64, 86, 11, '#fff', S2) + a(0, -19, q[3](), 1) + a(-9, 15, D.piecette(0.720)) + x(11, 21, 17, q[1]) + m, 64, 86); }).join('');
    },
    poser: function (e, q, z, Z) {
      if (e.o.trier && !e.o.plan) return AVIS.poser(e, q, z, Z);
      var i = +q.slice(1), k = e.pre.indexOf(i); if (z === 'res') { if (k >= 0) { e.pre.splice(k, 1); Z.bruit('enleve'); } return; } if (k >= 0) return;
      if (V.prix(e.pre) + PROJETS[i][1] > BOURSE) return 'Le village n’a que 12 pièces. Retire un projet du pré, ou prends-en un moins cher.';
      if (V.carres(e.pre) + PROJETS[i][2] > CARRES) return 'Il n’y a plus assez de carrés. Retire un projet du pré.';
      e.pre.push(i); Z.bruit('pose');
    },
    etapes: [{ dit: 'Le village a un grand pré vide, et cinq habitants ont des envies différentes. Peut-on les contenter tous ?', pari: ['Oui, en cherchant bien', 'Non, il faut choisir un camp'] },
      AVIS.etape('À la réunion, chacun parle. Ce qu’il dit, peut-on le vérifier, ou est-ce un avis ?', 'Un fait se vérifie, un avis se discute. Les deux sont utiles, mais on ne les mélange pas.'),
      { dit: 'Fais un plan : 12 pièces, 6 carrés. Chacun est content s’il a au moins une de ses deux envies.', debut: function (e) { e.o.plan = 1; }, si: function (e) { return V.contents(e.pre).every(Boolean); }, oui: 'Tous les cinq ont quelque chose ! Il existe trois plans qui marchent : tu en as trouvé un.', aussi: function () { return 'Sous chaque projet : son prix, et le nombre de carrés qu’il prend.'; } },
      { dit: 'Ours défend les bancs devant tout le village. Quelle raison peut convaincre les autres ?', debut: function (e) { e.o.plan = 2; }, choix: ['Chacun pourra s’y reposer, même les plus vieux', 'J’en ai envie depuis très longtemps', 'Mon cousin en a dans son village'], oui: 'Oui ! Cette raison parle de tous, pas seulement d’Ours. C’est l’intérêt général.', non: 'Cette raison ne parle que d’Ours. Que gagnent les autres ?' },
      { dit: 'La mairie a deux plans possibles. Quand doit-elle écouter les habitants ?', choix: ['Avant le vote, pour pouvoir changer le plan', 'Après le vote, pour expliquer le plan', 'Pendant les travaux, pour voir le plan'], oui: 'Oui. Un avis ne sert que si le plan peut encore changer.', non: 'À ce moment-là, le plan est déjà choisi. Leur avis peut-il encore compter ?' },
      { dit: 'Deux idées s’opposent. Laquelle défendrais-tu, et avec quelle raison ?', pari: ['Un plan qui plaît un peu à tout le monde', 'Un plan qui plaît beaucoup au plus grand nombre'] }],
    retenir: 'Un compromis : chacun renonce à une envie, pour que tous y gagnent quelque chose.',
    cartes: [['D’où vient le mot « compromis » ?', 'Du latin « compromittere » : promettre ensemble. Deux personnes fâchées promettaient d’accepter la décision d’une troisième.'], ['Dans une vraie commune, qui décide ?', 'Les élus du conseil municipal. Avant un projet, ils peuvent réunir les habitants pour en parler : c’est une concertation. La décision finale reste aux élus.'], ['Et si je ne suis pas d’accord avec toi ?', 'Alors dis ta raison, puis redis la mienne avec tes mots. Si je réponds « oui, c’est bien cela », nous pouvons vraiment discuter.']],
    methode: 'Pour défendre une idée, donne une raison qui compte aussi pour les autres.', maison: 'Choisissez une sortie en famille. Chacun dit deux envies, puis cherchez ce qui contente tout le monde.', jeux: [['jeu-philo', 'Donner ses raisons'], ['jeu-gazette', 'Un fait ou un avis ?']] });

  /* ════════ 4. PARTAGER ════════ */
  var DONS = [['ours', 8], ['lapin', 4], ['canard', 3], ['souris', 1]], PRIX = 10;
  V.DONS = DONS; V.PRIX = PRIX;
  L.push({ id: 'pont', lieu: 3, niv: 5, titre: 'Le pont', ico: function () { return a(0, 14, D.LIEUX.pont(), 0.56); },
    init: function () { return { a: DONS.map(function (q) { return q[1]; }), k: 0, o: {} }; },
    scene: function (e) {
      var s = D.dehors(96), n = 16 - P.somme(e.a), k = e.k;
      s += p('M94 128C84 106 116 96 150 98C176 90 214 92 236 102C268 104 280 124 266 142C262 164 226 172 184 170C140 174 92 160 94 128Z', 'url(#vEau)', S2) + t('M140 112q8-5 16 0t16 0M176 134q8-5 16 0t16 0M136 148q8-5 16 0', 2.600, '#d9f3ff') + D.arbre(330, 116, 0.8) + D.arbre(28, 108, 0.7);
      if (k) s += '<g clip-path="inset(0 ' + D.n(100 - k * 100) + '% 0 0)">' + p('M88 124C120 78 240 78 272 124H254C230 100 130 100 106 124Z', '#d9b27c', S3) + t('M98 116V92M138 98V72M180 92V66M222 98V72M262 116V92M98 92Q180 34 262 92', 4, '#8a5a30') + '</g>';
      if (k >= 1) s += D.hab('souris', 180, 92, 0.5, 'bravo') + D.hab('lapin', 142, 98, 0.45, 'bravo') + D.hab('poule', 220, 98, 0.5, 'bravo'); else s += D.hab('poule', 296, 128, 0.52, 'content') + D.panneau(180, 76, 118, 'Prix : ' + PRIX, '#fff', 17);
      s += D.zone('coffre', 'Le coffre du village', 118, 142, 124, 62, a(180, 198, D.coffre(n), 1.200)) + c(226, 160, 18, n >= PRIX ? '#b9f0c8' : '#ffc445', S2) + x(226, 167, 20, n);
      return s + DONS.map(function (q, i) { var X = 48 + i * 88, m = D.hab(q[0], X - 14, 292, 0.62, e.k >= 1 ? 'bravo' : 'content'), v = e.a[i], d = (v > 1 ? D.piecette(1.100) + a(3, -5, D.piecette(1.100)) : D.piecette(1.100)); return m + (v ? (e.o.donner || (e.o.seule && i === 3) ? D.piece('d' + i, 'Une pièce de ' + D.nom(q[0]) + ', il en a ' + v, X + 24, 254, d, 52, 52) : a(X + 24, 254, d)) + x(X + 24, 290, 15, '× ' + v) : ''); }).join('');
    },
    poser: function (e, q, z, Z) { var i = +q.slice(1); if (16 - P.somme(e.a) >= PRIX) return 'Il y en a déjà assez !'; e.a[i]--; Z.bruit('enleve'); },
    outils: function (e) { return e.o.batir && !e.k ? [{ nom: 'Construire le pont', cl: 'un', f: function (e, Z) { Z.bruit('machine'); Z.anime(1800, function (k) { e.k = k; }); } }] : []; },
    etapes: [{ dit: 'Souris voudrait un pont. Il coûte 10 pièces. Peut-elle le payer toute seule ?', pari: ['Oui', 'Non'] },
      { dit: 'Essaie : mets sa pièce dans le coffre.', ouvre: 'seule', si: function (e) { return !e.a[3]; }, oui: '1 pièce sur 10. Toute seule, elle attendra longtemps !' },
      { dit: 'Et tous ensemble ? Prends des pièces chez les autres, jusqu’à 10.', ouvre: 'donner', si: function (e) { return 16 - P.somme(e.a) >= PRIX; }, oui: '10 pièces ! Personne n’a payé le pont tout seul.' },
      { dit: 'Alors, au travail !', ouvre: 'batir', si: function (e) { return e.k >= 1; }, oui: 'Le voilà !' },
      { dit: 'Qui a le droit de passer sur le pont ?', choix: ['Tout le monde', 'Seulement celui qui a le plus donné', 'Seulement les grands'], oui: 'Oui, même Poule, qui arrive juste. Il est à tous.', non: 'C’est le pont du village. Regarde qui est dessus !' },
      { dit: 'Ours a 8 pièces, Souris en avait 1. Qui devrait donner le plus ?', pari: ['Tous pareil', 'Celui qui en a le plus', 'Celui qui passe le plus'] }],
    retenir: 'Ce qu’on ne peut pas payer seul, on peut le payer ensemble. Et tous s’en servent.',
    cartes: [['Comment s’appelle l’argent que chacun met pour tous ?', 'L’impôt. Il paie des écoles, des hôpitaux, des bus. Le mot vient d’un verbe latin qui veut dire « poser sur ».'], ['Et toi, en paies-tu déjà ?', 'Oui, un tout petit peu ! Dans le prix d’un jouet, il y a une taxe, la TVA. Toute personne qui achète la paie.']],
    methode: 'Un problème trop gros pour un ? Demande qui d’autre en profiterait, et partagez.', maison: 'En marchant dehors, compte cinq choses qui sont à tout le monde : un banc, un feu, un arbre…', jeux: [['jeu-ponts', 'Construis un pont solide'], ['jeu-monnaie', 'Compter des pièces']] });

  var CAISSES = [['Apprendre', 'livre', 'ecole', 'lapin'], ['Soigner', 'soin', 'soin', 'souris'], ['Jouer', 'ballon', 'parc', 'canard'], ['Laver, trier', 'eau', 'eau', 'ours']], SOUS = 8, ORAGE = 3;
  V.SOUS = SOUS; V.ORAGE = ORAGE;
  L.push({ id: 'budget', lieu: 3, niv: 7, titre: 'Huit pièces', ico: function () { return [[-15, 8], [15, 8], [0, -14]].map(function (q) { return a(q[0], q[1], D.piecette(1.350)); }).join(''); },
    init: function () { return { m: [0, 0, 0, 0], pont: 0, reste: SOUS, o: {} }; },
    scene: function (e) {
      var s = D.dehors(80), cas = e.o.orage;
      s += CAISSES.map(function (q, i) { var X = i % 2 ? 188 : 8, Y = i < 2 ? 6 : 102, v = e.m[i], j, b = ''; for (j = 0; j < v; j++) b += a(X + 15 + (j % 8) * 14, Y + 79, D.piecette(0.560)); return D.zone('b' + i, q[0], X, Y, 164, 92, r(X, Y, 164, 92, 14, v ? '#fffaf0' : '#e3e0ec', S3) + x(X + 62, Y + 21, 15.500, q[0]) + D.objet(q[1], X + 28, Y + 46, 0.900) + a(X + 84, Y + 47, D.tete(q[3], v ? v > 2 ? 'bravo' : 'content' : 'triste', 0.380)) + b) + (v && (e.o.placer || cas) && !e.o.fini ? D.g('r' + i, 'Reprendre une pièce : ' + q[0], r(X + 114, Y + 2, 48, 50, 12, '#fff', ' opacity="0"') + c(X + 140, Y + 26, 15, '#ffd9d0', S2) + t('M' + (X + 133) + ' ' + (Y + 26) + 'h14', 3.600)) : ''); }).join('');
      if (cas) s += D.zone('pont', 'Le pont cassé', 178, 202, 176, 88, r(178, 202, 176, 88, 14, e.pont >= ORAGE ? '#d3f3d6' : '#cfe2f8', S3) + a(238, 264, e.pont >= ORAGE ? D.LIEUX.pont() : p('M-54 0C-46-18-28-24-14-24L-18-12C-28-11-36-7-40 0ZM54 0C46-18 30-24 18-24L20-12C28-11 36-7 40 0Z', '#d9b27c', S3) + t('M-40 9q8-4 16 0t16 0t16 0', 3, '#3b93cf'), 0.720) + x(318, 238, 22, e.pont + ' / ' + ORAGE) + a(318, 264, D.piecette(1)));
      s += r(cas ? 10 : 78, 206, cas ? 156 : 204, 82, 16, '#fff3c9', S3) + x(cas ? 116 : 224, 254, 20, '× ' + e.reste);
      return s + (e.reste ? e.o.placer || cas ? D.piece('s', 'Une pièce', cas ? 54 : 138, 247, D.piecette(1.900), 60, 60) : a(cas ? 54 : 138, 247, D.piecette(1.900)) : '');
    },
    toucher: { r0: function (e, Z) { V.rendre(e, 0, Z); }, r1: function (e, Z) { V.rendre(e, 1, Z); }, r2: function (e, Z) { V.rendre(e, 2, Z); }, r3: function (e, Z) { V.rendre(e, 3, Z); } },
    poser: function (e, q, z, Z) { if (z === 'pont') { if (e.pont >= ORAGE) return 'Le pont est réparé, garde ta pièce.'; e.pont++; } else e.m[+z.slice(1)]++; e.reste--; Z.bruit('enleve'); },
    etapes: [{ dit: 'Le coffre du village a 8 pièces pour toute l’année. Peut-on tout faire avec ?', pari: ['Oui, tout', 'Non, il faut choisir'] },
      { dit: 'C’est toi qui décides. Pose les 8 pièces où tu veux.', ouvre: 'placer', si: function (e) { return !e.reste; }, oui: function (e) { var z = e.m.indexOf(0); return z < 0 ? 'Chacun a quelque chose.' : 'Pour « ' + CAISSES[z][0] + ' », il n’y a rien. ' + maj(D.nom(CAISSES[z][3])) + ' est triste.'; } },
      { dit: 'Aïe, l’orage a cassé le pont ! Reprends 3 pièces ailleurs, avec le bouton moins, et pose-les sur le pont.', ouvre: 'orage', si: function (e) { return e.pont >= ORAGE && !e.reste; }, oui: 'Le pont est réparé.' },
      { dit: 'Quand tu mets une pièce quelque part, que se passe-t-il ?', debut: function (e) { e.o.fini = 1; }, choix: ['Elle ne peut plus servir ailleurs', 'Elle revient toute seule', 'Il y en a deux fois plus'], oui: 'Oui ! Choisir, c’est aussi laisser quelque chose de côté.', non: 'Souviens-toi du pont : d’où venaient ses trois pièces ?' }],
    retenir: 'Un budget, c’est une liste de choix. Il n’y a pas une seule bonne réponse, alors on en discute.',
    cartes: [['Qui fait ce choix pour tout le pays ?', 'Chaque année, les députés et les sénateurs discutent et votent la loi de finances : combien on prend, et à quoi cela sert.'], ['Et dans ta commune ?', 'Le conseil municipal se réunit, et il vote le budget de la commune. Ses réunions sont ouvertes : on peut y aller écouter.']],
    methode: 'Avant de dépenser, garde un peu pour l’orage.', maison: 'Avec un grand, partagez dix haricots entre les dépenses de la semaine. Puis enlevez-en trois !', jeux: [['jeu-monnaie', 'Tenir son budget'], ['jeu-ferme', 'Les comptes de la ferme']] });

  V.rendre = function (e, i, Z) { if (!e.m[i]) return; e.m[i]--; e.reste++; Z.bruit('enleve'); };

  var QUI = trieur({ carte: { x: 180, y: 52, l: 290, h: 74, max: 22, t: 17 }, fond: function () { return D.dehors(110); },
    endroits: [{ nom: 'La commune', x: 8, y: 104, l: 168, h: 88, ty: 23, t: 17, f: '#fff0cf', dy: 34, dessin: function () { return a(0, 0, D.maison(-30, 0, 0.62) + D.maison(8, 0, 0.72) + D.maison(42, 0, 0.55)); } }, { nom: 'Le département', x: 184, y: 104, l: 168, h: 88, ty: 23, t: 17, f: '#dff5d3', dy: 36, dessin: function () { return D.arbre(-40, 0, 0.62) + D.maison(-8, 0, 0.6) + D.maison(26, 0, 0.6) + D.arbre(56, 0, 0.5); } }, { nom: 'La région', x: 8, y: 200, l: 168, h: 88, ty: 23, t: 17, f: '#d6ecfb', dy: 34, dessin: function () { return r(-62, -30, 60, 26, 7, '#e8607a', S2) + r(2, -30, 60, 26, 7, '#e8607a', S2) + [-52, -34, 12, 30].map(function (X) { return r(X, -25, 13, 10, 2, '#dff3fb', S2); }).join('') + [-50, -14, 14, 50].map(function (X) { return c(X, -2, 5, '#4a4668', S2); }).join(''); } }, { nom: 'L’État', x: 184, y: 200, l: 168, h: 88, ty: 23, t: 17, f: '#e6e0f8', dy: 40, dessin: function () { return a(0, 0, D.LIEUX.mairie(), 0.480); } }],
    cartes: [['Les murs de l’école primaire', 0, 'Le bâtiment de ton école est tout près de chez toi : qui est le plus proche ?', 'livre'], ['Les murs du collège', 1, 'Il y a moins de collèges que d’écoles. Un cran au-dessus de la commune !', 'livre'], ['Les murs du lycée', 2, 'École, collège, lycée : on monte d’un cran à chaque fois.', 'livre'], ['L’armée', 3, 'Elle protège tout le pays : il n’y en a qu’une.', 'abri'], ['Se marier à la mairie', 0, 'C’est le maire qui marie, dans sa commune.', 'calin'], ['Le salaire des professeurs de l’école', 3, 'Piège ! Les murs sont à la commune, mais les professeurs sont payés par tout le pays.', 'parole'], ['Les trains régionaux', 2, 'L’indice est dans le nom !', 'valise']] });
  L.push({ id: 'qui', lieu: 3, niv: 9, titre: 'Qui s’en occupe ?', ico: function () { return a(0, 24, D.LIEUX.mairie(), 0.560); }, init: QUI.init, scene: QUI.dessin, poser: QUI.poser,
    etapes: [{ dit: 'Le toit de l’école fuit. Qui faut-il appeler ?', pari: ['Le Président', 'La mairie', 'Le roi'] },
      QUI.etape('Du plus proche au plus grand : qui s’occupe de quoi, en France ? Pose chaque carte.', 'Chacun a sa part.'),
      { dit: 'Pourquoi ne pas tout confier à une seule personne ?', choix: ['Ceux qui sont près voient mieux le problème', 'Parce qu’il y a trop de crayons', 'Pour que personne ne fasse rien'], oui: 'Oui ! Et pour l’armée ou les lois, au contraire, on décide pour tout le pays.', non: 'Pense au toit qui fuit : qui le voit le premier ?' }],
    retenir: 'La commune, le département, la région, l’État : du plus proche au plus grand.',
    cartes: [['Que veut dire « maire » ?', 'Il vient du latin « major » : plus grand. Le maire n’est pas plus grand que toi : ce sont les habitants qui choisissent son conseil.'], ['Et les enfants, peuvent-ils siéger ?', 'Dans certaines communes, oui. En 1979, Schiltigheim, près de Strasbourg, a créé un conseil municipal d’enfants. Des centaines de villes l’ont fait ensuite.'], ['Est-ce pareil dans les autres pays ?', 'Non, chaque pays découpe à sa façon. Mais presque partout, on retrouve l’idée d’un étage proche des gens et d’un étage pour tout le pays.']],
    methode: 'Devant un problème, cherche d’abord qui peut vraiment agir. On perd moins de temps.', maison: 'Cherche avec un grand le nom de ton maire, et une chose décidée par ta commune.', jeux: [['jeu-france', 'La carte de France'], ['jeu-metiers', 'Qui fait quoi ?']] });

  /* ════════ 5. ENSEMBLE ════════ */
  function tour() { return p('M-3-20H3L6 0L16 19H8Q0 6-8 19H-16L-6 0Z', '#9a8f86', S2) + t('M-7 1H7M-9 8H9', 2.400); }
  var SYMB = trieur({ carte: { x: 180, y: 64, l: 190, h: 100, max: 24, t: 16, haut: 1 }, fond: function () { return D.dehors(140); },
    endroits: [{ nom: 'La République', x: 8, y: 128, l: 168, h: 158, ty: 25, t: 18, f: '#e4ecfb', dy: 50, dx: -10, dessin: function () { return D.drapeau(-22, 20, 1.600); } }, { nom: 'Un souvenir', x: 184, y: 128, l: 168, h: 158, ty: 25, t: 18, f: '#ffeccc', dy: 16, dessin: ico('valise', 2) }],
    cartes: [['La Marseillaise', 0, 'C’est la chanson du pays : son hymne.', 'note'], ['Le croissant', 1, 'Il est très bon, mais il ne représente pas la République !', 'croissant'], ['Liberté, Égalité, Fraternité', 0, 'Ces trois mots sont la devise du pays.', 'devise'], ['La tour Eiffel', 1, 'Tout le monde la connaît, mais c’est un monument, pas un symbole officiel.', tour], ['Marianne', 0, 'Avec son bonnet rouge, elle représente la République, dans les mairies.', 'marianne'], ['Le 14 juillet', 0, 'C’est la fête nationale, la fête de tout le pays.', 'fete']] });
  var POTS = [['bleu', '#2f57b8'], ['blanc', '#ffffff'], ['rouge', '#e0463f']], MEL = [1, 2, 0];
  L.push({ id: 'symboles', lieu: 4, niv: 6, titre: 'Les signes du pays', ico: function () { return D.drapeau(-28, 32, 1.450); },
    init: function (n) { var e = SYMB.init(n); e.f = [-1, -1, -1]; return e; },
    scene: function (e) {
      if (e.o.trier) return SYMB.dessin(e);
      var s = D.dehors(200) + r(52, 14, 9, 262, 4, '#8a7a68', S2) + c(56, 12, 8, 'url(#vOr)', S2);
      s += [0, 1, 2].map(function (i) { var X = 62 + i * 80, k = e.f[i]; return D.zone('b' + i, 'Bande ' + (i + 1), X, 24, 80, 156, p('M' + X + ' ' + (i === 1 ? 24 : 24) + 'q40 ' + (i % 2 ? 12 : -10) + ' 80 0V180q-40 ' + (i % 2 ? 12 : -10) + '-80 0Z', k < 0 ? '#dcd8e4' : POTS[k][1], S3) + (k < 0 ? x(X + 40, 112, 30, '?', ' fill="#8d88a6"') : '')); }).join('');
      return s + MEL.map(function (k, i) { var X = 110 + i * 86, d = p('M-22-12L-17 24H17L22-12Z', '#c6d2e2', S2) + el(0, -12, 22, 8, POTS[k][1], S2) + p('M-13-7Q-12 10-7 8Q-3 6-4-5Z', POTS[k][1], S2); return e.f.indexOf(k) >= 0 ? '' : e.o.peindre ? D.piece('p' + k, 'Le pot ' + POTS[k][0], X, 242, d, 60, 64) : a(X, 242, d); }).join('');
    },
    poser: function (e, q, z, Z) { if (e.o.trier) return SYMB.poser(e, q, z, Z); var k = +q.slice(1); if (+z.slice(1) !== k) return ['Le bleu est tout contre le mât.', 'Le blanc est au milieu.', 'Le rouge flotte au bout.'][k]; e.f[k] = k; Z.bruit('pose'); },
    etapes: [{ dit: 'Le drapeau français a perdu ses couleurs. Laquelle touche le mât ?', pari: ['Le bleu', 'Le blanc', 'Le rouge'] },
      { dit: 'Repeins-le : pose chaque pot sur sa bande.', ouvre: 'peindre', si: function (e) { return e.f.indexOf(-1) < 0; }, oui: 'Bleu, blanc, rouge !' },
      SYMB.etape('Est-ce un signe de la République, ou un souvenir de vacances ?', 'Bien rangé !'),
      { dit: 'Dans la devise, que veut dire « Égalité » ?', choix: ['Tous ont les mêmes droits', 'Tous se ressemblent', 'Tous ont la même taille'], oui: 'Oui ! On peut être très différents, et avoir les mêmes droits.', non: 'Regarde Ours et Souris : pas la même taille, mais les mêmes droits.' }],
    retenir: 'Un symbole est un signe que tout le monde reconnaît. Il dit : nous sommes ensemble.',
    cartes: [['La Marseillaise est-elle née à Marseille ?', 'Non, à Strasbourg ! Rouget de Lisle l’a écrite en avril 1792. Des volontaires venus de Marseille l’ont chantée en entrant dans Paris : le nom est resté.'], ['Que veut dire « République » ?', 'Du latin « res publica » : la chose de tous. Le pays n’est pas à un roi, il est à tous.'], ['Marianne est-elle dans la Constitution ?', 'Non ! L’article 2 cite la langue, le drapeau, l’hymne et la devise. Marianne est connue de tous, mais ce texte n’en parle pas.']],
    methode: 'Pour retenir un ordre, accroche-le à un endroit : le bleu contre le mât.', maison: 'Trouve une mairie ou une école, et compte les signes : drapeau, devise, Marianne.', jeux: [['jeu-tour-du-monde', 'Les drapeaux du monde'], ['jeu-origines', 'D’où viennent les mots']] });

  var CROIRE = trieur({ carte: { x: 180, y: 76, l: 270, h: 96, max: 21, t: 17 }, fond: function () { return D.dehors(150); },
    endroits: [{ nom: 'J’ai le droit', x: 14, y: 156, l: 160, h: 128, ty: 24, t: 18, f: '#dff5d3', dy: 12, dessin: function () { return a(0, 0, D.tete('lapin', 'bravo', 0.620)); } }, { nom: 'Pas le droit', x: 186, y: 156, l: 160, h: 128, ty: 24, t: 18, f: '#ffe0d6', dy: 14, dessin: function () { return c(0, 0, 26, '#e0463f', S3) + r(-16, -5, 32, 10, 2, '#fff'); } }],
    cartes: [['Croire en un dieu', 0, 'Chacun est libre de croire. C’est un droit.', 'chat'], ['Ne croire en aucun dieu', 0, 'Chacun est libre de ne pas croire. C’est un droit aussi.', 'grenouille'], ['Obliger un ami à croire comme moi', 1, 'Il est libre, lui aussi. Personne ne peut l’obliger.', 'loup'], ['Changer d’avis en grandissant', 0, 'Ta pensée est à toi : elle peut changer.', 'canard'], ['Se moquer d’un ami pour ce qu’il croit', 1, 'On peut discuter des idées, mais on respecte la personne.', 'renard'], ['Un maître qui dit : « Ma religion est la meilleure »', 1, 'À l’école, il enseigne à tous : il ne choisit pas à leur place.', 'ours']] });
  L.push({ id: 'croire', lieu: 4, niv: 9, titre: 'Croire ou non', ico: function () { return a(-17, 4, D.tete('chat', 'content', 0.460)) + a(18, 4, D.tete('grenouille', 'content', 0.460)); }, init: CROIRE.init, scene: CROIRE.dessin, poser: CROIRE.poser,
    etapes: [{ dit: 'Sur la place, certains croient en un dieu, d’autres non. Le village doit-il choisir pour eux ?', pari: ['Oui, un seul choix pour tous', 'Non, chacun choisit'] },
      CROIRE.etape('A-t-on le droit, à l’école publique, en France ? Pose chaque carte.', 'Tout est rangé.'),
      { dit: 'Pourquoi l’école publique ne choisit-elle aucune religion ?', choix: ['Pour que chacun s’y sente chez soi', 'Parce que les religions sont interdites', 'Parce qu’on n’a pas le temps'], oui: 'Oui. Elle ne choisit pas, pour que toi, tu sois libre.', non: 'Croire est un droit : tu viens de le ranger du bon côté.' }],
    retenir: 'Chacun est libre de croire ou de ne pas croire. L’État, lui, ne choisit pas.',
    cartes: [['Quel est le mot pour cela ?', 'La laïcité. La loi du 9 décembre 1905 dit deux choses : la République assure la liberté de conscience, et elle ne reconnaît ni ne paie aucune religion.'], ['Est-ce la même chose partout ?', 'Non. Au Royaume-Uni, par exemple, le roi est à la tête de l’Église d’Angleterre, et chacun y est libre de croire ou non. Les pays n’ont pas tous pris le même chemin.']],
    methode: 'Pour bien discuter : on parle de l’idée, jamais contre la personne.', maison: 'Demande à deux grands, qui ne pensent pas pareil, d’expliquer leur idée. Écoute sans couper.', jeux: [['jeu-philo', 'Plusieurs avis sur une question'], ['jeu-mythes', 'Les grands récits du monde']] });

  /* ════════ TOUTE LA CARTE ════════ */
  var CARTE = trieur({ petit: 5, carte: { x: 180, y: 144, l: 128, h: 82, max: 15, t: 15.500, haut: 1 }, fond: function () { return D.dehors(110) + [[62, 60], [298, 60], [62, 234], [298, 234], [180, 40]].map(function (q) { return t('M180 144L' + q[0] + ' ' + q[1], 9, '#f3dcae'); }).join(''); },
    endroits: V.LIEUX.map(function (q, i) { return { nom: q.nom, x: [6, 242, 124, 6, 242][i], y: [56, 56, 2, 196, 196][i], l: 112, h: 94, ty: 19, t: 15.500, f: '#fff', dy: 34, dessin: function () { return a(0, 0, D.LIEUX[q.id](), [0.560, 0.460, 0.470, 0.620, 0.660][i]); } }; }),
    cartes: [['Chacun son tour', 0, 'Pense au toboggan !', 'ballon'], ['Être soigné', 1, 'C’est l’une des lampes de la nuit.', 'soin'], ['Voter', 2, 'Où as-tu trouvé l’urne ?', function () { return a(0, 18, D.urne(6), 0.560); }], ['L’impôt', 3, 'Souviens-toi du coffre et du pont.', function () { return D.piecette(1.500); }], ['La devise', 4, 'Liberté, Égalité, Fraternité : elle nous réunit.', 'devise'], ['La loi', 0, 'C’est une règle, pour tout un pays.', 'parchemin'], ['Avoir un nom', 1, 'Chaque enfant y a droit dès sa naissance.', 'nom'], ['Le rideau', 2, 'Il sert à voter sans avoir peur.', function () { return p('M-17-18H17V16Q11 11 6 16T-6 16T-17 16Z', 'url(#vRideau)', S2) + t('M-20-18H20', 4, '#8a5a30'); }], ['Le budget', 3, 'Ce sont les choix faits avec l’argent de tous.', 'caisse'], ['Croire ou non', 4, 'Chacun est libre, sur la même place.', 'parole']] });
  L.push({ id: 'carte', lieu: 5, niv: 7, titre: 'Range la carte', ico: function () { return c(0, 0, 9, '#ffc445', S3) + [[-24, -18], [24, -18], [0, -28], [-22, 20], [22, 20]].map(function (q, i) { return t('M0 0L' + q[0] + ' ' + q[1], 3.500) + c(q[0], q[1], 8, V.LIEUX[i].ton, S2); }).join('') + c(0, 0, 9, '#ffc445', S3); }, init: CARTE.init, scene: CARTE.dessin, poser: CARTE.poser,
    etapes: [CARTE.etape('Où va chaque idée ? Pose-la sur son lieu.', 'Toute la carte est rangée !'),
      { dit: 'Tu dois tout expliquer à un ami. Par quoi commences-tu ?', choix: ['Par les cinq lieux, puis les détails', 'Par un petit détail', 'Par la fin'], oui: 'Oui ! L’ensemble d’abord : les détails ont alors un endroit où se poser.', non: 'Sans la carte, ton ami ne saura pas où ranger ce détail.' }],
    retenir: 'Des règles, des droits, décider, partager, vivre ensemble : cinq idées qui tiennent un village.',
    cartes: [['Pourquoi est-ce plus facile à retenir ainsi ?', 'Dix idées en vrac, c’est beaucoup. Cinq lieux avec deux idées chacun, c’est simple : on retrouve le lieu, et l’idée revient.']],
    methode: 'Pour apprendre une leçon : trouve d’abord ses trois à cinq grandes idées, puis range les détails dessous.', maison: 'Raconte ta journée en quatre grands moments. Dessine-les et montre-les à quelqu’un.', jeux: [['univers', 'La grande carte des savoirs'], ['jeu-notions', 'Une idée qui grandit']] });

  V.QUI = QUI; V.trieurs = { BONNE: BONNE, QUI: QUI, SYMB: SYMB, CROIRE: CROIRE, CARTE: CARTE, AVIS: AVIS }; V.ETAPES = ETAPES; V.CHOSES = CHOSES; V.DROITS = DROITS; V.un = function (id) { return L.filter(function (q) { return q.id === id; })[0]; };
  R.Village = V; if (typeof module !== 'undefined' && module.exports) module.exports = V;
})(typeof window !== 'undefined' ? window : globalThis);
