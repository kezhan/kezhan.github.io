/* Une ville est née ici : cinq lieux et dix-sept situations. Les petites histoires et les vraies villes sont sourcées dans outils-jeux/sources.md ; les nombres de maisons sont un modèle inventé, et le jeu le dit.
 * Une situation : { id, lieu (0 à 4 ; 5 : tout le pays), niv (jamais affiché), titre, ico, init(n), scene(e), etapes, retenir, cartes: [[question, réponse]], methode, maison, jeux: [[dossier ou adresse, ce qu'on y fait]] }
 *   poser(e, pièce, endroit, Z) : ce que fait une pièce posée ; elle rend un conseil si ce n'est pas là (la pièce revient, rien n'est perdu). outils(e) : les boutons.
 *   une étape : { dit, pari } (on dit ce qu'on croit, sans note), { dit, ouvre, si, oui } (on agit), ou { dit, choix, oui, non } (la première réponse est la bonne ; elles sont mélangées à l'écran). aussi : ce que la voix ajoute. */
(function (R) {
  'use strict';
  var N = typeof require !== 'undefined' && typeof window === 'undefined', D = R.Dessins || (N && require('./dessins.js')), P = R.Compte || (N && require('./compte.js'));
  var a = D.a, p = D.p, t = D.t, c = D.c, r = D.r, x = D.x, el = D.e, S1 = D.S1, S2 = D.S2, S3 = D.S3, V = {}, L = V.liste = [];
  function point(t) { return /[.!?]( »)?$/.test(t) ? t : t + '.'; }
  function ico(k, z) { return function () { return D.objet(k, 0, 0, z || 1.45); }; }
  function mix(u, v, k) { return u + (v - u) * k; }
  function combien(l) { return l.filter(function (v) { return v; }).length; }
  function s_(n, m) { return n + ' ' + m + (n > 1 ? 's' : ''); }
  // le tiroir du bas, où attendent les pièces
  function tiroir(y) { return r(6, y, 348, 296 - y, 14, 'rgba(255,250,236,.93)', S2); }
  function blanc(o) { return ' stroke="#fff" stroke-width="' + (o || 4) + '" paint-order="stroke" stroke-linejoin="round" fill="#2b2a4c"'; }
  V.LIEUX = [
    { id: 'pays', nom: 'S’installer', dit: 'Où poser un village ?', ton: '#3d9a4a', x: 104, y: 118 },
    { id: 'ville', nom: 'La ville', dit: 'Comment vit une grande ville ?', ton: '#d0573c', x: 188, y: 190 },
    { id: 'mer', nom: 'La mer', dit: 'Vivre au bord de la mer', ton: '#2a86bd', x: 66, y: 252 },
    { id: 'campagne', nom: 'La campagne', dit: 'Vivre à la campagne', ton: '#c58a12', x: 294, y: 240 },
    { id: 'montagne', nom: 'La montagne', dit: 'Vivre à la montagne', ton: '#6d6a94', x: 288, y: 106 }
  ];

  /* ---------- ranger des cartes, l'une après l'autre ----------
   * cartes : [texte, numéro de l'endroit, pourquoi pas ailleurs, dessin] ; endroits : { nom, x, y, l, h, dessin } */
  function trieur(o) {
    return {
      init: function (n) { var l = o.cartes.slice(0, n !== null && n < 6 && o.petit ? o.petit : undefined); return { l: P.melange(l.map(function (_, i) { return i; })), i: 0, mis: o.endroits.map(function () { return 0; }), o: {} }; },
      dessin: function (e) {
        var s = o.fond(e), q = e.o.trier && e.i < e.l.length ? o.cartes[e.l[e.i]] : null, C = o.carte;
        s += o.endroits.map(function (z, i) { var m = '', j; for (j = 0; j < e.mis[i]; j++) m += c(z.x + z.l / 2 + (j - (e.mis[i] - 1) / 2) * 13, z.y + z.h - 9, 4.500, '#ffc445', S2); return D.zone('z' + i, z.nom, z.x, z.y, z.l, z.h, r(z.x, z.y, z.l, z.h, 14, z.f || 'url(#hPapier)', S3) + (z.dessin ? a(z.x + z.l / 2 + (z.dx || 0), z.y + z.h / 2 + (z.dy || 0), z.dessin()) : '') + x(z.x + z.l / 2, z.y + (z.ty || 20), z.t || 15, z.nom) + m); }).join('');
        if (q) s += a(C.x + 4, C.y + 6, D.fiche(C.l, C.h, '#f3e2bd'), 1, 2) + D.piece('carte', q[0], C.x, C.y, D.fiche(C.l, C.h) + (q[3] ? a(C.haut ? 0 : -C.l / 2 + 30, C.haut ? -14 : 0, D.O[q[3]]()) : '') + D.ecrit(C.haut ? 0 : q[3] ? 24 : 0, C.haut ? 21 : 0, C.t || 16, q[0], C.max), C.l, C.h);
        else if (e.i >= e.l.length) s += o.fini ? o.fini(e) : a(C.x, C.y, D.fiche(C.l, C.h, '#d3f3d6') + D.coche(0, 0, 1, 16));
        return s;
      },
      poser: function (e, q, z, Z) { var k = +z.slice(1), f = o.cartes[e.l[e.i]]; if (!f) return; if (f[1] !== k) return f[2]; e.mis[k]++; e.i++; Z.bruit('pose'); if (e.i < e.l.length) Z.dire('Oui ! Et celle-ci ? ' + point(o.cartes[e.l[e.i]][0]), 'content'); },
      etape: function (dit, oui) { return { dit: dit, ouvre: 'trier', si: function (e) { return e.i >= e.l.length; }, oui: oui, aussi: function (e) { return e.i < e.l.length ? point(o.cartes[e.l[e.i]][0]) : ''; } }; }
    };
  }

  /* ════════ 1. S'INSTALLER ════════ */
  var VUES = [['vague', 'La mer', 2, 164, 72, 72, 38, 200], ['sommet', 'La montagne', 210, 34, 144, 86, 284, 78], ['ble', 'La plaine', 238, 182, 116, 58, 298, 212], ['fleuve', 'Le fleuve', 112, 176, 108, 62, 164, 204]];
  L.push({ id: 'voir', lieu: 0, niv: 3, titre: 'Vu d’en haut', ico: ico('sommet'),
    init: function () { return { mis: [0, 0, 0, 0], k: 0, o: {} }; },
    scene: function (e) {
      var s = D.pays() + D.vol(150, 46, 0.700), g = D.sur(D.FLEUVE, e.k);
      if (e.o.ranger) s += VUES.map(function (q, i) { return D.zone('z' + i, q[1], q[2], q[3], q[4], q[5], e.mis[i] ? a(q[6], q[7] - 12, D.O[q[0]](), 0.700) + x(q[6], q[7] + 18, 17, q[1], blanc()) : ''); }).join('');
      if (e.o.ranger && !e.o.goutte) s += tiroir(238) + VUES.map(function (q, i) { return e.mis[i] ? '' : D.piece('p' + i, q[1], [54, 222, 306, 138][i], 267, D.O[q[0]](), 74, 56); }).join('');
      if (e.o.goutte) s += a(g[0], g[1] - 13, D.O.goutte(), 0.800);
      return s;
    },
    poser: function (e, q, z, Z) { var i = +q.slice(1), k = +z.slice(1); if (i !== k) return ['La mer, c’est toute cette eau bleue, à gauche.', 'La montagne est haute, avec de la neige en haut.', 'La plaine est toute plate. On y voit des champs.', 'Le fleuve est le long ruban d’eau, au milieu.'][i]; e.mis[i] = 1; Z.bruit('pose'); if (combien(e.mis) < 4) Z.dire(VUES[i][1] + ', oui !', 'content'); },
    outils: function (e) { return e.o.goutte && !e.k ? [{ nom: 'Lâcher la goutte', cl: 'un', f: function (e, Z) { Z.anime(4200, function (k) { e.k = k; }); } }] : []; },
    etapes: [{ dit: 'Voici tout un pays. Une goutte de pluie tombe sur la montagne. Où finira-t-elle ?', pari: ['Dans la mer', 'Dans un champ'] },
      { dit: 'D’abord, regarde l’ensemble. Pose chaque image à sa place.', ouvre: 'ranger', si: function (e) { return combien(e.mis) === 4; }, oui: 'La mer, la montagne, la plaine et le fleuve : tu vois tout le pays !' },
      { dit: 'Maintenant, suis la goutte.', ouvre: 'goutte', si: function (e) { return e.k >= 1; }, oui: 'La voilà dans la mer !' },
      { dit: 'Dans quel sens coule le fleuve ?', choix: ['De la montagne vers la mer', 'De la mer vers la montagne'], oui: 'Oui ! L’eau descend, toujours.', non: 'Regarde la goutte : l’eau ne remonte pas toute seule.' }],
    retenir: 'L’eau descend de la montagne, traverse la plaine et va à la mer.',
    cartes: [['Un fleuve et une rivière, est-ce pareil ?', 'Presque ! Un fleuve va jusqu’à la mer. Une rivière se jette dans un autre cours d’eau. Sur la carte, tu vois les deux.'], ['Et après la mer ?', 'Le Soleil chauffe l’eau. Une partie monte dans l’air, fait des nuages, et retombe en pluie. Le voyage recommence.']],
    methode: 'Regarde d’abord l’ensemble. Le détail trouve ensuite sa place.', maison: 'Quel est le cours d’eau le plus proche de chez toi ? Cherche où il va.', jeux: [['jeu-terre/#goutte', 'Suis une goutte, partout'], ['jeu-france', 'Les vrais fleuves de France']] });

  /* poser un village : quatre endroits, et cent ans */
  var RIV = [[520, 128, 18], [420, 140, 19], [340, 152, 20], [272, 166, 21], [214, 190, 22], [152, 208, 24], [80, 222, 26], [-20, 250, 30], [-140, 290, 36], [-400, 340, 40]];
  var SITES = [{ nom: 'La butte près de l’eau', x: 146, y: 158, z: [100, 104, 96, 82] }, { nom: 'Le pré tout au bord de l’eau', x: 264, y: 214, z: [214, 172, 104, 66] }, { nom: 'Le grand rocher', x: 60, y: 76, z: [8, 22, 104, 76] }, { nom: 'Le plateau sec', x: 290, y: 84, z: [238, 34, 110, 78] }];
  var POSES = [[0, 0, 0.900], [-20, 3, 0.800], [20, 2, 0.800], [-9, -13, 0.780], [11, -13, 0.780], [-31, -9, 0.720], [32, -9, 0.720], [0, 13, 0.820], [-20, 15, 0.760], [21, 14, 0.760], [-21, -23, 0.700], [2, -26, 0.860, 'e']];
  var DIT = ['De l’eau, une bonne terre, et les pieds au sec : le village a grandi !', 'La rivière a débordé. Il ne reste qu’une maison.', 'Tout là-haut, pas d’eau et peu de terre. Presque personne n’est resté.', 'La terre est bonne, mais l’eau est loin. Le village est resté petit.'];
  L.push({ id: 'poser', lieu: 0, niv: 4, titre: 'Pose ton village', ico: function () { return a(0, 18, D.tente(0, 0, 1.200)); },
    init: function () { return { ou: -1, k: 0, vus: [0, 0, 0, 0], o: {} }; },
    scene: function (e) {
      var s = D.vert(), k = e.ou === 1 ? Math.max(0, 1 - Math.abs(e.k - 0.62) / 0.3) : 0, q, nb;
      s += p('M226 64C250 34 360 26 430 50S520 110 430 116S240 116 226 64Z', '#e8d68c') + p('M250 66C270 50 340 44 390 58', 'none', ' stroke="#fff" stroke-width="4" stroke-opacity=".35" stroke-linecap="round"') + t('M262 84l5 5 6-4M330 66l5 5 6-4M352 92l5 4 6-4', 1.500, '#b99a4e');
      s += D.mont(58, 104, 62, 88, 0) + D.mont(4, 110, 46, 54, 0) + D.arbres([[108, 62, 0.500, 1], [122, 70, 0.560, 1], [190, 78, 0.600], [206, 88, 0.660], [176, 92, 0.600], [30, 168, 0.700], [48, 182, 0.760], [18, 192, 0.700], [390, 220, 0.800], [420, 240, 0.900], [420, 90, 0.800]]);
      s += p('M88 178C96 128 118 112 148 112S204 128 212 172C196 190 110 196 88 178Z', 'url(#hColline)') + p('M112 136Q130 120 156 121', 'none', ' stroke="#fff" stroke-width="4" stroke-opacity=".3" stroke-linecap="round"');
      s += p('M216 208C230 184 300 172 360 180S470 220 400 246S216 250 216 208Z', '#b9e483') + p(D.ruban(RIV, 3), '#e8d9a4') + p(D.ruban(RIV), 'url(#hEau)') + D.vague([[230, 184], [120, 214], [330, 154], [30, 238], [-70, 268], [430, 140]]);
      if (e.o.poser) s += SITES.map(function (q, i) {
        nb = e.ou === i ? P.site(i, e.k) : e.vus[i];
        return D.zone('z' + i, q.nom, q.z[0], q.z[1], q.z[2], q.z[3], (e.ou === i && !e.k || !nb ? '' : a(q.x, q.y, D.bourg(POSES, nb))) + (e.vus[i] && !(e.ou === i && e.k < 1) ? D.panneau(q.x, q.y + (i === 1 ? 24 : 27), 92, s_(e.vus[i], 'maison'), '#fff', 15) : ''));
      }).join('');
      if (k) s += p('M196 196C230 168 300 160 380 160S470 236 390 252S180 252 196 196Z', 'url(#hEau)', ' opacity="' + D.n(k * 0.92) + '"') + D.vague([[250, 204], [300, 226], [330, 196]]);
      if (e.o.poser && (e.ou < 0 || !e.k || e.k >= 1)) { q = e.ou >= 0 && !e.k ? [SITES[e.ou].x, SITES[e.ou].y] : [42, 268]; if (e.ou < 0 || e.k >= 1) s += a(q[0], q[1], D.fiche(66, 56)); s += D.piece('v', 'Le village', q[0], q[1], a(0, 16, D.tente(0, 0, 0.900)), 62, 56); }
      return s;
    },
    poser: function (e, q, z, Z) { var i = +z.slice(1); if (e.vus[i]) return 'Cet endroit, tu l’as déjà essayé. Compare avec un autre !'; e.ou = i; e.k = 0; Z.bruit('pose'); Z.dire(SITES[i].nom + '. Et dans cent ans ?', 'cherche'); },
    outils: function (e) { return e.ou >= 0 && !e.k ? [{ nom: 'Cent ans passent', cl: 'un', f: function (e, Z) { Z.anime(4200, function (k) { e.k = Math.max(0.001, k); if (k >= 1) { e.vus[e.ou] = P.finale(P.SITES[e.ou]); Z.dire(DIT[e.ou] + (e.vus[0] ? ' Essaie aussi un autre endroit !' : ' Cherche un meilleur endroit !'), 'content'); } }); } }] : []; },
    etapes: [{ dit: 'Des gens cherchent où s’installer. Quel endroit deviendra le plus grand ?', pari: ['La butte près de l’eau', 'Le pré au bord de l’eau', 'Le grand rocher', 'Le plateau sec'] },
      { dit: 'Pose le village, puis laisse passer cent ans. Compare au moins deux endroits.', ouvre: 'poser', si: function (e) { return e.vus[0] > 0 && combien(e.vus) > 1 && e.k >= 1; }, oui: function (e) { return DIT[e.ou]; } },
      { dit: 'Pourquoi la butte a-t-elle gagné ?', choix: ['L’eau est tout près, mais ne monte pas si haut', 'La vue y est plus jolie', 'Personne ne la connaissait'], oui: 'Oui ! Assez près pour boire, assez haut pour rester au sec.', non: 'Pense au pré : que lui a fait la rivière ?' }],
    retenir: 'On s’installe près de l’eau, mais à l’abri des crues.',
    cartes: [['Que veut dire « arriver » ?', 'À l’origine, « toucher la rive » ! Le mot vient du latin « ripa », la rive. On arrivait en bateau.'], ['Et « rival » ?', 'En latin, « rivalis » se disait de deux voisins qui se disputaient l’eau d’une même rivière. L’eau rapproche les gens, et parfois elle les fâche.'], ['Le nombre de maisons est-il vrai ?', 'Non, c’est un modèle : des règles simples, inventées pour comparer. Une vraie ville a bien plus de raisons, et un peu de hasard.']],
    methode: 'Pour choisir, essaie deux fois et compare.', maison: 'Sur une carte, cherche ta ville ou ton village. Où est l’eau la plus proche ?', jeux: [['jeu-riviere', 'Raconte une rivière'], ['univers/grandes-cartes.html#geo', 'La carte du monde']] });

  /* le croisement : deux chemins, et qui passe devant le marché */
  var CH = [[[-60, 24], [20, 58], [180, 138], [340, 206], [420, 240]], [[-60, 262], [30, 222], [180, 138], [330, 62], [420, 20]]], ETAL = [{ nom: 'Au croisement', x: 180, y: 138 }, { nom: 'Sur le premier chemin', x: 76, y: 86 }, { nom: 'Sur le second chemin', x: 284, y: 85 }, { nom: 'Dans la forêt', x: 180, y: 236 }];
  // où en est le voyageur n sur tot, à l'instant k : ils partent l'un après l'autre
  function parcours(k, n, tot) { var v = 1 / 1.9; return (k - n / tot * (1 - v)) / v; }
  function passe(e, spot, k) {      // combien sont déjà passés devant l'étal
    var n = 0; [e.u, e.v].forEach(function (nb, r1) { var i, f, m = spot === 0 ? 0.5 : spot === r1 + 1 ? (r1 ? 0.76 : 0.27) : 9; for (i = 0; i < nb; i++) { f = parcours(k, i, nb); if (f >= m) n++; } }); return n;
  }
  V.passe = passe;
  var HAB = ['#e8622f', '#3f8fd0', '#8a5bd0', '#3f9d7a', '#d8477a', '#c58a12', '#4a5680'], PEAU = ['#e8b48c', '#9a6240', '#f3cba6', '#6f4630', '#c98a62'];
  L.push({ id: 'carrefour', lieu: 0, niv: 6, titre: 'Le croisement', ico: ico('croix'),
    init: function (n) { var u = 4 + P.entier(3); return { u: u, v: u - 1 - P.entier(2), ou: -1, k: 0, vus: [-1, -1, -1, -1], grand: n !== null && n >= 8 ? 1 : 0, o: {} }; },
    scene: function (e) {
      var s = D.vert(), q, l = [];
      CH.forEach(function (d) { s += t('M' + d.map(function (z) { return z.join(' '); }).join('L'), 25, '#cfae72') + t('M' + d.map(function (z) { return z.join(' '); }).join('L'), 21, '#f1dcae'); });
      s += D.arbres([[40, 130, 0.700], [22, 142, 0.760], [56, 148, 0.700], [330, 128, 0.700], [348, 140, 0.760], [314, 144, 0.660], [160, 40, 0.660], [186, 34, 0.700], [208, 46, 0.660]]) + D.arbres([[110, 236, 0.900], [134, 224, 0.840], [228, 226, 0.860], [252, 238, 0.900], [120, 268, 0.960], [240, 270, 0.960], [150, 212, 0.700], [212, 210, 0.700]], '#4b9148');
      s += a(26, 40, D.case(0, 0, 1, 0)) + a(336, 250, D.case(0, 0, 1, 1)) + a(30, 262, D.case(0, 0, 1, 2)) + a(322, 40, D.case(0, 0, 1, 3));
      if (e.o.poser) s += ETAL.map(function (z, i) { return D.zone('z' + i, z.nom, z.x - 40, z.y - 34, 80, 68, e.vus[i] >= 0 && !(e.ou === i && e.k < 1) ? D.panneau(z.x, z.y + (i === 3 ? -8 : -38), 96, s_(e.vus[i], 'client'), '#fff', 15) : (e.ou === i ? '' : c(z.x, z.y, 15, '#fff', ' fill-opacity=".45" stroke="#b98a3c" stroke-width="2.200" stroke-dasharray="4 5"'))); }).join('');
      if (e.k > 0 && e.k < 1) [e.u, e.v].forEach(function (nb, j) { var i, f, g; for (i = 0; i < nb; i++) { f = parcours(e.k, i, nb); if (f > 0 && f < 1) { g = D.sur(CH[j], f); l.push([g[1], D.qui(g[0], g[1] + 8, 0.820, HAB[(i + j * 3) % 7], PEAU[(i * 2 + j) % 5], { sac: 1 })]); } } });
      s += l.sort(function (u, v) { return u[0] - v[0]; }).map(function (z) { return z[1]; }).join('');
      if (e.o.poser) { q = e.ou >= 0 && e.k < 1 ? [ETAL[e.ou].x, ETAL[e.ou].y] : [180, 278]; if (e.k > 0 && e.k < 1) s += a(q[0], q[1], etal()) + D.panneau(q[0], q[1] - 38, 60, String(passe(e, e.ou, e.k)), '#ffe79a', 18); else s += (q[1] === 278 ? a(q[0], q[1] - 6, D.fiche(76, 56)) : '') + D.piece('m', 'Le marché', q[0], q[1] - (q[1] === 278 ? 6 : 0), etal(), 62, 56); }
      return s;
    },
    poser: function (e, q, z, Z) { var i = +z.slice(1); if (e.vus[i] >= 0) return 'Ici, c’est déjà compté. Essaie un autre endroit !'; e.ou = i; e.k = 0; Z.bruit('pose'); },
    outils: function (e) { return e.ou >= 0 && !e.k ? [{ nom: 'Une journée passe', cl: 'un', f: function (e, Z) { Z.anime(5200, function (k) { e.k = Math.max(0.001, k); if (k >= 1) { e.vus[e.ou] = P.passants(e.ou, e.u, e.v); Z.dire(s_(e.vus[e.ou], 'client') + ' ! ' + (e.vus[0] >= 0 ? 'Essaie ailleurs, pour comparer.' : 'Peut-on faire mieux ?'), 'content'); } }); } }] : []; },
    etapes: [{ dit: 'Tu ouvres un marché. Où passera-t-il le plus de monde ?', pari: ['Au croisement', 'Sur un seul chemin', 'Dans la forêt'] },
      { dit: 'Pose le marché, puis laisse passer une journée. Compare au moins deux endroits.', ouvre: 'poser', si: function (e) { return e.vus[0] >= 0 && combien(e.vus.map(function (v) { return v >= 0; })) > 1 && e.k >= 1; }, oui: function (e) { var i = e.ou || [1, 2, 3].filter(function (j) { return e.vus[j] >= 0; })[0]; return ETAL[i].nom + ', ' + s_(e.vus[i], 'client') + '. Au croisement, ' + e.vus[0] + '.'; } },
      { dit: function (e) { return e.grand ? 'Un chemin voit passer ' + e.u + ' personnes, l’autre ' + e.v + '. Comment trouver le croisement sans compter ?' : 'Pourquoi le croisement gagne-t-il ?'; }, choix: function (e) { return e.grand ? ['On ajoute : ' + e.u + ' + ' + e.v, 'On garde le plus grand : ' + e.u, 'On multiplie : ' + e.u + ' × ' + e.v] : ['Les gens des deux chemins y passent', 'Les gens y vont plus vite', 'Il y fait plus chaud']; }, oui: 'Oui ! Au croisement, les deux chemins s’ajoutent.', non: 'Suis les gens des yeux : d’où viennent ceux qui passent au croisement ?' }],
    retenir: 'Là où les chemins se croisent, les gens se rencontrent : une ville peut naître.',
    cartes: [['Une ville peut-elle naître d’un pont ?', 'Oui ! Pontoise s’appelait « Briva Isarae », le pont de l’Oise, sur la route de Beauvais à Lutèce. Lutèce, c’est l’ancien Paris. Le nom a changé de langue, le pont est resté.'], ['Et aujourd’hui ?', 'Cherche autour d’une gare : des cafés, des magasins, des hôtels. C’est la même idée. Là où beaucoup de gens passent, on ouvre une boutique.']],
    methode: 'Pour comprendre un lieu, demande : qui passe par ici ?', maison: 'Compte les gens qui passent cinq minutes dans ta rue, puis à un carrefour, avec un grand.', jeux: [['jeu-metro', 'Des lignes qui se croisent'], ['jeu-gazette', 'Récolte tes propres nombres']] });
  function etal() { return a(0, 16, el(0, 0, 24, 4, 'rgba(30,40,50,.22)') + r(-20, -14, 40, 14, 2, 'url(#hBois)', S1) + t('M-20-14V-34M20-14V-34', 2.400, '#7a5030') + p('M-24-32L-18-42H18L24-32Z', '#fff', S1) + p('M-24-32L-18-42H-9L-12-32ZM0-32V-42H9L12-32Z', '#e0553f') + c(-12, -17, 4, '#f2a020', S1) + c(-3, -17, 4, '#5fa94f', S1) + c(6, -17, 4, '#d0453a', S1) + c(14, -16, 3.500, '#f2a020', S1)); }

  /* deux villages jumeaux : ne changer qu'une chose. a : ce qu'a chacun, [pont, route] */
  var CLOS = [[0, 0, 0.900], [-24, 2, 0.820], [24, 2, 0.820], [-12, -15, 0.780], [12, -15, 0.780], [-37, -13, 0.720], [38, -13, 0.720], [-46, 5, 0.720], [48, 5, 0.720], [-24, -30, 0.700], [0, -32, 0.800, 'e'], [26, -30, 0.700], [-48, -30, 0.660], [50, -30, 0.660], [-12, -48, 0.640]];
  function atouts(l) { return ['eau'].concat(l[0] ? ['pont'] : [], l[1] ? ['route'] : []); }
  function maisons(e, i) { return P.maisons(atouts(e.a[i])); }
  V.maisons = maisons;
  L.push({ id: 'jumeaux', lieu: 0, niv: 7, titre: 'Une seule chose', ico: function () { return a(-14, 10, D.case(0, 0, 0.900, 0)) + a(14, 10, D.case(0, 0, 0.900, 0)) + a(16, 19, D.pont(0, 0, 0.420)); },
    init: function () { return { a: [[0, 0], [0, 0]], k: 0, o: {} }; },
    scene: function (e) {
      var s = D.vert(), prend = e.o.pont && !(e.a[0][0] || e.a[1][0]) || e.o.egal && !(e.a[0][0] && e.a[1][0]);
      s += [0, 1].map(function (i) {
        var X = i ? 270 : 90, nb = e.k ? Math.round(mix(3, maisons(e, i), e.k)) : 3, d = r(X - 86, 6, 172, 226, 16, '#b7de8a', S2) + D.arbres([[X - 72, 58, 0.560], [X + 74, 60, 0.560]]) + p('M' + (X - 86) + ' 162Q' + (X - 40) + ' 152 ' + X + ' 162T' + (X + 86) + ' 160V198Q' + (X + 40) + ' 206 ' + X + ' 198T' + (X - 86) + ' 200Z', 'url(#hEau)', S1) + D.vague([[X - 62, 182], [X + 44, 180]]);
        if (e.a[i][1]) d += t('M' + (X - 84) + ' 142Q' + X + ' 126 ' + (X + 84) + ' 142', 11, '#cfae72') + t('M' + (X - 84) + ' 142Q' + X + ' 126 ' + (X + 84) + ' 142', 8, '#f7e6bd');
        if (e.a[i][0]) d += t('M' + X + ' 130V228', 10, '#f1dcae') + a(X, 181, r(-11, -26, 22, 52, 3, 'url(#hPierre)', S1) + t('M-11-26V26M11-26V26', 3, '#a48f6a'));
        d += a(X, 126, D.bourg(CLOS, nb));
        if (e.k >= 1) d += D.panneau(X, 26, 104, s_(maisons(e, i), 'maison'), '#fff', 16);
        return D.zone('z' + i, i ? 'Le village de droite' : 'Le village de gauche', X - 86, 6, 172, 226, d);
      }).join('');
      if (prend) s += tiroir(238) + D.piece('pont', 'Le pont', 180, 267, a(0, 6, D.pont(0, 0, 0.900)), 86, 56);
      return s;
    },
    poser: function (e, q, z, Z) { var i = +z.slice(1); if (e.a[i][0]) return 'De ce côté, il y a déjà un pont. Et de l’autre ?'; e.a[i][0] = 1; e.k = 0; Z.bruit('pose'); },
    outils: function (e) { return (e.o.temps && !e.o.deux || e.o.fin) && !e.k ? [{ nom: 'Cent ans passent', cl: 'un', f: function (e, Z) { Z.anime(3000, function (k) { e.k = Math.max(0.001, k); }); } }] : []; },
    etapes: [{ dit: 'Deux villages tout pareils. Un seul aura un pont. Lequel grandira le plus ?', pari: ['Celui qui a le pont', 'Celui qui n’en a pas', 'Aucun des deux'] },
      { dit: 'Pose le pont dans un des villages, celui que tu veux.', ouvre: 'pont', si: function (e) { return e.a[0][0] || e.a[1][0]; }, oui: 'Tout le reste est pareil des deux côtés.' },
      { dit: 'Et maintenant, le temps passe.', ouvre: 'temps', si: function (e) { return e.k >= 1; }, oui: '12 maisons contre 7 !' },
      { dit: 'D’où vient la différence ?', choix: ['Du pont', 'De la rivière', 'De la chance'], oui: 'Oui ! C’est la seule chose qui change.', non: 'Regarde les deux dessins : qu’est-ce qui n’est pas pareil ?' },
      { dit: 'Autre essai. À gauche, un pont et une route. À droite, rien. Sait-on ce que fait la route, toute seule ?', debut: function (e) { e.a = [[1, 1], [0, 0]]; e.k = 1; e.o.deux = 1; }, choix: ['Non, deux choses ont changé', 'Oui, on le voit bien'], oui: 'Exact ! On ne sait pas si c’est le pont ou la route.', non: 'Il y a la route, mais aussi le pont. Lequel a fait grandir le village ?' },
      { dit: 'Répare l’essai : pour voir l’effet de la route, un seul village doit avoir la route, et le pont doit être des deux côtés.', ouvre: 'egal', debut: function (e) { e.a = [[1, 1], [0, 0]]; e.k = 0; }, si: function (e) { return e.a[1][0]; }, oui: 'Bien ! Seule la route change.' },
      { dit: 'Laisse passer cent ans.', ouvre: 'fin', si: function (e) { return e.k >= 1; }, oui: '15 contre 12 : dans ce modèle, la route ajoute 3 maisons.' }],
    retenir: 'Pour savoir ce que fait une chose, on ne change que celle-là.',
    cartes: [['Pourquoi un pont fait-il grandir un village ?', 'Pour traverser, tout le monde passe par là. Les voyageurs s’arrêtent, mangent, dorment, vendent. Des gens s’installent pour eux.'], ['Les savants font-ils pareil ?', 'Oui. On compare deux groupes où une seule chose change. Pour une ville, c’est difficile : on ne peut pas la refaire. Alors on compare beaucoup de villes.'], ['Ces nombres sont-ils vrais ?', 'Non : 3 maisons au départ, 4 pour l’eau, 5 pour le pont, 3 pour la route. Nous les avons inventés. L’important, c’est la façon de comparer.']],
    methode: 'Deux choses changent ? Alors on ne peut pas conclure.', maison: 'Deux graines, deux verres : une seule différence, l’eau. Laquelle pousse ?', jeux: [['jeu-enquetes', 'Apprends à prouver'], ['jeu-ponts', 'Construis un pont solide']] });

  /* ════════ 2. LA VILLE ════════ */
  // le quartier vu du ciel : a, trois choses à reconnaître ; b, trois plaques à poser
  var HAUT = [['pont', 'Le pont', 238, 4, 60, 62, 268, 34], ['ecole', 'L’école', 104, 62, 118, 76, 163, 100], ['fontaine', 'La fontaine', 300, 76, 58, 62, 329, 107]], RUES = [['rue du Pont', 242, 70, 52, 84, 268, 112, 1], ['rue du Moulin', 24, 70, 52, 84, 50, 112, 1], ['rue de l’École', 90, 142, 146, 44, 163, 164, 0]];
  L.push({ id: 'rue', lieu: 1, niv: 5, titre: 'Ma rue vue du ciel', ico: function () { return D.plaque(46, 28, 'Rue', 17); },
    init: function () { return { mis: [0, 0, 0], noms: [0, 0, 0], o: {} }; },
    scene: function (e) {
      var s = r(-700, -560, 1760, 1500, 0, '#cfe3a8'), toit = function (X, Y, l, h, f) { return r(X + 3, Y + 4, l, h, 2, 'rgba(40,40,60,.22)') + r(X, Y, l, h, 2, f, S1) + t('M' + X + ' ' + (Y + h / 2) + 'H' + (X + l), 1.600, 'rgba(60,30,30,.45)'); };
      s += r(-700, 10, 1760, 46, 0, 'url(#hEau)') + t('M-700 10H1060M-700 56H1060', 3, '#e8d9a4') + D.vague([[90, 30], [150, 42], [200, 26], [330, 40], [-60, 34], [420, 30]]);
      s += t('M-700 164H1060M50 60V164M268-560V500', 26, '#fff8e6') + t('M-700 164H1060M50 64V164M268-560V500', 21, '#d9d3cc') + c(329, 107, 27, '#efe3cb', S1);
      s += r(255, 4, 26, 58, 2, 'url(#hPierre)', S1) + t('M255 4V62M281 4V62', 3, '#a48f6a');
      s += r(104, 66, 118, 70, 3, '#efe0bd', S1) + toit(108, 70, 110, 26, '#7f93bd') + toit(108, 70, 26, 62, '#7f93bd') + c(180, 116, 9, '#5fa94f') + c(202, 116, 9, '#6bb557') + c(329, 107, 11, 'url(#hPierre)', S1) + c(329, 107, 7, '#5fc0e4', S1) + c(329, 107, 2, '#fff');
      s += toit(2, 72, 24, 28, '#d0694a') + toit(2, 112, 24, 34, '#e0814f') + toit(76, 72, 22, 26, '#c9694a') + toit(76, 110, 22, 32, '#d0694a') + toit(232, 72, 20, 60, '#e0814f') + [4, 60, 116, 172, 222].map(function (X, i) { return toit(X, 184, [44, 46, 44, 40, 26][i], 26, ['#e0814f', '#c9694a', '#7f93bd', '#d0694a', '#c9694a'][i]); }).join('') + toit(290, 184, 60, 26, '#d0694a') + toit(30, 46, 26, 18, '#8a5a3a') + c(62, 50, 9, 'none', ' stroke="#6a4428" stroke-width="3"') + t('M53 50H71M62 41V59M56 44L68 56M68 44L56 56', 1.500, '#6a4428');
      if (!e.o.noms) s += HAUT.map(function (q, i) { return D.zone('h' + i, 'Endroit ' + (i + 1), q[2], q[3], q[4], q[5], e.mis[i] ? a(q[6], q[7], c(0, 0, 25, '#fff', S2) + D.O[q[0]](), 0.940) : e.o.voir ? c(q[6], q[7], 24, 'none', ' stroke="#fff" stroke-width="3" stroke-dasharray="6 6"') : ''); }).join('') + (e.o.voir ? tiroir(220) + HAUT.map(function (q, i) { return e.mis[i] ? '' : D.piece('p' + i, q[1], [288, 180, 72][i], 258, a(0, 0, D.O[q[0]](), 1.200), 84, 64); }).join('') : '');
      else s += RUES.map(function (q, i) { return D.zone('r' + i, 'Rue ' + (i + 1), q[1], q[2], q[3], q[4], e.noms[i] ? a(q[5], q[6], D.plaque(98, 24, q[0], 14), 1, q[7] ? -90 : 0) : ''); }).join('') + (combien(e.noms) < 3 ? tiroir(220) : '') + RUES.map(function (q, i) { return e.noms[i] ? '' : D.piece('n' + i, q[0], [180, 298, 62][i], 258, D.plaque(106, 34, q[0], 15), 110, 58); }).join('');
      return s;
    },
    poser: function (e, q, z, Z) {
      var i = +q.slice(1), k = +z.slice(1); if (q[0] === 'p' ? z[0] !== 'h' : z[0] !== 'r') return 'Regarde bien où tu le poses.';
      if (i !== k) return q[0] === 'p' ? ['Le pont passe au-dessus de l’eau.', 'L’école a une grande cour, avec des arbres.', 'La fontaine est ronde, vue d’en haut.'][i] : ['Cette rue mène au pont. Cherche l’eau !', 'Cherche la grande roue, au bord de l’eau.', 'Quelle rue passe devant la cour de l’école ?'][i];
      if (q[0] === 'p') e.mis[i] = 1; else e.noms[i] = 1; Z.bruit('pose');
    },
    etapes: [{ dit: 'Plume vole au-dessus du quartier. Vue d’en haut, une maison, c’est surtout…', pari: ['Un toit', 'Une porte'] },
      { dit: 'Pose chaque chose là où elle se trouve, vue du ciel.', ouvre: 'voir', si: function (e) { return combien(e.mis) === 3; }, oui: 'Tu sais lire un plan !' },
      { dit: 'Les plaques sont tombées ! Quelle rue s’appelle comment ? Regarde où elle mène.', ouvre: 'noms', si: function (e) { return combien(e.noms) === 3; }, oui: 'Un nom de rue est souvent un indice.', aussi: 'Il y a : rue du Pont ; rue du Moulin ; rue de l’École.' },
      { dit: 'Dans beaucoup de villes, il y a une rue du Four. Qu’y avait-il, autrefois ?', choix: ['Un four où l’on cuisait le pain', 'Un magasin de cuisinières', 'Un volcan'], oui: 'Oui ! Le four a disparu, son nom est resté.', non: 'Autrefois, peu de maisons avaient leur four. Où cuisait-on le pain ?' }],
    retenir: 'Un nom de rue garde la mémoire de ce qui n’est plus là.',
    cartes: [['Pourquoi une rue des Tanneurs près de l’eau ?', 'Un tanneur change la peau des bêtes en cuir, et il lui faut beaucoup d’eau. À Sélestat, le canal n’existe plus, mais on lit encore « quai des Tanneurs ».'], ['Les plaques de rue ont-elles toujours existé ?', 'Non. À Paris, on les pose depuis 1728. Avant, il fallait demander son chemin ! Et les numéros d’aujourd’hui ? Un décret de 1805.']],
    methode: 'Un nom bizarre ? Demande ce qu’il y avait là avant.', maison: 'Sur le chemin de l’école, avec un grand, cherche un nom de rue qui raconte. Puis dessine le plan de ton quartier.', jeux: [['jeu-tresor', 'Suis une carte au trésor'], ['jeu-origines', 'L’histoire cachée des mots']] });

  /* Lyon : la Saône à gauche, le Rhône à droite, Fourvière à l'ouest */
  var SAONE = [[140, -240, 15], [150, -80, 15], [152, 10, 15], [132, 60, 15], [126, 110, 16], [140, 160, 17], [164, 210, 18], [186, 252, 19], [200, 284, 20]], RHONE = [[620, 40, 22], [420, 44, 22], [320, 40, 22], [262, 56, 23], [240, 104, 23], [232, 160, 24], [218, 214, 26], [204, 268, 30], [198, 330, 32], [206, 460, 34], [200, 700, 36]];
  var LYON = [[58, 120, 0.900, 'e'], [36, 126, 0.800], [80, 126, 0.800], [48, 142, 0.800], [70, 144, 0.800], [98, 96, 0.760], [104, 116, 0.760], [108, 138, 0.760], [116, 160, 0.760], [158, 104, 0.800], [180, 98, 0.800], [164, 124, 0.800], [186, 120, 0.860, 'e'], [206, 112, 0.760], [176, 146, 0.800], [200, 142, 0.800], [186, 168, 0.760], [190, 190, 0.720], [180, 74, 0.760], [206, 72, 0.760], [280, 96, 0.860, 't'], [306, 92, 0.800, 't'], [272, 128, 0.800], [298, 124, 0.860, 't'], [326, 118, 0.800], [264, 160, 0.800], [290, 158, 0.800], [318, 150, 0.900, 't'], [260, 196, 0.800], [288, 192, 0.800], [316, 188, 0.800], [340, 90, 0.800], [344, 172, 0.800]];
  L.push({ id: 'lyon', lieu: 1, niv: 6, titre: 'Lyon, deux eaux', ico: function () { return c(0, 0, 21, '#a9d97c', S2) + p('M-13-17C-15-4-8 4-1 18H5C-2 4-8-4-6-20ZM18-11C8-10 6 0 1 18H7C11 2 14-4 21-3Z', 'url(#hEau)', S1); },
    init: function () { return { ou: 0, k: 0, o: {} }; },
    scene: function (e) {
      var nb = e.ou ? Math.max(5, Math.round(e.k * LYON.length)) : 0, s = D.vert();
      s += p('M-60 190C-70 90 0 62 50 66S118 100 116 160C104 196-20 214-60 190Z', 'url(#hColline)') + p('M10 92Q40 74 74 82', 'none', ' stroke="#fff" stroke-width="5" stroke-opacity=".3" stroke-linecap="round"') + p('M166 52C164 20 184-6 206-4S250 24 246 44C230 62 186 70 166 52Z', 'url(#hColline)');
      s += p(D.ruban(SAONE, 2.500), '#e8d9a4') + p(D.ruban(RHONE, 2.500), '#e8d9a4') + p(D.ruban(SAONE), 'url(#hEau)') + p(D.ruban(RHONE), 'url(#hEau)') + D.vague([[128, 104], [146, 178], [232, 118], [222, 190], [300, 42], [196, 300], [198, 350]]);
      if (e.k > 0.4) s += a(138, 150, D.pont(0, 0, 0.520, -14)); if (e.k > 0.7) s += a(236, 138, D.pont(0, 0, 0.660, 8));
      s += D.arbres([[20, 226, 0.800], [44, 238, 0.860], [78, 224, 0.700], [100, 250, 0.900], [330, 246, 0.900], [300, 258, 0.900], [270, 236, 0.700], [350, 220, 0.700], [24, 40, 0.700], [48, 30, 0.700], [100, 30, 0.700]]);
      s += x(98, 206, 16, 'La Saône', blanc()) + x(302, 28, 16, 'Le Rhône', blanc());
      if (e.o.poser) s += D.zone('z0', 'La colline', 8, 74, 100, 96, e.ou ? '' : c(58, 122, 22, 'none', ' stroke="#fff" stroke-width="3" stroke-dasharray="6 6"')) + D.zone('z1', 'Entre les deux eaux', 146, 72, 82, 110, e.ou ? '' : c(184, 124, 22, 'none', ' stroke="#fff" stroke-width="3" stroke-dasharray="6 6"'));
      s += D.bourg(LYON, nb); if (e.o.poser && !e.ou) s += tiroir(236) + D.piece('camp', 'La ville romaine', 180, 266, a(0, 18, temple()), 84, 58);
      if (e.o.temps) s += D.panneau(180, 276, 170, e.k < 0.3 ? 'Il y a 2 000 ans' : e.k < 0.75 ? 'Au Moyen Âge' : 'Aujourd’hui', '#fff', 17);
      return s;
    },
    poser: function (e, q, z, Z) { if (z !== 'z0') return 'Des Gaulois vivaient déjà près de l’eau. Les Romains, eux, ont choisi plus haut.'; e.ou = 1; Z.bruit('pose'); },
    outils: function (e) { return e.o.temps && !e.k ? [{ nom: 'Les siècles passent', cl: 'un', f: function (e, Z) { Z.anime(5000, function (k) { e.k = Math.max(0.001, k); }); } }] : []; },
    etapes: [{ dit: 'Voici Lyon, avant la ville. Deux grands cours d’eau, une colline. Où les Romains ont-ils bâti ?', pari: ['Sur la colline', 'Entre les deux eaux'] },
      { dit: 'Pose la ville romaine là où tu crois.', ouvre: 'poser', si: function (e) { return e.ou; }, oui: 'Oui, sur la colline de Fourvière, en 43 avant notre ère.' },
      { dit: 'Regarde la ville descendre vers l’eau.', ouvre: 'temps', si: function (e) { return e.k >= 1; }, oui: 'La colline, puis les rives, puis l’autre côté du Rhône !' },
      { dit: 'Comment appelle-t-on l’endroit où deux cours d’eau se rejoignent ?', choix: ['Un confluent', 'Une source', 'Une plage'], oui: 'Oui ! La Saône se jette dans le Rhône.', non: 'La source, c’est là où l’eau commence. Ici, deux eaux se mélangent.' },
      { dit: 'La ville s’appelait Lugdunum. En gaulois, que voulait dire « dunum » ?', choix: ['Une hauteur fortifiée', 'Une rivière', 'Un lion'], oui: 'Oui ! Le nom raconte la colline.', non: 'Rappelle-toi où les Romains ont bâti.' }],
    retenir: 'Lyon a grandi avec trois chances : une colline et deux cours d’eau.',
    cartes: [['D’où vient l’eau du robinet, à Lyon ?', 'Surtout de puits creusés près du Rhône. Le sable et les cailloux filtrent déjà l’eau. Les Romains, eux, la faisaient venir de loin, par des aqueducs.'], ['D’autres villes sont-elles nées ainsi ?', 'Oui ! En Allemagne, la Moselle rejoint le Rhin. Les Romains ont appelé leur camp « Confluentes » : c’est devenu Koblenz, Coblence en français.'], ['Et « Lug » ?', 'Ce serait un dieu gaulois. On l’explique souvent ainsi, mais d’autres idées existent : ce n’est pas certain.']],
    methode: 'Devant une ville, cherche l’eau, puis la hauteur.', maison: 'Verse deux filets d’eau sur un plateau penché : où se rejoignent-ils ?', jeux: [['jeu-frise', 'Le temps des Romains'], ['univers/grandes-cartes.html#geo.france', 'La France sur la carte du monde']] });
  function temple() { return el(0, 0, 26, 4, 'rgba(30,40,50,.22)') + r(-24, -5, 48, 5, 1, 'url(#hPierre)', S1) + [-19, -8, 3, 14].map(function (q) { return r(q, -24, 5, 19, 1, '#fff', S1); }).join('') + r(-24, -28, 48, 4, 1, 'url(#hPierre)', S1) + p('M-26-28L0-42L26-28Z', 'url(#hTuile)', S1); }

  /* le tour de l'eau dans la ville */
  function station() { return r(-21, -12, 42, 26, 4, '#c9d2de', S2) + c(-9, 1, 8.500, '#8a7a4c', S1) + c(10, 1, 8.500, '#5fc0e4', S1) + t('M-9 1L-3-5M10 1L16-5', 1.800); }
  D.O.station = station;
  var ETAPES = [['puits', 'Le puits', 46, 158], ['reservoirO', 'Le château d’eau', 124, 92], ['abri', 'La maison', 228, 92], ['station', 'La station qui nettoie', 312, 158]], TOUR = [[46, 226], [46, 158], [124, 92], [228, 92], [312, 158], [312, 226], [400, 230]];
  D.O.reservoirO = function () { return D.reservoir(0, 20, 0.820); };
  L.push({ id: 'tuyaux', lieu: 1, niv: 8, titre: 'Le tour de l’eau', ico: ico('robinet'),
    init: function () { return { mis: [0, 0, 0, 0], k: 0, o: {} }; },
    scene: function (e) {
      var s = D.dehors(120) + r(-700, 210, 1760, 700, 0, 'url(#hSous)') + p('M-700 204Q100 196 180 206T1060 204V236Q400 246 180 238T-700 238Z', 'url(#hEau)') + D.vague([[20, 224], [340, 222], [-60, 222], [420, 222]]), g = D.sur(TOUR, e.k);
      s += D.bourg([[160, 156, 0.800, 't'], [182, 150, 0.800, 't'], [204, 158, 0.760], [140, 162, 0.760]], 4);
      s += t('M46 222V158L124 92H228L312 158V222', 10, '#4a5680') + t('M46 222V158L124 92H228L312 158V222', 6, e.k ? '#6cc6e6' : '#aab6cc');
      s += ETAPES.map(function (q, i) { return D.zone('z' + i, 'Étape ' + (i + 1), q[2] - 36, q[3] - 36, 72, 72, c(q[2], q[3], 31, e.mis[i] ? '#fff' : '#fff6da', S2 + (e.mis[i] ? '' : ' stroke-dasharray="6 6"')) + (e.mis[i] ? a(q[2], q[3], D.O[q[0]](), 1.020) : x(q[2], q[3] + 9, 26, String(i + 1)))); }).join('');
      s += x(180, 224, 15, 'Le fleuve va vers la mer →', ' fill="#fff"');
      if (e.o.ranger && !e.o.ouvrir) s += tiroir(242) + ETAPES.map(function (q, i) { return e.mis[i] ? '' : D.piece('p' + i, q[1], [222, 306, 54, 138][i], 269, D.O[q[0]](), 74, 54); }).join('');
      if (e.k > 0 && e.k < 1) s += a(g[0], g[1] - 4, D.O.goutte(), 0.900);
      return s;
    },
    poser: function (e, q, z, Z) { var i = +q.slice(1), k = +z.slice(1); if (i !== k) return ['Avant tout, il faut prendre l’eau. Où commence le tour ?', 'Le château d’eau garde l’eau avant qu’elle aille chez les gens.', 'La maison reçoit l’eau du château d’eau, et la salit.', 'On nettoie l’eau sale juste avant de la rendre au fleuve.'][i]; e.mis[i] = 1; Z.bruit('pose'); if (combien(e.mis) < 4) Z.dire(q === 'p1' ? 'Le château d’eau, oui : il garde l’eau en hauteur.' : ETAPES[i][1] + ', oui !', 'content'); },
    outils: function (e) { return e.o.ouvrir && !e.k ? [{ nom: 'Ouvrir le robinet', cl: 'un', f: function (e, Z) { Z.anime(5000, function (k) { e.k = Math.max(0.001, k); }); } }] : []; },
    etapes: [{ dit: 'Tu te laves les mains. L’eau part dans le trou. Où va-t-elle, en ville ?', pari: ['Dans une station qui la nettoie', 'Droit dans la mer', 'Elle revient au robinet'] },
      { dit: 'Remets le tour de l’eau dans l’ordre, de 1 à 4.', ouvre: 'ranger', si: function (e) { return combien(e.mis) === 4; }, oui: 'Le circuit est complet.' },
      { dit: 'Ouvre le robinet et suis l’eau.', ouvre: 'ouvrir', si: function (e) { return e.k >= 1; }, oui: 'Prise au sol, gardée, utilisée, nettoyée, rendue !' },
      { dit: 'L’eau qui sort de la station, peut-on la boire ?', choix: ['Non, elle est propre pour la rivière, pas pour boire', 'Oui, tout de suite'], oui: 'Exact ! Pour boire, il faut encore la traiter.', non: 'La station enlève beaucoup de saletés, mais il peut rester des microbes.' },
      { dit: 'Le fleuve traverse la ville. Où vaut-il mieux prendre l’eau ?', choix: ['Avant la ville', 'Après la ville'], oui: 'Oui ! Cela s’appelle l’amont : l’eau y est plus propre.', non: 'Après la ville, l’eau a déjà servi à beaucoup de monde.' }],
    retenir: 'La ville emprunte l’eau au fleuve, puis la lui rend nettoyée.',
    cartes: [['Qui nettoie l’eau, dans la station ?', 'De minuscules êtres vivants, surtout des bactéries ! On leur donne de l’air, et elles mangent les saletés. La rivière fait pareil, mais bien plus lentement.'], ['Et qui vit après nous sur le fleuve ?', 'Une autre ville, souvent. Elle prend son eau là où la nôtre est rendue. Nous avons tous des voisins en aval.']],
    methode: 'Pour tout comprendre, suis une seule chose du début à la fin.', maison: 'Filtre de l’eau avec du sable et du coton. Elle devient claire, mais ne la bois pas !', jeux: [['jeu-microscope', 'Regarde le tout petit'], ['jeu-gardiens', 'Prends soin de la planète']] });

  /* la rue qui a trop chaud : trois rangées de six carrés (trottoir, route, trottoir). Il tombe 2 seaux par carré, l'égout en avale 20.
   * Un arbre : 1 pièce, boit 2 seaux, fait de l'ombre aux carrés voisins. Un jardin de pluie : 2 pièces, boit 6 seaux. Modèle inventé, et la carte le dit. */
  var GENS = [1, 3, 8], PLUIE = 2, AVALE = 20, SOUS = 6, VERT = { A: [1, 2], N: [2, 6] };
  V.eco = { GENS: GENS, PLUIE: PLUIE, AVALE: AVALE, SOUS: SOUS, VERT: VERT };
  V.coute = function (l) { return l.reduce(function (n, q) { return n + (q ? VERT[q][0] : 0); }, 0); };
  V.reste = function (l) { return 18 * PLUIE - l.reduce(function (n, q) { return n + (q ? VERT[q][1] : 0); }, 0); };
  V.ombre = function (l, i) { return i % 6 > 0 && l[i - 1] === 'A' || i % 6 < 5 && l[i + 1] === 'A'; };
  function noue() { return el(0, 5, 22, 12, '#7fbf5e', S2) + el(0, 6, 16, 7, 'url(#hEau)', S1) + t('M-15 2V-10M-10 0V-14M14 3V-11M9 0V-15', 2.200, '#3f9150') + c(-10, -14, 2.600, '#f59ab0') + c(9, -15, 2.600, '#ffd34d'); }
  D.O.noue = noue; D.O.arbreO = function () { return D.arbre(0, 19, 0.820); };
  L.push({ id: 'eco', lieu: 1, niv: 10.5, titre: 'La rue trop chaude', ico: function () { return a(-10, 4, D.O.arbreO(), 1.050) + a(14, -14, D.O.soleil(), 0.620) + a(13, 15, noue(), 0.700); },
    init: function () { return { l: [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0], k: 0, k2: 0, o: {} }; },
    scene: function (e) {
      var pl = e.o.apres ? e.k2 : e.k, pleut = pl > 0 && pl < 1, trop = Math.max(0, V.reste(e.l) - AVALE), eau = e.o.plan && !e.o.apres ? 0 : Math.min(1, pl * 1.300) * Math.min(1, trop / 12), s = r(-700, -560, 1760, 700, 0, pleut ? '#b9c6d8' : '#ffe9b8') + r(-700, 52, 1760, 1400, 0, '#d8d2c6'), i, X, Y;
      s += D.bourg([[30, 50, 1.300, 't'], [84, 50, 1.300], [138, 50, 1.400, 't'], [196, 50, 1.300], [250, 50, 1.300, 't'], [314, 50, 1.400], [-40, 50, 1.300, 't'], [400, 50, 1.300, 't'], [-100, 50, 1.300], [460, 50, 1.300]], 10);
      s += r(-700, 112, 1760, 50, 0, '#6f7388') + t('M-700 137H1060', 3, '#fff', ' stroke-dasharray="18 14" opacity=".8"') + (pleut ? '' : a(283, 6, D.O.soleil(), 0.800));
      for (i = 0; i < 12; i++) { X = 18 + (i % 6) * 54; Y = i < 6 ? 60 : 164; s += GENS.indexOf(i) >= 0 ? r(X + 1, Y, 52, 50, 4, V.ombre(e.l, i) ? '#9fb3a0' : '#f3d5a8', S1) : e.o.plan === 1 ? D.zone('s' + i, 'Un carré de trottoir', X + 1, Y, 52, 50, r(X + 1, Y, 52, 50, 4, e.l[i] ? '#a3d277' : '#c9c3b6', S1)) : r(X + 1, Y, 52, 50, 4, e.l[i] ? '#a3d277' : '#c9c3b6', S1); }
      s += eau ? r(-700, 112 - eau * 16, 1760, 50 + eau * 34, 10, '#5fb7de', ' opacity=".78"') + D.vague([[40, 130], [140, 146], [230, 126], [300, 148]]) : '';
      s += r(174, 142, 22, 12, 3, '#3a3f55', S1) + t('M179 145V151M185 145V151M191 145V151', 1.800, '#aab6cc');
      s += GENS.map(function (g, j) { var X = 45 + (g % 6) * 54, Y = (g < 6 ? 60 : 164) + 46, o = V.ombre(e.l, g); return (j === 0 ? r(X - 19, Y - 15, 38, 5, 2, '#a86f3c', S1) + t('M' + (X - 14) + ' ' + (Y - 10) + 'v9M' + (X + 14) + ' ' + (Y - 10) + 'v9', 2.600, '#7a5030') : j === 1 ? t('M' + (X - 16) + ' ' + Y + 'v-38', 2.600) + r(X - 24, Y - 44, 17, 13, 3, '#3f8fd0', S1) : '') + D.qui(X, Y - (j === 0 ? 6 : 1), 0.960, ['#7657c4', '#e8622f', '#3f9d7a'][j], ['#e8b48c', '#9a6240', '#f0c8a0'][j]) + a(X + 17, Y - 36, o ? D.coche(0, 0, 1, 8.500) : a(0, 0, D.O.soleil(), 0.440)); }).join('');
      e.l.forEach(function (q, i) { if (!q) return; var X = 45 + (i % 6) * 54, Y = (i < 6 ? 60 : 164) + 25, d = q === 'A' ? D.arbre(0, 22, 1.050) : a(0, 2, noue(), 1.050); s += e.o.plan === 1 ? D.piece('m' + i, q === 'A' ? 'Un arbre' : 'Un jardin de pluie', X, Y, d, 54, 54) : a(X, Y, d); });
      if (pleut) for (i = 0; i < 34; i++) { X = (i * 67) % 380 - 8; Y = (i * 41 + pl * 900) % 230; s += t('M' + X + ' ' + n1(Y) + 'l-3 11', 2.200, '#4f9fd0'); }
      if (!e.o.plan || e.o.apres || e.o.plan === 2) { if (e.o.compte && !e.o.plan) s += tiroir(226) + x(180, 252, 17, '18 carrés, 2 seaux sur chacun') + x(180, 280, 17, 'L’égout avale 20 seaux'); return s; }
      var nb = V.reste(e.l), L1 = 150;
      s += D.zone('res', 'La réserve', 6, 220, 348, 78, tiroir(220));
      s += D.piece('A', 'Un arbre', 40, 259, r(-30, -35, 60, 70, 10, '#fff', S2) + D.arbre(0, 8, 0.800) + prix(1, 2), 60, 70) + D.piece('N', 'Un jardin de pluie', 108, 259, r(-30, -35, 60, 70, 10, '#fff', S2) + a(0, -11, noue(), 1) + prix(2, 6), 60, 70);
      s += a(160, 240, sou(), 0.900) + x(184, 246, 18, SOUS - V.coute(e.l)) + a(222, 240, D.O.goutte(), 0.560) + x(252, 246, 18, nb, nb > AVALE ? ' fill="#c43a2c"' : ' fill="#1f7a45"');
      return s + r(L1, 257, 190, 17, 8, '#fff', S2) + r(L1, 257, 190 * nb / 36, 17, 8, nb > AVALE ? '#e8705a' : '#57b6dd', S2) + t('M' + (L1 + 190 * AVALE / 36) + ' 253V278', 3.400) + x(L1 + 190 * AVALE / 36, 291, 14, AVALE);
    },
    poser: function (e, q, z, Z) {
      var de = q.charAt(0) === 'm' ? +q.slice(1) : -1, v = de >= 0 ? e.l[de] : q, i; if (z === 'res') { if (de >= 0) { e.l[de] = 0; Z.bruit('enleve'); } return; }
      i = +z.slice(1); if (i === de) return; if (e.l[i]) return 'Ce carré est déjà planté. Choisis-en un autre.';
      if (de < 0 && V.coute(e.l) + VERT[v][0] > SOUS) return 'Il ne reste pas assez de pièces. Remets une plantation dans la réserve, ou déplace-la.';
      if (de >= 0) e.l[de] = 0; e.l[i] = v; Z.bruit('pose');
    },
    outils: function (e) { function b(k) { return [{ nom: 'Faire pleuvoir', cl: 'un', f: function (e, Z) { Z.anime(3600, function (v) { e[k] = Math.max(0.001, v); }); } }]; } return e.o.apres ? e.k2 ? [] : b('k2') : e.o.orage && !e.o.compte && !e.k ? b('k') : []; },
    etapes: [{ dit: 'L’été, cette rue sans arbres est brûlante. Et pendant un gros orage, que devient l’eau ?', pari: ['Le sol la boit', 'Elle court vers l’égout'] },
      { dit: 'Essaie : lance l’orage.', ouvre: 'orage', si: function (e) { return e.k >= 1; }, oui: 'Le bitume ne boit rien : l’égout est plein, et la rue est inondée !' },
      { dit: 'La rue a 18 carrés. Il tombe 2 seaux d’eau sur chacun. L’égout en avale 20. Combien de seaux débordent ?', ouvre: 'compte', choix: ['16 seaux', '36 seaux', '2 seaux'], oui: 'Oui : 18 fois 2, c’est 36. Et 36 moins 20, c’est 16.', non: 'Compte d’abord toute l’eau qui tombe. Enlève ensuite ce que l’égout avale.' },
      { dit: 'Avec 6 pièces, mets les trois personnes à l’ombre, et n’envoie pas plus de 20 seaux à l’égout.', debut: function (e) { e.o.plan = 1; }, si: function (e) { return V.reste(e.l) <= AVALE && GENS.every(function (g) { return V.ombre(e.l, g); }); }, oui: 'De l’ombre pour les trois, et l’eau reste dans la terre !', aussi: function () { return 'Un arbre coûte 1 pièce : il boit 2 seaux et fait de l’ombre aux carrés d’à côté. Un jardin de pluie coûte 2 pièces : il boit 6 seaux.'; } },
      { dit: 'Le même orage revient. Ton plan tient-il ?', debut: function (e) { e.o.plan = 2; e.o.apres = 1; }, si: function (e) { return e.k2 >= 1; }, oui: 'La rue reste au sec !' },
      { dit: 'Le jardin de pluie est creux, comme une assiette. Pourquoi ?', choix: ['L’eau y attend, le temps que la terre la boive', 'L’eau y prend de la vitesse vers l’égout', 'L’eau ne peut pas y entrer'], oui: 'Oui ! Un jardin plat la laisserait filer vers la route.', non: 'Pense à ce que l’égout n’a plus reçu. Où est passée cette eau ?' },
      { dit: 'Pour planter, il a fallu enlever deux places de voiture. Et toi, qu’aurais-tu décidé ?', pari: ['Planter quand même', 'Garder les places', 'Chercher une autre rue'] }],
    retenir: 'Mieux habiter : on rend de la terre à la ville. Elle boit la pluie, et les arbres donnent de l’ombre.',
    cartes: [['Pourquoi fait-il plus chaud en ville, la nuit ?', 'Le bitume et les murs gardent la chaleur du jour, puis la rendent la nuit. Un arbre fait de l’ombre, et il rafraîchit l’air avec l’eau de ses feuilles.'], ['Ce fossé planté a-t-il un vrai nom ?', 'Oui : une noue. C’est un fossé large et peu profond. L’eau de pluie s’y arrête, puis entre doucement dans le sol.'], ['Un quartier entier peut-il être pensé ainsi ?', 'Oui, on l’appelle un écoquartier. En France, un label existe depuis 2012, avec vingt engagements. On y pense à l’eau, à la chaleur et aux déplacements.'], ['Les seaux et les pièces du jeu sont-ils vrais ?', 'Non, c’est un modèle simple, pour réfléchir. Dans une vraie rue, on mesure la pluie, la pente et le sol avant de planter.']],
    methode: 'Un problème à plusieurs conditions : commence par la plus difficile à placer.', maison: 'Verse un verre d’eau sur le bitume, puis un autre sur la terre. Compte les secondes.', jeux: [['jeu-potager', 'Faire pousser'], ['jeu-meteo', 'Mesurer la pluie']] });
  function n1(v) { return Math.round(v * 10) / 10; }
  function prix(k, b) { return x(-21, 28, 16, k) + a(-9, 22, sou(), 0.540) + x(9, 28, 16, b) + a(21, 22, D.O.goutte(), 0.420); }
  function sou() { return c(0, 1.500, 12, '#b8761a') + c(0, 0, 12, '#ffd34d', S2) + c(0, 0, 7.500, 'none', ' stroke="#c98a1c" stroke-width="1.800"'); }

  /* ════════ 3. LA MER ════════ */
  L.push({ id: 'gois', lieu: 2, niv: 5, titre: 'La route sous la mer', ico: ico('maree'),
    init: function () { return { h: 1, k: 0, o: {} }; },
    scene: function (e) {
      var m = P.maree(e.h), y = 232 - m * 62, s = r(-700, -560, 1760, 1100, 0, 'url(#hCiel)') + c(290, 40, 34, 'url(#hHalo)') + c(290, 40, 15, '#ffe27a') + D.nuage(80, 34, 0.800) + D.nuage(-90, 60, 1.200) + D.nuage(440, 20, 1) + D.vol(196, 74, 0.600);
      s += p('M-700 142H1060V400H-700Z', '#8fd0e8') + p('M-700 260Q20 236 90 224H270Q340 236 1060 260V900H-700Z', '#d9c08c') + p('M60 224H300V234H60Z', '#a39a8c') + t('M66 229H296', 1.800, '#fff', ' stroke-dasharray="9 8"');
      s += [104, 148, 212, 256].map(function (X, i) { return i === 1 ? t('M' + X + ' 226V150', 5, '#7a5030') + r(X - 13, 140, 26, 16, 3, '#fff', S2) + t('M' + (X - 13) + ' 148H' + (X + 13), 2, '#d0453a') + t('M' + (X - 5) + ' 158V224M' + (X + 5) + ' 158V224M' + (X - 5) + ' 170H' + (X + 5) + 'M' + (X - 5) + ' 184H' + (X + 5) + 'M' + (X - 5) + ' 198H' + (X + 5) + 'M' + (X - 5) + ' 212H' + (X + 5), 2, '#7a5030') : t('M' + X + ' 226V158', 4, '#7a5030') + t('M' + X + ' 158V168', 4.400, '#d0453a'); }).join('');
      s += e.k > 0 && e.k < 1 ? D.car(mix(40, 322, e.k), 228, 0.900) : '';
      s += p('M-700 ' + D.n(y) + 'Q-300 ' + D.n(y - 4) + ' 0 ' + D.n(y) + 'T360 ' + D.n(y) + 'T1060 ' + D.n(y) + 'V262Q340 238 270 ' + D.n(Math.max(y, 234)) + 'H90Q20 238-700 262Z', 'url(#hMer)', ' opacity=".82"') + D.vague(m > 0.2 ? [[80, y + 10], [170, y + 16], [240, y + 9]] : []);
      s += p('M-700 190C-200 176-40 184 20 186S66 214 84 226L60 420H-700Z', 'url(#hPre)') + p('M1060 186C560 174 400 182 342 186S298 214 276 226L300 420H1060Z', 'url(#hPre)') + D.bourg([[-4, 184, 1], [20, 192, 1.100]], 2) + D.bourg([[344, 184, 1], [322, 192, 1], [366, 192, 1.100]], 3) + D.sapin(300, 196, 0.700);
      if (e.k <= 0) s += D.car(40, 214, 0.900); if (e.k >= 1) s += D.car(320, 214, 0.900);
      s += x(38, 262, 16, 'La côte', blanc()) + x(330, 262, 16, 'L’île', blanc()) + (e.o.heure && !e.simple ? D.panneau(180, 26, 128, 'Il est ' + (7 + e.h) + ' heures', '#fff', 17) : '') + (e.o.heure && !e.simple ? x(180, 284, 17, m < 0.08 ? 'Marée basse' : m > 0.9 ? 'Marée haute' : e.h % 12 < 6 ? 'La mer descend' : 'La mer monte', blanc()) : '');
      return s;
    },
    outils: function (e) { return !e.o.heure || e.k ? [] : (e.o.passer ? [] : [{ nom: 'Une heure de plus', f: function (e, Z) { e.h = e.h >= 12 ? 1 : e.h + 1; Z.bruit('pose'); } }]).concat([{ nom: 'Traverser', cl: 'un', f: function (e, Z) { if (!P.passe(e.h)) { Z.bruit('non'); Z.dire('Stop ! La route est sous l’eau. Attends que la mer descende.'); return; } if (e.o.passer) Z.anime(3600, function (k) { e.k = Math.max(0.001, k); }); } }]); },
    etapes: [{ dit: 'Pour aller sur l’île, il y a une route. Mais où est-elle passée ?', pari: ['Sous la mer', 'Elle n’existe pas'] },
      { dit: 'Fais avancer l’heure. Quand la route sort-elle de l’eau ?', ouvre: 'heure', si: function (e) { return P.passe(e.h); }, oui: 'La mer est basse : voilà la route !' },
      { dit: 'Vite, traverse !', ouvre: 'passer', si: function (e) { return e.k >= 1; }, oui: 'Te voilà sur l’île.' },
      { dit: 'Et si la mer remonte pendant que l’on traverse ?', choix: ['On grimpe au refuge et on appelle à l’aide', 'On roule plus vite dans l’eau'], oui: 'Oui ! La maison sur son poteau sert à cela.', non: 'L’eau monte vite, et elle est très forte. Cherche la petite cabane, en hauteur.' },
      { dit: 'Combien de fois par jour la mer descend-elle ici ?', choix: ['Environ deux fois', 'Une seule fois', 'Dix fois'], oui: 'Oui ! Il faut un peu plus de douze heures d’une marée basse à l’autre.', non: 'D’une marée basse à l’autre, il passe un peu plus de douze heures.' }],
    retenir: 'Au bord de l’océan, c’est la marée qui donne l’heure.',
    cartes: [['Cette route existe-t-elle ?', 'Oui ! C’est le passage du Gois, qui mène à l’île de Noirmoutier. Il mesure un peu plus de quatre kilomètres, et la mer le recouvre deux fois par jour.'], ['Comment faisait-on avant le pont ?', 'On passait par le Gois ou en bateau. Le pont date de 1971. Depuis, on va sur l’île à toute heure, et ses habitants aussi peuvent travailler en face.'], ['Et pourquoi la mer monte-t-elle ?', 'La Lune attire l’eau, et le Soleil aussi, un peu. La Terre tourne : chaque côte passe donc à son tour là où l’eau est plus haute.']],
    methode: 'Avant de partir, demande ce qui change avec l’heure.', maison: 'Si tu vas à la mer : plante un bâton au bord de l’eau, et reviens une heure après.', jeux: [['jeu-planetes', 'La Lune et la Terre'], ['jeu-3d-ocean', 'Plonge dans l’océan']] });

  var BAIES = [{ nom: 'La plage ouverte', x: 82, y: 142, z: [30, 92, 104, 92], b: 1 }, { nom: 'L’anse fermée', x: 262, y: 122, z: [212, 78, 100, 92], b: 0.08 }];
  L.push({ id: 'marseille', lieu: 2, niv: 6, titre: 'Marseille, le port', ico: ico('port'),
    init: function () { return { ou: -1, k: 0, vus: [0, 0], o: {} }; },
    scene: function (e) {
      var v = e.k > 0 && e.k < 1 ? Math.sin(e.k * Math.PI) : 0, w = e.k * 60, q, i, s = r(-700, -560, 1760, 1500, 0, 'url(#hMer)');
      s += p('M-700-560H1060V900H470C420 300 400 232 330 214C300 206 292 190 300 176C322 160 330 120 312 96C296 74 236 74 218 96C206 116 214 160 224 172C230 186 214 196 196 190C176 178 178 116 150 98C120 82 50 84 10 104C-40 122-200 110-700 130Z', 'url(#hSable)') + p('M-700-560H1060V900H490C440 290 410 222 336 204C312 198 306 188 312 178C334 160 342 116 322 88C302 62 230 62 208 90C196 112 204 158 214 170C218 178 210 184 202 180C188 168 188 108 156 88C120 70 46 72 6 92C-44 110-200 98-700 118Z', 'url(#hPre2)');
      s += D.mont(368, 74, 60, 60, 0) + D.mont(420, 90, 60, 80, 0) + D.arbres([[40, 40, 0.700, 1], [62, 48, 0.760, 1], [104, 38, 0.700, 1], [176, 42, 0.700], [330, 250, 0.700, 1], [350, 236, 0.760, 1], [372, 262, 0.800, 1], [14, 60, 0.700]]) + D.bourg([[236, 54, 0.840], [262, 48, 0.900], [290, 52, 0.840], [250, 64, 0.840], [276, 66, 0.840]], e.vus[1] ? 5 : 0);
      for (i = 0; i < 16; i++) { var X = -80 + (i * 67) % 520 - (v ? (w * 3) % 40 : 0), Y = 196 + (i * 37) % 130; if (Y < 290 || i % 2) s += t('M' + D.n(X) + ' ' + Y + 'q' + (6 + v * 4) + '-' + D.n(4 + v * 9) + ' ' + (12 + v * 8) + ' 0t' + (12 + v * 8) + ' 0', 2 + v * 1.500, '#dff5fc', ' opacity=".8"'); }
      if (v) s += [40, 66, 92].map(function (Y, j) { return t('M' + D.n(-60 + (e.k * 5 + j * 0.3) % 1 * 420) + ' ' + (Y + 124) + 'q40-12 80 0t60-6', 3, '#fff', ' opacity=".7"'); }).join('') + D.vague([[250, 130], [262, 146]]);
      if (e.o.poser) s += BAIES.map(function (z, j) { return D.zone('z' + j, z.nom, z.z[0], z.z[1], z.z[2], z.z[3], e.ou === j && !e.vus[j] ? '' : e.vus[j] ? D.panneau(z.x, z.y - (j ? 10 : 0), 90, j ? 'Au calme' : 'Secoué !', j ? '#d3f3d6' : '#ffd9d0', 16) : c(z.x, z.y, 22, 'none', ' stroke="#fff" stroke-width="3" stroke-dasharray="6 6"')); }).join('');
      if (e.o.poser) { q = e.ou >= 0 && e.k < 1 ? BAIES[e.ou] : { x: 180, y: 258, b: 0 }; i = v * q.b; if (e.k > 0 && e.k < 1) s += D.bateau(q.x + Math.sin(w * 0.9) * 12 * i, q.y + 14 + Math.cos(w) * 8 * i, 0.940, Math.sin(w * 0.8) * 24 * i); else if (combien(e.vus) < 2) s += D.piece('b', 'Le bateau', q.x, q.y, a(0, 16, D.bateau(0, 0, 0.940)), 62, 58); }
      return s + (e.vus[1] && combien(e.vus) === 2 ? D.bateau(246, 158, 0.560) + D.bateau(284, 164, 0.520, 0, '#3f8fd0') : '');
    },
    poser: function (e, q, z, Z) { var i = +z.slice(1); if (e.vus[i]) return 'Ici, tu sais déjà. Essaie l’autre endroit !'; e.ou = i; e.k = 0; Z.bruit('pose'); },
    outils: function (e) { return e.ou >= 0 && !e.k ? [{ nom: 'Le vent se lève', cl: 'un', f: function (e, Z) { Z.anime(3800, function (k) { e.k = Math.max(0.001, k); if (k >= 1) { e.vus[e.ou] = 1; Z.dire(e.ou ? 'Le bateau n’a presque pas bougé. Même vent, autre endroit ?' : 'Quelle secousse ! Même vent, autre endroit ?', 'content'); } }); } }] : []; },
    etapes: [{ dit: 'Des marins grecs arrivent sur cette côte, il y a 2 600 ans. Où laisser le bateau ?', pari: ['Dans l’anse fermée', 'Sur la plage ouverte'] },
      { dit: 'Essaie les deux endroits, avec le même vent.', ouvre: 'poser', si: function (e) { return combien(e.vus) === 2; }, oui: 'Le vent est le même. Seul l’endroit a changé.' },
      { dit: 'Qu’est-ce qui protège le bateau, dans l’anse ?', choix: ['La terre, tout autour', 'L’eau, plus chaude', 'Les poissons'], oui: 'Oui ! La terre arrête les vagues. C’est le Vieux-Port de Marseille.', non: 'Compare les deux dessins : qu’y a-t-il autour de l’anse ?' },
      { dit: 'On raconte que Gyptis, fille du roi, tendit sa coupe à Protis, un marin grec, pour l’épouser. Est-ce prouvé ?', choix: ['Non, c’est une légende', 'Oui, on a des photos'], oui: 'Oui, une belle légende. Les traces du port grec, elles, sont bien réelles.', non: 'Des photos, il y a 2 600 ans ? Et le récit a été écrit bien plus tard.' }],
    retenir: 'Un bon port, c’est de l’eau calme, entourée de terre.',
    cartes: [['Comment sait-on que le port était là ?', 'En 1967, on creuse pour bâtir un centre commercial, et l’on trouve les restes du port antique ! Aujourd’hui, on peut les visiter.'], ['Marseille avait-elle assez d’eau à boire ?', 'Non ! Après la sécheresse de 1834, on creuse un canal de 80 kilomètres pour amener l’eau de la Durance. Elle arrive en 1849. La mer est là, mais elle est salée.'], ['Que veut dire « port » ?', 'En latin, « portus » voulait d’abord dire « passage ». C’est un cousin de « porte ». Un port est la porte d’une ville vers la mer.']],
    methode: 'Une histoire est belle ? Demande quand même : comment le sait-on ?', maison: 'Dans une bassine, fais des vagues. Protège un bouchon avec un mur de cailloux.', jeux: [['jeu-mythes', 'D’autres légendes'], ['univers/grandes-cartes.html#geo.europe', 'La Grèce sur la carte du monde']] });

  /* ════════ 4. LA CAMPAGNE ════════ */
  L.push({ id: 'cent', lieu: 3, niv: 6, titre: 'Cent personnes', ico: function () { return D.qui(-13, 17, 0.900, '#3f8fd0') + D.qui(0, 20, 1.060, '#5fa94f', '#9a6240') + D.qui(13, 17, 0.900, '#e8622f', '#f3cba6'); },
    init: function () { return { v: 0, sur: 0, k: 0, o: {} }; },
    scene: function (e) {
      var s = D.dehors(66), i, terre, dit = e.k > 0 ? Math.round(e.k * 100) : 0;
      s += D.bourg([[284, 62, 0.900], [308, 56, 1, 'e'], [336, 64, 0.900]], 3) + D.reservoir(250, 62, 0.800) + D.arbres([[20, 66, 0.700], [44, 62, 0.600], [218, 62, 0.500]]) + r(6, 74, 348, 192, 14, 'rgba(255,250,236,.55)');
      for (i = 0; i < 100; i++) { terre = i < P.TERRE && i < dit; s += D.qui(20 + (i % 20) * 16.900, 106 + Math.floor(i / 20) * 37, 0.800, e.sur ? i < dit ? terre ? '#3d9a4a' : ['#3f8fd0', '#e8622f', '#8a5bd0', '#d8477a', '#4a5680'][i % 5] : '#c9cdd8' : i < e.v ? '#3d9a4a' : '#c9cdd8', PEAU[(i * 7) % 5], { tif: terre || !e.sur && i < e.v ? '#e9bb4e' : ['#5a3a28', '#22202e', '#a8683a'][i % 3] }); }
      return s + (e.o.dire ? D.panneau(180, 284, 256, e.k >= 1 ? 'Environ 13 cultivent ou élèvent' : e.sur ? 'Regarde…' : 'Ton idée : ' + e.v + ' sur 100', '#fff', 16) : '');
    },
    outils: function (e) { return !e.o.dire || e.k ? [] : e.sur ? [{ nom: 'Montre-moi', cl: 'un', f: function (e, Z) { Z.anime(3200, function (k) { e.k = Math.max(0.001, k); }); } }] : [{ nom: '+ 10', f: function (e, Z) { e.v = Math.min(100, e.v + 10); Z.bruit('pose'); } }, { nom: '+ 1', f: function (e, Z) { e.v = Math.min(100, e.v + 1); Z.bruit('pose'); } }, { nom: 'Zéro', f: function (e, Z) { e.v = 0; Z.bruit('enleve'); } }, { nom: 'C’est mon idée', cl: 'un', f: function (e, Z) { if (!e.v) { Z.dire('Allume d’abord quelques personnes, avec + 10 ou + 1.', 'content'); return; } e.sur = 1; } }]; },
    etapes: [{ dit: 'En Lozère, il y a surtout des villages et des champs. Tout le monde y est-il fermier ?', pari: ['Presque tous', 'La moitié', 'Peu de gens'] },
      { dit: 'Voici 100 personnes qui travaillent. Allume celles qui cultivent ou élèvent, à ton idée.', ouvre: 'dire', si: function (e) { return e.sur; }, oui: 'C’est noté !' },
      { dit: 'Et en vrai ?', si: function (e) { return e.k >= 1; }, oui: function (e) { return 'Environ 13 ! Tu avais dit ' + e.v + '.'; } },
      { dit: 'Et les 87 autres, que font-ils ?', choix: ['Ils soignent, enseignent, réparent, vendent…', 'Ils ne font rien', 'Ils sont tous pêcheurs'], oui: 'Oui ! À la campagne, on trouve toutes sortes de métiers.', non: 'Dans un village aussi, il faut un médecin, un maçon, une maîtresse…' },
      { dit: 'En vingt ans, le trajet pour aller travailler est devenu, à la campagne…', choix: ['Plus long', 'Plus court', 'Pareil'], oui: 'Oui ! Beaucoup travaillent dans une autre commune.', non: 'Beaucoup travaillent maintenant dans une autre commune.' }],
    retenir: 'La campagne nourrit tout le monde, mais peu de ses habitants sont fermiers.',
    cartes: [['D’où vient ce nombre, 13 ?', 'De l’Insee, qui compte les habitants et les métiers en France. En 2019, en Lozère, 13 travailleurs sur 100 étaient agriculteurs ou ouvriers agricoles. Dans toute la France : bien moins.'], ['Pourquoi pensait-on plus ?', 'Les champs se voient de loin, et prennent beaucoup de place. Une infirmière ou un maçon se voient moins. Ce que l’on voit le plus n’est pas toujours le plus nombreux.']],
    methode: 'Avant de dire « tous », compte.', maison: 'Demande à cinq adultes : où travailles-tu, et comment y vas-tu ?', jeux: [['jeu-metiers', 'La ville des métiers'], ['jeu-ferme', 'La ferme, saison après saison']] });

  function haut(h) { return 262 - h * 5.600; }
  var LOGIS = [{ nom: 'la ferme', x: 124 }, { nom: 'la maison', x: 208 }, { nom: 'l’immeuble', x: 306 }];
  L.push({ id: 'chateau', lieu: 3, niv: 7, titre: 'Pourquoi si haut ?', ico: function () { return D.reservoir(0, 24, 0.960); },
    init: function () { return { h: 10, o: {} }; },
    scene: function (e) {
      var y = haut(e.h), s = D.dehors(180), eau = e.o.regler;
      s += p('M-700 262H90C150 262 150 214 200 212S260 176 300 172S500 170 1060 180V900H-700Z', 'url(#hPre2)') + p('M-700 276H86C160 276 160 228 204 226S266 190 304 186S500 184 1060 194V900H-700Z', 'url(#hSous)');
      s += t('M46 262V288H124V250M124 288H208V206M208 288H306V130', 7, '#4a5680') + t('M46 262V288H124V250M124 288H208V206M208 288H306V130', 3.600, '#6cc6e6');
      s += D.case(114, 258, 1.700, 0) + D.case(196, 213, 1.700, 2) + D.tour(300, 174, 1.380, 1);
      s += p('M36 262L39 ' + D.n(y + 14) + 'H53L56 262Z', 'url(#hPierre)', S2) + p('M39 ' + D.n(y + 18) + 'Q18 ' + D.n(y + 12) + ' 18 ' + D.n(y - 8) + 'H74Q74 ' + D.n(y + 12) + ' 53 ' + D.n(y + 18) + 'Z', 'url(#hPierre)', S2) + p('M22 ' + D.n(y) + 'H70Q68 ' + D.n(y + 10) + ' 54 ' + D.n(y + 13) + 'H38Q24 ' + D.n(y + 10) + ' 22 ' + D.n(y) + 'Z', '#4fb3df') + r(16, y - 13, 60, 6, 2, '#b9a888', S2);
      if (eau) s += t('M78 ' + D.n(y) + 'H352', 2, '#1d5f97', ' stroke-dasharray="7 6"') + D.panneau(48, 280, 78, e.h + ' m', '#fff', 16);
      s += LOGIS.map(function (q, i) { var Y = haut(P.ROBINETS[i]), ok = P.coule(e.h, i), X = q.x + [20, 18, 32][i]; return a(X, Y, c(0, 0, 13, ok ? '#d3f3d6' : '#f1e6e2', S2) + a(-1, 1, D.O.robinet().replace(/<path d="M11\.500[^>]*>/, ''), 0.500) + (ok ? D.p('M4 4Q9 14 4 18Q-1 14 4 4Z', '#4fb3df', S1) : D.coche(11, -9, 0, 6))); }).join('');
      return s;
    },
    outils: function (e) { return e.o.regler ? [{ nom: 'Plus haut', cl: 'un', f: function (e, Z) { if (e.h >= 35) { Z.dire('Il est déjà bien assez haut !', 'content'); return; } e.h += 5; Z.bruit('pose'); } }, { nom: 'Plus bas', f: function (e, Z) { if (e.h <= 5) { Z.dire('Plus bas, l’eau n’ira nulle part.', 'content'); return; } e.h -= 5; Z.bruit('enleve'); } }] : []; },
    etapes: [{ dit: 'Le château d’eau est très haut. Pourquoi ?', pari: ['Pour pousser l’eau', 'Pour voir loin', 'Pour faire joli'] },
      { dit: 'Règle sa hauteur : l’eau doit couler dans les trois robinets.', ouvre: 'regler', si: function (e) { return [0, 1, 2].every(function (i) { return P.coule(e.h, i); }); }, oui: 'L’eau coule partout ! Regarde la ligne : elle passe au-dessus de tous les robinets.' },
      { dit: 'Qui pousse l’eau jusqu’en haut de l’immeuble ?', choix: ['Le poids de l’eau, là-haut', 'Une pompe dans chaque robinet', 'Le vent'], oui: 'Oui ! L’eau du haut appuie sur celle du bas.', non: 'Regarde : quand le réservoir monte, l’eau monte aussi dans l’immeuble.' }],
    retenir: 'L’eau monte dans les tuyaux, mais pas plus haut que le réservoir.',
    cartes: [['Et comment l’eau monte-t-elle dans le château ?', 'Avec une pompe, souvent la nuit ou quand personne ne s’en sert. Si la pompe s’arrête, le réservoir plein donne encore de l’eau un moment.'], ['Combien pousse-t-elle ?', 'Dix mètres d’eau appuient autant que tout l’air au-dessus de nos têtes : cela s’appelle un bar. Un robinet ordinaire reçoit deux à trois bars.'], ['Où est le château d’eau, en ville ?', 'Souvent, on pose le réservoir sur une colline, ou dessous ! La colline fait le travail de la tour.']],
    methode: 'Change la hauteur, et regarde ce qui suit : tu tiens la cause.', maison: 'Un tuyau clair, plein d’eau : lève un bout. L’eau reste au même niveau des deux côtés.', jeux: [['jeu-experiences', 'Des expériences en vrai'], ['jeu-matiere', 'Le labo de l’eau']] });

  var NOMS = [['Montclair', 78, 96, [22, 44, 112, 92]], ['Pontclair', 248, 116, [196, 66, 108, 88]], ['Fontclair', 88, 196, [32, 152, 116, 76]], ['Villeneuve', 282, 200, [222, 158, 122, 72]]];
  L.push({ id: 'noms', lieu: 3, niv: 6, titre: 'Les noms parlent', ico: ico('noms'),
    init: function () { return { mis: [0, 0, 0, 0], o: {} }; },
    scene: function (e) {
      var RV = [[520, -20, 15], [420, 20, 16], [330, 66, 17], [250, 108, 18], [200, 150, 19], [182, 200, 20], [190, 262, 21], [210, 340, 22], [220, 460, 24]], s = D.vert() + p('M4 132C16 70 48 44 80 44S146 72 156 130C130 148 30 150 4 132Z', 'url(#hColline)') + p('M34 84Q56 60 86 62', 'none', ' stroke="#fff" stroke-width="5" stroke-opacity=".3" stroke-linecap="round"');
      s += t('M80 108Q110 170 90 204M88 206Q180 236 280 210Q290 160 268 128Q240 90 214 74Q150 60 96 92', 7, '#f1dcae') + p(D.ruban(RV, 2.500), '#e8d9a4') + p(D.ruban(RV), 'url(#hEau)') + D.vague([[206, 138], [174, 214], [296, 82], [350, 50]]) + a(250, 108, D.pont(0, 0, 0.840, 58));
      s += D.bourg([[78, 72, 0.900, 'e'], [56, 80, 0.800], [100, 82, 0.800], [76, 92, 0.800]], 4) + D.bourg([[222, 84, 0.860], [286, 120, 0.900], [272, 138, 0.820], [212, 98, 0.800]], 4) + D.bourg([[58, 180, 0.860], [122, 184, 0.860], [66, 198, 0.800]], 3) + a(92, 186, D.O.source(), 0.700) + p('M86 196Q110 214 176 210', 'none', ' stroke="#4fb3df" stroke-width="4" stroke-linecap="round"');
      s += r(232, 162, 100, 52, 3, '#e3d6b0', S2) + t('M282 162V214M232 188H332', 6, '#fff8e6') + D.bourg([[250, 180, 0.720, 0], [300, 180, 0.720], [318, 181, 0.720], [250, 208, 0.720], [268, 208, 0.720], [300, 208, 0.720]], 6, 1) + r(262, 160, 10, 20, 0, 'none', ' stroke="#a8743a" stroke-width="2"') + t('M318 214V196M328 214V196M316 204H330', 2, '#a8743a');
      s += D.arbres([[16, 170, 0.700], [30, 176, 0.700], [152, 150, 0.700], [160, 34, 0.700], [180, 28, 0.760], [346, 130, 0.800], [340, 116, 0.700], [140, 236, 0.700]]);
      if (e.o.poser) s += NOMS.map(function (q, i) { return D.zone('z' + i, 'Village ' + (i + 1), q[3][0], q[3][1], q[3][2], q[3][3], e.mis[i] ? a(q[1], q[2] + 14, D.nomme(90, 24, q[0], 15)) : c(q[1], q[2] + 14, 13, '#fff', S2) + x(q[1], q[2] + 20, 18, '?')); }).join('') + (combien(e.mis) < 4 ? tiroir(238) : '') + NOMS.map(function (q, i) { return e.mis[i] ? '' : D.piece('n' + i, q[0], [138, 306, 54, 222][i], 266, a(0, -3, D.nomme(80, 26, q[0], 14.500)), 82, 56); }).join('');
      return s;
    },
    poser: function (e, q, z, Z) { var i = +q.slice(1), k = +z.slice(1); if (i !== k) return ['Mont, comme montagne : cherche une hauteur.', 'Pont : où traverse-t-on la rivière ?', 'Font, c’est une fontaine, une source. Cherche l’eau qui sort de terre.', 'Ville neuve : cherche les rues bien droites, et le chantier.'][i]; e.mis[i] = 1; Z.bruit('pose'); if (combien(e.mis) < 4) Z.dire(NOMS[i][0] + ', oui !', 'content'); },
    etapes: [{ dit: 'Les panneaux sont tombés. Un nom de village peut-il dire où il se trouve ?', pari: ['Oui, souvent', 'Non, jamais'] },
      { dit: 'Rends à chaque village son nom.', ouvre: 'poser', aussi: 'Il y a : Montclair ; Pontclair ; Fontclair ; Villeneuve.', si: function (e) { return combien(e.mis) === 4; }, oui: 'Mont, Pont, Font : les noms montrent le lieu !' },
      { dit: 'En France, plein de villes s’appellent Villeneuve. Sont-elles toutes neuves ?', choix: ['Non, elles étaient neuves au Moyen Âge', 'Oui, elles ont dix ans'], oui: 'Oui ! Leur nom est resté jeune, pas leurs murs.', non: 'Un nom dure longtemps. Neuve, oui, mais quand ?' },
      { dit: 'En Normandie, beaucoup de noms finissent par « ville ». Au début, « villa » voulait dire…', choix: ['Un domaine, avec sa ferme', 'Une très grande ville', 'Une maison de vacances'], oui: 'Oui ! Devant, il y a souvent le nom de quelqu’un.', non: 'C’était en latin, il y a très longtemps, à la campagne.' }],
    retenir: 'Un nom de lieu est une petite histoire que l’on a oublié de lire.',
    cartes: [['Y a-t-il des « Villeneuve » ailleurs ?', 'Oui ! Naples vient du grec « Neapolis », la ville neuve. Et Carthage, d’un mot phénicien qui veut dire pareil. Deux villes neuves, vieilles de plus de 2 000 ans.'], ['Qui a bâti Villeneuve-sur-Lot ?', 'Un prince, Alphonse de Poitiers, vers 1260. Une ville tracée d’avance s’appelle une bastide : des rues droites, et une place au milieu.'], ['Doville, qu’est-ce que c’est ?', 'Un village de Normandie : sans doute « le domaine de Dodo ». Dodo était le nom d’un homme !']],
    methode: 'Coupe le nom en morceaux : chaque morceau est un indice.', maison: 'En voiture ou sur une carte, cherche des noms en Pont-, Mont-, Font- ou Villeneuve.', jeux: [['jeu-origines', 'L’histoire cachée des mots'], ['jeu-moulin', 'Coupe les mots en morceaux']] });

  /* ════════ 5. LA MONTAGNE ════════ */
  var VERS = [{ nom: 'Le versant de gauche', x: 86, y: 170, z: [30, 112, 108, 90] }, { nom: 'Le versant de droite', x: 276, y: 170, z: [224, 112, 108, 90] }];
  L.push({ id: 'adret', lieu: 4, niv: 6, titre: 'Le bon côté', ico: ico('soleil', 1.300),
    init: function () { return { ou: -1, k: 0, vus: [0, 0], o: {} }; },
    scene: function (e) {
      var joue = e.k > 0 && e.k < 1, h = joue ? 9 + e.k * 8 : 12, u = (h - 9) / 8, X = 330 - Math.sin(u * Math.PI) * 26, Y = 74 - Math.sin(u * Math.PI) * 48, g = P.soleil(0, h), dr = P.soleil(1, h), q, s = r(-700, -560, 1760, 1500, 0, 'url(#hHiver)') + D.nuage(150, 40, 0.700) + D.nuage(-60, 30, 1);
      s += D.mont(180, 210, 92, 120, 1) + D.mont(110, 210, 70, 84, 1) + D.mont(246, 210, 70, 88, 1) + c(X, Y, 52, 'url(#hHalo)') + c(X, Y, 17, '#ffd34d', S1);
      if (g) s += p('M' + D.n(X - 14) + ' ' + D.n(Y + 8) + 'L20 90L150 214L' + D.n(X) + ' ' + D.n(Y + 16) + 'Z', '#fff2b0', ' opacity=".38"');
      s += p('M-700-60L-60 40L-10 66L40 106L96 158L150 224L180 240V900H-700Z', g ? '#fdf6e0' : '#c3d0e4') + p('M-700-60L-60 40L-10 66L40 106L58 123L-20 108L-700 60Z', '#fff', ' opacity=".5"') + p('M1060-60L420 40L370 66L320 106L264 158L210 224L180 240V900H1060Z', dr ? '#eef2f4' : '#93a5c6') + p('M150 226Q180 244 210 226L230 300H130Z', 'url(#hEau)', S1) + p('M130 252L-700 320V900H1060V320L230 252L200 262H160Z', g ? '#eef3f7' : '#d3ddea');
      s += D.arbres([[14, 116, 0.700, 2], [-14, 104, 0.760, 2], [132, 232, 0.600, 2], [346, 120, 0.800, 2], [326, 134, 0.760, 2], [366, 114, 0.860, 2], [226, 232, 0.640, 2], [310, 216, 0.700, 2], [336, 206, 0.760, 2], [40, 214, 0.700, 2]]);
      if (e.o.poser) s += VERS.map(function (z, i) { return D.zone('z' + i, z.nom, z.z[0], z.z[1], z.z[2], z.z[3], (e.vus[i] || e.ou === i && joue ? D.bourg([[z.x - 20, z.y - 4, 0.960], [z.x + 18, z.y - 2, 0.960], [z.x - 2, z.y + 10, 1]], 3, e.vus[i] ? 0 : !(i ? dr : g)) : e.ou === i ? '' : c(z.x, z.y, 22, 'none', ' stroke="#4a5680" stroke-width="3" stroke-dasharray="6 6"')) + (e.vus[i] ? D.panneau(z.x, z.y + 32, 106, s_(e.vus[i], 'heure'), i ? '#dbe3f2' : '#ffe79a', 16) : '')); }).join('');
      if (e.o.poser && combien(e.vus) < 2 && !joue) { q = e.ou >= 0 && !e.k ? VERS[e.ou] : { x: 180, y: 268, f: 1 }; s += (q.f ? a(180, 268, D.fiche(76, 56)) : '') + D.piece('c', 'Les chalets', q.x, q.y, D.bourg([[-14, 6, 0.900], [14, 6, 0.900], [0, 16, 0.940]], 3), 66, 56); }
      if (joue) s += D.panneau(180, 26, 96, Math.floor(h) + ' heures', '#fff', 17);
      return s;
    },
    poser: function (e, q, z, Z) { var i = +z.slice(1); if (e.vus[i]) return 'Ce côté est déjà mesuré. Et l’autre ?'; e.ou = i; e.k = 0; Z.bruit('pose'); },
    outils: function (e) { return e.ou >= 0 && !e.k ? [{ nom: 'Un jour d’hiver passe', cl: 'un', f: function (e, Z) { Z.anime(4600, function (k) { e.k = Math.max(0.001, k); if (k >= 1) { e.vus[e.ou] = P.heures(e.ou); Z.dire(s_(e.vus[e.ou], 'heure') + ' de soleil. Même jour, autre côté ?', 'content'); } }); } }] : []; },
    etapes: [{ dit: 'Une vallée en hiver. À droite, c’est le sud. Quel côté aura le plus de soleil ?', pari: ['Le côté gauche', 'Le côté droit', 'Les deux pareil'] },
      { dit: 'Pose les chalets d’un côté, laisse passer un jour, puis essaie l’autre côté.', ouvre: 'poser', si: function (e) { return combien(e.vus) === 2; }, oui: '7 heures contre 1 !' },
      { dit: 'Qu’as-tu changé entre les deux essais ?', choix: ['Seulement le côté de la vallée', 'Le côté et la saison', 'Rien du tout'], oui: 'Oui, une seule chose : on peut donc comparer.', non: 'C’était le même jour, les mêmes chalets. Et l’endroit ?' },
      { dit: 'Pourquoi le côté droit reste-t-il à l’ombre ?', choix: ['La montagne lui cache le soleil', 'Le soleil ne l’aime pas', 'Il est plus loin du soleil'], oui: 'Oui ! En hiver le soleil est bas, et la pente lui tourne le dos.', non: 'Suis les rayons : par où viennent-ils ?' }],
    retenir: 'En montagne, on choisit souvent le versant au soleil.',
    cartes: [['Ces deux côtés ont-ils un nom ?', 'Oui. Au soleil, c’est l’adret. À l’ombre, c’est l’ubac. Les villages et les prés sont souvent sur l’adret, la forêt sur l’ubac.'], ['Un vrai village a-t-il fait ce choix ?', 'Saint-Véran, dans les Hautes-Alpes ! À 2 040 mètres, c’est l’une des plus hautes communes d’Europe. Ses maisons regardent le sud, et des cadrans solaires décorent les façades.'], ['Et l’eau, là-haut ?', 'Elle descend des sources. À Saint-Véran, chaque quartier a sa fontaine de bois, et avait son four à pain.']],
    methode: 'Même jour, mêmes maisons : change un côté, et compare.', maison: 'Quelle pièce de chez toi a le soleil le matin ? Et le soir ? Dessine-le sur un plan.', jeux: [['jeu-lumiere', 'Le soleil et les ombres'], ['jeu-meteo', 'Le froid, la neige, le vent']] });

  var LACETS = [[318, 78], [214, 96], [300, 124], [176, 142], [262, 170], [120, 188], [200, 212], [70, 226]];
  L.push({ id: 'lapaz', lieu: 4, niv: 7, titre: 'La Paz, en l’air', ico: function () { return t('M-24-16L24-24', 3) + a(0, 4, D.cabine(0, 0, 1.250)); },
    init: function () { return { k: 0, o: {} }; },
    scene: function (e) {
      var s = r(-700, -560, 1760, 1500, 0, 'url(#hCiel)') + D.nuage(60, 30, 0.700) + D.nuage(-80, 60, 1.100), u = Math.min(1, e.k * 1.9), b = D.sur(LACETS, e.k * 0.78), X, Y;
      s += D.mont(120, 150, 130, 118, 1) + D.mont(30, 160, 110, 96, 1) + D.mont(210, 150, 90, 74, 1) + D.mont(-120, 170, 140, 110, 1);
      s += p('M1060 62H262C240 62 226 76 200 96C160 130 120 176 40 214C-40 240-300 236-700 240V900H1060Z', '#d9a878') + p('M1060 62H262C250 62 242 66 232 72H1060Z', '#f0cfa0') + p('M-700 228Q-100 220 50 226T220 262T1060 300V900H-700Z', '#c99564');
      s += t('M' + LACETS.map(function (z) { return z.join(' '); }).join('L'), 12, '#8f6a4a') + t('M' + LACETS.map(function (z) { return z.join(' '); }).join('L'), 9, '#dcd3cc');
      s += D.bourg([[268, 58, 0.860], [290, 54, 0.860], [314, 58, 0.900], [338, 54, 0.860], [360, 58, 0.900], [384, 56, 0.900], [410, 58, 0.900]], 7) + D.bourg([[22, 232, 1, 't'], [-4, 240, 1, 't'], [48, 246, 1.060, 't'], [84, 252, 1, 't'], [112, 262, 0.900], [140, 266, 0.900], [12, 266, 1], [64, 272, 1, 'e'], [170, 274, 0.900], [214, 268, 0.860], [244, 280, 0.900], [284, 272, 0.860], [320, 284, 0.900], [-34, 262, 1]], 14);
      s += t('M286 34L170 92L58 196', 2.200, '#3a3a58') + t('M286 34V62M170 92V132M58 196V226', 5, '#6a7390');
      function cable(q) { return q < 0.5 ? [mix(286, 170, q * 2), mix(34, 92, q * 2)] : [mix(170, 58, q * 2 - 1), mix(92, 196, q * 2 - 1)]; }
      [0.2, 0.52, 0.84].forEach(function (q) { var z = cable((q + e.k * 0.9) % 1); s += D.cabine(z[0], z[1] + 15, 0.520, '#f2b233'); });
      X = cable(u); s += D.cabine(X[0], X[1] + 26, 1) + (e.k ? D.car(b[0], b[1] + 4, 0.720, '#3f9d7a') : D.car(318, 80, 0.720, '#3f9d7a'));
      return s + D.panneau(300, 18, 116, 'El Alto, 4 000 m', '#fff', 14) + D.panneau(66, 286, 116, 'La Paz, 3 600 m', '#fff', 14);
    },
    outils: function (e) { return e.o.partir && !e.k ? [{ nom: 'Partez !', cl: 'un', f: function (e, Z) { Z.anime(6000, function (k) { e.k = Math.max(0.001, k); }); } }] : []; },
    etapes: [{ dit: 'En Bolivie, on habite en haut, à El Alto, et l’on travaille en bas, à La Paz. Qui arrive le premier ?', pari: ['La cabine rouge', 'Le bus vert'] },
      { dit: 'Fais-les partir en même temps.', ouvre: 'partir', si: function (e) { return e.k >= 1; }, oui: 'La cabine est arrivée. Le bus tourne encore !' },
      { dit: 'Pourquoi avoir choisi un téléphérique, dans cette ville ?', choix: ['La pente est forte et les routes tournent', 'Pour aller skier', 'Parce qu’il n’y a pas de bus'], oui: 'Oui ! C’est leur métro, mais dans le ciel.', non: 'Regarde la route : combien de virages ?' },
      { dit: 'El Alto est à 4 000 mètres, La Paz à 3 600. Combien de mètres faut-il descendre ?', choix: ['400 mètres', '7 600 mètres', '40 mètres'], oui: 'Oui ! C’est plus que la tour Eiffel.', non: 'On cherche la différence : 4 000 moins 3 600.' }],
    retenir: 'Une montagne peut porter une très grande ville. Chacun s’adapte à son lieu.',
    cartes: [['Ce téléphérique existe-t-il ?', 'Oui ! Il s’appelle Mi Teleférico, « mon téléphérique ». La première ligne a ouvert en 2014. On y monte pour aller au travail, à l’école ou au marché.'], ['Est-ce rapide ?', 'La ligne violette descend d’El Alto à La Paz en huit minutes environ. Sur le réseau, une cabine part toutes les douze secondes : on n’attend presque pas.'], ['Peut-on respirer, si haut ?', 'Oui, mais l’air est plus rare. Les visiteurs sont vite essoufflés. Les habitants, eux, y sont habitués.']],
    methode: 'Un moyen de transport n’est pas bon ou mauvais : il va bien quelque part.', maison: 'Compte les minutes de ton trajet vers l’école. Et par un autre chemin ?', jeux: [['jeu-3d-globe', 'Trouve la Bolivie sur le globe'], ['jeu-espagnol', 'Quelques mots d’espagnol'], ['univers/grandes-cartes.html#geo.amerique', 'L’Amérique sur la carte du monde']] });

  /* ════════ TOUT LE PAYS ════════ */
  var FACES = [['En ville', 'ville', '#cfe0ea', '#d9d3cc'], ['Au bord de la mer', 'mer', '#d6eefa', '#7cc4e2'], ['À la campagne', 'campagne', '#d6eefa', '#a9d97c'], ['À la montagne', 'montagne', '#dbe6f2', '#e4ecf4']], VIE = [
    { ico: 'lit', nom: 'Dormir', l: ['Un appartement', 'Un immeuble, une maison', 'Une maison, un logement', 'Un chalet, un immeuble'] },
    { ico: 'outil', nom: 'Travailler', l: ['Hôpital, usine, bureau', 'Port, école, hôtel', 'Atelier, mairie, ferme', 'Scierie, école, station'] },
    { ico: 'pas', nom: 'Se déplacer', l: ['Métro, vélo, à pied', 'Bus, bateau, à pied', 'Car, voiture, vélo', 'Car, voiture, cabine'] },
    { ico: 'goutte', nom: 'L’eau', l: ['Des puits près du fleuve', 'Une rivière, par un canal', 'L’eau cachée sous la terre', 'Une source, là-haut'] }];
  var PART = trieur({ petit: 6, carte: { x: 180, y: 76, l: 244, h: 88, max: 17, t: 18 }, fond: function () { return D.dehors(150); },
    endroits: [{ nom: 'Partout', x: 14, y: 156, l: 160, h: 128, ty: 24, t: 19, f: '#dff5d3', dy: 14, dessin: ico('amis', 1.500) }, { nom: 'Selon l’endroit', x: 186, y: 156, l: 160, h: 128, ty: 24, t: 19, f: '#ffeec2', dy: 14, dessin: ico('pont', 1.700) }],
    cartes: [['Dormir à l’abri', 0, 'Qui dort sans abri a froid. Chacun en a besoin, partout.', 'lit'], ['Attendre la marée basse', 1, 'À la montagne, il n’y a pas de marée !', 'maree'], ['Avoir de l’eau propre', 0, 'Personne ne peut vivre sans eau, où qu’il habite.', 'robinet'], ['Prendre le métro', 1, 'Un petit village n’a pas de métro.', 'metro'], ['Aller à l’école', 0, 'Tous les enfants y ont droit, partout.', 'ecole'], ['Enlever la neige de la rue', 1, 'Au bord de la mer, il neige rarement.', 'neige'], ['Voir ses amis', 0, 'On a besoin d’amis partout !', 'amis'], ['Prendre un bateau pour rentrer', 1, 'Pour cela, il faut habiter près de l’eau.', 'bac']] });
  L.push({ id: 'quatre', lieu: 5, niv: 4, titre: 'Quatre façons d’habiter', ico: ico('abri', 1.300),
    init: function (n) { var e = PART.init(n); e.t = -1; e.vus = [0, 0, 0, 0]; return e; },
    scene: function (e) {
      if (e.o.trier) return PART.dessin(e);
      return r(-700, -560, 1760, 1500, 0, '#3b7f86') + FACES.map(function (q, i) {
        var X = i % 2 ? 183 : 5, Y = i > 1 ? 152 : 4, v = VIE[e.t]; return r(X, Y, 172, 144, 14, q[2], S2) + p('M' + (X + 1) + ' ' + (Y + 74) + 'Q' + (X + 60) + ' ' + (Y + 58) + ' ' + (X + 171) + ' ' + (Y + 72) + 'V' + (Y + 130) + 'Q' + (X + 171) + ' ' + (Y + 143) + ' ' + (X + 158) + ' ' + (Y + 143) + 'H' + (X + 14) + 'Q' + (X + 1) + ' ' + (Y + 143) + ' ' + (X + 1) + ' ' + (Y + 130) + 'Z', q[3]) + (i === 3 ? '<g>' + D.mont(X + 86, Y + 80, 74, 52, 1) + '</g>' : '') + a(X + 84, Y + 94, D.LIEUX[q[1]](), 0.900) + x(X + 86, Y + 20, 17, q[0], blanc()) + r(X + 6, Y + 108, 160, 32, 9, v ? '#fffdf4' : 'rgba(255,253,244,.6)', S1) + (v ? a(X + 21, Y + 124, D.O[v.ico](), 0.520) + D.ecrit(X + 100, Y + 124, 13.200, v.l[i], 17) : x(X + 86, Y + 130, 16, '…'));
      }).join('');
    },
    poser: function (e, q, z, Z) { return PART.poser(e, q, z, Z); },
    outils: function (e) { return e.o.voir && !e.o.trier ? VIE.map(function (q, i) { return { nom: (e.vus[i] ? '✓ ' : '') + q.nom, cl: e.t === i ? 'un' : '', f: function (e, Z) { e.t = i; e.vus[i] = 1; Z.bruit('pose'); Z.dire(FACES.map(function (z, j) { return z[0] + ' : ' + q.l[j].charAt(0).toLowerCase() + q.l[j].slice(1); }).join('. ') + '.', 'content'); } }; }) : []; },
    etapes: [{ dit: 'La ville, la mer, la campagne, la montagne. Y vit-on de la même façon ?', pari: ['Oui, pareil', 'Non, tout change', 'Un peu des deux'] },
      { dit: 'Compare ces quatre exemples : touche les quatre boutons.', ouvre: 'voir', si: function (e) { return combien(e.vus) === 4; }, oui: function (e) { return VIE[e.t].nom + ' : quatre réponses. Les besoins sont les mêmes, les façons changent.'; } },
      PART.etape('De quoi a-t-on besoin partout ? Et qu’est-ce qui dépend de l’endroit ?', 'On a tous les mêmes besoins. On y répond autrement.'),
      { dit: 'Un des quatre endroits est-il le meilleur ?', choix: ['Non, chacun a ses plus et ses moins', 'Oui, il n’y en a qu’un'], oui: 'Oui, chacun peut préférer le sien.', non: 'Demande à deux personnes : elles ne choisiront pas toujours pareil.' },
      { dit: 'Et toi, où aimerais-tu habiter ? Toutes les réponses sont bonnes.', pari: ['En ville', 'Près de la mer', 'À la campagne', 'À la montagne'] }],
    retenir: 'Partout, il faut un toit, de l’eau, un travail, des amis. Chaque lieu a sa façon.',
    cartes: [['D’où vient le mot « habiter » ?', 'Du latin « habitare », de la famille de « habere », avoir ou se tenir. « Habitude » est son cousin : habiter, c’est avoir ses habitudes quelque part.'], ['Ces exemples sont-ils vrais partout ?', 'Non ! Il y a des maisons en ville, des immeubles à la montagne, des usines à la campagne. Ce sont quatre exemples, pas quatre règles.']],
    methode: 'Pour comparer, pose la même question partout.', maison: 'Pose ces quatre questions à quelqu’un qui habite ailleurs : dormir, travailler, bouger, l’eau.', jeux: [['jeu-village', 'Décide avec tout un village'], ['jeu-maison', 'La maison des grands']] });

  var RAISON = trieur({ petit: 5, carte: { x: 180, y: 70, l: 288, h: 84, max: 22, t: 17 }, fond: function () { return D.dehors(142); },
    endroits: [{ nom: 'L’eau', x: 8, y: 146, l: 110, h: 144, ty: 25, t: 19, f: '#d6effa', dy: 12, dessin: ico('goutte', 1.700) }, { nom: 'Le chemin', x: 125, y: 146, l: 110, h: 144, ty: 25, t: 19, f: '#f7e6bd', dy: 12, dessin: ico('croix', 1.500) }, { nom: 'L’abri', x: 242, y: 146, l: 110, h: 144, ty: 25, t: 19, f: '#dff5d3', dy: 12, dessin: ico('butte', 1.600) }],
    cartes: [['Des maisons autour d’une source', 0, 'Que vient-on chercher à une source ?', 'source'], ['Un marché à un croisement', 1, 'Au croisement, les gens passent. C’est le chemin.', 'croix'], ['Marseille, dans son anse calme', 2, 'La terre arrête les vagues : le bateau est à l’abri.', 'port'], ['Pontoise, le pont sur l’Oise', 1, 'Un pont sert à passer : c’est le chemin.', 'pont'], ['Un puits au milieu des champs', 0, 'Un puits donne de l’eau.', 'puits'], ['Une butte, au-dessus des crues', 2, 'La butte protège de l’eau qui monte.', 'butte'], ['Saint-Véran, du côté du soleil', 2, 'Ce versant protège du froid et de l’ombre.', 'soleil']] });
  L.push({ id: 'carte', lieu: 5, niv: 8, titre: 'Pourquoi ici ?', ico: ico('fleuve', 1.350), init: RAISON.init, scene: RAISON.dessin, poser: RAISON.poser,
    etapes: [RAISON.etape('Une ville est née ici. Pourquoi ? Range chaque lieu : l’eau, le chemin ou l’abri.', 'L’eau, le chemin, l’abri : te voilà avec une carte de trois mots.'),
      { dit: 'Et Lyon, avec sa colline et ses deux cours d’eau : une seule raison ?', choix: ['Non, plusieurs à la fois', 'Oui, seulement l’eau', 'Oui, seulement la colline'], oui: 'Exact ! De l’eau, un passage, une hauteur : tout s’ajoute.', non: 'Pense aux deux cours d’eau, et à la colline de Fourvière.' },
      { dit: 'Un très bon endroit devient-il toujours une grande ville ?', choix: ['Non, l’histoire des gens compte aussi', 'Oui, à chaque fois'], oui: 'Oui ! Un lieu rend possible, les gens choisissent.', non: 'Il y a de beaux croisements sans aucune ville. Que manque-t-il ?' }],
    retenir: 'L’eau, le chemin, l’abri : trois questions pour lire n’importe quelle ville.',
    cartes: [['Et la terre ?', 'Bien sûr ! Il faut manger. Une bonne terre autour nourrit la ville. Tu peux l’ajouter à ta carte : une quatrième branche.'], ['Cela marche-t-il encore ?', 'Aujourd’hui, l’eau vient par des tuyaux et la nourriture par camion. On bâtit donc plus loin. Mais les villes sont restées là où elles étaient nées.']],
    methode: 'Trois mots suffisent pour ranger beaucoup d’idées.', maison: 'Pour ta ville ou ton village, cherche : l’eau ? le chemin ? l’abri ? Raconte-le.', jeux: [['univers/grandes-cartes.html#geo', 'La carte du monde'], ['jeu-france', 'Le tour de France'], ['jeu-raconter', 'Raconte-le à quelqu’un']] });

  V.trieurs = { PART: PART, RAISON: RAISON }; V.un = function (id) { return L.filter(function (q) { return q.id === id; })[0]; };
  R.Habitat = V; if (typeof module !== 'undefined' && module.exports) module.exports = V;
})(typeof window !== 'undefined' ? window : globalThis);
