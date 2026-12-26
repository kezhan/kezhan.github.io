// Le studio de dessin animé : les activités, les défis et les règles. Aucun dessin ici, aucun écran :
// ce fichier se charge aussi dans node (verifier.js), qui rejoue tous les défis et vérifie chaque solution.
//   Studio.ACT[age]               les activités, dans l'ordre
//   Studio.defis(age, id, graine) les défis d'une activité, toujours les mêmes pour une même graine
//   Studio.init(d)                l'état de départ d'un défi
//   Studio.juge(d, S)             { ok, aide, mot, mal } : l'état S répond-il au défi d ?
//   Studio.resoudre(d)            un état gagnant ; Studio.faux(d) : des états voisins qui doivent être refusés
// Une image se nomme par une clé : « fleur@500 » est le film de la fleur à la moitié (en millièmes),
// « pose:clin » un dessin fixe. dessins.js sait dessiner toutes les clés.
(function (racine) {
  'use strict';

  /* ───────── hasard rejouable ───────── */
  function alea(g) { var a = (g >>> 0) || 1; return function () { a |= 0; a = a + 0x6D2B79F5 | 0; var t = Math.imul(a ^ a >>> 15, 1 | a); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; }
  function melange(t, h) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(h() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  function pris(t, h) { return t[Math.floor(h() * t.length)]; }
  function egal(a, b) { return JSON.stringify(a) === JSON.stringify(b); }
  function derange(t, h) { var m, k = 0; do { m = melange(t, h); k++; } while (t.length > 1 && egal(m, t) && k < 50); if (egal(m, t) && t.length > 1) m = t.slice(1).concat(t[0]); return m; }
  function grain(s) { var v = 7; for (var i = 0; i < s.length; i++) v = (v * 31 + s.charCodeAt(i)) >>> 0; return v; }

  /* ───────── les films : cyc = un cycle qui boucle ; sinon un mouvement du début (0) à la fin (1000) ───────── */
  var FILMS = {
    fleur: { nom: 'la fleur pousse', aide: 'La plante est toute petite, puis elle grandit, et la fleur s\'ouvre à la fin.' },
    rebond: { nom: 'le ballon rebondit', aide: 'Suis le ballon : il avance toujours vers la droite.', etapes: { 3: [0, 250, 500], 4: [0, 250, 500, 750] } },
    soleil: { nom: 'le soleil se lève', aide: 'Le soleil monte, et le ciel devient de plus en plus clair.' },
    oeuf: { nom: 'le poussin sort de l\'œuf', aide: 'La coquille se fend, elle s\'ouvre, puis le poussin sort.' },
    gonfle: { nom: 'Grigri gonfle le ballon', aide: 'Le ballon devient de plus en plus gros.' },
    neige: { nom: 'le bonhomme de neige grandit', aide: 'Une boule, puis deux boules, puis la tête et le chapeau.' },
    fusee: { nom: 'la fusée décolle', aide: 'La fusée monte de plus en plus haut dans le ciel.' },
    escargot: { nom: 'l\'escargot traverse le chemin', aide: 'L\'escargot avance tout doucement, vers la droite.' },
    lune: { nom: 'la lune grossit' },
    salut: { nom: 'Grigri lève le bras' },
    saut: { nom: 'Grigri saute par-dessus le caillou' },
    rideau: { nom: 'le rideau s\'ouvre' },
    marche: { nom: 'Grigri marche', cyc: 1 }, oiseau: { nom: 'l\'oiseau bat des ailes', cyc: 1 }, roue: { nom: 'la roue tourne', cyc: 1 },
    corde: { nom: 'Grigri saute à la corde', cyc: 1 }, marteau: { nom: 'Grigri plante un clou', cyc: 1 }, defile: { nom: 'le décor défile', cyc: 1 },
    pluie: { nom: 'la pluie tombe', cyc: 1 }, porte: { nom: 'la porte claque', cyc: 1 }, rire: { nom: 'Grigri rit', cyc: 1 }, cloche: { nom: 'la cloche sonne', cyc: 1 },
    grenouille: { nom: 'la grenouille chante', cyc: 1 }, tambour: { nom: 'Grigri joue du tambour', cyc: 1 }, vent: { nom: 'le vent souffle', cyc: 1 }
  };
  function cles(f, n) {
    var F = FILMS[f.split(':')[0]], e = F.etapes && F.etapes[n], r = [];
    for (var i = 0; i < n; i++) r.push(f + '@' + (e ? e[i] : Math.round(1000 * i / (F.cyc ? n : n - 1))));
    return r;
  }
  // les images d'un lecteur : { cles, ips } ou { f, duree, ips } (un cycle de « duree » secondes, redécoupé selon la cadence)
  function clesDe(L, ips) {
    if (L.cles) return L.cles;
    var n = Math.max(1, Math.round(L.duree * (ips || L.ips))), r = [];
    for (var i = 0; i < n; i++) r.push(L.f + '@' + Math.round(1000 * i / n));
    return L.inverse ? r.reverse() : r;
  }

  // un défi « place » : la clé du quadrillage (l : libre, c : celle qu'on tient, x : fausse), et le film des positions
  function quadrille(d, S, mal) { return 'pos:' + d.sens + ':' + d.max + ':' + S.v.map(function (v, k) { var i = d.libres.indexOf(k); return v + (i < 0 ? '' : mal && mal.indexOf(k) >= 0 ? 'x' : i === S.p ? 'c' : 'l'); }).join('-') + (d.obj ? ':' + d.obj : ''); }
  function mobiles(d, v) { var n = v.length, r = v.map(function (y, k) { return 'mob:' + (d.obj || (d.sens === 'h' ? 'auto' : 'balle')) + ':' + d.max + ':' + (d.sens === 'h' ? 0 : d.reste ? 80 : Math.round(16 + 128 * k / (n - 1))) + ':' + y; }), f = r[n - 1]; return r.concat([f, f, f]); }

  var SONS = {
    pas: { nom: 'des pas', film: 'marche' }, pluie: { nom: 'la pluie', film: 'pluie' }, porte: { nom: 'une porte qui claque', film: 'porte' }, rire: { nom: 'un rire', film: 'rire' },
    cloche: { nom: 'une cloche', film: 'cloche' }, grenouille: { nom: 'une grenouille', film: 'grenouille' }, tambour: { nom: 'un tambour', film: 'tambour' }, vent: { nom: 'le vent', film: 'vent' }
  };
  var SOURCILS = ['ronds', 'fronces', 'tombants'], BOUCHES = ['sourire', 'envers', 'ronde'];
  var EMOTIONS = {
    joie: { v: [0, 0], scene: 'cadeau', t: 'Grigri reçoit un cadeau. Il est *content* ! Choisis ses sourcils et sa bouche.', aide: 'Quand on est content, les sourcils sont ronds et la bouche sourit.' },
    triste: { v: [2, 1], scene: 'glace', t: 'Oh ! La glace de Grigri est tombée. Il est *triste*. Choisis ses sourcils et sa bouche.', aide: 'Quand on est triste, les sourcils tombent et la bouche descend.' },
    colere: { v: [1, 1], aussi: [[1, 2]], scene: 'tour', t: 'La tour de Grigri est cassée. Il est *en colère* ! Choisis ses sourcils et sa bouche.', aide: 'Quand on est en colère, les sourcils se froncent et la bouche descend.' },
    surprise: { v: [0, 2], scene: 'boite', t: 'Un diable sort de la boîte ! Grigri est *très étonné*. Choisis ses sourcils et sa bouche.', aide: 'Quand on est étonné, les sourcils montent et la bouche fait un rond.' },
    peur: { v: [2, 2], aussi: [[0, 2], [2, 1]], scene: 'orage', t: 'Boum ! Un gros orage. Grigri a *peur*. Choisis ses sourcils et sa bouche.', aide: 'Quand on a peur, les sourcils tombent et la bouche fait un rond.' }
  };
  // peur, colère : plusieurs visages se défendent (on a peur les sourcils levés, on crie de colère) ; « aussi » les accepte
  var POSES = {
    cligner: { nom: 'cligner des yeux', suite: ['debout', 'clin', 'debout'], fixes: [0, 2], plus: ['accroupi', 'brasmi'], t: 'Fais *cligner des yeux* Grigri : quelle image va au milieu ?', aide: 'Pour cligner, Grigri ferme les yeux un instant.' },
    sourire: { nom: 'sourire', suite: ['debout', 'sourire', 'rire'], fixes: [0], plus: ['clin'], t: 'Fais *sourire* Grigri, de plus en plus fort : un petit sourire, puis un grand rire.', aide: 'D\'abord le petit sourire, ensuite le grand rire.' },
    sauter: { nom: 'sauter', suite: ['debout', 'accroupi', 'enlair', 'debout'], fixes: [0, 3], plus: ['assis'], t: 'Fais *sauter* Grigri : il se baisse pour prendre son élan, puis il s\'envole.', aide: 'Grigri se baisse d\'abord, puis il saute en l\'air.' },
    coucou: { nom: 'dire coucou', suite: ['debout', 'brasmi', 'coucou'], fixes: [0], plus: ['accroupi'], t: 'Grigri veut *dire coucou* : il lève le bras un peu, puis tout en haut.', aide: 'Le bras monte un peu, puis tout en haut.' },
    asseoir: { nom: 's\'asseoir', suite: ['debout', 'accroupi', 'assis'], fixes: [0], plus: ['enlair'], t: 'Grigri est fatigué. Fais-le *s\'asseoir* : il se baisse, puis il est assis.', aide: 'Grigri se baisse d\'abord, puis il s\'assoit par terre.' }
  };
  var THAUMAS = [
    { a: 'cage', b: 'oiseau', t: 'Qui va dans *la cage* ? Choisis, puis fais tourner le disque !', mot: 'L\'oiseau est dans la cage !' },
    { a: 'bocal', b: 'poisson', t: 'Qui nage dans *le bocal* ? Choisis, puis fais tourner le disque !', mot: 'Le poisson nage dans le bocal !' },
    { a: 'vase', b: 'bouquet', t: 'Que met-on dans *le vase* ? Choisis, puis fais tourner le disque !', mot: 'Les fleurs sont dans le vase !' },
    { a: 'panier', b: 'chaton', t: 'Qui dort dans *le panier* ? Choisis, puis fais tourner le disque !', mot: 'Le chaton est dans son panier !' },
    { a: 'feuille', b: 'coccinelle', t: 'Qui se promène sur *la feuille* ? Choisis, puis fais tourner le disque !', mot: 'La coccinelle est sur la feuille !' }
  ];
  var VIT = { oiseau: 'L\'oiseau aime son perchoir', poisson: 'Le poisson nage dans l\'eau', bouquet: 'Les fleurs ont besoin d\'eau pour leurs tiges', chaton: 'Le chaton aime dormir bien au chaud', coccinelle: 'La coccinelle se pose sur les plantes' };
  var HISTOIRES = {
    pique: { nom: 'le pique-nique', n: 4, t: 'Remets les plans de l\'histoire dans l\'ordre : *le pique-nique de Grigri*.', aide: 'Grigri arrive, il installe sa nappe, un oiseau s\'approche du gâteau, puis ils le partagent.' },
    volant: { nom: 'le cerf-volant', n: 4, t: 'Remets les plans de l\'histoire dans l\'ordre : *le cerf-volant*.', aide: 'Grigri court, le cerf-volant monte, il se coince dans l\'arbre, puis l\'oiseau le décroche.' }
  };
  var CADRES = { large: { nom: 'plan large', un: 'le *plan large*' }, moyen: { nom: 'plan moyen', un: 'le *plan moyen*' }, gros: { nom: 'gros plan', un: 'le *gros plan*' } };

  var ACT = {
    4: [
      { id: 'ordre', nom: 'Dans l\'ordre', dessin: 'fleur@1000' },
      { id: 'manque', nom: 'L\'image qui manque', dessin: 'oeuf@600' },
      { id: 'vitesse', nom: 'Vite ou lentement', dessin: 'ic:lapin' },
      { id: 'thauma', nom: 'Le disque magique', dessin: 'th:cage+oiseau' },
      { id: 'bruit', nom: 'Les bruitages', dessin: 'tambour@250' },
      { id: 'poses', nom: 'Les poses de Grigri', dessin: 'pose:enlair' },
      { id: 'emotion', nom: 'Les émotions', dessin: 'emo:boite:0:2' },
      { id: 'cinema', nom: 'La séance de cinéma', dessin: 'app:cinema' }
    ],
    7: [
      { id: 'folio', nom: 'Le folioscope', dessin: 'app:folio' },
      { id: 'ips', nom: 'Images par seconde', dessin: 'app:pile' },
      { id: 'cles', nom: 'Poses clés et intervalles', dessin: 'saut@500' },
      { id: 'marche', nom: 'Le cycle de marche', dessin: 'marche@0' },
      { id: 'balle', nom: 'La balle qui rebondit', dessin: 'chrono:juste' },
      { id: 'zoo', nom: 'Zootrope et praxinoscope', dessin: 'app:zootrope' },
      { id: 'decor', nom: 'Le décor qui défile', dessin: 'defile:012@60' },
      { id: 'scenar', nom: 'Le scénarimage', dessin: 'app:scenar' },
      { id: 'synchro', nom: 'La ligne de temps', dessin: 'app:temps' },
      { id: 'libre', nom: 'Mon studio', dessin: 'app:table', libre: true }
    ]
  };

  /* ───────── fabriquer les défis ───────── */
  function suite(o) { o.type = 'suite'; return o; }
  function choix(o) { o.type = 'choix'; return o; }
  function qcm(t, bon, autres, h, sujet, mot, aide) {
    var op = melange([bon].concat(autres), h);
    return choix({ t: t, sujet: sujet || null, options: op.map(function (x) { return { txt: x }; }), bon: op.indexOf(bon), mot: mot, aide: aide || 'Pas tout à fait. Réfléchis encore.' });
  }
  function imgs(t, bon, autres, h, sujet, mot, aide) {
    var op = melange([bon].concat(autres), h);
    return choix({ t: t, sujet: sujet || null, options: op.map(function (x) { return { img: x }; }), bon: op.indexOf(bon), mot: mot, aide: aide || 'Pas tout à fait. Regarde encore.' });
  }

  var GEN = {};
  GEN.ordre = function (h) {
    var fs = melange(['fleur', 'rebond', 'soleil', 'oeuf', 'gonfle', 'neige', 'fusee', 'escargot'], h).slice(0, 5), ns = [3, 3, 4, 4, 4];
    return fs.map(function (f, k) {
      var a = cles(f, ns[k]);
      return suite({ t: 'Remets les images dans l\'ordre : *' + FILMS[f].nom + '*.', attendu: a, fixes: [0], palette: derange(a.slice(1), h), film: { cles: a, ips: 2 },
        aide: FILMS[f].aide, mot: 'Bravo ! Regarde : ' + FILMS[f].nom + ' !' });
    });
  };
  GEN.manque = function (h) {
    var tous = ['fleur', 'rebond', 'soleil', 'oeuf', 'gonfle', 'neige', 'fusee', 'escargot'], fs = melange(tous, h).slice(0, 5);
    return fs.map(function (f) {
      var a = cles(f, 4), trou = 1 + Math.floor(h() * 3), bande = a.slice(), deja, ailleurs;
      bande[trou] = null;
      deja = pris(a.filter(function (x, i) { return i !== trou; }), h);
      ailleurs = cles(pris(tous.filter(function (x) { return x !== f; }), h), 4)[trou];
      var d = imgs('Il manque une image ! Laquelle va dans le trou ? Regarde : *' + FILMS[f].nom + '*.', a[trou], [deja, ailleurs], h, { bande: bande }, 'Oui ! Le film est complet.', 'Pas celle-là. ' + FILMS[f].aide);
      d.film = { cles: a, ips: 2 };
      return d;
    });
  };
  var IPS4 = [3, 8, 18];
  GEN.vitesse = function (h) {
    var L = [
      { f: 'marche', b: 0, t: 'Grigri est fatigué. Fais-le marcher *tout doucement* : touche la tortue.' },
      { f: 'oiseau', b: 2, t: 'L\'oiseau est pressé ! Fais-le voler *très vite* : touche le lapin.' },
      { f: 'roue', b: 0, t: 'La roue tourne trop vite. Fais-la tourner *lentement*.' },
      { f: 'corde', b: 2, t: 'Grigri saute à la corde. Fais-le sauter *très vite* !' },
      { f: 'marche', b: 1, t: 'Ni trop vite, ni trop lentement : fais marcher Grigri *normalement*. Touche Grigri, entre la tortue et le lapin.' }
    ];
    return [L[0], L[1]].concat(melange(L.slice(2, 4), h), [L[4]]).map(function (x) {
      return { type: 'regle', t: x.t, reglages: [{ nom: 'Vitesse', options: [{ img: 'ic:tortue', nom: 'Lentement' }, { img: 'ic:grigri', nom: 'Normalement' }, { img: 'ic:lapin', nom: 'Vite' }] }],
        bon: [x.b], depart: [x.b === 1 ? 2 * Math.floor(h() * 2) : x.b === 0 ? 2 : 0], apercu: { cles: cles(x.f, 12), ipsDe: IPS4 },
        aide: x.b === 0 ? 'C\'est trop rapide. La tortue va lentement.' : x.b === 2 ? 'C\'est trop lent. Le lapin va vite.' : 'Choisis Grigri, au milieu.',
        mot: 'Oui ! Plus les images passent vite, plus ça bouge vite.' };
    });
  };
  GEN.thauma = function (h) {
    return melange(THAUMAS, h).map(function (p) {
      var autres = melange(THAUMAS.filter(function (x) { return x !== p; }), h).slice(0, 2).map(function (x) { return 'th:' + x.b; });
      var d = imgs(p.t, 'th:' + p.b, autres, h, { thauma: 'th:' + p.a }, p.mot + ' Les deux images se mélangent quand le disque tourne.', 'Oh, drôle de mélange ! Essaie une autre image.');
      d.aides = d.options.map(function (o) { return 'Drôle de mélange ! ' + VIT[o.img.slice(3)] + '. Essaie une autre image.'; });
      d.valide = 'Tourne !'; d.tourne = true;
      return d;
    });
  };
  GEN.bruit = function (h) {
    var ids = Object.keys(SONS);
    return melange(ids, h).slice(0, 5).map(function (s) {
      var op = melange([s].concat(melange(ids.filter(function (x) { return x !== s; }), h).slice(0, 2)), h);
      return choix({ t: 'Regarde l\'image. Écoute les trois bruits, puis choisis *celui qui va avec l\'image*.',
        sujet: { lecteur: { cles: cles(SONS[s].film, 8), ips: 6 } }, options: op.map(function (x) { return { son: x }; }), bon: op.indexOf(s), valide: 'C\'est celui-là',
        son: s, mot: 'Oui ! On entend ' + SONS[s].nom + '.', aide: 'Ce n\'est pas ce bruit-là. Écoute encore les autres.',
        aides: op.map(function (x) { return 'Ce bruit, c\'est ' + SONS[x].nom + '. Regarde bien l\'image, puis écoute encore les autres.'; }) });
    });
  };
  GEN.poses = function (h) {
    return ['cligner'].concat(melange(['sourire', 'sauter', 'coucou', 'asseoir'], h)).map(function (id) {
      var P = POSES[id], a = P.suite.map(function (x) { return 'pose:' + x; }), libres = a.filter(function (x, i) { return P.fixes.indexOf(i) < 0; });
      return suite({ t: P.t, attendu: a, fixes: P.fixes, palette: derange(libres.concat(P.plus.map(function (x) { return 'pose:' + x; })), h), film: { cles: a.concat(id === 'cligner' ? ['pose:debout', 'pose:debout'] : []), ips: id === 'cligner' ? 4 : 3 },
        aide: P.aide, mot: 'Bravo ! Grigri sait ' + P.nom + '.' });
    });
  };
  GEN.emotion = function (h) {
    return ['joie', 'triste'].concat(melange(['colere', 'surprise'], h), ['peur']).map(function (e) {
      var E = EMOTIONS[e];
      return { type: 'regle', t: E.t, emotion: e, reglages: [
        { nom: 'Sourcils', options: SOURCILS.map(function (s, i) { return { img: 'visage:' + i + ':x', nom: ['Sourcils ronds', 'Sourcils froncés', 'Sourcils tombants'][i] }; }) },
        { nom: 'Bouche', options: BOUCHES.map(function (s, i) { return { img: 'visage:x:' + i, nom: ['Bouche qui sourit', 'Bouche qui descend', 'Bouche en rond'][i] }; }) }],
        bon: E.v, aussi: E.aussi || [], depart: [(E.v[0] + 1) % 3, (E.v[1] + 1 + Math.floor(h() * 2)) % 3], apercu: { prefixe: 'emo:' + E.scene, sep: ':', n: 1 }, aide: E.aide, mot: 'Oui ! On voit bien ce que Grigri ressent.' };
    });
  };
  GEN.cinema = function () {
    return [
      { type: 'cine', etape: 'decor', t: 'C\'est toi qui fais le film ! D\'abord, choisis *le décor*.', options: ['pre', 'plage', 'nuit'], noms: ['Le pré', 'La plage', 'La nuit étoilée'] },
      { type: 'cine', etape: 'action', t: 'Que fait Grigri dans ton film ? Choisis *son mouvement*.', options: ['saute', 'danse', 'coucou'], noms: ['Il saute', 'Il danse', 'Il dit coucou'] },
      { type: 'cine', etape: 'musique', t: 'Écoute les trois musiques et choisis *celle de ton film*.', options: ['gai', 'doux', 'rigolo'], noms: ['Musique joyeuse', 'Musique douce', 'Musique rigolote'] },
      { type: 'cine', etape: 'projection', t: 'La séance commence ! Touche *Action* et regarde ton film.', options: [], noms: [] }
    ];
  };

  GEN.folio = function (h) {
    var fs = melange(['fleur', 'soleil', 'gonfle', 'fusee', 'escargot', 'lune', 'salut', 'saut', 'oeuf', 'neige'], h).slice(0, 5), ns = [5, 5, 6, 6, 7];
    return fs.map(function (f, k) {
      var a = cles(f, ns[k]);
      return suite({ t: 'Voici la première et la dernière image. Place les *images intermédiaires* pour un mouvement fluide : ' + FILMS[f].nom + '.', attendu: a, fixes: [0, ns[k] - 1], palette: derange(a.slice(1, -1), h), film: { cles: a, ips: 6 },
        aide: 'Chaque image doit changer juste un peu par rapport à celle d\'avant.', mot: 'C\'est fluide ! Dans un folioscope, on feuillette vite les pages et le dessin s\'anime.' });
    });
  };
  GEN.ips = function (h) {
    var f = pris(['marche', 'oiseau', 'corde'], h), cad = [2, 6, 12, 24], d = [], x, s, bon;
    function compare(t, b, mot) {
      return choix({ t: t, sujet: { lecteur: { f: f, duree: 1, ips: 12 } }, options: cad.map(function (c) { return { txt: String(c), ips: c, nom: c + ' images par seconde' }; }), bon: cad.indexOf(b), valide: 'C\'est celui-là', mot: mot, aide: 'Regarde encore les quatre cadences, l\'une après l\'autre.' });
    }
    d.push(compare('Regarde le même film à 2, 6, 12 et 24 images par seconde. Lequel est *le plus fluide* ?', 24, 'Oui ! À 24 images par seconde, comme au cinéma, le mouvement est très fluide.'));
    d.push(compare('Et lequel est *le plus saccadé* ? On voit presque chaque image, une par une.', 2, 'Oui ! À 2 images par seconde, l\'œil a le temps de voir chaque image : ça saute.'));
    x = pris([2, 6, 24], h);
    d.push(choix({ t: 'Film mystère ! Il passe à combien d\'*images par seconde* ?', sujet: { lecteur: { f: pris(['oiseau', 'marche'], h), duree: 1, ips: x } }, options: [2, 6, 24].map(function (c) { return { txt: String(c), nom: c + ' images par seconde' }; }), bon: [2, 6, 24].indexOf(x),
      mot: 'Bien vu : ' + x + ' images par seconde.', aide: 'Très saccadé : 2. Un peu saccadé : 6. Tout fluide : 24.' }));
    s = pris([2, 3, 5], h); bon = 12 * s;
    d.push(qcm('Un dessin animé à *12 images par seconde* dure *' + s + ' secondes*. Combien de dessins faut-il ?', String(bon), [String(12 + s), String(bon + 12), '12'], h, { img: 'app:pile' },
      'Oui ! 12 dessins pour chaque seconde : ' + s + ' fois 12 font ' + bon + '.', 'Il faut 12 dessins pour chaque seconde. Additionne : ' + new Array(s + 1).join(' + 12').slice(3) + '.'));
    d.push(h() < 0.5
      ? qcm('Pourquoi voit-on un *mouvement* alors que ce sont des images fixes ?', 'Les images passent si vite que le cerveau les relie', ['Le papier bouge tout seul', 'Les dessins sont vivants'], h, { img: 'app:oeil' }, 'Oui ! À partir de 12 images par seconde environ, le cerveau relie les images et voit un mouvement.', 'Non. Pense à la vitesse des images.')
      : qcm('Au cinéma, combien d\'images passent *chaque seconde* ?', '24', ['2', '100'], h, { img: 'app:oeil' }, 'Oui, 24 ! Elles passent si vite que le cerveau les relie et voit un mouvement.', 'Rappelle-toi la cadence la plus fluide.'));
    return d;
  };
  function marque(o) { o.type = 'marque'; return o; }
  GEN.cles = function (h) {
    function clesDef(f, n, bon, t) { return marque({ t: t, cases: cles(f, n), pistes: [{ id: 'cle', nom: 'Pose clé', bon: bon }], film: { cles: cles(f, n), ips: 6 }, aide: 'Les poses clés sont les moments les plus importants du geste.', mot: 'Oui ! L\'animateur dessine d\'abord les poses clés, puis les intervalles entre elles.' }); }
    function inter() {
      var f = fs.pop(), a = f + '@200', b = f + '@600';
      var d = imgs('Voici deux *poses clés*. Quel *intervalle* se place juste au milieu ?', f + '@400', [f + '@800', f + '@0'], h, { bande: [a, null, b] }, 'Oui ! L\'intervalle est à mi-chemin entre les deux poses clés.', 'L\'intervalle doit être entre les deux poses : ni avant, ni après.');
      d.film = { cles: [a, f + '@400', b], ips: 3 };
      return d;
    }
    var fs = melange(['soleil', 'gonfle', 'escargot', 'lune', 'fleur'], h), f3 = pris(['fusee', 'gonfle', 'soleil'], h);
    return [
      clesDef('salut', 5, [0, 4], 'Grigri lève le bras. Touche les *2 poses clés* : le début et la fin du geste.'),
      inter(),
      clesDef('saut', 7, [0, 3, 6], 'Voici le saut de Grigri. Touche les *3 poses clés* : le départ, le point le plus haut et l\'arrivée.'),
      inter(),
      clesDef(f3, 6, [0, 5], 'Regarde : ' + FILMS[f3].nom + '. Touche les *2 poses clés*, puis vérifie. Les autres images sont des intervalles.')
    ];
  };
  GEN.marche = function (h) {
    var m = cles('marche', 4), f2 = pris(['roue', 'oiseau'], h), c2 = cles(f2, 4), co = cles('corde', 4), d = [], op, ordre;
    d.push(suite({ t: 'Voici les 4 dessins d\'un *cycle de marche*. Remets-les dans l\'ordre : le pied clair devant, les jambes se croisent, le pied foncé devant, les jambes se croisent.', attendu: m, fixes: [0], palette: derange(m.slice(1), h), film: { cles: cles('marche', 8), ips: 8 },
      aide: 'Regarde la couleur du pied qui est devant, et celui qui se lève.', mot: 'Oui ! Avec ces quelques dessins passés en boucle, Grigri marche sans s\'arrêter.' }));
    op = melange([c2[0], c2[2], c2[3]], h);
    d.push(choix({ t: 'Un cycle doit *boucler*. Après la dernière image, laquelle revient ?', sujet: { bande: c2.concat([null]), boucle: true }, options: op.map(function (x) { return { img: x }; }), bon: op.indexOf(c2[0]), film: { cles: cles(f2, 8), ips: 8 },
      mot: 'Oui ! La boucle repart de la première image.', aide: 'Dans une boucle, après la fin, on recommence au début.' }));
    ordre = h() < 0.5;
    d.push(choix({ t: 'Deux films de marche. Lequel *boucle bien*, sans à-coup ?', sujet: null, options: [{ film: { cles: ordre ? cles('marche', 8) : cles('marche', 8).slice(0, 5), ips: 8 }, nom: 'Le film A' }, { film: { cles: ordre ? cles('marche', 8).slice(0, 5) : cles('marche', 8), ips: 8 }, nom: 'Le film B' }], bon: ordre ? 0 : 1,
      mot: 'Oui ! Dans l\'autre film, il manque des dessins : la marche saute quand la boucle recommence.', aide: 'Regarde bien le moment où le film recommence.' }));
    d.push(suite({ t: 'Grigri saute à la corde. Remets les 4 dessins du *cycle* dans l\'ordre : la corde passe en haut, devant, sous les pieds, puis derrière.', attendu: co, fixes: [0], palette: derange(co.slice(1), h), film: { cles: cles('corde', 8), ips: 8 },
      aide: 'La corde tourne : en haut, devant Grigri, sous ses pieds, derrière lui.', mot: 'Bravo ! La corde tourne en boucle.' }));
    d.push(qcm('Grigri doit marcher pendant *tout le film*. Combien de fois dessine-t-on son cycle de marche ?', 'Une seule fois : on le passe en boucle', ['Cent fois', 'Une fois pour chaque pas'], h, { lecteur: { cles: cles('marche', 8), ips: 8 } },
      'Oui ! C\'est l\'astuce des animateurs : un seul cycle, rejoué en boucle.', 'Pense à la boucle : les mêmes dessins peuvent resservir.'));
    return d;
  };
  var FORMES = ['ronde', 'etiree', 'ecrasee'], MOMENTS = { haut: { v: 0, t: '*tout en haut* de son rebond', mot: 'Tout en haut, la balle ralentit et reprend sa forme ronde.' }, chute: { v: 1, t: 'pendant qu\'elle *tombe très vite*', mot: 'Quand elle va vite, on étire la balle dans le sens du mouvement.' }, sol: { v: 2, t: 'quand elle *touche le sol*', mot: 'Au sol, la balle s\'écrase, puis elle repart.' } };
  GEN.balle = function (h) {
    var ms = melange(['haut', 'chute'], h), d = [];
    function forme(m) { var M = MOMENTS[m]; return imgs('Quelle forme dessine-t-on pour la balle ' + M.t + ' ?', 'balle:' + FORMES[M.v], FORMES.filter(function (x, i) { return i !== M.v; }).map(function (x) { return 'balle:' + x; }), h, { img: 'moment:' + m }, 'Oui ! ' + M.mot, 'Pas cette forme. Pense à une vraie balle en caoutchouc.'); }
    d.push(forme('sol'));
    d.push(forme(ms[0]));
    d.push(qcm('Où la balle va-t-elle *le plus lentement* ?', 'Tout en haut du rebond', ['Juste avant de toucher le sol', 'Au milieu de la chute'], h, { lecteur: { f: 'bond:012', duree: 1, ips: 24 } }, 'Oui ! En haut, elle ralentit, s\'arrête un instant, puis retombe de plus en plus vite.', 'Regarde le film : où la balle semble-t-elle flotter ?'));
    d.push(imgs('On a dessiné toutes les positions de la balle. Quelle image montre un *vrai rebond* ?', 'chrono:juste', ['chrono:egal', 'chrono:envers'], h, null, 'Oui ! En haut la balle ralentit : les dessins sont serrés. Près du sol elle va vite : ils sont écartés.', 'En haut, la balle ralentit : les dessins doivent être serrés.'));
    d.push({ type: 'regle', t: 'À toi ! Choisis la forme de la balle *en haut*, *pendant la chute* et *au sol*, puis vérifie.', reglages: ['En haut', 'En chute', 'Au sol'].map(function (n) { return { nom: n, options: FORMES.map(function (f, i) { return { img: 'balle:' + f, nom: ['Ronde', 'Étirée', 'Écrasée'][i] }; }) }; }),
      bon: [0, 1, 2], depart: pris([[1, 2, 0], [2, 0, 1], [0, 0, 0], [2, 2, 2]], h), apercu: { prefixe: 'bond', sep: '', n: 24, ips: 24 }, aide: 'Ronde en haut, étirée quand elle va vite, écrasée au sol.', mot: 'Bravo ! Écraser et étirer : la balle a l\'air vivante et élastique.' });
    return d;
  };
  GEN.zoo = function (h) {
    // jamais l'image « miroir » du cycle (6 - trou) : l'aile qui remonte ressemble trop à l'aile qui descend
    var d = [], f = pris(['oiseau', 'roue'], h), n = pris([8, 10, 12], h);
    function bande(film) {
      var a = cles(film, 6), trou = 1 + Math.floor(h() * 5), b = a.slice(); b[trou] = null;
      var x = imgs('Voici la bande d\'images d\'un zootrope. Il en manque une : laquelle ?', a[trou], [a[(trou + 3) % 6], a[(trou + 2) % 6 === (6 - trou) % 6 ? (trou + 4) % 6 : (trou + 2) % 6]], h, { bande: b, boucle: true }, 'Oui ! Quand le tambour tourne, les images s\'enchaînent et la boucle est parfaite.', 'Regarde l\'image juste avant et l\'image juste après.');
      x.film = { cles: cles(film, 12), ips: 12 };
      return x;
    }
    d.push(bande(f));
    d.push(qcm('Voici un *zootrope*. Par où regarde-t-on pour voir les images s\'animer ?', 'Par les fentes du tambour', ['Par-dessus le tambour', 'Par en dessous'], h, { img: 'app:zootrope' }, 'Oui ! Chaque fente laisse voir une image un court instant : l\'œil les enchaîne.', 'Regarde les petites ouvertures sur le côté du tambour.'));
    d.push(bande('marche'));
    d.push(qcm('Voici un *praxinoscope*. Qu\'est-ce qui remplace les fentes ?', 'Des petits miroirs au centre', ['Une loupe', 'Une lampe de poche'], h, { img: 'app:praxi' }, 'Oui ! Les miroirs renvoient les images une par une : c\'est plus lumineux qu\'avec les fentes.', 'Regarde au centre du tambour : qu\'est-ce qui brille ?'));
    d.push(h() < 0.5
      ? qcm('Ce zootrope a *' + n + ' fentes*. Combien d\'images faut-il sur la bande ?', String(n), [String(n / 2), String(n * 2)], h, { img: 'app:zootrope' }, 'Oui ! Une image pour chaque fente.', 'Il faut une image en face de chaque fente.')
      : qcm('On fait tourner le tambour *dans l\'autre sens*. Que fait Grigri ?', 'Il marche à reculons', ['Il marche plus vite', 'Il s\'arrête'], h, { lecteur: { cles: cles('marche', 12).reverse(), ips: 12 } }, 'Oui ! Les images passent dans l\'ordre inverse : le film est à l\'envers.', 'Regarde bien ses pieds et le sol.'));
    return d;
  };
  var COUCHES = ['loin', 'milieu', 'pres'], NOMS_COUCHES = ['Les montagnes', 'Les collines', 'Les arbres'];
  GEN.decor = function (h) {
    var d = [], a = COUCHES.map(function (c) { return 'couche:' + c; }), film = { f: 'defile:012', duree: 4, ips: 12 }, ordre = melange(['lent', 'vite'], h);
    d.push(suite({ t: 'Un décor est fait de plusieurs plans. Range-les du plus *lointain* au plus *proche*.', attendu: a, fixes: [], palette: derange(a, h), film: { cles: clesDe(film), ips: 12 }, aide: 'Les montagnes sont tout au fond. Les arbres sont juste devant nous.', mot: 'Oui ! Montagnes au fond, collines au milieu, arbres devant.' }));
    ordre.forEach(function (q) {
      var x = imgs(q === 'lent' ? 'Regarde le décor défiler. Quel plan bouge *le plus lentement* ?' : 'Et quel plan défile *le plus vite* ?', q === 'lent' ? a[0] : a[2], q === 'lent' ? [a[1], a[2]] : [a[0], a[1]], h, { lecteur: film },
        q === 'lent' ? 'Oui ! Ce qui est loin semble bouger lentement.' : 'Oui ! Ce qui est tout près file très vite.', 'Regarde encore : compare les montagnes et les arbres.');
      d.push(x);
    });
    d.push(qcm('Grigri marche *vers la droite*. Dans quel sens le décor doit-il défiler ?', 'Vers la gauche', ['Vers la droite', 'Vers le haut'], h, { lecteur: film }, 'Oui ! Le décor part vers l\'arrière : on croit que Grigri avance.', 'Quand tu avances en voiture, de quel côté partent les arbres ?'));
    d.push({ type: 'regle', t: 'À toi de régler *la parallaxe* : donne la bonne vitesse à chaque plan, puis vérifie.', reglages: NOMS_COUCHES.map(function (n) { return { nom: n, options: [{ img: 'ic:tortue', nom: 'Lentement' }, { img: 'ic:grigri', nom: 'Moyennement' }, { img: 'ic:lapin', nom: 'Vite' }] }; }),
      bon: [0, 1, 2], depart: pris([[2, 1, 0], [1, 1, 1], [2, 0, 1], [0, 0, 0]], h), apercu: { prefixe: 'defile', sep: '', n: 48, ips: 12 }, aide: 'Plus un plan est loin, plus il défile lentement.', mot: 'Bravo ! C\'est la parallaxe : elle donne de la profondeur au décor.' });
    return d;
  };
  GEN.scenar = function (h) {
    var hs = melange(['pique', 'volant'], h), cs = melange(['gros', 'large', 'moyen'], h), d = [];
    function histoire(id) { var H = HISTOIRES[id], a = [0, 1, 2, 3].map(function (k) { return 'plan:' + id + ':' + k; }); return suite({ t: H.t, attendu: a, fixes: [0], palette: derange(a.slice(1), h), film: { cles: a, ips: 1 }, aide: H.aide, mot: 'Oui ! Un scénarimage, c\'est le film dessiné plan par plan, avant de l\'animer.' }); }
    function cadre(c, sc) { return imgs('Trois façons de filmer la même scène. Touche ' + CADRES[c].un + '.', 'cadre:' + sc + ':' + c, Object.keys(CADRES).filter(function (x) { return x !== c; }).map(function (x) { return 'cadre:' + sc + ':' + x; }), h, null,
      c === 'gros' ? 'Oui ! En gros plan, on est tout près : on voit bien le visage.' : c === 'large' ? 'Oui ! Le plan large montre tout le décor.' : 'Oui ! Le plan moyen montre le personnage en entier.',
      'Gros plan : tout près du visage. Plan large : tout le décor. Plan moyen : le personnage en entier.'); }
    d.push(histoire(hs[0]));
    d.push(cadre(cs[0], 'pre'));
    d.push(histoire(hs[1]));
    d.push(cadre(cs[1], 'plage'));
    d.push(h() < 0.5
      ? imgs('Grigri a une grosse surprise. Quel plan montre le mieux *ce qu\'il ressent* ?', 'cadre:nuit:gros', ['cadre:nuit:large', 'cadre:nuit:moyen'], h, null, 'Oui ! Le gros plan montre les émotions sur le visage.', 'Pour voir une émotion, il faut voir le visage de près.')
      : imgs('Au début du film, on veut montrer *où se passe l\'histoire*. Quel plan choisir ?', 'cadre:nuit:large', ['cadre:nuit:gros', 'cadre:nuit:moyen'], h, null, 'Oui ! Le plan large présente tout le décor.', 'Pour montrer le lieu, il faut voir tout le paysage.'));
    return d;
  };
  GEN.synchro = function (h) {
    var d = [], motif, bat, k;
    function piste(t, cs, pistes, mot, aide) { return marque({ t: t, cases: cs, pistes: pistes, ips: 4, synchro: true, film: { cles: cs, ips: 4 }, mot: mot, aide: aide }); }
    d.push(piste('Le ballon rebondit. Place un *boing* sous chaque image où il touche le sol, puis écoute.', cles('rebond', 9).slice(0, 8), [{ id: 'boing', nom: 'Boing', bon: [2, 6] }], 'Oui ! Le bruit tombe pile sur l\'image : c\'est la synchronisation.', 'Le boing doit sonner exactement quand le ballon est écrasé au sol.'));
    d.push(piste('Grigri marche. Place un *bruit de pas* sous chaque image où un pied se pose loin devant.', cles('marche', 8), [{ id: 'pas', nom: 'Pas', bon: [0, 4] }], 'Oui ! Un pas pour le pied clair, un pas pour le pied foncé.', 'Cherche les deux images où les jambes sont le plus écartées.'));
    d.push(piste('Grigri plante un clou. Place un *toc* sous chaque image où le marteau frappe le clou.', cles('marteau', 4).concat(cles('marteau', 4)), [{ id: 'toc', nom: 'Toc', bon: [3, 7] }], 'Oui ! Sans le bon moment, le bruit semble faux.', 'Cherche les images où le marteau touche le clou.'));
    d.push(piste('La *musique* doit démarrer juste quand le rideau commence à s\'ouvrir. Place-la sous la bonne image.', cles('rideau', 8), [{ id: 'musique', nom: 'Musique', bon: [3] }], 'Oui ! La musique part avec le rideau.', 'Cherche la première image où le rideau s\'écarte. Une seule note suffit.'));
    do { motif = []; for (k = 0; k < 8; k++) motif.push(pris(['B', 'C', 'R', 'R'], h)); } while (motif.indexOf('B') < 0 || motif.indexOf('C') < 0 || motif.filter(function (x) { return x === 'R'; }).length < 3);
    bat = motif.map(function (m) { return 'bat:' + m; });
    d.push(piste('Deux pistes ! Place un *boum* quand Grigri tape le tambour et un *tchi* quand il tape la cymbale.', bat, [
      { id: 'boum', nom: 'Boum', bon: motif.map(function (m, i) { return m === 'B' ? i : -1; }).filter(function (i) { return i >= 0; }) },
      { id: 'tchi', nom: 'Tchi', bon: motif.map(function (m, i) { return m === 'C' ? i : -1; }).filter(function (i) { return i >= 0; }) }], 'Bravo ! Image, bruitages, musique : tout est calé sur la ligne de temps.', 'Le tambour est rouge, en bas. La cymbale est jaune, en haut.'));
    return d;
  };
  GEN.libre = function () {
    return [{ type: 'studio', t: 'Voici ta *table lumineuse*. Dessine une image, ajoute la suivante en changeant un petit peu, puis regarde ton film !' }];
  };

  function defis(age, id, graine) {
    var h = alea(((+graine || 1) * 7919 + grain(id) + age) >>> 0);
    return GEN[id](h, age);
  }

  /* ───────── les règles ───────── */
  function init(d) {
    switch (d.type) {
      case 'suite': return { cases: d.attendu.map(function (k, i) { return d.fixes.indexOf(i) >= 0 ? 'F' : -1; }) };
      case 'choix': case 'cine': return { c: -1 };
      case 'regle': return { v: d.depart.slice() };
      case 'marque': return { m: d.pistes.map(function () { return d.cases.map(function () { return false; }); }), p: 0 };
      case 'place': return { v: d.depart.slice(), p: 0 };             // p : laquelle des images libres on déplace
      default: return { n: 0 };
    }
  }
  function juge(d, S) {
    var mal = [], vide = 0, i, p, manque = 0;
    switch (d.type) {
      case 'suite':
        for (i = 0; i < d.attendu.length; i++) { if (S.cases[i] === 'F') continue; if (S.cases[i] < 0) vide++; else if (d.palette[S.cases[i]] !== d.attendu[i]) mal.push(i); }
        if (vide) return { ok: false, aide: 'Il reste ' + (vide > 1 ? 'des cases vides' : 'une case vide') + '. Pose toutes les images.', mal: mal, vide: vide };
        return mal.length ? { ok: false, aide: d.aide, mal: mal } : { ok: true, mot: d.mot };
      case 'choix':
        if (S.c < 0) return { ok: false, aide: 'Choisis d\'abord une réponse.', vide: 1 };
        return S.c === d.bon ? { ok: true, mot: d.mot } : { ok: false, aide: d.aides ? d.aides[S.c] : d.aide, mal: [S.c] };
      case 'cine':
        return d.etape !== 'projection' && S.c < 0 ? { ok: false, aide: 'Touche une image pour choisir.', vide: 1 } : { ok: true, mot: '' };
      case 'regle':
        if ((d.aussi || []).some(function (v) { return egal(v, S.v); })) return { ok: true, mot: d.mot };
        for (i = 0; i < d.bon.length; i++) if (S.v[i] !== d.bon[i]) mal.push(i);
        return mal.length ? { ok: false, aide: d.aide, mal: mal } : { ok: true, mot: d.mot };
      case 'marque':
        for (p = 0; p < d.pistes.length; p++) for (i = 0; i < d.cases.length; i++) { var veut = d.pistes[p].bon.indexOf(i) >= 0; if (S.m[p][i] && !veut) mal.push([p, i]); if (!S.m[p][i] && veut) manque++; }
        if (!mal.length && !manque) return { ok: true, mot: d.mot };
        return { ok: false, aide: mal.length ? d.aide : 'C\'est un bon début, mais il en manque ' + (manque > 1 ? manque : 'une') + '. ' + d.aide, mal: mal, manque: manque };
      case 'place':
        d.libres.forEach(function (k) { if (S.v[k] !== d.bon[k]) mal.push(k); });
        return mal.length ? { ok: false, aide: d.aide, mal: mal } : { ok: true, mot: d.mot };
      default: return { ok: true, mot: '' };
    }
  }
  function resoudre(d) {
    var S = init(d), pris = {};
    switch (d.type) {
      case 'suite': S.cases = S.cases.map(function (c, i) { if (c === 'F') return c; for (var j = 0; j < d.palette.length; j++) if (!pris[j] && d.palette[j] === d.attendu[i]) { pris[j] = 1; return j; } return -1; }); break;
      case 'choix': S.c = d.bon; break;
      case 'cine': S.c = 0; break;
      case 'regle': case 'place': S.v = d.bon.slice(); break;
      case 'marque': S.m = d.pistes.map(function (P) { return d.cases.map(function (c, i) { return P.bon.indexOf(i) >= 0; }); }); break;
    }
    return S;
  }
  function faux(d) {
    var r = [], B = resoudre(d), i, j, c;
    function copie() { return JSON.parse(JSON.stringify(B)); }
    switch (d.type) {
      case 'suite':
        r.push(init(d));
        for (i = 0; i < B.cases.length; i++) {
          if (B.cases[i] === 'F') continue;
          c = copie(); c.cases[i] = -1; r.push(c);
          for (j = 0; j < d.palette.length; j++) if (d.palette[j] !== d.attendu[i]) { c = copie(); var ou = c.cases.indexOf(j); if (ou >= 0) c.cases[ou] = c.cases[i]; c.cases[i] = j; r.push(c); }
        }
        break;
      case 'choix': r.push(init(d)); d.options.forEach(function (o, k) { if (k !== d.bon) r.push({ c: k }); }); break;
      case 'cine': if (d.etape !== 'projection') r.push(init(d)); break;
      case 'regle': d.reglages.forEach(function (R, k) { R.options.forEach(function (o, v) { if (v !== d.bon[k]) { c = copie(); c.v[k] = v; if (!juge(d, c).ok) r.push(c); } }); }); r.push({ v: d.depart.slice() }); break;
      case 'place': r.push(init(d)); d.libres.forEach(function (k) { [-1, 1].forEach(function (s) { c = copie(); c.v[k] += s; if (c.v[k] >= 0 && c.v[k] <= d.max) r.push(c); }); }); break;
      case 'marque': r.push(init(d)); d.pistes.forEach(function (P, p) { d.cases.forEach(function (x, k) { c = copie(); c.m[p][k] = !c.m[p][k]; r.push(c); }); }); break;
    }
    return r;
  }

  /* ───────── textes ───────── */
  function html(t) { return String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/\*([^*]+)\*/g, '<em>$1</em>').replace(/ ([!?:;])/g, '\u00a0$1'); }
  function voix(t) { return String(t).replace(/\*/g, '').replace(/\u00a0/g, ' '); }

  var Studio = { ACT: ACT, GEN: GEN, OUTILS: { suite: suite, choix: choix, marque: marque, qcm: qcm, imgs: imgs, pris: pris, derange: derange }, quadrille: quadrille, mobiles: mobiles, FILMS: FILMS, SONS: SONS, EMOTIONS: EMOTIONS, SOURCILS: SOURCILS, BOUCHES: BOUCHES, POSES: POSES, THAUMAS: THAUMAS, HISTOIRES: HISTOIRES, CADRES: CADRES, FORMES: FORMES, COUCHES: COUCHES, IPS4: IPS4,
    alea: alea, melange: melange, cles: cles, clesDe: clesDe, defis: defis, init: init, juge: juge, resoudre: resoudre, faux: faux, html: html, voix: voix,
    MAX_IMAGES: 12, MAX_FILMS: 6 };
  if (typeof module !== 'undefined' && module.exports) module.exports = Studio; else racine.Studio = Studio;
})(typeof window !== 'undefined' ? window : this);
