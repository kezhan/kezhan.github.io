// La carte au trésor : les dix grandes îles (palier 9, pour les joueurs de 9 à 12 ans). Les missions et leurs fabriques de cartes ;
// l'affichage est dans grands-jeu.js. Lu aussi par node verifier.js, qui refait chaque calcul de son côté.
(function (racine) {
  'use strict';
  var node = typeof module !== 'undefined' && module.exports;
  var D = node ? require('./donnees.js') : racine.TRESOR_DONNEES, C = node ? require('./cartes.js') : racine.TRESOR_CARTES, FAB = C.FAB;
  var V8 = [[0, -1], [1, -1], [1, 0], [1, 1], [0, 1], [-1, 1], [-1, 0], [-1, -1]];   // un cran = un huitième de tour, en partant du nord, vers la droite
  var NOMS8 = ['le nord', 'le nord-est', 'l’est', 'le sud-est', 'le sud', 'le sud-ouest', 'l’ouest', 'le nord-ouest'];
  var LETTRES = 'ABCDE';

  function fr(n) { return String(n).replace('.', ',').replace(/\B(?=(\d{3})+(?!\d))/g, '\u202f'); }
  function rond(n) { return Math.round(n * 100) / 100; }
  function loin(a, b) { return Math.sqrt((a[0] - b[0]) * (a[0] - b[0]) + (a[1] - b[1]) * (a[1] - b[1])); }
  function dedans(p, w, h) { return p[0] >= 0 && p[1] >= 0 && p[0] < w && p[1] < h; }
  // des centimètres vers la façon de dire : 25 000 cm → 250 m ; 350 000 cm → 3,5 km
  function longueur(cm) { return cm >= 100000 ? fr(rond(cm / 100000)) + ' km' : fr(rond(cm / 100)) + ' m'; }
  // les réponses : la bonne d'abord, puis des erreurs qui ont chacune leur explication ; on garde les premières valeurs différentes
  function choisir(r, bonne, fausses, combien) {
    var vus = {}, t = []; vus[bonne] = 1;
    fausses.forEach(function (f) { if (t.length < combien - 1 && !vus[f.t]) { vus[f.t] = 1; t.push(f); } });
    t = r.melange([{ t: bonne, ok: 1 }].concat(t));
    return { choix: t.map(function (x) { return { t: x.t, aide: x.aide || '' }; }), reponse: t.findIndex(function (x) { return x.ok; }) };
  }
  function avec(o, p) { Object.keys(p).forEach(function (k) { o[k] = p[k]; }); return o; }

  // ---------- les huit vents, puis le cap en degrés : une ou plusieurs lignes droites ----------
  function parcours(depart, jambes) { var c = [depart.slice()], p = depart; jambes.forEach(function (j) { for (var k = 0; k < j.n; k++) { p = [p[0] + V8[j.d][0], p[1] + V8[j.d][1]]; c.push(p); } }); return c; }
  FAB.vents = function (d, r) {
    var t, i, dep, js, ch, v, pas = d.quart ? 2 : 1, bon;
    for (t = 0; t < 6000; t++) {
      dep = [r.n(d.w), r.n(d.h)]; js = [];
      for (i = 0; i < d.jambes; i++) {
        do v = r.n(8 / pas) * pas; while (i && (v - js[i - 1].d + 8) % 4 === 0);   // ni tout droit, ni demi-tour
        js.push({ d: v, n: r.entre(d.jambes === 1 ? 2 : 1, d.max) });
      }
      ch = parcours(dep, js); v = {};
      bon = ch.every(function (c) { if (!dedans(c, d.w, d.h) || v[c]) return false; v[c] = 1; return true; }) && (d.quart || js.some(function (j) { return j.d % 2; })) && js.some(function (j) { return j.n > 1; });
      if (bon) break;
    }
    v = {}; v[C.cle(dep)] = 1; v[C.cle(ch[ch.length - 1])] = 1;
    return { depart: dep, legs: js, chemin: ch, arrivee: ch[ch.length - 1], syms: C.poser(r, d.w, d.h, r.melange(C.SYMS).slice(0, 4), v) };
  };
  FAB.cap = function (d, r) {
    var t, v, n, dep, ch, vrai, aller, f, s;
    for (t = 0; t < 4000; t++) { v = r.n(8); n = r.entre(2, 3); dep = [r.n(d.w), r.n(d.h)]; ch = parcours(dep, [{ d: v, n: n }]); if (v && dedans(ch[n], d.w, d.h)) break; }
    aller = v * 45; vrai = d.retour ? (aller + 180) % 360 : aller; s = Math.round(vrai / 45);
    f = [];
    if (d.retour) f.push({ t: aller + '°', aide: 'Ça, c’est le cap de l’aller. Pour revenir, on fait demi-tour : 180° de plus ou de moins.' });
    else f.push({ t: (vrai + 180) % 360 + '°', aide: 'Ça, c’est le sens inverse. Pars du départ de Lison et regarde vers la croix.' });
    f.push({ t: (360 - vrai) % 360 + '°', aide: 'Attention au sens : les degrés tournent vers la droite, comme les aiguilles d’une montre. L’est est à 90°, l’ouest à 270°.' });
    [90, 270, 45].forEach(function (k) { f.push({ t: (vrai + k) % 360 + '°', aide: 'Pars du nord, à 0°, et tourne vers la droite : 90° à chaque quart de tour, 45° à chaque demi-quart.' }); });
    v = {}; ch.forEach(function (c) { v[C.cle(c)] = 1; });
    return avec({ depart: dep, d: Math.round(aller / 45), n: n, chemin: ch, arrivee: ch[n], syms: C.poser(r, d.w, d.h, r.melange(C.SYMS).slice(0, 4), v),
      pourquoi: (d.retour ? 'L’aller est à ' + aller + '°. Demi-tour : ' + (aller < 180 ? aller + ' + 180 = ' : aller + ' − 180 = ') + vrai + '°.' : 'La croix est vers ' + NOMS8[s] + ' : c’est le cap ' + vrai + '°.') }, choisir(r, vrai + '°', f, 4));
  };

  // ---------- la règle et l'échelle ----------
  var FRACTIONS = { grandes: [100000, 200000, 300000], fines: [10000, 25000, 50000], toutes: [10000, 25000, 50000, 100000, 500000, 1000000] };
  FAB.regle = function (d, r) {
    var t, n, u, x, S = r.melange(C.SYMS), o = { a: S[0], b: S[1] }, R, bonne, f, N;
    if (d.mode === 'detail') {
      t = r.melange(FRACTIONS.toutes).slice(0, 3); N = Math.min.apply(null, t);
      return avec({ denos: t.slice(), pourquoi: 'Sur la carte au 1/' + fr(N) + ', 1 cm représente seulement ' + longueur(N) + ' : tout y est dessiné plus grand.' }, choisir(r, '1/' + fr(N), t.filter(function (k) { return k !== N; }).map(function (k) {
        return { t: '1/' + fr(k), aide: 'Au 1/' + fr(k) + ', 1 cm représente ' + longueur(k) + '. Cherche la carte où 1 cm représente la plus petite distance.' }; }), 3));
    }
    for (t = 0; t < 500; t++) {
      n = r.entre(3, 8); x = d.decale ? r.entre(1, 3) : 0; f = [];
      if (d.mode === 'fraction') {
        N = r.un(FRACTIONS[d.jeu]); R = n * N; bonne = longueur(R);
        var pas = N >= 100000 ? '1/' + fr(N) + ' : 1 cm représente ' + fr(N) + ' cm, donc ' + longueur(N) + '.' : fr(N) + ' cm, c’est ' + longueur(N) + ' : pour passer des centimètres aux mètres, on divise par 100.';
        f = [{ t: longueur(R * 10), aide: 'C’est dix fois trop. ' + pas }, { t: longueur(R / 10), aide: 'C’est dix fois trop peu. ' + pas }, { t: longueur(R + N), aide: 'Relis la règle : il y a ' + n + ' cm entre les deux.' }];
        o.pourquoi = n + ' × ' + longueur(N) + ' = ' + bonne + '.'; o.deno = N;
      } else if (d.mode === 'carte') {
        u = r.un([2, 4, 5, 10]); R = n * u; bonne = n + ' cm';
        f = [{ t: R - u + ' cm', aide: 'On ne soustrait pas. Cherche combien de fois ' + u + ' km il y a dans ' + R + ' km.' }, { t: R * u + ' cm', aide: 'Cette carte serait immense ! Ici, on divise : combien de fois ' + u + ' km dans ' + R + ' km ?' }, { t: n + 1 + ' cm', aide: 'Vérifie : ' + (n + 1) + ' cm représentent ' + (n + 1) * u + ' km. C’est un peu trop.' }];
        o.pourquoi = R + ' ÷ ' + u + ' = ' + n + ' : il faut ' + n + ' cm.'; o.km = R;
      } else {
        u = r.un([2, 3, 4, 5, 10]); R = n * u; bonne = R + ' km';
        if (d.decale) f.push({ t: (x + n) * u + ' km', aide: 'Le premier lieu n’est pas à 0 sur la règle : de ' + x + ' à ' + (x + n) + ', il y a ' + n + ' cm.' });
        f.push({ t: n + ' km', aide: n + ', c’est la longueur sur la carte, en centimètres. En vrai, chaque centimètre représente ' + u + ' km.' }, { t: n + u + ' km', aide: 'On n’ajoute pas : chacun des ' + n + ' cm représente ' + u + ' km. On multiplie.' }, { t: (n + 1) * u + ' km', aide: 'Relis la règle : il y a ' + n + ' cm entre les deux.' });
        o.pourquoi = n + ' cm de ' + u + ' km : ' + n + ' × ' + u + ' = ' + R + ' km.';
      }
      N = {}; N[bonne] = 1; f.forEach(function (y) { N[y.t] = 1; });
      if (Object.keys(N).length >= 4) break;
    }
    return avec(avec(o, { cm: n, zero: x, unite: u || 0 }), choisir(r, bonne, f, 4));
  };

  // ---------- les cercles : tous les points à la même distance d'un lieu ----------
  FAB.cercles = function (d, r) {
    var W = 9, H = 6, nb = d.mode === 'trois' ? 3 : 2, t, k, S, L, a, pts, p, noms = r.melange(C.SYMS).slice(0, nb), ordre, bord = 0.6;
    function sur(c, ray) { var g = r() * 2 * Math.PI; return [rond(c[0] + ray * Math.cos(g)), rond(c[1] + ray * Math.sin(g))]; }
    function ok(q) { return q[0] >= bord && q[1] >= bord && q[0] <= W - bord && q[1] <= H - bord; }
    function libre(q, tous, e) { return ok(q) && tous.every(function (z) { return loin(z, q) >= e; }); }
    function hasard() { return [rond(bord + r() * (W - 2 * bord)), rond(bord + r() * (H - 2 * bord))]; }
    function ecart(q, i) { return loin(q, L[i].p) - L[i].r; }
    for (t = 0; t < 60000; t++) {
      L = []; pts = null;
      if (d.mode === 'moins') {   // à moins de… du premier, à plus de… du second
        for (k = 0; k < 2; k++) L.push({ s: noms[k], p: hasard(), r: r.entre(2, 3) });
        a = loin(L[0].p, L[1].p); if (a < 1.6 || a > L[0].r + L[1].r - 0.6) continue;
        pts = [];
        [[-1, 1], [-1, -1], [1, 1], [1, -1]].every(function (g) {
          for (k = 0; k < 40; k++) { p = hasard(); if (ecart(p, 0) * g[0] >= 0.4 && ecart(p, 1) * g[1] >= 0.4 && libre(p, pts, 1.1) && L.every(function (l) { return loin(l.p, p) >= 1.1; })) { pts.push(p); return true; } }
          return false;
        });
        if (pts.length === 4) break; pts = null; continue;
      }
      S = hasard();
      for (k = 0; k < nb; k++) { a = r.entre(2, 4); p = sur(S, a); if (!libre(p, L.map(function (l) { return l.p; }), 1.8)) break; L.push({ s: noms[k], p: p, r: a }); }
      if (L.length < nb) continue;
      pts = [S];
      if (nb === 3) {   // l'autre croisement des deux premiers cercles : seul le troisième lieu départage
        a = L[0].p; p = L[1].p; k = loin(a, p);
        var ux = (p[0] - a[0]) / k, uy = (p[1] - a[1]) / k, m = (S[0] - a[0]) * ux + (S[1] - a[1]) * uy;
        p = [rond(2 * (a[0] + m * ux) - S[0]), rond(2 * (a[1] + m * uy) - S[1])];
        if (!libre(p, pts, 1.2) || Math.abs(ecart(p, 2)) < 0.6 || L.some(function (l) { return loin(l.p, p) < 1.1; })) continue; pts.push(p);
      }
      [0, 1].forEach(function (i) {   // un point sur un seul des deux cercles
        for (k = 0; k < 40; k++) { p = sur(L[i].p, L[i].r); if (Math.abs(ecart(p, 1 - i)) >= 0.6 && (nb < 3 || Math.abs(ecart(p, 2)) >= 0.6) && libre(p, pts, 1.1) && L.every(function (l) { return loin(l.p, p) >= 1.1; })) { pts.push(p); return; } }
      });
      if (nb === 2) for (k = 0; k < 40; k++) { p = hasard(); if (Math.abs(ecart(p, 0)) >= 0.6 && Math.abs(ecart(p, 1)) >= 0.6 && libre(p, pts, 1.1) && L.every(function (l) { return loin(l.p, p) >= 1.1; })) { pts.push(p); break; } }
      if (pts.length === 4) break; pts = null;
    }
    ordre = r.melange([0, 1, 2, 3]);
    return { W: W, H: H, lieux: L, points: ordre.map(function (i) { return pts[i]; }), reponse: ordre.indexOf(0), fautifs: ordre.map(function (i) {   // pour chaque point, le premier lieu dont l'indice est faux
      for (var j = 0; j < L.length; j++) if (d.mode === 'moins' ? ecart(pts[i], j) * (j ? 1 : -1) < 0 : Math.abs(ecart(pts[i], j)) > 0.1) return j;
      return -1; }) };
  };

  // ---------- les courbes de niveau : chaque ligne relie des points de même altitude ----------
  // une montagne ronde : le cercle numéro i est plus petit, et décalé vers le côté raide
  FAB.niveaux = function (d, r) {
    var pas = r.un([20, 50, 100]), o = { ecart: pas }, a, i, n, k, f, L;
    if (d.mode === 'profil') return profil(d, r, o);
    a = r.n(8) * 45; n = d.mode === 'pente' ? 4 : 5; o.angle = a; o.lignes = [];
    for (i = 0; i < n; i++) o.lignes.push({ x: rond(50 + i * (d.mode === 'pente' ? 5 : 3) * Math.cos(a * Math.PI / 180)), y: rond(38 + i * (d.mode === 'pente' ? 5 : 3) * Math.sin(a * Math.PI / 180)), r: d.mode === 'pente' ? 28 - 8 * i : 31 - 6.5 * i });
    L = o.lignes;
    if (d.mode === 'pente') {   // trois sentiers, du rivage au sommet : le plus court en largeur est le plus raide
      f = r.melange([0, 90, 180]); o.douce = !!d.douce; k = d.douce ? 180 : 0; if (r.n(2)) f = f.map(function (x) { return x === 90 ? 270 : x; });
      o.departs = f.map(function (x) { var g = (a + x) * Math.PI / 180; return [rond(50 + 28 * Math.cos(g)), rond(38 + 28 * Math.sin(g))]; }); o.sommet = [L[3].x, L[3].y];
      o.choix = f.map(function (x, j) { return { t: 'ABC'[j], aide: d.douce ? (x === 0 ? 'En ' + 'ABC'[j] + ', les lignes sont serrées : on grimpe très vite. Cherche où elles sont le plus écartées.' : 'En ' + 'ABC'[j] + ', les lignes sont assez proches. Il y a un côté où elles sont encore plus écartées.')
        : (x === 180 ? 'En ' + 'ABC'[j] + ', les lignes sont écartées : on monte tout doucement. Cherche où elles sont serrées.' : 'En ' + 'ABC'[j] + ', les lignes sont moins serrées que d’un autre côté.') }; });
      o.reponse = f.indexOf(k); o.choix[o.reponse].aide = '';
      o.pourquoi = d.douce ? 'Lignes écartées : on avance beaucoup pour monter un peu. La pente est douce.' : 'Lignes serrées : on monte beaucoup en peu de chemin. La pente est raide.';
      return o;
    }
    k = d.entre ? r.entre(1, 3) : r.entre(2, 3); f = (a + 180 + r.un([-40, 40])) * Math.PI / 180;
    i = L[k]; if (d.entre) i = { x: (L[k].x + L[k + 1].x) / 2, y: (L[k].y + L[k + 1].y) / 2, r: (L[k].r + L[k + 1].r) / 2 };
    o.point = [rond(i.x + i.r * Math.cos(f)), rond(i.y + i.r * Math.sin(f))]; o.k = k; o.etiquettes = [0, 1]; o.plaque = a + 180 + (Math.cos(f - (a + 180) * Math.PI / 180) && Math.sin(f - (a + 180) * Math.PI / 180) > 0 ? -25 : 25);
    if (d.entre) {
      function e(j) { return 'entre ' + j * pas + ' et ' + (j + 1) * pas + ' m'; }
      f = [k - 1, k + 1, k + 2].filter(function (j) { return j >= 0; }).concat([k + 3]).map(function (j) { return { t: e(j), aide: 'Pars du rivage et compte les lignes que tu franchis. Chacune ajoute ' + pas + ' m : la dernière avant la croix est à ' + k * pas + ' m.' }; });
      return avec(avec(o, { pourquoi: 'La croix est entre la ligne ' + k * pas + ' m et la ligne ' + (k + 1) * pas + ' m.' }), choisir(r, e(k), f, 3));
    }
    f = [k - 1, k + 1].map(function (j) { return { t: j * pas + ' m', aide: 'Suis les lignes une par une depuis le rivage : 0 m, puis ' + pas + ' m de plus à chaque ligne.' }; });
    f.push({ t: k * pas + pas / 2 + ' m', aide: 'La croix est juste sur une ligne, pas entre deux : compte les lignes depuis le rivage.' });
    return avec(avec(o, { pourquoi: 'Le rivage est à 0 m, puis ' + k + ' lignes de ' + pas + ' m : ' + k + ' × ' + pas + ' = ' + k * pas + ' m.' }), choisir(r, k * pas + ' m', f, 4));
  };
  // la montagne coupée en deux, de gauche à droite : où la coupe franchit chaque ligne, et à quelle hauteur (en nombre de lignes)
  function coupe(lignes) {
    var t = []; lignes.forEach(function (l) { t.push([rond(l.x - l.rx), l.h]); t.push([rond(l.x + l.rx), l.h]); }); t.sort(function (a, b) { return a[0] - b[0]; });
    lignes.forEach(function (l) { if (l.haut) t.push([l.x, l.h + 0.5]); }); return t.sort(function (a, b) { return a[0] - b[0]; });
  }
  function montagne(decal) { return [0, 1, 2, 3].map(function (i) { return { x: 50 + i * decal, y: 30, rx: 43 - 12 * i, ry: 26 - 7 * i, h: i, haut: i === 3 }; }); }
  function deux(g, dr) {
    var t = [{ x: 50, y: 30, rx: 45, ry: 27, h: 0 }];
    [[29, g], [71, dr]].forEach(function (s) { for (var i = 1; i <= s[1]; i++) t.push({ x: s[0], y: 30, rx: 23 - 6 * i, ry: 23 - 6 * i, h: i, haut: i === s[1] }); });
    return t;
  }
  function profil(d, r, o) {
    var F = d.deux ? [{ l: deux(3, 1), n: 'le grand sommet est à gauche' }, { l: deux(1, 3), n: 'le grand sommet est à droite' }, { l: deux(3, 3), n: 'les deux sommets sont à la même hauteur' }]
      : [{ l: montagne(7), n: 'les lignes sont serrées à droite' }, { l: montagne(-7), n: 'les lignes sont serrées à gauche' }, { l: montagne(0), n: 'les lignes sont écartées pareil des deux côtés' }];
    var bon = r.n(3), ordre = r.melange([0, 1, 2]), C2 = ['une pente raide à droite', 'une pente raide à gauche', 'deux pentes pareilles'];
    o.lignes = F[bon].l; o.coupe = coupe(F[bon].l); o.reponse = ordre.indexOf(bon);
    o.choix = ordre.map(function (i, j) {
      return { t: 'ABC'[j], coupe: coupe(F[i].l), aide: i === bon ? '' : d.deux ? 'Sur le profil ' + 'ABC'[j] + ', ' + F[i].n + '. Compte les lignes autour de chaque sommet de la carte.' : 'Le profil ' + 'ABC'[j] + ' montre ' + C2[i] + '. Sur la carte, ' + F[bon].n + '.' }; });
    o.pourquoi = d.deux ? 'Plus il y a de lignes autour d’un sommet, plus il est haut : ici, ' + F[bon].n + '.' : 'Lignes serrées, pente raide ; lignes écartées, pente douce. Ici, ' + F[bon].n + '.';
    return o;
  }

  // ---------- se repérer autour de zéro : latitude et longitude, puis nombres relatifs ----------
  function nomGeo(p, u) {   // p : [vers la droite, vers le haut], en nombre de lignes
    return Math.abs(p[1]) * u + '°' + (p[1] ? p[1] > 0 ? ' N' : ' S' : '') + ', ' + Math.abs(p[0]) * u + '°' + (p[0] ? p[0] > 0 ? ' E' : ' O' : '');
  }
  function signe(n) { return n < 0 ? '−' + -n : String(n); }
  function nomRel(p) { return '(' + signe(p[0]) + ' ; ' + signe(p[1]) + ')'; }
  FAB.repere = function (d, r) {
    var mx = d.w / 2, my = d.h / 2, x, y, u = d.geo ? r.un([10, 15, 20]) : 1, f, nom = d.geo ? function (p) { return nomGeo(p, u); } : nomRel;
    do { x = r.entre(-mx, mx); y = r.entre(-my, my); } while (!x || !y || Math.abs(x) === Math.abs(y) || (!d.geo && x > 0 && y > 0));
    var o = { unite: u, cible: [x, y], nom: nom([x, y]) };
    if (d.mode !== 'lis') return o;
    if (d.geo) f = [{ t: nom([x, -y]), aide: 'Regarde l’équateur, à 0°. Le drapeau est ' + (y > 0 ? 'au-dessus : c’est le nord' : 'au-dessous : c’est le sud') + '.' }, { t: nom([-x, y]), aide: 'Regarde le méridien de Greenwich, à 0°. Le drapeau est ' + (x > 0 ? 'à droite : c’est l’est' : 'à gauche : c’est l’ouest') + '.' },
      { t: nom([-x, -y]), aide: 'Les deux lettres sont à l’envers : regarde de quel côté de chaque ligne 0° se trouve le drapeau.' }];
    else f = [{ t: nom([y, x]), aide: 'Les deux nombres sont échangés : d’abord vers la droite ou la gauche, ensuite vers le haut ou le bas.' }, { t: nom([-x, y]), aide: 'Regarde le premier nombre : le drapeau est à ' + (x > 0 ? 'droite de zéro, il est positif' : 'gauche de zéro, il est négatif') + '.' },
      { t: nom([x, -y]), aide: 'Regarde le second nombre : le drapeau est ' + (y > 0 ? 'au-dessus de zéro, il est positif' : 'au-dessous de zéro, il est négatif') + '.' }];
    return avec(avec(o, { pourquoi: 'Le drapeau est en ' + o.nom + '.' }), choisir(r, o.nom, f, 4));
  };

  // ---------- trois indices, un seul lieu possible ----------
  var PLUS = { N: ['plus au nord que', 1, -1], S: ['plus au sud que', 1, 1], E: ['plus à l’est que', 0, 1], O: ['plus à l’ouest que', 0, -1] };
  function vrai(i, p, L) {
    if (i.k === 'pres') return loin(p, L[i.a]) < loin(p, L[i.b]);
    return (p[PLUS[i.k][1]] - L[i.a][PLUS[i.k][1]]) * PLUS[i.k][2] > 0;
  }
  FAB.indices = function (d, r) {
    var t, pris, syms, L, pts, ind, ok, bons;
    function tirer() {
      ind = [{ k: r.un(['N', 'S']), a: r.n(4) }, { k: r.un(['E', 'O']), a: r.n(4) }, { k: 'pres', a: r.n(4), b: r.n(4) }];
      if (ind[2].a === ind[2].b || ind[0].a === ind[1].a) return false;
      if (pts.some(function (p) { return Math.abs(loin(p, L[ind[2].a]) - loin(p, L[ind[2].b])) < 0.8; })) return false;   // aucune distance trop proche pour l'œil
      ok = pts.map(function (p) { return ind.map(function (i) { return vrai(i, p, L); }); });
      bons = ok.map(function (o, i) { return o[0] && o[1] && o[2] ? i : -1; }).filter(function (i) { return i >= 0; });
      // un seul point va avec les trois indices, et chaque indice sert
      return bons.length === 1 && [0, 1, 2].every(function (i) { return ok.some(function (o) { return !o[i] && o[(i + 1) % 3] && o[(i + 2) % 3]; }); });
    }
    for (t = 0; t < 60000; t++) {
      if (t % 40 === 0) { pris = {}; syms = C.poser(r, d.w, d.h, r.melange(C.SYMS).slice(0, 4), pris); L = syms.map(function (s) { return [s.x, s.y]; }); pts = C.libres(r, d.w, d.h, pris).slice(0, 5); }
      if (tirer()) break;
    }
    return { syms: syms, points: pts, reponse: bons[0], ind: r.melange(ind).map(function (i) {
      var A = D.symboles[syms[i.a].s], B = i.k === 'pres' && D.symboles[syms[i.b].s];
      return { k: i.k, a: i.a, b: i.b, t: i.k === 'pres' ? 'plus près ' + A.du + ' que ' + B.du : PLUS[i.k][0] + ' ' + A.le }; }) };
  };

  // =====================================================================================
  //  les dix grandes îles
  // =====================================================================================
  D.missions['9'] = [
    { titre: 'Les huit vents', tresor: 'boussole', chute: 'Entre le nord et l’est, le nord-est : ta boussole a maintenant huit directions !', etapes: [
      { type: 'vents', w: 6, h: 5, jambes: 1, max: 3 }, { type: 'vents', w: 6, h: 5, jambes: 2, max: 3 }, { type: 'vents', w: 7, h: 5, jambes: 3, max: 2 }] },
    { titre: 'La règle du cartographe', tresor: 'cle', chute: 'Quelques centimètres sur la carte, des kilomètres en vrai !', etapes: [
      { type: 'regle', mode: 'reel' }, { type: 'regle', mode: 'reel', decale: true }, { type: 'regle', mode: 'carte' }] },
    { titre: 'Les cercles du guetteur', tresor: 'perle', chute: 'Un cercle, c’est tous les points à la même distance du centre. Le GPS s’en sert aussi !', etapes: [
      { type: 'cercles', mode: 'et' }, { type: 'cercles', mode: 'moins' }, { type: 'cercles', mode: 'trois' }] },
    { titre: 'Les lignes de la montagne', tresor: 'diamant', chute: 'Sur une carte plate, tu vois la montagne !', etapes: [
      { type: 'niveaux', mode: 'altitude' }, { type: 'niveaux', mode: 'altitude', entre: true }, { type: 'niveaux', mode: 'pente' }, { type: 'niveaux', mode: 'pente', douce: true }] },
    { titre: 'Le cap du capitaine', tresor: 'longuevue', chute: 'Cap au 90 : plein est ! Les marins donnent leur direction en degrés.', etapes: [
      { type: 'vents', degres: true, quart: true, w: 6, h: 5, jambes: 2, max: 3 }, { type: 'vents', degres: true, w: 6, h: 5, jambes: 2, max: 3 }, { type: 'cap', w: 6, h: 5 }, { type: 'cap', w: 6, h: 5, retour: true }] },
    { titre: 'La montagne coupée en deux', tresor: 'couronne', chute: 'D’une carte vue d’en haut, tu sais tirer un profil !', etapes: [
      { type: 'niveaux', mode: 'profil' }, { type: 'niveaux', mode: 'profil', deux: true }, { type: 'niveaux', mode: 'profil' }] },
    { titre: 'L’échelle des savants', tresor: 'piece', chute: '1/25 000 : la vraie île est vingt-cinq mille fois plus grande que sa carte.', etapes: [
      { type: 'regle', mode: 'fraction', jeu: 'grandes' }, { type: 'regle', mode: 'fraction', jeu: 'fines' }, { type: 'regle', mode: 'detail' }] },
    { titre: 'Latitude et longitude', tresor: 'coquillage', chute: 'Avec deux nombres et deux lettres, on trouve n’importe quel endroit de la Terre.', etapes: [
      { type: 'repere', geo: true, w: 6, h: 4 }, { type: 'repere', geo: true, w: 6, h: 4 }, { type: 'repere', geo: true, mode: 'lis', w: 6, h: 4 }, { type: 'repere', geo: true, mode: 'lis', w: 6, h: 4 }] },
    { titre: 'Défi : autour de zéro', tresor: 'bague', chute: 'À gauche de zéro, au-dessous de zéro : les nombres négatifs ne te font pas peur !', etapes: [
      { type: 'repere', w: 6, h: 4 }, { type: 'repere', w: 6, h: 4 }, { type: 'repere', mode: 'lis', w: 6, h: 4 }] },
    { titre: 'La grande expédition', tresor: 'coffre', chute: 'Aucun faux point ne t’a trompé : le grand coffre est à toi !', etapes: [
      { type: 'indices', w: 7, h: 5 }, { type: 'vents', degres: true, w: 7, h: 5, jambes: 3, max: 3 }, { type: 'niveaux', mode: 'profil', deux: true }, { type: 'indices', w: 7, h: 5 }] }
  ];
  D.missions['9'].forEach(function (q, i) { q.memo = i; });
  // l'âge où chaque île s'apprend d'habitude : celles d'un an plus jeunes que le joueur sont passées d'avance (il peut toujours y aller)
  D.ages['9'] = [9, 9, 9.5, 10, 10, 10.5, 11.3, 11.4, 11.5, 12];

  var G = { V8: V8, NOMS8: NOMS8, LETTRES: LETTRES, fr: fr, longueur: longueur, nomGeo: nomGeo, nomRel: nomRel, signe: signe, vrai: vrai, coupe: coupe };
  if (node) module.exports = G; else racine.TRESOR_GRANDS = G;
})(typeof window !== 'undefined' ? window : this);
