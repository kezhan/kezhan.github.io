/* Les morceaux de « Jouer ensemble » : quatre parties chacun, calculées ici. Les airs ne sont pas écrits de mémoire : ils viennent de jeu-instruments/chansons.js et de jeu-grandes-musiques (partitions.js, morceaux.js), déjà vérifiés.
 * La basse, le rythme et l'accompagnement sont faits pour ce jeu à partir des accords ; verifier.js refait les comptes, outils/ecouter.js les écoute.
 * Tout se compte en noires. Une note : { b: début, d: durée, m: hauteur (60 = do), k: la touche, nom, coup: percussion, acc: [notes de l'accord] }.
 * Une partie : { id, nom, inst, notes (ce que joue l'ordinateur), facile: { touches, notes, aide }, vrai: { touches, notes } }. aide : les petites notes que le jeu ajoute pour un seul doigt.
 * lieu et orchestres : où l'on joue et avec quels instruments (dessins-monde.js) ; Ensemble.avec(morceau, k) rend le même morceau joué par son k-ième orchestre.
 * temps : la battue (1, ou 1,5 dans les mesures à 6/8). mesure : noires par mesure. levee : ce qui vient avant la première mesure. */
(function (R) {
  'use strict';
  var NODE = typeof require === 'function' && typeof module === 'object';
  var CH = R.Chansons || (NODE ? require('../jeu-instruments/chansons.js') : []), PA = R.Partitions || (NODE ? require('../jeu-grandes-musiques/partitions.js') : {}), GM = R.Morceaux || (NODE ? require('../jeu-grandes-musiques/morceaux.js') : null);
  var NOMS = ['do', 'do♯', 'ré', 'mi♭', 'mi', 'fa', 'fa♯', 'sol', 'sol♯', 'la', 'si♭', 'si'], COULEURS = { 'do': '#e23b3b', 'do♯': '#e23b3b', 'ré': '#f0851b', 'mi♭': '#d9a400', 'mi': '#d9a400', 'fa': '#3aa648', 'fa♯': '#3aa648', 'sol': '#1f9fc4', 'sol♯': '#1f9fc4', 'la': '#3b62d8', 'si♭': '#8d4cc9', 'si': '#8d4cc9' };
  var E = 0.001;
  function nom(m) { return NOMS[((m % 12) + 12) % 12]; }
  function touchesDe(notes) {      // une touche par nom de note, du grave à l'aigu ; la même touche pour les deux sol
    var vu = {}; notes.forEach(function (n) { var x = nom(n.m); if (!(x in vu) || n.m < vu[x]) vu[x] = n.m; });
    return Object.keys(vu).sort(function (a, b) { return vu[a] - vu[b]; }).map(function (x) { return { nom: x, c: COULEURS[x], m: vu[x] }; });
  }
  function range(notes, t) { return notes.map(function (n) { var x = {}, k; for (k in n) x[k] = n[k]; t.forEach(function (q, i) { if (q.nom === nom(n.m)) x.k = i; }); return x; }); }
  function copie(n, o) { var x = {}, k; for (k in n) x[k] = n[k]; for (k in o) x[k] = o[k]; return x; }
  // un seul doigt : on touche sur chaque battue, et le jeu ajoute les notes entre deux
  function unDoigt(notes, temps, levee) { var g = [], a = []; notes.forEach(function (n) { var q = (n.b - levee) / temps; (Math.abs(q - Math.round(q)) < E ? g : a).push(copie(n, { k: 0 })); }); return { touches: [{ nom: '', c: '#e23b3b', un: true }], notes: g, aide: a }; }
  function melodie(notes, temps, levee, inst, nomP, id) { var t = touchesDe(notes); return { id: id || 'melodie', nom: nomP || 'La mélodie', inst: inst, notes: notes, facile: unDoigt(notes, temps, levee), vrai: { touches: t, notes: range(notes, t) } }; }
  function grave(pc) { var m = 36 + pc; return m < 40 ? m + 12 : m; }

  /* ---------- d'un air avec ses accords à quatre parties ---------- */
  var NOTRE = ['violon', 'contrebasse', 'timbales', 'guitare'];
  // accords : [début, durée, fondamentale, notes]
  function arrange(o) {
    var bat = o.temps, mes = o.mesure, lev = o.levee, fin = o.duree, T = o.ton, D = (T + 7) % 12, basse = [], simple = [], acc = [], change = [], rv = [], rf = [], b, i;
    var demi = mes === 4 ? 2 : mes === 3 && bat === 1.5 ? 1.5 : mes;                                     // la basse bouge deux fois par mesure, sauf dans une petite mesure
    function accord(t) { var r = null; o.accords.forEach(function (a) { if (a[0] <= t + E && t < a[0] + a[1] - E) r = a; }); return r; }
    o.accords.forEach(function (a) {
      var t = a[0], n = 0, bout = a[0] + a[1], d, q = a[3], quinte = q.indexOf((a[2] + 7) % 12) >= 0 ? (a[2] + 7) % 12 : a[2];
      while (t < bout - E) { d = Math.min(demi, bout - t); basse.push({ b: t, d: d, m: grave(n % 2 ? quinte : a[2]) }); t += d; n++; }
    });
    // la basse de deux notes : la maison (do en do majeur) et sa quinte ; quand aucune des deux ne va avec l'accord, elle se tait
    for (b = lev; b < fin - E; b += demi) { var a = accord(b), pc, deuxieme; if (!a) continue; deuxieme = b - a[0] > E && Math.round((b - lev) / demi) % 2 && a[3].indexOf(T) >= 0 && a[3].indexOf(D) >= 0; pc = deuxieme ? D : a[2] === T || a[2] === D ? a[2] : a[3].indexOf(T) >= 0 ? T : a[3].indexOf(D) >= 0 ? D : -1; if (pc >= 0) simple.push({ b: b, d: Math.min(demi, fin - b, a[0] + a[1] - b), m: grave(pc) }); }
    // l'accompagnement : les notes de l'accord, serrées autour du do du milieu
    o.accords.forEach(function (a, i) {
      var l = a[3].map(function (x) { return (x + 12) % 12 + (x % 12 > 6 ? 48 : 60); }).sort(function (x, y) { return x - y; }), t = a[0], bout = a[0] + a[1];
      if (!i || o.accords[i - 1][2] !== a[2] || a[1] >= mes - E) change.push({ b: a[0], d: a[1], m: l[0], r: a[2], acc: l });
      while (t < bout - E) { acc.push({ b: t, d: Math.min(demi, bout - t), m: l[0], r: a[2], acc: l }); t += demi; }
    });
    for (i = 0, b = lev; b < fin - E; b += mes, i++) {
      if (bat === 1.5) [[0, 'boum'], [1, 'tchac'], [1.5, 'boum'], [2.5, 'tchac']].forEach(function (x) { if (b + x[0] < fin - E) rv.push({ b: b + x[0], d: 0.5, coup: x[1] }); });
      else for (var t = 0; t < mes && b + t < fin - E; t++) rv.push({ b: b + t, d: 1, coup: mes === 3 ? (t ? 'tchac' : 'boum') : t % 2 ? 'tchac' : 'boum' });
      for (t = 0; t < mes && b + t < fin - E; t += mes === 4 ? 2 : mes) rf.push({ b: b + t, d: 1, coup: 'boum', k: 0 });
    }
    var tb = touchesDe(basse), ts = touchesDe(simple), racines = []; acc.forEach(function (n) { if (racines.indexOf(n.r) < 0) racines.push(n.r); });
    function deux(n) { return copie(n, { k: n.coup === 'boum' ? 0 : 1 }); }
    var insts = o.insts || [o.inst || 'violon'].concat(NOTRE.slice(1));
    return {
      lieu: o.lieu, orchestres: o.orchestres, id: o.id, titre: o.titre, pays: o.pays, dit: o.dit, niv: o.niv, tempo: o.tempo, temps: bat, mesure: mes, levee: lev, duree: fin, ton: T, accords: o.accords, air: o.notes, source: o.source,
      parties: [melodie(o.notes, bat, lev, insts[0]),
        { id: 'basse', nom: 'La basse', inst: insts[1], notes: basse, facile: { touches: ts, notes: range(simple, ts), aide: [] }, vrai: { touches: tb, notes: range(basse, tb) } },
        { id: 'rythme', nom: 'Le rythme', inst: insts[2], notes: rv, facile: { touches: [{ nom: 'boum', c: '#c2542b', un: true }], notes: rf, aide: [] }, vrai: { touches: [{ nom: 'boum', c: '#c2542b' }, { nom: 'tchac', c: '#7a5ac2' }], notes: rv.map(deux) } },
        { id: 'accords', nom: 'Les accords', inst: insts[3], notes: acc, facile: { touches: [{ nom: '', c: '#2f9e6e', un: true }], notes: change.map(function (n) { return copie(n, { k: 0 }); }), aide: [] }, vrai: { touches: racines.map(function (r) { return { nom: NOMS[r], c: COULEURS[NOMS[r]], accord: true }; }), notes: acc.map(function (n) { return copie(n, { k: racines.indexOf(n.r) }); }) } }]
    };
  }
  function chanson(id, o) {
    var c = CH.filter(function (x) { return x.id === id; })[0]; if (!c) return null; var six = c.mesure === '6/8';
    return arrange({ id: id, titre: c.titre, pays: o.pays, dit: o.dit, niv: o.niv, tempo: o.tempo || c.tempo, temps: six ? 1.5 : 1, mesure: six ? 3 : +c.mesure[0], levee: c.levee, duree: c.duree, ton: o.ton, notes: c.notes.map(function (n) { return { b: n[0], d: n[1], m: n[2] }; }), accords: c.accords, inst: o.inst, source: 'jeu-instruments/chansons.js' });
  }
  // une suite « hauteur/pas » des grandes musiques, de a à z ; quatre pas font une noire
  function lire(s, a, z) { var t = 0, l = []; s.split(' ').forEach(function (x) { var p = x.split('/'), d = +p[1]; if (p[0] !== '-' && t >= a - E && t < z - E) l.push({ b: (t - a) / 4, d: Math.min(d, z - t) / 4, m: +p[0] }); t += d; }); return l; }

  var L = [];
  L.push(chanson('hot_cross_buns', { pays: 'Angleterre', niv: 1, ton: 7, dit: ['Le cri d’un marchand de petits pains.', 'Dans les rues de Londres, on vendait des petits pains chauds en criant. Le cri est devenu une chanson.'] }));
  L.push(chanson('frere_jacques', { pays: 'France', niv: 1, ton: 0, dit: ['Un seul accord du début à la fin.', 'Un seul accord suffit du début à la fin. C’est pour cela qu’on peut la chanter en canon.'] }));
  L.push(chanson('summ_summ_summ', { pays: 'Allemagne', niv: 1, ton: 0, inst: 'flute', dit: ['Une abeille fait le tour du jardin.', 'Une abeille bourdonne autour de la maison. La flûte fait l’abeille.'] }));
  L.push(chanson('au_clair_de_la_lune', { pays: 'France', niv: 1, ton: 5, dit: ['Trois notes, puis la lune se lève.', 'Le début tient dans trois notes. La basse, elle, change tout le temps de maison.'] }));
  // le refrain de La cucaracha : seize mesures à trois temps, avec leur levée
  (function () {
    if (!GM) return; var m = GM.un('cafard'), g = m.voix.filter(function (v) { return v.id === 'guitare'; })[0], air = lire(m.voix[0].s, 0, 102), acc = [], i, t = 0, ici = {};
    g.s.split(' ').forEach(function (x) { var p = x.split('/'); if (p[0] !== '-') ici[Math.floor((t - 6) / 12)] = p[0].split('+').indexOf('65') >= 0; t += +p[1]; });
    for (i = 0; i < 8; i++) acc.push(ici[i] ? [1.5 + i * 3, 3, 5, [0, 5, 9]] : [1.5 + i * 3, 3, 0, [0, 4, 7, 10]]);
    L.push(arrange({ id: 'cafard', titre: 'La cucaracha', pays: 'Mexique', niv: 2, ton: 5, tempo: 132, temps: 1, mesure: 3, levee: 1.5, duree: 25.5, notes: air, accords: acc, lieu: 'mexique', insts: ['trompette', 'guitarron', 'pieds', 'vihuela'], orchestres: [{ q: 'Et avec des trompettes ?', lieu: 'mexique', insts: ['trompette', 'guitarron', 'pieds', 'vihuela'] }, { q: 'Et avec un violon ?', insts: NOTRE }], source: 'jeu-grandes-musiques/morceaux.js', dit: ['Un cafard qui ne veut plus marcher !', 'Un cafard ne peut plus marcher. Boum, tchac, tchac : la danse est à trois temps.'] }));
  })();
  L.push(chanson('ah_vous_dirai_je_maman', { pays: 'France', niv: 2, ton: 0, dit: ['L’air que Mozart a changé douze fois.', 'Mozart a écrit douze variations sur cet air. Écoute la basse : elle monte et descend pendant que l’air répète.'] }));
  L.push(chanson('row_row_row_your_boat', { pays: 'États-Unis', niv: 2, ton: 0, dit: ['Rame, rame : un, deux, un, deux.', 'On rame en mesure : si chacun rame à sa vitesse, la barque tourne en rond.'] }));
  // La fleur de jasmin : le premier couplet, quatorze mesures ; basse et quintes prises dans les cinq notes de l'air
  (function () {
    if (!PA.jasmin) return; var F = [2, 2, 11, 9, 2, 11, 9, 2, 2, 2, 9, 11, 9, 9], o = arrange({ id: 'jasmin', titre: 'La fleur de jasmin', pays: 'Chine', niv: 2, ton: 2, tempo: 76, temps: 1, mesure: 2, levee: 0, duree: 28, notes: lire(PA.jasmin.air, 0, 112), accords: F.map(function (r, i) { return [i * 2, 2, r, [r, (r + 7) % 12]]; }), lieu: 'chine', insts: ['dizi', 'ruan', 'guban', 'guzheng'], orchestres: [{ q: 'Et avec un dizi ?', lieu: 'chine', insts: ['dizi', 'ruan', 'guban', 'guzheng'] }, { q: 'Et avec un erhu ?', lieu: 'chine', insts: ['erhu', 'ruan', 'guban', 'guzheng'] }, { q: 'Et avec un violon ?', insts: NOTRE }], source: 'jeu-grandes-musiques/partitions.js', dit: ['Cinq notes seulement, et rien ne frotte.', 'L’air n’a que cinq notes. La basse et les cordes les prennent aussi : rien ne frotte.'] });
    L.push(o);
  })();
  L.push(chanson('ode_a_la_joie', { pays: 'Allemagne', niv: 3, ton: 7, dit: ['Beethoven la donne d’abord aux basses.', 'Dans la symphonie de Beethoven, les violoncelles et les contrebasses la jouent d’abord, tout seuls.'] }));
  L.push(chanson('auld_lang_syne', { pays: 'Écosse', niv: 3, ton: 5, dit: ['On la chante en se tenant la main.', 'Au Nouvel An, on se prend la main et on la chante tous ensemble.'] }));
  // le canon : la même mélodie, quatre fois, chacun deux mesures après l'autre
  (function () {
    var c = CH.filter(function (x) { return x.id === 'frere_jacques'; })[0]; if (!c) return; var V = [['violon', 0], ['flute', 0], ['guitare', 0], ['contrebasse', -12]], N = ['La première voix', 'La deuxième voix', 'La troisième voix', 'La quatrième voix'];
    L.push({ id: 'canon', titre: 'Frère Jacques, en canon', pays: 'France', niv: 3, tempo: 96, temps: 1, mesure: 4, levee: 0, duree: 56, ton: 0, canon: true, accords: [[0, 56, 0, [0, 4, 7]]], source: 'jeu-instruments/chansons.js', dit: ['La même chanson, mais chacun part après l’autre.', 'Chacun joue la même mélodie, et part deux mesures après le précédent. Attends ton tour !'],
      parties: V.map(function (v, i) { return melodie(c.notes.map(function (n) { return { b: n[0] + 8 * i, d: n[1], m: n[2] + v[1] }; }), 1, 0, v[0], N[i], 'voix' + (i + 1)); }) });
  })();
  // l'Agbadza : quatre rythmes, un cycle de douze petits temps, six fois ; le dessin de chaque voix vient des grandes musiques
  (function () {
    var C = [0, 2, 4, 5, 7, 9, 11], H = [], K = [], M = [0, 3, 6, 9], i, m = GM && GM.un('agbadza'); if (!m) return;
    function motif(id) { var v = m.voix.filter(function (x) { return x.id === id; })[0], t = 0, d = null, l = {}; v.s.split(' ').forEach(function (x) { var p = x.split('/'); if (p[0] !== '-') { if (d === null) d = Math.ceil(t / 12) * 12 + 12; if (t >= d && t < d + 12) l[t - d] = p[0]; } t += +p[1]; }); return l; }
    function part(id, nomP, inst, l, coups, touches, facile) { var n = [], f = []; for (i = 0; i < 6; i++) { l.forEach(function (x, j) { n.push({ b: i * 6 + x / 2, d: 0.4, coup: coups[j], k: touches.findIndex(function (t) { return t.coup === coups[j]; }) }); }); facile.forEach(function (x) { f.push({ b: i * 6 + x / 2, d: 0.4, coup: coups[Math.max(0, l.indexOf(x))], k: 0 }); }); } return { id: id, nom: nomP, inst: inst, notes: n, facile: { touches: [touches[0].un ? touches[0] : { nom: touches[0].nom, c: touches[0].c, un: true }], notes: f, aide: [] }, vrai: { touches: touches, notes: n } }; }
    var h = motif('hochet'), k = motif('kagan'), hc = [], kc = []; for (i = 0; i < 12; i++) { if (h[i]) { H.push(i); hc.push(h[i] === 'ti' ? 'ti' : 'pa'); } if (k[i]) { K.push(i); kc.push('kagan'); } }
    L.push({ id: 'agbadza', lieu: 'ewe', titre: 'L’Agbadza', pays: 'Ghana, Togo, Bénin', niv: 3, tempo: 120, temps: 1.5, mesure: 6, levee: 0, duree: 36, rythme: true, cycle: 6, accords: [], source: 'jeu-grandes-musiques/morceaux.js', dit: ['Pas de chef : tout le monde suit la cloche.', 'Chez les Éwés, pas de chef qui bat la mesure : chacun tourne autour de la cloche.'],
      parties: [part('cloche', 'La cloche', 'gankogui', C, C.map(function () { return 'cloche'; }), [{ nom: 'cling', c: '#c98a12', coup: 'cloche', un: true }], [0]), part('mains', 'Les mains', 'mainsAssis', M, M.map(function () { return 'mains'; }), [{ nom: 'clap', c: '#c2542b', coup: 'mains', un: true }], M),
        part('hochet', 'Le hochet', 'axatse', H, hc, [{ nom: 'pa', c: '#3a8f5c', coup: 'pa' }, { nom: 'ti', c: '#7a5ac2', coup: 'ti' }], [0]), part('kagan', 'Le petit tambour', 'kagan', K, kc, [{ nom: 'toum', c: '#b0413e', coup: 'kagan', un: true }], K.filter(function (x) { return x % 3 === 1; }))] });
  })();
  L = L.filter(Boolean); L.sort(function (a, b) { return a.niv - b.niv; });

  /* ---------- pour « Comprendre » : trois basses sous le même début de « Ah ! vous dirai-je, maman » ---------- */
  var BASSES = [{ id: 'maison', nom: 'La basse de la maison', l: [48, 48, 41, 48, 41, 48, 43, 48] }, { id: 'triste', nom: 'La basse qui voyage', l: [45, 40, 41, 40, 41, 45, 43, 45] }, { id: 'bourdon', nom: 'Le bourdon', l: [48, 48, 48, 48, 48, 48, 48, 48] }];
  function avec(m, k) { var o = m.orchestres && m.orchestres[k]; return o ? copie(m, { lieu: o.lieu, choix: k, parties: m.parties.map(function (p, i) { return copie(p, { inst: o.insts[i] }); }) }) : m; }
  R.Ensemble = { avec: avec, L: L, un: function (i) { return L.filter(function (m) { return m.id === i; })[0] || null; }, nom: nom, COULEURS: COULEURS, BASSES: BASSES, GONG: { duree: 16, gong: [16], kenong: [4, 8, 12, 16], kempul: [6, 10, 14], ketuk: [1, 3, 5, 7, 9, 11, 13, 15] } };
  if (typeof module === 'object' && module.exports) module.exports = R.Ensemble;
})(typeof window !== 'undefined' ? window : global);
