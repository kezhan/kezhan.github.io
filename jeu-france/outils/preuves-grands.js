// Les preuves des étapes « grands » et des toutes premières étapes, appelées par verifier.js : chaque réponse est recalculée à partir des données
// (coordonnées, contours, tracés) ou, pour les chiffres qui viennent d'ailleurs, à partir des valeurs de SOURCES.md recopiées ici.
'use strict';
module.exports = function (dire, titre, D, M, G, EAUX, Des) {
  var toutes = []; M[9].slice(0, 10).forEach(function (m) { m.questions.forEach(function (q) { toutes.push([m, q]); }); });
  function V(id) { return G.index['ville:' + id.replace('ville:', '')]; }
  function km(a, b) { var r = Math.PI / 180, x = Math.pow(Math.sin((b.lat - a.lat) * r / 2), 2) + Math.cos(a.lat * r) * Math.cos(b.lat * r) * Math.pow(Math.sin((b.lon - a.lon) * r / 2), 2); return 12742 * Math.asin(Math.sqrt(x)); }
  function ecart(a, b) { var d = Math.abs(a - b) % 360; return d > 180 ? 360 - d : d; }
  function rep(q, id) { return q.choix.filter(function (c) { return c.id === (id || q.bon); })[0].mot.replace(/\u00a0/g, ' '); }
  function nombre(t) { return +t.replace('−', '-').replace(/[^\d,-]/g, '').replace(',', '.'); }
  function deLa(id) { return M[9].filter(function (m) { return m.id === id; })[0].questions; }
  function q1(m, id) { var q = deLa(m).filter(function (x) { return x.id === id; })[0]; if (!q) dire(false, 'question introuvable : ' + m + ' ' + id); return q; }
  function est(m, id, mot) { var q = q1(m, id); dire(rep(q) === mot, m + ' ' + id + ' : « ' + rep(q) + ' » (attendu « ' + mot + ' »)'); }

  titre('Grands : forme des questions');
  toutes.forEach(function (x) {
    var m = x[0], q = x[1], n = m.id + ' ' + q.id;
    if (q.suite) { dire(q.suite[0] === q.bon && q.suite.length >= 2, n + ' : la suite commence par la bonne réponse'); var ids = q.cibles || q.choix.map(function (c) { return c.id; }); dire(q.suite.every(function (s, i) { return ids.indexOf(s) >= 0 && q.suite.indexOf(s) === i; }) && (ids.length > q.suite.length || q.suite.length >= 3), n + ' : la suite est faite de cibles différentes, et il y en a d’autres'); }
    if (q.choix && q.choix[0].mot) { var t = q.choix.map(function (c) { return c.mot; }); dire(t.length === 4 && t.every(function (w, i) { return t.indexOf(w) === i && w.length <= 40; }), n + ' : quatre réponses différentes, assez courtes'); }
    dire(q.t.length <= 190 && q.aide.length <= 230, n + ' : textes assez courts pour un téléphone (' + q.t.length + ', ' + q.aide.length + ')');
    if (q.seules && q.cibles) dire(q.cibles.indexOf('ville:' + q.depart) < 0, n + ' : la ville de départ n’est pas une réponse');
  });
  dire(M[9][10].questions.length === toutes.length, 'le défi peut poser les ' + toutes.length + ' questions');

  titre('Grands : chefs-lieux');
  var CHEF = { 'Hauts-de-France': 'Lille', 'Grand Est': 'Strasbourg', 'Bourgogne-Franche-Comté': 'Dijon', 'Bretagne': 'Rennes', 'Normandie': 'Rouen', 'Île-de-France': 'Paris', 'Centre-Val de Loire': 'Orléans', 'Pays de la Loire': 'Nantes', 'Nouvelle-Aquitaine': 'Bordeaux', 'Occitanie': 'Toulouse', 'Auvergne-Rhône-Alpes': 'Lyon', 'Provence-Alpes-Côte d’Azur': 'Marseille', 'Corse': 'Ajaccio' };
  D.regions.forEach(function (r) { var v = V(M.CHEF[r.id]); dire(v.nom === CHEF[r.nom] && v.region === r.id, 'le chef-lieu de ' + r.nom + ' est ' + v.nom); var q = q1('c1', 'v-' + r.id); dire(q.bon === 'ville:' + M.CHEF[r.id], 'c1 v-' + r.id + ' → ' + q.bon); });
  deLa('c1').forEach(function (q) {
    if (q.lot === 'r') dire(q.bon === 'region:' + q.id.slice(2) && q.t.indexOf(V(M.CHEF[q.id.slice(2)]).nom) === 0, 'c1 ' + q.id + ' → ' + q.bon);
    if (q.intrus) { var chefs = Object.keys(CHEF).map(function (k) { return CHEF[k]; }); dire(rep(q) === V(q.intrus).nom && q.choix.filter(function (c) { return chefs.indexOf(c.mot) < 0; }).length === 1 && chefs.indexOf(rep(q)) < 0, 'c1 ' + q.id + ' : ' + rep(q) + ' est la seule à ne pas être un chef-lieu'); }
  });

  titre('Grands : les huit directions');
  deLa('c2').forEach(function (q) {
    if (q.lot === 'd') { var a = G.cap('ville:' + q.depart, 'ville:' + q.arrivee); dire(ecart(a, M.ANGLE[rep(q)]) <= 15, q.id + ' : cap ' + Math.round(a) + '°, « ' + rep(q) + ' »'); }
    if (q.lot === 'r') { var b = G.cap('ville:' + q.depart, 'ville:' + q.arrivee); dire(ecart(b, M.ANGLE[rep(q)]) <= 15 && ecart(G.cap('ville:' + q.arrivee, 'ville:' + q.depart), M.ANGLE[/vers le ([a-z-]+)/.exec(q.t)[1]]) <= 15, q.id + ' : retour au cap ' + Math.round(b) + '°, « ' + rep(q) + ' »'); }
    (q.lot === 'a' ? [[q.depart, q.cap, q.bon.slice(6)]] : q.etapes || []).forEach(function (e) {
      dire(ecart(G.cap('ville:' + e[0], 'ville:' + e[2]), M.ANGLE[e[1]]) <= 16, q.id + ' : de ' + e[0] + ' vers ' + e[1] + ', ' + e[2] + ' est au cap ' + Math.round(G.cap('ville:' + e[0], 'ville:' + e[2])) + '°');
      q.cibles.concat('ville:' + q.depart).forEach(function (c) { if (c === 'ville:' + e[2] || c === 'ville:' + e[0]) return; var d = ecart(G.cap('ville:' + e[0], c), M.ANGLE[e[1]]); dire(d >= 25, q.id + ' :   ' + c + ' n’est pas par là (écart ' + Math.round(d) + '°)'); });
    });
    if (q.etapes) dire(q.etapes.map(function (e) { return 'ville:' + e[2]; }).join() === q.suite.join(), q.id + ' : la suite suit les étapes');
  });

  titre('Grands : l’échelle');
  deLa('c3').forEach(function (q) {
    if (q.regle) { var d = km(V(q.regle[0]), V(q.regle[1])), c = Math.hypot(V(q.regle[0]).x - V(q.regle[1]).x, V(q.regle[0]).y - V(q.regle[1]).y) * 111.2 / D.proj.k; dire(Math.abs(d - nombre(rep(q))) <= 20 && Math.abs(c - nombre(rep(q))) <= 20, q.id + ' : ' + Math.round(d) + ' km en vrai, ' + Math.round(c) + ' sur la carte, réponse ' + rep(q)); }
    if (q.distances) { var l = q.suite.map(function (v) { return km(V(q.distances), V(v)); }); dire(l.every(function (x, i) { return !i || x > l[i - 1] * 1.3; }), q.id + ' : ' + l.map(Math.round).join(' < ') + ' km'); }
  });
  est('c3', 'cm1', 6 * 50 + ' km'); est('c3', 'cm2', 400 / 100 + ' cm'); est('c3', 'train', 400 / 200 + ' heures'); est('c3', 'ballon', 200 / 50 + ' heures'); est('c3', 'route', 780 - 660 + ' km'); est('c3', 'grande', 'la carte A');
  dire(Math.abs(km(V('paris'), V('marseille')) - 660) < 10 && Math.abs(km(V('paris'), V('lyon')) - 400) < 15 && Math.abs(km(V('paris'), V('lille')) - 200) < 15, 'les distances citées dans les calculs sont vraies');

  titre('Grands : fleuves et affluents');
  function fin(f) { var p = G.index['fleuve:' + f].pts; return [p[p.length - 2], p[p.length - 1]]; } function debut(f) { var p = G.index['fleuve:' + f].pts; return [p[0], p[1]]; }
  EAUX.forEach(function (r) {
    if (r.vers) { var f = G.index['fleuve:' + r.vers].pts, d = G.distLigne(fin(r.id)[0], fin(r.id)[1], f); dire(d < 12, r.nom + ' rejoint ' + r.vers + ' (écart ' + d.toFixed(1) + ')'); D.fleuves.forEach(function (g) { if (g.id !== r.vers) dire(G.distLigne(fin(r.id)[0], fin(r.id)[1], g.pts) > 40, '   et pas ' + g.id); }); }
  });
  dire(G.distLigne(V('lyon').x, V('lyon').y, G.index['fleuve:saone'].pts) < 12, 'la Saône rejoint le Rhône à Lyon');
  dire(Math.hypot(fin('marne')[0] - V('paris').x, fin('marne')[1] - V('paris').y) < 12, 'la Marne rejoint la Seine à côté de Paris'); dire(G.regionIci(fin('marne')[0], fin('marne')[1]).id === 'idf', 'en Île-de-France');
  dire(debut('allier')[1] > fin('allier')[1] + 100 && debut('saone')[1] < fin('saone')[1] - 100 && debut('marne')[0] > fin('marne')[0] + 100 && debut('dordogne')[0] > fin('dordogne')[0] + 100, 'l’Allier coule vers le nord, la Saône vers le sud, la Marne et la Dordogne vers l’ouest');
  dire(['alpes'].indexOf((G.massifIci(debut('durance')[0], debut('durance')[1]) || {}).id) >= 0 && G.massifIci(debut('tarn')[0], debut('tarn')[1]).id === 'central' && G.massifIci(debut('allier')[0], debut('allier')[1]).id === 'central', 'la Durance naît dans les Alpes, le Tarn et l’Allier dans le Massif central');
  dire(G.distLigne(V('strasbourg').x, V('strasbourg').y, G.index['fleuve:rhin'].pts) < 12, 'le Rhin passe à Strasbourg');
  var MER = { seine: 'la Manche', loire: 'l’océan Atlantique', garonne: 'l’océan Atlantique', rhone: 'la mer Méditerranée' }, NOM = { seine: 'la Seine', loire: 'la Loire', garonne: 'la Garonne', rhone: 'le Rhône' };
  est('c4', 'rhin-mer', 'la mer du Nord');
  deLa('c4').forEach(function (q) {
    if (q.lot === 't') dire(q.bon === 'fleuve:' + q.id.slice(2), 'c4 ' + q.id + ' → ' + q.bon);
    if (q.affluent) dire(rep(q) === NOM[G.index['fleuve:' + q.affluent[0]].vers], 'c4 ' + q.id + ' → ' + rep(q));
    if (q.lot === 'g') { var a = q.suite[0].slice(7), f = q.suite[1].slice(7); dire(G.index['fleuve:' + a].vers === f && q.aide.indexOf(MER[f]) > 0, 'c4 ' + q.id + ' : ' + a + ' → ' + f + ' → ' + MER[f]); }
    if (q.surFleuve) {
      var p = G.index['fleuve:' + q.surFleuve].pts, rang = q.suite.map(function (v) { var best = 0, bd = 1e9; for (var i = 0; i <= 400; i++) { var s = G.surLigne(p, i / 400), d = Math.hypot(s[0] - V(v).x, s[1] - V(v).y); if (d < bd) { bd = d; best = i; } } return [best, bd]; });
      dire(rang[0][0] < rang[1][0] && rang[0][1] < 12 && rang[1][1] < 12, 'c4 ' + q.id + ' : ' + q.suite.join(' avant ')); q.cibles.forEach(function (c) { if (q.suite.indexOf(c) < 0) dire(G.distLigne(V(c).x, V(c).y, p) > 60, '   ' + c + ' n’est pas sur ' + q.surFleuve); });
    }
  });

  titre('Grands : relief et altitude');
  var ALT = { 'mont Blanc': 4806, Vignemale: 3298, 'puy de Sancy': 1886, 'crêt de la Neige': 1720, 'Grand Ballon': 1424 }, SOM = q1('c5', 'ecart').figure.lignes, h = {}; SOM.forEach(function (l) { h[l[0]] = l[1]; dire(Math.abs(l[1] - ALT[l[0]]) <= 30, l[0] + ' : ' + l[1] + ' m pour ' + ALT[l[0]] + ' m'); });
  dire(nombre(rep(q1('c5', 'ecart'))) === h['mont Blanc'] - h.Vignemale, 'écart mont Blanc − Vignemale : ' + rep(q1('c5', 'ecart')));
  dire(SOM.slice().sort(function (a, b) { return Math.abs(a[1] - h.Vignemale / 2) - Math.abs(b[1] - h.Vignemale / 2); })[0][0] === rep(q1('c5', 'moitie')), 'le plus proche de la moitié du Vignemale : ' + rep(q1('c5', 'moitie')));
  // la coupe, au 45e parallèle : d'ouest en est, on croise la mer, une plaine, le Massif central, le Rhône, les Alpes
  function massif(lon) { var m = G.massifIci(G.X(lon), G.Y(45)); return m ? m.id : ''; } var croise = []; for (var lon = -2; lon <= 7; lon += 0.05) { var m = G.regionIci(G.X(lon), G.Y(45)) ? massif(lon) || 'plaine' : massif(lon) || 'dehors'; if (croise[croise.length - 1] !== m) croise.push(m); }
  dire(/plaine,central,plaine,alpes/.test(croise.join()), 'la coupe d’ouest en est : ' + croise.join(' > ')); var rx = null; G.index['fleuve:rhone'].pts.forEach(function (v, i, t) { if (i % 2 && t[i - 2] !== undefined && (t[i - 2] - G.Y(45)) * (v - G.Y(45)) <= 0 && rx === null) rx = t[i - 1]; }); dire(massif(rx / (D.proj.cos * D.proj.k) + D.proj.ouest) !== 'alpes' && rx > G.X(4) && rx < G.X(5.3), 'le Rhône coupe le 45e parallèle entre les deux massifs');
  est('c5', 'coupe-b', 'le Massif central'); est('c5', 'coupe-c', 'le Rhône'); est('c5', 'plateau', 'un plateau'); est('c5', 'plaine', 'une plaine'); est('c5', 'vallee', 'une vallée'); est('c5', 'marche', (2800 - 1000) / 300 + ' heures');
  deLa('c5').forEach(function (q) { if (q.froid) dire(q.froid[2] - (q.froid[1] - q.froid[0]) / 1000 * 6 === q.froid[3] && nombre(rep(q)) === q.froid[3], 'c5 ' + q.id + ' : ' + rep(q)); });
  var parHauteur = [['alpes', 4806], ['pyrenees', 3298], ['central', 1886], ['jura', 1720], ['vosges', 1424]]; dire(q1('c5', 'hauts').suite.join() === 'massif:' + parHauteur[0][0] + ',massif:' + parHauteur[1][0], 'les deux plus hauts massifs'); dire(q1('c5', 'vignemale').bon === 'massif:pyrenees' && G.massifIci(G.X(-0.147), G.Y(42.774)).id === 'pyrenees', 'le Vignemale est dans les Pyrénées');
  var est3 = q1('c5', 'suisse').suite.map(function (s) { return G.centre(s)[1]; }); dire(est3[0] < est3[1] && est3[1] < est3[2], 'Vosges, Jura, Alpes : du nord au sud');

  titre('Grands : régions mystère');
  function pts(r) { return [].concat.apply([], r.polys.map(function (p) { var o = []; for (var i = 0; i < p.length; i += 2) o.push([p[i], p[i + 1]]); return o; })); }
  function distPolys(r, x, y) { return Math.min.apply(null, r.polys.map(function (p) { return G.distLigne(x, y, p.concat(p.slice(0, 2))); })); }
  function commun(a, b) { var n = 0; pts(a).forEach(function (p) { if (distPolys(b, p[0], p[1]) < 3) n++; }); return n >= 3; }
  var VOIS = {}; D.regions.forEach(function (r) { VOIS[r.id] = D.pays.filter(function (p) { return ['mco', 'jey', 'ggy'].indexOf(p.id) < 0 && commun(r, p); }).map(function (p) { return p.id; }).sort(); });
  var ATT = { ges: 'bel,che,deu,lux', hdf: 'bel', bfc: 'che', ara: 'che,ita', paca: 'ita', occ: 'and,esp', naq: 'esp', bre: '', nor: '', idf: '', pdl: '', cvl: '', cor: '' }; Object.keys(ATT).forEach(function (r) { dire(VOIS[r].join() === ATT[r], 'pays voisins de ' + r + ' : ' + (VOIS[r].join() || 'aucun') + ' (attendu ' + (ATT[r] || 'aucun') + ')'); });
  var MERS = {}; D.regions.forEach(function (r) { var o = {}; pts(r).forEach(function (p) { for (var a = 0; a < 8; a++) { var x = p[0] + 14 * Math.cos(a * Math.PI / 4), y = p[1] + 14 * Math.sin(a * Math.PI / 4); if (!G.regionIci(x, y) && !G.paysIci(x, y)) { var m = G.merIci(x, y); if (m) o[m] = (o[m] || 0) + 1; } } }); MERS[r.id] = Object.keys(o).filter(function (k) { return o[k] > 8; }).sort(); });
  function seule(id, f) { var l = D.regions.filter(function (r) { return f(r.id, VOIS[r.id], MERS[r.id]); }).map(function (r) { return r.id; }); dire(l.join() === id && q1('c6', 'n-' + id).bon === 'region:' + id, 'région mystère ' + id + ' : seule réponse possible (' + l.join() + ')'); }
  function a(t, x) { return t.indexOf(x) >= 0; } function dans(p, r) { var x = G.regionIci(p[0], p[1]); return !!x && x.id === r; }
  function pres(b, r) { var o = G.index['bouche:' + b], best = null, bd = 1e9; D.regions.forEach(function (x) { var d = distPolys(x, o.x, o.y); if (d < bd) { bd = d; best = x.id; } }); return dans(fin(b), r) && (dans([o.x, o.y], r) || best === r || b === 'seine'); }
  function traverse(f, r) { for (var i = 5; i < 95; i++) if (dans(G.surLigne(G.index['fleuve:' + f].pts, i / 100), r)) return true; return false; }
  seule('ges', function (r, v) { return v.length === 4; }); seule('bre', function (r, v, m) { return !v.length && a(m, 'manche') && a(m, 'atlantique'); }); seule('cvl', function (r, v, m) { return !v.length && !m.length && traverse('loire', r); }); seule('idf', function (r, v, m) { return !v.length && !m.length && dans(fin('marne'), r); });
  seule('occ', function (r, v, m) { return a(v, 'esp') && a(m, 'mediterranee'); }); seule('naq', function (r, v, m) { return a(v, 'esp') && a(m, 'atlantique'); }); seule('paca', function (r, v, m) { return a(v, 'ita') && a(m, 'mediterranee'); }); seule('ara', function (r, v, m) { return a(v, 'ita') && a(v, 'che') && !m.length; });
  seule('bfc', function (r, v) { return v.join() === 'che' && dans(debut('seine'), r); }); seule('hdf', function (r, v) { return v.join() === 'bel'; }); seule('nor', function (r) { return pres('seine', r); }); seule('pdl', function (r) { return pres('loire', r); });
  deLa('c6').forEach(function (q) {
    if (!q.survol) return; var A = V(q.survol[0]), B = V(q.survol[1]), o = [], c = {}; for (var i = 0; i <= 1000; i++) { var r = G.regionIci(A.x + (B.x - A.x) * i / 1000, A.y + (B.y - A.y) * i / 1000), k = r && r.id; if (!k) continue; c[k] = (c[k] || 0) + 1; if (o.indexOf(k) < 0) o.push(k); }
    dire(o.map(function (k) { return 'region:' + k; }).join() === q.suite.join() && o.every(function (k) { return c[k] >= 70; }), 'c6 ' + q.id + ' : ' + o.map(function (k) { return k + ' ' + Math.round(c[k] / 10) + ' %'; }).join(' > '));
  });

  titre('Grands : climats');
  // normales 1991-2020 (SOURCES.md) : janvier, juillet, pluie de juillet, pluie de l'année
  var N = { Brest: [7.1, 17.0, 70.7, 1230], Strasbourg: [2.8, 20.6, 71, 636], Nice: [9.6, 24.2, 13.6, 791], Chamonix: [-1.8, 16.8, 125, 1280] }, T = {}, tol = [0.6, 0.6, 6, 60];
  q1('c7', 'sec').figure.lignes.forEach(function (l) { T[l[0]] = l.slice(1).map(nombre); T[l[0]].forEach(function (v, i) { dire(Math.abs(v - N[l[0]][i]) <= tol[i], 'climat de ' + l[0] + ', colonne ' + (i + 1) + ' : ' + v + ' pour ' + N[l[0]][i]); }); });
  function mini(src, f) { return Object.keys(src).sort(function (x, y) { return f(src[x]) - f(src[y]); }); }
  [T, N].forEach(function (s, i) { var ou = i ? ' (vraies valeurs)' : ''; dire(mini(s, function (v) { return v[2]; })[0] === rep(q1('c7', 'sec')), 'juillet le plus sec' + ou + ' : Nice'); dire(mini(s, function (v) { return v[1] - v[0]; })[0] === rep(q1('c7', 'ecart')), 'le plus petit écart' + ou + ' : Brest'); });
  dire(T.Brest[3] === 2 * T.Strasbourg[3] && rep(q1('c7', 'double')) === 'Brest' && Math.abs(T.Nice[3] / T.Strasbourg[3] - 2) > 0.5, 'Brest reçoit deux fois plus de pluie que Strasbourg'); dire(T.Nice[1] - T.Nice[0] === 14 && T.Strasbourg[1] - T.Strasbourg[0] === 18 && T.Chamonix[1] - T.Chamonix[0] === 19, 'les écarts cités dans l’aide');
  est('c7', 'pourquoi', 'Elle est loin de l’océan'); dire(Math.abs(V('brest').lat - V('strasbourg').lat) < 0.3, 'Brest et Strasbourg sont à la même latitude'); est('c7', 'd-ocean', 'océanique'); est('c7', 'd-cont', 'continental'); est('c7', 'd-med', 'méditerranéen'); est('c7', 'd-mont', 'montagnard');
  var cote = {}; ['strasbourg', 'brest', 'bordeaux', 'nice'].forEach(function (v) { var d = 1e9, o = V(v); for (var x = 0; x < D.vue[0]; x += 8) for (var y = 0; y < D.vue[1]; y += 8) if (!G.regionIci(x, y) && !G.paysIci(x, y)) d = Math.min(d, Math.hypot(x - o.x, y - o.y)); cote[v] = d; }); dire(q1('c7', 'c-strasbourg').cibles.every(function (c) { return c === 'ville:strasbourg' || cote[c.slice(6)] < cote.strasbourg / 2; }), 'Strasbourg est la plus loin des mers : ' + JSON.stringify(cote).replace(/\.\d+/g, ''));
  dire(q1('c7', 'c-brest').cibles.every(function (c) { return V(c).lon >= V('brest').lon; }) && q1('c7', 'c-marseille').cibles.filter(function (c) { return V(c).lat < 44; }).length === 1, 'Brest est la plus à l’ouest, Marseille la seule au bord de la Méditerranée');

  titre('Grands : comparer les régions');
  // Insee, population au 1er janvier 2022 ; superficies (km²)
  var P = { 'Île-de-France': [12.36e6, 12012, 'idf'], 'Nouvelle-Aquitaine': [6113384, 84036, 'naq'], 'Bretagne': [3422845, 27208, 'bre'], 'Corse': [351276, 8680, 'cor'] }, F = {};
  function aireKm2(r) { return r.polys.reduce(function (s, p) { var a = 0, n = p.length / 2, my = 0; for (var i = 0; i < n; i++) { var j = (i + 1) % n; a += p[2 * i] * p[2 * j + 1] - p[2 * j] * p[2 * i + 1]; my += p[2 * i + 1] / n; } var lat = D.proj.nord - my / D.proj.k; return s + Math.abs(a) / 2 * 1.112 * 1.112 * Math.cos(lat * Math.PI / 180) / D.proj.cos; }, 0); }
  q1('c8', 'peuplee').figure.lignes.forEach(function (l) { var hab = nombre(l[1]) * (/million/.test(l[1]) ? 1e6 : 1), s = nombre(l[2].replace('km²', '')), v = P[l[0]]; F[l[0]] = [hab, s]; dire(Math.abs(hab / v[0] - 1) < 0.04 && Math.abs(s / v[1] - 1) < 0.02, l[0] + ' : ' + hab + ' hab. sur ' + s + ' km²'); var c = aireKm2(D.regions.filter(function (r) { return r.id === v[2]; })[0]); dire(Math.abs(c / v[1] - 1) < 0.05, '   superficie mesurée sur la carte : ' + Math.round(c) + ' km²'); });
  [['peuplee', function (v) { return -v[0]; }], ['grande', function (v) { return -v[1]; }], ['serres', function (v) { return -v[0] / v[1]; }], ['espace', function (v) { return v[0] / v[1]; }]].forEach(function (c) { dire(mini(F, c[1])[0] === rep(q1('c8', c[0])), 'c8 ' + c[0] + ' → ' + rep(q1('c8', c[0]))); });
  dire(D.regions.every(function (r) { return r.id === 'naq' || aireKm2(r) < aireKm2(D.regions.filter(function (x) { return x.id === 'naq'; })[0]); }), 'la Nouvelle-Aquitaine est la plus vaste des 13'); dire(F['Île-de-France'][0] === 2 * F['Nouvelle-Aquitaine'][0] && F['Nouvelle-Aquitaine'][1] === 7 * F['Île-de-France'][1], 'deux fois plus d’habitants, sept fois moins de place');
  dire(Math.round(F.Corse[0] / F.Corse[1] / 10) === 4 && Math.round(F['Nouvelle-Aquitaine'][0] / F['Nouvelle-Aquitaine'][1] / 10) === 7 && F['Île-de-France'][0] / F['Île-de-France'][1] === 1000, 'les densités citées : 40, 70 et 1 000');
  est('c8', 'double', 'deux fois plus'); est('c8', 'sept', '7 fois plus vaste'); est('c8', 'densite', String(20000 / 100)); est('c8', 'compare', 500 / 10 > 600 / 30 ? 'dans la vallée A' : '?'); est('c8', 'hivers', 'Il y fait froid et le sol est en pente');

  titre('Grands : latitude et longitude');
  function lit(t) { var x = /(\d+)° N, (\d+)° ([EO])/.exec(t); return [+x[1], x[3] === 'O' ? -x[2] : +x[2]]; }
  function loin(v, c) { return Math.hypot(V(v).lat - c[0], (V(v).lon - c[1]) * 0.7); }
  deLa('c9').forEach(function (q) {
    if (q.lot === 'l') { var c = lit(q.t); dire(Math.abs(V(q.bon).lat - c[0]) <= 0.55 && Math.abs(V(q.bon).lon - c[1]) <= 0.65, 'c9 ' + q.id + ' : ' + V(q.bon).lat + ' N, ' + V(q.bon).lon + ' E pour ' + c); q.cibles.forEach(function (x) { if (x !== q.bon) dire(loin(x, c) > 1.8, '   ' + x + ' est ailleurs (' + loin(x, c).toFixed(1) + ')'); }); }
    if (q.lot === 'i') { var b = lit(rep(q)), v = q.id.slice(2); dire(Math.abs(V(v).lat - b[0]) <= 0.55 && Math.abs(V(v).lon - b[1]) <= 0.65, 'c9 ' + q.id + ' → ' + rep(q)); q.choix.forEach(function (x) { if (x.id !== q.bon) dire(loin(v, lit(x.mot)) > 1.8, '   ' + x.mot + ' est faux'); }); }
  });
  est('c9', 'sud', 'B'); est('c9', 'ouest', 'à l’ouest de Greenwich'); est('c9', 'equateur', '0°'); est('c9', 'milieu', (41 + 51) / 2 + '° N');
  var lats = pts(D.regions.filter(function (r) { return r.id === 'cor'; })[0]).concat(pts(D.regions.filter(function (r) { return r.id === 'hdf'; })[0])).map(function (p) { return D.proj.nord - p[1] / D.proj.k; }); dire(Math.round(Math.min.apply(null, lats)) === 41 && Math.round(Math.max.apply(null, lats)) === 51, 'la métropole va de ' + Math.min.apply(null, lats).toFixed(1) + '° à ' + Math.max.apply(null, lats).toFixed(1) + '° N');

  titre('Grands : outre-mer');
  var UTC = { guadeloupe: -4, martinique: -4, guyane: -3, reunion: 4, mayotte: 3 }; Object.keys(UTC).forEach(function (k) { dire(M.HEURES[k] === UTC[k] - 1, k + ' : ' + M.HEURES[k] + ' h par rapport à Paris en hiver (UTC+1)'); });
  deLa('c10').forEach(function (q) {
    if (q.heure) dire(nombre(rep(q)) === q.heure[1] + UTC[q.heure[0]] - 1 && nombre(rep(q)) >= 0 && nombre(rep(q)) < 24, 'c10 ' + q.id + ' → ' + rep(q));
    if (q.avion) dire(nombre(rep(q)) === (q.avion[1] + q.avion[2] + UTC[q.avion[0]] - 1 + 24) % 24 && q.avion[3] === nombre(rep(q)), 'c10 ' + q.id + ' → ' + rep(q));
    if (q.coor) { var l = D.outremer.map(function (o) { return [o.id, Math.hypot(o.lat - q.coor[0], o.lon - q.coor[1])]; }).sort(function (x, y) { return x[1] - y[1]; }); dire(l[0][0] === q.bon && l[0][1] < 1 && l[1][1] > 5, 'c10 ' + q.id + ' → ' + l[0][0] + ' (la suivante est à ' + l[1][1].toFixed(0) + '°)'); }
    if (q.soleil) { var lo = q.suite.map(function (k) { return G.index['om:' + k].lon; }); dire(lo[0] > lo[1] && lo[1] > lo[2], 'c10 soleil : longitudes ' + lo.join(' > ')); }
  });
  est('c10', 'ete', 'à La Réunion'); est('c10', 'bresil', 'la Guyane');

  titre('Toutes premières étapes');
  var MILIEU = { nage: 'p-mer', neige: 'p-montagne', sable: 'p-mer', eau1: 'poisson', eau2: 'dauphin', terre1: 'vache', terre2: 'poule', haut: 'marmotte', ferme: 'p-campagne', rue: 'p-ville', haute: 'eiffel' };
  M[3].forEach(function (m) { m.questions.forEach(function (q) {
    var n = m.id + ' ' + q.id; dire(!!q.dit && !!q.bravo && q.dit.length <= 70 && q.aide.length <= 60, n + ' : tout est dit, en peu de mots');
    if (q.choix) { dire(q.choix.length === 2, n + ' : deux réponses'); if (/^Où est l/.test(q.t) && !MILIEU[q.id]) dire(q.t.indexOf(q.choix[0].mot) > 0 && q.bon === q.choix[0].id, n + ' : « ' + q.t + ' » → ' + q.bon); else dire(MILIEU[q.id] === q.bon, n + ' → ' + q.bon); }
    else dire(q.bon === { bateau: 'zone:mer', poisson: 'zone:mer', vache: 'zone:terre', maison: 'zone:terre' }[q.id], n + ' → ' + q.bon);
  }); });
};
