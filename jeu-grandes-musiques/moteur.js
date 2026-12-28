/* Le moteur des grandes musiques : lire une partition, la transformer, savoir où l'on en est. Rien ne sonne ici (voir son.js), tout se calcule sans écran.
 * Une voix s'écrit « 60+64/2 » : les notes (numéros MIDI, 60 = do du milieu) et la durée en pas. Quatre pas font une noire. « -/4 » est un silence. Une percussion met un mot à la place du nombre : « haut/2 ».
 * lire(m) rend { voix: [{ id, nom, timbre, vol, ev: [{ t, d, n: [notes], i }] }], fin } ; t et d en pas. */
(function (racine) {
  'use strict';
  var G = {}, NOMS = ['do', 'do dièse', 'ré', 'mi bémol', 'mi', 'fa', 'fa dièse', 'sol', 'la bémol', 'la', 'si bémol', 'si'];
  G.nom = function (m) { return NOMS[((m % 12) + 12) % 12]; };
  G.hz = function (m) { return 440 * Math.pow(2, (m - 69) / 12); };
  G.suite = function (s) {
    var t = 0, l = [], k = 0;
    s.trim().split(/\s+/).forEach(function (x) { if (!x) return; var p = x.split('/'), d = +p[1]; if (!(d > 0)) throw new Error('durée : ' + x); if (p[0] !== '-') l.push({ t: t, d: d, n: p[0].split('+').map(function (q) { return /^\d+$/.test(q) ? +q : q; }), i: k++ }); t += d; });
    l.fin = t; return l;
  };
  G.lire = function (m) {
    if (m.lu) return m.lu; var f = 0, v = m.voix.map(function (x) { var l = G.suite([].concat(x.s)[0]); [].concat(x.s).slice(1).forEach(function (q) { var b = G.suite(q), fin = Math.max(l.fin, b.fin); l = l.concat(b).sort(function (y, z) { return y.t - z.t; }); l.fin = fin; }); l.forEach(function (e, i) { e.i = i; }); f = Math.max(f, l.fin); return { id: x.id, nom: x.nom, timbre: x.timbre, vol: x.vol, ev: l }; });
    return (m.lu = { voix: v, fin: m.fin || f });
  };
  // la force écrite, entre 0 et 1 : des points [pas, force] reliés par des droites
  G.force = function (m, t) { var l = m.nuances, i; if (t <= l[0][0]) return l[0][1]; for (i = 1; i < l.length; i++) if (t <= l[i][0]) return l[i - 1][1] + (l[i][1] - l[i - 1][1]) * (t - l[i - 1][0]) / (l[i][0] - l[i - 1][0]); return l[l.length - 1][1]; };
  // la vitesse écrite : la même chose, 1 = la vitesse de départ
  G.allure = function (m, t) { return m.allures ? G.force({ nuances: m.allures }, t) : 1; };
  G.pas = function (m, t) { return 15 / (m.tempo * G.allure(m, t)); };      // la durée d'un pas, en secondes
  G.duree = function (m, a, b) { var s = 0, t; for (t = a || 0; t < (b === undefined ? G.lire(m).fin : b); t++) s += G.pas(m, t); return s; };
  G.tenue = function (m, t, d) { var s = 0, f = t + d, a = t, b; while (a < f - 1e-6) { b = Math.min(f, Math.floor(a + 1e-6) + 1); s += (b - a) * G.pas(m, a); a = b; } return s; };      // la longueur d'une note, en secondes : si la musique s'arrête sous elle (un point d'orgue), la note attend aussi
  // le poids d'un temps : le premier de la mesure s'appuie
  G.poids = function (m, t) { var a = m.appuis || [0], q = ((t - (m.levee || 0)) % m.mesure + m.mesure) % m.mesure; return a.indexOf(q) === 0 ? 1.08 : a.indexOf(q) > 0 ? 1.03 : 0.95; };

  /* ---------- réécrire ---------- */
  // h : hauteurs { classe: demi-tons }, appliquées à partir de la note de base ; les percussions ne bougent pas
  G.teinter = function (n, base, table) { if (typeof n !== 'number') return n; var c = ((n - base) % 12 + 12) % 12; return n + (table[c] || 0); };
  var FORMES = {
    droit: function (ev, p) { return ev.map(function (e) { var t = Math.floor(e.t / p) * p; return { t: t, d: e.d, n: e.n, i: e.i }; }).filter(function (e, i, l) { return !i || l[i - 1].t !== e.t; }).map(function (e, i, l) { return { t: e.t, d: Math.min(p, l[i + 1] ? l[i + 1].t - e.t : p), n: e.n, i: e.i }; }); },
    // toutes les notes d'un groupe jouées ensemble
    bloc: function (ev, p) { var l = [], g = {}; ev.forEach(function (e) { var t = Math.floor(e.t / p) * p; if (!g[t]) { g[t] = { t: t, d: p, n: [], i: e.i }; l.push(g[t]); } e.n.forEach(function (n) { if (g[t].n.indexOf(n) < 0) g[t].n.push(n); }); }); return l; }
  };
  // o : { teinte: true, forme: true, notes: { indice: demi-tons } } ; m.changer dit ce que cela veut dire pour ce morceau
  G.transformer = function (m, o) {
    var L = G.lire(m), c = m.changer; o = o || {};
    return { fin: L.fin, voix: L.voix.map(function (v) {
      var ev = v.ev; if (o.forme && c.forme && c.forme.voix.indexOf(v.id) >= 0) ev = FORMES[c.forme.genre](ev, c.forme.pas);
      ev = ev.map(function (e) {
        var n = e.n; if (o.teinte && c.table) n = n.map(function (x) { return G.teinter(x, c.base, c.table); });
        if (o.notes && v.id === c.voix && o.notes[e.i]) n = n.map(function (x) { return typeof x === 'number' ? x + o.notes[e.i] : x; });
        return { t: e.t, d: e.d, n: n, i: e.i };
      }); return { id: v.id, nom: v.nom, timbre: v.timbre, vol: v.vol, ev: ev };
    }) };
  };
  G.voix = function (m, id) { return G.lire(m).voix.filter(function (v) { return v.id === id; })[0]; };
  // un bout d'une voix : les notes qui commencent entre a et b
  G.bout = function (ev, a, b) { return ev.filter(function (e) { return e.t >= a && e.t < b; }); };
  G.haut = function (e) { return e.n[e.n.length - 1]; };

  /* ---------- lever la main ---------- */
  // appuis : les instants touchés ; retours : les débuts attendus. On a deux secondes et demie ; un peu d'avance est permise.
  G.mains = function (m, retours, touches) {
    var pris = {}, justes = 0, trop = 0;
    touches.forEach(function (t) { var k = -1; retours.forEach(function (r, i) { if (!pris[i] && G.duree(m, Math.min(r, t), Math.max(r, t)) <= (t < r ? 0.6 : 3.2)) k = i; }); if (k >= 0) { pris[k] = 1; justes++; } else trop++; });
    return { justes: justes, trop: trop, sur: retours.length, pris: pris };
  };
  if (typeof module === 'object' && module.exports) module.exports = G; else racine.Moteur = G;
})(typeof window !== 'undefined' ? window : this);
