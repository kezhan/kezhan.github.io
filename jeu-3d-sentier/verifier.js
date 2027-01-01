#!/usr/bin/env node
// node jeu-3d-sentier/verifier.js : les fichiers du jeu, puis 60 étapes jouées sans écran. Chaque réponse est recalculée ici ;
// un calcul déjà su ne rapporte rien, une erreur facile coûte, et ce que l'écran affiche est ce que le livre inscrit. Code 1 si un souci.
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm'), D = __dirname, n = 0, ko = 0;
function ok(v, t) { n++; if (!v) { ko++; console.log('  ECHEC ' + t); } }
function lire(f) { return fs.readFileSync(path.join(D, f), 'utf8'); }

// --- les fichiers ---
var html = lire('index.html'), jeu = lire('jeu.js'), monde = lire('monde.js');
(html.match(/(?:src|href)="([^"#]+)"/g) || []).forEach(function (m) { var u = m.replace(/^\w+="|"$/g, '').split('?')[0]; if (/^data:/.test(u)) return; ok(fs.existsSync(path.join(D, u)), 'fichier absent : ' + u); });
(monde.match(/from '([^']+)'/g) || []).forEach(function (m) { ok(fs.existsSync(path.join(D, m.slice(6, -1))), 'module absent : ' + m); });
(jeu.match(/\$\('(\w+)'\)/g) || []).forEach(function (m) { var id = m.slice(3, -2); ok(html.indexOf('id="' + id + '"') > 0, 'élément absent de la page : ' + id); });
var glb = fs.readFileSync(path.join(D, 'modeles/decor.glb')), noms = JSON.parse(glb.slice(20, 20 + glb.readUInt32LE(12))).nodes.map(function (x) { return x.name; });
['herbe', 'roche', 'arbre', 'sapin', 'champignon', 'fleur', 'pierre', 'nuage', 'coffre', 'couvercle', 'mat'].forEach(function (x) { ok(noms.indexOf(x) >= 0, 'modèle absent : ' + x); });
ok(/href="\.\.\/jeux\/"/.test(html), 'lien de retour'); ok(!/\d [:;!?]/.test(html), 'espaces avant la ponctuation');

// --- les étapes ---
function joueur(age) {
  function Storage() { } var m = {}, P = Storage.prototype, s = new Storage();
  P.getItem = function (k) { return Object.prototype.hasOwnProperty.call(m, k) ? m[k] : null; }; P.setItem = function (k, v) { m[k] = String(v); }; P.removeItem = function (k) { delete m[k]; }; P.key = function (i) { return Object.keys(m)[i] || null; }; Object.defineProperty(P, 'length', { get: function () { return Object.keys(m).length; } });
  m['joueurs-v1'] = JSON.stringify({ actif: 'jessai', liste: [{ id: 'jessai', nom: 'Essai', perso: 'renard', couleur: '#e2543b', age: String(age), tenue: {} }] });
  m['joueurs-compte-jessai'] = JSON.stringify({ report: { n: 0, jeu: 40, plus: 0, moins: 0 }, lignes: [] });
  var el = function () { return { style: {}, children: [{}, {}], lastChild: {}, querySelector: function () { return el(); }, classList: { add: function () {}, remove: function () {}, toggle: function () {}, contains: function () { return false; } }, setAttribute: function () {}, appendChild: function () {}, remove: function () {} }; };
  var w = { localStorage: s, Storage: Storage, Date: Date, Math: Math, JSON: JSON, console: console, setTimeout: function () {}, clearTimeout: function () {}, location: { pathname: '/jeu-3d-sentier/', protocol: 'http:', search: '', href: 'http://x/jeu-3d-sentier/' }, navigator: {}, addEventListener: function () {}, document: { cookie: '', readyState: 'complete', addEventListener: function () {}, querySelector: function () { return null; }, querySelectorAll: function () { return []; }, getElementById: function () { return null; }, createElement: el, documentElement: el(), head: el(), body: el() } };
  w.window = w; vm.createContext(w); ['joueurs.js', 'calcul.js'].forEach(function (f) { vm.runInContext(fs.readFileSync(path.join(D, '../joueurs', f), 'utf8'), w); }); w.Joueurs.annoncer = function () {}; return w;      // le mot « niveau supérieur » se place d'après l'écran : il n'y en a pas ici
}
var X = require('../joueurs/outils/recalcul.js');      // la réponse, retrouvée depuis le texte affiché, par un autre calcul
var retrouves = 0, vus = 0;
[3, 5, 7, 9, 12].forEach(function (age) {
  var w = joueur(age), J = w.Joueurs, C = w.Calcul, premiers = 0, derniers = 0;
  for (var e = 0; e < 12; e++) {
    var avant = J.compte('jessai').solde, plus = 0, moins = 0;
    for (var i = 0; i < 10; i++) {
      var q = C.suivante('jessai'), c = X.juger(q), faux = i === 4 && e % 3 === 0; vus++;
      ok(q.texte && q.oral && q.aide && isFinite(q.bon), age + ' ans : question incomplète ' + JSON.stringify(q));
      if (c !== null) { retrouves++; ok(c, age + ' ans : ' + q.texte + ' ' + q.suite + ' ne donne pas ' + q.bon); }
      var r = C.repondre('jessai', q, !faux, 3000);
      if (faux) { ok(r.points <= 0 && r.points >= (age < 6 ? -1 : -3), age + ' ans : une erreur donne ' + r.points); moins -= r.points; } else { ok(r.points === q.gain, age + ' ans : annoncé ' + q.gain + ', donné ' + r.points); plus += r.points; }
    }
    var s = C.solder('jessai'), k = J.compte('jessai'); ok(s.gagne === plus && s.perdu === moins && k.solde === avant + plus - moins && k.juste, age + ' ans : le livre dit ' + JSON.stringify(s) + ', attendu +' + plus + ' −' + moins);
    if (e === 0) premiers = plus; if (e === 11) derniers = plus;
  }
  console.log('  ok    ' + age + ' ans : +' + premiers + ' à la première étape, +' + derniers + ' à la douzième');
});
var w7 = joueur(9); for (var i = 0; i < 40; i++) { w7.Calcul.dit(6, '+', 5, true, 1500); w7.Calcul.dit(6, '+', 3, true, 1500); }
var a = w7.Calcul.habiller(w7.Calcul.classer(6, '+', 5), { a: 6, o: '+', b: 5 }), b = w7.Calcul.repondre('jessai', a, true, 1500); ok(b.points === 0, '6 + 5 déjà su ne doit plus rien rapporter : ' + b.points);
var f = w7.Calcul.repondre('jessai', w7.Calcul.habiller(w7.Calcul.classer(6, '+', 5), { a: 6, o: '+', b: 5 }), false, 1500); ok(f.points < 0, '6 + 5 faux quand on le sait doit coûter : ' + f.points);
ok(retrouves === vus, 'réponses retrouvées par un autre calcul : ' + retrouves + ' sur ' + vus);

// --- les enquêtes de la forêt : chaque réponse est refaite ici à partir de la scène et des lignes montrées, jamais à partir de la formule du jeu
var hf = lire('foret.html'), eq = lire('enquetes.js'), fo = lire('foret.js');
(hf.match(/(?:src|href)="([^"#]+)"/g) || []).forEach(function (m) { var u = m.replace(/^\w+="|"$/g, '').split('?')[0]; if (!/^data:/.test(u)) ok(fs.existsSync(path.join(D, u)), 'foret.html, fichier absent : ' + u); });
(eq + fo).replace(/from '([^']+)'/g, function (m, u) { ok(fs.existsSync(path.join(D, u)), 'module absent : ' + u); }); (eq.match(/\$\('(\w+)'\)/g) || []).forEach(function (m) { var id = m.slice(3, -2); ok(hf.indexOf('id="' + id + '"') > 0, 'élément absent de foret.html : ' + id); });
var sansBlanc = function (t) { return String(t).replace(/[\u00a0\u202f ]/g, ''); }, nombre = function (t) { var m = sansBlanc(t).replace(',', '.').match(/\d+(\.\d+)?/); return m ? +m[0] : NaN; }, pres = function (a, b) { return Math.abs(a - b) < 1e-6; };
var ligne = function (q, mot) { var l = q.lignes.find(function (x) { return x[0].indexOf(mot) >= 0; }); return l ? nombre(l[1]) : NaN; }, minutes = function (t) { var m = sansBlanc(t).match(/^(\d+)h(\d+)?/); return +m[1] * 60 + +(m[2] || 0); };
var VENTS = ['au nord', 'au nord-est', 'à l’est', 'au sud-est', 'au sud', 'au sud-ouest', 'à l’ouest', 'au nord-ouest'];
var azimut = function (a, b) { var dx = b[0] - a[0], dn = a[1] - b[1], m = Math.max(Math.abs(dx), Math.abs(dn)); if (!m || (dx && dn && Math.abs(dx) !== Math.abs(dn))) return -1; return ['0,1', '1,1', '1,0', '1,-1', '0,-1', '-1,-1', '-1,0', '-1,1'].indexOf(dx / m + ',' + dn / m) * 45; };      // par les pas sur la grille, sans arc tangente
var hautDe = function (B, p) { return B.reduce(function (s, b) { var l = p[0] < b.u ? b.g : b.d; return s + b.h * Math.exp(-Math.pow((p[0] - b.u) / l, 2) - Math.pow((p[1] - b.v) / b.p, 2)); }, 0); };
/** Toutes les promenades, énumérées une à une. */
var compte = function (b, ferme, retour) { var n = 0; (function va(i, pris) { if (i === b.length) { if (!retour) { n++; return; } (function rev(j) { if (j < 0) { n++; return; } for (var k = 0; k < b[j]; k++) if (k !== pris[j]) rev(j - 1); })(b.length - 1); return; } for (var k = 0; k < b[i]; k++) if (i || k !== ferme) va(i + 1, pris.concat(k)); })(0, []); return n; };
var colle = function (A, B) { var l = []; for (var o = 0; o <= B.length - 3; o++) { var bon = true; for (var j = 0; j < B.length; j++) if (j >= o && j - o < A.length && B[j] !== A[j - o]) bon = false; if (bon) l.push(o); } return l; };
// la bonne réponse, refaite : un nombre, ou pour un choix la fonction qui dit si un texte est vrai
var REFAIT = {
  pas: function (q, k, s) {
    if (k === 'poteaux') { var c = 0; for (var d = 0; d <= s.poteaux.L; d += s.poteaux.E) if (!(s.poteaux.boucle && d === s.poteaux.L)) c++; return c; }
    var T = s.dbl ? s.traces.filter(function (t) { return t.pied === 'gauche'; }) : s.traces, bonds = T.length - 1, lg = Math.round((T[T.length - 1].x - T[0].x) * 1000) / 10; ok(pres(lg, s.D * 100), 'les empreintes ne vont pas d’un piquet à l’autre'); for (var i = 1; i < T.length; i++) ok(Math.abs((T[i].x - T[i - 1].x) * 100 - lg / bonds) < .2, 'des pas inégaux');
    return k === 'compte' ? bonds : k === 'long' ? lg / bonds : k === 'loin' ? ligne(q, 'pont') * lg / bonds / 100 : ligne(q, 'source') * 100 / (lg / bonds);
  },
  sommets: function (q, k, s) {
    s.reperes.forEach(function (r) { ok(azimut(s.moi, r.p) === r.cap, 'un repère n’est pas dans la direction affichée'); }); var r = s.reperes.find(function (x) { return x.id === (q.d.id || 'tour'); });
    if (k === 'place') { var l = []; for (var x = 0; x < 6; x++) for (var y = 0; y < 5; y++) if (s.reperes.every(function (r) { return azimut([x, y], r.p) === r.cap; })) l.push(x + ',' + y); ok(l.length === 1, 'plusieurs croisements possibles : ' + l); return l[0]; }
    var a = k === 'vise' ? azimut(s.moi, r.p) : azimut(r.p, s.moi); return s.deg ? a : function (t) { return sansBlanc(t.toLowerCase().replace(' de la tour', '')) === sansBlanc(VENTS[a / 45]); };
  },
  chemins: function (q, k, s) { return compte(s.brins, k === 'ferme' ? s.ferme : -1, k === 'retour'); },
  courbes: function (q, k, s) {
    var ep = ligne(q, 'suivante'), dr = function (id) { var h = hautDe(s.bosses, s.drapeaux.find(function (d) { return d.id === id; }).p); ok(Math.abs(h - Math.round(h)) < 1e-4, 'un drapeau n’est pas sur une courbe'); return Math.round(h); };
    if (k === 'alt') return ligne(q, 'épaisse') + (dr('rouge') - 1) * ep; if (k === 'ecart') return (dr('rouge') - dr('bleu')) * ep;
    if (k === 'raide') { var l = s.sentiers.map(function (t) { var a = hautDe(s.bosses.slice(0, 1), t.p[0]), b = hautDe(s.bosses.slice(0, 1), t.p[1]); return [t.id, (b - a) / Math.hypot(t.p[1][0] - t.p[0][0], t.p[1][1] - t.p[0][1])]; }).sort(function (a, b) { return b[1] - a[1]; }); ok(l[0][1] > l[1][1] * 1.2, 'deux sentiers presque aussi raides'); return function (t) { return t.toLowerCase().indexOf(l[0][0]) >= 0; }; }
    return function (t, r) { var e = 0; for (var u = -8; u <= 8; u += 2) for (var v = -6; v <= 6; v += 2) e = Math.max(e, Math.abs(hautDe(r[2], [u, v]) - hautDe(s.bosses, [u, v]))); ok(e === 0 || e > 1, 'une fausse carte trop ressemblante'); return e === 0; };
  },
  lacets: function (q, k, s) { if (s.zig) ok(Math.abs(Math.hypot(s.large, s.d / s.zig.N) - s.zig.L) < .6, 'le dessin des lacets n’est pas à l’échelle'); return k === 'pente' ? s.h / s.d * 100 : k === 'long' ? s.zig.N * s.zig.L : k === 'douce' ? s.h / (s.zig.N * s.zig.L) * 100 : k === 'dessine' ? ligne(q, 'montée') / (ligne(q, 'permise') / 100) : function (t) { return /^Aucun/.test(t); }; },
  temps: function (q, k, s, tous) {
    var U = 0; s.points.forEach(function (p, i) { if (i) U += Math.max(0, p.alt - s.points[i - 1].alt); }); var km = tous.reduce(function (a, x) { return a || ligne(x, 'le sentier') || 0; }, 0), tu = U / 300 * 60, tk = km / 4 * 60, tot = km ? Math.max(tu, tk) + Math.min(tu, tk) / 2 : tu;
    return k === 'monte' ? U : k === 'heures' ? U / 300 : k === 'minutes' ? tu : k === 'plat' ? tk : k === 'reunit' ? tot : function (t) { return minutes(t) + tot === q.d.nuit && sansBlanc(q.dit).indexOf('tombeà' + q.d.nuit / 60 + 'h') > 0; };
  },
  croix: function (q, k, s) { var couvre = function (h) { return h * s.bras / s.baton; }; return k === 'pres' ? function (t) { return /petit/.test(t); } : k === 'recule' ? couvre(s.h) : k === 'tombe' ? function (t) { return /^Oui/.test(t) === (s.h >= s.cab); } : s.D * s.baton / s.bras; },
  tour: function (q, k, s) { if (k === 'combien') return function (t) { var n = Math.PI * s.d / s.d; return /petit bout/.test(t) && nombre(t) === Math.floor(n); }; if (k === 'tour') return s.d * 3.14; if (k === 'large') return s.tour / (q.virgule || /3,14/.test(JSON.stringify(q.lignes)) ? 3.14 : 3); if (k === 'enfants') { var c = 0; while (c * s.bras < s.G) c++; return c; } return s.tour / ligne(q, 'un an'); },
  anneaux: function (q, k, s) {
    if (k === 'mince') { var m = Math.min.apply(null, s.A), l = s.A.filter(function (w) { return w === m; }); ok(l.length === 1, 'deux anneaux minces'); return s.fin - (s.A.length - 1 - s.A.indexOf(m)); }
    var o = colle(s.A, s.B); ok(o.length === 1, 'les deux bois collent à ' + o.length + ' endroits'); if (k === 'glisse') return o[0]; ok(s.colle === o[0], 'la poutre est mal posée'); var coeur = s.fin - s.A.length + 1, ne = coeur - o[0]; return k === 'naissance' ? ne : ne + s.B.length - 1;
  },
  pin: function (q, k, s, tous, G) {
    if (k === 'suite') { var t = sansBlanc(q.lignes[0][1]).split(','); if (q.d.arr) { var v = t.filter(function (x) { return /^\d/.test(x); }).map(function (x) { return parseInt(x, 10); }); return v[1] - v[0]; } var S = t.filter(function (x) { return /^\d/.test(x); }).map(Number), trous = t.length - S.length; for (var i = 2; i < S.length; i++) ok(S[i] === S[i - 1] + S[i - 2], 'la suite montrée est fausse'); while (trous--) S.push(S[S.length - 1] + S[S.length - 2]); return S[S.length - 1]; }
    // les spirales, retrouvées sur le dessin : les deux écailles les plus proches d'une écaille, une de chaque côté, donnent les deux familles
    var P = G.PIN[s.nom], i0 = 20, e0 = G.ecaille(P, i0), d = []; for (var j = i0 + 1; j < P.n; j++) { var e = G.ecaille(P, j); d.push([j - i0, Math.hypot(e.r * Math.cos(e.a) - e0.r * Math.cos(e0.a), e.r * Math.sin(e.a) - e0.r * Math.sin(e0.a))]); } d.sort(function (a, b) { return a[1] - b[1]; }); var f = [d[0][0], d[1][0]].sort(function (a, b) { return a - b; });
    ok(f.indexOf(s.famille) >= 0, 'pomme de pin : on voit les familles ' + f + ', la question porte sur ' + s.famille); if (k === 'numeros') { var N = s.numeros; for (i = 1; i < N.length; i++) ok(N[i] - N[i - 1] === s.famille, 'numéros hors de la spirale'); ok(N[N.length - 1] < P.n, 'écaille absente'); return N[2] + (N.length - 3) * (N[1] - N[0]); } return k === 'sens1' ? f[1] : f[0];
  }
};
import('data:text/javascript;base64,' + Buffer.from(lire('grands.js')).toString('base64')).then(function (G) {
  var total = 0; ok(G.ENQUETES.length === 10, 'dix enquêtes');
  G.ENQUETES.forEach(function (e) {
    ['titre', 'question', 'retenir', 'vrai'].forEach(function (k) { ok(e[k] && e[k].length > 5, e.id + ' : ' + k + ' manque'); }); ok(G.FAMILLES[e.famille], e.id + ' sans famille');
    for (var nv = 1; nv <= 4; nv++) {
      var vus = {}, ou = e.id + ' niveau ' + nv;
      for (var t = 0; t < 150; t++) e.tours(nv, Math.random).forEach(function (q, i, tous) {
        total++; var k = q.d.k, w = ou + ', ' + k + ' : ', r; try { r = REFAIT[e.id](q, k, q.scene, tous, G); } catch (x) { ok(false, w + x.message); return; }
        ok(q.dit && q.fait && q.scene && q.scene.lieu, w + 'question incomplète'); ok(!/undefined|NaN|null|\d\.\d/.test([q.dit, q.fait, (q.aide && q.aide.pres) || q.aide || '', JSON.stringify(q.lignes)].join(' ')), w + 'texte abîmé ' + q.dit + q.fait);
        if (q.t === 'choix') { var b = q.rep.filter(function (x) { return !x[1]; }), v = q.rep.filter(function (x) { return r(x[0], x); }); ok(b.length === 1 && v.length === 1 && b[0] === v[0], w + 'le choix juste n’est pas ' + (b[0] && b[0][0])); ok(new Set(q.rep.map(function (x) { return x[2] ? JSON.stringify(x[2]) : x[0]; })).size === q.rep.length, w + 'deux choix pareils'); vus[k] = (vus[k] || new Set()).add(b[0][0]); return; }
        var bon = q.t === 'place' ? q.bon.join(',') : q.bon; ok(q.t === 'place' ? bon === r : pres(bon, r), w + 'le jeu dit ' + bon + ', la scène dit ' + r); vus[k] = (vus[k] || new Set()).add(bon);
        if (q.t === 'calcul') { ok(bon > 0 || e.id === 'sommets', w + 'réponse nulle'); ok(String(bon).replace('.', '').length <= 6, w + 'réponse trop longue'); ok(sansBlanc(q.fait).indexOf(String(bon).replace('.', ',')) >= 0, w + 'l’explication ne contient pas ' + bon); ok(!(bon in q.pieges), w + 'la bonne réponse est un piège'); ok(!new RegExp('(^|[^\\d,])' + String(bon).replace('.', ',') + '($|[^\\d,m]|min)').test(sansBlanc(q.aide)) || bon < 15 || /degrés/.test(q.unite), w + 'l’aide donne la réponse : ' + q.aide); }
      });
      Object.keys(vus).forEach(function (k) { if (['compte', 'long', 'loin', 'poteaux', 'place', 'trois', 'alt', 'monte', 'hauteur', 'recule', 'large', 'age', 'mince', 'coupe', 'numeros', 'dessine'].indexOf(k) >= 0) ok(vus[k].size >= 3, ou + ', ' + k + ' : toujours les mêmes réponses (' + vus[k].size + ')'); });
    }
  });
  console.log('  ok    enquêtes de la forêt : ' + total + ' questions refaites à partir de leur scène');
  console.log(n + ' contrôles (' + retrouves + ' réponses recalculées sur ' + vus + '), ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
}).catch(function (e) { console.log(e); process.exit(1); });
