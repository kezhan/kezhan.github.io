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
  var el = function () { return { style: {}, classList: { add: function () {} }, setAttribute: function () {}, appendChild: function () {}, remove: function () {} }; };
  var w = { localStorage: s, Storage: Storage, Date: Date, Math: Math, JSON: JSON, console: console, setTimeout: function () {}, clearTimeout: function () {}, location: { pathname: '/jeu-3d-sentier/', protocol: 'http:', search: '', href: 'http://x/jeu-3d-sentier/' }, navigator: {}, addEventListener: function () {}, document: { cookie: '', readyState: 'complete', addEventListener: function () {}, querySelector: function () { return null; }, querySelectorAll: function () { return []; }, getElementById: function () { return null; }, createElement: el, documentElement: el(), head: el(), body: el() } };
  w.window = w; vm.createContext(w); ['joueurs.js', 'calcul.js'].forEach(function (f) { vm.runInContext(fs.readFileSync(path.join(D, '../joueurs', f), 'utf8'), w); }); return w;
}
function calcule(q) {      // la réponse, retrouvée depuis le texte affiché
  var t = q.texte.replace(/[\s\u202f\u00a0]/g, '').replace(/−/g, '-').replace(/×/g, '*').replace(/÷/g, '/').replace(/,(?=\d)/g, '.');
  if (/=/.test(t) && /\?/.test(t)) { var c = t.split('='); return /^[-\d.+*/?()]+$/.test(t.replace('=', '')) ? { trou: c } : null; }
  return /^[-\d.+*/()]+$/.test(t) && /[+*/-]/.test(t.slice(1)) ? { valeur: Function('return ' + t.replace(/([+*/-])(-\d+(?:\.\d+)?)/g, '$1($2)'))() } : null;
}
var retrouves = 0, vus = 0;
[3, 5, 7, 9, 12].forEach(function (age) {
  var w = joueur(age), J = w.Joueurs, C = w.Calcul, premiers = 0, derniers = 0;
  for (var e = 0; e < 12; e++) {
    var avant = J.compte('jessai').solde, plus = 0, moins = 0;
    for (var i = 0; i < 10; i++) {
      var q = C.suivante('jessai'), c = calcule(q), faux = i === 4 && e % 3 === 0; vus++;
      ok(q.texte && q.oral && q.aide && isFinite(q.bon), age + ' ans : question incomplète ' + JSON.stringify(q));
      if (c) { retrouves++; if ('valeur' in c) ok(Math.abs(c.valeur - q.bon) < 1e-9, age + ' ans : ' + q.texte + ' donne ' + c.valeur + ', pas ' + q.bon); else { var g = c.trou.map(function (x) { return Function('return ' + x.replace('?', '(' + q.bon + ')'))(); }); ok(Math.abs(g[0] - g[1]) < 1e-9, age + ' ans : ' + q.texte + ' avec ' + q.bon); } }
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
ok(retrouves > vus / 3, 'réponses retrouvées par un autre calcul : ' + retrouves + ' sur ' + vus);
console.log(n + ' contrôles (' + retrouves + ' réponses recalculées sur ' + vus + '), ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
