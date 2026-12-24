#!/usr/bin/env node
// node joueurs/verifier.js : la comptabilité, le changement de joueur et la détection des réussites, sans navigateur. Code 1 à la moindre erreur.
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm'), X = require('./outils/recalcul.js'), R = path.join(__dirname, '..'), n = 0, ko = 0;
function ok(v, t) { n++; if (!v) { ko++; console.log('✗ ' + t); } }
function page(chemin, donnees, cookies) {
  function Storage() { } var m = donnees || new Map(), S = new Storage();
  Storage.prototype.getItem = function (k) { return m.has(String(k)) ? m.get(String(k)) : null; }; Storage.prototype.setItem = function (k, v) { m.set(String(k), String(v)); }; Storage.prototype.removeItem = function (k) { m.delete(String(k)); };
  Storage.prototype.key = function (i) { return Array.from(m.keys())[i]; }; Object.defineProperty(Storage.prototype, 'length', { get: function () { return m.size; } });
  var doc = { title: 'Le jeu d’essai', readyState: 'complete', documentElement: { setAttribute: function () { }, appendChild: function () { } }, createElement: function () { return {}; }, querySelectorAll: function () { return []; }, addEventListener: function () { }, currentScript: { src: 'https://x.fr/joueurs/joueurs.js' }, body: null }, pot = cookies || {}, h = { t: Date.UTC(2026, 11, 24, 12) }, files = [];
  Object.defineProperty(doc, 'cookie', { get: function () { return Object.keys(pot).map(function (k) { return k + '=' + pot[k]; }).join('; '); }, set: function (c) { var a = c.split('; '), i = a[0].indexOf('='); if (/max-age=0/.test(c)) delete pot[a[0].slice(0, i)]; else pot[a[0].slice(0, i)] = a[0].slice(i + 1); } });
  function D(x) { return arguments.length ? new Date(x) : new Date(h.t); } D.now = function () { return h.t; }; D.UTC = Date.UTC;
  var w = { localStorage: S, document: doc, location: { pathname: chemin, protocol: 'https:', reload: function () { w.recharge = 1; } }, navigator: {}, Storage: Storage, Date: D, Math: Math, JSON: JSON, console: console, addEventListener: function () { }, setTimeout: function (f) { files.push(f); return files.length; }, clearTimeout: function (i) { files[i - 1] = null; } };
  w.window = w; vm.createContext(w); ['joueurs.js', 'calcul.js'].forEach(function (x) { vm.runInContext(fs.readFileSync(path.join(__dirname, x), 'utf8'), w); });
  return { J: w.Joueurs, C: w.Calcul, S: S, m: m, pot: pot, avance: function (ms) { h.t += ms; }, files: function () { files.splice(0).forEach(function (f) { if (f) f(); }); } };
}
// 1. deux joueurs, chacun ses parties ; ce qui n'est pas un jeu ne bouge pas
var m = new Map([['metro-v1', '{"a":1}'], ['ec-porte:session', 'pro'], ['academia.v1', 'aca']]), p = page('/joueurs/', m), J = p.J;
var a = J.creer({ nom: ' <b>Léo ', perso: 'chat', couleur: J.COULEURS[1], age: '4' }); ok(a && a.nom === 'bLéo' && m.get('metro-v1') === '{"a":1}', 'le premier joueur garde les parties déjà là');
p.avance(5000); var b = J.creer({ nom: 'Mia', perso: 'lion', couleur: J.COULEURS[2], age: '7' }); ok(!m.has('metro-v1') && J.actif().id === b.id, 'le deuxième commence neuf'); p.S.setItem('metro-v1', 'mia');
J.choisir(a.id); ok(m.get('metro-v1') === '{"a":1}', 'le premier retrouve ses parties'); J.choisir(b.id); ok(m.get('metro-v1') === 'mia' && m.get('ec-porte:session') === 'pro' && m.get('academia.v1') === 'aca', 'le deuxième aussi, le reste du site est intact');
// une coupure au milieu du rangement se termine au chargement suivant
m.set('joueurs-transit', JSON.stringify({ de: b.id, vers: a.id, sorti: false })); J = (p = page('/joueurs/', m, p.pot)).J; ok(J.actif().id === a.id && m.get('metro-v1') === '{"a":1}' && !m.has('joueurs-transit'), 'rangement repris après une coupure');
// 2. les comptes
J.mouvement(a.id, 30, 'jeu', 'x'); J.mouvement(a.id, 20, 'plus', 'y'); J.mouvement(a.id, -15, 'moins', 'z'); var c = J.compte(a.id);
ok(c.solde === 35 && c.gagne === 50 && c.moins === 15 && c.juste, 'solde 35'); J.annuler(a.id, 3); c = J.compte(a.id); ok(c.solde === 50 && c.moins === 0 && c.juste && c.lignes.length === 4, 'annuler un retrait'); ok(!J.annuler(a.id, 3) && !J.annuler(a.id, 4), 'on n’annule pas deux fois');
J.mouvement(a.id, -500, 'moins', 'trop'); c = J.compte(a.id); ok(c.solde === 0 && c.moins === 50 && c.gagne === 50 && c.juste, 'jamais sous zéro, habits gardés'); ok(!J.annuler(a.id, 1), 'annulation refusée si le solde passe sous zéro'); ok(J.mouvement(a.id, -5, 'moins', '') === null, 'rien à enlever');
var g = 7, deja = [], sol = 0; for (var i = 1; i <= 2900; i++) { sol += 3; deja.push({ n: i, t: Date.UTC(2026, 10, 1) + i * 6e4, p: 3, q: 'jeu', m: 'j', s: sol }); } m.set('joueurs-compte-' + b.id, JSON.stringify({ report: {}, lignes: deja }));   // un livre presque plein, puis de vrais mouvements
for (i = 0; i < 700; i++) { g = g * 16807 % 2147483647; p.avance(60000); var r = g % 10; if (r < 6) J.mouvement(b.id, 1 + g % 20, 'jeu', 'j'); else if (r < 7) J.mouvement(b.id, 5, 'plus', 'p'); else if (r < 9) J.mouvement(b.id, -(1 + g % 25), g % 3 ? 'moins' : 'faute', 'm'); else { var li = J.compte(b.id).lignes; if (li.length) J.annuler(b.id, li[g % li.length].n); } if (i % 97 === 0 || i > 690) ok(J.compte(b.id).juste && J.compte(b.id).solde >= 0, 'compte juste au mouvement ' + i); }
c = J.compte(b.id); ok(c.report.n > 0 && c.lignes.length <= 3000, 'les vieilles lignes sont reportées (' + c.lignes.length + ')'); ok(c.jeu + c.plus - c.moins - c.faute === c.solde, 'totaux = solde');
var ab = JSON.parse(m.get('joueurs-compte-' + b.id)); ab.lignes[5].p += 3; m.set('joueurs-compte-' + b.id, JSON.stringify(ab)); ok(!J.compte(b.id).juste, 'un compte trafiqué se voit');
// 3. mémoire effacée : les cookies rendent les joueurs
J.copierTout(); var solde = J.compte(b.id).solde, q = page('/joueurs/', new Map(), p.pot); ok(q.J.retrouver() === 2, 'deux cookies'); ok( q.J.actif().id === a.id && q.J.un(b.id).nom === 'Mia' && q.J.compte(b.id).solde === solde && q.J.compte(b.id).juste, 'joueurs retrouvés dans les cookies'); ok(Object.keys(p.pot).every(function (k) { return p.pot[k].length < 600; }), 'cookies courts');
// 4. supprimer n'efface que les jeux de ce joueur
J.choisir(b.id); J.supprimer(b.id); ok(J.liste().length === 1 && m.get('metro-v1') === '{"a":1}' && m.get('ec-porte:session') === 'pro' && m.get('academia.v1') === 'aca' && !m.has('joueurs-compte-' + b.id), 'supprimer un joueur');
// 5. gagner en jouant
var f = page('/jeu-metro/', m, p.pot), base = f.J.compte(a.id).solde; function noter(o) { f.S.setItem('metro-v1', JSON.stringify(o)); }
noter({ fait: { 4: [], 7: [] }, etoiles: { 4: {}, 7: {} }, muet: false }); ok(f.J.compte(a.id).solde === base, 'une partie vide ne donne rien'); noter({ fait: { 4: [], 7: [] }, etoiles: { 4: {}, 7: {} }, muet: true }); ok(f.J.compte(a.id).solde === base, 'couper le son ne donne rien');
noter({ fait: { 4: [0], 7: [] }, etoiles: { 4: {}, 7: {} } }); noter({ fait: { 4: [0], 7: [] }, etoiles: { 4: { 0: 3 }, 7: {} } }); ok(f.J.compte(a.id).solde === base + 5, 'une réussite écrite en deux fois = 5 points, une fois'); f.avance(20000); noter({ fait: { 4: [0], 7: [] }, etoiles: { 4: { 0: 3 }, 7: {} } }); ok(f.J.compte(a.id).solde === base + 5, 'réécrire la même chose ne donne rien');
for (i = 0; i < 9; i++) { f.avance(20000); f.J.mission(); f.files(); } ok(f.J.compte(a.id).solde === base + 6, 'mission refaite : 1 point, une fois par jour'); f.avance(864e5); f.J.mission(); f.files(); ok(f.J.compte(a.id).solde === base + 7, 'et de nouveau le lendemain');
var P = f.J._progres; [['{"4":[0]}', '{"4":[0,1]}', 1], ['{"4":[1]}', '{"4":[0,1]}', 1], ['{"fait":{"4":{}}}', '{"fait":{"4":{"0":1}}}', 1], ['{"fini":{"4":0}}', '{"fini":{"4":1}}', 1], ['{"4":{"etoiles":[0,0]}}', '{"4":{"etoiles":[2,0]}}', 1], ['{"mots":{"a":1}}', '{"mots":{"a":2}}', 0], ['{"4":[0,1]}', '{"4":[1]}', 0], [null, '{"fait":{"4":0},"son":true}', 0], ['{', '{"fait":{"4":3}}', 0]].forEach(function (x) { ok(P('metro-v1', x[0], x[1]) === !!x[2], 'progrès ' + x[0] + ' → ' + x[1]); });
f.avance(20000); f.J.mission(true); f.files(); ok(f.J.compte(a.id).solde === base + 12, 'un paquet tout neuf vaut une réussite'); ok(P('labo-couleurs', '{"ou":{"4":1},"tour":{"4":0}}', '{"ou":{"4":2},"tour":{"4":0}}') === false && P('labo-couleurs', '{"tour":{"4":0}}', '{"tour":{"4":1}}') && P('ecole-des-lettres', '{"pages":{"4":{}}}', '{"pages":{"4":{"a":"2026-12-24"}}}'), 'couleurs et lettres');
// 5 bis. les points de calcul : ce qui est su ne rapporte plus, une erreur facile coûte, l'âge compte
(function () {
  var w = page('/joueurs/', new Map()), J = w.J, C = w.C, Q = 0; function jr(age) { return J.creer({ nom: 'x', perso: 'chat', couleur: J.COULEURS[0], age: age }).id; } function rep(id, a, o, b, juste) { return C.noter(id, C.classer(a, o, b), juste, 8000, 'q' + Q++).points; }
  var s7 = jr('7'), s10 = jr('10'), s4 = jr('4');
  ok(J.palier(J.un(s4)) === '4' && J.palier(J.un(s7)) === '7' && J.palier({ age: '5' }) === '4' && J.palier({ age: '6' }) === '7', 'le niveau suit l’âge'); ok(J.un(jr('99')).age === '12' && J.un(jr('1')).age === '3', 'âge entre 3 et 12');
  ok(rep(s7, 45, '+', 56, true) >= 3, '7 ans : 45 + 56 rapporte'); ok(rep(s7, 6, '+', 3, true) === 0, '7 ans : 6 + 3 ne rapporte rien'); ok(rep(s7, 6, '+', 5, true) <= 1, '7 ans : 6 + 5 rapporte très peu'); ok(rep(s7, 6, '+', 3, false) <= -2, '7 ans : se tromper sur 6 + 3 coûte'); ok(rep(s10, 45, '+', 56, true) === 0, '10 ans : 45 + 56 est su'); ok(rep(s4, 2, '+', 1, false) >= -1, '4 ans : une erreur coûte 1 au plus');
  for (var i = 0, t = 0, d = 0; i < 30; i++) { d = rep(s7, 45, '+', 56, true); t += d; } ok(d === 0 && t < 20, 'un calcul maîtrisé finit par ne plus rien rapporter (' + t + ')'); ok(rep(s7, 45, '+', 56, false) === -3, 'et s’y tromper coûte 3'); for (i = 0, t = 0; i < 10; i++) t += rep(s7, 45, '+', 56, true); ok(t === 0, 'se tromper exprès ne fait rien regagner');
  w.avance(864e5 * 60); ok(rep(s7, 45, '+', 56, true) > 0, 'deux mois après, réviser rapporte un peu'); ok(C.noter(s7, 'fois69', true, 0, 'z').points > 0 && C.noter(s7, 'fois69', true, 0, 'z').points === 0, 'la même question ne paie pas deux fois');
  var avant = J.compte(s7).solde, r = C.solder(s7), c = J.compte(s7); ok(c.solde === avant + r.gagne - r.perdu && c.juste && r.perdu > 0 && c.faute === r.perdu, 'la série entre au livre en deux lignes'); ok(C.solder(s7).total === 0, 'une seule fois');
  C.SAVOIRS.forEach(function (s) { ok(s.avant.every(function (a) { return C.SAVOIRS.some(function (y) { return y.id === a && y.age <= s.age; }); }), s.id + ' : savoirs d’avant'); for (var k = 0; k < 400; k++) { var q = C.habiller(s.id, s.tire()), v = q.o === '+' ? q.a + q.b : q.o === '−' ? q.a - q.b : q.o === '×' ? q.a * q.b : q.o === '÷' ? q.a / q.b : q.bon; if (!isFinite(q.bon) || Math.abs(v - q.bon) > 1e-6 || !q.aide || q.aide.indexOf(q.rep) < 0 || X.juger(q) !== true || !X.tapable(q) || !X.lisible(q.oral.replace(/ \?$/, '')) || !X.lisible(C.parler(q.aide))) { ok(false, s.id + ' : ' + q.texte + ' ' + q.suite + ' → ' + q.rep + ' / ' + q.aide + ' / ' + q.oral + ' / ' + C.parler(q.aide)); break; } } });
  [s4, s7, s10].forEach(function (id) { for (var k = 0, vus = {}; k < 200; k++) { var q = C.suivante(id); vus[q.savoir] = 1; C.repondre(id, q, k % 7 !== 0, 6000); } ok(Object.keys(vus).length > 8 && J.compte(id).juste, 'questions variées et de plus en plus dures'); C.solder(id); });
})();
// 6. les jeux : le fichier est chargé partout, et chaque clé est connue
fs.readdirSync(R).filter(function (d) { return /^jeu-/.test(d) && fs.existsSync(path.join(R, d, 'index.html')); }).forEach(function (d) {
  ok(/<script src="\.\.\/joueurs\/joueurs\.js"><\/script>/.test(fs.readFileSync(path.join(R, d, 'index.html'), 'utf8')), d + ' ne charge pas ../joueurs/joueurs.js');
  fs.readdirSync(path.join(R, d)).filter(function (x) { return /\.(js|html)$/.test(x) && x !== 'verifier.js'; }).forEach(function (x) {
    var t = fs.readFileSync(path.join(R, d, x), 'utf8'), e = /(?:\b(?:CLE[A-Z]*|KEY) *= *|localStorage\.setItem\()(['"])([\w.:-]+)\1/g, k; while ((k = e.exec(t))) ok(J.partie(k[2].replace(/-$/, '')), d + ' : clé « ' + k[2] + ' » à ajouter dans joueurs.js');
  });
});
console.log(n + ' contrôles, ' + ko + ' échec(s).' + (ko ? '' : ' Tout est juste.')); process.exit(ko ? 1 : 0);
