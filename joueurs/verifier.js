#!/usr/bin/env node
// node joueurs/verifier.js : la comptabilité, le changement de joueur et la détection des réussites, sans navigateur. Code 1 à la moindre erreur.
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm'), X = require('./outils/recalcul.js'), R = path.join(__dirname, '..'), n = 0, ko = 0;
function ok(v, t) { n++; if (!v) { ko++; console.log('✗ ' + t); } }
function page(chemin, donnees, cookies, hasard) {
  function Storage() { } var m = donnees || new Map(), S = new Storage();
  Storage.prototype.getItem = function (k) { return m.has(String(k)) ? m.get(String(k)) : null; }; Storage.prototype.setItem = function (k, v) { m.set(String(k), String(v)); }; Storage.prototype.removeItem = function (k) { m.delete(String(k)); };
  Storage.prototype.key = function (i) { return Array.from(m.keys())[i]; }; Object.defineProperty(Storage.prototype, 'length', { get: function () { return m.size; } });
  var doc = { title: 'Le jeu d’essai', readyState: 'complete', documentElement: { setAttribute: function () { }, appendChild: function () { } }, createElement: function () { return {}; }, querySelectorAll: function () { return []; }, addEventListener: function () { }, currentScript: { src: 'https://x.fr/joueurs/joueurs.js' }, body: null }, pot = cookies || {}, h = { t: Date.UTC(2026, 11, 24, 12) }, files = [];
  Object.defineProperty(doc, 'cookie', { get: function () { return Object.keys(pot).map(function (k) { return k + '=' + pot[k]; }).join('; '); }, set: function (c) { var a = c.split('; '), i = a[0].indexOf('='); if (/max-age=0/.test(c)) delete pot[a[0].slice(0, i)]; else pot[a[0].slice(0, i)] = a[0].slice(i + 1); } });
  function D(x) { return arguments.length ? new Date(x) : new Date(h.t); } D.now = function () { return h.t; }; D.UTC = Date.UTC; D.parse = Date.parse;
  var w = { localStorage: S, document: doc, location: { pathname: chemin, protocol: 'https:', reload: function () { w.recharge = 1; } }, navigator: {}, Storage: Storage, Date: D, Math: hasard ? Object.create(Math, { random: { value: hasard } }) : Math, JSON: JSON, console: console, addEventListener: function () { }, setTimeout: function (f) { files.push(f); return files.length; }, clearTimeout: function (i) { files[i - 1] = null; } };
  w.window = w; vm.createContext(w); ['joueurs.js', 'calcul.js', 'francais.js', 'programmes.js', '../jeu-orthographe/mots.js', '../jeu-orthographe/exercices.js'].forEach(function (x) { vm.runInContext(fs.readFileSync(path.join(__dirname, x), 'utf8'), w); });
  return { w: w, J: w.Joueurs, C: w.Calcul, F: w.Francais, B: w.Exercices.BANQUE, P: w.Programmes, S: S, m: m, pot: pot, avance: function (ms) { h.t += ms; }, files: function () { files.splice(0).forEach(function (f) { if (f) f(); }); } };
}
// 1. deux joueurs, chacun ses parties ; ce qui n'est pas un jeu ne bouge pas
var m = new Map([['metro-v1', '{"a":1}'], ['ec-porte:session', 'pro'], ['academia.v1', 'aca']]), p = page('/joueurs/', m), J = p.J;
var a = J.creer({ nom: ' <b>Léo ', perso: 'chat', couleur: J.COULEURS[1], age: '4' }); ok(a && a.nom === 'bLéo' && m.get('metro-v1') === '{"a":1}', 'le premier joueur garde les parties déjà là');
p.avance(5000); var b = J.creer({ nom: 'Mia', perso: 'lion', couleur: J.COULEURS[2], age: '7' }); ok(!m.has('metro-v1') && J.actif().id === b.id, 'le deuxième commence neuf'); p.S.setItem('metro-v1', 'mia');
J.choisir(a.id); ok(m.get('metro-v1') === '{"a":1}', 'le premier retrouve ses parties'); J.choisir(b.id); ok(m.get('metro-v1') === 'mia' && m.get('ec-porte:session') === 'pro' && m.get('academia.v1') === 'aca', 'le deuxième aussi, le reste du site est intact');
// 1 bis. les personnages des cartes d'avant le 24/12/2026 deviennent des joueurs : rien ne se perd, rien ne compte deux fois
(function () {
  var L = 'jmbz1a2b3c4d5', M = 'jmbz1a2b3c4d6', alb = function (n, x) { return JSON.stringify({ cartes: { volta: { n: 1, e: 2 } }, paquets: 3, depart: true, points: n, jeux: x || {} }); };
  var o = new Map([['joueurs-v1', JSON.stringify({ liste: [{ id: L, nom: 'Léo', age: 6, tete: 'heros_3', cree: '2026-12-24T17:00:00Z' }, { id: M, nom: 'Mia', age: 4, tete: 'heros_3', cree: '2026-12-24T17:00:00Z' }], courant: M, repris: { 4: M } })],
    ['cartes-album-' + L, alb(75, { 'jeu-metro': { points: 40, paquets: 2, nom: 'Le métro — Jeu' }, cartes: { points: 30, paquets: 0, nom: 'Cartes des sciences' } })], ['cartes-album-' + M, alb(20)], ['savoir-' + L, '{"id":"' + L + '"}'], ['metro-v1', '{"a":1}']]);
  var q = page('/joueurs/', o), K = q.J, l = K.liste(), lu = function () { return JSON.parse(o.get('joueurs-v1')); };
  ok(l.length === 2 && l[0].nom === 'Léo' && l[1].nom === 'Mia' && l[0].age === '6' && l[0].perso !== l[1].perso, 'personnages repris, chacun son animal'); ok(K.actif().id === M && lu().courant === M && typeof lu().liste[0].age === 'number', 'le même joue encore');
  ok(K.compte(L).solde === 75 && K.compte(L).juste && K.compte(L).gagne === 75 && K.compte(M).solde === 20, 'tous leurs points'); ok(K.parJeu(L)['jeu-metro'].points === 40 && K.parJeu(L).cartes.points === 35, 'jeu par jeu');
  ok(K.album(l[0]) === 'cartes-album-' + L && JSON.parse(o.get('cartes-album-' + L)).cartes.volta.e === 2, 'le même album');
  K = page('/jeu-metro/', o, q.pot).J; ok(K.compte(L).solde === 75 && K.compte(L).lignes.length === 3 && K.liste().length === 2, 'une seule fois');
  K.choisir(L); ok(o.get('metro-v1') === '{"a":1}' && lu().courant === L, 'chacun garde les parties déjà faites'); ok(o.has('cartes-album-' + M) && o.has('savoir-' + L), 'albums et savoirs restent à leur place');
  var d = lu(), a = JSON.parse(o.get('cartes-album-' + M)); d.courant = M; a.points += 25; o.set('joueurs-v1', JSON.stringify(d)); o.set('cartes-album-' + M, JSON.stringify(a)); K = page('/joueurs/', o, q.pot).J;      // une vieille page de cartes a changé de joueur et donné des points
  ok(K.actif().id === M && K.compte(M).solde === 45, 'une vieille page de cartes : joueur et points suivis'); ok(K.points(5) === 46 && K.points(20) === 50 && K.points() === 50, 'une bonne réponse 1, une réussite 4');
  o.delete('joueurs-v1'); K = page('/joueurs/', o, q.pot).J; ok(K.retrouver() === 2 && K.actif().nom === 'Mia', 'retrouvés par le cookie'); K.supprimer(L); ok(!o.has('cartes-album-' + L) && !o.has('savoir-' + L) && o.has('cartes-album-' + M), 'supprimer efface aussi l’album');
  var v = new Map([['cartes-album-7', alb(0)]]); K = page('/joueurs/', v).J; var n1 = K.creer({ nom: 'Zoé', age: 8 }), n2 = K.creer({ nom: 'Tom', age: 7 }); ok(v.has('cartes-album-' + n1.id) && !v.has('cartes-album-' + n2.id), 'l’album d’avant revient au premier');
})();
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
// 5 a. ce qui est refait ne se repaie pas : recommencer à zéro, compter les tours, gagner une étoile de plus ; ce qui est nouveau paie toujours
(function () {
  function jeu(dossier, cle, avant) { var w = page('/' + dossier + '/', new Map()), id = w.J.creer({ nom: 'x', perso: 'chat', couleur: w.J.COULEURS[0], age: '5' }).id; if (avant) w.m.set(cle, JSON.stringify(avant)); return { w: w, id: id, note: function (o) { var s = w.J.compte(id).solde; w.avance(20000); w.S.setItem(cle, JSON.stringify(o)); return w.J.compte(id).solde - s; } }; }
  function suite(nom, dossier, cle, l, avant) { var g = jeu(dossier, cle, avant), r = l.map(function (x) { return g.note(x[0]); }); ok(l.every(function (x, i) { return x[1] === r[i]; }), nom + ' : ' + r.join(' ') + ' au lieu de ' + l.map(function (x) { return x[1]; }).join(' ')); return g; }
  suite('une case par mission', 'jeu-artistes', 'jeu-artistes', [[{ fait: { 4: [1] } }, 5], [{ fait: { 4: [1, 1] } }, 5], [{ fait: { 4: [] }, serie: { 4: 1 } }, 0], [{ fait: { 4: [1] } }, 0], [{ fait: { 4: [1, 1] } }, 0], [{ fait: { 4: [1, 1, 1] } }, 5]]);
  suite('une liste de numéros', 'jeu-3d-chateau', 'chateau-fort', [[{ 4: [0] }, 5], [{ 4: [0, 1] }, 5], [{ 4: [0, 1, 3] }, 5], [{ 4: [] }, 0], [{ 4: [3] }, 0], [{ 4: [3, 2] }, 5]]);
  suite('une liste de noms', 'jeu-cuisine', 'petits-chefs', [[{ faits: { 4: ['fruits'] } }, 5], [{ faits: { 4: [] } }, 0], [{ faits: { 4: ['fruits'] } }, 0], [{ faits: { 4: ['fruits', 'soupe'] } }, 5]]);
  suite('un numéro d’étape', 'jeu-circuits', 'circuits-atelier', [[{ fait: { 4: 1 } }, 5], [{ fait: { 4: 2 } }, 5], [{ fait: { 4: 0 } }, 0], [{ fait: { 4: 1 } }, 0], [{ fait: { 4: 2 } }, 0], [{ fait: { 4: 3 } }, 5]]);
  suite('des missions très courtes', 'jeu-engrenages', 'engrenages-atelier', [[{ fait: { 4: { roues: 1 } } }, 2], [{ fait: { 4: { roues: 2 } } }, 2], [{ fait: { 4: { roues: 0 } } }, 0], [{ fait: { 4: { roues: 2 } } }, 0]]);
  suite('des étoiles', 'jeu-gardiens', 'gardiens-planete', [[{ fait: { 4: { tri: 1 } } }, 5], [{ fait: { 4: { tri: 2 } } }, 1], [{ fait: { 4: { tri: 3 } } }, 1], [{ fait: { 4: { tri: 3, eau: 3 } } }, 5]]);
  suite('un compteur de tours', 'jeu-horloge', 'horloge-reveillon-v1', [[{ fini: { 4: 1, 7: 0 } }, 5], [{ fini: { 4: 2, 7: 0 } }, 0]]); suite('un compteur par étape', 'jeu-chinois', 'pinceau-panda-v1', [[{ ages: { 4: { faites: { a: 1 } } } }, 5], [{ ages: { 4: { faites: { a: 2 } } } }, 0], [{ ages: { 4: { faites: { a: 2, b: 1 } } } }, 5]]);
  suite('le labo des couleurs', 'jeu-couleurs', 'labo-couleurs', [[{ ou: { 4: 1 }, tour: { 4: 0 } }, 0], [{ ou: { 4: 3 }, tour: { 4: 0 } }, 5], [{ ou: { 4: 6 }, tour: { 4: 0 } }, 5], [{ ou: { 4: 0 }, tour: { 4: 1 } }, 5], [{ ou: { 4: 3 }, tour: { 4: 1 } }, 0], [{ ou: { 4: 0 }, tour: { 4: 2 } }, 0]]); suite('les lettres', 'jeu-lettres', 'ecole-des-lettres', [[{ pages: { 4: { a: '2026-12-24' } } }, 5], [{ pages: { 4: { a: '2026-12-25' } } }, 0], [{ pages: { 4: { a: '2026-12-25', b: '2026-12-25' } } }, 5]]);
  suite('une partie d’avant ce registre', 'jeu-circuits', 'circuits-atelier', [[{ fait: { 4: 0 } }, 0], [{ fait: { 4: 1 } }, 0], [{ fait: { 4: 5 } }, 5]], { fait: { 4: 4 } }); var g = jeu('jeu-circuits', 'circuits-atelier', { fait: { 4: 4 } }); ok(g.note({ fait: { 4: 5 } }) === 5 && g.note({ fait: { 4: 0 } }) === 0 && g.note({ fait: { 4: 3 } }) === 0, 'déjà commencée, puis recommencée');
  var b = g.w.J.creer({ nom: 'y', perso: 'ours', couleur: g.w.J.COULEURS[0], age: '5' }).id; ok(!g.w.m.has('joueurs-acquis-' + b) && g.w.m.has('joueurs-acquis-' + g.id), 'chacun ses réussites'); g.w.m.set('joueurs-acquis-' + g.id, '[3'); g.w.J.choisir(g.id); ok(g.note({ fait: { 4: 6 } }) >= 0, 'registre abîmé'); g.w.J.supprimer(g.id); ok(!g.w.m.has('joueurs-acquis-' + g.id), 'supprimé avec le joueur');
  // un habit gagné en jouant se porte tout seul si la place est libre ; donné par un parent, il attend
  g = jeu('jeu-metro', 'metro-v1'); var J = g.w.J, x = J.mouvement(g.id, 50, 'jeu', 'x'); ok(x.habit === 2 && J.un(g.id).tenue.cou === 'noeud' && !/habit/.test(g.w.m.get('joueurs-compte-' + g.id)), 'le nœud papillon se porte'); J.mouvement(g.id, 100, 'plus', 'x'); ok(!J.un(g.id).tenue.tete, 'donné par un parent : on choisit'); J.mouvement(g.id, 250, 'jeu', 'x'); ok(J.un(g.id).tenue.cou === 'noeud' && J.compte(g.id).juste, 'on n’enlève rien à personne');
  // les paquets de cartes : celui du jour revient, la réussite non
  var dit = []; g.w.J.mission = function (n) { dit.push(n); }; vm.runInContext(fs.readFileSync(path.join(__dirname, '../cartes/paquet.js'), 'utf8'), g.w.w); ['engrenages-4-2026-12-24', 'engrenages-4-2026-12-25', 'engrenages-7-2026-12-25', 'cubes-architecte-4-serie-0', 'cubes-architecte-4-serie-1', 'corps-4-serie-1', 'corps-4-serie-2'].forEach(function (r) { ok(!!g.w.w.Paquet.donner('4', r), 'paquet donné ' + r); }); ok(dit.join() === 'true,false,true,true,false,true,true', 'neuve une seule fois : ' + dit);
})();
// 5 bis. les points de calcul : ce qui est su ne rapporte plus, une erreur facile coûte, le niveau compte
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
// 5 sexies. la difficulté : l'âge exact, corrigé par les réussites, jeu par jeu, et rien sans joueur
(function () {
  var w = page('/jeu-tables/', new Map()), J = w.J, a; ok(J.difficulte() === null && J.resultat(true) === null && J.avance([3, 4]) === 0 && w.C.sait('fois2') === null, 'sans joueur : pas de cran');
  a = J.creer({ nom: 'x', perso: 'chat', couleur: J.COULEURS[0], age: '9' }).id; ok(J.difficulte() === 9 && J.avance([1, 1, 1]) === 2 && J.avance([7, 8, 8.1, 9]) === 2, '9 ans : cran 9, et toujours une étape à faire');
  for (var i = 0; i < 12; i++) J.resultat(true); ok(J.difficulte() > 10.2 && J.difficulte() < 12, 'il maîtrise : le niveau monte vite (' + J.difficulte() + ')'); for (i = 0; i < 60; i++) J.resultat(true); ok(J.difficulte() === 14, 'sans limite autour de l’âge'); ok(J.avance([7, 8, 8.1, 9]) === 3, 'les réussites ouvrent plus loin');
  ok(J.difficulte('jeu-train') > 12, 'un jeu jamais ouvert commence au niveau général'); for (i = 0; i < 60; i++) J.resultat(false); ok(J.difficulte() === 3, 'et redescend aussi loin qu’il faut');
  J.situer(a, 'jeu-tables', 7, 1); ok(J.avance([7, 8, 8.1, 9]) === 3, 'une étape ouverte d’avance ne se referme pas'); for (i = 0; i < 400; i++) J.resultat(i % 4 !== 0); ok(Math.abs(J.difficulte() - 7) < 0.8, 'trois réussites sur quatre : on reste où l’on est (' + J.difficulte() + ')');
  i = J.difficulte(); w.avance(864e5 * 366); ok(J.actif().age === '10' && J.difficulte() === i, 'un anniversaire ne change pas le niveau');
  J.modifier(a, { age: '3' }); ok(J.difficulte() === 3 && J.avance([7, 8, 8.1, 9]) === 0, 'un parent corrige l’âge : nouveau départ');
  w.m.set('joueurs-crans-' + a, '{"jeu-tables":"x"}'); ok(J.difficulte() === 3, 'mémoire abîmée'); w.m.set('joueurs-crans-' + a, '[]'); ok(J.resultat(true) > 3, 'mémoire réparée'); w.m.set('joueurs-crans-' + a, '{"jeu-tables":1.5,"jeu-tables>4":[3,2]}'); ok(J.difficulte() === 4.5 && J.avance([1, 7, 8, 9]) === 2, 'l’ancienne écriture est reprise');
  J.supprimer(a); ok(!w.m.has('joueurs-crans-' + a), 'supprimé avec le joueur');
})();
// 5 septies. un jeu à deux séries : des missions réussies ouvrent la série difficile, quel que soit l'âge ; le facile rapporte de moins en moins ; une erreur sur l'acquis coûte ; un achat se dépense
(function () {
  var w = page('/jeu-artistes/', new Map()), J = w.J, a = J.creer({ nom: 'x', perso: 'chat', couleur: J.COULEURS[0], age: '4' }).id, faits = [], n = 0, s, k;
  while (J.palier(J.un(a), 'jeu-artistes') === '4' && n < 20) { faits.push(1); n++; w.avance(20000); w.S.setItem('jeu-artistes', JSON.stringify({ fait: { 4: faits } })); }
  ok(n >= 4 && n <= 7, '4 ans : ' + n + ' missions réussies ouvrent la série difficile'); ok(J.palier(J.un(a)) === '4', 'un seul jeu ne fait pas le niveau général');
  s = J.compte(a).solde; for (k = 1; k <= 25; k++) { w.avance(20000); w.S.setItem('jeu-artistes', JSON.stringify({ fait: { 4: faits, 7: Array(k).fill(1) } })); } ok(J.force(a, 'jeu-artistes') > 9, 'la série difficile continue de monter'); k = J.compte(a).solde - s; ok(k >= 75 && k < 125, 'et rapporte moins quand elle est dépassée (' + k + ')');
  s = J.compte(a).solde; w.avance(20000); w.S.setItem('jeu-artistes', JSON.stringify({ fait: { 4: faits.concat(1), 7: Array(25).fill(1) } })); ok(J.compte(a).solde - s === 1, 'une mission bien trop facile : 1 point');
  s = J.compte(a).solde; for (k = 0; k < 9; k++) J.faute(a, 'cartes', 'x'); ok(J.compte(a).solde === s - 5 && J.compte(a).juste, 'cinq points perdus par jour au plus');
  var x = J.mouvement(a, -10, 'moins', 'Achat : x', { u: 'achat' }); ok(x.u === 'achat' && J.compte(a).juste, 'un achat est écrit au livre');
  var b = J.creer({ nom: 'y', perso: 'ours', couleur: J.COULEURS[0], age: '9' }).id; ok(J.palier(J.un(b), 'jeu-artistes') === '7', '9 ans commence par la série difficile'); for (k = 0; k < 30; k++) J.resultat(false); ok(J.palier(J.un(b), 'jeu-artistes') === '4', 'trop dur : le jeu redescend');
})();
// 5 ter. le vérificateur des réponses sait dire non : une réponse faussée est toujours refusée
(function () { var C = page('/joueurs/', new Map()).C; C.SAVOIRS.forEach(function (s) { for (var k = 0; k < 60; k++) { var q = C.habiller(s.id, s.tire()), b = q.bon; [b + 1, b - 1, b + 0.01, -b].forEach(function (x) { q.bon = x; if (x !== b && X.juger(q) !== false) { ok(false, s.id + ' : ' + x + ' accepté pour ' + q.texte + ' ' + q.suite); k = 60; } }); } }); ok(true, ''); })();
// 5 quater. des enfants simulés, vingt tirages chacun. sait(savoir) = chance de réussir un calcul ; on regarde ce qu'il rencontre, ce qu'il gagne et ce que lit le parent.
function graine(g) { return function () { g = g * 16807 % 2147483647; return (g - 1) / 2147483646; }; }
function enfant(age, sait, questions, g) {
  var h = graine(g * 7919 + 13), w = page('/joueurs/', new Map(), {}, h), id = w.J.creer({ nom: 'Essai', perso: 'chat', couleur: w.J.COULEURS[0], age: String(age) }).id, r = { vus: {}, points: 0, fin: 0, haut: 0, faux: 0, justes: 0, w: w, id: id }, d = Object.create(null);
  w.C.SAVOIRS.forEach(function (s) { d[s.id] = s; });
  for (var k = 0; k < questions; k++) { var q = w.C.suivante(id), juste = h() < sait(d[q.savoir].age), x; if (X.juger(q) !== true) r.faux++; x = w.C.repondre(id, q, juste, 9000); r.vus[q.savoir] = 1; r.points += x.points; if (k >= questions - 20) r.fin += x.points; if (juste) { r.justes++; r.haut = Math.max(r.haut, d[q.savoir].age); } if (x.points > 5 || x.points < -3) r.faux++; w.avance(12000); if (k % 10 === 9) { w.C.solder(id); w.avance(36e5); } }
  if (!w.J.compte(id).juste) r.faux++; r.situe = w.P.situer(w.C.bilan(id), age); r.f = r.situe.pays[0].verdict; r.tous = r.situe.pays.map(function (p) { return p.verdict; }).join(' '); return r;
}
function seuil(a) { return function (x) { return x <= a ? 0.95 : x <= a + 0.7 ? 0.6 : 0.1; }; }
[['7 ans, en difficulté', 7, seuil(5.7), 60, 'revoir'], ['7 ans, au niveau', 7, seuil(7.1), 60, 'repere'], ['7 ans, en avance', 7, seuil(9.6), 160, 'avance'], ['7 ans, qui sait tout', 7, function () { return 1; }, 280, 'avance'], ['9 ans, qui a gardé un niveau de 7 ans', 9, seuil(7), 90, 'revoir'], ['12 ans, qui sait tout le primaire', 12, function (x) { return x <= 11.3 ? 1 : 0.1; }, 60, 'repere'], ['12 ans, qui a gardé un niveau de 9 ans', 12, seuil(8.9), 80, 'revoir'], ['12 ans, qui sait tout', 12, function () { return 1; }, 200, 'avance']].forEach(function (e) {
  var l = [], c = {}; for (var g = 1; g <= 20; g++) { var r = enfant(e[1], e[2], e[3], g); l.push(r); c[r.tous] = (c[r.tous] || 0) + 1; ok(!r.faux, e[0] + ' : réponse, points ou livre faux'); }
  var bons = l.filter(function (r) { return r.f === e[4]; }).length, haut = Math.min.apply(null, l.map(function (r) { return r.haut; })), max = Math.max.apply(null, l.map(function (r) { return r.haut; }));
  ok(bons >= 18, e[0] + ' : ' + e[4] + ' attendu pour la France, obtenu ' + bons + ' fois sur 20'); ok(l.every(function (r) { return e[4] === 'revoir' ? r.tous.indexOf('avance') < 0 : e[4] === 'avance' ? r.tous.indexOf('revoir') < 0 : true; }), e[0] + ' : verdicts contraires');
  if (/qui sait tout$/.test(e[0])) { ok(haut >= 17, e[0] + ' : va jusqu’aux dérivées (' + haut + ')'); ok(l.every(function (r) { return r.fin <= 2; }), e[0] + ' : quand tout est su, plus de points'); }
  if (/a gardé/.test(e[0])) ok(l.every(function (r) { return r.justes >= 0.35 * e[3]; }) && l.reduce(function (a, r) { return a + r.justes; }, 0) >= 0.45 * 20 * e[3], e[0] + ' : le jeu redescend vers ce que l’enfant peut réussir');
  if (/primaire/.test(e[0])) ok(l.every(function (r) { return r.w.P.MATIERES[0].notions.some(function (x) { return x.F && x.F[0] >= 13 && x.savoirs.some(function (k) { return r.vus[k]; }); }); }), e[0] + ' : rencontre des calculs de 5e');
  console.log('  ' + e[0] + ', ' + e[3] + ' questions : jusqu’au niveau « ' + haut + ' à ' + max + ' ans », France/Luxembourg/Chine ' + Object.keys(c).map(function (k) { return k + ' ×' + c[k]; }).join(', '));
});
(function () {      // pas assez de réponses : on ne dit rien ; une ancienne sauvegarde se lit toujours
  var r = enfant(7, seuil(7.1), 20, 3); ok(r.situe.pays.every(function (p) { return p.verdict === 'inconnu'; }) && r.situe.manque === 10, 'vingt réponses : pas encore assez');
  var w = r.w; w.m.set('joueurs-savoirs-' + r.id, JSON.stringify({ s: { plus10: [0.9, 0.95, w.C ? 20000 : 0, 12, 1], negatif: [0.85, 0.85, 20000, 5, 0] }, r: ['4 + 5'], e: null })); var b = w.C.bilan(r.id); ok(b.filter(function (x) { return x.vu; }).length === 2 && b.filter(function (x) { return x.id === 'plus10'; })[0].justes === 12, 'ancienne sauvegarde gardée'); ok(!!w.C.suivante(r.id).texte, 'et le jeu continue');
})();
// 5 quinquies. les repères : chaque savoir est rangé une fois, chaque case a sa source, chaque jeu existe, et rien de tout cela n'arrive chez l'enfant
(function () {
  var w = page('/joueurs/', new Map()), P = w.P, vus = {}, jeux = {}, ile = {}; new Function('window', fs.readFileSync(path.join(R, 'ile-des-jeux/jeux.js'), 'utf8'))(ile);
  P.MATIERES.forEach(function (m) { (m.jeux || []).forEach(function (j) { jeux[j] = 1; }); m.notions.forEach(function (n) { n.savoirs.forEach(function (k) { ok(!vus[k], 'savoir rangé deux fois : ' + k); vus[k] = 1; }); n.jeux.forEach(function (j) { jeux[j] = 1; }); ok(m.mesure ? n.savoirs.length : n.jeux.length, m.id + ' : notion vide ' + n.id);
    ['F', 'L', 'C'].forEach(function (p) { var x = n[p]; if (!x) return; ok(x.length === 4 && x[0] >= 3 && x[0] <= 18 && x[1] && x[3] && P.SOURCES[x[2]] && P.SOURCES[x[2]].pays === p, 'repère incomplet : ' + n.id + ' ' + p); }); }); });
  [['calcul', w.C], ['francais', w.F]].forEach(function (x) {
    var ici = {}; P.MATIERES.forEach(function (m) { if (m.id === x[0]) m.notions.forEach(function (n) { n.savoirs.forEach(function (k) { ici[k] = 1; }); }); });
    x[1].SAVOIRS.forEach(function (s) { ok(ici[s.id], x[0] + ', savoir sans notion : ' + s.id); }); ok(Object.keys(ici).length === x[1].SAVOIRS.length, x[0] + ' : savoir inconnu dans programmes.js');
  });
  var tous = ile.ILE_DES_JEUX.jeux.map(function (j) { return j.dossier; }); tous.forEach(function (d) { ok(jeux[d], 'jeu sans matière : ' + d); }); Object.keys(jeux).forEach(function (d) { ok(tous.indexOf(d) >= 0, 'jeu inconnu : ' + d); });
  Object.keys(P.SOURCES).forEach(function (k) { var s = P.SOURCES[k]; ok(/^https?:\/\//.test(s.url) && /^\d{4}-\d\d-\d\d$/.test(s.date), 'source ' + k); });
  fs.readdirSync(R).filter(function (d) { return fs.existsSync(path.join(R, d, 'index.html')); }).concat('joueurs').forEach(function (d) { fs.readdirSync(path.join(R, d)).filter(function (x) { return /\.(html|js)$/.test(x) && !(d === 'joueurs' && /^(parents|programmes|verifier)\./.test(x)); }).forEach(function (x) { ok(!/programmes\.js|Programmes\.situer/.test(fs.readFileSync(path.join(R, d, x), 'utf8').replace(/^\s*\*.*$/gm, '')), d + '/' + x + ' montre les repères hors de l’espace des parents'); }); });
})();
// 5 sexies. le français : même règle de points, une question tirée selon ce que l'enfant sait, et des enfants simulés de 5, 7 et 10 ans
(function () {
  var w = page('/joueurs/', new Map()), J = w.J, F = w.F, par = {}, Q = 0; F.SAVOIRS.forEach(function (s) { ok(!par[s.id], 'savoir en double : ' + s.id); par[s.id] = s; });
  function jr(age) { return J.creer({ nom: 'x', perso: 'chat', couleur: J.COULEURS[0], age: age }).id; } function rep(id, s, juste, choix) { return F.noter(id, s, juste, 8000, 'q' + Q++, choix || 4); }
  F.SAVOIRS.forEach(function (s, i) { ok(s.avant.every(function (a) { return par[a] && par[a].age <= s.age; }) && (!i || s.age >= F.SAVOIRS[i - 1].age), s.id + ' : savoirs d’avant ou ordre des âges'); });
  Object.keys(w.B).forEach(function (k) { ok(par[k], 'question sans savoir : ' + k); }); F.SAVOIRS.forEach(function (s) { ok(w.B[s.id] || s.id === 'contraires' || s.id === 'copie', 'savoir jamais demandé à l’entraînement : ' + s.id); });
  var s4 = jr('4'), s7 = jr('7'), s10 = jr('10'), i, t, d;
  ok(rep(s7, 'homo1', true).points >= 3, '7 ans : a ou à rapporte'); ok(rep(s7, 'mots', true).points === 0, '7 ans : montrer le lapin ne rapporte rien'); ok(rep(s7, 'voyelles', false).points === -1, '7 ans : une voyelle seulement supposée sue coûte 1 point au plus'); ok(rep(s10, 'muettes', true).points <= 1, '10 ans : les lettres muettes sont presque sues'); ok(rep(s4, 'mots', false).points >= -1, '4 ans : une erreur coûte 1 au plus'); ok(rep(s7, 'subj', false).points === 0, 'se tromper sur du nouveau ne coûte rien');
  for (i = 0, t = 0; i < 40; i++) { d = rep(s7, 'homo1', true).points; t += d; } ok(d === 0 && t < 25, 'un savoir maîtrisé finit par ne plus rien rapporter (' + t + ')'); ok(rep(s7, 'homo1', false).points === -3, 'et s’y tromper coûte 3'); for (i = 0, t = 0; i < 10; i++) t += rep(s7, 'homo1', true).points; ok(t === 0, 'se tromper exprès ne fait rien regagner');
  w.avance(864e5 * 60); ok(rep(s7, 'homo1', true).points > 0, 'deux mois après, réviser rapporte un peu'); ok(F.noter(s7, 'pluriel', true, 0, 'z', 4).points > 0 && F.noter(s7, 'pluriel', true, 0, 'z', 4).points === 0, 'la même question ne paie pas deux fois');
  var a = jr('8'), b = jr('8'); ok(rep(a, 'nature', true, 2).su < rep(b, 'nature', true, 4).su, 'à deux choix, une réponse juste prouve moins');
  J.choisir(s7); F.solder(s7); var avant = J.compte(s7).solde; F.dit('verbe', true, 9000); F.dit('mots', false, 9000); ok(J.compte(s7).solde === avant, 'les points attendent la fin de la série'); var r = F.solder(s7), c = J.compte(s7); ok(r.total === 2 && c.solde === avant + r.gagne - r.perdu && c.juste, 'dit : la série entre au livre'); ok(F.solder(s7).total === 0, 'une seule fois'); ok(F.dit('inconnu', true, 1) === null, 'savoir inconnu : rien');
  ok(w.m.has('joueurs-francais-' + s7), 'gardé à part'); J.supprimer(s7); ok(!w.m.has('joueurs-francais-' + s7), 'effacé avec le joueur');
  w.m.set('joueurs-francais-' + s4, '{"s":3,"r":"x","e":1}'); ok(F.bilan(s4).length === F.SAVOIRS.length && !!F.suivante(s4, w.B).bon, 'une sauvegarde abîmée ne bloque rien');
  var seul = page('/jeu-lecture/', new Map()); ok(seul.F.dit('mots', true, 1) === null, 'sans joueur : rien');
})();
function eleve(age, sait, questions, g) {
  var h = graine(g * 7919 + 13), w = page('/joueurs/', new Map(), {}, h), id = w.J.creer({ nom: 'Essai', perso: 'chat', couleur: w.J.COULEURS[0], age: String(age) }).id, r = { points: 0, perdus: 0, haut: 0, bas: 99, faux: 0, justes: 0, fin: 0, vus: {}, petits: 0 }, d = {}; w.F.SAVOIRS.forEach(function (s) { d[s.id] = s.age; });
  for (var k = 0; k < questions; k++) {
    var q = w.F.suivante(id, w.B), n = q.choix.length, juste = h() < Math.max(sait(d[q.savoir]), 1 / n), x = w.F.repondre(id, q, juste, 9000); if (q.choix.indexOf(q.bon) < 0 || x.points > 5 || x.points < (age < 6 ? -1 : -3)) r.faux++;      // qui ne sait pas répond au hasard
    r.vus[q.savoir] = 1; r.points += x.points; if (k >= questions - 20) r.fin += x.points; if (juste) { r.justes++; r.haut = Math.max(r.haut, d[q.savoir]); } if (q.petit) r.petits++; w.avance(12000); if (k % 10 === 9) { w.F.solder(id); w.avance(36e5); } }
  if (!w.J.compte(id).juste) r.faux++; r.v = w.P.situer(w.F.bilan(id), age, 'francais'); r.f = r.v.pays[0].verdict; return r;
}
[['5 ans, en difficulté', 5, seuil(3.9), 60, 'tot'], ['5 ans, au niveau', 5, seuil(5.1), 60, 'tot'], ['5 ans, en avance', 5, seuil(7.3), 160, 'avance'], ['7 ans, en difficulté', 7, seuil(5.3), 80, 'revoir'], ['7 ans, au niveau', 7, seuil(7.1), 80, 'repere'], ['7 ans, en avance', 7, seuil(9.5), 160, 'avance'],
  ['10 ans, en difficulté', 10, seuil(7.7), 100, 'revoir'], ['10 ans, au niveau', 10, seuil(10.1), 80, 'repere'], ['10 ans, en avance', 10, seuil(13), 160, 'avance'], ['10 ans, qui sait tout', 10, function () { return 1; }, 300, 'avance']].forEach(function (e) {
  var l = [], c = {}; for (var g = 1; g <= 20; g++) { var r = eleve(e[1], e[2], e[3], g); l.push(r); c[r.f] = (c[r.f] || 0) + 1; ok(!r.faux, 'français, ' + e[0] + ' : question, points ou livre faux'); }
  function moyenne(k) { return l.reduce(function (a, r) { return a + r[k]; }, 0) / l.length; }
  console.log('  français, ' + e[0] + ', ' + e[3] + ' questions : ' + Math.round(100 * moyenne('justes') / e[3]) + ' % justes, jusqu’au niveau « ' + Math.min.apply(null, l.map(function (r) { return r.haut; })) + ' à ' + Math.max.apply(null, l.map(function (r) { return r.haut; })) + ' ans », ' + Math.round(moyenne('points')) + ' points, ' + Object.keys(c).map(function (k) { return k + ' ×' + c[k]; }).join(', '));
  ok((c[e[4]] || 0) >= 18, 'français, ' + e[0] + ' : ' + e[4] + ' attendu, obtenu ' + (c[e[4]] || 0) + ' fois sur 20'); ok(!(e[4] === 'revoir' && c.avance || e[4] === 'avance' && c.revoir), 'français, ' + e[0] + ' : verdicts contraires');
  ok(moyenne('justes') >= 0.5 * e[3], 'français, ' + e[0] + ' : le jeu reste à portée de l’enfant'); if (/niveau|avance/.test(e[0])) ok(l.every(function (r) { return Object.keys(r.vus).length >= 8; }), 'français, ' + e[0] + ' : questions variées');
  if (/^5 ans, (en diff|au niv)/.test(e[0])) ok(l.every(function (r) { return r.petits >= 0.9 * e[3]; }), 'français, ' + e[0] + ' : surtout des images et des lettres'); if (/tout/.test(e[0])) ok(l.every(function (r) { return r.fin <= 4 && r.haut >= 16; }), 'français, ' + e[0] + ' : va jusqu’au lycée, puis plus de points');
});
// 6. les jeux : le fichier est chargé partout, et chaque clé est connue
fs.readdirSync(R).filter(function (d) { return /^jeu-/.test(d) && fs.existsSync(path.join(R, d, 'index.html')); }).forEach(function (d) {
  ok(/<script src="\.\.\/joueurs\/joueurs\.js"><\/script>/.test(fs.readFileSync(path.join(R, d, 'index.html'), 'utf8')), d + ' ne charge pas ../joueurs/joueurs.js');
  fs.readdirSync(path.join(R, d)).filter(function (x) { return /\.(js|html)$/.test(x) && x !== 'verifier.js'; }).forEach(function (x) {
    var t = fs.readFileSync(path.join(R, d, x), 'utf8'), e = /(?:\b(?:CLE[A-Z]*|KEY) *= *|localStorage\.setItem\()(['"])([\w.:-]+)\1/g, k; while ((k = e.exec(t))) ok(J.partie(k[2].replace(/-$/, '')), d + ' : clé « ' + k[2] + ' » à ajouter dans joueurs.js');
  });
});
console.log(n + ' contrôles, ' + ko + ' échec(s).' + (ko ? '' : ' Tout est juste.')); process.exit(ko ? 1 : 0);
