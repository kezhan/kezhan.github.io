#!/usr/bin/env node
// node jeu-3d-luxembourg/verifier.js : les fichiers, puis chaque réponse recalculée depuis les mesures ; l'arc de pierre est vérifié par le calcul des forces. Code 1 si un souci.
'use strict';
var fs = require('fs'), path = require('path'), S = require('./secrets.js'), n = 0, ko = 0, D = __dirname, lire = function (f) { return fs.readFileSync(path.join(D, f), 'utf8'); };
function ok(v, t) { n++; if (!v) { ko++; console.log('  ECHEC ' + t); } }
var html = lire('index.html'), propre = lire('jeu.js'), jeu = propre + lire('../joueurs/secrets3d.js'), monde = lire('monde.js'), sec = lire('secrets.js'), L = S.LISTE;
(html.match(/(?:src|href)="([^"#]+)"/g) || []).forEach(function (m) { var u = m.replace(/^\w+="|"$/g, '').split('?')[0]; if (!/^data:/.test(u)) ok(fs.existsSync(path.join(D, u)), 'fichier absent : ' + u); });
(propre + monde).replace(/from '([^']+)'/g, function (_, u) { ok(fs.existsSync(path.join(D, u.split('?')[0])), 'module absent : ' + u); });
(jeu.match(/\$\('(\w+)'\)/g) || []).forEach(function (m) { var id = m.slice(3, -2); ok(html.indexOf('id="' + id + '"') > 0 || jeu.indexOf('id="' + id + '"') > 0, 'élément absent : ' + id); });
ok(/monde\.js\?v=(\d+)/.exec(html)[1] === /monde\.js\?v=(\d+)/.exec(propre)[1], 'même version de monde.js');
// l'arc : complet il tient ; mince, seule une forme proche de la chaîne tient ; un seul sac le fait tomber, deux sacs de part et d'autre le tiennent
ok(S.chemin(S.faire(0)), 'l’arc épais tient'); var F = S.ARCS[1], bons = []; for (var p = F.min; p <= F.max + 1e-9; p += .05) if (S.chemin(S.faire(1, p))) bons.push(p);
ok(bons.length > 20 && bons[0] > 1.4 && bons[bons.length - 1] < F.depart - .4, 'des formes tiennent, pas celle du départ : ' + bons[0].toFixed(2) + ' à ' + bons[bons.length - 1].toFixed(2)); ok(Math.abs(bons[bons.length - 1] - bons[0] - .05 * (bons.length - 1)) < .01, 'sans trou'); ok(bons[0] < 2.4 && bons[bons.length - 1] > 2.4, 'le conseil « trop carrée, trop pointue » est juste');
var pr = 0, d = 9; for (p = 1; p < 5; p += .02) { var e = 0; for (var u = -1; u <= 1; u += .05) e += Math.pow(F.h * (1 - Math.pow(Math.abs(u), p)) - S.chaine(F.demi, F.h, u), 2); if (e < d) { d = e; pr = p; } } ok(S.chemin(S.faire(1, pr)), 'la chaîne retournée tient : p = ' + pr.toFixed(2)); ok(Math.abs(S.chaine(F.demi, F.h, 0) - F.h) < 1e-6 && Math.abs(S.chaine(F.demi, F.h, 1)) < 1e-6, 'la chaîne a les bonnes extrémités');
var G = S.ARCS[2], A = S.faire(2), ch = [G.charge, G.poids]; ok(S.chemin(A), 'l’arc nu tient'); ok(!S.chemin(A, [ch]), 'un seul sac le fait tomber'); var pl = []; for (var i = 0; i < G.n; i++) if (S.chemin(A, [ch, [i, G.poids]])) pl.push(i); ok(pl.indexOf(G.n - 1 - G.charge) >= 0, 'la place en face marche : ' + pl); ok(pl.every(function (i) { return i > 3; }) && pl.length < 5 && pl.indexOf(8) < 0, 'à gauche et tout au bord, il tombe');
// une chaîne à la main : le chemin des forces reste dans la pierre
var c = S.chemin(S.faire(0)).ligne, a0 = S.faire(0); ok(c.length === a0.n + 2 && Math.max.apply(null, c.map(function (q) { return q[1]; })) < S.ARCS[0].h + S.ARCS[0].e / 2, 'la ligne jaune est dans l’arc');
// les nombres
ok(L[1].niveaux[1].bon === 900 / 3, 'bois 2'); ok(L[1].niveaux[2].bon === 60 + 4 * 10, 'bois 3'); ok(L[2].niveaux[0].bon === S.RUBAN / S.PAS, 'pas 1'); ok(L[2].niveaux[1].bon === S.PASSERELLE / S.PAS, 'pas 2'); ok(L[2].niveaux[2].bon === 240 * 60 / 100, 'pas 3');
ok(S.juger(308, 50).bien && S.juger(280, 55).bien && !S.juger(308, 70).bien && S.juger(308, 70).trop && !S.juger(150, 50).trop, 'la mesure faite sur place');
ok(S.ARCHE + 2 * S.COTE < S.LONG && S.VIDE >= S.PLANCHER && S.LARGE > S.LARGE0, 'les mesures vont ensemble'); ok(/153 m/.test(propre) && /42 m/.test(propre) && /85 m/.test(propre), 'le plan');
// les textes
L.forEach(function (s) { ok(s.niveaux.length === 3, s.id); s.niveaux.forEach(function (x, i) { ok(x.q && x.aide && x.histoire && (x.formule || s.formule), s.id + i + ' : textes'); if (x.choix) ok(x.choix.indexOf(x.bon) >= 0, s.id + i + ' : la réponse est proposée'); }); });
ok(!/\b\d+\s*ans\b/.test(sec + propre), 'pas d’âge'); ok(!/'/.test(JSON.stringify(L)), 'apostrophes courbes');
console.log(n + ' contrôles, ' + ko + ' souci' + (ko > 1 ? 's' : '') + ' ; places du sac : ' + pl + ' ; formes : ' + bons[0].toFixed(2) + ' à ' + bons[bons.length - 1].toFixed(2)); process.exit(ko ? 1 : 0);
