#!/usr/bin/env node
// node jeu-3d-fusee/verifier-cabine.js : la cabine d'Apollo 11 sans navigateur : les fichiers et leur poids, puis chaque réponse recalculée autrement (la date, les mesures du musée, l'ordinateur). Code 1 si un souci.
'use strict';
var fs = require('fs'), path = require('path'), S = require('./cabine-secrets.js'), n = 0, ko = 0, D = __dirname, lire = function (f) { return fs.readFileSync(path.join(D, f), 'utf8'); };
function ok(v, t) { n++; if (!v) { ko++; console.log('  ECHEC ' + t); } }
var html = lire('cabine.html'), jeu = lire('cabine.js') + lire('../joueurs/secrets3d.js'), monde = lire('cabine-monde.js'), plat = lire('cabine-plat.js');

// les fichiers, les éléments, les vues
(html.match(/(?:src|href)="([^"#]+)"/g) || []).forEach(function (m) { var u = m.replace(/^\w+="|"$/g, '').split('?')[0]; if (!/^(data|https?):/.test(u)) ok(fs.existsSync(path.join(D, u)), 'fichier absent : ' + u); });
(lire('cabine.js') + monde + plat).replace(/(?:from |import\()'([^']+)'/g, function (_, u) { ok(fs.existsSync(path.join(D, u.split('?')[0])), 'module absent : ' + u); });
(jeu.match(/\$\('(\w+)'\)/g) || []).forEach(function (m) { var id = m.slice(3, -2); ok(html.indexOf('id="' + id + '"') > 0 || jeu.indexOf('id="' + id + '"') > 0, 'élément absent : ' + id); });
var V = {}; new Function('V', lire('cabine-vues.js').replace(/export const VUES =/, 'V.v ='))(V); V = V.v;
S.PETITS.map(function (p) { return p.id; }).concat(['accueil', 'siege', 'range', 'coin', 'mur', 'calendrier', 'clavier'], S.LISTE[0].niveaux[2].trois.map(function (t) { return t.vue; })).forEach(function (v) { ok(V[v] && V[v].oeil.length === 3 && V[v].vers.length === 3 && V[v].l > 0 && V[v].h > 0, 'vue absente : ' + v); });
Object.keys(V).forEach(function (v) { ok(fs.existsSync(path.join(D, 'images/cabine', v + '.webp')), 'image de secours absente : ' + v + ' (outils/cabine/images.js)'); });

// le poids : moins de 4 Mo de modèle et de textures, moins de 5 Mo avec tout le code ; les images de secours moins de 1,5 Mo
var poids = function (l) { return l.reduce(function (s, f) { return s + fs.statSync(path.join(D, f)).size; }, 0); }, T = fs.readdirSync(path.join(D, 'textures')).filter(function (f) { return /^cabine-/.test(f); }).map(function (f) { return 'textures/' + f; });
ok(T.length === 5 && T.every(function (f) { return monde.indexOf("'" + f.replace(/^textures\/cabine-|\.webp$/g, '') + "'") > 0; }), 'cinq textures, toutes servies'); var M = poids(T.concat('modeles/cabine/cabine.glb.gz')); ok(M < 4e6, 'modèle et textures : ' + M); ok(M + poids(['cabine.html', 'cabine.css', 'cabine.js', 'cabine-secrets.js', 'cabine-monde.js', 'cabine-vues.js', '../jeu-3d-chateau/lib/three-gltf.min.js']) < 5e6, 'tout compris');
ok(poids(fs.readdirSync(path.join(D, 'images/cabine')).map(function (f) { return 'images/cabine/' + f; })) < 1.5e6, 'images de secours');
ok(/Smithsonian/.test(html) && /CC0/.test(html) && /Lumière ajoutée/.test(html), 'le musée, la licence, ce que nous avons ajouté');

// le premier secret : les mesures du musée donnent bien dix cubes, six libres, deux chacun ; et le tour de ficelle fait la même place
var pied = Math.pow(.3048, 3), tout = 366 * pied, libre = 210 * pied, L = S.LISTE, A = L[0].niveaux, C = L[1].niveaux, O = L[2].niveaux;
ok(S.TOUT === 366 && S.LIBRE === 210 && Math.round(tout) === S.CUBES && Math.round(libre) === 6 && Math.round(tout - libre) === S.PRIS, 'mètres cubes : ' + tout.toFixed(2) + ', ' + libre.toFixed(2)); ok(A[1].bon === (S.CUBES - S.PRIS) / 3 && Math.abs(libre / 3 - A[1].bon) < .1, 'deux mètres cubes chacun'); ok(A[1].vrai.indexOf('2 m sur 1 m 50') > 0 && 2 * 1.5 * 2 === 6, 'la ficelle');
// le calendrier : chaque nombre sous son vrai jour de juillet 1969 (dimanche d'abord), huit croix, une case sans croix
S.CAL.cases.forEach(function (j, i) { if (j) ok(new Date(Date.UTC(1969, 6, j)).getUTCDay() === i % 7, 'le ' + j + ' juillet 1969 est sous le bon jour'); });
var croix = S.CAL.cases.filter(function (_, i) { return S.barree(i); }); ok(croix.length === 8 && croix[0] === 16 && croix[7] === 23 && S.CAL.sans === 24, 'huit croix, du 16 au 23'); ok(new Date(Date.UTC(1969, 6, 16)).getUTCDay() === 3 && /mercredi 16 au mercredi 23/.test(C[1].histoire), 'du mercredi au mercredi');
ok(/23 − 16 \+ 1 = 8/.test(C[1].formule) && 23 - 16 + 1 === 8 && /24 − 16 = 8/.test(C[2].formule) && 24 - 16 === 8, 'les deux façons de compter'); ok(Math.abs(S.CAL.d - S.CAL.g - 8) < .6 && /huit centimètres/.test(C[0].histoire), 'huit centimètres de large'); ok(S.caseOu(0)[0] < S.caseOu(6)[0] && S.caseOu(0)[1] > S.caseOu(7)[1], 'les cases de gauche à droite, de haut en bas');
ok(/imaginons/.test(C[2].histoire) && /pas trouvé la réponse/.test(C[2].histoire) && /D’après le musée/.test(C[0].histoire), 'ce qui est imaginé le dit, et qui l’affirme aussi');
// l'ordinateur : il comprend les ordres du jeu, et rien d'autre
var essai = function (t) { var o = S.ordinateur(), r = null; t.split(' ').forEach(function (k) { r = o.taper(k) || (k === 'ENTR' ? r : null); }); return { r: r, o: o }; };
ok(essai('VERB 3 5 ENTR').r.v === '35', 'verbe 35'); var h = essai('VERB 0 6 NOUN 3 6 ENTR').r; ok(h.v === '06' && h.n === '36' && !h.faux, 'l’heure'); ok(essai('NOUN 3 6 VERB 0 6 ENTR').r.n === '36', 'le nom d’abord marche aussi'); ok(essai('VERB 0 6 NOUN 4 3 ENTR').r.n === '43', 'où nous sommes'); ok(essai('VERB 3 7 ENTR 0 0 ENTR').r.prog === '00', 'programme 00'); ok(essai('VERB 0 6 ENTR').r.faux && essai('VERB 9 9 NOUN 3 6 ENTR').r.faux && essai('ENTR').r.faux, 'le reste est refusé'); ok(essai('VERB 3 7 ENTR 0 ENTR').o.erreur, 'un programme a deux chiffres'); ok(essai('VERB 1 CLR 3 5 ENTR').r.v === '35', 'CLR efface');
var paires = {}; for (var a = 0; a < 10; a++) for (var b = 0; b < 10; b++) paires['' + a + b] = 1; ok(Object.keys(paires).length === O[2].bon, 'cent nombres de deux chiffres');
ok(/\+01332/.test(jeu) && /-16915/.test(jeu) && Math.abs(13 + 19 / 60 - 13.32) < .005 && Math.abs(169 + 9 / 60 - 169.15) < .005, 'l’endroit du retour, en centièmes de degré'); ok(/Nous imaginons/.test(O[2].oui), 'la réponse imaginée le dit');
// les textes
L.forEach(function (s) { ok(s.niveaux.length === 3 && s.nom && s.lieu && s.signe && s.ou.length === 3, s.id); s.niveaux.forEach(function (x, k) { ok(x.q && x.histoire && x.formule && x.sert && x.vrai, s.id + (k + 1) + ' : question, histoire, formule, à quoi ça sert, en vrai'); ok(x.q.length < 150 && x.histoire.length < 260, s.id + (k + 1) + ' : pas trop long');
  (x.trois || (x.aides ? [x] : [])).forEach(function (t) { ok(t.choix.length === 3 && t.aides.length === 3 && t.aides.filter(function (y) { return !y; }).length === 1 && new Set(t.choix).size === 3, s.id + (k + 1) + ' : une seule bonne réponse, une aide à chaque erreur'); }); }); });
var bonnes = []; L.forEach(function (s) { s.niveaux.forEach(function (x) { (x.trois || (x.aides ? [x] : [])).forEach(function (t) { bonnes.push(t.aides.indexOf('')); }); }); }); ok(new Set(bonnes).size === 3, 'la bonne réponse change de place : ' + bonnes);
S.PETITS.forEach(function (p) { ok(p.texte.length < 175 && p.nom && p.ou.length === 3, p.id); }); ok(S.PETITS.length === 8, 'huit petites choses');
var textes = []; (function tout(x) { if (typeof x === 'string') textes.push(x); else if (x && typeof x === 'object') Object.keys(x).forEach(function (k) { tout(x[k]); }); })([L, S.PETITS]); ok(textes.length > 150, 'les textes');
textes.forEach(function (t) { ok(!/["']|\.\.\.| ,| \.|  /.test(t) && !/[^ ][!?;:»]/.test(t.replace(/ [!?;:»]/g, '')), 'ponctuation : ' + t.slice(0, 60)); });
ok(/cabine-v1/.test(lire('../joueurs/joueurs.js')), 'la partie est rangée par joueur'); ok(/href="cabine\.html"/.test(lire('index.html')) && /finCabine/.test(lire('jeu.js')), 'le chemin depuis Mission fusée');
ok(fs.readFileSync(path.join(D, '../outils-jeux/sources.md'), 'utf8').indexOf('La cabine d’Apollo 11') > 0, 'les sources');
console.log(n + ' contrôles. ' + (ko ? ko + ' ÉCHEC(S)' : 'Tout est juste.')); process.exit(ko ? 1 : 0);
