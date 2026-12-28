// node jeu-raconter/verifier.js : relit tous les numéros (textes, images, explications, liens, sources), refait les calculs et les jeux de lettres qui se vérifient, et prouve que rien ne sort de la page. Quelques secondes.
'use strict';
const fs = require('fs'), path = require('path'), R = path.join(__dirname, '..'); require('./images.js'); const IM = global.ImagesRaconter, N = require('./numeros.js'), T = require('./theatre.js'); let n = 0, ko = 0;
const ok = (v, t) => { n++; if (!v && ko++ < 40) console.log('✗ ' + t); }, lu = f => fs.readFileSync(path.join(__dirname, f), 'utf8'), L = N.L, de = g => L.filter(x => x.g === g), sain = t => !/NaN|undefined|null|Infinity/.test(t);
const nu = t => t.toLowerCase().normalize('NFD').replace(/[\u0300-\u036f]/g, '').replace(/œ/g, 'oe');

/* ---------- le compte y est ---------- */
ok(de('blague').length + de('devinette').length >= 40, 'quarante blagues et devinettes au moins'); ok(de('vrai').length >= 20, 'vingt histoires vraies au moins'); ok(N.GENRES.length === 6 && N.GENRES.every(g => de(g[0]).length >= 5), 'six chapeaux, bien garnis'); ok(new Set(L.map(x => x.id)).size === L.length && new Set(L.map(x => x.t)).size === L.length, 'chacun son nom');
N.GENRES.forEach(g => ok(de(g[0]).filter(x => x.niv <= 5).length >= 3, g[0] + ' : de quoi tirer trois cartes dès le début')); ok(L.filter(x => !x.lg && x.niv <= 5).length >= 35, 'beaucoup pour les premiers niveaux');

/* ---------- chaque numéro ---------- */
// on rit avec, pas contre ; et rien qui fasse peur ou honte
const NON = /\b(blondes?|belges?|suisses? (?:qui|trop)|gros(?:se)? (?:dame|monsieur|femme)|obese|moche|debile|idiote?|imbecile|stupide|nul(?:le)?|fou|folle|bete comme|pet|prout|mort|tuer?|sang coule|arme|fusil)\b/;
L.forEach(x => {
  const w = x.id + ' : ', tout = [x.t, x.x, x.fr || ''].concat(x.m, x.L || [], x.c.map(c => c[1])), S = ['mot', 'son', 'logique', 'surprise', 'idee', 'langue'];
  ok(/^[a-z0-9-]{2,20}$/.test(x.id) && x.niv >= 3 && x.niv <= 9 && S.includes(x.s) && N.GENRES.some(g => g[0] === x.g), w + 'fiche'); ok(x.t.length <= 48, w + 'titre court'); ok(x.m.length === 2 || x.m.length === 3, w + 'deux ou trois morceaux'); if (x.L) ok(x.L.length === x.m.length && x.L.join('').length > x.m.join('').length, w + 'la version longue a les mêmes morceaux, en plus long');
  ok(x.im.length === 3 && x.im.concat(x.c.map(c => c[0])).every(i => IM[i]), w + 'images'); ok(x.m.length === 2 || new Set(x.im).size === 3, w + 'trois images différentes pour s’en souvenir'); ok(x.im[0] !== x.im[2], w + 'la première et la dernière image diffèrent');
  const justes = x.c.filter(c => c[2]).length; ok(x.c.length === 3 && new Set(x.c.map(c => c[1])).size === 3 && (justes === 1 || justes === 2 && x.s === 'mot'), w + 'trois idées, une ou deux justes'); ok(x.c.every(c => c[1].length <= 62) && x.x.length <= 175 && /[.!?»]$/.test(x.x), w + 'explication');
  ok(tout.every(t => typeof t === 'string' && sain(t) && t.length <= (x.lg ? 180 : 160) && !/ {2}|\.\.\./.test(t)), w + 'textes propres'); if (!x.lg) ok(tout.every(t => !/[a-zà-ü]'[a-zà-ü]/i.test(t) && !/[^ «\u00a0?!…][?!:;]/.test(t.replace(/»[?!]/g, ''))), w + 'apostrophes et espaces à la française ' + tout.filter(t => /[a-zà-ü]'[a-zà-ü]/i.test(t) || /[^ «\u00a0?!…][?!:;]/.test(t)));
  ok(!NON.test(nu(tout.join(' '))), w + 'gentil : ' + (NON.exec(nu(tout.join(' '))) || '')); ok(!!x.lg === !!x.fr || x.g === 'virelangue' && x.lg, w + 'une langue étrangère a sa traduction'); if (x.lg) ok(['de-DE', 'en-GB', 'zh-CN'].includes(x.lg) && x.niv >= 8 && x.fr, w + 'langue');
  if (x.g === 'devinette') ok(/\?$/.test(x.m[0]) && x.m.length === 2, w + 'une devinette est une question'); if (x.g === 'vrai') ok(x.j && x.L && x.s === 'idee', w + 'une histoire vraie a son jeu et sa version longue');
  if (x.j) ok(fs.existsSync(path.join(__dirname, x.j[0], /\.html$/.test(x.j[0]) ? '' : 'index.html')) && x.j[1].length <= 34, w + 'lien ' + x.j[0]);
  if (x.g === 'devinette') { const r = nu(x.m[1]).replace(/[^a-z ]/g, ' ').trim().split(/ +/).filter(m => m.length > 4); ok(!r.some(m => nu(x.m[0]).includes(m)), w + 'la question ne donne pas la réponse'); }
});

/* ---------- ce qui se recalcule ---------- */
for (let k = 1; k <= 10; k++) ok(((k + 4) * 2 - 6) / 2 - k === 1, 'le nombre deviné : ' + k); ok(/ajoute quatre/i.test(N.un('treize').m[0]) && /Enlève six/.test(N.un('treize').m[1]), 'et c’est bien ce que dit la carte');
{ const q = nu(N.un('lettrem').m[0]); ok(/minute/.test(q) && /moment/.test(q) && [['minute', 1], ['moment', 2]].every(([m, k]) => m.split('m').length - 1 === k), 'la lettre m : une fois dans minute, deux fois dans moment'); }

/* ---------- les dessins ---------- */
Object.keys(IM).forEach(k => ok(/^-?[\d.]+ -?[\d.]+ [\d.]+ [\d.]+$/.test(IM[k][0]) && IM[k][1].length > 40 && sain(IM[k][1]), 'image ' + k));
const servies = new Set(L.flatMap(x => x.im.concat(x.c.map(c => c[0]))).concat(N.ATELIER.flatMap(a => [a[1], a[3]]), N.QUI.map(q => q[2]), ['carnet', 'crayon', 'tortue', 'chat', 'courir'])); ok(Object.keys(IM).every(k => servies.has(k)), 'aucune image inutile : ' + Object.keys(IM).filter(k => !servies.has(k)));
['attend', 'ecoute', 'retient', 'rit', 'etonne', 'baille', 'bravo', 'sourit'].forEach(h => ok(sain(T.salle(h)) && T.salle(h).length > 5000, 'le public : ' + h)); N.GENRES.forEach(g => ok(sain(T.chapeau(g[0])) && T.TONS[g[0]], 'chapeau ' + g[0])); L.forEach(x => ok(sain(T.numero(x.im[0]) + T.trois(x.im, 3, 1, 1) + T.tirage(x.g, x.im[0])), 'scènes de ' + x.id));

// la voix qui monte : aucun morceau de phrase ne passe sur une perle, sur l'image ni sur un autre morceau
{ const src = lu('jeu.js'), prends = nom => (new RegExp('function ' + nom + '\\(t\\) \\{.*\\}').exec(src) || [''])[0], F = new Function(prends('courte') + prends('groupes') + 'return function (t) { return groupes(courte(t)); };')();
  let vus = 0; L.filter(x => x.m.length > 1).forEach(x => { const m = F(x.m[x.m.length - 2]), k = m.length, P = m.map((_, i) => [34 + i * (k > 1 ? 232 / (k - 1) : 0), 168 - 88 * Math.pow(k > 1 ? i / (k - 1) : 1, 1.35)]); vus++; ok(T.placer(m, P, true).every(o => o.cout < 1000), x.id + ' : les morceaux se lisent (' + m.join(' / ') + ')'); }); ok(vus > 30, 'des phrases à perles : ' + vus); }

/* ---------- l'atelier et ceux qui écoutent ---------- */
ok(N.ATELIER.length >= 8 && N.ATELIER.every(a => IM[a[1]] && IM[a[3]] && /^Une? /.test(a[2]) && /^une? /.test(a[4]) && a[5].length === 3 && a[5].every(q => /^« .+ »$/.test(q) && q.length <= 70) && nu(a[2] + a[4]).split(nu(a[0])).length >= 3), 'l’atelier : le même mot des deux côtés'); ok(!NON.test(nu(JSON.stringify(N.ATELIER))), 'l’atelier est gentil');
const mi = fs.readFileSync(path.join(R, 'joueurs/missions.js'), 'utf8'), motif = /ESSAI = (\/.+?\/), RACONTER/.exec(mi), re = motif && new RegExp(motif[1].slice(1, -1)); ok(re, 'le motif des missions'); N.QUI.forEach(q => { ok(IM[q[2]] && q[1].length <= 40 && /^à /.test(q[3]), 'à qui : ' + q[0]); ok(re.test('raconter/tortue/' + q[0]) === (q[0] !== 'doudou'), q[0] + ' : les missions l’acceptent, sauf le doudou'); }); L.forEach(x => ok(re.test('raconter/' + x.id + '/parent') && ('Raconter : ' + x.t).length <= 60, x.id + ' : la mission passe')); ok(re.test('raconter/moi-12/ami') && !re.test('raconter/../x/ami'), 'les siennes aussi');

/* ---------- les petites histoires des mots, lues chez jeu-origines ---------- */
if (fs.existsSync(path.join(R, 'jeu-origines/histoires.js'))) { const P = (m => m.Petites || m)(require('../jeu-origines/histoires.js')); ok(P.L.length > 9 && P.L.every(h => re.test('raconter/mot-' + h.id + '/parent') && ('Raconter : ' + h.nom).length <= 60 && h.etonne && h.c), 'chacune peut se raconter'); }
/* ---------- les grands récits, lus chez jeu-recits ---------- */
if (fs.existsSync(path.join(R, 'jeu-recits/recits.js'))) { const Q = (m => m.Recits || m)(require('../jeu-recits/recits.js')); ok(Q.L.length >= 7 && Q.L.every(h => re.test('raconter/recit-' + h.id + '/parent') && ('Raconter : ' + h.nom).length <= 60 && h.raconte.length === 3 && h.raconte.every(t => t.length <= 175)), 'chaque grand récit peut se raconter'); }

/* ---------- les sources ---------- */
const src = fs.readFileSync(path.join(R, 'outils-jeux/sources.md'), 'utf8'), ici = src.split(/^## /m).find(s => /jeu-raconter/.test(s.split('\n')[0])) || ''; ok(/extraits seulement/.test(ici), 'sources.md dit ce qui a été lu'); de('vrai').forEach(x => ok(new RegExp('^- ' + x.id + ' : .+(https?://|déjà relu)', 'm').test(ici), 'sources.md : ' + x.id));

/* ---------- rien ne sort, la voix de l'enfant n'est jamais prise ---------- */
['voix.js', 'theatre.js', 'numeros.js', 'jeu.js', 'index.html', 'style.css'].forEach(f => { const t = lu(f), c = t.replace(/\/\*[\s\S]*?\*\/|\/\/ .*/g, ''); ok(!/fetch\(|XMLHttpRequest|sendBeacon|WebSocket|getUserMedia|MediaRecorder|SpeechRecognition/.test(t) && !/https?:\/\//.test(t), f + ' : rien ne sort, rien ne s’enregistre'); ok(!/\bâge\b|\b[3-9] ans\b/.test(c), f + ' : pas d’âge'); });
const J = lu('jeu.js'); ok(J.match(/J\.resultat\(/g).length === 1 && J.match(/garder\(CLE, memo\)/g).length === 2 && J.match(/M\.essayer\(/g).length === 1, 'les points : une seule porte pour chacun'); ok(/q\[0\] !== 'doudou'/.test(J), 'le doudou ne donne pas de points'); ok(/échap|echap\(/.test(J) && !/innerHTML[^;]*\+ m\.q/.test(J), 'la phrase de l’enfant passe par echap'); ok(!/prénom.{0,20}(input|value)/.test(J), 'aucun prénom'); ok(/pagehide/.test(lu('voix.js')) && /visibilitychange/.test(lu('voix.js')), 'tout s’arrête quand on part');
console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
