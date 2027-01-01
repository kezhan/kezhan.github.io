/* Checks the plan of the island without a browser, in a second:   node ile-des-jeux/plan/outils/verifier.js
 * every game exists, has its picture and its title, stands in one building only; the places are on the drawing; the village games are those of the 3D village. */
'use strict';
const fs = require('fs'), path = require('path'), ICI = path.join(__dirname, '..'), R = path.join(ICI, '../..'), P = require('../lieux.js'), PORTES = require('../../village/portes.js');
let n = 0, ko = 0; const ok = (v, m) => { n++; if (!v) { ko++; console.log('FAILED  ' + m); } };
const w = {}; new Function('window', fs.readFileSync(path.join(R, 'ile-des-jeux/jeux.js'), 'utf8'))(w); const titres = {}; w.ILE_DES_JEUX.jeux.forEach(j => { titres[j.dossier] = j.titre; });
const vus = {}, ids = {};
ok(P.lieux.length === 8, 'eight places');
for (const l of P.lieux) {
  ok(!ids[l.id] && /^[a-z]+$/.test(l.id), l.id + ': one id'); ids[l.id] = 1; ok(/^#[0-9a-f]{6}$/.test(l.c), l.id + ': a colour'); ok(/^[A-ZÉ].*\.$/.test(l.dit), l.id + ': a sentence');
  ok(l.x > P.vue[0] + 60 && l.x < P.vue[0] + P.vue[2] - 60 && l.y > P.vue[1] + 40 && l.y < P.vue[1] + P.vue[3] - 40, l.id + ': on the drawing');
  ok(l.maisons.length >= 2 && l.maisons.length <= 12, l.id + ': a few buildings');
  for (const [nom, jeux] of l.maisons) { ok(nom && jeux.length >= 1 && jeux.length <= 8, l.id + ' ' + nom + ': one to eight games'); for (const j of jeux) { const d = 'jeu-' + j; ok(!vus[j], j + ' is in two buildings'); vus[j] = l.id; ok(fs.existsSync(path.join(R, d, 'index.html')), d + ' exists'); ok(!!titres[d], d + ' has a title in ile-des-jeux/jeux.js'); ok(fs.existsSync(path.join(R, P.image(j))), d + ': picture ' + P.image(j)); } }
  if (l.entrer) ok(fs.existsSync(path.join(ICI, l.entrer, 'index.html')), l.id + ': the 3D place exists');
}
for (const a of P.lieux) for (const b of P.lieux) if (a.id < b.id) ok(Math.hypot(a.x - b.x, a.y - b.y) > 150, a.id + ' and ' + b.id + ' are far enough for two fingers');
// the doors of the 3D village lead to the same games as the village and the farm of the plan
for (const [id, p] of Object.entries(PORTES.lieux)) for (const [d] of p.jeux) ok(['village', 'ferme'].includes(vus[d.replace(/^jeu-/, '')]), d + ' (door ' + id + ' of the 3D village) is in the village or the farm of the plan');
// the three things a newcomer must find: the fish, the crossroads, the oldest thing
ok(vus['3d-ocean'] === 'port' && vus.route === 'village' && P.lieux.find(l => l.id === 'temps').maisons[0][1][0] === '3d-dinos', 'the fish are at the harbour, the crossroads in the village, the dinosaurs first on the path of time');
const svg = fs.readFileSync(path.join(ICI, 'ile.svg'), 'utf8'); ok(svg.includes('viewBox="' + P.vue.join(' ') + '"') && !/<text|<image|href/.test(svg) && svg.length < 12000, 'the drawing: same frame, no text, no outside file, light');
const html = fs.readFileSync(path.join(ICI, 'index.html'), 'utf8'); for (const f of ['style.css', 'lieux.js', 'plan.js', '../jeux.js', '../village/voix.js', '../../jeux/retour.js', '../../joueurs/joueurs.js']) ok(html.includes(f), 'the page loads ' + f);
ok(fs.readFileSync(path.join(R, 'jeux/retour.js'), 'utf8').includes("'plan'"), 'a game opened from the plan comes back to the plan (jeux/retour.js)');
ok(/href="plan\/"/.test(fs.readFileSync(path.join(R, 'ile-des-jeux/index.html'), 'utf8')), 'the island in 3D has a door to the plan');
console.log(ko ? ko + ' FAILED of ' + n : n + ' checks, ' + Object.keys(vus).length + ' games in ' + P.lieux.reduce((a, l) => a + l.maisons.length, 0) + ' buildings. All good.'); process.exit(ko ? 1 : 0);
