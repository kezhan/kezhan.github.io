// node jeu-riviere/verifier.js : les quatorze escales jouées sans écran, tous les choix, les textes, les îles, les sources. Quelques secondes.
'use strict';
const fs = require('fs'), path = require('path'); global.window = global; global.Dessins = require('../jeu-musee/dessins.js'); global.Ville = require('./ville.js'); const D = global.Dessins, E = require('./escales.js'), V = global.Ville; let n = 0, ko = 0;
const ok = (v, t) => { n++; if (!v && ko++ < 40) console.log('✗ ' + t); }, lu = f => fs.readFileSync(path.join(__dirname, f), 'utf8'), bon = t => typeof t === 'string' && t.length > 0 && !/NaN|undefined|null|Infinity|\[object/.test(t), phrase = (t, x, max) => ok(bon(t) && !/'|  /.test(t) && t.length <= max, x + ' : ' + (t && t.length) + ' « ' + t + ' »');

/* ---------- les fiches ---------- */
ok(E.L.length === 14 && new Set(E.L.map(q => q.id)).size === 14, 'quatorze escales'); ok(E.L[0].id === 'vois' && E.L[1].id === 'ressens', 'on commence par ce que je vois, puis ce que je ressens');
ok('conteur humaniste baroque classique fable lumieres romantique realiste symboliste surrealiste absurde nouveau'.split(' ').every((id, i) => E.L[i + 2].id === id), 'dans l’ordre du temps');
const cites = E.L.map(q => q.extrait && q.extrait.t).filter(Boolean);
E.L.forEach(q => {
  phrase(q.nom, q.id, 32); phrase(q.court, q.id, 18); phrase(q.dit, q.id, 140); phrase(q.bravo, q.id, 130); phrase(q.non, q.id, 80); phrase(q.oui, q.id, 90); phrase(q.idee, q.id, 200); phrase(q.quand, q.id, 32); ok(/^Non /.test(q.non) && /^Oui /.test(q.oui), q.id + ' : à quoi dit-on non, et oui');
  ok(/^#[0-9a-f]{6}$/.test(q.ton) && q.niv >= 3 && q.niv <= 10, q.id + ' : couleur et niveau'); ok(q.bouts.length === 4 && new Set(q.bouts).size === 4, q.id + ' : quatre morceaux à toucher'); q.bouts.forEach(t => { phrase(t, q.id, 70); ok(!cites.some(c => c.includes(t)), q.id + ' : un morceau n’est pas une citation'); });
  // un extrait est court, signé et situé ; les auteurs encore protégés ne sont pas recopiés
  if (q.extrait) { ok(q.extrait.t.length <= 125 && q.extrait.qui && /\d{4}|siècle|chapitre/.test(q.extrait.ou), q.id + ' : extrait court et situé'); phrase(q.extrait.note, q.id, 190); if (q.extrait.vers) ok(q.extrait.vers.join(' ') === q.extrait.t, q.id + ' : les vers'); } else phrase(q.livre, q.id, 260);
  ok(!q.extrait || !/Beckett|Ionesco|Robbe|Sarraute|Breton|Duras|Butor/.test(q.extrait.qui), q.id + ' : auteur protégé');
  if (q.id !== 'vois' && q.id !== 'ressens') { phrase(q.indice, q.id, 120); phrase(q.car, q.id, 130); ok(!cites.some(c => c === q.indice), q.id + ' : la phrase à deviner est de nous'); } else ok(!q.indice, q.id + ' : pas une époque à deviner');
});
ok(new Set(E.L.map(q => q.indice).filter(Boolean)).size === 12, 'douze phrases à reconnaître');

/* ---------- jouer : la solution, puis le hasard, puis des touches qui n'existent pas ---------- */
function etat(q, m, x) {
  const s = m.svg(); ok(bon(s) && s.length > 2000, q.id + x + ' : dessin'); ok((s.match(/<g[ >]/g) || []).length === (s.match(/<\/g>/g) || []).length, q.id + x + ' : groupes fermés'); ok((s.match(/id="(\w+)"/g) || []).every((k, i, l) => l.indexOf(k) === i), q.id + x + ' : noms de dégradés en double');
  const z = m.zones(), b = m.boutons(); ok(m.fini || z.length + b.length > 0, q.id + x + ' : rien à toucher'); ok([z, b].every(w => new Set(w.map(k => k.id)).size === w.length), q.id + x + ' : deux touches du même nom');
  z.forEach(k => ok(k.nom && k.l >= 56 && k.h >= 56 && k.x - k.l / 2 >= 0 && k.x + k.l / 2 <= 360 && k.y - k.h / 2 >= 0 && k.y + k.h / 2 <= 300, q.id + x + ' : zone ' + k.id + ' ' + [k.x, k.y, k.l, k.h]));
  z.forEach((k, i) => z.slice(i + 1).forEach(j => ok(Math.abs(k.x - j.x) >= (k.l + j.l) / 2 - 1 || Math.abs(k.y - j.y) >= (k.h + j.h) / 2 - 1, q.id + x + ' : ' + k.id + ' recouvre ' + j.id)));
  m.page().forEach(t => phrase(t, q.id + x + ' page', 130)); return z.concat(b).map(k => k.id);
}
const faits = {};
E.L.forEach(q => {
  for (let g = 1; g <= 60; g++) {
    const A = D.alea(g), m = q.cree({ alea: D.alea(g) }); let k = 0; ok(!m.fini, q.id + ' : fini avant de jouer');
    while (!m.fini && k++ < 300) {
      const l = etat(q, m, ' ' + g + '.' + k), but = g % 2 ? m.suite() : l[Math.floor(A() * l.length)]; if (g === 1) { ok(m.touche('rien') === null, q.id + ' : une touche inconnue'); ok(l.map(String).includes(String(m.suite())), q.id + ' : la suite se voit'); }
      const r = m.touche(String(but)); if (r) { phrase(r.bulle, q.id + ' bulle', 175); ok(Array.isArray(r.neuf) && r.neuf.every(bon), q.id + ' : phrases neuves'); r.neuf.forEach(t => ok(m.page().includes(t) || q.id === 'classique', q.id + ' : « ' + t + ' » manque sur la page')); if (r.note) ok(/^(violon|koto|corde|mains)$/.test(r.note[0]) && r.note[1] > 60, q.id + ' : note ' + r.note); if (m.fini) ok(r.bulle === q.bravo, q.id + ' : le mot de la fin'); }
    }
    ok(m.fini, q.id + ' : impossible à finir, partie ' + g); etat(q, m, ' fin'); ok(m.page().length >= 1 && m.touche('chat') === null, q.id + ' : finie, plus rien ne bouge'); if (g % 2) faits[q.id] = Math.max(faits[q.id] || 0, k);
  }
});
ok(Object.values(faits).every(k => k <= 9), 'une escale reste courte ' + JSON.stringify(faits));
// la voix du classique compte juste : ses alexandrins ont été comptés à la main ; ils ne changent pas par accident
{ const m = E.finie('classique').page().join(' '); ok(E.un('classique').indice === 'Il pleut, Seigneur, il pleut, et mon cœur se défend.' && m.length > 20, 'les vers du classique'); }

/* ---------- ailleurs, et les adresses ---------- */
ok(E.A.length >= 15 && E.L.every(q => E.ailleurs(q.id).length >= 1), 'chaque escale a son ailleurs'); ['Chine', 'Japon', 'Inde', 'Perse', 'Mali', 'Cuba', 'Brésil', 'Nigeria'].forEach(p => ok(E.A.some(a => a.ou.includes(p)), 'il manque : ' + p));
E.A.forEach(a => { ok(E.un(a.apres), a.id + ' : son escale'); phrase(a.titre, a.id, 44); phrase(a.texte, a.id, 230); phrase(a.quand, a.id, 32); ok(bon(a.d()), a.id + ' : dessin'); if (a.lien) { ok(fs.existsSync(path.join(__dirname, '..', a.lien[0], 'index.html')), a.id + ' : lien'); ok(require('../jeu-musee/oeuvres.js').un(a.lien[1]), a.id + ' : l’œuvre ' + a.lien[1] + ' au musée'); } });
const src = lu('../outils-jeux/sources.md').split(/^## /m).find(t => /^La rivière des histoires/.test(t)) || ''; ok(/extraits? de recherche/.test(src), 'sources : dire ce qui a été lu'); E.L.map(q => q.id).concat(E.A.map(a => a.id)).forEach(id => ok(src.includes('`' + id + '`'), 'sources : ' + id));

/* ---------- ce que l'enfant écrit ne part pas ---------- */
const code = ['jeu.js', 'escales.js', 'ville.js', 'voix.js', 'index.html'].map(lu).join('\n'); ok(!/fetch\(|XMLHttpRequest|sendBeacon|WebSocket|https?:\/\/|<form/.test(code), 'rien ne sort de l’appareil'); ok(/Joueurs\.difficulte|J\.difficulte/.test(code) && !/\b\d+ ans\b/.test(lu('jeu.js')), 'pas d’âge affiché'); ok(/localService === true/.test(lu('voix.js')), 'la page de l’enfant n’est lue que par une voix de l’appareil'); Object.values(V.LIEUX).forEach(z => ok(z.length === 4 || z.l >= 60, 'lieux'));
console.log(n + ' contrôles, ' + ko + ' échec' + (ko > 1 ? 's' : '') + ' ; touchers par escale : ' + JSON.stringify(faits)); process.exit(ko ? 1 : 0);
