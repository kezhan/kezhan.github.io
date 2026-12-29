// node jeu-philo/verifier.js : relit les vingt-trois questions et les penseurs, joue chacune sans écran, refait les calculs par un autre chemin, et prouve qu'un avis n'est jamais corrigé ni gardé. Quelques secondes.
'use strict';
const X = require('./questions.js'), D = require('./dessins.js'), T = require('./penseurs.js'), jouer = require('./outils/gestes.js'), fs = require('fs'), path = require('path'), R = path.join(__dirname, '..'); let n = 0, ko = 0;
const ok = (v, t) => { n++; if (!v && ko++ < 40) console.log('✗ ' + t); }, lu = f => fs.readFileSync(path.join(__dirname, f), 'utf8'), sain = t => !/NaN|undefined|null|Infinity/.test(t), hasard = g => { let a = g * 7919 + 1; return () => (a = a * 16807 % 2147483647) / 2147483647; };
function phrase(t, x, max = 240) { ok(typeof t === 'string' && /[.!?…]( »)?$/.test(t) && t.length <= max && sain(t) && !/ {2}|[a-z]'[a-zé]/.test(t), x + ' : phrase « ' + t + ' » ' + String(t).length); }

/* ---------- la fiche de chaque question ---------- */
const L = X.liste, id = l => l.map(x => x.id), Z = { dire(t) { phrase(t, 'conseil', 130); }, bruit() {}, anime(ms, f) { f(0.4); f(1); } };
ok(L.length === 23 && new Set(id(L)).size === 23 && X.ST.length === 5 && X.ST.every((_, i) => L.filter(x => x.st === i).length >= 3), 'vingt-trois questions, cinq routes'); ok(L.every((x, i) => !i || x.st > L[i - 1].st || x.st === L[i - 1].st && x.niv >= L[i - 1].niv), 'du plus simple au plus savant sur chaque route');
const vus = new Set(), reponses = {};
L.forEach(x => {
  const E = x.etapes, avis = E.filter(q => q.avis && !q.pari), der = E[E.length - 1], qui = E.filter(q => q.qui), i1 = E.findIndex(q => q.si), i2 = E.findIndex(q => q.qui);
  ok(D.icone(x.id).length > 150 && x.titre.length <= 32 && /\?$/.test(x.titre) && /\?$/.test(x.retiens) && x.niv >= 3 && x.niv <= 9 && x.liens.length > 0, x.id + ' : fiche entière'); [[x.retiens, 130], [x.dit1, 100], [x.dit2, 100], [x.loin, 340]].forEach(q => phrase(q[0], x.id, q[1]));
  // l'expérience avant les penseurs, au moins deux voix, et l'avis demandé avant puis après
  if (x.voix) ok(i1 === 0 && !qui.length && x.voix.length === 2 && x.niv <= 4, x.id + ' : sans penseur, deux enfants parlent'); else ok(i1 >= 0 && i1 < i2 && qui.length >= 2 && new Set(qui.map(q => q.qui[0])).size === qui.length, x.id + ' : on essaie d’abord, puis deux voix au moins'); ok(qui.every((q, i) => (q.qui[1] || '') === (i ? qui[i - 1].qui[0] : '')), x.id + ' : chacun répond au précédent'); qui.forEach(q => { ok(T.tous[q.qui[0]], x.id + ' : penseur ' + q.qui[0]); vus.add(q.qui[0]); });
  if (x.vrai) phrase(x.vrai, x.id, 170); if (x.plus) { const y = L.find(q => q.id === x.plus); ok(y && y.niv > x.niv && y.st === x.st, x.id + ' : la question qui creuse est plus savante'); }
  ok(avis.length === 2 && der === avis[1], x.id + ' : l’avis, une fois avant, une fois à la fin'); if (x.id !== 'caverne') ok(x.id === 'verifier' || avis[0].avis.join() === der.avis.join(), x.id + ' : c’est le même avis, que l’on peut changer');
  E.forEach((q, i) => { ok([q.si, q.avis, q.qui, q.choix].filter(Boolean).length === 1, x.id + ' étape ' + (i + 1) + ' : un seul genre'); if (q.avis || q.qui) ok(!q.oui && !q.non, x.id + ' étape ' + (i + 1) + ' : un avis n’est ni juste ni faux'); });
  ok(E.filter(q => q.choix).length >= 2, x.id + ' : deux choses à vérifier au moins');
  for (let g = 0; g < 30; g++) {
    X.Q.source = hasard(g); const e = x.init(); e.o = e.o || {};
    E.forEach((q, i) => {
      if (q.ouvre) e.o[q.ouvre] = 1; if (q.debut) q.debut(e); const v = z => typeof z === 'function' ? z(e) : z, t = x.id + ' étape ' + (i + 1); ok(JSON.stringify(JSON.parse(JSON.stringify(e))) === JSON.stringify(e), t + ' : l’état se garde'); ok(sain(x.scene(e)) && sain(x.lire(e)) && x.lire(e).length <= 30, t + ' : dessin, ' + x.lire(e)); phrase(v(q.dit), t);
      if (q.avis) ok(q.avis.length >= 2 && q.avis.every(a => a.length <= 30 && !/ne sais pas/i.test(a)), t + ' : avis');
      if (q.choix) { const c = v(q.choix); ok(c.length >= 2 && new Set(c).size === c.length && c.every(a => a.length <= 56), t + ' : réponses ' + c); phrase(v(q.oui), t, 170); phrase(v(q.non), t, 130); reponses[x.id + i] = c; }
      if (q.si) { ok(!q.si(e), t + ' : gagnée d’avance'); jouer(x, e, i, Z); ok(q.si(e), t + ' : impossible à faire'); phrase(v(q.oui), t, 130); ok(sain(x.scene(e)) && x.lire(e).length <= 30, t + ' : dessin après, ' + x.lire(e)); }
    });
  }
  x.liens.forEach(l => ok(fs.existsSync(path.join(__dirname, l[0].split('#')[0], /\.html$/.test(l[0].split('#')[0]) ? '' : 'index.html')), x.id + ' : lien ' + l[0])); x.liens.filter(l => /jeu-origines\/#/.test(l[0])).forEach(l => ok(fs.readFileSync(path.join(R, 'jeu-origines/histoires.js'), 'utf8').includes("{ id: '" + l[0].split('#')[1] + "'"), x.id + ' : histoire ' + l[0]));
});

/* ---------- les calculs, refaits par un autre chemin ---------- */
const F = X.FETE.map(q => q[1].reduce((a, b) => a + b, 0)); ok(X.FETE.every(q => q[1].length === 5) && F[0] === 4 * 3 - 5 && F[0] === 7 && F[1] === 5 * 1 && F[0] > F[1], 'la fanfare 7, le jeu calme 5 : ' + F); ok(F[2] < F[0], 'chacun son livre ne dépasse pas la fanfare, sinon la phrase de Bentham serait fausse : ' + F);
const parts = []; for (let a = 0; a <= 8; a++) if (a * 1 === (8 - a) * 3) parts.push(a); ok(String(parts) === '6', 'huit pommes, trois fois plus pour Lina : une seule solution'); const pommes = Object.values(reponses).find(c => c[0] === '6'); ok(pommes && pommes.filter(c => parts.includes(+c)).length === 1, 'une seule réponse juste pour les pommes');
{ const g = L.find(x => x.id === 'gateau'); for (let c = 10; c <= 90; c++) { const e = g.init(); e.o = {}; e.c = c; const t = [0, 1].map(s => { e.sort = s; return g.etapes[0].oui(e); }); ok(Math.abs(c - 50) < 2 ? t.every(m => /même part/.test(m)) : /grande/.test(t[c > 50 ? 0 : 1]) && /petite/.test(t[c > 50 ? 1 : 0]), 'gâteau coupé à ' + c + ' : on dit bien quelle part on a'); } }
{ const s = L.find(x => x.id === 'soleil'); for (let g = 0; g < 200; g++) { X.Q.source = hasard(g); const e = s.init(); ok(e.der >= 4 && e.der <= 8, 'soleil : la boule bleue vient après plusieurs jaunes'); } }

/* ---------- les couleurs de « bleus » et « decoupe » : la clarté suffit, avec tous les yeux ---------- */
{ // Viénot, Brettel et Mollon (1999) pour protan et deutan ; une matrice courante pour tritan ; gris : aucune couleur vue. La clarté est celle du modèle Oklab.
  const lin = h => [1, 3, 5].map(i => parseInt(h.slice(i, i + 2), 16) / 255).map(q => q <= 0.04045 ? q / 12.92 : ((q + 0.055) / 1.055) ** 2.4), V = { normale: [[1, 0, 0], [0, 1, 0], [0, 0, 1]], protan: [[0.11238, 0.88762, 0], [0.11238, 0.88762, 0], [0.00401, -0.00401, 1]], deutan: [[0.29275, 0.70725, 0], [0.29275, 0.70725, 0], [-0.02234, 0.02234, 1]], tritan: [[1, 0.15236, -0.15236], [0, 0.86717, 0.13283], [0, 0.86717, 0.13283]], gris: [[0.2126, 0.7152, 0.0722], [0.2126, 0.7152, 0.0722], [0.2126, 0.7152, 0.0722]] };
  const clarte = v => { const [a, b, c] = v.map(q => Math.max(0, q)); return 0.2104542553 * Math.cbrt(0.4122214708 * a + 0.5363325363 * b + 0.0514459929 * c) + 0.7936177850 * Math.cbrt(0.2119034982 * a + 0.6806995451 * b + 0.1073969566 * c) - 0.0040720468 * Math.cbrt(0.0883024619 * a + 0.2817188376 * b + 0.6299787005 * c); }, vue = (h, M) => clarte(M.map(l => l.reduce((s, k, i) => s + k * lin(h)[i], 0)));
  for (const [nom, M] of Object.entries(V)) { const t = [0, 1, 2, 3, 4, 5, 6].map(i => vue(X.bleuvert(i / 6), M)); ok(t.every((q, i) => !i || q - t[i - 1] > 0.025), nom + ' : les sept tissus se rangent à la clarté ' + t.map(q => q.toFixed(3))); X.ESSAIS.forEach((q, i) => { const d = Math.abs(vue(X.grande(q[0]), M) - vue(X.grande(q[1]), M)); ok(d > 0.05, nom + ' : les deux bleus de l’essai ' + (i + 1) + ' se distinguent, ' + d.toFixed(3)); }); }
  const b = L.find(x => x.id === 'bleus'), et = b.etapes.findIndex(q => typeof q.dit === 'function'); for (let a = 0; a <= 100; a += 4) for (let k = 0; k <= 100; k += 4) { const e = b.init(); e.o = { trait: 1, voir: 1 }; e.inv = 1; e.a = a; e.b = k; ok((/se touchent/.test(b.etapes[et].dit(e))) === (Math.abs(a - k) <= 4) && sain(b.scene(e)), 'deux traits, ' + a + ' et ' + k); }
  for (let g = 0; g < 200; g++) { X.Q.source = hasard(g); const e = b.init(); ok(e.ordre.slice().sort().join() === '0,1,2,3,4,5,6' && e.ordre[0] !== 0, 'bleus : sept tissus mélangés'); }
}

/* ---------- les penseurs ---------- */
const P = T.ordre; ok(P.length === Object.keys(T.tous).length && P.every((k, i) => !i || T.tous[k].an >= T.tous[P[i - 1]].an), 'la frise est rangée'); ok(P.every(k => vus.has(k)), 'personne sur la frise sans sa question : ' + P.filter(k => !vus.has(k)));
P.forEach(k => {
  const q = T.tous[k]; ok(q.nom && T.court(k).length <= 18 && q.nom.length <= 27 && q.ou.length <= 44 && q.quand.length <= 44, k + ' : nom, lieu, date'); phrase(q.idee, k, 90); ok(!!q.img !== !!q.sans, k + ' : une image, ou la raison de son absence'); if (q.sans) phrase(q.sans, k, 90);
  if (q.img) { const f = path.join(__dirname, 'portraits', k + '.webp'); ok(fs.existsSync(f) && fs.statSync(f).size <= 120 * 1024 && fs.readFileSync(f).slice(8, 12).toString() === 'WEBP', k + ' : portrait en webp de 120 Ko au plus'); ok(q.img.length === 4 && q.img[1] && /^(domaine public|CC0|CC BY(-SA)? \d\.\d)$/.test(q.img[2]), k + ' : auteur et licence'); phrase(q.img[3], k, 100); ok(/^https:\/\/commons\.wikimedia\.org\/wiki\/File:[^ ]+$/.test(T.page(k)), k + ' : page du fichier'); }
}); fs.readdirSync(path.join(__dirname, 'portraits')).forEach(f => ok(T.tous[f.replace('.webp', '')] && T.tous[f.replace('.webp', '')].img, 'portrait sans penseur : ' + f));
const src = fs.readFileSync(path.join(R, 'outils-jeux/sources.md'), 'utf8'), ici = (src.split(/^## /m).find(s => /jeu-philo/.test(s.split('\n')[0])) || '').toLowerCase(); ok(ici.length > 2000, 'sources.md : la section du jeu'); P.forEach(k => ok(ici.includes(T.court(k).replace(/^(Le |Les penseurs |M\. |S\. de |Mary |Ifeanyi |Kwame |Amartya |Benjamin )/, '').toLowerCase()), 'sources.md parle de ' + T.court(k)));

/* ---------- les citations : seulement celles que les sources donnent ---------- */
const CITEES = ['Je pense, donc je suis.', 'Nul homme n’a droit à la vérité qui nuit à autrui.', 'Ce qui trouble les hommes, ce ne sont pas les choses, mais leurs opinions sur les choses.', 'l’existence précède l’essence', 'la première fois comme tragédie, la seconde fois comme farce', 'L’histoire ne se répète pas, elle rime.', 'Les limites de mon langage signifient les limites de mon monde.']; CITEES.forEach(c => { ok(JSON.stringify(L, (k, v) => typeof v === 'function' ? String(v) : v).includes('« ' + c + ' »'), 'citation employée : ' + c); ok(ici.includes(c.toLowerCase().replace(/\.$/, '')), 'sources.md donne la source de : ' + c); });

/* ---------- rien ne sort, aucun avis gardé, pas d'âge ---------- */
['voix.js', 'dessins.js', 'questions.js', 'penseurs.js', 'jeu.js', 'index.html', 'style.css'].forEach(f => { const t = lu(f), nu = t.replace(/\/\*[\s\S]*?\*\/|\/\/ .*/g, ''); ok(!/fetch\(|XMLHttpRequest|sendBeacon|WebSocket|getUserMedia/.test(t) && (f === 'penseurs.js' ? t.match(/https?:\/\//g).length === 1 : !/https?:\/\//.test(t.replace('http://www.w3.org/2000/svg', ''))), f + ' : rien ne sort'); if (f !== 'penseurs.js') ok(!/\bâge\b|\d+ ans\b(?! plus t)/.test(nu), f + ' : pas d’âge ' + (/.{20}(\bâge\b|\d+ ans\b).{20}/.exec(nu) || '')); });
const J = lu('jeu.js'); ok(J.match(/garder\(/g).length === 3 && /garder\(CLE, memo\)/.test(J) && /garder\(JOURNAL, \{ muet: S\.muet \}\)/.test(J) && !/memo\.avis|memo\[/.test(J), 'les avis ne sont gardés nulle part'); ok(J.match(/J\.resultat\(/g).length === 1 && /function repondre[\s\S]{0,260}J\.resultat/.test(J), 'seules les réponses vérifiables comptent pour le niveau'); ok(/Je ne sais pas/.test(J), 'on peut toujours ne pas savoir');
ok((lu('questions.js') + lu('dessins.js')).match(/Math\.random/g).length === 1, 'une seule source de hasard, que les essais savent rejouer'); ok(/pagehide/.test(lu('voix.js')) && /visibilitychange/.test(lu('voix.js')), 'tout s’arrête quand on part');
console.log(n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
