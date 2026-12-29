// node jeu-briques/verifier.js : sans navigateur, en quelques secondes. Remonte chaque modèle pièce par pièce, refait les comptes avec une autre méthode que pieces.js, essaie des centaines de sacs au hasard, et relit les textes.
'use strict';
const fs = require('fs'), path = require('path'); global.window = global; ['pieces', 'modeles', 'dessins', 'enigmes', 'lois-pile', 'essais', 'pile', 'lois-balance', 'balance', 'lois-maison', 'maison', 'lois-voute', 'voute', 'lois-part', 'part', 'lois-robot', 'robot', '../joueurs/briques'].forEach(f => require('./' + f + '.js'));
const K = global.Briques, M = global.Modeles, D = global.Dessins, E = global.Enigmes; let n = 0, ko = 0; const lu = f => fs.readFileSync(path.join(__dirname, f), 'utf8'), ok = (v, t) => { n++; if (!v && ko++ < 100) console.log('✗ ' + t); };

/* ---------- une deuxième lecture des lois, écrite autrement : la table est une grille de petites cases ---------- */
const VRAIES = { b24: [4, 2, 3], b22: [2, 2, 3], b23: [3, 2, 3], b12: [2, 1, 3], b14: [4, 1, 3], b11: [1, 1, 3], s22: [2, 2, 3], p24: [4, 2, 1], p22: [2, 2, 1], p12: [2, 1, 1], p14: [4, 1, 1] };
ok(K.ORDRE.length === Object.keys(VRAIES).length, 'onze pièces'); K.ORDRE.forEach(t => ok(VRAIES[t] && [K.T[t].w, K.T[t].d, K.T[t].h].join() === VRAIES[t].join(), 'les dimensions de ' + t));
function pleins(p) { const [w, d, h] = VRAIES[p.t], W = p.r % 2 ? d : w, Z = p.r % 2 ? w : d, r = []; for (let i = 0; i < W; i++) for (let j = 0; j < Z; j++) for (let k = 0; k < h; k++) r.push([p.x + i, p.y + k, p.z + j]); return r; }
function plotLa(p, x, z) { if (p.t !== 's22') return true; return [x === p.x, z === p.z, x === p.x + 1, z === p.z + 1][p.r % 4]; }      // le côté haut d'un toit : à l'opposé de sa pente
function relire(l, ou) {      // pose les pièces une à une ; rend la grille
  const G = new Map(), lie = l.map((_, i) => i), de = i => lie[i] === i ? i : (lie[i] = de(lie[i])); let juste = true;
  l.forEach((p, i) => {
    const P = pleins(p), H = VRAIES[p.t][2]; let tenue = p.y === 0; if (!P.every(c => !G.has(c.join()) && c[1] >= 0)) { juste = false; ok(false, ou + ' : la pièce ' + i + ' entre dans une autre'); }
    P.filter(c => c[1] === p.y).forEach(([x, , z]) => { for (let y = p.y; y < p.y + H + 60; y++) if (G.has([x, y, z].join())) { juste = false; ok(false, ou + ' : la pièce ' + i + ' passe sous une autre déjà posée'); } const b = G.get([x, p.y - 1, z].join()); if (b !== undefined && plotLa(l[b], x, z)) { tenue = true; lie[de(b)] = de(i); } });
    if (!tenue) { juste = false; ok(false, ou + ' : la pièce ' + i + ' ne tient à rien'); } P.forEach(c => G.set(c.join(), i));
    // le milieu du poids de chaque morceau, compté case par case, reste au-dessus de ce qui touche la table
    const S = {}; G.forEach((j, c) => { const [x, y, z] = c.split(',').map(Number), s = S[de(j)] = S[de(j)] || { m: 0, x: 0, z: 0, a: [1e9, -1e9, 1e9, -1e9] }, k = l[j].t === 's22' ? 0.65 : 1; s.m += k; s.x += k * (x + 0.5); s.z += k * (z + 0.5); if (!y) s.a = [Math.min(s.a[0], x), Math.max(s.a[1], x + 1), Math.min(s.a[2], z), Math.max(s.a[3], z + 1)]; });
    Object.values(S).forEach(s => { const x = s.x / s.m, z = s.z / s.m; if (!(x > s.a[0] - 1e-9 && x < s.a[1] + 1e-9 && z > s.a[2] - 1e-9 && z < s.a[3] + 1e-9)) { juste = false; ok(false, ou + ' : bascule après la pièce ' + i); } });
  });
  const un = new Set(l.map((_, i) => de(i))).size === 1; ok(un, ou + ' : un seul morceau'); return juste && un;
}

/* ---------- les modèles ---------- */
ok(M.liste.length === 12 && new Set(M.liste.map(m => m.id)).size === 12, 'douze modèles'); [0, 1, 2].forEach(v => ok(M.liste.filter(m => m.niv === v).length >= 3, 'au moins trois modèles au niveau ' + v)); ok(M.liste.filter(m => m.l.every(p => p.t === 'b24' || p.t === 'b22')).length >= 5, 'cinq modèles rien qu’avec les deux briques que tout le monde a');
M.liste.forEach(m => {
  relire(m.l, m.id); ok(!K.soucis(m.l).length, m.id + ' : pieces.js est d’accord, ' + K.soucis(m.l)); ok(m.l.every((p, i) => !i || p.e >= m.l[i - 1].e), m.id + ' : les étapes se suivent'); ok(m.pas.every(e => e.length && e.length <= 5), m.id + ' : une à cinq pièces par étape'); ok(m.l.every(p => D.C[p.c]), m.id + ' : des couleurs connues'); ok(m.l.length <= 30, m.id + ' : pas trop de pièces');
  // chaque pièce neuve se voit depuis au moins un des huit côtés que la caméra essaie
  let vus = []; m.l.forEach(p => { vus.push(p); const v = Math.max(...[0, 1, 2, 3, 4, 5, 6, 7].map(i => K.visible(m.l.filter(q => q.e <= p.e), m.l.indexOf(p), [Math.cos(0.42) * Math.sin(m.lace + i * Math.PI / 4), Math.sin(0.42) / 0.4, Math.cos(0.42) * Math.cos(m.lace + i * Math.PI / 4)]))); ok(v > 0.2, m.id + ' : la pièce ' + m.l.indexOf(p) + ' se voit (' + v.toFixed(2) + ')'); });
  // la question de la fin a une réponse, et elle n'est pas « n'importe laquelle »
  const B = M.bonnes(m, m.l); if (m.bout || m.seules) ok(B.length > 0 && B.length < m.l.length, m.id + ' : ' + B.length + ' bonnes briques à toucher sur ' + m.l.length); else m.l.forEach((_, i) => ok(!K.tombe(m.l, i).length, m.id + ' : rien ne tombe sans la pièce ' + i));
  ok(['mur', 'deux', 'pont'].includes(m.apres[0]), m.id + ' : mène à une question'); ok(fs.existsSync(path.join(__dirname, 'images', m.id + '.webp')), m.id + ' : son image');
  const exact = K.compte(m.l), r = K.adapter(m.l, exact); ok(r && r.change === 0 && r.l === m.l, m.id + ' : avec juste ses pièces, le modèle ne change pas'); const moins = Object.assign({}, exact); moins[m.l[0].t]--; const q = K.adapter(m.l, moins); ok(!q, m.id + ' : avec une pièce de moins, ce n’est plus possible');
});
const dino = M.un('dino'), queue = M.bonnes(dino, dino.l); ok(queue.length === 1 && K.tombe(dino.l, queue[0]).includes(dino.l.length - 1) && dino.l[queue[0]].x < 0, 'sans sa queue, le dinosaure bascule'); const pont = M.un('pont'), cle = M.bonnes(pont, pont.l); ok(cle.length === 1 && pont.l[cle[0]].c === 'jaune' && K.morceaux(pont.l, cle[0]).map(x => x.length).join() === '6,6', 'le pont : sans la brique jaune, deux moitiés');

/* ---------- des sacs au hasard : jamais une pièce que l'enfant n'a pas, et tout tient encore ---------- */
let g = 12345; const alea = k => { g = (g * 1103515245 + 12345) % 2147483648; return Math.floor(g / 2147483648 * k); }; let oui = 0, change = 0, lent = 0; const vol = l => l.reduce((s, p) => s + VRAIES[p.t].reduce((a, b) => a * b, 1), 0);
for (let i = 0; i < 260; i++) {
  const sac = {}; K.ORDRE.forEach(t => { const v = alea(4) ? alea(3 + i % 14) : 0; if (v) sac[t] = v; }); M.liste.forEach(m => {
    const t0 = process.hrtime.bigint(), r = K.adapter(m.l, sac, 260); lent = Math.max(lent, Number(process.hrtime.bigint() - t0) / 1e6); if (!r) return; oui++; const c = K.compte(r.l); ok(Object.keys(c).every(t => c[t] <= (sac[t] || 0)), m.id + ' : que des pièces du sac ' + JSON.stringify(sac)); if (!r.change) return; change++; ok(relire(r.l, m.id + ' adapté ' + JSON.stringify(sac)), m.id + ' adapté : tient'); ok(vol(r.l) === vol(m.l), m.id + ' adapté : la même forme'); ok(r.l.every((p, j) => !j || p.e >= r.l[j - 1].e), m.id + ' adapté : les étapes dans l’ordre'); const b = M.bonnes(m, r.l); ok(b.every(j => j >= 0 && j < r.l.length), m.id + ' adapté : la question garde un sens');
  });
}
ok(oui > 300 && change > 100, 'assez de sacs essayés : ' + oui + ' modèles possibles, ' + change + ' adaptés');

/* ---------- combien de façons ? recompté en posant vraiment les briques ---------- */
function formes(a, b, etages) {      // toutes les façons d'accrocher des briques de 2 × 4 (ou a sur b), à une rotation près, par recherche complète
  const cle = l => { let m = null, q = l; for (let k = 0; k < 4; k++) { const x0 = Math.min(...q.map(p => p[0])), y0 = Math.min(...q.map(p => p[1])), z0 = Math.min(...q.map(p => p[2])), s = q.map(p => [p[0] - x0, p[1] - y0, p[2] - z0, p[3], p[4]].join()).sort().join('|'); if (m === null || s < m) m = s; q = q.map(([x, y, z, w, d]) => [-z - d, y, x, d, w]); } return m; };
  let F = new Map([[cle([[0, 0, 0, a[0], a[1]]]), [[0, 0, 0, a[0], a[1]]]]]);
  for (let k = 1; k < etages; k++) { const N = new Map(); F.forEach(l => { const dims = b[0] === b[1] ? [b] : [b, [b[1], b[0]]]; l.forEach(p => [-1, 1].forEach(dy => dims.forEach(([w, d]) => { for (let x = p[0] - w + 1; x < p[0] + p[3]; x++) for (let z = p[2] - d + 1; z < p[2] + p[4]; z++) { const y = p[1] + dy; if (l.some(q => q[1] === y && x < q[0] + q[3] && q[0] < x + w && z < q[2] + q[4] && q[2] < z + d)) continue; const m = l.concat([[x, y, z, w, d]]); N.set(cle(m), m); } }))); }); F = N; } return F.size;
}
ok(formes([4, 2], [4, 2], 2) === 24 && K.distinctes('b24', 'b24') === 24, '24 façons pour deux grandes'); ok(formes([4, 2], [4, 2], 3) === 1560, '1 560 façons pour trois (le même compte que Durhuus et Eilers : notre façon de compter est la leur)'); ok(K.distinctes('b22', 'b22') === 3 && formes([2, 2], [2, 2], 2) === 3, '3 façons pour deux carrées');
// a sous b seulement (deux briques différentes : l'une dessus, l'autre dessous)
ok(K.distinctes('b24', 'b22') === 8, '8 façons pour une carrée sur une grande'); { const L = K.facons('b24', 'b24'); ok(L.filter(f => !f.r).length === 21 && L.filter(f => f.r).length === 25, '7 × 3 en long, 5 × 5 en travers'); const c = {}; L.forEach(f => { const k = K.meme('b24', 'b24', f); c[k] = (c[k] || 0) + 1; }); ok(Object.values(c).filter(v => v === 2).length === 22 && Object.values(c).filter(v => v === 1).length === 2, '22 paires de jumelles, et 2 centrées'); }
ok(Math.floor(915103765 / 3600 / 24 / 365.25) === 28 && Math.round(915103765 / 3600 / 24 / 365.25) === 29, 'à une par seconde : 29 ans'); ok((46 ** 5 + 2 ** 5) / 2 === 102981504, 'les tours de six : 103 millions');

/* ---------- les murs, le pont, l'avancée ---------- */
[2, 3].forEach(k => { ok(K.morceaux(E.construireMur(0, 0, k, [0, 0, 0, 0])).length === k, 'joints alignés : ' + k + ' tours'); ok(K.morceaux(E.construireMur(0, 0, k, [0, 1, 0, 1])).length === 1, 'croisé : un morceau'); [0, 1, 2, 3].forEach(r => { const d = [0, 0, 0, 0]; d[r] = 1; ok(K.morceaux(E.construireMur(0, 0, k, d)).length === 1, 'un seul rang décalé suffit, le ' + (r + 1)); }); }); ok(K.morceaux(E.construireMur(0, 0, 3, [1, 1, 1, 1])).length > 1, 'tout décalé pareil : de nouveau aligné');
[[0, 0, 0, 0], [0, 1, 0, 1], [1, 0, 1, 1]].forEach(d => { const l = E.construireMur(0, 0, 3, d); ok(l.reduce((s, p) => s + VRAIES[p.t][0] * VRAIES[p.t][1], 0) === 96, 'quatre rangs pleins'); });
{ const A = E.travee(0, 0, false), B = E.travee(0, 0, true), m = K.morceaux(A); ok(m.length === 2 && m.every(z => K.aplomb(A, z) > 0), 'sans pomme, les deux moitiés tiennent'); ok(m.every(z => K.aplomb(A, z, [z.some(i => A[i].x < 2) ? 4.4 : 5.6, 1, E.POMME]) < 0), 'avec la pomme, les deux moitiés basculent'); ok(K.morceaux(B).length === 1 && K.aplomb(B, B.map((_, i) => i), [5, 1, E.POMME]) > 0, 'avec la brique jaune, la pomme est entre les deux piles'); relire(B, 'le pont à la pomme'); }
E.LOIN.forEach(([k, but], niv) => { const L = []; for (let a = 0; a <= 3; a++) for (let b = k > 2 ? 0 : 9; b <= (k > 2 ? a + 3 : 9); b++) { if (k > 2 && Math.abs(b - a) > 3) continue; const o = [0, a, b], l = E.porte(k, o); L.push([k > 2 ? b : a, K.aplomb(l, l.map((_, i) => i))]); } const max = Math.max(...L.filter(x => x[1] > 0.2).map(x => x[0])); ok(max >= but, 'niveau ' + niv + ' : on peut atteindre ' + but + ' (au plus ' + max + ')'); ok(L.some(x => x[1] <= 0) === niv > 0, 'niveau ' + niv + (niv ? ' : on peut aussi tomber' : ' : avec deux briques accrochées, rien ne tombe')); }); ok(Math.max(...[0, 1, 2, 3].map(a => { let m = 0; for (let b = 0; b <= a + 3; b++) if (K.aplomb(E.porte(3, [0, a, b]), [0, 1, 2]) > 0) m = b; return m; })) === 4, 'avec trois briques, 4 plots au plus');

/* ---------- les essais sur la vraie table ---------- */
require('./outils/preuves.js')(ok, relire); require('./outils/preuves-voute.js')(ok); require('./outils/preuves-part.js')(ok, relire); require('./outils/preuves-robot.js')(ok); require('./outils/preuves-balance.js')(ok); require('./outils/preuves-maison.js')(ok, relire);

/* ---------- les mots ---------- */
const textes = []; M.liste.forEach(m => { textes.push(...m.dit, m.cherche, m.trouve, m.vrai, m.apres[1], m.nom); ok(m.dit.length === 3, m.id + ' : trois façons de le dire'); }); Object.values(E.vrai).forEach(t => textes.push(t)); (lu('enigmes.js') + lu('jeu.js') + lu('essais.js') + lu('pile.js') + lu('robot.js') + lu('balance.js') + lu('maison.js') + lu('voute.js') + lu('part.js') + lu('../joueurs/briques.js')).replace(/'((?:[^'\\\n]|\\.){25,})'/g, (_, t) => { if (/^[A-ZÀÉ«][^<>{}]*[.!?…]$/.test(t)) textes.push(t); return _; });
ok(textes.length > 120, textes.length + ' textes relus'); textes.forEach(t => { ok(!/undefined|NaN|…$|^\W*$/.test(t) || /[a-z]…$/.test(t), 'abîmé : ' + t); ok(t.length <= 300, 'trop long (' + t.length + ') : ' + t); ok(!/ {2}|[a-zé]'[a-zéèà]/i.test(t), 'espace double ou apostrophe droite : ' + t); ok(!/\b(module|quiz|niveau|exercice|nœud|composant)\b/i.test(t), 'mot de fabrication : ' + t); });
const pages = ['index.html', 'pieces.js', 'modeles.js', 'dessins.js', 'vue.js', 'enigmes.js', 'lois-pile.js', 'essais.js', 'pile.js', 'lois-balance.js', 'balance.js', 'lois-maison.js', 'maison.js', 'lois-voute.js', 'voute.js', 'lois-part.js', 'part.js', 'lois-robot.js', 'robot.js', '../joueurs/briques.js', 'jeu.js', 'style.css', 'SOURCES.md'].map(f => [f, lu(f)]); pages.forEach(([f, t]) => { if (f !== 'SOURCES.md') ok(!/\b(l[eé]go|duplo|playmobil|kapla|mega ?bloks)\b/i.test(t), f + ' : aucune marque'); if (/\.(js|css)$/.test(f)) ok(!/https?:\/\//.test(t), f + ' : rien ne vient d’ailleurs'); });
const src = lu('SOURCES.md'); ['915 103 765', '1 560', '8 mm', '9,6 mm', '3 ans', 'encorbellement'].forEach(x => ok(src.includes(x), 'une source pour ' + x)); ok(/s’avalent/.test(lu('jeu.js')) && /Jamais avant 3 ans/.test(lu('jeu.js')), 'le rappel sur les petites pièces');
const total = fs.readdirSync(path.join(__dirname, 'images')).reduce((s, f) => s + fs.statSync(path.join(__dirname, 'images', f)).size, 0); ok(total < 230e3, 'les images pèsent ' + Math.round(total / 1024) + ' Ko');
console.log(n + ' contrôles, ' + ko + ' échec(s). ' + oui + ' modèles possibles sur les sacs essayés, dont ' + change + ' adaptés ; le plus lent : ' + lent.toFixed(0) + ' ms.'); process.exit(ko ? 1 : 0);
