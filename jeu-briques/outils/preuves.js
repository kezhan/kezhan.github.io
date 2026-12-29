// Les calculs des essais (lois-pile.js, essais.js, pile.js), refaits autrement que dans le jeu : en nombres entiers, en essayant tout. verifier.js l'appelle : preuves(ok, relire).
// La physique supposée : objets rigides, pareils, de poids réparti partout pareil, bord de table droit, pas de glissade. Ce que la vraie table change est dit à l'enfant (Essais.pile.CAUSES).
'use strict';
const path = require('path'), fs = require('fs'), ICI = path.join(__dirname, '..');
module.exports = (ok, relire) => {
  const Q = global.LoisPile, E = global.Essais, C = E.comptes, K = global.Briques, pres = (a, b) => Math.abs(a - b) < 1e-9;

  /* ---------- posées : un livre fait 24 cases, chacune pèse 1. La pile tient si, à chaque étage, le moment des cases du dessus ne la fait tourner autour d'aucun des deux bords de l'appui ---------- */
  const L = 24;
  // pos : la case de gauche de chaque livre, du bas vers le haut ; la table finit à 0. Rend vrai si rien ne tourne (l'équilibre exact compte comme « tient »)
  function tient(pos) {
    for (let j = 0; j < pos.length; j++) { const g = j ? Math.max(pos[j], pos[j - 1]) : pos[0], d = j ? Math.min(pos[j], pos[j - 1]) + L : Math.min(0, pos[0] + L); if (d < g) return false; let droite = 0, gauche = 0; for (let k = j; k < pos.length; k++) for (let c = 0; c < L; c++) { const x2 = 2 * (pos[k] + c) + 1; droite += x2 - 2 * d; gauche += x2 - 2 * g; } if (droite > 0 || gauche < 0) return false; } return true;
  }
  const RECORDS = {}; for (const n of [1, 2, 3, 4]) {      // toutes les piles de n livres, au vingt-quatrième de livre près : aucune ne fait mieux que la formule
    let max = -1, qui = null; const fait = (e) => { const p = [0]; e.forEach(x => p.push(p[p.length - 1] + x)); for (let s = 0; s <= L; s++) { const q = p.map(x => x - L + s); const loin = Math.max(...q) + L; if (loin <= max) continue; if (!tient(q)) continue; max = loin; qui = q; } };
    (function pose(e) { if (e.length === n - 1) return fait(e); for (let d = -L; d <= L; d++) if (n < 4 || d >= -4 && d <= 14) pose(e.concat([d])); })([]);
    RECORDS[n] = max; ok(pres(max / L, Q.total(n)), n + ' livres : ' + max + '/24 en essayant tout, ' + Q.total(n) + ' par la formule'); ok(n === 2 /* deux piles à égalité : le livre du haut peut aussi faire contrepoids */ || qui.map(x => (x + L) / L).every((x, i) => pres(x, Q.meilleure(n)[i])), n + ' livres : la même pile ' + qui);
  }
  ok(RECORDS[3] === 22 && RECORDS[4] === 25, 'trois livres : 11/12 ; quatre : 25/24, plus d’un livre entier');
  // la pile la meilleure tient, un vingt-quatrième de plus à n'importe quel étage et elle tombe ; et Q.etat dit pareil sur des milliers de piles au hasard
  const m4 = Q.meilleure(4).map(x => Math.round(x * L) - L); ok(tient(m4), 'la meilleure tient'); [0, 1, 2, 3].forEach(i => ok(!tient(m4.map((x, k) => k >= i ? x + 1 : x)), 'un cheveu de plus à l’étage ' + i + ' : elle tombe'));
  let g = 7; const h = k => { g = (g * 1103515245 + 12345) % 2147483648; return Math.floor(g / 2147483648 * k); }; let oui = 0, non = 0;
  for (let i = 0; i < 4000; i++) { const p = [h(20) - 18]; while (p.length < 2 + i % 4) p.push(p[p.length - 1] + h(25) - 8); const v = tient(p), e = Q.etat(p.map(x => (x + L) / L)); v ? oui++ : non++; ok(e.marge >= -1e-9 === v, 'pile ' + p + ' : ' + v + ' ici, marge ' + e.marge); } ok(oui > 300 && non > 300, 'des piles qui tiennent (' + oui + ') et des qui tombent (' + non + ')');
  // « combien de livres pour deux, trois longueurs » : en fractions exactes
  const plusQue = but => { let n = 0n, a = 0n, b = 1n; while (a <= but * b) { n++; a = a * 2n * n + b; b = b * 2n * n; } return Number(n); }; ok(plusQue(1n) === 4 && Q.combien(1) === 4, 'quatre livres pour dépasser une longueur'); ok(plusQue(2n) === 31 && Q.combien(2) === 31, '31 pour deux'); ok(plusQue(3n) === 227 && Q.combien(3) === 227, '227 pour trois');
  // la réponse 1/6 : deux livres au bord, un seul en arrière. La fausse réponse 1/8 laisse de la place, 1/5 tombe
  [[1 / 8, true], [1 / 6, true], [1 / 5, false]].forEach(([p, v]) => ok(Q.etat([p, p + 1 / 4, p + 3 / 4]).marge >= -1e-9 === v, 'les trois avancés de ' + p + (v ? ' : tient' : ' : tombe')));
  // le conseil sur les poids : léger en haut, lourd en bas va plus loin ; l'inverse, moins loin. Refait par les moments
  const parPoids = m => { let s = 0, w = 0, x = 0; m.forEach(p => { x = (x * w + 0.5 * p) / (w + p); w += p; s += x; x = 0; }); return s; };
  [[1, 1, 1, 1], [1, 2, 3, 4], [4, 3, 2, 1], [1, 5, 5, 9]].forEach(m => ok(pres(parPoids(m), Q.totalPoids(m)), 'poids ' + m)); ok(Q.totalPoids([1, 2, 3, 4]) > Q.total(4) && Q.totalPoids([4, 3, 2, 1]) < Q.total(4), 'léger en haut : plus loin ; lourd en haut : moins loin');
  // les étapes données pour la vraie table : à neuf dixièmes de chaque poussée, la pile tient à chaque moment, et chaque étage garde un dixième de marge
  for (const n of [3, 4]) for (let k = 0; k <= n; k++) { const b = Array(n).fill(0); let s = 0; for (let i = n - k; i < n; i++) { s += Q.poussee(n - i) * 0.9; b[i] = s; } ok(Q.etat(b).marge > 0.0124, n + ' livres, étape ' + k + ' : une main prudente a de la marge'); }

  /* ---------- emboîtées : un seul corps. On compte les cases d'un plot, en entiers ---------- */
  function corps(q) { let m = 0, n = 0; q.forEach(x => { for (let c = 0; c < 4; c++) { m += 2 * (x - 4 + c) + 1; n += 2; } }); return m / n; }      // le milieu du poids, compté depuis le bout droit de la brique du bas
  for (const [n, but] of [[2, 3.5], [3, 13 / 3], [4, 5.5]]) { let max = 0, atteint = 0; const niv = E.LIVRES.lastIndexOf(n); (function pose(q) { if (q.length < n) { for (let d = -3; d <= 3; d++) pose(q.concat([q[q.length - 1] + d])); return; } const m = corps(q), e = Q.bloc(q); ok(pres(m, e.milieu) && e.tient === (m <= 1e-9 && m >= -4 - 1e-9), 'pile emboîtée ' + q); if (m > 1e-9 || m < -4 - 1e-9) return; const loin = Math.max(...q) - m; max = Math.max(max, loin); if (loin >= (E.BUTS[niv] || 99) - 1e-9) atteint++; })([0]); ok(pres(max, but) && pres(Q.record(n).depasse, but), n + ' briques emboîtées : ' + max + ' plots au plus'); if (niv >= 0) { ok(E.BUTS[niv] <= max + 1e-9 && E.BUTS[niv] > RECORDS[n] / L * 4, 'le but ' + E.BUTS[niv] + ' : possible, et plus loin que les livres'); ok(atteint > 0, atteint + ' façons d’y arriver'); } }
  ok(E.BUTS[2] === 5.5 && pres(Q.record(4).depasse, 5.5), 'le record annoncé est le vrai');
  // la pile du record, remontée par l'autre lecture des lois (relire) : elle s'accroche et ne bascule pas
  [[0, 1, 4], [0, -1, 2, 5]].forEach(q => { const ordre = q.map((x, i) => ({ t: 'b24', x: x, z: 0, y: 3 * i, r: 0, c: 'rouge' })); ok(K.morceaux(ordre).length === 1 && K.aplomb(ordre, ordre.map((_, i) => i)) >= -1e-9, 'le record ' + q + ' tient d’un seul morceau'); });

  /* ---------- les nombres et les calculs ---------- */
  const vaut = l => l.reduce((s, p) => s + { jaune: 1, bleu: 10, rouge: 100 }[p.c], 0); for (let n = 0; n < 200; n++) { const c = C.chiffres(n, 3); ok(c[0] + 10 * c[1] + 100 * c[2] === n && c.every(x => x < 10), 'boulier ' + n); ok(vaut(C.boulier(c)) === n && C.boulier(c).length === String(n).split('').reduce((s, x) => s + +x, 0), 'les briques de ' + n); }
  let moins = []; for (let u = 0; u <= 58; u++) for (let d = 0; u + 10 * d <= 58; d++) if (u + 10 * d === 58) moins.push(u + d); ok(Math.min(...moins) === 13, '58 : treize briques au moins, en essayant tout');
  [[34, 8, 7 + 8, 6, 1], [58, 67, 13 + 13, 8, 2]].forEach(([a, b, avant, apres, trocs]) => { const s = n => String(n).split('').reduce((x, y) => x + +y, 0); ok(s(a) + s(b) === avant && s(a + b) === apres && avant - 9 * trocs === apres, a + ' + ' + b + ' : ' + avant + ' briques, puis ' + apres + ', neuf de moins par échange'); });
  ok(C.eparpille(13).length === 13 && C.tours(24).filter(p => p.c === 'bleu').length === 20 && C.tours(24).length === 24, 'les tours de dix'); const plots = l => l.reduce((s, p) => s + K.cases(p).length, 0); ok(plots(C.rectangle(false)) === 12 && plots(C.rectangle(true)) === 12, 'le rectangle tourné : douze plots');
  { const b = [C.rectangle(false), C.rectangle(true)].map(l => { const c = l.flatMap(p => K.cases(p)).map(x => String(x).split(',').map(Number)); return [new Set(c.map(x => x[0])).size, new Set(c.map(x => x[1])).size, new Set(c.map(String)).size].join(); }); ok(b[0] === '6,2,12' && b[1] === '2,6,12', 'deux rangs de six, puis six rangs de deux ' + b); }
  [[9, 4, 40], [9, 8, 80], [9, 6, 60], [19, 8, 160]].forEach(([a, b, z]) => { let s = 0; for (let i = 0; i < a; i++) for (let j = 0; j < b; j++) s++; ok(s === z - b, a + ' × ' + b); }); ok(plots(C.paquets(10, 'b24')) === 80 && plots(C.paquets(9, 'b22')) === 36, 'les paquets');
  [1, 2, 3, 4, 5, 6].forEach(n => { const l = C.pyramide(n); let s = 0; for (let k = 1; k <= n; k++) s += k * k; ok(l.length === s && C.carres(n) === s, 'pyramide de ' + n + ' : ' + s); if (n < 6) { ok(relire(l, 'pyramide de ' + n) || n === 1, 'pyramide de ' + n + ' : se monte dans cet ordre'); } }); ok(C.carres(3) === 14 && C.carres(4) === 30 && C.carres(6) === 91, '14, 30, 91');
  { const l = C.pyramide(3); l.filter(p => p.y).forEach(p => { const sous = l.filter(q => q.y === p.y - 3 && K.dessus(p, q)); ok(sous.length === 4, 'chaque brique à cheval sur quatre'); }); } const eq = {}; C.equerres(4).forEach(p => { eq[p.c] = (eq[p.c] || 0) + 1; }); ok(Object.values(eq).join() === '1,3,5,7', 'les équerres : 1, 3, 5, 7');
  // les notes : la moitié fait l'octave, les deux tiers la quinte
  ok(pres(C.hauteur(6) / C.hauteur(12), 2) && pres(C.hauteur(8) / C.hauteur(12), 1.5), 'l’octave et la quinte'); ok(C.LONGUEURS.every((n, i) => !i || C.hauteur(n) > C.hauteur(C.LONGUEURS[i - 1])), 'plus court, plus aigu'); ok(C.LONGUEURS.includes(6) && C.LONGUEURS.includes(8), 'le pont s’y arrête');
  // dos à dos : cinq cents assemblages au hasard, tous montables, de couleurs différentes
  let secours = 0; for (let i = 0; i < 500; i++) { const n = [3, 4, 6][i % 3], l = C.melange(K, n, i % 3 ? ['b24', 'b22'] : ['b24', 'b24', 'b22'], () => h(1e6) / 1e6); if (l.length !== n) { secours++; continue; } ok(new Set(l.map(p => p.c)).size === n, 'des couleurs différentes'); ok(K.tient(l), 'dos à dos : tient'); } ok(secours === 0, 'jamais le modèle de secours (' + secours + ')');

  /* ---------- les longueurs proposées, la liste, les mots ---------- */
  Object.entries(E.pile.OBJETS).forEach(([k, o]) => { const [a, b, d, p] = o.cm; ok(a < d && d < b && p > 0 && pres((d - a) / p, Math.round((d - a) / p)), k + ' : la glissière passe par son départ'); });
  const B = global.EssaisBriques; ok(B.LISTE.length === 13 && B.LISTE.every(e => typeof E[e.i] === 'function' && E[e.i].court && e.sans && e.t.length < 110), 'treize essais, chacun joué, dit en une phrase, et possible sans briques'); B.LISTE.forEach(e => { ok(fs.existsSync(path.join(ICI, 'images', 'essai-' + e.i + '.webp')), e.i + ' : son image'); e.jeux.forEach(j => ok(fs.existsSync(path.join(ICI, '..', j, 'index.html')), e.i + ' : ' + j + ' existe')); }); const J = B.LISTE.flatMap(e => e.jeux); ok(new Set(J).size === J.length, 'un seul essai par jeu');
  const code = ['essais.js', 'pile.js', 'robot.js', 'balance.js', 'maison.js', 'voute.js', 'part.js', 'miroir.js', 'pente.js'].map(f => fs.readFileSync(path.join(ICI, f), 'utf8')).join('\n'); let noms = 0; code.replace(/\b(nom|quoi): ([^\n]*?)(?=, [a-z]+: )/g, (_, k, v) => { (v.match(/'[^']+'/g) || []).forEach(x => { noms++; ok(x.length - 2 <= (k === 'nom' ? 60 : 200), 'trop long pour le carnet des parents : ' + x); }); return _; }); ok(noms >= 12, noms + ' textes pour le carnet des parents'); ok(/tout-petits/.test(code) && /un élastique tendu claque/.test(code) && /pas de pieds nus/.test(code) && /juste une petite cuillère d’eau/.test(code) && /doigts loin du dessous/.test(code), 'la prudence est dite');
};
