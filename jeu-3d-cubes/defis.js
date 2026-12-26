/* Les cubes de l'architecte : les défis et toute leur logique, sans 3D ni page.
 *
 * Une construction est une carte de hauteurs : un cube tombe toujours sur le haut de sa colonne.
 * Un plan s'écrit en lignes de chiffres, la première ligne est le FOND du plateau, la dernière le DEVANT ;
 * `h[z][x]` est la hauteur de la colonne x (de gauche à droite) du rang z.
 *
 * Ce module ne touche à rien d'autre : outils/verifier_defis.mjs le charge dans Node pour vérifier chaque défi
 * (bonne réponse calculée, et pour les vues : toute construction qui donne ces vues est acceptée).
 */

export const lire = plan => plan.map(r => Array.from(r, Number));
export const vide = (W, D) => Array.from({ length: D }, () => new Array(W).fill(0));
export const total = h => h.reduce((s, r) => s + r.reduce((a, b) => a + b, 0), 0);

/* ───────── les trois vues ───────── */
export const vueFace = h => h[0].map((_, x) => Math.max(...h.map(r => r[x])));          // on regarde depuis le devant
export const vueCote = h => h.map(r => Math.max(...r)).reverse();                      // depuis la droite : le devant est à gauche
export const vueDessus = h => h.map(r => r.map(v => (v > 0 ? 1 : 0)));                 // le devant est en bas
export const vues = h => ({ face: vueFace(h), cote: vueCote(h), dessus: vueDessus(h) });
const pareil = (a, b) => JSON.stringify(a) === JSON.stringify(b);
export const memesVues = (a, b) => pareil(vues(a), vues(b));

/* Toutes les constructions (hauteur ≤ hmax) qui donnent ces vues : pour le script de vérification. */
export function solutionsDesVues(v, hmax, limite = 200000) {
  const D = v.dessus.length, W = v.face.length, cote = v.cote.slice().reverse(), h = vide(W, D), sol = [];
  (function pose(i) {
    if (sol.length >= limite) return;
    if (i === W * D) { if (pareil(vues(h), v)) sol.push(h.map(r => r.slice())); return; }
    const z = Math.floor(i / W), x = i % W;
    if (!v.dessus[z][x]) { h[z][x] = 0; pose(i + 1); return; }
    for (let k = 1; k <= Math.min(hmax, v.face[x], cote[z]); k++) { h[z][x] = k; pose(i + 1); }
    h[z][x] = 0;
  })(0);
  return sol;
}

/* Le moins et le plus de cubes possible pour ces vues. Une case couverte vaut 1, ou la plus petite des deux hauteurs permises
 * (de face et de côté) : entre les deux, un cube de plus ne sert à aucune vue. */
export function extremes(v) {
  const cote = v.cote.slice().reverse(), h = v.dessus.map(r => r.map(() => 0)), cases = []; let max = 0, min = Infinity;
  v.dessus.forEach((r, z) => r.forEach((k, x) => { if (k) { const m = Math.min(v.face[x], cote[z]); max += m; cases.push([x, z, m]); } }));
  (function pose(i, n) {
    if (n + cases.length - i >= min) return;
    if (i === cases.length) { if (pareil(vues(h), v)) min = n; return; }
    const [x, z, m] = cases[i]; for (const k of m > 1 ? [m, 1] : [1]) { h[z][x] = k; pose(i + 1, n + k); }
    h[z][x] = 0;
  })(0, 0);
  return { min, max };
}

/* Un grand cube de côté n, peint dehors : combien de ses petits cubes ont exactement f faces peintes, et combien en a celui de la place (x, y, z). */
export const facesPeintes = (n, x, y, z) => [x, y, z].reduce((s, k) => s + (k === 0) + (k === n - 1), 0);
export function peints(n, f) { let s = 0; for (let x = 0; x < n; x++) for (let y = 0; y < n; y++) for (let z = 0; z < n; z++) if (facesPeintes(n, x, y, z) === f) s++; return s; }

/* Les cubes qu'on ne voit pas depuis le devant-droite-dessus (aucune de ces trois faces n'est libre). */
export function caches(h) {
  let n = 0; const D = h.length, W = h[0].length;
  for (let z = 0; z < D; z++) for (let x = 0; x < W; x++) for (let y = 0; y < h[z][x]; y++) {
    const dessus = y === h[z][x] - 1, devant = z === D - 1 || h[z + 1][x] <= y, droite = x === W - 1 || h[z][x + 1] <= y;
    if (!dessus && !devant && !droite) n++;
  }
  return n;
}

/* ───────── recopier un modèle : la même forme, où qu'elle soit posée et quel que soit son sens ───────── */
export const tourner = h => h[0].map((_, x) => h.map(r => r[x]).reverse());             // un quart de tour
export function rogner(h) {
  const zs = [], xs = [];
  h.forEach((r, z) => r.forEach((v, x) => { if (v) { zs.push(z); xs.push(x); } }));
  if (!zs.length) return [];
  const z0 = Math.min(...zs), z1 = Math.max(...zs), x0 = Math.min(...xs), x1 = Math.max(...xs);
  return h.slice(z0, z1 + 1).map(r => r.slice(x0, x1 + 1));
}
export function memeForme(a, b) {
  let t = a; const but = JSON.stringify(rogner(b));
  for (let i = 0; i < 4; i++) { if (JSON.stringify(rogner(t)) === but) return true; t = tourner(t); }
  return false;
}
/* Où poser le modèle sur le plateau pour qu'il ressemble le plus à ce qui est construit : sert à montrer la différence. */
export function meilleurCalage(modele, construit) {
  const D = construit.length, W = construit[0].length; let m = rogner(modele), mieux = null, note = -1e9;
  for (let r = 0; r < 4; r++, m = tourner(m)) {
    const d = m.length, w = m[0].length;
    for (let dz = 0; dz + d <= D; dz++) for (let dx = 0; dx + w <= W; dx++) {
      const c = vide(W, D); let s = 0;
      for (let z = 0; z < d; z++) for (let x = 0; x < w; x++) c[z + dz][x + dx] = m[z][x];
      for (let z = 0; z < D; z++) for (let x = 0; x < W; x++) s += 2 * Math.min(c[z][x], construit[z][x]) - Math.abs(c[z][x] - construit[z][x]);
      if (s > note) { note = s; mieux = c; }
    }
  }
  return mieux;
}

/* ───────── le miroir : le modèle occupe la moitié gauche, l'enfant construit la moitié droite ───────── */
export function cibleMiroir(modele) {          // rend le plateau entier attendu (modèle + reflet)
  return modele.map(r => r.concat(r.slice().reverse()));
}

/* ───────── les patrons ─────────
 * Un patron est un dessin de 6 carrés ('#'). On le plie à angle droit le long de chaque arête, à partir du
 * premier carré qui reste posé. Il donne un cube si ses 6 carrés arrivent sur les 6 faces du cube. */
export function carres(dessin) {
  const c = [];
  dessin.forEach((l, r) => Array.from(l).forEach((ch, x) => { if (ch === '#') c.push([x, r]); }));
  return c;
}
export function plier(dessin) {
  const c = carres(dessin), cle = p => p[0] + ',' + p[1], rang = new Map(c.map((p, i) => [cle(p), i]));
  // le carré qui reste posé : celui qui a le plus de voisins (le cube se forme au milieu du patron)
  const voisins = i => [[1, 0], [-1, 0], [0, 1], [0, -1]].filter(d => rang.has(cle([c[i][0] + d[0], c[i][1] + d[1]]))).length;
  let base = 0; c.forEach((_, i) => { if (voisins(i) > voisins(base)) base = i; });
  const add = (a, b, k) => [a[0] + b[0] * k, a[1] + b[1] * k, a[2] + b[2] * k], neg = a => [-a[0], -a[1], -a[2]];
  // repère de chaque carré : centre, axe x du dessin, axe z du dessin, normale (le dessus du papier)
  const rep = [], arbre = [{ i: base, parent: -1, dir: null, niveau: 0 }], file = [base];
  rep[base] = { o: [0, 0, 0], ex: [1, 0, 0], ez: [0, 0, 1], n: [0, 1, 0] };
  while (file.length) {
    const i = file.shift(), p = rep[i];
    for (const d of [[1, 0], [-1, 0], [0, 1], [0, -1]]) {
      const j = rang.get(cle([c[i][0] + d[0], c[i][1] + d[1]]));
      if (j === undefined || rep[j]) continue;
      const charniere = add(add(p.o, p.ex, d[0] * 0.5), p.ez, d[1] * 0.5), q = { o: add(charniere, p.n, 0.5), ex: p.ex, ez: p.ez, n: null };
      if (d[0] === 1) { q.ex = p.n; q.n = neg(p.ex); } else if (d[0] === -1) { q.ex = neg(p.n); q.n = p.ex; }
      else if (d[1] === 1) { q.ez = p.n; q.n = neg(p.ez); } else { q.ez = neg(p.n); q.n = p.ez; }
      rep[j] = q; arbre.push({ i: j, parent: i, dir: d, niveau: arbre.find(a => a.i === i).niveau + 1 }); file.push(j);
    }
  }
  const centres = c.map((_, i) => (rep[i] ? rep[i].o.join(',') : 'x' + i));
  const cube = ['0,0,0', '0,1,0', '0.5,0.5,0', '-0.5,0.5,0', '0,0.5,0.5', '0,0.5,-0.5'];
  const vus = new Map(), doublons = [];
  centres.forEach((k, i) => { if (vus.has(k) || !cube.includes(k)) doublons.push(i); if (vus.has(k) && !doublons.includes(vus.get(k))) doublons.push(vus.get(k)); vus.set(k, i); });
  const valide = c.length === 6 && arbre.length === 6 && cube.every(k => centres.includes(k));
  return { carres: c, base, arbre, centres, valide, doublons, trous: cube.filter(k => !centres.includes(k)) };
}

/* La face opposée à celle du carré i, une fois le cube fermé. */
export function enFace(pli, i) {
  const [x, y, z] = pli.centres[i].split(',').map(Number); return pli.centres.findIndex(c => { const p = c.split(',').map(Number); return p[0] === -x && p[1] === 1 - y && p[2] === -z; });
}
export const SIGNES = {
  etoile: { nom: 'l’étoile', face: 'de l’étoile' }, coeur: { nom: 'le cœur', face: 'du cœur' }, rond: { nom: 'le rond', face: 'du rond' },
  carre: { nom: 'le carré', face: 'du carré' }, triangle: { nom: 'le triangle', face: 'du triangle' }, croix: { nom: 'la croix', face: 'de la croix' }
};

/* ───────── les solides et les objets ───────── */
export const SOLIDES = {
  cube: { nom: 'le cube', un: 'un cube', de: 'du cube' }, boule: { nom: 'la boule', un: 'une boule', de: 'de la boule' },
  cylindre: { nom: 'le cylindre', un: 'un cylindre', de: 'du cylindre' }, cone: { nom: 'le cône', un: 'un cône', de: 'du cône' },
  pyramide: { nom: 'la pyramide', un: 'une pyramide', de: 'de la pyramide' }
};
export const OBJETS = {
  obj_ballon: { solide: 'boule', nom: 'le ballon' }, obj_orange: { solide: 'boule', nom: 'l’orange' },
  obj_conserve: { solide: 'cylindre', nom: 'la boîte de conserve' }, obj_tambour: { solide: 'cylindre', nom: 'le tambour' },
  obj_chapeau: { solide: 'cone', nom: 'le chapeau de fête' }, obj_plot: { solide: 'cone', nom: 'le plot' },
  obj_cadeau: { solide: 'cube', nom: 'le cadeau' }, obj_de: { solide: 'cube', nom: 'le dé' },
  obj_tente: { solide: 'pyramide', nom: 'la tente' }, obj_pyramide: { solide: 'pyramide', nom: 'la pyramide d’Égypte' }
};

/* ───────── les défis ─────────
 * `bat` : la construction qui devient un bâtiment de la ville quand le défi n'en a pas (solides, patrons). */
export const DEFIS = {
  4: [
    { id: 'a1', type: 'copie', taille: 3, plan: ['11'] },
    { id: 'a2', type: 'compte', taille: 3, plan: ['000', '111', '000'], choix: [2, 3, 4] },
    { id: 'a3', type: 'solide', cible: 'cube', choix: ['boule', 'cube', 'cylindre'], bat: ['2'] },
    { id: 'a4', type: 'copie', taille: 3, plan: ['21'] },
    { id: 'a5', type: 'objet', cible: 'boule', choix: ['obj_cadeau', 'obj_ballon', 'obj_chapeau'], bat: ['12'] },
    { id: 'a6', type: 'compte', taille: 3, plan: ['000', '120', '100'], choix: [3, 4, 5] },   // à 4 ans, aucun cube caché : on doit pouvoir tous les voir et les toucher sans tourner
    { id: 'a7', type: 'copie', taille: 3, plan: ['11', '10'] },
    { id: 'a8', type: 'solide', cible: 'pyramide', choix: ['cone', 'cylindre', 'pyramide', 'boule'], bat: ['3'] },
    { id: 'a9', type: 'objet', cible: 'cylindre', choix: ['obj_plot', 'obj_de', 'obj_tambour', 'obj_tente'], bat: ['21', '10'] },
    { id: 'a10', type: 'copie', taille: 3, plan: ['121'] }
  ],
  7: [
    { id: 'b1', type: 'vues', taille: 3, hmax: 3, plan: ['000', '200', '110'] },
    { id: 'b2', type: 'caches', taille: 3, plan: ['220', '210', '000'], choix: [5, 6, 7, 8] },
    { id: 'b3', type: 'ombre', taille: 3, lampe: 'face', plan: ['300', '120', '011'], choix: [[1, 2, 3], [3, 2, 1], [3, 1, 2]] },
    { id: 'b4', type: 'patron', patrons: [['##', '##', '##'], ['.#.', '###', '.#.', '.#.']], bat: ['31'] },
    { id: 'b5', type: 'vues', taille: 3, hmax: 3, plan: ['220', '021', '001'] },
    { id: 'b6', type: 'miroir', plan: ['210', '100', '110'] },
    { id: 'b7', type: 'caches', taille: 3, plan: ['321', '221', '110'], choix: [8, 11, 13, 15] },
    { id: 'b8', type: 'ombre', taille: 3, lampe: 'cote', plan: ['210', '010', '311'], choix: [[3, 1, 1], [2, 1, 3], [3, 1, 2]] },
    { id: 'b9', type: 'patron', patrons: [['##..', '####'], ['##..', '.##.', '..##'], ['####', '#..#']], bat: ['22', '12'] },
    { id: 'b10', type: 'vues', taille: 4, hmax: 3, plan: ['0300', '0120', '2110', '0001'] }
  ],
  // la série difficile : `boite` [largeur, profondeur, hauteur] ; `cote` : le côté du grand cube ; `nombre` : les vues, avec le moins ou le plus de cubes
  9: [
    { id: 'c1', type: 'code', taille: 4, hmax: 4, plan: ['0123', '0014', '2110', '3001'] },
    { id: 'c2', type: 'boite', boite: [4, 3, 2], plan: ['1000', '1000', '2111'], choix: [9, 12, 24, 26], bat: ['222', '202'] },
    { id: 'c3', type: 'de', patron: ['.#..', '####', '.#..'], signes: ['etoile', 'rond', 'coeur', 'carre', 'croix', 'triangle'], cible: 'rond', choix: ['coeur', 'carre', 'croix', 'triangle'], bat: ['13', '11'] },
    { id: 'c4', type: 'vues', taille: 3, hmax: 3, nombre: 'min', plan: ['311', '121', '113'] },
    { id: 'c5', type: 'peint', cote: 3, faces: 2, choix: [6, 8, 12, 20], bat: ['323', '202', '323'] },
    { id: 'c6', type: 'manque', cote: 3, plan: ['332', '321', '210'], choix: [7, 9, 10, 17] },
    { id: 'c7', type: 'patron', patrons: [['###.', '..##', '..#.'], ['####', '##..'], ['###..', '..###']], bat: ['31', '13'] },
    { id: 'c8', type: 'vues', taille: 4, hmax: 3, nombre: 'max', plan: ['3100', '1210', '0121', '0012'] },
    { id: 'c9', type: 'de', patron: ['##..', '.##.', '..##'], signes: ['etoile', 'coeur', 'rond', 'carre', 'triangle', 'croix'], cible: 'etoile', choix: ['coeur', 'rond', 'carre', 'croix'], bat: ['4', '2'] },
    { id: 'c10', type: 'peint', cote: 4, faces: 0, choix: [4, 8, 16, 24], bat: ['4114', '1331', '1331', '4114'] }
  ]
};

/* La bonne réponse d'un défi à choix, toujours CALCULÉE (jamais écrite à la main dans la liste). */
export function reponse(d) {
  const h = d.plan ? lire(d.plan) : null;
  if (d.type === 'boite') return d.choix.indexOf(d.boite[0] * d.boite[1] * d.boite[2]);
  if (d.type === 'manque') return d.choix.indexOf(d.cote ** 3 - total(h));
  if (d.type === 'peint') return d.choix.indexOf(peints(d.cote, d.faces));
  if (d.type === 'de') return d.choix.indexOf(d.signes[enFace(plier(d.patron), d.signes.indexOf(d.cible))]);
  if (d.type === 'compte' || d.type === 'caches') return d.choix.indexOf(total(h));
  if (d.type === 'solide') return d.choix.indexOf(d.cible);
  if (d.type === 'objet') return d.choix.findIndex(o => OBJETS[o].solide === d.cible);
  if (d.type === 'ombre') { const o = ombre(d); return d.choix.findIndex(c => pareil(c, o)); }
  if (d.type === 'patron') return d.patrons.findIndex(p => plier(p).valide);
  return -1;
}
/* L'ombre sur le mur : la lampe de face éclaire le mur du fond, la lampe de côté (à droite) éclaire le mur de gauche. */
export const ombre = d => (d.lampe === 'cote' ? vueCote(lire(d.plan)) : vueFace(lire(d.plan)));

/* Le plateau d'un défi : sa largeur, sa profondeur, et les colonnes où l'enfant a le droit de construire. */
export function plateau(d) {
  if (d.type === 'miroir') { const m = lire(d.plan); return { W: m[0].length * 2, D: m.length, hmax: 3, libreDepuis: m[0].length }; }
  if (d.type === 'libre') return { W: 6, D: 6, hmax: 6, libreDepuis: 0 };
  if (d.type === 'boite') return { W: d.boite[0], D: d.boite[1], hmax: d.boite[2], libreDepuis: 0 };
  if (d.cote) return { W: d.cote, D: d.cote, hmax: d.cote, libreDepuis: 0 };
  const n = d.taille || 3; return { W: n, D: n, hmax: d.hmax || 3, libreDepuis: 0 };
}

/* Une construction de l'enfant est-elle la bonne ? Rend aussi de quoi montrer la différence. */
export function verifier(d, h) {
  if (d.type === 'copie') {
    const m = lire(d.plan), ok = memeForme(m, h);
    return { ok, cible: ok ? h : meilleurCalage(m, h) };
  }
  if (d.type === 'miroir') { const c = cibleMiroir(lire(d.plan)); return { ok: pareil(c, h), cible: c }; }
  if (d.type === 'code') { const m = lire(d.plan); return { ok: pareil(m, h), cible: m }; }
  if (d.type === 'vues') {                 // memes : les vues sont bonnes ; reste : combien de cubes en trop (moins possible) ou en moins (plus possible)
    const a = vues(lire(d.plan)), b = vues(h), memes = pareil(a, b), n = d.nombre ? Math.abs(total(h) - extremes(a)[d.nombre]) : 0;
    return { ok: memes && !n, voulu: a, fait: b, memes, reste: n };
  }
  return { ok: false };
}
/* La construction qui part dans la ville. */
export const batiment = d => lire(d.bat || (d.type === 'miroir' ? cibleMiroir(lire(d.plan)).map(r => r.join('')) : d.plan));

/* Ce que l'enfant retient de chaque défi : une phrase vraie, dite par la voix et affichée à la réussite.
 * Les nombres sont calculés à partir du défi ; outils/verifier_defis.mjs vérifie que chaque défi a la sienne. */
const FAITS_SOLIDES = {
  cube: 'Le cube a 6 faces, et ce sont 6 carrés.', boule: 'La boule est ronde de partout : elle roule dans tous les sens.',
  cylindre: 'Le cylindre a 2 faces plates et rondes ; couché, il roule.', cone: 'Le cône a une pointe et une seule face plate, toute ronde.',
  pyramide: 'La pyramide a une pointe, et ses côtés sont des triangles.'
};
export function fait(d) {
  const h = d.plan ? lire(d.plan) : null, n = h ? total(h) : 0, nom = k => ['zéro', 'un', 'deux', 'trois', 'quatre', 'cinq', 'six', 'sept', 'huit', 'neuf', 'dix'][k] || String(k);
  if (d.type === 'copie') return `Ta construction et le modèle ont le même nombre de cubes : ${nom(n)}.`;
  if (d.type === 'compte') return Math.max(...h.flat()) > 1 ? 'Le cube du dessous compte aussi.' : 'Pour bien compter, on touche chaque cube une seule fois.';
  if (d.type === 'solide' || d.type === 'objet') return FAITS_SOLIDES[d.cible];
  if (d.type === 'code') return 'Un plan à chiffres dit la hauteur de chaque tour : c’est assez pour tout construire.';
  if (d.type === 'boite') { const [L, l, H] = d.boite; return `Une couche a ${L} × ${l} = ${L * l} cubes. Avec ${H} couches, cela fait ${L} × ${l} × ${H} = ${L * l * H} cubes.`; }
  if (d.type === 'manque') return `Le grand cube a ${d.cote} × ${d.cote} × ${d.cote} = ${d.cote ** 3} petits cubes. Il y en avait ${n} : ${d.cote ** 3} − ${n} = ${d.cote ** 3 - n}.`;
  if (d.type === 'peint') { const m = d.cote - 2, r = peints(d.cote, d.faces); return ['Les cubes sans peinture sont cachés au cœur : un cube de ' + m + ' sur ' + m + ' sur ' + m + '.', `Ils sont au milieu des 6 faces : 6 × ${m * m} = ${r}.`, `Ils sont sur les 12 arêtes, entre les coins : 12 × ${m} = ${r}.`, 'Ce sont les 8 coins du cube.'][d.faces]; }
  if (d.type === 'de') return 'Deux faces opposées ne se touchent jamais. Dans une ligne de carrés, il y en a toujours un entre les deux.';
  if (d.type === 'vues' && d.nombre === 'min') return `${extremes(vues(h)).min} cubes suffisent : une même tour peut servir de face et de côté.`;
  if (d.type === 'vues' && d.nombre === 'max') return `${extremes(vues(h)).max} cubes, pas un de plus : chaque tour s’arrête à la plus petite de ses deux hauteurs, de face et de côté.`;
  if (d.type === 'vues') return 'De face ou de côté, on ne voit que la plus haute tour de chaque rangée.';
  if (d.type === 'caches') { const c = caches(h); return `Au départ, on n’en voyait que ${n - c} : ${c > 1 ? c + ' cubes étaient cachés' : 'un cube était caché'} sous les autres ou derrière eux.`; }
  if (d.type === 'ombre') return 'L’ombre ne garde que la plus haute tour de chaque rangée.';
  if (d.type === 'patron') return d.patrons.length > 2 ? 'Il existe 11 patrons différents du cube, pas un de plus.' : 'Un cube a 6 faces : son patron a toujours 6 carrés.';
  if (d.type === 'miroir') return 'Un cube et son reflet sont à la même distance du miroir.';
  return '';
}
