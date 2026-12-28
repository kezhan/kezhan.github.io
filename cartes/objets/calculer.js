// La lignée « Calculer » : cinq objets que l'on fait vraiment marcher, et ce qu'on demande à chacun.
// creer(S, t) rend l'objet (scene.js) ; defis(t) rend les demandes : { dire, but(objet) → vrai ou un conseil, garde: l'objet reste comme il est }.
// t : le niveau, de 0 (compter jusqu'à 5) à sans fin ; il monte chaque fois que l'objet est réussi.
import { THREE, M, piece, pave, toile, mot, plat } from './scene.js?v=12';
const h = (a, b) => a + Math.floor(Math.random() * (b - a + 1)), PI = Math.PI, NB = n => String(n).replace(/\B(?=(\d{3})+(?!\d))/g, '\u00a0');
const vise = n => o => o.valeur() === n || (o.valeur() < n ? 'Tu as ' + NB(o.valeur()) + '. Il en faut plus.' : 'Tu as ' + NB(o.valeur()) + '. C’est trop.');
const cylindre = (r, l, n = 32) => new THREE.CylinderGeometry(r, r, l, n);

// ================================================================ les cailloux
function cailloux(S, t) {
  const G = new THREE.Group(), cols = t < 2 ? 1 : t < 4 ? 2 : 3, L = cols === 1 ? 4.4 : 1.7 * cols + .5, P = 3.3, teintes = ['#7f95ab', '#c98f5f', '#5f7f86', '#d9c7a0', '#b0604e', '#8f7fa6'].map(c => M.mat(c, .75));
  const tas = Array.from({ length: cols }, () => []), W = cols === 1 ? 4 : 1.55, RANG = cols === 1 ? 5 : 3, MAX = cols === 1 ? 15 : 15;
  G.add(piece(pave(L + .5, .22, P + .5, .25, .06), M.bois('#a9672f', '#4c2510'))); 
  const X = k => cols === 1 ? 0 : (cols - 1) / 2 * 1.7 - k * 1.7;      // k = 0 : les unités, à droite
  for (let k = 0; k < cols; k++) {
    const c = piece(pave(W, .06, P, .18, .025), M.mat(['#f3e3bf', '#f0d3a4', '#ecc28b'][k], .85), X(k), .2, 0, 'col' + k); G.add(c);
    if (cols > 1) G.add(plat(.62, .62, mot(['1', '10', '100'][k], '#8a5a2c', [170, 150, 110][k]), X(k), .275, P / 2 - .36, 'col' + k));
  }
  // le sac d'où viennent les cailloux
  const sac = new THREE.Group(), cuir = M.mat('#9b5a34', .8), pts = [[.02, 0], [.55, .02], [.72, .3], [.62, .7], [.36, .95], [.42, 1.12]].map(p => new THREE.Vector2(...p)); sac.add(piece(new THREE.LatheGeometry(pts, 28), cuir)); const lien = piece(new THREE.TorusGeometry(.38, .045, 10, 28), M.laiton()); lien.rotation.x = PI / 2; lien.position.y = .93; sac.add(lien); cuir.side = THREE.DoubleSide;
  const forme = [0, 1, 2, 3].map(i => { const g = new THREE.IcosahedronGeometry(.23, 3), p = g.attributes.position, v = new THREE.Vector3(); for (let j = 0; j < p.count; j++) { v.fromBufferAttribute(p, j); const b = 1 + .1 * Math.sin(v.x * 11 + i * 2) + .08 * Math.cos(v.z * 13 + i) + .05 * Math.sin(v.y * 17 + i * 5); p.setXYZ(j, v.x * b * 1.12, v.y * b * .72, v.z * b * .95); } g.computeVertexNormals(); return g; });
  for (let i = 0; i < 5; i++) { const c = piece(forme[i % 4], teintes[i], Math.sin(i * 1.3) * .17, 1.06 + (i % 2) * .06, Math.cos(i * 1.3) * .17); c.scale.setScalar(.8); sac.add(c); }
  const SX = L / 2 + 1.05; sac.position.set(SX, 0, -.4); sac.traverse(m => { m.userData.g = 'sac'; }); G.add(sac);
  const place = (k, i) => { const pas = cols === 1 ? .74 : .47, r = Math.floor(i / RANG); return [X(k) + (i % RANG - (RANG - 1) / 2) * pas, .4, -P / 2 + .42 + r * (cols === 1 ? .82 : .46)]; };
  const ranger = k => tas[k].forEach((m, i) => { const a = m.position.clone(), b = place(k, i); S.geste(260, u => { m.position.set(a.x + (b[0] - a.x) * u, a.y + (b[1] - a.y) * u, a.z + (b[2] - a.z) * u); }); });
  function ajouter(k, de) {
    if (tas[k].length >= MAX) return; const i = tas[k].length, m = piece(forme[h(0, 3)], teintes[(i * 5 + k) % 6], 0, 0, 0, 'caillou'); m.rotation.y = h(0, 6); m.userData.k = k; tas[k].push(m); G.add(m);
    const a = de || [SX, 1.2, -.4], b = place(k, i); S.geste(420, u => { m.position.set(a[0] + (b[0] - a[0]) * u, a[1] + (b[1] - a[1]) * u + Math.sin(u * PI) * 1.1, a[2] + (b[2] - a[2]) * u); });
  }
  const o = { groupe: G, valeur: () => tas.reduce((s, x, k) => s + x.length * 10 ** k, 0),
    toucher(g, m) { if (g === 'sac') ajouter(0); else if (g.startsWith('col')) ajouter(+g[3]); else { const k = m.userData.k; tas[k].splice(tas[k].indexOf(m), 1); m.userData.g = ''; const a = m.position.clone(); S.geste(380, u => { m.position.set(a.x + (SX - a.x) * u, a.y + (1.1 - a.y) * u + Math.sin(u * PI) * .9, a.z + (-.4 - a.z) * u); }).then(() => { G.remove(m); S.demander(); }); ranger(k); } o.change(); },
    zero() { tas.forEach(x => { x.forEach(m => G.remove(m)); x.length = 0; }); o.change(); S.demander(); },
    // dix cailloux d'une colonne en valent un seul dans la suivante : ici, c'est l'enfant qui fait l'échange
    actions: () => tas.map((x, k) => x.length >= 10 && k < cols - 1 ? ['10 cailloux de ' + ['1', '10'][k] + ' → 1 caillou de ' + ['10', '100'][k], () => { const v = x.splice(0, 10), c = v[0].position.toArray(); v.forEach(m => { m.userData.g = ''; G.remove(m); }); ajouter(k + 1, c); ranger(k); o.change(); }] : null).filter(Boolean), change() {} };
  return o;
}
cailloux.montrer = o => { for (let i = 0; i < 5; i++) o.toucher('sac'); };
cailloux.vue = [0, .95];
cailloux.aide = t => t < 2 ? 'Touche le sac pour poser un caillou. Touche un caillou pour l’enlever.' : 'Touche une colonne pour y poser un caillou. Touche un caillou pour l’enlever.';
cailloux.defis = t => {
  if (t < 2) { const a = h(2, t ? 6 : 4), b = h(1, t ? 4 : 2), c = h(1, 2); return [{ dire: 'La bergère a ' + a + ' moutons. Pose un caillou pour chaque mouton.', but: vise(a) }, { dire: b === 1 ? 'Un mouton arrive. Ajoute son caillou.' : b + ' moutons arrivent. Ajoute leurs cailloux.', but: vise(a + b), garde: 1 }, { dire: c === 1 ? 'Un mouton s’en va. Enlève son caillou.' : c + ' moutons s’en vont. Enlève leurs cailloux.', but: vise(a + b - c), garde: 1 }]; }
  const g = t < 4 ? 1 : 10, u = h(3, 8), a = h(1, 3) * 10 * g + (g > 1 ? h(1, 4) * 10 : 0) + u, b = 10 - u + h(1, 3);
  return [{ dire: 'Pose ' + a + ' avec le moins de cailloux possible.', but: o => o.valeur() !== a ? vise(a)(o) : true }, { dire: 'Ajoute ' + b + '. Dix cailloux de 1 s’échangent contre un caillou de 10.', but: vise(a + b), garde: 1 }, { dire: 'Enlève 10.', but: vise(a + b - 10), garde: 1 }];
};

// ================================================================ le boulier : 2 boules de 5 en haut, 5 boules de 1 en bas
function boulier(S) {
  const G = new THREE.Group(), N = 7, pas = .62, L = N * pas + .3, cadre = M.bois('#7a2f1d', '#2c0c06'), perle = M.mat('#c8452e', .3), claire = M.mat('#e8b04b', .3), RY = .5; // hauteur des tiges
  const HAUT = -1.62, BAR = -.42, BAS = 2.02, e = .24;
  G.add(piece(pave(L + .5, .72, .22, .08, .04), cadre, 0, .14, HAUT - .1)); G.add(piece(pave(L + .5, .44, .42, .08, .04), cadre, 0, .06, BAS + .24)); [-1, 1].forEach(s => G.add(piece(pave(.22, .72, BAS - HAUT + .6, .08, .04), cadre, s * (L / 2 + .16), .14, (HAUT + BAS) / 2)));
  G.add(piece(pave(L + .2, .26, .13, .04, .03), cadre, 0, .3, BAR)); [-1, 1].forEach(s => [HAUT - .1, BAS + .24].forEach(z => { const c = piece(pave(.42, .76, .42, .12, .05), M.laiton(), s * (L / 2 + .16), .125, z); G.add(c); }));
  const fond = piece(pave(L, .08, BAS - HAUT, .05, .02), M.bois('#e3c08c', '#a77b45'), 0, .02, (HAUT + BAS) / 2); G.add(fond);
  const g5 = new THREE.LatheGeometry([[.07, -.115], [.17, -.1], [.265, -.025], [.265, .025], [.17, .1], [.07, .115]].map(p => new THREE.Vector2(...p)), 28), tige = cylindre(.035, BAS - HAUT, 12), cols = [], chiffres = [];
  for (let k = 0; k < N; k++) {
    const x = ((N - 1) / 2 - k) * pas, c = { u: 0, d: 0, hauts: [], bas: [], x }; cols.push(c);
    const b = piece(tige, M.bois('#d8a663', '#8a5a2c'), x, RY, (HAUT + BAS) / 2); b.rotation.x = PI / 2; G.add(b);
    for (let i = 0; i < 2; i++) { const m = piece(g5, claire, x, RY, 0, 'h' + k + '-' + i); m.rotation.x = PI / 2; G.add(m); c.hauts.push(m); }
    for (let i = 0; i < 5; i++) { const m = piece(g5, perle, x, RY, 0, 'b' + k + '-' + i); m.rotation.x = PI / 2; G.add(m); c.bas.push(m); }
    const t = toile(128, 128, (g, l, hh, v) => { g.fillStyle = v ? '#ffe9b8' : '#c98d72'; g.font = '800 ' + (v > 9 ? 78 : 96) + 'px "Baloo 2", system-ui'; g.textAlign = 'center'; g.textBaseline = 'middle'; g.fillText(v, l / 2, hh / 2 + 8); }); t.peindre(0); chiffres.push(t); G.add(plat(.36, .36, t.mat, x, .507, BAS + .24));
  }
  const ou = { h: (c, i) => i < c.u ? BAR - .19 - i * e : HAUT + .13 + (1 - i) * e, b: (c, i) => i < c.d ? BAR + .19 + i * e : BAS - .13 - (4 - i) * e };
  const place = (vite) => cols.forEach((c, k) => { [['hauts', 'h'], ['bas', 'b']].forEach(([t, f]) => c[t].forEach((m, i) => { const a = m.position.z, z = ou[f](c, i); if (Math.abs(a - z) < .001) return; if (vite) m.position.z = z; else S.geste(170, u => { m.position.z = a + (z - a) * u; }); })); chiffres[k].peindre(c.u * 5 + c.d); });
  place(true);
  const o = { groupe: G, valeur: () => cols.reduce((s, c, k) => s + (c.u * 5 + c.d) * 10 ** k, 0), toucher(g) { const [k, i] = g.slice(1).split('-').map(Number), c = cols[k], q = g[0] === 'h' ? 'u' : 'd'; c[q] = i < c[q] ? i : i + 1; place(); o.change(1); }, zero() { cols.forEach(c => { c.u = c.d = 0; }); place(); o.change(); }, change() {} };
  return o;
}
boulier.montrer = o => { ['b0-1', 'h0-0', 'b1-1', 'b2-0'].forEach(g => o.toucher(g)); };
boulier.vue = [0, 1.12];
boulier.aide = () => 'Pousse les boules vers la barre du milieu : ce sont elles qui comptent. Commence à droite.';
boulier.defis = t => {
  const n = [[2, 4], [5, 9], [12, 48], [51, 99], [120, 480]][Math.min(t, 4)], a = h(...n), b = t < 1 ? 5 : t < 2 ? 10 + h(1, 4) : t < 4 ? h(105, 400) : h(1100, 6000), c = h(1, t < 1 ? 3 : 4);
  return [{ dire: 'Écris ' + NB(a) + ' sur le boulier.', but: vise(a) }, { dire: t < 1 ? 'Écris 5 avec une seule boule. Une boule du haut vaut 5 !' : 'Écris ' + NB(b) + '.', but: o => vise(b)(o) }, { dire: 'Maintenant, ajoute ' + c + '.', but: vise(b + c), garde: 1 }];
};

// ================================================================ la machine à roues : la retenue se fait toute seule
function pascaline(S, t) {
  const G = new THREE.Group(), N = 5, pas = 1.08, L = N * pas + .4, laiton = M.laiton(), sombre = M.mat('#33251d', .5), v = Array(N).fill(0), tours = Array(N).fill(0), roues = [], tambours = [];
  G.add(piece(pave(L + .3, .16, 3.5, .12, .05), M.bois('#6b3a20', '#2a1209'))); G.add(piece(pave(L, .62, 3.2, .1, .05), laiton, 0, .14, 0)); G.add(piece(pave(L - .24, .05, 1.62, .08, .02), M.laiton('#f1c667'), 0, .74, .62)); G.add(piece(pave(L - .24, .05, .98, .08, .02), M.mat('#24324f', .45), 0, .74, -.86));
  [-1, 1].forEach(a => [-1, 1].forEach(b => { const r = piece(new THREE.SphereGeometry(.07, 14, 10), M.acier(), a * (L / 2 - .1), .77, b * 1.48); r.scale.y = .5; G.add(r); }));
  // le tambour des chiffres : 0 à 9 enroulés sur un cylindre qui dépasse de la fenêtre
  const ruban = toile(1280, 128, (x, l, hh) => { x.fillStyle = '#fff6dc'; x.fillRect(0, 0, l, hh); x.fillStyle = '#2a1c12'; x.textAlign = 'center'; x.textBaseline = 'middle'; x.font = '800 104px "Baloo 2", system-ui'; for (let i = 0; i < 10; i++) { x.save(); x.translate((i + .5) * 128, hh / 2); x.rotate(PI / 2); x.fillText(i, 0, 9); x.restore(); } }); ruban.peindre(); ruban.mat.transparent = false;
  for (let k = 0; k < N; k++) {
    const x = ((N - 1) / 2 - k) * pas;
    const tb = new THREE.Group(), cy = new THREE.Mesh(new THREE.CylinderGeometry(.42, .42, .5, 40, 1, true), ruban.mat); cy.rotation.z = PI / 2; tb.add(cy); tb.position.set(x, .5, -.86); G.add(tb); tambours.push(tb);
    const f = new THREE.Shape(); f.moveTo(-.4, -.36); f.lineTo(.4, -.36); f.lineTo(.4, .36); f.lineTo(-.4, .36); f.closePath(); const tr = new THREE.Path(); tr.moveTo(-.27, -.23); tr.lineTo(.27, -.23); tr.lineTo(.27, .23); tr.lineTo(-.27, .23); tr.closePath(); f.holes.push(tr); const fe = piece(new THREE.ExtrudeGeometry(f, { depth: .12, bevelEnabled: true, bevelSize: .02, bevelThickness: .02, bevelSegments: 2 }), laiton, x, .84, -.86); fe.rotation.x = -PI / 2; G.add(fe);
    // la roue : une couronne fixe avec ses chiffres, un moyeu à dix rayons qui tourne
    const cr = piece(new THREE.RingGeometry(.39, .5, 48), M.mat('#fff3d2', .6), x, .797, .6); cr.rotation.x = -PI / 2; cr.castShadow = false; G.add(cr);
    const r = new THREE.Group(); r.position.set(x, .8, .6); r.userData.g = 'roue' + k; const ac = M.acier(); r.add(piece(cylindre(.4, .05, 48), sombre)); r.add(piece(cylindre(.11, .16, 24), laiton, 0, .05, 0)); const bord = piece(new THREE.TorusGeometry(.39, .035, 10, 48), ac, 0, .04, 0); bord.rotation.x = PI / 2; r.add(bord);
    for (let i = 0; i < 10; i++) { const a = i * PI / 5, b = piece(new THREE.BoxGeometry(.035, .05, .28), i ? ac : M.mat('#d8433f', .4), Math.sin(a) * .245, .045, Math.cos(a) * .245); b.rotation.y = a; r.add(b); }
    roues.push(r); G.add(r);
    G.add(plat(.62, .3, etiquette(['unités', 'dizaines', 'centaines', 'milliers', '10 000'][k]), x, .795, 1.24));
  }
  function etiquette(m) { const o = toile(256, 124, (x, l, hh) => { x.fillStyle = '#4a2c12'; x.font = '800 52px "Baloo 2", system-ui'; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText(m, l / 2, hh / 2, l - 8); }); o.peindre(); return o.mat; }
  const tourner = (k, delai) => { const de = tours[k]++, a = tours[k]; v[k] = a % 10; S.geste(260, u => { tambours[k].rotation.x = R0 + (de + u) * PI / 5; roues[k].rotation.y = -(de + u) * PI / 5; }, { delai }); if (v[k] === 0 && k < N - 1) tourner(k + 1, (delai || 0) + 170); };
  const R0 = pascaline.r0; tambours.forEach(m => { m.rotation.x = R0; });
  const o = { groupe: G, affiche: () => tambours.reduce((s, m, k) => s + (Math.round((m.rotation.x - R0) / (PI / 5)) % 10) * 10 ** k, 0), valeur: () => v.reduce((s, c, k) => s + c * 10 ** k, 0), toucher(g) { if (!g.startsWith('roue')) return; tourner(+g[4]); o.change(1); }, tourner(g, n) { if (!g.startsWith('roue')) return false; if (n > 0) { for (let i = 0; i < n; i++) tourner(+g[4], i * 60); o.change(1); } return true; }, zero() { for (let k = 0; k < N; k++) { v[k] = tours[k] = 0; tambours[k].rotation.x = R0; roues[k].rotation.y = 0; } o.change(); S.demander(); }, change() {} };
  return o;
}
pascaline.r0 = -2 * PI / 5;   // le 0 en haut du tambour
 pascaline.montrer = o => { [7, 4, 6, 1].forEach((n, k) => { for (let i = 0; i < n; i++) o.toucher('roue' + k); }); }; pascaline.vue = [0, .95];
pascaline.aide = () => 'Touche une roue : elle avance de 1. Tu peux aussi la faire tourner avec le doigt.';
pascaline.defis = t => {
  if (t < 1) return [{ dire: 'Fais avancer la roue des unités jusqu’à 4.', but: vise(4) }, { dire: 'Continue jusqu’à 9.', but: vise(9), garde: 1 }, { dire: 'Encore 1. Regarde bien la roue d’à côté !', but: vise(10), garde: 1 }];
  const a = t < 2 ? h(2, 7) * 10 + h(5, 8) : h(1, 6) * 100 + h(5, 8) * 10 + h(6, 9), b = t < 2 ? h(5, 9) : h(3, 5) * 10 + h(4, 6), n = [9, 99, 999, 9999][Math.min(t, 3)];
  return [{ dire: 'Écris ' + a + ' avec les roues.', but: vise(a) }, { dire: 'Ajoute ' + b + (b > 9 ? ' : ' + Math.floor(b / 10) + ' crans sur les dizaines, ' + b % 10 + ' sur les unités.' : ' en tournant la roue des unités.'), but: vise(a + b), garde: 1 }, { dire: 'Écris ' + NB(n) + ', puis ajoute 1. Que se passe-t-il ?', but: vise(n + 1) }];
};

// ================================================================ la calculatrice
function calculatrice(S) {
  const G = new THREE.Group(), I = new THREE.Group(); G.add(I); I.add(piece(pave(3, .42, 4.5, .35, .09), M.mat('#f0ede6', .45))); I.add(piece(pave(2.7, .05, 4.2, .28, .02), M.mat('#2c3550', .5), 0, .4, 0)); I.add(piece(pave(2.42, .1, .92, .1, .03), M.mat('#11162a', .3), 0, .42, -1.48));
  const ecran = toile(640, 230, (x, l, hh, s, op) => { const d = x.createLinearGradient(0, 0, 0, hh); d.addColorStop(0, '#cfe6b8'); d.addColorStop(1, '#a9cd94'); x.fillStyle = d; x.fillRect(0, 0, l, hh); x.fillStyle = '#1c2b1a'; x.textAlign = 'right'; x.textBaseline = 'middle'; x.font = '700 ' + (s.length > 9 ? 100 : 150) + 'px "Baloo 2", system-ui'; x.fillText(s, l - 26, hh / 2 + 24); x.font = '700 58px "Baloo 2", system-ui'; x.textAlign = 'left'; x.fillText(op || '', 22, 42); }, true); I.add(plat(2.18, .74, ecran.mat, 0, .53, -1.48));
  const T = ['7', '8', '9', '÷', '4', '5', '6', '×', '1', '2', '3', '−', 'C', '0', '=', '+'], touches = {};
  T.forEach((c, i) => { const chiffre = /\d/.test(c), m = new THREE.Group(); m.position.set((i % 4 - 1.5) * .63, .43, -.55 + Math.floor(i / 4) * .68); m.userData.g = c; m.add(piece(pave(.52, .2, .55, .12, .05), M.mat(c === 'C' ? '#d8433f' : c === '=' ? '#f6b93b' : chiffre ? '#fff8ec' : '#4f8fe0', .4))); const e = plat(.42, .42, mot(c, chiffre || c === '=' ? '#1d2340' : '#ffffff', 190), 0, .206, 0); m.add(e); touches[c] = m; I.add(m); });
  I.rotation.x = .12; I.position.y = .28;
  let vu = '0', acc = null, op = '', neuf = true, op1 = '', fini = false; const calc = (a, o, b) => o === '+' ? a + b : o === '−' ? a - b : o === '×' ? a * b : b ? a / b : NaN, ecrit = n => Number.isFinite(n) ? String(+n.toPrecision(9)).replace('.', ',').replace('-', '−') : 'erreur', nombre = () => +vu.replace(',', '.').replace('−', '-');
  const o = { groupe: G, op: () => op1, fini: () => fini, valeur: () => nombre(), change() {},
    toucher(c, m) { if (!touches[c]) return; const y = .43; S.geste(150, u => { touches[c].position.y = y - Math.sin(u * PI) * .1; });
      if (/\d/.test(c)) { if (fini) { acc = null; op = ''; } vu = neuf || vu === '0' ? c : vu.length < 9 ? vu + c : vu; neuf = false; fini = false; } else if (c === 'C') { vu = '0'; acc = null; op = op1 = ''; neuf = true; fini = false; }
      else if (c === '=') { if (op && acc !== null) { op1 = op; vu = ecrit(calc(acc, op, nombre())); acc = null; op = ''; neuf = true; fini = true; } } else { if (op && acc !== null && !neuf) vu = ecrit(calc(acc, op, nombre())); acc = nombre(); op = c; neuf = true; fini = false; }
      ecran.peindre(vu, op); o.change(1); }, zero() { vu = '0'; acc = null; op = op1 = ''; neuf = true; fini = false; ecran.peindre('0', ''); o.change(); S.demander(); } };
  ecran.peindre('0', ''); return o;
}
calculatrice.montrer = o => { [...'12×8='].forEach(c => o.toucher(c)); };
calculatrice.vue = [0, 1.05];
calculatrice.aide = () => 'Touche les nombres et l’opération, puis le signe égal.';
calculatrice.defis = t => {
  const f = (dire, n, op) => ({ dire, but: o => o.valeur() === n && o.fini() ? true : o.valeur() === n ? 'Laisse-la calculer : l’opération, puis le signe égal.' : o.fini() ? 'Elle a trouvé ' + NB(o.valeur()) + '. Est-ce la bonne opération ?' : 'Finis avec le signe égal.' });
  if (t < 1) { const a = h(2, 5), b = h(1, 4), c = h(6, 9), d = h(1, 4); return [f('Touche ' + a + ', plus, ' + b + ', égal.', a + b), f('Tu as ' + c + ' cerises. Tu en manges ' + d + '. Combien en reste-t-il ?', c - d), f('Tu as 5 billes. On t’en donne 5. Combien de billes as-tu ?', 10)]; }
  const a = h(3, 9) * (t > 2 ? 12 : 1), b = h(12, 48), p = h(4, 9), q = h(6, 12) * (t > 2 ? 3 : 1), r = h(120, 480), s = h(35, 95);
  return [f(a + ' boîtes, avec ' + b + ' crayons dans chaque boîte. Combien de crayons ?', a * b), f('On partage ' + p * q + ' perles entre ' + p + ' enfants. Combien chacun ?', q), f('Un livre a ' + r + ' pages. Tu en as lu ' + s + '. Combien en reste-t-il ?', r - s)];
};

// ================================================================ l'ordinateur : une recette, répétée
function ordinateur(S, t) {
  const G = new THREE.Group(), creme = M.mat('#efe7d6', .5), gris = M.mat('#cfc6b4', .55), avec2 = t >= 2; let n = 1, k = 3, op = '+', suite = [], vu = 0, tourne = 0;
  G.add(piece(pave(3.9, .5, 1.5, .14, .06), creme, 0, 0, -.75)); G.add(piece(pave(3.5, 2.5, 1.15, .16, .08), creme, 0, .5, -.85)); G.add(piece(pave(3.2, 2.2, .1, .1, .03), M.mat('#3a3f52', .4), 0, .65, -.22)); 
  const ecran = toile(1000, 660, (x, l, hh) => { x.fillStyle = '#0d1b2e'; x.fillRect(0, 0, l, hh); const P = '"Baloo 2", system-ui'; x.textBaseline = 'middle'; x.textAlign = 'left';
    const bloc = (y, c, m) => { x.fillStyle = c; x.beginPath(); x.roundRect(36, y, 520, 92, 24); x.fill(); x.fillStyle = '#0d1b2e'; x.font = '800 56px ' + P; x.fillText(m, 62, y + 51, 470); };
    bloc(34, '#8fd3ff', 'départ : ' + (op === '+' ? 0 : 1)); bloc(140, '#ffd45c', 'répéter ' + k + ' fois'); x.save(); x.translate(58, 0); bloc(246, '#9be58a', op === '+' ? 'ajouter ' + n : 'multiplier par ' + n); x.restore();
    x.textAlign = 'right'; x.fillStyle = '#fff'; x.font = '800 190px ' + P; x.fillText(NB(vu), l - 40, 190, 330);
    x.textAlign = 'center'; const der = suite.slice(-12), max = Math.max(1, ...der), w = (l - 80) / 12; der.forEach((v, i) => { const H = 24 + v / max * 190; x.fillStyle = i === der.length - 1 ? '#ffd45c' : '#58c4dd'; x.beginPath(); x.roundRect(40 + i * w + 6, 600 - H, w - 12, H, 10); x.fill(); x.fillStyle = '#cfe3ff'; x.font = '700 34px ' + P; x.fillText(NB(v), 40 + i * w + w / 2, 630, w - 4); }); }, true);
  const e = piece(new THREE.PlaneGeometry(2.94, 1.94), ecran.mat, 0, 1.74, -.115); e.castShadow = false; G.add(e);
  const vert = piece(new THREE.SphereGeometry(.05, 12, 8), M.lueur('#7be06a'), 1.66, .25, .02); G.add(vert);
  // le clavier : de grandes touches pour écrire la recette
  const C = new THREE.Group(); C.position.set(0, 0, 1.35); C.rotation.x = .1; G.add(C); C.add(piece(pave(4.6, .24, 1.9, .16, .06), creme, 0, .1, 0)); C.add(piece(pave(4.3, .04, 1.62, .1, .015), gris, 0, .33, 0)); const touches = {};
  const touche = (g, m, x, z, l, c, clair) => { const q = new THREE.Group(); q.position.set(x, .35, z); q.userData.g = g; q.add(piece(pave(l, .2, .62, .12, .05), M.mat(c, .4))); const o = toile(Math.round(256 * l / .62), 256, (x2, L, H, s) => { x2.fillStyle = clair ? '#fff' : '#1d2340'; x2.font = '800 ' + (s.length > 1 ? 120 : 190) + 'px "Baloo 2", system-ui'; x2.textAlign = 'center'; x2.textBaseline = 'middle'; x2.fillText(s, L / 2, H / 2 + 12, L - 20); }); o.peindre(m); q.add(plat(l * .92, .57, o.mat, 0, .206, 0)); C.add(q); touches[g] = q; q.userData.o = o; };
  touche('k-', '−', -1.75, -.38, .62, '#ffd45c'); touche('kk', 'fois', -.9, -.38, .95, '#fff0c2'); touche('k+', '+', -.05, -.38, .62, '#ffd45c'); touche('n-', '−', -1.75, .38, .62, '#9be58a'); touche('nn', 'ajouter', -.9, .38, .95, '#dcf7d3'); touche('n+', '+', -.05, .38, .62, '#9be58a'); touche('go', '▶ Lancer', 1.3, avec2 ? .38 : 0, 1.5, '#e2543b', true); if (avec2) touche('op', '+  ou  ×', 1.3, -.38, 1.5, '#8fd3ff');
  // la grande machine de 1948, derrière : des armoires pleines de tubes qui clignotent
  const lampes = [], fer = M.mat('#5b6474', .6), noir = M.mat('#2b303c', .7), gt = new THREE.CapsuleGeometry(.05, .14, 4, 10); [-2.25, -.75, .75, 2.25].forEach((x, a) => { G.add(piece(pave(1.4, 3.9, .5, .05, .03), fer, x, 0, -2.5)); for (let r = 0; r < 5; r++) { G.add(piece(new THREE.BoxGeometry(1.2, .55, .04), noir, x, .55 + r * .72, -2.24)); for (let i = 0; i < 5; i++) { const l = piece(gt, M.lueur('#ffb45c'), x - .44 + i * .22, .55 + r * .72, -2.17); l.castShadow = false; lampes.push(l); G.add(l); } } });
  let der = 0; const allume = u => lampes.forEach((l, i) => l.material.color.setStyle((i * 7 + u * 13) % 5 < 2 ? '#ffd9a0' : '#a8602c')); allume(0);
  const montre = () => { ecran.peindre(); S.demander(); }; montre();
  const o = { groupe: G, valeur: () => vu, fini: () => suite.length > 0 && !tourne, pas: () => suite.length, op: () => op, recette: () => [k, op, n], change() {},
    toucher(g) { if (!touches[g] || tourne) return; S.geste(150, u => { touches[g].position.y = .35 - Math.sin(u * PI) * .1; });
      if (g === 'k-') k = Math.max(1, k - 1); if (g === 'k+' || g === 'kk') k = Math.min(20, k + 1); if (g === 'n-') n = Math.max(1, n - 1); if (g === 'n+' || g === 'nn') n = Math.min(op === '+' ? 100 : 10, n >= 10 && op === '+' ? n + 10 : n + 1);
      if (g === 'op') { op = op === '+' ? '×' : '+'; n = op === '+' ? Math.min(n, 100) : Math.min(Math.max(2, n), 10); touches.nn.userData.o.peindre(op === '+' ? 'ajouter' : 'fois'); }
      if (g !== 'go') { suite = []; vu = 0; montre(); o.change(1); return; }
      suite = []; vu = op === '+' ? 0 : 1; montre(); tourne = 1; const total = k; let i = 0; const un = () => { vu = op === '+' ? vu + n : vu * n; suite.push(vu); allume(i); montre(); if (++i < total) S.geste(Math.max(90, 420 - total * 20), () => {}).then(un); else { tourne = 0; o.change(1); } }; S.geste(260, () => {}).then(un); },
    zero() { suite = []; vu = 0; k = 3; n = 1; op = '+'; touches.nn.userData.o.peindre('ajouter'); montre(); o.change(); } };
  return o;
}
ordinateur.montrer = o => { ['k+', 'k+', 'k+', 'k+', 'n+', 'go'].forEach(g => o.toucher(g)); };
ordinateur.vue = [0, .42];
ordinateur.aide = () => 'Change la recette avec les touches jaunes et vertes, puis lance-la.';
ordinateur.defis = t => {
  const f = (dire, n, min, conseil) => ({ dire, but: o => !o.fini() ? 'Touche « Lancer » pour essayer ta recette.' : o.valeur() === n && o.pas() >= (min || 1) ? true : o.valeur() === n ? conseil : 'Il a trouvé ' + NB(o.valeur()) + '. Il faut ' + NB(n) + '. Change la recette et relance.' });
  if (t < 1) return [f('Demande-lui de compter jusqu’à 5, en ajoutant 1.', 5, 5, 'Ajoute seulement 1 à chaque fois.'), f('Maintenant, fais-le compter de 2 en 2 jusqu’à 6.', 6, 3, 'Ajoute 2 à chaque fois.'), f('À toi : invente une recette qui trouve 10.', 10)];
  const a = h(6, 9), b = h(6, 9), l = [f('Fais-lui calculer ' + b + ' fois ' + a + ', en ajoutant ' + a + ' à chaque fois.', a * b, b, 'Répète ' + b + ' fois.'), f('Fais-le compter de 10 en 10 jusqu’à 100.', 100, 10, 'Ajoute 10 à chaque fois.')];
  return l.concat(t < 2 ? f('Invente une recette qui trouve 24. Il y en a plusieurs !', 24, 2, 'Fais-le répéter au moins 2 fois.') : f('Prends « × ». Pars de 1 et double 10 fois. Devine avant de lancer !', 1024));
};
export default { cailloux, boulier, pascaline, calculatrice, ordinateur };
