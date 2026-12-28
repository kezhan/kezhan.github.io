// La lignée « Peser » : les mains, les plateaux, le ressort, l'électronique. Même contrat que calculer.js.
import { THREE, M, piece, pave, toile, mot, plat } from './scene.js?v=11';
const h = (a, b) => a + Math.floor(Math.random() * (b - a + 1)), PI = Math.PI, NB = n => String(n).replace(/\B(?=(\d{3})+(?!\d))/g, '\u00a0'), un = l => l[h(0, l.length - 1)];
const cyl = (r, l, n = 32, r2) => new THREE.CylinderGeometry(r2 === undefined ? r : r2, r, l, n), tour = (p, n = 32) => new THREE.LatheGeometry(p.map(q => new THREE.Vector2(...q)), n), aller = (m, S, x, y, z, bosse = .8, ms = 420) => { const a = m.position.clone(); return S.geste(ms, u => m.position.set(a.x + (x - a.x) * u, a.y + (y - a.y) * u + Math.sin(u * PI) * bosse, a.z + (z - a.z) * u)); };
function bruit(g, k, a) { const p = g.attributes.position, v = new THREE.Vector3(); for (let j = 0; j < p.count; j++) { v.fromBufferAttribute(p, j); const b = 1 + a * Math.sin(v.x * k + 1) + a * .8 * Math.cos(v.z * k * 1.2) + a * .6 * Math.sin(v.y * k * 1.5); p.setXYZ(j, v.x * b, v.y * b, v.z * b); } g.computeVertexNormals(); return g; }

// ---- les choses que l'on pèse : leur poids en grammes, leur pied à y = 0
export const CHOSES = {
  plume: { nom: 'la plume', g: 1, faire() { const G = new THREE.Group(), s = new THREE.Shape(); s.moveTo(0, 0); s.bezierCurveTo(.32, .25, .26, .8, 0, 1.1); s.bezierCurveTo(-.22, .8, -.26, .3, 0, 0); const f = piece(new THREE.ExtrudeGeometry(s, { depth: .02, bevelEnabled: true, bevelSize: .015, bevelThickness: .01, bevelSegments: 2 }), M.mat('#7fc4e8', .7)); f.rotation.x = -PI / 2 + .25; f.position.set(0, .05, .5); G.add(f); const t = piece(cyl(.014, 1.4, 8), M.mat('#fff6e0'), 0, .2, .02); t.rotation.x = -PI / 2 + .25; G.add(t); return G; } },
  ballon: { nom: 'le ballon', g: 3, faire() { const G = new THREE.Group(), m = M.mat('#e2543b', .22), b = piece(new THREE.SphereGeometry(.62, 32, 24), m, 0, .8, 0); b.scale.y = 1.1; G.add(b); G.add(piece(new THREE.ConeGeometry(.09, .14, 16), m, 0, .09, 0)); return G; } },
  cle: { nom: 'la clé', g: 30, faire() { const G = new THREE.Group(), o = M.laiton(), a = piece(new THREE.TorusGeometry(.17, .05, 10, 24), o, -.28, .06, 0); a.rotation.x = PI / 2; G.add(a); const t = piece(cyl(.045, .6, 12), o, .18, .06, 0); t.rotation.z = PI / 2; G.add(t); [.32, .44].forEach(x => G.add(piece(new THREE.BoxGeometry(.06, .05, .16), o, x, .06, .1))); return G; } },
  citron: { nom: 'le citron', g: 100, faire() { const G = new THREE.Group(), b = piece(new THREE.SphereGeometry(.26, 24, 18), M.mat('#f7d133', .5), 0, .24, 0); b.scale.set(1.3, .95, .95); G.add(b); [-1, 1].forEach(s => { const n = piece(new THREE.SphereGeometry(.07, 12, 8), b.material, s * .35, .24, 0); G.add(n); }); return G; } },
  pomme: { nom: 'la pomme', g: 150, faire() { const G = new THREE.Group(); G.add(piece(tour([[0, .06], [.16, .01], [.32, .14], [.37, .34], [.3, .54], [.14, .6], [0, .53]]), M.mat('#d8433f', .35))); const q = piece(cyl(.022, .2, 8), M.mat('#6b3f1f'), .02, .62, 0); q.rotation.z = -.2; G.add(q); const f = piece(new THREE.SphereGeometry(.12, 14, 8), M.mat('#5aa845'), .14, .68, 0); f.scale.set(1.2, .22, .6); f.rotation.z = .4; G.add(f); return G; } },
  poire: { nom: 'la poire', g: 170, faire() { const G = new THREE.Group(); G.add(piece(tour([[0, .03], [.18, .01], [.33, .16], [.34, .34], [.22, .56], [.15, .74], [.08, .84], [0, .84]]), M.mat('#b9cc4a', .45))); const q = piece(cyl(.02, .18, 8), M.mat('#6b3f1f'), 0, .9, 0); q.rotation.z = .25; G.add(q); return G; } },
  livre: { nom: 'le livre', g: 400, faire() { const G = new THREE.Group(), c = M.mat('#3f6fc4', .5); G.add(piece(pave(.82, .05, 1.05, .04, .015), c)); G.add(piece(new THREE.BoxGeometry(.74, .16, .98), M.mat('#fff3d8', .9), .02, .13, 0)); G.add(piece(pave(.82, .05, 1.05, .04, .015), c, 0, .21, 0)); G.add(piece(new THREE.BoxGeometry(.05, .25, 1.03), c, -.385, .13, 0)); G.add(plat(.5, .5, mot('★', '#ffd45c', 190), .03, .265, 0)); return G; } },
  pierre: { nom: 'la pierre', g: 500, faire() { const G = new THREE.Group(), m = piece(bruit(new THREE.IcosahedronGeometry(.36, 4), 7, .07), M.mat('#8792a3', .85), 0, .27, 0); m.scale.set(1.15, .78, 1); G.add(m); return G; } }
};
const chose = id => { const o = CHOSES[id].faire(); o.userData.g = 'o-' + id; o.userData.id = id; return o; };

// ================================================================ les deux mains
function mains(S) {
  const G = new THREE.Group(), ids = ['plume', 'ballon', 'citron', 'pomme', 'poire', 'livre', 'pierre'], peau = M.mat('#eab58c', .6), pris = [null, null], M2 = [], L = 8.2;
  G.add(piece(pave(L, .2, 1.7, .3, .06), M.bois('#a9672f', '#4c2510'), 0, 0, 1.75));
  [-1, 1].forEach((s, i) => { const m = new THREE.Group(); m.position.set(s * 1.55, 1.5, -.9); m.userData.g = 'main' + i;
    const p = piece(new THREE.SphereGeometry(.6, 28, 18), peau); p.scale.set(1.05, .3, .95); m.add(p); for (let f = 0; f < 4; f++) { const d = piece(new THREE.CapsuleGeometry(.12, .42, 6, 12), peau, -.42 + f * .28, .06, .66 + (f === 1 || f === 2 ? .08 : 0)); d.rotation.x = PI / 2 - .35; m.add(d); } const po = piece(new THREE.CapsuleGeometry(.13, .36, 6, 12), peau, -s * .72, .07, .1); po.rotation.set(PI / 2 - .3, 0, s * .7); m.add(po);
    const br = piece(new THREE.CapsuleGeometry(.27, .5, 8, 18), peau, 0, -.02, -.85); br.rotation.x = PI / 2; m.add(br); const ma = piece(cyl(.42, .9, 28, .38), M.mat(['#2f86d0', '#2f9e79'][i], .75), 0, -.02, -1.55); ma.rotation.x = PI / 2; m.add(ma); G.add(m); M2.push(m); });
  const objs = {}, maison = {}; ids.forEach((id, i) => { const o = chose(id); maison[id] = [(i - 3) * 1.12, .2, 1.8]; o.position.set(...maison[id]); G.add(o); objs[id] = o; });
  const poids = i => pris[i] ? CHOSES[pris[i]].g : 0;
  // la main ne sent pas les petites différences : en dessous d'un cinquième, elle reste à la même hauteur
  const penche = () => { const a = poids(0), b = poids(1), d = a - b; return Math.abs(d) < .2 * Math.max(a, b, 1) ? 0 : Math.sign(d); };
  const bouger = () => { const p = pris[0] && pris[1] ? penche() : pris[0] ? 1 : pris[1] ? -1 : 0, but = [1.5 - p * .55, 1.5 + p * .55]; M2.forEach((m, i) => { const a = m.position.y; S.geste(500, u => { m.position.y = a + (but[i] - a) * u; const o = pris[i] && objs[pris[i]]; if (o && !o.userData.vole) o.position.y = m.position.y + .18; }, { delai: 380, cle: 'main' + i }); }); };
  const prendre = (id, i) => { const o = objs[id], a = o.position.clone(), m = M2[i]; o.userData.vole = 1; S.geste(420, u => { o.position.set(a.x + (m.position.x - a.x) * u, a.y + (m.position.y + .18 - a.y) * u + Math.sin(u * PI) * .9, a.z + (-.85 - a.z) * u); if (u === 1) o.userData.vole = 0; }, { cle: id }); };
  const rendre = i => { const id = pris[i], o = objs[id], a = o.position.clone(), b = maison[id]; pris[i] = null; o.userData.vole = 0; S.geste(420, u => o.position.set(a.x + (b[0] - a.x) * u, a.y + (b[1] - a.y) * u + Math.sin(u * PI) * .9, a.z + (b[2] - a.z) * u), { cle: id }); };
  const o = { groupe: G, valeur: () => penche(), pris: () => pris, change() {},
    toucher(g) { if (g.startsWith('main')) { if (pris[+g[4]]) rendre(+g[4]); else return; } else { const id = g.slice(2), i = pris.indexOf(id); if (i >= 0) rendre(i); else { let l = pris.indexOf(null); if (l < 0) { rendre(1); l = 1; } pris[l] = id; prendre(id, l); } } bouger(); o.change(1); },
    zero() { [0, 1].forEach(i => { if (pris[i]) rendre(i); }); bouger(); o.change(); } };
  return o;
}
mains.vue = [0, .55]; mains.montrer = o => { ['o-ballon', 'o-pierre'].forEach(g => o.toucher(g)); };
mains.aide = () => 'Touche un objet pour le mettre dans une main. Touche-le encore pour le reposer.';
mains.defis = () => {
  const paire = un([['plume', 'pierre'], ['citron', 'livre'], ['plume', 'poire'], ['citron', 'pierre']]), a = l => o => l.every(x => o.pris().includes(x)) || 'Mets ' + CHOSES[l[0]].nom + ' dans une main et ' + CHOSES[l[1]].nom + ' dans l’autre.';
  return [{ dire: 'Compare ' + CHOSES[paire[0]].nom + ' et ' + CHOSES[paire[1]].nom + '. Quelle main descend ?', but: a(paire) }, { dire: 'Trouve un objet plus petit que le ballon, et pourtant plus lourd.', but: o => { const p = o.pris(), x = p.find(k => k && k !== 'ballon'); return p.includes('ballon') && x ? CHOSES[x].g > 3 || 'Celui-là est encore plus léger.' : 'Mets le ballon dans une main, et cherche pour l’autre.'; } },
    { dire: 'Trouve deux objets que tes mains croient pareils.', but: o => o.pris().includes(null) ? 'Il faut un objet dans chaque main.' : o.valeur() === 0 || 'Une main descend : on sent la différence.' }];
};

// ================================================================ la balance à plateaux
function plateaux(S, t) {
  const G = new THREE.Group(), or = M.laiton(), bois = M.bois('#7a4322', '#2c1206'); G.add(piece(pave(3, .3, 1.5, .2, .07), bois)); G.add(piece(tour([[.34, 0], [.3, .1], [.13, .22], [.09, .6], [.12, 1.2], [.07, 1.9], [.09, 3], [.16, 3.12], [0, 3.3]]), or, 0, .3, 0));
  const fleau = new THREE.Group(); fleau.position.set(0, 3.25, .02); G.add(fleau); const b = piece(cyl(.075, 4.5, 16, .075), or); b.rotation.z = PI / 2; fleau.add(b); fleau.add(piece(new THREE.SphereGeometry(.16, 20, 14), or)); const aig = piece(new THREE.ConeGeometry(.05, 1, 10), M.mat('#d8433f', .4), 0, -.55, .16); aig.rotation.z = PI; fleau.add(aig);
  const arc = piece(new THREE.TorusGeometry(1.02, .03, 8, 24, .6), or, 0, 3.25, .12); arc.rotation.z = -PI / 2 - .3; G.add(arc); G.add(piece(new THREE.BoxGeometry(.05, .2, .06), M.mat('#2f9e79'), 0, 2.2, .14));
  const plats = [-1, 1].map((s, i) => { const p = new THREE.Group(); p.userData.g = 'plat' + i; p.add(piece(tour([[0, .02], [.5, .03], [.86, .14], [.93, .24], [.9, .25], [.8, .17], [0, .08]], 40), or)); or.side = THREE.DoubleSide; for (let k = 0; k < 3; k++) { const a = k * 2 * PI / 3 + .5, A = new THREE.Vector3(Math.sin(a) * .9, .24, Math.cos(a) * .9), B = new THREE.Vector3(0, 1.95, 0), l = piece(cyl(.014, A.distanceTo(B), 6), M.mat('#6b4a2c')); l.position.copy(A).lerp(B, .5); l.quaternion.setFromUnitVectors(new THREE.Vector3(0, 1, 0), B.clone().sub(A).normalize()); p.add(l); } G.add(p); return p; });
  let ang = 0; const caler = () => { fleau.rotation.z = ang; [-1, 1].forEach((s, i) => { plats[i].position.set(s * 2.2 * Math.cos(ang), 3.25 + s * 2.2 * Math.sin(ang) - 1.95, .02); }); }; caler();
  // les poids : des cubes pour commencer, puis une boîte de poids marqués
  const petits = t < 1, V = petits ? [1, 1, 1, 1, 1, 1, 1, 1, 1] : [100, 100, 50, 20, 20, 10, 5, 2, 2, 1], poids = [], coul = ['#e2543b', '#2f86d0', '#f6b93b', '#2f9e79', '#8a5fc0'];
  const ray = v => petits ? .25 : .17 + Math.cbrt(v) * .056, large = V.reduce((s, v) => s + 2 * ray(v) + .16, 0);
  G.add(piece(pave(large + .3, .16, 1.25, .16, .05), bois, 0, 0, 2.15));
  let x0 = -large / 2 + .08; V.forEach((v, i) => { const r = ray(v), g = new THREE.Group(); if (petits) g.add(piece(pave(.5, .5, .5, .08, .04), M.mat(coul[i % 5], .45))); else { g.add(piece(tour([[0, 0], [r, .02], [r, r * 1.5], [r * .85, r * 1.62], [r * .3, r * 1.7], [r * .26, r * 1.95], [r * .42, r * 2.1], [r * .3, r * 2.35], [0, r * 2.4]]), or)); const e = toile(256, 128, (x, l, hh) => { x.fillStyle = '#3a220c'; x.font = '800 100px "Baloo 2", system-ui'; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText(v, l / 2, hh / 2 + 8, l - 10); }); e.peindre(); const f = piece(new THREE.CylinderGeometry(r * 1.015, r * 1.015, r * .9, 24, 1, true, -.75, 1.5), e.mat, 0, r * .8, 0); f.castShadow = false; g.add(f); }
    x0 += r; g.userData.g = 'p' + i; const o = { v, g, r, ou: 0, maison: [x0, .16, 2.15] }; x0 += r + .16; g.position.set(...o.maison); G.add(g); poids.push(o); });
  let x = null, masse = 0;
  const place = () => { const l = poids.filter(p => p.ou); return l.map((p, i) => petits ? [p, l.length === 1 ? 0 : (i % 2 - .5) * .52, l.length < 3 ? 0 : (Math.floor(i / 2) % 2 - .5) * .52, Math.floor(i / 4) * .5] : [p, l.length === 1 ? 0 : Math.cos(i * 2 * PI / l.length + .5) * .48, l.length === 1 ? 0 : Math.sin(i * 2 * PI / l.length + .5) * .48, 0]); };
  const suivre = () => { caler(); if (x) x.position.copy(plats[0].position).add(new THREE.Vector3(0, .1, 0)); place().forEach(([p, a, c, y]) => { if (!p.vole) p.g.position.set(plats[1].position.x + a, plats[1].position.y + .1 + y, plats[1].position.z + c); }); };
  const peser = () => { const d = (x ? masse : 0) - somme(), but = Math.max(-.24, Math.min(.24, d / Math.max(4, masse * .5) * .24)), a = ang; S.geste(750, u => { ang = a + (but - a) * u + Math.sin(u * PI * 3) * (1 - u) * .05; suivre(); }, { delai: 300, droit: 1, cle: 'fleau' }); };
  const somme = () => poids.reduce((s, p) => s + (p.ou ? p.v : 0), 0);
  const o = { groupe: G, valeur: somme, masse: () => masse, change() {}, poids: () => poids.map((p, i) => [p.v, p.ou, i]),
    charger(id, m) { if (x) G.remove(x); x = chose(id); x.userData.g = ''; masse = m; G.add(x); suivre(); peser(); },
    toucher(g) { if (g[0] !== 'p' || g.startsWith('plat')) return; const p = poids[+g.slice(1)]; p.ou = p.ou ? 0 : 1; p.vole = 1; const f = p.ou ? place().find(q => q[0] === p) : null, c = f ? [plats[1].position.x + f[1], plats[1].position.y + .1 + f[3], plats[1].position.z + f[2]] : p.maison; aller(p.g, S, ...c, 1, 300).then(() => { p.vole = 0; if (p.ou) suivre(); S.demander(); }); peser(); o.change(1); },
    zero() { poids.forEach(p => { p.ou = 0; p.vole = 0; aller(p.g, S, ...p.maison, .3, 250); }); peser(); o.change(); } };
  return o;
}
plateaux.vue = [0, .42]; plateaux.montrer = o => { o.charger('pomme', 150); o.toucher('p0'); o.toucher('p2'); };
plateaux.aide = t => t < 1 ? 'Touche les cubes pour les poser. Il faut que la barre soit bien droite.' : 'Touche les poids pour les poser ou les reprendre. Commence par le plus gros.';
plateaux.defis = t => {
  const d = (id, m, dire) => ({ dire, debut: o => o.charger(id, m), but: o => o.valeur() === m || (o.valeur() < m ? CHOSES[id].nom.replace(/^l/, 'L') + ' est encore plus lourd' + (/^la/.test(CHOSES[id].nom) ? 'e' : '') + '. Ajoute.' : 'C’est trop lourd de l’autre côté. Enlève.') });
  if (t < 1) { const a = h(2, 4), b = h(5, 8); return [d('citron', a, 'Pose des cubes jusqu’à ce que ce soit pareil des deux côtés.'), d('pomme', b, 'Et la pomme ? Combien de cubes ?'), { garde: 1, q: ['Combien de cubes pèse la pomme ?', '' + b, '' + (b - 1), '' + (b + 2), 'Compte les cubes posés sur le plateau.'] }]; }
  const a = un([120, 130, 150, 170]), b = t < 2 ? un([75, 85, 95]) : h(151, 289), c = b + (b % 2 ? 2 : 4);
  return [d('pomme', a, 'Équilibre la pomme avec les poids.'), d('citron', b, 'Trouve le poids du citron.'), { garde: 1, q: ['Combien pèse-t-il ?', b + ' g', c + ' g', (b - 10) + ' g', 'Additionne les poids qui sont sur le plateau.'] }];
};

// ================================================================ la balance à ressort
function ressort(S) {
  const G = new THREE.Group(), fer = M.acier(), or = M.laiton(), ids = ['cle', 'citron', 'pomme', 'poire', 'livre', 'pierre'], pris = [], objs = {}, maison = {}; let lune = 0, long = 0;
  G.add(piece(pave(7.4, .22, 2.2, .3, .06), M.bois('#a9672f', '#4c2510'), 0, 0, .7)); G.add(piece(cyl(.12, 6.3, 20), M.bois('#7a4322', '#2c1206'), -1.9, 3.3, -.4)); const p = piece(cyl(.1, 2.3, 20), M.bois('#7a4322', '#2c1206'), -.9, 6.3, -.4); p.rotation.z = PI / 2; G.add(p);
  G.add(piece(new THREE.TorusGeometry(.13, .03, 8, 20), fer, 0, 6.1, -.4));
  // la règle : 0 à 1 000 grammes sur 2 unités
  const R = toile(300, 1000, (x, l, hh) => { x.fillStyle = '#fff6dc'; x.fillRect(0, 0, l, hh); x.fillStyle = '#2a1c12'; x.textBaseline = 'middle'; x.textAlign = 'right'; for (let i = 0; i <= 20; i++) { const y = 50 + i * 45; x.fillRect(l - (i % 2 ? 55 : 95), y - 3, 90, 6); if (i % 2 === 0) { x.font = '800 62px "Baloo 2", system-ui'; x.fillText(i * 50, l - 108, y + 4, 180); } } }); R.peindre(); const pl = piece(pave(.98, 2.66, .12, .08, .03), or, 1.72, 2.94, -.42); G.add(pl); const rg = piece(new THREE.PlaneGeometry(.82, 2.5), R.mat, 1.72, 4.27, -.34); rg.castShadow = false; G.add(rg);
  const Y0 = 4.27 + 1.25 - .125, PASG = 2.5 * .9 / 1000; let res = null; const matR = M.acier(), suite = new THREE.Group(); G.add(suite);
  const index = piece(cyl(.2, .1, 24), M.mat('#d8433f', .4)), fl = piece(new THREE.ConeGeometry(.07, 1.05, 12), index.material, .7, 0, .08); fl.rotation.z = -PI / 2; index.add(fl); suite.add(index); suite.add(piece(cyl(.025, .7, 8), fer, 0, -.38, 0)); const plateau = piece(tour([[0, 0], [.75, .02], [.95, .12], [.92, .15], [.72, .07], [0, .05]], 36), or, 0, -1.55, 0); or.side = THREE.DoubleSide; suite.add(plateau); for (let k = 0; k < 3; k++) { const a = k * 2 * PI / 3, A = new THREE.Vector3(Math.sin(a) * .9, -1.42, Math.cos(a) * .9), B = new THREE.Vector3(0, -.7, 0), l = piece(cyl(.014, A.distanceTo(B), 6), fer); l.position.copy(A).lerp(B, .5); l.quaternion.setFromUnitVectors(new THREE.Vector3(0, 1, 0), B.clone().sub(A).normalize()); suite.add(l); }
  const helice = bas => { const pts = [], n = 150; for (let i = 0; i <= n; i++) { const u = i / n; pts.push(new THREE.Vector3(Math.sin(u * PI * 18) * .17, 5.98 + (bas - 5.98) * u, -.4 + Math.cos(u * PI * 18) * .17)); } const g = new THREE.TubeGeometry(new THREE.CatmullRomCurve3(pts), 260, .028, 6); if (res) { res.geometry.dispose(); res.geometry = g; } else { res = piece(g, matR); G.add(res); } };
  const caler = () => { const y = Y0 - long * PASG; suite.position.set(0, y, -.4); helice(y); pris.forEach((id, i) => { const o = objs[id]; if (!o.userData.vole) o.position.set(...dans(i)); }); }, dans = i => { const n = pris.length, y = Y0 - long * PASG - 1.48; return n === 1 ? [0, y, -.4] : [Math.cos(i * 2 * PI / n + .4) * .42, y, -.4 + Math.sin(i * 2 * PI / n + .4) * .42]; };
  ids.forEach((id, i) => { const o = chose(id); maison[id] = [(i - 2.5) * 1.15, .22, 1.2]; o.position.set(...maison[id]); G.add(o); objs[id] = o; }); caler();
  const total = () => pris.reduce((s, id) => s + CHOSES[id].g, 0), tirer = () => { const a = long, but = Math.min(1050, total() / (lune ? 6 : 1)); S.geste(900, u => { long = a + (but - a) * u + Math.sin(u * PI * 5) * (1 - u) * 40 * (but !== a); caler(); }, { delai: 320, droit: 1, cle: 'ressort' }); };
  const o = { groupe: G, valeur: total, lune: () => lune, change() {}, toucher(g) { if (!g.startsWith('o-')) return; const id = g.slice(2), i = pris.indexOf(id), b = objs[id]; b.userData.vole = 1; if (i >= 0) { pris.splice(i, 1); aller(b, S, ...maison[id]).then(() => { b.userData.vole = 0; }); } else { pris.push(id); aller(b, S, ...dans(pris.length - 1), .6, 320).then(() => { b.userData.vole = 0; caler(); S.demander(); }); } tirer(); o.change(1); },
    actions: () => [[lune ? '🌍 Revenir sur la Terre' : '🌙 Et sur la Lune ?', () => { lune = 1 - lune; tirer(); o.change(1); }]], zero() { lune = 0; pris.splice(0).forEach(id => aller(objs[id], S, ...maison[id])); tirer(); o.change(); } };
  return o;
}
ressort.vue = [0, .22]; ressort.montrer = o => { ['o-pomme', 'o-livre'].forEach(g => o.toucher(g)); };
ressort.aide = () => 'Touche un objet pour le poser dans le plateau. Le repère rouge montre combien il pèse.';
ressort.defis = t => {
  const tot = n => o => o.lune() ? 'Reviens sur la Terre d’abord.' : o.valeur() === n || (o.valeur() < n ? 'Le repère montre moins de ' + n + '. Ajoute.' : 'Le repère montre plus de ' + n + '. Enlève.'), seul = id => o => o.valeur() === CHOSES[id].g || 'Pose seulement ' + CHOSES[id].nom + '.';
  if (t < 1) return [{ dire: 'Pose le citron dans le plateau. Le ressort s’allonge !', but: seul('citron') }, { dire: 'Maintenant, pose seulement le livre. Où va le repère rouge ?', but: seul('livre') }, { garde: 1, q: ['Quel nombre montre le repère ?', '400', '100', '900', 'Regarde le nombre à côté du repère rouge.'] }];
  const l = t < 2 ? [['citron', 'livre'], ['pierre', 'citron']] : [['pierre', 'livre'], ['citron', 'pierre', 'pomme'], ['poire', 'cle', 'pierre'], ['cle', 'poire', 'livre']], c = un(l).reduce((s, x) => s + CHOSES[x].g, 0);
  return [{ dire: 'Pose la pomme. Combien montre le repère ?', but: seul('pomme') }, { dire: 'Choisis des objets pour arriver à ' + c + ' grammes.', but: tot(c) }, { dire: 'Garde-les, et essaie sur la Lune.', garde: 1, but: o => (o.lune() && o.valeur() > 0) || 'Touche le bouton de la Lune.' }];
};

// ================================================================ la balance électronique : la tare
function electronique(S) {
  const G = new THREE.Group(), blanc = M.mat('#f4f6fa', .3), ids = ['pomme', 'citron', 'poire']; let brut = 0, tare = 0, bol = 0, farine = 0; const pris = [], objs = {}, maison = {};
  G.add(piece(pave(3.6, .5, 3.5, .4, .1), blanc)); G.add(piece(cyl(1.42, .1, 56), M.acier(), 0, .55, -.35)); const e = toile(640, 200, (x, l, hh, v) => { x.fillStyle = '#14202f'; x.fillRect(0, 0, l, hh); x.fillStyle = '#8ff0c8'; x.font = '800 150px "Baloo 2", system-ui'; x.textAlign = 'right'; x.textBaseline = 'middle'; x.fillText(NB(v).replace('-', '−') + ' g', l - 30, hh / 2 + 12, l - 50); }, true);
  const pan = new THREE.Group(); pan.position.set(-.45, .52, 1.42); pan.add(plat(1.7, .52, e.mat, 0, .004, 0)); G.add(pan); const tr = new THREE.Group(); tr.position.set(1.05, .48, 1.42); tr.userData.g = 'tare'; tr.add(piece(pave(.95, .14, .52, .14, .05), M.mat('#f6b93b', .4))); const tm = toile(400, 200, (x, l, hh) => { x.fillStyle = '#1d2340'; x.font = '800 120px "Baloo 2", system-ui'; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText('TARE', l / 2, hh / 2 + 10); }); tm.peindre(); tr.add(plat(.85, .44, tm.mat, 0, .146, 0)); G.add(tr);
  // le bol, et la farine qui monte dedans
  const B = new THREE.Group(), mb = M.mat('#4f8fe0', .3); mb.side = THREE.DoubleSide; B.add(piece(tour([[0, .02], [.4, .02], [.5, .1], [.9, .42], [1.05, .86], [1, .88], [.84, .46], [.46, .16], [0, .13]], 48), mb)); B.userData.g = 'bol'; const fa = piece(new THREE.SphereGeometry(1, 32, 12, 0, 2 * PI, 0, PI / 2), M.mat('#fffaf0', .95), 0, .14, 0); fa.visible = false; B.add(fa); G.add(B); const MB = [-3.05, 0, .3]; B.position.set(...MB);
  // le sac de farine
  const sac = new THREE.Group(); sac.add(piece(pave(1.1, 1.6, .8, .16, .1), M.mat('#f2e3c4', .85))); sac.add(piece(pave(1.02, .2, .3, .1, .05), M.mat('#e2cfa6', .85), 0, 1.58, 0)); const sm = toile(512, 512, (x, l, hh) => { x.textAlign = 'center'; x.textBaseline = 'middle'; x.font = '200px system-ui'; x.fillText('🌾', l / 2, 170); x.fillStyle = '#7a4a20'; x.font = '800 96px "Baloo 2", system-ui'; x.fillText('Farine', l / 2, 340); x.font = '800 80px "Baloo 2", system-ui'; x.fillText('+ 50 g', l / 2, 440); }); sm.peindre(); const se = piece(new THREE.PlaneGeometry(.95, .95), sm.mat, 0, .82, .42); se.castShadow = false; sac.add(se); sac.position.set(3, 0, -.2); sac.userData.g = 'farine'; G.add(sac);
  const net = () => brut - tare, compter = () => { brut = (bol ? 230 : 0) + farine + pris.reduce((s, id) => s + CHOSES[id].g, 0); const a = vu, b = net(); S.geste(350, u => { vu = Math.round(a + (b - a) * u); e.peindre(vu); }, { delai: 250, cle: 'ecran' }); }; let vu = 0; e.peindre(0);
  ids.forEach((id, i) => { const o = chose(id); maison[id] = [(i - 1) * 1.1, 0, 2.75]; o.position.set(...maison[id]); G.add(o); objs[id] = o; });
  const place = () => { const y = bol ? .85 + (farine ? .15 : 0) : .65; pris.forEach((id, i) => { const n = pris.length; aller(objs[id], S, n === 1 ? 0 : Math.cos(i * 2 * PI / n) * .42, y, -.35 + (n === 1 ? 0 : Math.sin(i * 2 * PI / n) * .42), .6, 320); }); }, verser = () => { fa.visible = farine > 0; const k = Math.cbrt(farine / 500); fa.scale.set(Math.min(.86, .45 + .4 * k), .1 + .42 * k, Math.min(.86, .45 + .4 * k)); };
  const o = { groupe: G, valeur: net, bol: () => bol, tare: () => tare, farine: () => farine, change() {},
    toucher(g) { if (g === 'tare') { tare = brut; S.geste(150, u => { tr.position.y = .48 - Math.sin(u * PI) * .08; }); } else if (g === 'bol') { bol = 1 - bol; if (!bol) { farine = 0; verser(); } aller(B, S, ...(bol ? [0, .65, -.35] : MB), 1); place(); } else if (g === 'farine') { if (!bol) { o.change(1, 'Pose d’abord le bol sous la farine.'); return; } if (farine >= 1000) return; farine += 50; S.geste(420, u => { sac.rotation.z = Math.sin(u * PI) * .5; sac.position.y = Math.sin(u * PI) * .5; }); verser(); place(); } else if (g.startsWith('o-')) { const id = g.slice(2), i = pris.indexOf(id); if (i >= 0) { pris.splice(i, 1); aller(objs[id], S, ...maison[id]); } else pris.push(id); place(); } compter(); o.change(1); },
    zero() { tare = farine = 0; if (bol) { bol = 0; aller(B, S, ...MB, .5); } verser(); pris.splice(0).forEach(id => aller(objs[id], S, ...maison[id], .4)); compter(); o.change(); } };
  return o;
}
electronique.vue = [0, .72]; electronique.montrer = o => { ['bol', 'tare', 'farine', 'farine', 'farine', 'farine'].forEach(g => o.toucher(g)); };
electronique.aide = () => 'Touche ce que tu veux poser. La touche jaune, TARE, remet l’écran à 0.';
electronique.defis = t => {
  const f = t < 1 ? 100 : t < 2 ? h(3, 5) * 50 : h(6, 11) * 50;
  return [{ dire: 'Pose le bol sur la balance.', but: o => !!o.bol() || 'Touche le bol bleu.' }, { dire: 'Fais oublier le bol à la balance : l’écran doit montrer 0.', garde: 1, but: o => (o.bol() && o.valeur() === 0) || 'Touche TARE, avec le bol posé.' }, { dire: 'Verse ' + f + ' grammes de farine.' + (t < 1 ? ' Une fois, c’est 50.' : ''), garde: 1, but: o => (o.farine() === f && o.valeur() === f) || (o.farine() > f ? 'Il y a trop de farine. Touche ↺ pour recommencer.' : o.valeur() !== o.farine() ? 'Seulement la farine, sans le bol. Touche ↺ pour recommencer.' : 'L’écran montre ' + o.valeur() + '. Encore !') }];
};
export default { mains, plateaux, ressort, electronique };
