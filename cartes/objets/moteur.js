// La lignée « Faire tourner la roue » : la vapeur, l'essence, le diesel, et l'autre branche, l'électrique (l'auteur, 27/12/2026). Même contrat que calculer.js.
// Le dessin est coupé en deux pour voir dedans. Le piston descend puis remonte : un tour de roue, c'est deux demi-tours. La roue se tourne aussi au doigt.
import { THREE, M, piece, pave, toile, plat } from './scene.js?v=12';
const h = (a, b) => a + Math.floor(Math.random() * (b - a + 1)), PI = Math.PI, un = l => l[h(0, l.length - 1)], cyl = (r, l, n = 36, r2) => new THREE.CylinderGeometry(r2 === undefined ? r : r2, r, l, n), s = n => n > 1 ? 's' : '', mm = (a, b, u) => a + (b - a) * u;
const tuyau = (pts, r, mat, g) => piece(new THREE.TubeGeometry(new THREE.CatmullRomCurve3(pts.map(p => new THREE.Vector3(...p)), false, 'catmullrom', .2), 40, r, 14), mat, 0, 0, 0, g);
const verre = (c, o) => new THREE.MeshStandardMaterial({ color: c, transparent: true, opacity: o, roughness: .15, depthWrite: false });
const vide = m => { m.raycast = () => {}; return m; };   // ce que le doigt traverse : le gaz, la fumée, le repère, les pieds
function jante(R) {   // une roue de voiture ancienne : un pneu, des rayons, un moyeu
  const g = new THREE.Group(), p = M.mat('#2f3447', .8), b = M.bois('#d5503e', '#8e2a20'); g.add(piece(new THREE.TorusGeometry(R, .17, 18, 64), p)); g.add(piece(new THREE.TorusGeometry(R - .2, .08, 12, 64), b));
  for (let i = 0; i < 6; i++) { const r = piece(cyl(.07, 2 * R - .4, 12), b); r.rotation.z = i * PI / 6; g.add(r); } const m = piece(cyl(.3, .3, 30), M.laiton()); m.rotation.x = PI / 2; g.add(m);
  const zone = new THREE.Mesh(new THREE.CircleGeometry(R + .17, 40), new THREE.MeshBasicMaterial({ transparent: true, opacity: 0, depthWrite: false })); g.add(zone); return g;
}
// le bloc commun aux trois moteurs à piston
const CY = 1.95, RM = .8, BI = 2, BAS = 3.5;   // l'axe, la manivelle, la bielle, le dessus du piston tout en bas
function bloc(S, tete, culasse = '#6e7a92') {
  const G = new THREE.Group(), fer = M.mat('#7d8aa3', .45), ac = M.acier(), or = M.laiton(); G.add(piece(pave(3.4, .26, 2.6, .2, .05), M.bois('#8a5a34', '#3c2010'))); [-1, 1].forEach(k => { const m = piece(pave(.24, 1.75, .5, .08, .03), fer, k * .42, .22, -.62); m.rotation.z = k * -.16; G.add(vide(m)); });
  const R = new THREE.Group(); R.position.set(0, CY, 0); R.userData.g = 'roue'; const j = jante(1.42); j.position.z = -1.42; R.add(j); const axe = piece(cyl(.13, 1.7, 20), ac, 0, 0, -.7); axe.rotation.x = PI / 2; R.add(axe);
  const bras = piece(pave(.4, .16, 1.25, .2, .03), M.mat('#f0b33c', .4)); bras.rotation.x = PI / 2; bras.position.set(0, RM / 2, -.02); R.add(bras); const mane = piece(cyl(.13, .42, 20), ac, 0, RM, .2); mane.rotation.x = PI / 2; R.add(mane); G.add(R);
  const bielle = new THREE.Group(), tb = piece(pave(.2, .12, BI, .08, .03), ac); tb.rotation.x = PI / 2; tb.position.set(0, BI / 2, -.06); bielle.add(tb); [0, BI].forEach(y => { const a = piece(new THREE.TorusGeometry(.17, .07, 12, 28), or, 0, y, 0); bielle.add(a); }); bielle.position.z = .28; G.add(bielle);
  const P = new THREE.Group(); P.userData.g = 'piston'; P.add(piece(cyl(.9, .62), M.mat('#dfe5ee', .3))); [.2, .06].forEach(y => { const a = piece(new THREE.TorusGeometry(.9, .025, 8, 48), M.mat('#4a546b', .5), 0, y, 0); a.rotation.x = PI / 2; P.add(a); }); G.add(P);
  const haut = tete - 2.85, mur = piece(new THREE.CylinderGeometry(1.06, 1.06, haut, 40, 1, true, PI / 2, PI), new THREE.MeshStandardMaterial({ color: '#9aa6bd', roughness: .5, side: THREE.DoubleSide }), 0, 2.85 + haut / 2, 0); G.add(mur); [-1, 1].forEach(k => G.add(piece(new THREE.BoxGeometry(.2, haut, .16), fer, k * 1.05, 2.85 + haut / 2, .02)));
  for (let i = 0; i < 4; i++) { const a = piece(new THREE.TorusGeometry(1.12, .05, 8, 40, PI), fer, 0, 3.15 + i * (haut - .5) / 3, 0); a.rotation.x = -PI / 2; G.add(a); }
  G.add(piece(new THREE.CylinderGeometry(1.2, 1.2, .3, 44, 1, false, PI / 2, PI), M.mat(culasse, .45), 0, tete + .15, 0));
  G.add(piece(pave(2.4, .3, .3, .05, .03), M.mat(culasse, .45), 0, tete, .02));
  // le gaz : une couleur, et des grains qui s'agitent d'autant plus qu'il est chaud
  const gaz = new THREE.Mesh(cyl(.88, 1), verre('#8fd3ff', .3)); G.add(vide(gaz)); const grains = [], gg = new THREE.SphereGeometry(.055, 10, 8), gm = new THREE.MeshBasicMaterial({ color: '#3f8fd0' }); for (let i = 0; i < 34; i++) { const m = new THREE.Mesh(gg, gm), a = Math.random() * 2 * PI, r = Math.sqrt(Math.random()) * .8; m.userData.p = [Math.cos(a) * r, .06 + Math.random() * .88, Math.sin(a) * r, Math.random() * 9]; G.add(vide(m)); grains.push(m); }
  const feu = new THREE.Mesh(new THREE.SphereGeometry(.8, 24, 16), new THREE.MeshBasicMaterial({ color: '#ffb52e', transparent: true, opacity: 0, depthWrite: false })); feu.position.y = tete - .35; G.add(vide(feu)); const eclat = new THREE.PointLight('#ff9a2e', 0, 6); eclat.position.set(0, tete - .4, .8); G.add(eclat);
  const e = { angle: 0, main: 0, plein: 0, chaud: .3, occ: false };
  const placer = () => { const t = e.angle + e.main, x = RM * Math.sin(t), y = CY + RM * Math.cos(t), w = y + Math.sqrt(BI * BI - x * x); R.rotation.z = -t; bielle.position.x = x; bielle.position.y = y; bielle.rotation.z = Math.atan2(x, w - y); P.position.y = w - .31 + .35; const bas = w + .35, ht = Math.max(.02, tete - bas); e.bas = bas; e.ht = ht; gaz.scale.y = ht; gaz.position.y = bas + ht / 2; grainer(0); };
  const grainer = t => grains.forEach((m, i) => { const [x, y, z, k] = m.userData.p, a = e.chaud * .1; m.visible = i < e.plein * grains.length; m.position.set(x + Math.sin(t / 90 + k) * a, e.bas + y * e.ht + Math.sin(t / 70 + k * 2) * Math.min(a, e.ht * .1), z + Math.cos(t / 80 + k) * a); });
  // un gaz : quelle couleur, combien, quelle chaleur
  e.gaz = (c, plein, chaud) => { if (c) { gaz.material.color.set(c); gm.color.set(c).multiplyScalar(.72); } e.plein = plein; e.chaud = chaud; gaz.material.opacity = plein ? .2 + plein * .22 : 0; grainer(0); };
  e.boum = () => S.geste(700, u => { const v = Math.sin(Math.min(1, u * 1.15) * PI); feu.material.opacity = Math.max(0, v) * .85; feu.scale.set(1, Math.min(1, .35 + e.ht * .5), 1); eclat.intensity = Math.max(0, v) * 30; if (u === 1) { feu.material.opacity = 0; eclat.intensity = 0; } }, { droit: 1 });
  // aller à un angle ; ce que la main a tourné se rattrape en route
  e.aller = async (b, ms, f) => { e.occ = true; const a = e.angle, m = e.main; await S.geste(ms, u => { e.angle = mm(a, b, u); e.main = m * (1 - Math.min(1, u * 2)); placer(); if (f) f(u); }); e.occ = false; };
  e.tourner = (g, n) => { if (g !== 'roue') return false; if (n && !e.occ) { const a = e.main; e.but = (e.but === undefined ? a : e.but) + n * PI / 5; const b = e.but; S.geste(120, u => { if (!e.occ) { e.main = mm(a, b, u); placer(); } }, { cle: 'main' }).then(() => { e.but = undefined; }); } return true; };
  e.remettre = () => { e.main = 0; e.but = undefined; e.angle = e.depart || 0; placer(); }; placer();
  return Object.assign(e, { G, fer, ac, or, grainer, placer });
}
// une soupape : une tige et son clapet, qui descend pour ouvrir
function soupape(G, x, y, c, g) { const o = new THREE.Group(); o.position.set(x, y, .2); o.userData.g = g; const m = M.mat(c, .4); o.add(piece(cyl(.06, .75, 14), M.acier(), 0, .33, 0)); o.add(piece(cyl(.27, .07, 28, .2), m, 0, -.03, 0)); o.add(piece(new THREE.SphereGeometry(.21, 22, 16), m, 0, .78, 0)); G.add(o); return o; }
const bouger = (S, m, y, ms) => S.geste(ms, u => { m.position.y = y - Math.sin(Math.min(1, u) * PI) * .16; });
// la fumée ou la vapeur qui s'en va
function bouffees(S, G, c, x, y, dx, dy) { const l = [0, 1, 2, 3, 4].map(i => { const m = new THREE.Mesh(new THREE.SphereGeometry(.2, 14, 10), new THREE.MeshStandardMaterial({ color: c, transparent: true, opacity: 0, roughness: 1, depthWrite: false })); m.position.set(x, y, 0); m.visible = false; G.add(vide(m)); return m; }); return () => l.forEach((m, i) => S.geste(900, u => { m.visible = u < 1; m.position.set(x + dx * u, y + dy * u + Math.sin(i * 2) * .15 * u, .1); m.scale.setScalar(.5 + u * 1.3); m.material.opacity = Math.sin(u * PI) * .7; }, { delai: i * 90, droit: 1 })); }

// ================================================================ la machine à vapeur
function vapeur(S) {
  const e = bloc(S, 5.24), G = e.G, cu = M.laiton('#c9743c'); let feu = 0, n = 0;   // feu : les poussées qui restent ; n : les demi-tours
  const X = -3.15; G.add(piece(pave(2.1, .26, 2.2, .2, .05), M.bois('#8a5a34', '#3c2010'), X, 0, 0)); G.add(piece(pave(1.75, 1.5, 1.6, .1, .04), M.mat('#a4523d', .85), X, .24, 0));
  for (let i = 0; i < 4; i++) G.add(piece(new THREE.BoxGeometry(1.77, .03, 1.62), M.mat('#7e3a2a', .9), X, .55 + i * .32, 0));
  const four = piece(pave(.95, .75, .06, .2, .02), new THREE.MeshStandardMaterial({ color: '#1c1512', emissive: '#ff6a1c', emissiveIntensity: 0 }), X, .42, .8); G.add(four); const cuve = piece(cyl(.82, 1.9), cu, X, 2.68, 0); G.add(cuve); G.add(piece(new THREE.SphereGeometry(.82, 36, 18, 0, 2 * PI, 0, PI / 2), cu, X, 3.63, 0)); [1.95, 3.4].forEach(y => { const a = piece(new THREE.TorusGeometry(.83, .05, 10, 44), e.or, X, y, 0); a.rotation.x = PI / 2; G.add(a); });
  const tas = new THREE.Group(); tas.position.set(X + .1, .25, 1.55); tas.userData.g = 'charbon'; const ch = M.mat('#2a2d38', .5); [[0, .22, 0, .32], [-.4, .17, .08, .25], [.42, .18, .05, .27], [.12, .14, .32, .22], [-.2, .5, .02, .22], [.22, .5, .06, .2]].forEach(([x, y, z, r]) => tas.add(piece(new THREE.DodecahedronGeometry(r), ch, x, y, z))); G.add(tas);
  G.add(tuyau([[X, 4.3, 0], [X, 5.5, 0], [X + .5, 5.95, 0], [-.7, 5.95, 0], [-.25, 5.8, 0], [-.25, 5.3, 0]], .13, cu)); const va = new THREE.Group(); va.position.set(-1.6, 5.95, .36); va.userData.g = 'vanne'; va.add(piece(new THREE.TorusGeometry(.38, .09, 14, 36), M.mat('#e0483e', .35))); [0, 1, 2].forEach(i => { const r = piece(cyl(.045, .74, 10), M.mat('#e0483e', .35)); r.rotation.z = i * PI / 3; va.add(r); }); const ec = piece(cyl(.1, .4, 14), e.or); ec.rotation.x = PI / 2; ec.position.z = -.16; va.add(ec); G.add(va);
  const nuage = bouffees(S, G, '#ffffff', .5, 5.7, .9, 1.3); G.add(piece(cyl(.13, .5, 20), cu, .5, 5.55, 0));
  const eq = toile(500, 170, (x, l, hh) => { x.fillStyle = '#fff3d0'; x.font = '800 104px "Baloo 2", system-ui'; x.textAlign = 'center'; x.textBaseline = 'middle'; const t = Math.floor(n / 2); x.fillText(t + ' tour' + s(t), l / 2, hh / 2 + 8); }), et = plat(1.3, .44, eq.mat, 0, .275, .95); G.add(et);
  const braise = () => { four.material.emissiveIntensity = feu ? .5 + Math.min(4, feu) * .3 : 0; eq.peindre(); S.demander(); }; e.gaz('#ffffff', 0, .5); braise();
  const pousser = () => { if (e.occ) return; if (n % 2 === 0) { if (!feu) return o.change(1, n ? 'Le feu est éteint : plus de vapeur. Remets du charbon !' : 'Pas de feu, pas de vapeur. Mets du charbon !'); feu--; e.gaz('#e6f0f7', 1, 1); } else nuage();
    const fin = n % 2; n++; S.geste(600, u => { va.rotation.z = (fin ? 1 - u : u) * PI / 2; }); e.aller(n * PI, 650, fin ? u => { e.gaz('', 1 - u, .6); } : null); braise(); o.change(1); };
  const o = { groupe: G, valeur: () => Math.floor(n / 2), feu: () => feu, change() {}, temps(t) { e.grainer(t); if (feu) four.material.emissiveIntensity = .5 + Math.min(4, feu) * .3 + Math.sin(t / 130) * .15; }, tourner: e.tourner,
    toucher(g) { if (g === 'charbon') { if (feu > 8) return o.change(1, 'Le feu est déjà bien chaud.'); feu += 2; S.geste(400, u => { tas.position.y = .25 + Math.sin(u * PI) * .2; }); braise(); o.change(1); } if (g === 'vanne' || g === 'piston') pousser(); if (g === 'roue') o.change(1, 'Fais-la tourner avec ton doigt : le piston suit.'); },
    zero() { feu = n = 0; va.rotation.z = 0; e.remettre(); e.gaz('#ffffff', 0, .5); braise(); o.change(); } };
  return o;
}
vapeur.vue = [.16, .2]; vapeur.montrer = o => { o.toucher('charbon'); o.toucher('vanne'); };
vapeur.aide = () => 'Touche le tas de charbon pour chauffer l’eau. Touche la roue rouge : la vapeur pousse le piston. Touche-la encore : la vapeur s’en va.';
vapeur.defis = t => {
  const a = t < 1 ? 1 : h(2, 3), b = a + (t < 1 ? 1 : h(2, 3)), N = 2 * h(3, 5 + t), v = x => o => o.valeur() >= x || 'La roue a fait ' + o.valeur() + ' tour' + s(o.valeur()) + '. Un tour : la vapeur entre, puis elle sort.';
  return [{ dire: 'Fais chauffer l’eau : mets du charbon.', but: o => o.feu() > 0 || o.valeur() > 0 || 'Le feu est éteint. Touche le charbon.' }, { dire: 'Fais faire ' + a + ' tour' + s(a) + ' à la roue.', garde: 1, but: v(a) },
    t < 1 ? { dire: 'Continue jusqu’à ' + b + ' tours.', garde: 1, but: v(b) } : { q: ['Une pelletée de charbon donne 2 tours. Combien de pelletées pour ' + N + ' tours ?', String(N / 2), String(N), String(N / 2 + 2), 'Compte de 2 en 2 jusqu’à ' + N + '.'] }];
};

// ================================================================ le moteur à essence : quatre temps
const TEMPS = [['entree', 'Le cylindre est vide. Touche la boule bleue : l’air et l’essence entrent.'], ['piston', 'Le mélange est entré. Touche le piston : il va le serrer.'], ['bougie', 'C’est bien serré. Touche la bougie : une étincelle !'], ['sortie', 'Ça a brûlé. Touche la boule rouge : la fumée sort.']];
function essence(S, t) {
  const e = bloc(S, 5.27, '#5d7fa8'), G = e.G; let n = 0, boums = 0;
  G.add(tuyau([[-2.5, 5.5, -.2], [-1.6, 5.5, -.2], [-.75, 5.45, -.1], [-.5, 5.3, 0]], .2, M.mat('#5aa9e6', .45))); G.add(tuyau([[.5, 5.3, 0], [.75, 5.45, -.1], [1.6, 5.4, -.2], [2.2, 4.7, -.2], [2.8, 4.5, -.2]], .2, M.mat('#8a5148', .6)));
  const se = soupape(G, -.52, 5.36, '#2f86dd', 'entree'), so = soupape(G, .52, 5.36, '#e0483e', 'sortie'), bo = new THREE.Group(); bo.position.set(0, 5.4, .32); bo.userData.g = 'bougie'; bo.add(piece(cyl(.09, .5, 16), M.acier(), 0, 0, 0)); bo.add(piece(cyl(.17, .2, 6), e.or, 0, .32, 0)); bo.add(piece(cyl(.13, .55, 20, .1), M.mat('#ffffff', .25), 0, .68, 0)); bo.add(piece(new THREE.SphereGeometry(.13, 18, 12), e.ac, 0, 1.02, 0)); G.add(bo);
  const etin = new THREE.Mesh(new THREE.IcosahedronGeometry(.16), new THREE.MeshBasicMaterial({ color: '#fff27a' })); etin.position.set(0, 5.12, .32); etin.visible = false; G.add(vide(etin));
  const guide = new THREE.Mesh(new THREE.TorusGeometry(.36, .05, 12, 36), new THREE.MeshBasicMaterial({ color: '#ffd23e' })); G.add(vide(guide)); const fumee = bouffees(S, G, '#8b8791', 2.9, 4.5, 1, .5), y0 = se.position.y;
  const montrer = () => { const k = n % 4; guide.visible = t < 1; guide.position.set([-.52, 0, 0, .52][k], k === 1 ? 3.3 : [6.14, 0, 6.2, 6.14][k], k === 1 ? .95 : .5); };
  const jouer = g => { if (e.occ) return; const k = n % 4; if (g !== TEMPS[k][0]) return o.change(1, TEMPS[k][1]); n++;
    if (k === 0) { bouger(S, se, y0, 700); e.aller(n * PI, 750, u => e.gaz('#8fd3ff', u, .4)); } if (k === 1) e.aller(n * PI, 700, u => e.gaz('', 1, .4 + u * .5));
    if (k === 2) { boums++; etin.visible = true; S.geste(200, u => { etin.rotation.z = u * 6; if (u === 1) etin.visible = false; }); e.gaz('#ff9a3a', 1, 2.4); e.boum(); e.aller(n * PI, 420); } if (k === 3) { e.gaz('#8b8791', 1, .8); bouger(S, so, y0, 700); fumee(); e.aller(n * PI, 700, u => e.gaz('', 1 - u, .8)); }
    montrer(); o.change(1, t < 1 ? TEMPS[n % 4][1] : ['', 'Un : ça entre.', 'Deux : ça se serre.', 'Trois : ça pousse !', 'Quatre : ça sort.'][k + 1]); };
  const o = { groupe: G, valeur: () => n, boums: () => boums, change() {}, temps(x) { e.grainer(x); guide.scale.setScalar(1 + Math.sin(x / 200) * .12); }, tourner: e.tourner, toucher(g) { if (g === 'roue') o.change(1, 'À la main, le piston bouge. Pour qu’il pousse tout seul, il faut les quatre temps.'); else jouer(g); }, zero() { n = boums = 0; se.position.y = so.position.y = y0; e.remettre(); e.gaz('#8fd3ff', 0, .4); montrer(); S.demander(); o.change(); } };
  e.gaz('#8fd3ff', 0, .4); montrer(); return o;
}
essence.vue = [.12, .16]; essence.montrer = async o => { for (const g of ['entree', 'piston', 'bougie']) { o.toucher(g); await new Promise(r => setTimeout(r, 500)); } };
essence.aide = () => TEMPS[0][1];
essence.defis = t => {
  const B = t < 1 ? 2 : 3, P = un([20, 30, 40]), A = un([40, 50, 60]), F = P * A, x = t < 2 ? 10 : 0;
  return [{ dire: 'Fais les quatre temps : ça entre, ça se serre, ça pousse, ça sort.', but: o => o.valeur() >= 4 || TEMPS[o.valeur() % 4][1] }, { dire: 'Encore ! Continue jusqu’à ' + B + ' étincelles.', garde: 1, but: o => o.boums() >= B || (o.boums() + ' étincelle' + s(o.boums()) + '. ' + TEMPS[o.valeur() % 4][1]) },
    t < 1 ? { q: ['Qu’est-ce qui pousse le piston ?', 'Le gaz très chaud', 'Le vent', 'Un petit cheval', 'Ça brûle, le gaz devient très chaud, et il pousse fort.'] } : x ? { q: ['Quatre temps font 2 tours de roue. Et 10 étincelles ?', '20 tours', '10 tours', '40 tours', 'Une étincelle pour 2 tours : 10 × 2.'] }
      : { q: ['Le gaz pousse comme ' + P + ' kilos sur chaque centimètre carré. Le piston en a ' + A + '. Quelle poussée en tout ?', F.toLocaleString('fr-FR') + ' kilos', (P + A) + ' kilos', (F * 10).toLocaleString('fr-FR') + ' kilos', 'La force, c’est la pression fois la surface : ' + P + ' × ' + A + '.'] }];
};

// ================================================================ le diesel : l'air serré devient brûlant
const deg = r => Math.round(293 * Math.pow(r, .4) - 273);   // air sec serré vite, au départ 20 °C, sans perte
function diesel(S) {
  const e = bloc(S, 5.16, '#4f8a6b'), G = e.G; let r = 1, boums = 0; e.depart = PI; e.angle = PI; e.placer();
  const angle = x => { let a = PI, b = 2 * PI; for (let i = 0; i < 40; i++) { const t = (a + b) / 2, y = CY + RM * Math.cos(t) + Math.sqrt(BI * BI - Math.pow(RM * Math.sin(t), 2)) + .35; if (5.16 - y > (5.16 - BAS) / x) a = t; else b = t; } return x > 15 ? 2 * PI : a; };
  const inj = new THREE.Group(); inj.position.set(0, 5.5, .3); inj.userData.g = 'injecteur'; inj.add(piece(cyl(.06, .5, 14, .16), e.ac, 0, -.08, 0)); inj.add(piece(cyl(.2, .5, 24), M.mat('#3aa56d', .35), 0, .4, 0)); inj.add(piece(new THREE.SphereGeometry(.24, 22, 14), M.mat('#3aa56d', .35), 0, .74, 0)); G.add(inj); G.add(tuyau([[.15, 6.1, .2], [.9, 6.2, 0], [1.5, 5.7, -.1], [1.7, 5.2, -.1]], .07, M.mat('#e0b23e', .4))); G.add(piece(pave(.8, .9, .6, .12, .05), M.mat('#e0b23e', .5), 1.8, 4.35, -.1)); G.add(piece(cyl(.07, 4.2, 14), e.fer, 1.8, 2.2, -.1)); G.add(piece(cyl(.35, .14, 30), e.fer, 1.98, .08, -.1));
  const goutte = new THREE.Mesh(new THREE.ConeGeometry(.35, .3, 20, 1, true), verre('#f2c14e', .8)); goutte.position.set(0, 5.05, .3); goutte.visible = false; G.add(vide(goutte));
  const ec = toile(560, 760, (x, l, hh) => { x.fillStyle = '#1d2b3d'; x.beginPath(); x.roundRect(0, 0, l, hh, 60); x.fill(); const c = deg(r), v = Math.min(1, c / 640); x.fillStyle = '#33475f'; x.beginPath(); x.roundRect(60, 60, 90, 600, 45); x.fill(); x.fillStyle = c > 500 ? '#ff6a3c' : c > 200 ? '#ffb03c' : '#6cc6ff'; x.beginPath(); x.roundRect(60, 60 + 510 * (1 - v), 90, 90 + 510 * v, 45); x.fill(); x.fillStyle = '#fff'; x.textAlign = 'center'; x.textBaseline = 'middle'; x.font = '800 130px "Baloo 2", system-ui'; x.fillText(c + ' °', 350, 190); x.font = '800 66px "Baloo 2", system-ui'; if (r > 1) { x.fillText(r + ' fois', 350, 390); x.fillText('moins', 350, 470); x.fillText('de place', 350, 550); } else { x.fillText('L’air a', 350, 390); x.fillText('toute la', 350, 470); x.fillText('place', 350, 550); } }, true);
  const pan = piece(new THREE.PlaneGeometry(1.75, 2.375), ec.mat, -2.45, 4.3, .1); pan.castShadow = false; G.add(pan); G.add(piece(cyl(.07, 3, 14), e.fer, -2.45, 1.6, .02)); G.add(piece(cyl(.45, .14, 30), e.fer, -2.45, .08, .02));
  const fumee = bouffees(S, G, '#8b8791', 1, 5.6, 1.4, .9), dire = () => { ec.peindre(); const c = r > 8 ? '#ff7a4a' : r > 4 ? '#ffa65a' : r > 2 ? '#ffd28a' : r > 1 ? '#c9e2ee' : '#8fd3ff'; e.gaz(c, 1, .3 + Math.log2(r) * .4); S.demander(); }; dire();
  const serrer = x => { if (e.occ) return; if (x > 16) return o.change(1, 'On ne peut pas serrer plus. Touche l’injecteur vert !'); if (x < 1) return; r = x; e.aller(angle(r), 500); dire(); o.change(1); };
  const o = { groupe: G, valeur: () => r, boums: () => boums, change() {}, temps: t => e.grainer(t), tourner: e.tourner, actions: () => r > 1 ? [['Relâcher', () => serrer(r / 2)]] : [],
    async toucher(g) { if (g === 'piston') return serrer(r * 2); if (g === 'roue') return o.change(1, 'Touche le piston : il serre l’air.'); if (g !== 'injecteur' || e.occ) return; if (r < 16) return o.change(1, 'L’air est à ' + deg(r) + ' degrés : pas assez chaud pour bien brûler. Serre encore !');
      e.occ = true; goutte.visible = true; await S.geste(220, u => { goutte.scale.setScalar(.3 + u); }); goutte.visible = false; boums++; e.gaz('#ff8a3a', 1, 2.6); e.boum(); o.change(1, 'Le gazole touche l’air brûlant, et il s’enflamme tout seul !'); await e.aller(3 * PI, 450); fumee(); e.gaz('#8b8791', 1, .8); await e.aller(4 * PI, 500, u => e.gaz('', 1 - u, .8)); r = 1; await e.aller(5 * PI, 500, u => e.gaz('#8fd3ff', u, .3)); e.angle = PI; e.placer(); dire(); o.change(1, 'De l’air frais entre : tu peux recommencer.'); },
    zero() { r = 1; boums = 0; goutte.visible = false; e.remettre(); dire(); o.change(); } };
  return o;
}
diesel.vue = [.1, .16]; diesel.montrer = async o => { for (let i = 0; i < 3; i++) { o.toucher('piston'); await new Promise(r => setTimeout(r, 540)); } };
diesel.aide = () => 'Touche le piston : à chaque fois, l’air a deux fois moins de place.';
diesel.defis = t => {
  const b = t < 1 ? 4 : un([4, 8]);
  return [{ dire: t < 2 ? 'Serre l’air : ' + b + ' fois moins de place.' : 'Il y a 1\u00a0600 millilitres d’air. Serre-le dans ' + 1600 / b + ' millilitres.', but: o => o.valeur() === b || 'L’air a ' + (o.valeur() > 1 ? o.valeur() + ' fois moins de place' + (t < 2 ? '.' : ' : ' + 1600 / o.valeur() + ' millilitres.') : 'encore toute la place.') },
    { dire: 'Serre encore : il faut plus de 500 degrés !', garde: 1, but: o => deg(o.valeur()) > 500 || o.boums() > 0 || 'L’air est à ' + deg(o.valeur()) + ' degrés.' }, { dire: 'Pas de bougie ici ! Touche l’injecteur vert pour envoyer le gazole.', garde: 1, but: o => o.boums() > 0 || 'Touche l’injecteur, tout en haut.' }];
};

// ================================================================ le moteur électrique : des aimants qui s'attirent et se repoussent
function electrique(S) {
  const G = new THREE.Group(), or = M.laiton(), Y = 3.05, ROU = '#e0483e', BLE = '#2f6fd0'; let sens = 0, n = 0, auto = false, vit = 0, av = 0, a = 0, occ = false;
  G.add(piece(pave(5.6, .28, 3.4, .25, .05), M.bois('#8a5a34', '#3c2010')));
  const lettre = (m, taille = 200) => { const c = toile(256, 256, (x, l, hh, q) => { x.fillStyle = '#fff'; x.font = '800 ' + taille + 'px "Baloo 2", system-ui'; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText(q, 128, 142); }, true); c.peindre(m); return c; };
  const arc = (k, c, m) => { const sh = new THREE.Shape(); sh.absarc(0, 0, 2.25, -.72, .72, false); sh.absarc(0, 0, 1.55, .72, -.72, true); sh.closePath(); const q = piece(new THREE.ExtrudeGeometry(sh, { depth: .9, bevelEnabled: true, bevelSize: .05, bevelThickness: .05, bevelSegments: 3, curveSegments: 24 }), M.mat(c, .4), 0, Y, -.45); if (k < 0) q.rotation.z = PI; G.add(q); const l = piece(new THREE.PlaneGeometry(.62, .62), lettre(m).mat, k * 1.9, Y, .52); l.castShadow = false; G.add(l); G.add(piece(pave(.5, 1.95, .8, .1, .04), M.mat('#7d8aa3', .45), k * 2.05, .25, -.05)); }; arc(-1, ROU, 'N'); arc(1, BLE, 'S');
  const R = new THREE.Group(); R.position.set(0, Y, 0); R.userData.g = 'roue'; const j = jante(2.3); j.position.z = -1.15; R.add(j); const ax = piece(cyl(.13, 2.2, 20), M.acier(), 0, 0, -.35); ax.rotation.x = PI / 2; R.add(ax);
  R.add(piece(new THREE.BoxGeometry(.5, 2, .6), M.acier())); const bouts = [1, -1].map(k => { const m = M.mat('#a9b2c3', .4), b = piece(pave(1.15, .3, .7, .1, .04), m, 0, k > 0 ? 1.03 : -1.33, 0); R.add(b); const l = lettre(''), p = piece(new THREE.PlaneGeometry(.5, .5), l.mat, 0, k * 1.17, .37); p.castShadow = false; R.add(p); return { m, l, p }; }); const cui = M.laiton('#d57a3c'); [-1, 1].forEach(k => { for (let i = 0; i < 6; i++) R.add(piece(pave(.78, .1, .86, .2, .03), cui, 0, k * (.32 + i * .115) - .05, 0)); });
  const co = new THREE.Group(); co.position.set(0, Y, .7); co.userData.g = 'collecteur'; [0, 1].forEach(k => { const q = piece(new THREE.CylinderGeometry(.27, .27, .3, 28, 1, false, k * PI + .12, PI - .24), or); q.rotation.x = PI / 2; co.add(q); }); const balais = [-1, 1].map(k => { const b = piece(pave(.42, .12, .2, .04, .02), M.mat('#3a3f52', .6), k * .55, -.06, 0); co.add(b); return b; }); G.add(R); G.add(co);
  const pile = new THREE.Group(); pile.position.set(-1.45, .62, 1.15); pile.rotation.z = PI / 2; pile.userData.g = 'pile'; pile.add(piece(cyl(.34, 1.15, 36), M.mat('#2d3a5e', .35))); pile.add(piece(cyl(.345, .35, 36), M.mat('#f0b33c', .35), 0, -.4, 0)); pile.add(piece(cyl(.12, .14, 20), M.acier(), 0, -.64, 0)); G.add(pile);
  const boite = new THREE.Group(); boite.position.set(1.4, .27, 1.15); boite.userData.g = 'inverser'; boite.add(piece(pave(1.15, .34, .85, .12, .04), M.mat('#efe6d3', .5))); const lev = new THREE.Group(); lev.position.set(0, .34, 0); lev.add(piece(cyl(.09, .62, 14), M.acier(), 0, .31, 0)); lev.add(piece(new THREE.SphereGeometry(.24, 22, 16), M.mat('#7a4fc9', .35), 0, .66, 0)); boite.add(lev); const zone = new THREE.Mesh(new THREE.BoxGeometry(1.2, 1.35, .9), new THREE.MeshBasicMaterial({ transparent: true, opacity: 0, depthWrite: false })); zone.position.y = .6; boite.add(zone); G.add(boite);
  const filR = M.mat(ROU, .5), filB = M.mat(BLE, .5); G.add(tuyau([[-.8, .62, 1.15], [-.2, .4, 1.35], [.5, .4, 1.3], [.85, .45, 1.15]], .045, filR)); G.add(tuyau([[-2.05, .62, 1.15], [-2.3, .8, 1.35], [-1.6, 1.7, 1.2], [-.55, Y - .08, .75]], .045, filB)); G.add(tuyau([[1.85, .5, .85], [2.1, 1.1, .75], [1.35, 2.2, .95], [.55, Y - .08, .75]], .045, filR));
  // qui est au nord ? le bout 0 (en haut au départ) quand sens = 1
  const couleurs = () => { bouts.forEach((b, i) => { const k = !sens ? 0 : (i ? -1 : 1) * sens; b.m.color.set(!k ? '#a9b2c3' : k > 0 ? ROU : BLE); b.l.peindre(!k ? '' : k > 0 ? 'N' : 'S'); }); lev.rotation.z = sens < 0 ? .5 : sens > 0 ? -.5 : 0; S.demander(); };
  const poser = () => { R.rotation.z = -a; bouts.forEach(b => { b.p.rotation.z = a; }); }; const aller = async (b, ms) => { occ = true; const d = a; await S.geste(ms, u => { a = mm(d, b, u); poser(); }); occ = false; };
  const demi = () => { n++; sens = -sens; couleurs(); return aller(PI / 2 + n * PI, 620); };
  const o = { groupe: G, valeur: () => n, courant: () => sens, auto: () => auto, change() {}, actif: () => false, actions: () => sens && !auto ? [['Inverser le courant', () => o.toucher('inverser')]] : [],
    temps(t) { const dt = Math.min(.05, (t - av) / 1000); av = t; if (!auto || occ || matchMedia('(prefers-reduced-motion: reduce)').matches) return; vit = Math.min(9, vit + dt * 4); a += vit * dt; const k = Math.floor((a - PI / 2) / PI); if (k > n) { n = k; sens = -sens; couleurs(); } poser(); },
    toucher(g) {
      if (occ) return; if (g === 'pile') { if (sens) return o.change(1, auto ? 'Le moteur tourne !' : 'Le courant passe déjà.'); sens = 1; couleurs(); aller(PI / 2, 700); return o.change(1, 'Le bout rouge est attiré par l’aimant bleu. Il s’arrête quand il est devant.'); }
      if (g === 'inverser') { if (!sens) return o.change(1, 'Pas de courant. Touche d’abord la pile.'); if (auto) return o.change(1, 'Le collecteur s’en occupe tout seul.'); demi(); return o.change(1); }
      if (g === 'collecteur') { if (!sens) return o.change(1, 'Pas de courant. Touche d’abord la pile.'); if (!auto) { auto = true; vit = 1; balais.forEach((b, i) => { S.geste(300, u => { b.position.x = (i ? 1 : -1) * mm(.55, .46, u); }); }); demi(); } return o.change(1, 'À chaque demi-tour, il inverse le courant : la roue ne s’arrête plus !'); }
      if (g === 'roue') o.change(1, 'Deux bouts pareils se repoussent. Deux bouts différents s’attirent.'); },
    zero() { sens = n = vit = a = 0; auto = false; balais.forEach((b, i) => { b.position.x = (i ? 1 : -1) * .55; }); couleurs(); poser(); o.change(); } };
  couleurs(); poser(); return o;
}
electrique.vue = [.14, .22]; electrique.montrer = o => { o.toucher('pile'); };
electrique.aide = () => 'Touche la pile, en bas. Le courant change la barre du milieu en aimant.';
electrique.defis = t => {
  const N = t < 1 ? 1 : h(2, 3);
  return [{ dire: 'Fais passer le courant.', but: o => !!o.courant() || 'Le courant ne passe pas. Touche la pile.' }, { dire: 'Un demi-tour, et ça s’arrête. Inverse le courant pour faire ' + N + ' tour' + s(N) + ' !', garde: 1, but: o => o.valeur() >= 2 * N || 'La roue a fait ' + o.valeur() + ' demi-tour' + s(o.valeur()) + '. Deux demi-tours font un tour.' }, { dire: 'Pour que ça tourne tout seul, touche la bague en laiton, au centre.', garde: 1, but: o => o.auto() || 'Touche la bague dorée, au milieu de la roue.' }];
};
export default { vapeur, essence, diesel, electrique };
