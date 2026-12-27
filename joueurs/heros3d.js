/* Les héros en volume, dessinés pour les enfants : modèles et gestes KayKit, de Kay Lousberg (www.kaylousberg.com, domaine public CC0), dans heros/.
 *   const h = await heros('lina');   h.objet : à mettre dans une scène ; pieds à y = 0, regard vers +z, taille h.taille ≈ 2,2
 *   h.geste('Cheering', 1) : joue un geste une fois puis revient au repos ;  h.sourire(0..1) ;  h.avance(secondes) à chaque image ;  h.partie(face) : 'yeux', 'nez', 'oreilles'…
 * Chaque modèle est peint par une palette de 8 x 4 cases : PALETTES donne à chacun sa peau, ses cheveux, ses habits. */
import { GLTFLoader } from '../ile-des-jeux/lib/GLTFLoader.js';
import { THREE } from './perso3d.js';
const ICI = f => new URL('heros/' + f, import.meta.url).href, V = (x, y, z) => new THREE.Vector3(x, y, z), { abs, min, max, sin, PI } = Math, cache = {}; let gestes = null;
// f : le modèle ; sans : les pièces à cacher ; c : { 'colonne,ligne' : couleur }
export const HEROS = {
  lina: { f: 'rogue', sans: /Cape/, joue: '#d8705a', bouche: '#5e2a22', c: { '0,0': '#a8683f', '1,0': '#33211d', '0,1': '#ffb52e', '1,1': '#ffd45c', '5,0': '#ffc940', '7,2': '#a8683f', '6,0': '#e8574f', '7,1': '#19a598', '3,2': '#e8574f' } },
  tom: { f: 'knight', sans: /Helmet|Cape/, joue: '#ff9c86', bouche: '#a8483c', c: { '0,0': '#fbd0ae', '1,0': '#e0772c', '0,1': '#ffd45c', '3,0': '#3f9ae0', '7,0': '#5cb2f2', '2,1': '#e9f1fb', '1,1': '#ffffff', '4,0': '#ffd45c', '7,1': '#2f4a8c', '6,0': '#ffb52e' } },
  mei: { f: 'mage', sans: /Hat|Cape/, joue: '#ff9a86', bouche: '#a8483c', c: { '0,0': '#f8cda4', '7,2': '#f8cda4', '1,0': '#2b2734', '0,1': '#ff7a66', '4,0': '#ffe9d6', '7,1': '#7a5cc4', '2,2': '#ffd45c', '5,0': '#ffb52e' } },
  sami: { f: 'knight', sans: /Helmet|Cape/, joue: '#e58a68', bouche: '#7d3a2b', c: { '0,0': '#cf9464', '1,0': '#4a2c1c', '0,1': '#ffd45c', '3,0': '#4fae57', '7,0': '#74cb6b', '2,1': '#f3f8ea', '1,1': '#ffffff', '4,0': '#ffd45c', '7,1': '#e8683f', '6,0': '#e8683f' } },
  newton: { f: 'rogue', sans: /Cape|Hat|Helmet|Goggles|Backpack|Quiver/, joue: '#e8876a', bouche: '#8a3c30', c: { '3,0': '#b9a58c', '0,0': '#f7cba6', '1,0': '#b9a58c', '0,1': '#8a3b3b', '1,1': '#f4ead8', '5,0': '#8a3b3b', '7,2': '#f7cba6', '7,1': '#4a3a34' } },
  curie: { f: 'mage', sans: /Cape|Hat|Helmet|Goggles|Backpack|Quiver/, joue: '#e8876a', bouche: '#8a3c30', c: { '0,0': '#f8cfae', '7,2': '#f8cfae', '1,0': '#8a7a6c', '0,1': '#3a3a4c', '4,0': '#8d8da2', '7,1': '#2c2c3a', '2,2': '#2c2c3a' } },
  noether: { f: 'mage', sans: /Cape|Hat|Helmet|Goggles|Backpack|Quiver/, joue: '#e8876a', bouche: '#8a3c30', c: { '0,0': '#f7cba6', '7,2': '#f7cba6', '1,0': '#5a3a28', '0,1': '#4d7a6a', '4,0': '#f4ead8', '7,1': '#6a4a3a', '2,2': '#6a4a3a' } },
  einstein: { f: 'ranger', sans: /Cape|Hat|Helmet|Goggles|Backpack|Quiver/, barbe: true, joue: '#e8876a', bouche: '#8a3c30', c: { '0,0': '#f5caa6', '1,0': '#d9d6d2', '0,1': '#7a8290', '5,0': '#f4ead8', '6,0': '#f4ead8', '7,0': '#5b4a40', '7,2': '#5b4a40', '3,2': '#5b4a40' } },
  tesla: { f: 'ranger', sans: /Cape|Hat|Helmet|Goggles|Backpack|Quiver/, barbe: true, joue: '#e8876a', bouche: '#8a3c30', c: { '0,0': '#f3c7a2', '1,0': '#2a2422', '0,1': '#3d4a6b', '5,0': '#f4ead8', '6,0': '#f4ead8', '7,0': '#2c3040', '7,2': '#2c3040', '3,2': '#2c3040' } },
  stevin: { f: 'ranger', sans: /Cape|Hat|Helmet|Goggles|Backpack|Quiver/, barbe: true, joue: '#e8876a', bouche: '#8a3c30', c: { '0,0': '#f5caa6', '1,0': '#9a5a30', '0,1': '#b4552d', '5,0': '#f4ead8', '6,0': '#f4ead8', '7,0': '#3a2e2a', '7,2': '#3a2e2a', '3,2': '#3a2e2a' } },
  brahmagupta: { f: 'ranger', sans: /Cape|Hat|Helmet|Goggles|Backpack|Quiver/, barbe: true, joue: '#e8876a', bouche: '#8a3c30', c: { '0,0': '#b9794c', '1,0': '#2a2020', '0,1': '#e8863c', '5,0': '#f4ead8', '6,0': '#f4ead8', '7,0': '#a8562a', '7,2': '#a8562a', '3,2': '#a8562a' } },
  galilee: { f: 'engineer', sans: /Cape|Hat|Helmet|Goggles|Backpack|Quiver/, barbe: true, joue: '#e8876a', bouche: '#8a3c30', c: { '0,0': '#f3c49c', '1,0': '#9a6a46', '1,2': '#5a4a5e', '7,1': '#5a4a5e', '5,0': '#5a4a5e', '0,1': '#3a3040', '7,0': '#3a3040', '7,2': '#f3c49c', '0,2': '#ffffff' } },
  archimede: { f: 'engineer', sans: /Cape|Hat|Helmet|Goggles|Backpack|Quiver/, barbe: true, joue: '#e8876a', bouche: '#8a3c30', c: { '0,0': '#eebc92', '1,0': '#eceae6', '1,2': '#f1ece0', '7,1': '#f1ece0', '5,0': '#f1ece0', '0,1': '#4f86b5', '7,0': '#4f86b5', '7,2': '#eebc92', '0,2': '#ffffff' } },
  alkhwarizmi: { f: 'engineer', sans: /Cape|Hat|Helmet|Goggles|Backpack|Quiver/, barbe: true, joue: '#e8876a', bouche: '#8a3c30', c: { '0,0': '#d79e6e', '1,0': '#33271f', '1,2': '#2f8f83', '7,1': '#2f8f83', '5,0': '#2f8f83', '0,1': '#f1ece0', '7,0': '#f1ece0', '7,2': '#d79e6e', '0,2': '#ffffff' } },
  ahmes: { f: 'knight', sans: /Cape|Hat|Helmet|Goggles|Backpack|Quiver/, joue: '#e8876a', bouche: '#8a3c30', c: { '0,0': '#b87a4c', '1,0': '#1c1a1e', '3,0': '#f1ece0', '7,0': '#e4b84a', '2,1': '#f4ead8', '4,0': '#e4b84a', '7,1': '#2f7f9c', '6,0': '#2f7f9c' } },
  galois: { f: 'knight', sans: /Cape|Hat|Helmet|Goggles|Backpack|Quiver/, joue: '#e8876a', bouche: '#8a3c30', c: { '0,0': '#f7cba6', '1,0': '#3a2a22', '3,0': '#33456e', '7,0': '#5a6fa0', '2,1': '#f4ead8', '4,0': '#5a6fa0', '7,1': '#2a2a36', '6,0': '#2a2a36' } },
  pharaon: { f: 'knight', sans: /Cape|Visor/, joue: '#e8876a', bouche: '#8a3c30', c: { '0,0': '#c08650', '1,0': '#1c1a1e', '3,0': '#e4b02e', '7,0': '#f3cd5a', '2,1': '#f4ead8', '4,0': '#f3cd5a', '7,1': '#2a5fa8', '6,0': '#2a5fa8' } },
  ninja: { f: 'rogue-hooded', sans: /Cape|Hat|Helmet|Goggles|Backpack|Quiver/, joue: '#e8876a', bouche: '#8a3c30', c: { '0,0': '#f3c7a2', '1,0': '#22222c', '0,1': '#2e2f3e', '1,1': '#c0392b', '5,0': '#2e2f3e', '7,2': '#f3c7a2', '7,1': '#22222c' } }
};
function palette(image, c) {      // on garde le dégradé de chaque case, on change sa teinte
  const cv = document.createElement('canvas'), n = cv.width = cv.height = 256, g = cv.getContext('2d'); g.drawImage(image, 0, 0, n, n);
  Object.keys(c || {}).forEach(k => { const [i, j] = k.split(',').map(Number), l = n / 8, h = n / 4, b = new THREE.Color(c[k]), d = g.createLinearGradient(0, j * h, 0, (j + 1) * h), t = f => '#' + b.clone().multiplyScalar(f).getHexString(); d.addColorStop(0, t(1.12)); d.addColorStop(0.45, t(1)); d.addColorStop(1, t(0.74)); g.fillStyle = d; g.fillRect(i * l, j * h, l, h); });
  const t = new THREE.CanvasTexture(cv); t.flipY = false; t.colorSpace = THREE.SRGBColorSpace; return t;
}
// les morceaux cousus ensemble : c'est ainsi qu'on reconnaît les yeux, le nez, les oreilles, les cheveux
function morceaux(geo) {
  const p = geo.attributes.position, n = p.count, cle = {}, pere = [], id = new Uint32Array(n), racine = i => { while (pere[i] !== i) i = pere[i] = pere[pere[i]]; return i; }, I = geo.index.array;
  for (let i = 0; i < n; i++) { const k = [p.getX(i), p.getY(i), p.getZ(i)].map(x => Math.round(x * 5000)).join(); id[i] = cle[k] === undefined ? (cle[k] = i, pere[i] = i) : cle[k]; if (pere[i] === undefined) pere[i] = i; }
  for (let i = 0; i < I.length; i += 3) { const a = racine(id[I[i]]); pere[racine(id[I[i + 1]])] = a; pere[racine(id[I[i + 2]])] = racine(a); }
  const l = {}, de = new Uint32Array(n); for (let i = 0; i < n; i++) { const r = de[i] = racine(id[i]); (l[r] = l[r] || { s: [], b: new THREE.Box3() }).s.push(i); l[r].b.expandByPoint(V(p.getX(i), p.getY(i), p.getZ(i))); } return { l, de };
}
const calqueToile = f => { const c = document.createElement('canvas'); c.width = c.height = 128; f(c.getContext('2d')); const t = new THREE.CanvasTexture(c); t.colorSpace = THREE.SRGBColorSpace; return t; };

export async function heros(nom) {
  const D = HEROS[nom]; gestes = gestes || new GLTFLoader().loadAsync(ICI('gestes.glb'));
  const [g, G] = await Promise.all([new GLTFLoader().loadAsync(ICI(D.f + '.glb')), gestes]), objet = g.scene, os = {}; let corps = null;
  objet.traverse(x => { if (x.isBone) os[x.name] = x; if (x.isMesh) { x.frustumCulled = false; x.castShadow = true; x.receiveShadow = true; if (D.sans && D.sans.test(x.name)) x.visible = false; if (/_Body/.test(x.name)) corps = x; } });
  const mat = corps.material.clone(); mat.map = palette(corps.material.map.image, D.c); mat.roughness = 0.62; objet.traverse(x => { if (x.isMesh) x.material = mat; });
  const geo = corps.geometry = corps.geometry.clone(), P0 = geo.attributes.position, P = new THREE.BufferAttribute(new Float32Array(P0.count * 3), 3), U = geo.attributes.uv, ferme = new Float32Array(P0.count * 3); for (let i = 0; i < P0.count; i++) P.setXYZ(i, P0.getX(i), P0.getY(i), P0.getZ(i)); geo.setAttribute('position', P);
  objet.updateMatrixWorld(true); objet.scale.multiplyScalar(1 / V(0, 0, 0).setFromMatrixScale(corps.matrixWorld).y);
  const { l, de } = morceaux(geo), partie = i => { const z = sorte[de[i]]; return z === 'peau' || z === 'cheveux' ? (Math.floor(U.getX(i) * 8) === 0 ? 'peau' : 'cheveux') : z || bone(i); }, sorte = {}, bone = i => corps.skeleton.bones[geo.attributes.skinIndex.getX(i)].name, yeux = [], q = V(0, 0, 0);
  Object.keys(l).forEach(k => {
    const m = l[k], b = m.b, c = b.getCenter(V(0, 0, 0)), t = b.getSize(V(0, 0, 0)), col = Math.floor(U.getX(m.s[0]) * 8); if (!/head/.test(bone(m.s[0]))) return;
    const z = col === 2 && t.y < 0.2 ? 'yeux' : t.y < 0.2 && b.min.y > 1.6 && b.min.z > 0.2 ? 'sourcils' : abs(c.x) < 0.03 && t.x < 0.3 && t.y < 0.35 ? 'nez' : abs(c.x) > 0.4 && t.x < 0.25 && t.y < 0.4 ? 'oreilles' : col === 0 ? 'peau' : col === 1 ? 'cheveux' : 'oreilles'; sorte[k] = z;
    // des yeux plus grands, des sourcils plus doux ; et la paupière qui descend, comme forme à animer
    if (z === 'yeux') { m.s.forEach(i => { q.fromBufferAttribute(P, i); P.setXYZ(i, c.x + (q.x - c.x) * 1.22, c.y - 0.01 + (q.y - c.y) * 1.3, q.z + 0.012); ferme[i * 3 + 1] = -(q.y - c.y) * 1.3 * 0.9; }); yeux.push(V(c.x, c.y, b.max.z + 0.012)); }
    if (z === 'sourcils') m.s.forEach(i => { q.fromBufferAttribute(P, i); const u = (abs(q.x) - abs(c.x)) / (t.x / 2); P.setXYZ(i, q.x, c.y + 0.045 + (q.y - c.y) * 0.62 - 0.028 * u - 0.012 * u * u, q.z + 0.006); });
  });
  P.needsUpdate = true; geo.morphAttributes = { position: [new THREE.BufferAttribute(ferme, 3)] }; geo.morphTargetsRelative = true; corps.updateMorphTargets(); geo.computeBoundingSphere(); geo.computeBoundingBox();
  // le pli des lèvres est lissé : la bouche sera dessinée dessus, pour pouvoir sourire
  let z0 = 0, z1 = 0; for (let i = 0; i < P.count; i++) if (partie(i) === 'peau' && P.getY(i) > 1.35 && P.getY(i) < 1.46) { if (abs(P.getX(i)) < 0.05) z0 = max(z0, P.getZ(i)); else if (abs(P.getX(i)) > 0.12 && abs(P.getX(i)) < 0.24) z1 = max(z1, P.getZ(i)); }
  const n0 = geo.attributes.normal, N = new THREE.BufferAttribute(new Float32Array(P.count * 3), 3); for (let i = 0; i < P.count; i++) N.setXYZ(i, n0.getX(i), n0.getY(i), n0.getZ(i)); geo.setAttribute('normal', N);
  if (!D.barbe) for (let i = 0; i < P.count; i++) { const x = P.getX(i), y = P.getY(i); if (partie(i) !== 'peau' || abs(x) > 0.135 || y < 1.33 || y > 1.47 || P.getZ(i) < 0.2) continue; const z = z0 - (z0 - z1) * (x / 0.18) * (x / 0.18); P.setZ(i, z); q.set(x * 1.6, (y - 1.5) * 1.2, 1).normalize(); N.setXYZ(i, q.x, q.y, q.z); }
  P.needsUpdate = true;
  // les joues, la bouche : des calques posés sur la peau, qui en suivent la courbe
  const plat = new THREE.Mesh(geo, new THREE.MeshBasicMaterial({ side: THREE.DoubleSide })), rayon = new THREE.Raycaster(), tete = os.head, inv = tete.matrixWorld.clone(); objet.updateMatrixWorld(true); inv.copy(corps.skeleton.boneInverses[corps.skeleton.bones.indexOf(tete)]);
  const pose = (x, y, w, h, m, dz) => { const a = new THREE.PlaneGeometry(w, h, 10, 8), p = a.attributes.position; for (let i = 0; i < p.count; i++) { const X = p.getX(i) + x, Y = p.getY(i) + y; rayon.set(V(X, Y, 3), V(0, 0, -1)); const t = rayon.intersectObject(plat, false).filter(f => { return partie(f.face.a) === 'peau'; })[0]; p.setXYZ(i, X, Y, (t ? t.point.z : 0.4) + dz); } a.applyMatrix4(inv); a.computeVertexNormals(); const M = new THREE.Mesh(a, m); M.renderOrder = 2; tete.add(M); return M; };
  const rose = calqueToile(c => { const d = c.createRadialGradient(64, 64, 4, 64, 64, 62); d.addColorStop(0, 'rgba(255,255,255,.75)'); d.addColorStop(0.55, 'rgba(255,255,255,.45)'); d.addColorStop(1, 'rgba(255,255,255,0)'); c.fillStyle = d; c.fillRect(0, 0, 128, 128); }), calque = (map, color) => new THREE.MeshStandardMaterial({ map, color, transparent: true, depthWrite: false, roughness: 0.8, polygonOffset: true, polygonOffsetFactor: -2 });
  const mj = calque(rose, D.joue); [-1, 1].forEach(k => pose(k * 0.285, 1.475, 0.17, 0.13, mj, 0.006));
  const mb = calque(calqueToile(c => { c.lineCap = 'round'; c.lineWidth = 11; c.strokeStyle = '#fff'; c.beginPath(); c.moveTo(20, 50); c.quadraticCurveTo(64, 96, 108, 50); c.stroke(); }), D.bouche), mo = calque(calqueToile(c => { c.fillStyle = D.bouche; c.beginPath(); c.moveTo(16, 40); c.quadraticCurveTo(64, 52, 112, 40); c.quadraticCurveTo(104, 112, 64, 112); c.quadraticCurveTo(24, 112, 16, 40); c.fill(); c.save(); c.clip(); c.fillStyle = '#ff8a80'; c.beginPath(); c.ellipse(64, 108, 28, 20, 0, 0, 7); c.fill(); c.fillStyle = '#fff'; c.beginPath(); c.moveTo(16, 38); c.quadraticCurveTo(64, 52, 112, 38); c.lineTo(108, 54); c.quadraticCurveTo(64, 66, 20, 54); c.fill(); c.restore(); }), '#ffffff');
  const clos = pose(0, 1.408, 0.2, 0.12, mb, 0.012), ouvert = pose(0, 1.402, 0.22, 0.15, mo, 0.012); ouvert.visible = false; if (D.barbe) clos.visible = false;
  const blanc = new THREE.MeshBasicMaterial({ color: '#ffffff' }), reflets = []; yeux.forEach(c => [[-0.022, 0.034, 0.0185], [0.02, -0.03, 0.0095]].forEach(([dx, dy, r]) => { const m = new THREE.Mesh(new THREE.SphereGeometry(r, 14, 10), blanc); m.position.set(c.x + dx, c.y + dy, c.z - 0.002).applyMatrix4(inv); m.scale.z = 0.4; tete.add(m); reflets.push(m); }));
  // les gestes : repos en boucle, les autres une fois
  const mx = new THREE.AnimationMixer(objet), actes = {}; G.animations.forEach(a => { actes[a.name] = mx.clipAction(a); }); actes.Idle_A.play(); let en = actes.Idle_A, prochain = 2, fige = false;
  function geste(n, vite, reste) { fige = !!reste; const a = actes[n]; if (!a) return; a.reset(); a.timeScale = vite || 1; a.setLoop(THREE.LoopOnce, 1); a.clampWhenFinished = true; a.crossFadeFrom(en, 0.15, false).play(); en = a; }
  mx.addEventListener('finished', e => { if (e.action !== en || en === actes.Idle_A || fige) return; actes.Idle_A.reset().crossFadeFrom(en, 0.25, false).play(); en = actes.Idle_A; });
  return { objet, corps, os, geo, taille: geo.boundingBox.max.y, geste, repos: () => en === actes.Idle_A,
    sourire(k) { if (!D.barbe) { ouvert.visible = k > 0.3; clos.visible = !ouvert.visible; } },
    avance(dt) { mx.update(dt); prochain -= dt; if (prochain < -0.17) prochain = 2 + Math.random() * 3; const k = prochain > 0 ? 0 : sin(PI * min(1, -prochain / 0.17)); corps.morphTargetInfluences[0] = k; reflets.forEach(m => { m.visible = k < 0.5; }); },
    partie, fermer() { mx.stopAllAction(); mat.map.dispose(); geo.dispose(); } };
}
/* Un héros vivant dans une petite scène : const p = await portrait(boite, 'newton', { angle }) ; p.geste(nom) ; p.sourire(0..1) ; p.fermer(). Le dessin remplit la boîte. */
import { nouveauRendu, scenePortrait } from './perso3d.js';
export async function portrait(boite, nom, o) {
  o = o || {}; const h = await heros(nom), cv = document.createElement('canvas'), r = nouveauRendu(cv, { preserveDrawingBuffer: !!o.photo }), s = scenePortrait(r), cam = new THREE.PerspectiveCamera(24, 1, 0.1, 60); let vivant = true, avant = 0, L = 0, H = 0; cv.className = 'heros3d'; cv.setAttribute('aria-hidden', 'true'); r.setPixelRatio(min(devicePixelRatio || 1, 2)); h.objet.rotation.y = o.angle || 0; s.add(h.objet); boite.append(cv);
  function taille() { const l = boite.clientWidth, e = boite.clientHeight; if (!l || !e || (l === L && e === H)) return; L = l; H = e; r.setSize(l, e, false); cam.aspect = l / e; const bas = o.buste ? 0.95 : -0.08, haut = (o.buste ? 2.35 : 2.62), k = 2 * Math.tan(12 * PI / 180), d = max((haut - bas) / k, (o.buste ? 1.5 : 2.1) / k / cam.aspect); cam.position.set(0, (haut + bas) / 2 + 0.25, d + 0.4); cam.lookAt(0, (haut + bas) / 2, 0); cam.updateProjectionMatrix(); }
  const calme = matchMedia('(prefers-reduced-motion: reduce)').matches;
  function image(n) { if (!vivant) return; if (!cv.isConnected) { fermer(); return; } requestAnimationFrame(image); if (document.hidden) return; taille(); const dt = min(0.1, (n - avant) / 1000 || 0.016); avant = n; h.avance(calme ? 0 : dt); r.render(s, cam); }
  function fermer() { if (!vivant) return; vivant = false; h.fermer(); cv.remove(); r.dispose(); if (r.forceContextLoss) r.forceContextLoss(); }
  h.avance(0.4); taille(); requestAnimationFrame(image); return { geste: h.geste, sourire: h.sourire, fermer, toile: cv };
}
