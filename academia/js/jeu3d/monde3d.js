/* Académia : le village en 3D. Un miroir du jeu : la scène « monde » de Phaser (js/jeu/monde.js) continue de tout décider
   (marche, dialogues, Ombres, missions) sans se dessiner ; ici, chaque chose qu'elle montre a son double en volume.
   1. Le sol (tout ce qui est posé à plat) est photographié une fois et étendu par terre. Une maison ou un quartier : la même
      photo, pliée au pied du mur du fond, comme une boîte ouverte.
   2. Une pièce connue du décor devient son modèle (decor3d.js) ; un personnage ou une créature, le sien (humains3d.js,
      creatures3d.js) ; tout le reste (étoiles, flèches, cadenas, lettres) reste un dessin debout, face à nous.
   3. Toute l'équipe suit le héros, en file : le compagnon choisi d'abord, les autres derrière lui, sur ses pas.
   4. Un doigt qui touche marche ou parle, comme en 2D (Monde.toucher reçoit le même point) ; un doigt qui reste posé, le héros le suit ; deux doigts, ou le bouton rond en bas à droite, tournent la vue, tout autour dehors ; des flèches en bas à gauche, au doigt seulement ;
      deux doigts ou la molette rapprochent.
   Mesures : 1 unité = une case ; x de la carte vers la droite, z de la carte vers le bas (vers nous). */
import {THREE, calme3D, matiere, teinter} from "./commun3d.js";
// a part that does not come (network): its drawings stand in for it
const sinon = (nom, vide) => import(nom).catch(e => { console.warn(nom, e); return vide; });
const [{creerCreature, CREATURES3D}, {creerHumain, HUMAINS3D}, DECOR] = await Promise.all([sinon("./creatures3d.js", {CREATURES3D: []}),
  sinon("./humains3d.js", {HUMAINS3D: []}), sinon("./decor3d.js", {PIECES3D: []})]);

const U = CASE, TAU = Math.PI * 2, SOL_MAX = 60;      // drawings below this depth lie on the ground
const V = (x = 0, y = 0, z = 0) => new THREE.Vector3(x, y, z);
const lisser = (a, b, v, dt) => a + (b - a) * (1 - Math.exp(-v * dt));
const angleVers = (a, b, v, dt) => { const d = ((b - a + Math.PI) % TAU + TAU) % TAU - Math.PI; return a + d * (1 - Math.exp(-v * dt)); };
const HABITS = await sinon("./accessoires3d.js", null);
const haut = (x, z) => M && M.grand ? M.grand.haut(x, z) : 0;      // the height of the ground (a great building has floors: batiment3d.js)
let COMBAT = CREATURES3D.length ? await sinon("./combat3d.js", null) : null;
let R = null;            // the renderer, kept from one place to the next
let M = null;            // the place shown: {scene (Phaser), s, cam, doubles, ...}
let boucle = 0, avant = 0, qualite = 2, lents = 0, images = 0;

function rendu(){
  if (R) return R;
  const toile = document.createElement("canvas"); toile.id = "toile3d"; toile.setAttribute("aria-hidden", "true");
  document.getElementById("jeu").append(toile);
  R = new THREE.WebGLRenderer({canvas: toile, antialias: true, powerPreference: "high-performance"});
  R.outputColorSpace = THREE.SRGBColorSpace; R.toneMapping = THREE.NoToneMapping;      // the drawings keep their own colours
  R.shadowMap.enabled = true; R.shadowMap.type = THREE.PCFSoftShadowMap;
  toile.addEventListener("webglcontextlost", e => { e.preventDefault(); document.dispatchEvent(new CustomEvent("vue3d-perdue")); });
  gestes(toile);
  return R;
}
function tailler(){
  const w = innerWidth, h = innerHeight, k = Math.min(devicePixelRatio || 1, [1, 1.5, 2][qualite]);
  if (R.w3 === w && R.h3 === h && R.k3 === k) return;
  R.w3 = w; R.h3 = h; R.k3 = k; R.setPixelRatio(k); R.setSize(w, h); if (M) { M.cam.aspect = w / h; M.cam.updateProjectionMatrix(); }
}

/* ---------- textures: a drawing of the 2D game, given to the 3D one ---------- */
const TEX = new Map();
function textureDe(source){      // one per picture (a sheet serves all its drawings)
  let t = TEX.get(source);
  if (!t) {
    t = new THREE.Texture(source); t.colorSpace = THREE.SRGBColorSpace; t.flipY = false; t.needsUpdate = true; t.anisotropy = 4;
    t.generateMipmaps = true; t.minFilter = THREE.LinearMipmapLinearFilter; TEX.set(source, t);
  }
  return t;
}
const nomDe = o => { const k = o.texture && o.texture.key, f = o.frame && o.frame.name; return !k ? "" : f && f !== "__BASE" ? f : k; };

/* ---------- the ground ---------- */
const aPlat = o => o.depth < SOL_MAX && o.type !== "Graphics";
function photographierSol(scene){
  const l = scene.children.list.filter(o => aPlat(o) && o.visible).sort((a, b) => a.depth - b.depth);
  const k = Math.min(4, Math.floor(Math.min(4096, TEXTURE_MAX || 2048) / (LARG * U))) || 2, w = LARG * U * k, h = HAUT * U * k;
  return new Promise(ok => {
    const rt = scene.make.renderTexture({x: 0, y: 0, width: w, height: h}, false);
    rt.camera.setZoom(k).setOrigin(0, 0).setScroll(0, 0); rt.camera.roundPixels = false;
    const tuiles = l.filter(o => o.type === "TilemapLayer"), avant = tuiles.map(o => o.skipCull);
    tuiles.forEach(o => { o.skipCull = true; }); rt.camera.preRender();      // every tile, not only those on the 2D screen
    rt.draw(l); tuiles.forEach((o, i) => { o.skipCull = avant[i]; });
    rt.snapshot(im => { rt.destroy(); ok(im); });
  });
}
function planTexture(im, u0, v0, u1, v1, w, h){
  const g = new THREE.PlaneGeometry(w, h), uv = g.attributes.uv;
  for (let i = 0; i < 4; i++) uv.setXY(i, u0 + (u1 - u0) * uv.getX(i), v1 + (v0 - v1) * uv.getY(i));
  const t = textureDe(im);
  return new THREE.Mesh(g, new THREE.MeshLambertMaterial({map: t}));
}
function poserSol(im, m){
  const S = m.salle;
  if (!S) {
    const sol = planTexture(im, 0, 0, 1, 1, LARG, HAUT); sol.rotation.x = -Math.PI / 2; sol.position.set(LARG / 2, 0, HAUT / 2); sol.receiveShadow = true; m.s.add(sol);
    // beyond the edges: the same green (or the sea), far enough to meet the mist
    const loin = new THREE.Mesh(new THREE.PlaneGeometry(400, 400), new THREE.MeshLambertMaterial({color: m.scene.ile ? "#5db9ea" : "#4f9f58"}));
    loin.rotation.x = -Math.PI / 2; loin.position.set(LARG / 2, -.04, HAUT / 2); loin.receiveShadow = true; m.s.add(loin);
    return;
  }
  // a room or a quarter: folded where the first free row begins
  let pli = S.y + 1; for (let y = S.y; y < S.y + S.h; y++) if (m.scene.carte.bloque[y].slice(S.x, S.x + S.w).some(v => !v)) { pli = y; break; }
  m.pli = pli;
  const u0 = S.x / LARG, u1 = (S.x + S.w) / LARG, hMur = pli - S.y, hSol = S.y + S.h - pli;
  const sol = planTexture(im, u0, pli / HAUT, u1, (S.y + S.h) / HAUT, S.w, hSol); sol.rotation.x = -Math.PI / 2; sol.position.set(S.x + S.w / 2, 0, pli + hSol / 2); sol.receiveShadow = true;
  const mur = planTexture(im, u0, S.y / HAUT, u1, pli / HAUT, S.w, hMur); mur.position.set(S.x + S.w / 2, hMur / 2, pli); mur.receiveShadow = true;
  m.s.add(sol, mur);
}

/* ---------- the doubles ---------- */
const PLAN = new THREE.PlaneGeometry(1, 1);
// the row a drawing stands on, from its drawing order (profondeur, js/jeu/carte.js): what floats above it keeps its height
const pied = o => { const l = (o.depth - 100) / 10; return l >= 0 && l < HAUT + 2 ? Math.floor(l) + 1 : null; };
class Dessin {      // a drawing standing up, facing us
  constructor(o){
    this.o = o; this.g = new THREE.Group(); this.mat = new THREE.MeshBasicMaterial({transparent: true, alphaTest: .02, side: THREE.DoubleSide, fog: true});
    this.geo = PLAN.clone(); this.mesh = new THREE.Mesh(this.geo, this.mat); this.mesh.userData.o = o; this.g.add(this.mesh); this.cle = "";
  }
  maj(){
    const o = this.o, f = o.frame; if (!f || !f.source || !f.source.image) { this.g.visible = false; return; }
    const cle = f.source.image.src ? o.texture.key + f.name : o.texture.key + f.name + f.cutWidth + "x" + f.cutHeight + (o.text || "");
    if (cle !== this.cle) {
      this.cle = cle; const s = f.source, L = s.image.width || s.width, H = s.image.height || s.height, uv = this.geo.attributes.uv, u0 = f.cutX / L, v0 = f.cutY / H, u1 = Math.min(1, (f.cutX + f.cutWidth) / L), v1 = Math.min(1, (f.cutY + f.cutHeight) / H);
      [[u0, v0], [u1, v0], [u0, v1], [u1, v1]].forEach((c, i) => uv.setXY(i, ...c)); uv.needsUpdate = true;
      this.mat.map = textureDe(s.image); if (!s.image.src) { this.mat.map.dispose(); this.mat.map.needsUpdate = true; }      // a written word: its canvas may have changed size
      this.mat.needsUpdate = true;
    }
    const m = o.getWorldTransformMatrix(), ox = m.tx, oy = m.ty, w = o.width * Math.abs(m.scaleX) / U, h = o.height * Math.abs(m.scaleY) / U;
    const base = M.salle && oy / U < M.pli ? M.pli + .03 : this.haut(oy), y = Math.max(0, base - oy / U);
    this.g.position.set(ox / U, y + haut(ox / U, base - .3), base + .02 + (o.depth % 10) * .004);
    this.mesh.scale.set(w * (o.flipX ? -1 : 1), h, 1); this.mesh.position.set((.5 - o.originX) * w, (o.originY - .5) * h, 0);
    this.g.rotation.set(0, M.salle ? 0 : M.lacet, 0); this.mesh.rotation.z = -m.rotation;
    this.mat.opacity = Math.min(1, m3alpha(o)); this.mat.blending = o.blendMode === 1 ? THREE.AdditiveBlending : THREE.NormalBlending; this.mat.depthWrite = o.blendMode !== 1 && this.mat.opacity > .9;
    this.mat.color.set(o.tintTopLeft === undefined ? 0xffffff : o.tintTopLeft); this.mesh.renderOrder = o.depth > 1000 ? 5 : 0; this.mat.depthTest = o.depth <= 1000 || o.type === "Text" && !M.salle && Math.cos(M.lacet) < .4;      // seen from behind, the word over a door stays behind its house
  }
  haut(oy){ const p = pied(this.o); return p === null ? oy / U + 1.4 : Math.max(p, oy / U); }
  fin(){ this.mat.dispose(); this.geo.dispose(); }
}
class Papillon {      // two wings that beat, instead of a drawing turned toward us
  constructor(o){
    this.o = o; this.g = new THREE.Group(); this.t = Math.random() * 9; this.cap = 0; const bleu = /bleu/.test(nomDe(o)), m = c => new THREE.MeshLambertMaterial({color: c, side: THREE.DoubleSide}), aile = m(bleu ? "#4f8ff0" : "#ff9a3c"), bord = m(bleu ? "#28408f" : "#a8461e");
    const rond = (r, x, z, mat, y) => { const c = new THREE.Mesh(PAPILLON, mat); c.scale.set(r, 1, r * 1.25); c.position.set(x, y, z); return c; };
    this.ailes = [1, -1].map(s => { const a = new THREE.Group(); a.add(rond(.17, s * .16, .07, bord, 0), rond(.12, s * .16, .07, aile, .006), rond(.12, s * .12, -.13, bord, 0), rond(.08, s * .12, -.13, aile, .006)); this.g.add(a); return a; });
    const corps = new THREE.Mesh(CORPS_PAPILLON, m("#3a2a3f")); this.g.add(corps); this.g.scale.setScalar(.85); marquer(this.g, o);
  }
  maj(dt = .016){
    const o = this.o, m = o.getWorldTransformMatrix(), k = pied(o), x = m.tx / U, base = k === null ? m.ty / U + 1.4 : Math.max(k, m.ty / U), y = Math.max(.35, base - m.ty / U), p = this.g.position, dx = x - p.x, dz = base - p.z;
    if (Math.hypot(dx, dz) > .002) this.cap = angleVers(this.cap, Math.atan2(dx, dz), 5, dt); p.set(x, y, base); this.g.rotation.set(-.35, this.cap, 0, "YXZ"); this.t += dt * 15; const b = calme3D() ? .5 : .15 + (Math.sin(this.t) + 1) * .55; this.ailes[0].rotation.z = b; this.ailes[1].rotation.z = -b;
  }
  fin(){ this.g.traverse(x => { if (x.material) x.material.dispose(); }); }
}
const PAPILLON = new THREE.CircleGeometry(1, 16).rotateX(-Math.PI / 2), CORPS_PAPILLON = new THREE.CapsuleGeometry(.025, .22, 3, 6).rotateX(Math.PI / 2);
const m3alpha = o => { let a = o.alpha; for (let p = o.parentContainer; p; p = p.parentContainer) a *= p.alpha; return a; };
const GRANDES = /^(maison|porte|fenetre)_(dojo|albion|germania|duche|jardin|observatoire)/;      // bigger than drawn (js/jeu/carte.js)
class Piece {      // a piece of the scenery, in volume
  constructor(o, nom){ this.o = o; this.g = DECOR.creerPiece(nom); this.nom = nom; marquer(this.g, o); const e = GRANDES.test(nom) ? ECHELLE_MAISONS : 1; this.region = e > 1 ? /_(\w+?)(_|$)/.exec(nom + "_")[1] : null; this.g.scale.set(o.flipX ? -e : e, e, e);
    if (!this.region && new THREE.Box3().setFromObject(this.g).max.y > 2) this.region = this;      // tall and alone (the World Tree, a board, a clock): it hides the hero too
    if (this.region) this.g.traverse(x => { if (x.isMesh) { x.material = x.material.clone(); x.userData.plein = [x.material.transparent, x.material.opacity]; } });      // its own matter: it can turn see-through
    this.maj(true); }
  maj(neuf){ const o = this.o, k = pied(o); this.g.position.set(o.x / U, k !== null && o.y / U < k - .1 && o.y / U > k - 1.2 ? 0 : 0, o.y / U); if (neuf) ombrer(this.g); }
  fin(){}
}
function marquer(g, o){ g.traverse(x => { if (x.isMesh) x.userData.o = o; }); }
// ce qui brille ou laisse passer le jour (maillages « lueur » et « clair ») ne fait pas d'ombre
function ombrer(g, recoit = true){ g.traverse(x => { if (x.isMesh) { x.castShadow = !/^(lueur|clair|poil)/.test(x.name); x.receiveShadow = recoit; } }); }
class Vivant {     // a character: it goes where its drawing goes, and turns toward where it walks
  constructor(o, cle, creer){
    this.o = o; this.cle = cle; this.g = new THREE.Group(); this.cap = {bas: 0, haut: Math.PI, gauche: -Math.PI / 2, droite: Math.PI / 2}[o.dir] || 0; this.vise = this.cap; this.p = null; this.porte = null; this.mvt = 0;
    this.attente = new Dessin(o); this.g2 = this.attente.g;      // its drawing, until its model is there (or if it never comes)
    creer(cle).then(m => { if (this.mort || !m) return; this.m = teinter(m, o.hd); marquer(m.objet, o); this.famille = (/^([a-z]+)[1-4]$/.exec(cle) || [])[1]; this.habiller(); ombrer(m.objet, false); this.g.add(m.objet); this.g2.visible = false; }, () => {});
  }
  // what the child bought for it, changed at the shop or not
  habiller(){ const id = this.famille && HABITS ? accessoirePorte(this.famille) : null; if (id !== this.porte) { this.porte = id; HABITS.habiller(this.m, this.cle, id); } }
  maj(dt){
    const o = this.o; if (!this.m) return this.attente.maj();
    this.poser(o.x / U, (o.y - 7) / U, dt); this.g.visible = m3alpha(o) > .05;
    const f = o.frame && o.frame.name, joie = f === "joie" || f === "joie_petit";
    if (joie && !this.joie) this.m.jouer("joie"); this.joie = joie;
    if (f === "parle" && this.m.geste() === "repos") this.m.jouer("parle");
    const fixe = (o.y0 === undefined ? o.y : o.y0); void fixe;
  }
  poser(x, z, dt){
    if (!this.p) this.p = V(x, 0, z);
    const dx = x - this.p.x, dz = z - this.p.z, fait = Math.hypot(dx, dz), v = fait / Math.max(dt, .001), saut = Math.abs(dx) < .002 && Math.abs(dz) > 0 && !(this.o && (this.o.dir || this.o.marche));      // a drawing that hops goes up, not away
    if (v > 40) { this.p.set(x, 0, z); }
    else if (v > .4 && !saut) { this.vise = Math.atan2(dx, dz); this.mvt = .14; }
    else if (this.mvt <= 0 && this.o && this.o.dir) this.vise = {bas: 0, haut: Math.PI, gauche: -Math.PI / 2, droite: Math.PI / 2}[this.o.dir];
    this.mvt -= dt; this.p.set(x, 0, z); this.cap = angleVers(this.cap, this.vise, 12, dt);
    this.g.position.set(x, haut(x, z), z); this.g.rotation.y = this.cap; if (this.m) this.habiller();
    const g = this.m && this.m.geste(); if (this.m) { if (this.mvt > 0 && g !== "marche") this.m.jouer("marche"); else if (this.mvt <= 0 && g === "marche") this.m.jouer("repos"); this.m.temps(dt, v > 40 || saut ? 0 : fait); }
  }
  fin(){ this.mort = true; this.attente.fin(); }
}
const cleModele = o => o.hd || (o.texture && /^hd_/.test(o.texture.key) ? o.texture.key.slice(3) : "");
function double(o){
  const c = cleModele(o).split("~")[0];
  if (o.hd && CREATURES3D.includes(c)) return new Vivant(o, c, creerCreature);
  if (o.hd && HUMAINS3D.includes(c)) return new Vivant(o, c, creerHumain);
  const n = nomDe(o);
  if ((o.type === "Image" || o.type === "Sprite") && DECOR.PIECES3D.includes(n)) return new Piece(o, n);
  if (/^papillon(_bleu)?$/.test(n) && o.type === "Image") return new Papillon(o);
  return new Dessin(o);
}
// what has no double: the flat shadows and glows drawn for 2D, the outlines seen through a tree, the evening's veil
const ignorer = o => o.texture && /^(acc_|vh_ombre_perso)/.test(o.texture.key) || o.type === "Graphics" || o.type === "Rectangle" || o.type === "TileSprite" || o.type === "TilemapLayer" || o.type === "Zone" || !o.visible && !M.doubles.has(o)
  || M.grand && (M.grand.choses3D.has(o.texture && o.texture.key) || o.texture && /^mi_porte/.test(o.texture.key)) || o === M.exclu || o.texture && (o.texture.key === "__DEFAULT" || o.texture.key === "__MISSING") && !o.hd || o.texture && !o.hd && /^hd_/.test(o.texture.key);
function parcourir(liste, f){ for (const o of liste) { if (o.type === "Container") { if (o.visible) parcourir(o.list, f); } else f(o); } }

/* ---------- copies of the same piece, drawn all at once: the forest, the flowers, the tall grass ---------- */
function planter(m){
  const par = new Map();
  parcourir(m.scene.children.list, o => { if (aPlat(o) || !o.visible || o.type !== "Image") return; const n = nomDe(o); if (DECOR.PIECES3D.includes(n)) (par.get(n) || par.set(n, []).get(n)).push(o); });
  const mx = new THREE.Matrix4(), q = new THREE.Quaternion(), Y = V(0, 1, 0);
  par.forEach((l, n) => {
    const p = l.length > 1 && DECOR.geometriePiece && DECOR.geometriePiece(n); if (!p) return;
    const im = new THREE.InstancedMesh(p.geometrie, p.matiere, l.length); im.castShadow = !/^(fleurs|trefles|paquer|tapis)/.test(n); im.receiveShadow = true; im.userData.objets = l;
    l.forEach((o, i) => { const e = o.scaleY / (Math.abs(o.scaleX) || 1), t = /^(foret|arbre|sapin|fleurs)/.test(n) ? ((o.x * 7 + o.y * 13) % 628) / 100 : 0; q.setFromAxisAngle(Y, t); im.setMatrixAt(i, mx.compose(V(o.x / U, 0, o.y / U), q, V(1, e || 1, 1))); m.plantes.add(o); });
    if (/^(foret|arbre|sapin)/.test(n)) { p.geometrie.computeBoundingBox(); const g = p.geometrie.boundingBox; l.forEach((o, i) => { const base = new THREE.Matrix4(); im.getMatrixAt(i, base); m.arbres.push({im, i, base, x: o.x / U, z: o.y / U, h: g.max.y, r: Math.min(1.5, (g.max.x - g.min.x) / 2), e: 1, but: 1}); }); }
    im.computeBoundingSphere(); m.s.add(im); m.touchables.push(im);
  });
}

/* ---------- the place ---------- */
async function monter(scene){
  const grand = scene.archipel ? await (await import("./archipel3d.js")).creerArchipel(scene) : scene.carte.grand ? await (await import("./batiment3d.js")).creerBatiment(scene) : null, im = grand ? null : await photographierSol(scene); if (!scene.sys.isActive() && !scene.sys.isSleeping()) return null;
  const s = new THREE.Scene(), soir = typeof vuAujourdhui === "function" && vuAujourdhui("soir") && momentDuJour() === "soir", dedans = !!scene.interieur;
  const ciel = grand ? grand.ciel || "#2E2348" : dedans ? "#6b2f45" : soir ? "#f3b59a" : "#a9dcf7"; s.background = new THREE.Color(ciel); if (!scene.carte.salle) s.fog = new THREE.Fog(ciel, 26, 62);
  const m = {scene, s, grand, salle: grand ? null : scene.carte.salle || null, doubles: new Map(), plantes: new Set(), touchables: [], arbres: [], cam: new THREE.PerspectiveCamera(32, innerWidth / innerHeight, .5, 160), lacet: 0, tangage: .72, zoom: 1, vu: null, equipe: [], trace: []};
  m.lampe = new THREE.DirectionalLight(soir ? "#ffb47a" : "#fff1d6", soir ? 2 : 2.35); m.lampe.castShadow = true; m.lampe.shadow.mapSize.set(2048, 2048); m.lampe.shadow.radius = 4; m.lampe.shadow.bias = -.0008; m.lampe.shadow.normalBias = .03;
  Object.assign(m.lampe.shadow.camera, {left: -15, right: 15, top: 15, bottom: -13, near: 1, far: 60}); s.add(m.lampe, m.lampe.target, new THREE.HemisphereLight(soir ? "#ffd9c8" : "#e8f4ff", soir ? "#7a6a8c" : "#9dbb84", soir ? 1.35 : 1.75));
  if (grand) { if (grand.ciel) s.fog = new THREE.Fog(ciel, 30, 75); else s.children.forEach(l => { if (l.isHemisphereLight) { l.color.set("#FFF4E6"); l.groundColor.set("#D9A884"); } }); s.add(grand.objet); m.touchables.push(...grand.touchables); m.tangage = grand.ile ? .66 : .8; } else poserSol(im, m);
  M = m; planter(m); suivre(0, true); cadrer(0, true);
  return m;
}
function demonter(){ if (!M) return; if (M.grand) M.grand.fin(); M.doubles.forEach(d => d.fin()); M.equipe.forEach(d => d.fin()); M.s.traverse(x => { if (x.isInstancedMesh) x.dispose(); }); M = null; TEX.forEach((t, k) => { if (!k.src) { t.dispose(); TEX.delete(k); } }); }

function suivre(dt, neuf){
  const vus = new Set();
  parcourir(M.scene.children.list, o => {
    if (aPlat(o) || M.plantes.has(o) || ignorer(o)) return;
    let d = M.doubles.get(o); const n = d instanceof Piece && nomDe(o) !== d.nom;
    if (n || d && d.cle && d instanceof Vivant && cleModele(o).split("~")[0] !== d.cle) { M.s.remove(d.g); if (d.g2) M.s.remove(d.g2); d.fin(); d = null; }
    if (!d) { d = double(o); M.doubles.set(o, d); M.s.add(d.g); if (d.g2) M.s.add(d.g2); }
    vus.add(o); d.g.visible = o.visible; if (d.g2) d.g2.visible = o.visible && !d.m; if (o.visible) d.maj(dt);
  });
  M.doubles.forEach((d, o) => { if (!vus.has(o)) { M.s.remove(d.g); if (d.g2) M.s.remove(d.g2); d.fin(); M.doubles.delete(o); } });
  equipe(dt, neuf); if (!dessous.t || ++dessous.t > 5) { dessous.t = 1; dessous(); } voiler(dt);
}
// a house, or a tall piece, between the camera and the hero turns see-through, with its door and its windows, and comes back after
let cachee = null; const OEIL = new THREE.Raycaster();
function dessous(){
  const h = M.scene.heros; cachee = null; if (!h || M.salle || M.grand) return; seBaisser(h);
  const but = V(h.x / U, 1, (h.y - 7) / U), d = but.clone().sub(M.cam.position), l = d.length(); OEIL.set(M.cam.position, d.normalize()); OEIL.far = l - .8;
  for (const p of M.doubles.values()) if (p.region && (p.region === p || /^maison_/.test(p.nom))) {
    if (!p.boite) p.boite = new THREE.Box3().setFromObject(p.g);
    if (OEIL.ray.intersectsBox(p.boite) && OEIL.intersectObject(p.g, true).length) { cachee = p.region; return; }
  }
}
// a tree of the wood between the camera and the hero bends down to a bush, and grows back after
const MA = new THREE.Matrix4();
function seBaisser(h){
  const c = M.cam.position, hx = h.x / U, hz = (h.y - 7) / U, dx = hx - c.x, dz = hz - c.z, n = dx * dx + dz * dz || 1;
  for (const a of M.arbres) { const k = ((a.x - c.x) * dx + (a.z - c.z) * dz) / n, loin = Math.hypot(a.x - c.x - k * dx, a.z - c.z - k * dz), y = c.y + (.9 - c.y) * Math.min(1, k + a.r / Math.sqrt(n)); a.but = k > 0 && k < 1 && loin < a.r + .35 && y < a.h ? .2 : 1; }
}
function voiler(dt){
  for (const a of M.arbres) if (a.e !== a.but) { a.e = Math.abs(a.e - a.but) < .02 ? a.but : a.e + (a.but - a.e) * Math.min(1, (dt || .016) * 8); a.im.setMatrixAt(a.i, MA.makeScale(a.e, a.e, a.e).premultiply(a.base)); a.im.instanceMatrix.needsUpdate = true; }
  M.doubles.forEach(p => { if (!p.region) return;
    const but = p.region === cachee ? .2 : 1, a = p.voile === undefined ? 1 : p.voile; if (a === but) return;
    p.voile = Math.abs(a - but) < .02 ? but : a + (but - a) * Math.min(1, (dt || .016) * 8);
    p.g.traverse(x => { if (!x.isMesh || !x.userData.plein) return; const [t, o] = x.userData.plein; x.material.transparent = t || p.voile < 1; x.material.opacity = o * p.voile; x.material.needsUpdate = true; });
  });
}
// the rest of the team walks behind the companion, on the hero's steps
function equipe(dt){
  const h = M.scene.heros, p = P(); if (!h || !p) return;
  const x = h.x / U, z = (h.y - 7) / U, t = M.trace, d0 = t[0]; if (!d0 || Math.hypot(x - d0[0], z - d0[1]) > .08) { t.unshift([x, z]); if (t.length > 160) t.length = 160; }
  const autres = M.salle && M.scene.interieur ? [] : p.compagnons.filter(c => c.id !== p.actif).slice(0, 5), noms = autres.map(cleDe).join();
  if (noms !== M.noms) {
    M.noms = noms; M.equipe.forEach(d => { M.s.remove(d.g); d.fin(); });
    M.equipe = autres.filter(c => CREATURES3D.includes(cleDe(c))).map(c => { const d = new Vivant({x: h.x, y: h.y, frame: null, alpha: 1}, cleDe(c), creerCreature); d.o = null; M.s.add(d.g); return d; });
  }
  let i = 0, fait = 0;
  M.equipe.forEach((d, n) => {
    const loin = 1.95 + n * .95; while (i < t.length - 1 && fait < loin) { fait += Math.hypot(t[i][0] - t[i + 1][0], t[i][1] - t[i + 1][1]); i++; }
    const c = t[i] || [x, z]; let vx = c[0], vz = c[1];
    if (fait < loin) { const l = attendre(n); vx = l[0]; vz = l[1]; }      // not enough steps yet: beside the hero
    if (!d.v) d.v = V(vx, 0, vz); d.v.x = lisser(d.v.x, vx, 7, dt || .016); d.v.z = lisser(d.v.z, vz, 7, dt || .016);
    if (d.m) d.poser(d.v.x, d.v.z, dt || .016);
  });
}
const TOUR = [[-2, 0], [2, 0], [-2, 1], [2, 1], [-1, -1], [1, -1], [-1, 1], [1, 1], [0, 2], [0, -2]];      // at his sides first: nobody stands before the hero
function attendre(n){
  if (!M.places) { const c = M.scene.case; M.places = TOUR.filter(([a, b]) => M.scene.libre(c.x + a, c.y + b)).map(([a, b]) => [c.x + a + .5, c.y + b + .5]); if (!M.places.length) M.places = [[c.x + .5, c.y + .5]]; }
  return M.places[n % M.places.length];
}

/* ---------- the camera ---------- */
// dehors, au village et sur l'île, on fait le tour complet ; dans une maison, les murs ne laissent voir que par devant
const autour = () => !!M && !M.salle && !M.grand;
// 0 to 1: how near he is to the front of a house; the camera steps back then, to show it whole, up to its roof
function devantMaison(x, z){
  let v = 0; for (const p of M.scene.carte.portes) { const dz = z - p.y - .5, dx = Math.abs(x - p.x - .5); if (dz > -1.2 && dz < 6) v = Math.max(v, Math.min(1, (6 - Math.max(dz, 2)) / 3) * Math.max(0, Math.min(1, (7 - dx) / 3))); }
  return v;
}
function cadrer(dt, neuf){
  const c = M.cam, S = M.salle, h = M.scene.heros, r = innerWidth / innerHeight; let x, z, d, dehors = 0;
  if (M.vise != null) { M.lacet = lisser(M.lacet, M.vise, 7, dt || .016); if (Math.abs(M.lacet - M.vise) < .004) { M.lacet = M.vise; M.vise = null; } }
  const face = Math.max(0, Math.cos(M.lacet)), G = M.grand, q = G && ecranCourant === "passage" && PASSAGE.q;      // a question: the passage is looked at, above the panel
  if (S) { x = S.x + S.w / 2; z = S.y + S.h * .56; const t = Math.tan(c.fov * Math.PI / 360); d = Math.max((S.w + .6) / 2 / t / r, S.h * .86 / 2 / t) + S.h * .22; }
  else { x = h.x / U; z = (h.y - 7) / U; d = Math.max(15, Math.min(23, 15 * Math.max(1, .95 / r))) * M.zoom;
    if (M.scene.portes && !M.scene.ile && !G) { const p = devantMaison(x, z) * face; M.recul = M.recul === undefined || neuf ? p : lisser(M.recul, p, 2.2, dt); d *= 1.14 + .42 * M.recul; z -= 2.6 * M.recul; } }
  if (G) { if (q) { x = q.x + q.w / 2; z = q.y + q.h / 2 + (r > 1 ? 3.6 : 4.4); } else if (G.cadre) { const c = G.cadre; x = Math.min(c.x[1], Math.max(c.x[0], x)); z = Math.min(c.z[1], Math.max(c.z[0], z)) - 2.2; d *= 1.95; } else { const w = Math.max(0, Math.min(1, (z - 30) / 3)) * 5; const l = Math.max(0, Math.min(1, (z - 23) / 2)) * (r > 1 ? 5 : 8); x = Math.min(26 + l, Math.max(18 - l, x));      /* in front of the house one walks further to the sides */ z = Math.min(HAUT - (w ? 2.6 : 4.6), Math.max(3.4, z)); dehors = w / 5; M.dehors = M.dehors === undefined || neuf ? dehors : lisser(M.dehors, dehors, 2.2, dt); d *= 1 + .55 * M.dehors; z -= M.dehors * (4.2 - Math.max(0, Math.min(3, z - HAUT + 7)) * (r > 1 ? 1 : .35)); }
    // in front of the weights: all of them in view, with the slab (js/jeu/epreuve_poids.js)
    const e = !q && epreuveDe(M.scene.interieur), k = e && dansCases(e.pres, Math.floor(h.x / U), Math.floor((h.y - 7) / U)) ? 1 : 0; M.epreuve = M.epreuve === undefined || neuf ? k : lisser(M.epreuve, k, 3, dt);
    if (M.epreuve > .001) { const t = Math.tan(c.fov * Math.PI / 360) * 2 * r; if (k) x = e.vue[0]; if (e.recul) z -= e.recul * (r < 1 ? 1 : .5) * M.epreuve; d += Math.max(0, (e.large || 9.9) / t - d) * M.epreuve; } }
  if (G && M.s.fog) { M.s.fog.near = Math.max(30, d + 12); M.s.fog.far = Math.max(75, d + 60); }
  if (!G && !S && M.s.fog) { M.s.fog.near = Math.max(26, d + 9); M.s.fog.far = Math.max(62, d + 46); }      // the mist begins behind what he looks at
  const dlg = typeof dialogueOuvert === "function" && dialogueOuvert(), bas = S ? 0 : dlg ? 1.6 : .2;
  if (autour()) { x += Math.sin(M.lacet) * bas; z += Math.cos(M.lacet) * bas; } else z += bas;      /* a little lower on the screen, from any side */
  if (!M.vu || neuf) M.vu = V(x, 0, z); else { M.vu.x = lisser(M.vu.x, x, 6, dt); M.vu.z = lisser(M.vu.z, z, 6, dt); }
  const sol = G ? haut(h.x / U, (h.y - 7) / U) : 0; M.sol = M.sol === undefined || neuf ? sol : lisser(M.sol, sol, 5, dt);
  const l = S ? M.lacet * .35 : M.lacet, t = S ? .62 : M.tangage - (G && !q ? .2 * (M.dehors || 0) : 0), y = (S ? 1.1 : .7) + M.sol;
  c.position.set(M.vu.x + Math.sin(l) * Math.cos(t) * d, y + Math.sin(t) * d, M.vu.z + Math.cos(l) * Math.cos(t) * d); c.lookAt(M.vu.x, y, M.vu.z);
  M.lampe.position.set(M.vu.x - (G ? 5 : 9), 20 + M.sol, M.vu.z + 7); M.lampe.target.position.set(M.vu.x, M.sol, M.vu.z - 1);
  if (G) G.maj(dt, {x: h.x / U, z: (h.y - 7) / U}, c);
}
export function ecranDe(wx, wy){
  if (!M) return null; const v = V(wx / U, .8 + haut(wx / U, wy / U), wy / U + .8).project(M.cam); return [(v.x + 1) / 2 * innerWidth, (1 - v.y) / 2 * innerHeight];
}

/* ---------- the fingers ---------- */
const rayon = new THREE.Raycaster(), SOL = new THREE.Plane(V(0, 1, 0), 0);
// where a ray meets the ground: the plane of the village, or the floors and stairs of a great building
function auSol(){ if (!M.grand) return rayon.ray.intersectPlane(SOL, V()); const t = rayon.intersectObjects(M.grand.sols, false)[0]; return t ? t.point : null; }
const tuileDe = o => { for (; o; o = o.parent) if (o.userData.tuile) return o.userData.tuile; return null; };
function toucher(cx, cy){
  if (!M || ecranCourant !== "monde") return;
  rayon.setFromCamera(new THREE.Vector2(cx / innerWidth * 2 - 1, 1 - cy / innerHeight * 2), M.cam);
  const l = []; M.doubles.forEach(d => { if (d.g.visible && !(d instanceof Dessin && d.o.depth > 1000)) l.push(d.g); if (d.g2 && d.g2.visible) l.push(d.g2); });
  const vus = rayon.intersectObjects(l.concat(M.touchables), true).filter(t => !(t.object.material.opacity < .2)), h = vus.find(t => t.object.userData.avant) || vus[0] /* avant : touché même derrière une créature assise devant */, s = auSol(), tu = h && tuileDe(h.object);
  let wx, wy;
  if (tu) { wx = (tu[0] + .5) * U; wy = (tu[1] + .5) * U; }
  else if (h && h.object.userData.o || h && h.object.userData.objets) {      // a thing standing: the same height on its drawing
    const o = h.object.userData.objets ? h.object.userData.objets[h.instanceId] : h.object.userData.o, basse = /^(fleurs|trefles|paquer|tapis|herbe)/.test(nomDe(o));
    if (basse && s) { wx = s.x * U; wy = s.z * U; }
    else { wx = o.x + (h.point.x - o.x / U) * U * .8; wy = o.y - Math.max(1, Math.min(h.point.y * U, (o.displayHeight || U) * .92)); if (o.parentContainer) { const m = o.getWorldTransformMatrix(); wx = m.tx; wy = m.ty; } }
  } else if (s) { wx = s.x * U; wy = s.z * U; } else return;
  M.scene.guide.toucher(); M.scene.toucher({worldX: wx, worldY: wy, upElement: JEU.canvas});
}
/* Un toucher : le héros y va, même si le doigt a un peu bougé. Un doigt qui reste posé ou qui se promène : le héros le suit. Deux doigts qui bougent
   (ou le bouton droit de la souris) : la vue tourne et s'approche. Une paume posée ne gêne pas : c'est le dernier doigt arrivé qui compte. */
const TAPE = 34, TENIR = 380; let suivi = null;
function gestes(t){
  const doigts = new Map(); let vue = false, ecart = 0;
  const loin = () => { const [a, b] = [...doigts.values()]; return Math.hypot(a.x - b.x, a.y - b.y); }, bouge = d => Math.hypot(d.x - d.x0, d.y - d.y0);
  const tourner = (dx, dy) => { M.vise = null; M.lacet -= dx * .005; if (!autour()) M.lacet = Math.min(.9, Math.max(-.9, M.lacet)); M.tangage = Math.min(1.05, Math.max(.42, M.tangage + dy * .003)); };
  t.addEventListener("pointerdown", e => {
    if (e.isPrimary) doigts.clear();      // un premier doigt : aucun autre n'est posé, même si l'on n'a pas vu partir le dernier
    try { t.setPointerCapture(e.pointerId); } catch (_) { /* déjà levé */ }
    const d = {x: e.clientX, y: e.clientY, x0: e.clientX, y0: e.clientY, t: performance.now(), droit: e.button === 2}; doigts.set(e.pointerId, d);
    if (doigts.size === 1) vue = false; else ecart = loin(); suivi = d.droit ? null : d;
  });
  t.addEventListener("pointermove", e => {
    const d = doigts.get(e.pointerId); if (!d || !M) return; const dx = e.clientX - d.x, dy = e.clientY - d.y; d.x = e.clientX; d.y = e.clientY;
    if (d.droit) { vue = true; return tourner(dx, dy); }
    if (doigts.size === 2 && !vue && [...doigts.values()].every(q => bouge(q) > 12)) { vue = true; suivi = null; ecart = loin(); M.scene.tenu = false; return; }
    if (vue && doigts.size > 1) { const n = loin(); if (ecart > 0) M.zoom = Math.min(1.5, Math.max(.55, M.zoom * ecart / n)); ecart = n; tourner(dx * .5, dy * .5); }
  });
  const leve = e => {
    const d = doigts.get(e.pointerId); if (!d) return; doigts.delete(e.pointerId); const sien = suivi === d; if (sien) suivi = null;
    if (vue || d.droit || !sien) { if (!doigts.size) vue = false; return; }
    if (e.type !== "pointerup") { if (M) M.scene.tenu = false; return; }
    if (d.suit) { if (M) finSuivi(d); } else toucher(d.x0, d.y0);
  };
  for (const n of ["pointerup", "pointercancel", "lostpointercapture"]) t.addEventListener(n, leve);
  t.addEventListener("contextmenu", e => e.preventDefault());
  t.addEventListener("wheel", e => { e.preventDefault(); if (M) M.zoom = Math.min(1.5, Math.max(.55, M.zoom * (1 + e.deltaY * .001))); }, {passive: false});
}
// le point du sol sous le doigt, en unités du jeu
function solSous(d){ rayon.setFromCamera(new THREE.Vector2(d.x / innerWidth * 2 - 1, 1 - d.y / innerHeight * 2), M.cam); const s = auSol(); return s && [s.x * U, s.z * U]; }
function tenir(){
  const d = suivi; if (!d || !M) return; const loinDe = Math.hypot(d.x - d.x0, d.y - d.y0);
  if (!d.suit && loinDe < TAPE && performance.now() - d.t < TENIR) return;
  if (!d.suit) { d.suit = true; M.scene.guide.toucher(); if (typeof dialogueOuvert === "function" && dialogueOuvert()) { d.suit = false; suivi = null; return; } }
  const s = solSous(d); if (s) M.scene.suivreDoigt(s[0], s[1]);
}
// le doigt se lève : resté sur place, c'était un long toucher (une maison, un habitant) ; sinon le héros finit son chemin
function finSuivi(d){ M.scene.tenu = false; M.scene.doigtSur = null; if (Math.hypot(d.x - d.x0, d.y - d.y0) < TAPE) toucher(d.x0, d.y0); }

/* ---------- les flèches, en bas à gauche : on pose le doigt dessus, on le fait tourner, le héros marche ---------- */
let pave = null; window.PAVE_DIR = null;
// drawn for a finger only: with a mouse, one clicks where to go, and the keyboard has its own arrows; what was used last decides
let auDoigt = !(window.matchMedia && matchMedia("(hover: hover) and (pointer: fine)").matches);
for (const n of ["pointerdown", "pointermove"]) addEventListener(n, e => { if (e.isTrusted || n === "pointerdown") { if (e.pointerType === "mouse") { if (!pave || pave.doigt == null) auDoigt = false; } else if (e.pointerType === "touch") auDoigt = true; } }, {capture: true, passive: true});
function faireBouton(){
  pave = document.createElement("div"); pave.id = "pave3d"; pave.hidden = true; pave.setAttribute("role", "group"); pave.setAttribute("aria-label", "Flèches pour marcher");
  pave.innerHTML = [["haut", 0], ["droite", 90], ["bas", 180], ["gauche", 270]].map(([n, a]) => `<i class="${n}"><svg viewBox="0 0 40 40" style="transform:rotate(${a}deg)" aria-hidden="true"><path d="M20 8 33 26a2.500 2.500 0 0 1-2 4H9a2.500 2.500 0 0 1-2-4z"/></svg></i>`).join("");
  const lire = e => {
    const r = pave.getBoundingClientRect(), x = e.clientX - r.left - r.width / 2, y = e.clientY - r.top - r.height / 2, n = Math.hypot(x, y); if (n < r.width * .09) return montrer3(null);
    // la direction de l'écran, ramenée à celle du village quand la vue est tournée
    montrer3(Math.round(Math.atan2(y, x) / (Math.PI / 4)));
  };
  const montrer3 = k => { const a = k === null ? 0 : k * Math.PI / 4, dx = k === null ? 0 : Math.round(Math.cos(a)), dy = k === null ? 0 : Math.round(Math.sin(a)); for (const [n, o] of [["haut", dy < 0], ["bas", dy > 0], ["gauche", dx < 0], ["droite", dx > 0]]) pave.querySelector("." + n).classList.toggle("tient", o); pave.angle = k === null ? null : a; };
  const lacher = () => { pave.angle = null; pave.style.bottom = ""; window.PAVE_DIR = null; pave.querySelectorAll(".tient").forEach(i => i.classList.remove("tient")); };
  pave.addEventListener("pointerdown", e => { e.preventDefault(); try { pave.setPointerCapture(e.pointerId); } catch (_) { /* déjà levé */ } pave.doigt = e.pointerId; pave.images = 0; pave.fin = null; pave.style.bottom = getComputedStyle(pave).bottom;      /* elle ne bouge plus sous le doigt */ if (M) M.scene.tenu = false; lire(e); });
  pave.addEventListener("pointermove", e => { if (pave.doigt === e.pointerId) lire(e); });
  for (const n of ["pointerup", "pointercancel", "lostpointercapture"]) pave.addEventListener(n, e => { if (pave.doigt === e.pointerId) { pave.doigt = null; pave.fin = lacher; } });
  pave.addEventListener("contextmenu", e => e.preventDefault());
  document.getElementById("jeu").append(pave); return pave;
}
// tourner autour du héros sans deux doigts : un toucher, un huitième de tour ; le doigt posé, la vue continue
let tourneur = null;
function faireTourneur(){
  const b = tourneur = document.createElement("button"); b.id = "tour3d"; b.type = "button"; b.hidden = true; b.setAttribute("aria-label", "Tourner autour de toi");
  b.innerHTML = '<svg viewBox="0 0 48 48" aria-hidden="true"><path d="M38 17A17 13 0 1 0 41 27"/><path class="p" d="M43 8v13H30z"/><circle cx="24" cy="25" r="4.500"/></svg>';
  const cran = () => { if (M) M.vise = Math.round((M.vise == null ? M.lacet : M.vise) / (Math.PI / 4) + 1) * Math.PI / 4; };
  b.addEventListener("pointerdown", e => { e.preventDefault(); try { b.setPointerCapture(e.pointerId); } catch (_) { /* déjà levé */ } b.depuis = performance.now(); });
  for (const n of ["pointerup", "pointercancel"]) b.addEventListener(n, () => { if (b.depuis && !b.tient) { if (n === "pointerup") cran(); } b.depuis = 0; b.tient = false; });
  b.addEventListener("click", e => { if (!e.detail) cran(); }); b.addEventListener("contextmenu", e => e.preventDefault());
  document.getElementById("jeu").append(b); return b;
}
function tournerVue(actif, dt){
  const b = tourneur || faireTourneur(), cache = !actif || !autour() || typeof dialogueOuvert === "function" && dialogueOuvert(); if (b.hidden !== cache) { b.hidden = cache; b.depuis = 0; b.tient = false; }
  if (!cache && b.depuis && performance.now() - b.depuis > 350) { b.tient = true; M.vise = null; M.lacet += dt * 1.5; }
  window.VUE_LACET = cache && !(M && M.grand) || !M ? 0 : M.lacet;      // the keyboard's arrows follow the view (js/jeu/monde.js)
}
function fleches(actif){
  const p = pave || faireBouton(), cache = !actif || !auDoigt || typeof dialogueOuvert === "function" && dialogueOuvert(); if (p.hidden !== cache) { p.hidden = cache; if (cache) { p.angle = null; window.PAVE_DIR = null; } }
  if (p.fin && (cache || p.angle == null || ++p.images > 4)) { p.fin(); p.fin = null; }      // a quick tap is still one step: it lasts a few images
  if (p.angle == null || cache) { window.PAVE_DIR = null; return; }
  const a = p.angle - (M ? M.salle ? M.lacet * .35 : M.lacet : 0), k = Math.round(a / (Math.PI / 4)) * Math.PI / 4; window.PAVE_DIR = [Math.round(Math.cos(k)), Math.round(Math.sin(k))];
}
// un anneau au sol, là où le héros va
let but = null;
function marquerBut(t){
  if (!but) { but = new THREE.Group(); const m = (c, o) => new THREE.MeshBasicMaterial({color: c, transparent: true, opacity: o, depthWrite: false}), a = new THREE.Mesh(new THREE.RingGeometry(.3, .42, 40), m("#ffffff", .95)), b = new THREE.Mesh(new THREE.CircleGeometry(.3, 40), m("#ffd45c", .55)); for (const x of [a, b]) { x.rotation.x = -Math.PI / 2; x.renderOrder = 3; but.add(x); } }
  const c = M.scene.chemin, z = c && c.length ? c[c.length - 1] : null; if (z) but.vise = z; else if (!M.scene.enMarche) but.vise = null;
  if (but.parent !== M.s) M.s.add(but); but.visible = !!but.vise && !window.PAVE_DIR; if (but.visible) { but.position.set(but.vise[0] + .5, .055 + haut(but.vise[0] + .5, but.vise[1] + .5), but.vise[1] + .5); but.scale.setScalar(1 + Math.sin(t * .008) * .12); }
}
// la première fois, le jeu dit comment marcher
function expliquer(){
  try { if (localStorage.getItem("academia.marche3d")) return; localStorage.setItem("academia.marche3d", "1"); } catch (e) { return; }
  const t = auDoigt ? "Pose ton doigt : ton héros te suit ! Tu peux aussi toucher les flèches, et tourner autour de toi avec le bouton rond." : "Clique où tu veux aller : ton héros y court ! Les flèches du clavier marchent aussi."; if (typeof toast === "function") toast(t, 6000); if (typeof apresRedit === "function") apresRedit(() => dire(t));
}

/* ---------- the loop: only while the village is on screen ---------- */
let voulue = false, enCours = null;
function tour(t){
  boucle = requestAnimationFrame(tour); const dt = Math.min(.05, (t - avant) / 1000 || .016), reel = t - avant; avant = t;
  const fc = COMBAT && JEU.scene.getScene("combat"); if (voulue && fc && fc.sys.isActive() && fc.pret && fc.lui && fc.lui.active) try { COMBAT.combat(fc, dt); } catch (e) { console.warn(e); COMBAT = null; }
  const sc = JEU.scene.getScene("monde"), actif = voulue && sc && sc.sys.isActive() && sc.heros && (ecranCourant === "monde" || ecranCourant === "passage" && !!M && !!M.grand);
  R.domElement.style.visibility = actif && M && M.scene.naissance === M.ne ? "visible" : "hidden";
  if (!actif) { fleches(false); tournerVue(false); suivi = null; return; }
  if (!M || M.ne !== sc.naissance) {
    if (!enCours) { demonter(); const ne = sc.naissance; enCours = monter(sc).then(m => { if (m) { m.ne = ne; sc.cameras.main.setVisible(false); } }).catch(e => { console.error(e); document.dispatchEvent(new CustomEvent("vue3d-perdue")); }).finally(() => { enCours = null; }); }
    return;
  }
  if (document.hidden) return;
  tenir(); fleches(ecranCourant === "monde"); tournerVue(ecranCourant === "monde", dt); marquerBut(t); tailler(); suivre(dt); cadrer(dt); if (!M.pret) { M.pret = true; if (!M.salle) setTimeout(() => { if (voulue && M && !M.salle && ecranCourant === "monde" && !document.querySelector(".bulle-village:not([hidden])") && !dialogueOuvert()) expliquer(); }, 1500); document.dispatchEvent(new CustomEvent("vue3d-prete")); } R.render(M.s, M.cam);
  // too slow for this tablet: fewer pixels, then no cast shadows
  if (++images > 20 && reel < 500) { lents = reel > 42 ? lents + 1 : Math.max(0, lents - 1); if (lents > 45) { lents = 0; images = 0; if (qualite > 0) window.POIL_MAX = [5, 8][--qualite]; else if (R.shadowMap.enabled) { R.shadowMap.enabled = false; M.s.traverse(x => { if (x.material) x.material.needsUpdate = true; }); } } }
}
export function allumer(){ voulue = true; rendu(); R.domElement.hidden = false; if (!boucle) { avant = performance.now(); boucle = requestAnimationFrame(tour); } }
export function eteindre(){ voulue = false; fleches(false); tournerVue(false); window.VUE_LACET = 0; cancelAnimationFrame(boucle); boucle = 0; const s = M && M.scene; demonter(); if (R) R.domElement.hidden = true; const sc = JEU.scene.getScene("monde"); if (sc && sc.cameras && sc.cameras.main) sc.cameras.main.setVisible(true); void s; }
// is the hero seen? (outils-jeux/autour3d.js) : what stands, still solid, between the camera and his head
export function devantHeros(){
  const h = M.scene.heros, d = V(h.x / U, 1.3, (h.y - 7) / U).sub(M.cam.position), l = d.length(), sien = M.doubles.get(h); OEIL.set(M.cam.position, d.normalize()); OEIL.far = l - .9;
  const tout = [...M.touchables]; M.doubles.forEach(x => { if (x !== sien && !(x instanceof Dessin) && !(x instanceof Vivant) && x.g.visible) tout.push(x.g); }); const t = OEIL.intersectObjects(tout, true).find(x => !(x.object.material.opacity < .5)); return t ? nomDe(t.object.userData.o || t.object.userData.objets[t.instanceId]) : null;
}
export const etat = () => ({R, M, qualite});
