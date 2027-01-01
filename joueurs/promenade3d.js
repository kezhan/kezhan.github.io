/* La promenade en 3D, commune à tous les vrais lieux (jeu-3d-tour, jeu-3d-luxembourg) : un personnage qui marche au doigt dans un lieu à l'échelle (1 = un mètre), une caméra qui le suit ou se pose, des signes que l'on approche.
 * promenade(cv, joueur, calme, dire, preparer) ; preparer(outils) rend le lieu :
 *   { signes: { id: Vector3 }, depart, objets: [Object3D], anime(t, dt, calme), borner(p), obstacles(p, dx, dz, pas), recul(id), lacet, tangage, ombre: { cadre: { left… }, distance, centre }, brume: [debut, fin], premiere: { oeil, regard }, jour: [soleil, ciel, couleur du ciel, couleur du sol] (la force des deux lumières), direct (arriver tout de suite près du personnage, sans voler), tenirCamera(o, pos) (pour ne pas traverser un mur) }
 * foule : { lieu, n, enfants, pigeons, chiens, chats, places } (foule3d.js) : des gens qui se promènent et à qui l'on parle ; sans elle, le lieu est désert.
 * Un plan peut avoir vitesse (3,2 d'ordinaire ; 60 : la caméra colle à ce qui tombe).
 * Un sol en pente : le lieu donne sol(x, z), sa hauteur ; et chemin(de, vers) → [[x, z]…] pour contourner ce qui gêne (jeu-3d-luxembourg/monde-kinneksbond.js). lumieres: false : tout est déjà éclairé dans les images, pas d'ombre à calculer.
 * dire : { pres(id ou null), touche(id), nom(n), image(t) }. Le sol où l'on marche est plat ; il est à la hauteur 0, ou à celle du signe pour un étage (signes et depart ont leur y). On change d'étage avec poser(signe) ou poser({ p, lacet, tangage }). loin : jusqu'où l'on voit. */
import { THREE, nouveauRendu, studio, tache } from './perso3d.js';
import { entier } from './entier3d.js';
import { foule } from './foule3d.js?v=7';
export { THREE, tache };
const { sin, cos, tan, abs, min, max, PI, hypot } = Math; export const V = (x, y, z) => new THREE.Vector3(x, y, z), borne = (x, a, b) => max(a, min(b, x)), ECHELLE = .72;
let g0 = 7; export const alea = () => (g0 = (g0 * 16807) % 2147483647) / 2147483647;
export function toile(w, h, dessine) { const c = document.createElement('canvas'); c.width = w; c.height = h; dessine(c.getContext('2d'), w, h); const t = new THREE.CanvasTexture(c); t.colorSpace = THREE.SRGBColorSpace; t.anisotropy = 8; return t; }
/* un sol peint point par point : « couleurs » est du GLSL qui part de p (la place, en mètres) et donne diffuseColor.rgb ; ha, br (bruit), dans(v, bord) et loin (0 au loin, 1 tout près) sont prêts */
export function peindre(couleurs, extra = '') {
  const m = new THREE.MeshLambertMaterial({ color: '#ffffff' }); m.onBeforeCompile = s => {
    s.vertexShader = s.vertexShader.replace('#include <common>', '#include <common>\nvarying vec2 vP; varying float vY;').replace('#include <begin_vertex>', '#include <begin_vertex>\nvP = (modelMatrix * vec4(position, 1.)).xz; vY = position.y;');
    s.fragmentShader = s.fragmentShader.replace('#include <common>', `#include <common>
varying vec2 vP; varying float vY; float ha(vec2 p){ return fract(sin(dot(p, vec2(12.99, 78.23))) * 43758.5); } float br(vec2 p){ vec2 i = floor(p), f = fract(p); f = f*f*(3.-2.*f); return mix(mix(ha(i), ha(i+vec2(1,0)), f.x), mix(ha(i+vec2(0,1)), ha(i+vec2(1,1)), f.x), f.y); }
float dans(float v, float b){ float w = fwidth(v) + .02; return 1. - smoothstep(b - w, b + w, v); } ${extra}`).replace('#include <color_fragment>', `#include <color_fragment>
{ vec2 p = vP, a = abs(p); float loin = exp(-length(fwidth(p)) * 2.), n = br(p * .09), f = (br(p * 2.3) * .6 + br(p * 11.) * .4 - .5) * loin; vec3 herbe = mix(vec3(.23,.44,.12), vec3(.36,.56,.18), n) * (1. + f * .5), sable = vec3(.78,.67,.50) * (1. + f * .16 + (n - .5) * .08), c = herbe;
${couleurs}
diffuseColor.rgb = c; }`); };
  m.customProgramCacheKey = () => couleurs + extra;      // sans cela, deux sols différents reçoivent le même dessin
  return m;
}
/* des arbres ronds : l = [[x, z, hauteur, sol]…] ; deux instances pour tous */
export function foret(l, detail = 1) { const g = new THREE.Group(); const n = l.length, f = new THREE.IcosahedronGeometry(1, detail), P = f.attributes.position; for (let i = 0; i < P.count; i++) { const v = V().fromBufferAttribute(P, i), k = 1 + .13 * sin(v.x * 7 + v.y * 3) * cos(v.z * 6 + v.y * 5); P.setXYZ(i, v.x * k, v.y * k, v.z * k); } const N = f.attributes.normal; for (let i = 0; i < P.count; i++) { const v = V().fromBufferAttribute(P, i).normalize(); N.setXYZ(i, v.x, v.y, v.z); }
  const T = new THREE.InstancedMesh(new THREE.CylinderGeometry(.16, .26, 1, 6), new THREE.MeshLambertMaterial({ color: '#6b4d34' }), n), F = new THREE.InstancedMesh(f, new THREE.MeshLambertMaterial(), n * 2), M = new THREE.Matrix4(), q = new THREE.Quaternion(), c = new THREE.Color(), Y = V(0, 1, 0);
  l.forEach(([x, z, h, y = 0], i) => { M.compose(V(x, y + h * .2, z), q.identity(), V(h / 11, h * .42, h / 11)); T.setMatrixAt(i, M); const r = h * .27; q.setFromAxisAngle(Y, alea() * 6); M.compose(V(x, y + h * .62, z), q, V(r, h * .38, r)); F.setMatrixAt(i * 2, M); M.compose(V(x + r * .4, y + h * .5, z + r * .3), q, V(r * .75, h * .22, r * .75)); F.setMatrixAt(i * 2 + 1, M); c.setHSL(.25 + alea() * .05, .42 + alea() * .1, .26 + alea() * .08); F.setColorAt(i * 2, c); F.setColorAt(i * 2 + 1, c.offsetHSL(0, 0, -.03)); });
  T.castShadow = F.castShadow = true; T.frustumCulled = F.frustumCulled = false; g.add(T, F);  return g; }
export function ciel(soleil) {
  return new THREE.Mesh(new THREE.SphereGeometry(2500, 32, 24), new THREE.ShaderMaterial({ side: THREE.BackSide, depthWrite: false, uniforms: { s: { value: soleil } }, vertexShader: 'varying vec3 v; void main(){ v = normalize(position); gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.); }',
    fragmentShader: `uniform vec3 s; varying vec3 v; float h(vec2 p){ return fract(sin(dot(p, vec2(127.1, 311.7))) * 43758.5453); } float b(vec2 p){ vec2 i = floor(p), f = fract(p); f = f*f*(3.-2.*f); return mix(mix(h(i), h(i+vec2(1,0)), f.x), mix(h(i+vec2(0,1)), h(i+vec2(1,1)), f.x), f.y); } float n(vec2 p){ return b(p) * .5 + b(p * 2.1) * .26 + b(p * 4.3) * .15 + b(p * 8.9) * .09; }
void main(){ vec3 d = normalize(v); float y = max(d.y, 0.); vec3 c = mix(vec3(.80,.90,.97), vec3(.25,.53,.86), pow(y, .55)); vec2 q = d.xz / (y + .16) * 1.5; float k = smoothstep(.5, .78, n(q)) * smoothstep(.02, .2, y); vec3 bl = mix(vec3(1.), vec3(.80,.85,.92), smoothstep(.55, .95, n(q + .12))); c = mix(c, bl, k * .85); float e = max(dot(d, s), 0.); c += vec3(1.,.93,.75) * (pow(e, 900.) * 2. + pow(e, 14.) * .16); gl_FragColor = vec4(c, 1.); #include <colorspace_fragment>
}`.replace(' #include', '\n#include') }));
}

/* réunir les objets immobiles d'un groupe qui ont la même matière : un seul dessin au lieu de dizaines ; « sauf » garde ce qui bouge */
export function fondre(g, sauf = []) {
  const lots = new Map(); g.updateMatrixWorld(true); const inv = g.matrixWorld.clone().invert(), voir = o => { if (sauf.includes(o)) return; o.children.slice().forEach(voir); if (o === g || !o.isMesh || o.isInstancedMesh || o.children.length) return; const k = o.material.uuid + o.castShadow + o.receiveShadow; if (!lots.has(k)) lots.set(k, []); lots.get(k).push(o); }; voir(g);
  lots.forEach(l => { if (l.length < 2) return; const P = [], N = [], U = []; l.forEach(o => { const b = o.geometry.index ? o.geometry.toNonIndexed() : o.geometry.clone(); b.applyMatrix4(inv.clone().multiply(o.matrixWorld)); for (const [T, k] of [[P, 'position'], [N, 'normal'], [U, 'uv']]) { const a = b.attributes[k].array; for (let i = 0; i < a.length; i++) T.push(a[i]); } b.dispose(); o.parent.remove(o); });
    const G = new THREE.BufferGeometry(); G.setAttribute('position', new THREE.Float32BufferAttribute(P, 3)); G.setAttribute('normal', new THREE.Float32BufferAttribute(N, 3)); G.setAttribute('uv', new THREE.Float32BufferAttribute(U, 2)); const m = new THREE.Mesh(G, l[0].material); m.castShadow = l[0].castShadow; m.receiveShadow = l[0].receiveShadow; g.add(m); }); return g;
}

export async function promenade(cv, joueur, calme, dire, preparer) {
  const rendu = nouveauRendu(cv, { alpha: false, powerPreference: 'high-performance' }); let net = min(devicePixelRatio || 1, 1.75); rendu.setPixelRatio(net); rendu.shadowMap.enabled = true; rendu.shadowMap.type = THREE.PCFSoftShadowMap; rendu.shadowMap.autoUpdate = false;
  const heros = await entier(joueur, { calme, maille: 1.6, ombres: false }), scene = new THREE.Scene(), cam = new THREE.PerspectiveCamera(55, 1, .3, 14000), vers = V(0, 1, 0), fin = rendu.capabilities.maxTextureSize; scene.environment = studio(rendu); scene.environmentIntensity = .55;
  const lieu = await preparer({ scene, heros, texture: min(4096, fin), calme }); scene.fog = new THREE.Fog('#cfe3f0', ...lieu.brume);
  const dome = ciel(vers), lampe = new THREE.DirectionalLight('#fff1d6', 2.7), doux = new THREE.HemisphereLight('#cfe6ff', '#8c8a62', 1.1); if (lieu.jour) { lampe.intensity = lieu.jour[0]; doux.intensity = lieu.jour[1]; if (lieu.jour[2]) { doux.color.set(lieu.jour[2]); doux.groundColor.set(lieu.jour[3]); } } dome.renderOrder = -2; lampe.castShadow = true; const finesse = min(navigator.maxTouchPoints ? 2048 : 4096, fin); lampe.shadow.mapSize.set(finesse, finesse); lampe.shadow.bias = -.0004; lampe.shadow.normalBias = .1; Object.assign(lampe.shadow.camera, { near: 50, far: 1400 }, lieu.ombre.cadre);
  if (lieu.lumieres === false) lampe.castShadow = rendu.shadowMap.enabled = false; scene.add(dome, ...lieu.objets, doux, lampe, lampe.target, heros.objet); heros.objet.scale.setScalar(ECHELLE); const sousPieds = tache(.55); sousPieds.renderOrder = 1; scene.add(sousPieds);
  const rond = new THREE.Mesh(new THREE.RingGeometry(.32, .45, 32).rotateX(-PI / 2), new THREE.MeshBasicMaterial({ color: '#ffffff', transparent: true, depthWrite: false })); rond.position.y = .03; rond.visible = false; scene.add(rond);
  const F = lieu.foule ? foule(lieu, scene, Object.assign({ calme }, lieu.foule, navigator.maxTouchPoints ? { n: Math.round((lieu.foule.n || 64) * .7) } : {}, { dit: i => !dire.connu || !dire.connu(i), envol: () => dire.envol && dire.envol() })) : null; let vers1 = null;      // vers1 : la personne que l'on va voir
  // la lumière vient de la direction d ; les ombres sont recalculées une seule fois
  function eclairer(d) { vers.copy(d).normalize(); lampe.target.position.copy(lieu.ombre.centre); lampe.position.copy(vers).multiplyScalar(lieu.ombre.distance).add(lieu.ombre.centre); rendu.shadowMap.needsUpdate = true; }

  /* ---------- la caméra : derrière le personnage, ou posée quelque part pour un secret ---------- */
  let W = 1, H = 1, libre = { x: 0, y: 0, w: 1, h: 1 }, lacet = 0, tangage = .3, recul = 5, tenu = 0, plan = null, champ = 55, saut = 0; const pos = lieu.depart.clone(), but = V(), oeil = V(0, 60, 420), regard = V(0, 130, 0), dir = V(); let va = false, vite = 0, cap = PI, arrive = null, fixe = true, touches = {}; const clef = c => touches[c] ? 1 : 0;
  function dimensions() { W = innerWidth; H = innerHeight; rendu.setSize(W, H, false); cam.aspect = W / H; }
  // un plan : ce qu'il faut voir (centre c, demi-largeur l, demi-hauteur h), et de quel côté (d) ; la distance vient de la place libre
  function cadrer({ c, d, l, h, f = 40 }) { const t = tan(f * PI / 360), k = max(h / (t * libre.h / H), l / (t * (W / H) * libre.w / W)); return { oeil: c.clone().addScaledVector(d.clone().normalize(), k), vise: c.clone(), f }; }
  function camera(dt) {
    let o, v, f; if (plan) { const p = plan.vue ? plan.vue(infos()) : cadrer(plan); o = p.oeil; v = p.vise; f = p.f; }
    else { const c = cos(tangage); dir.set(sin(lacet) * c, sin(tangage), -cos(lacet) * c); o = V(pos.x - dir.x * recul, max(.45, pos.y + 1.15 - dir.y * recul), pos.z - dir.z * recul); if (lieu.sol) o.y = max(lieu.sol(o.x, o.z) + .45, pos.y + 1.15 - dir.y * recul); const serre = lieu.tenirCamera && lieu.tenirCamera(o, pos) || 0; v = o.clone().addScaledVector(dir, 20); if (serre) v.lerp(V(pos.x + sin(lacet) * 2.4, pos.y + .5, pos.z - cos(lacet) * 2.4), serre); f = W < H ? 66 : 55; }
    // un lieu « direct » : on ne traverse pas les murs en volant, et sur un appareil lent on n'attend pas ; l'œil se pose tout près, puis finit d'arriver
    if (!plan && saut) { if (lieu.direct && oeil.distanceTo(o) > saut) { oeil.copy(o).addScaledVector(dir, -1.6); oeil.y += .5; regard.copy(v); champ = f; } saut = 0; }
    const k = dt >= 1 ? 1 : 1 - Math.exp(-dt * (plan ? plan.vitesse || 3.2 : fixe ? 3 : 14)); if (!plan && fixe && oeil.distanceTo(o) < .4) fixe = false; oeil.lerp(o, k); regard.lerp(v, k); champ += (f - champ) * k; cam.fov = champ; cam.position.copy(oeil); cam.lookAt(regard);
    if (plan) cam.setViewOffset(W, H, W / 2 - (libre.x + libre.w / 2), H / 2 - (libre.y + libre.h / 2), W, H); else cam.clearViewOffset(); cam.updateProjectionMatrix(); dome.position.set(oeil.x, lieu.etages ? oeil.y : 0, oeil.z);
  }
  const memeSol = k => !!lieu.sol || abs(lieu.signes[k].y - pos.y) < 3;      // un signe d'un autre étage ne compte pas
  const infos = () => ({ W, H, libre });
  const rayon = new THREE.Raycaster(), souris = new THREE.Vector2(), plat = new THREE.Plane(V(0, 1, 0), 0), touche = V();
  function vise(x, y) { souris.set(x / W * 2 - 1, 1 - y / H * 2); rayon.setFromCamera(souris, cam); }
  function pente() { const r = rayon.ray; let a = 0; for (let d = .5; d < 900; d += .25 + d * .02) { r.at(d, touche); if (touche.y < lieu.sol(touche.x, touche.z)) { let b = d; for (let i = 0; i < 8; i++) { const m = (a + b) / 2; r.at(m, touche); if (touche.y < lieu.sol(touche.x, touche.z)) b = m; else a = m; } return true; } a = d; } return false; }      // où le regard touche un sol en pente
  function pointer(x, y) {
    vise(x, y); if (plan) return plan.touche ? plan.touche(rayon.ray, x, y) : null;
    for (const k in lieu.signes) { if (!memeSol(k)) continue; const c = lieu.signes[k].clone(); c.y += .8; if (rayon.ray.distanceSqToPoint(c) < 1.1) { aller(k); return k; } }
    if (F && memeEtage()) { const i = F.touche(rayon.ray); if (i !== null) { voir(i); return null; } }
    if (lieu.sol) { if (!pente()) return null; } else { plat.constant = -pos.y; if (!rayon.ray.intersectPlane(plat, touche)) { if (!lieu.direct) return null; touche.copy(rayon.ray.direction).setY(0).normalize().multiplyScalar(18).add(pos); /* au-dessus de l'horizon (la tour, le ciel) : il marche de ce côté-là */ } } const d = hypot(touche.x - pos.x, touche.z - pos.z); if (d > 160) { touche.sub(pos).multiplyScalar(160 / d).add(pos); } marcher(touche); return null;
  }
  // aller voir quelqu'un : il s'arrête et attend
  const memeEtage = () => lieu.sol ? abs(pos.y - lieu.sol(pos.x, pos.z)) < 3 : abs(pos.y - lieu.depart.y) < 3;
  function voir(i) { const g = F.ou(i), d = hypot(g.x - pos.x, g.z - pos.z); if (d < 2.7) { dire.gens && dire.gens(i); return; } const k = 1.5 / d; marcher({ x: g.x + (pos.x - g.x) * k, z: g.z + (pos.z - g.z) * k }, () => { if (dire.gens && hypot(F.ou(i).x - pos.x, F.ou(i).z - pos.z) < 4) dire.gens(i); else F.parler(null); }); vers1 = i; F.parler(i); }
  let suite = []; function marcher(p, fin) { if (vers1 !== null) { vers1 = null; F.parler(null); } but.set(p.x, pos.y, p.z); lieu.borner(but); arrive = fin || null; va = true; vite = hypot(pos.x - but.x, pos.z - but.z) > 9 ? 7 : 2.6; rond.position.set(but.x, (lieu.sol ? lieu.sol(but.x, but.z) : pos.y) + .03, but.z); suite = []; if (lieu.chemin) { const l = lieu.chemin([pos.x, pos.z], [but.x, but.z]); if (l && l.length > 1) { suite = l.slice(1); const q = suite.shift(); but.set(q[0], pos.y, q[1]); } } rond.visible = true; rond.userData.t = 0; bloque = 0; }
  const devant = k => { const l = lieu.signes[k], d = pos.clone().sub(l).setY(0); if (d.length() < .1) d.set(0, 0, 1); return l.clone().add(d.setLength(1.7)); };
  function aller(k, fin) { if (!memeSol(k)) { poser(k); return; } if (hypot(pos.x - lieu.signes[k].x, pos.z - lieu.signes[k].z) < 2.4) { if (fin) fin(); dire.touche(k); return; } marcher(devant(k), () => { if (fin) fin(); dire.touche(k); }); }
  let posee = null;      // the sign one has just been put in front of: near it, whatever the distance, until one walks
  function poser(k) { saut = 30; posee = null; if (k && k.p) { pos.copy(k.p); va = false; rond.visible = false; lacet = k.lacet || 0; tangage = k.tangage || .1; cap = PI - lacet; fixe = true; return; } const p = k ? lieu.signes[k].clone().add(lieu.recul ? lieu.recul(k) : V(-2, 0, 6)) : lieu.depart; pos.copy(p); if (lieu.sol) { lieu.borner(pos); pos.y = lieu.sol(pos.x, pos.z); } if (k) posee = { k, x: pos.x, z: pos.z }; va = false; rond.visible = false; lacet = k ? Math.atan2(lieu.signes[k].x - p.x, p.z - lieu.signes[k].z) : lieu.lacet || 0; tangage = k ? .12 : lieu.tangage || .3; cap = PI + -lacet; if (k) lacet -= .32; /* de biais : le personnage ne cache pas la chose */ fixe = true; }
  let bloque = 0, avantPos = V(), guide = false;
  function bouger(dt) {
    const ax = clef('ArrowRight') + clef('KeyD') - clef('ArrowLeft') - clef('KeyA'), az = clef('ArrowUp') + clef('KeyW') - clef('ArrowDown') - clef('KeyS'); let dx = 0, dz = 0, v = 0;
    if (!plan && (ax || az)) { va = false; rond.visible = false; const n = hypot(ax, az), a = lacet + Math.atan2(ax, az); dx = sin(a); dz = -cos(a); v = touches.ShiftLeft ? 2.6 : 6; if (!n) v = 0; }
    else if (va) { dx = but.x - pos.x; dz = but.z - pos.z; const d = hypot(dx, dz); if (d < (suite.length ? .3 : .12)) { if (suite.length) { const q = suite.shift(); but.set(q[0], pos.y, q[1]); return bouger(0); } va = false; rond.visible = false; const f = arrive; arrive = null; if (f) f(); } else { dx /= d; dz /= d; v = suite.length ? vite : min(vite, max(1.4, d * 3)); } }
    if (v) { avantPos.copy(pos); const p = min(v * dt, va ? hypot(but.x - pos.x, but.z - pos.z) : 9); pos.x += dx * p; pos.z += dz * p; if (lieu.obstacles) lieu.obstacles(pos, dx, dz, p); lieu.borner(pos);
      for (const k in lieu.signes) { const d = memeSol(k) ? hypot(pos.x - lieu.signes[k].x, pos.z - lieu.signes[k].z) : 9; if (d < .95) { pos.x = lieu.signes[k].x + (pos.x - lieu.signes[k].x) / (d || 1) * .95; pos.z = lieu.signes[k].z + (pos.z - lieu.signes[k].z) / (d || 1) * .95; } }
      if (lieu.sol) pos.y = lieu.sol(pos.x, pos.z); if (hypot(avantPos.x - pos.x, avantPos.z - pos.z) < p * .15) { if ((bloque += dt) > 1.2) { va = false; rond.visible = false; arrive = null; } } else bloque = 0;
      const c = Math.atan2(dx, dz); let e = ((c - cap + PI) % (2 * PI) + 2 * PI) % (2 * PI) - PI; cap += e * min(1, dt * 11); heros.allure(v / ECHELLE); heros.jouer('marche');
      if (!tenu && !plan) { const L = Math.atan2(dx, -dz); let r = ((L - lacet + PI) % (2 * PI) + 2 * PI) % (2 * PI) - PI; if (abs(r) < 2.5) lacet += r * min(1, dt * 1.1); }
    } else if (heros.geste() === 'marche' && !guide) heros.jouer('attend');
    heros.objet.position.copy(pos); heros.objet.rotation.y = cap; sousPieds.position.set(pos.x, pos.y + .02, pos.z);
  }
  function tourner(k) { cap = Math.atan2(lieu.signes[k].x - pos.x, lieu.signes[k].z - pos.z); }

  let t = 0, avant = 0, lents = 0, tourne = false, proche = null, images = 0;
  function image(m) {
    if (document.hidden) { tourne = false; return; } const brut = (m - avant) / 1000, dt = Math.max(0, min(.05, brut)); avant = m; t += dt; images++;
    if (brut > .042 && brut < 1) { if (++lents > 40 && net > .75) { if (F) F.moins(); net = max(.75, net * .78); rendu.setPixelRatio(net); dimensions(); lents = 0; } } else if (lents) lents -= .5;      // tablette lente : une image moins fine, jamais moins de jeu
    if (tenu > 0) tenu = max(0, tenu - dt); bouger(dt); heros.temps(dt); if (lieu.anime) lieu.anime(t, dt, calme); if (F) F.temps(t, dt, pos, cam, !!plan && !plan.gens); if (rond.visible) { rond.userData.t += dt; const k = 1 + .2 * sin(rond.userData.t * 7); rond.scale.set(k, 1, k); }
    let p = null; if (!plan && posee && hypot(pos.x - posee.x, pos.z - posee.z) < .5) p = posee.k; else if (!plan) for (const k in lieu.signes) if (memeSol(k) && hypot(pos.x - lieu.signes[k].x, pos.z - lieu.signes[k].z) < 6) p = k; if (p !== proche) { proche = p; dire.pres(p); }
    camera(dt); rendu.render(scene, cam); if (dire.image) dire.image(t); requestAnimationFrame(image);
  }
  function lancer() { if (!tourne) { tourne = true; avant = performance.now(); requestAnimationFrame(image); } }

  /* ---------- les doigts : toucher pour marcher, glisser pour regarder, pincer pour s'approcher ---------- */
  const doigts = new Map(); let bouge = 0, ecart = 0;
  cv.addEventListener('pointerdown', e => { cv.setPointerCapture(e.pointerId); doigts.set(e.pointerId, [e.clientX, e.clientY]); if (doigts.size === 1) bouge = 0; else { bouge = 99; const [a, b] = [...doigts.values()]; ecart = hypot(a[0] - b[0], a[1] - b[1]); } });
  cv.addEventListener('pointermove', e => { const d = doigts.get(e.pointerId); if (!d) return; const dx = e.clientX - d[0], dy = e.clientY - d[1]; doigts.set(e.pointerId, [e.clientX, e.clientY]);
    if (doigts.size === 2) { const [a, b] = [...doigts.values()], n = hypot(a[0] - b[0], a[1] - b[1]); if (ecart) recul = borne(recul * ecart / n, 2.4, 16); ecart = n; return; }
    bouge += abs(dx) + abs(dy); if (bouge < 9) return; if (plan) { if (plan.glisse) plan.glisse(dx / W, dy / H); return; } tenu = 2.5; lacet += -dx * .0048; tangage = borne(tangage + dy * .0042, -1.1, 1.15); });
  const leve = e => { if (!doigts.delete(e.pointerId)) return; if (e.type === 'pointerup' && bouge < 9 && !doigts.size) { const vu = !!plan, r = pointer(e.clientX, e.clientY); if ((typeof r === 'number' || vu && typeof r === 'string') && dire.nom) dire.nom(r); } }; cv.addEventListener('pointerup', leve); cv.addEventListener('pointercancel', leve);
  cv.addEventListener('wheel', e => { e.preventDefault(); if (plan) { if (plan.glisse) plan.glisse(-(e.deltaY + e.deltaX) * .00125, 0); } else recul = borne(recul * (1 + e.deltaY * .001), 2.4, 16); }, { passive: false });
  addEventListener('keydown', e => { if (/^(Arrow|Key[WASD]|ShiftLeft)/.test(e.code) && !/INPUT|BUTTON/.test(document.activeElement.tagName)) { touches[e.code] = 1; if (/^Arrow/.test(e.code)) e.preventDefault(); if (plan && plan.glisse && /Left|Right/.test(e.code)) plan.glisse(/Left/.test(e.code) ? .1875 : -.1875, 0); } }); addEventListener('keyup', e => { delete touches[e.code]; }); addEventListener('blur', () => { touches = {}; });
  addEventListener('resize', dimensions); document.addEventListener('visibilitychange', () => { if (!document.hidden) lancer(); }); cv.addEventListener('webglcontextlost', e => e.preventDefault()); cv.addEventListener('webglcontextrestored', () => { rendu.shadowMap.needsUpdate = true; lancer(); });

  dimensions(); if (lieu.lumiere) eclairer(lieu.lumiere); oeil.copy(lieu.premiere.oeil); regard.copy(lieu.premiere.regard); poser(); libre = { x: 0, y: 0, w: W, h: H }; camera(1); heros.objet.position.copy(pos);
  const proj = V();
  // parler à quelqu'un : tous deux se regardent, l'œil se met de côté
  function causer(i) { if (i === null) { F.parler(null); if (plan && plan.gens) { plan = null; fixe = true; } return; } va = false; rond.visible = false; arrive = null; vers1 = null; F.parler(i); const g = F.ou(i), dx = g.x - pos.x, dz = g.z - pos.z, d = hypot(dx, dz) || 1; cap = Math.atan2(dx, dz); const h = max(1.5, g.h * 1.62), c = V((pos.x + g.x) / 2, pos.y + h * .56, (pos.z + g.z) / 2); let q = null; for (const s of [1, -1, .8, -.8, .45, -.45, .2]) { const e = V(-dz / d * s - dx / d * (1.15 - abs(s)), .2, dx / d * s - dz / d * (1.15 - abs(s))), o = c.clone().addScaledVector(e.normalize(), 5), w = o.clone(); if (lieu.tenirCamera) lieu.tenirCamera(o, pos); if (F.libre(o.x, o.z) && o.distanceTo(w) < .3) { q = e; break; } } plan = { gens: true, vitesse: 5, c, d: q || V(-dx / d * .8 - dz / d * .5, .35, -dz / d * .8 + dx / d * .5), l: d / 2 + .55, h: h * .62, f: 40 }; heros.jouer('salue'); }
  return { foule: F, voir, causer, heros, scene, eclairer, ombrer: () => { rendu.shadowMap.needsUpdate = true; }, aller, marcher, poser, tourner, lancer, pointer, arret: () => { va = false; rond.visible = false; arrive = null; }, cadre: z => { libre = z; }, plan: p => { if (plan && !p) { fixe = true; saut = max(saut, 120); } plan = p; if (p) { va = false; rond.visible = false; } }, sec: () => { camera(1); },
    memeSol, placer: (x, z, c, y = lieu.sol ? lieu.sol(x, z) : 0) => { pos.set(x, y, z); if (c !== undefined) cap = c; }, guider: v => { guide = v; if (v) { heros.allure(1.5); heros.jouer('marche'); } }, ecran: (x, y, z) => { proj.set(x, y, z).project(cam); return { x: (proj.x + 1) / 2 * W, y: (1 - proj.y) / 2 * H, devant: proj.z < 1 }; }, ou: () => pos.clone(), oeil: () => oeil.y, vue: () => oeil, etat: () => ({ triangles: rendu.info.render.triangles, appels: rendu.info.render.calls, net, images, va, plan: !!plan }) };
}
