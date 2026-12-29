/* La cabine d'Apollo 11 en 3D : la vraie, scannée par son musée (outils/cabine/cabine.py). On est assis au milieu et on regarde ; on ne marche pas.
 * Repère : centimètres, y vers la pointe de la capsule, -z vers le coin navigation (les pieds), +x à droite. La lumière est déjà calculée dans le modèle (_lum) : aucune lampe à l'écran, donc léger pour un téléphone.
 * ouvrir(toile, joueur, calme, { touche, image }) → M, l'interface qu'attend joueurs/secrets3d.js (cadre, plan, aller…), sans personnage : c'est l'enfant qui est assis. */
import * as THREE from '../jeu-3d-chateau/lib/three-gltf.min.js';
import { cherche } from './chargeur.js';
export { THREE };
export const V = (x, y, z) => new THREE.Vector3(x, y, z), borne = (x, a, b) => Math.max(a, Math.min(b, x)), doux = k => k * k * (3 - 2 * k);
/* d'où l'on regarde : assis au milieu, ou debout au pied du siège une fois qu'il est rangé */
export const PLACES = { assis: { oeil: V(0, 178, 84), cap: 0, haut: -.08 }, debout: { oeil: V(4, 200, 8), cap: .1, haut: -.22 } };
const FOND = -185.2, SOUS = V(-62, -62, 6);      // le siège du milieu, rangé sous le gauche

export async function ouvrir(cv, joueur, calme, dire, avance) {
  const rendu = new THREE.WebGLRenderer({ canvas: cv, antialias: true, powerPreference: 'high-performance' }), scene = new THREE.Scene(), cam = new THREE.PerspectiveCamera(60, 1, 2, 700); scene.background = new THREE.Color('#15130f');
  const net = /[?&]net(=[.\d]+)?/.exec(location.search), essai = !!net; let finesse = essai ? +(net[1] || '=1').slice(1) : Math.min(devicePixelRatio || 1, 2); rendu.setPixelRatio(finesse);
  const u = { sans: { value: 0 }, lueur: { value: 1 } }, img = new THREE.TextureLoader(), part = [0, 0, 0, 0, 0, 0], poids = [34, 17, 18, 8, 13, 10], dit = (i, k) => { part[i] = k; if (avance) avance(part.reduce((s, p, j) => s + p * poids[j], 0) / 100); };
  const image = (n, i) => img.loadAsync('textures/cabine-' + n + '.webp').then(t => { t.colorSpace = THREE.SRGBColorSpace; t.flipY = false; t.anisotropy = Math.min(8, rendu.capabilities.getMaxAnisotropy()); dit(i, 1); return t; });
  const [glb, coque, panneau, mots, sieges, tableau] = await Promise.all([cherche('modeles/cabine/cabine.glb.gz', k => dit(0, k)), image('coque', 1), image('panneau', 2), image('mots', 3), image('sieges', 4), image('tableau', 5)]), T = { coque, panneau, mots, sieges, milieu: sieges, tableau };
  const boite = await new THREE.GLTFLoader().parseAsync(glb, ''), P = {};
  const matiere = t => new THREE.ShaderMaterial({ side: THREE.DoubleSide, uniforms: { t: { value: t }, sans: u.sans, lueur: u.lueur },
    vertexShader: 'attribute vec4 _lum; uniform float sans; varying vec2 vUv; varying vec2 l; varying float d; void main() { vUv = uv; l = mix(_lum.xy, _lum.zw, sans); vec4 p = modelViewMatrix * vec4(position, 1.); d = length(p.xyz); gl_Position = projectionMatrix * p; }',
    // la lampe chaude, la lumière qui rebondit (jamais noir), et un peu de clarté là où l'on regarde de près
    fragmentShader: 'uniform sampler2D t; uniform float lueur; varying vec2 vUv; varying vec2 l; varying float d; void main() { vec3 c = texture2D(t, vUv).rgb; float a = .3 + .7 * l.y; vec3 e = vec3(1.0, .84, .64) * l.x * 3.1 * lueur + vec3(.92, .9, .86) * a * (.62 + .5 / (1. + d * d / 9000.)); c *= e; c = c * (1. + c * .12) / (1. + c * .55); gl_FragColor = vec4(c, 1.);\n#include <colorspace_fragment>\n }' });
  boite.scene.updateMatrixWorld(true);
  boite.scene.traverse(o => { if (o.isMesh) { const n = o.name || o.parent.name; o.material = matiere(T[n]); P[n] = o; o.userData.repos = o.position.clone(); } }); scene.add(boite.scene);

  /* ce que l'on voit par les ouvertures : des étoiles, ajoutées par nous (le jeu le dit) */
  { let g = 7; const a = () => (g = g * 16807 % 2147483647) / 2147483647, p = [], c = []; for (let i = 0; i < 900; i++) { const z = 2 * a() - 1, t = 6.2832 * a(), r = Math.sqrt(1 - z * z), k = .35 + .65 * a() * a(); p.push(520 * r * Math.cos(t), 190 + 520 * z, 520 * r * Math.sin(t)); c.push(k, k, k * (.85 + .15 * a())); } const o = new THREE.BufferGeometry(); o.setAttribute('position', new THREE.Float32BufferAttribute(p, 3)); o.setAttribute('color', new THREE.Float32BufferAttribute(c, 3)); scene.add(new THREE.Points(o, new THREE.PointsMaterial({ size: 2.6, sizeAttenuation: false, vertexColors: true }))); scene.background = new THREE.Color('#060913'); }
  /* les chiffres verts et les lampes, posés sur le vrai écran et sur le vrai panneau de lampes du clavier (cm, dans le plan du tableau de bord) */
  const eN = V(0, -.9571, .2898), eH = V(0, .2898, .9571), plaque = (x0, x1, h0, h1, w, h) => { const c = document.createElement('canvas'); c.width = w; c.height = h; const t = new THREE.CanvasTexture(c); t.colorSpace = THREE.SRGBColorSpace; const m = new THREE.Mesh(new THREE.PlaneGeometry(x1 - x0, h1 - h0), new THREE.MeshBasicMaterial({ map: t, transparent: true, depthWrite: false, polygonOffset: true, polygonOffsetFactor: -4, polygonOffsetUnits: -4 })); m.quaternion.setFromRotationMatrix(new THREE.Matrix4().makeBasis(V(1, 0, 0), eH, eN)); m.position.set((x0 + x1) / 2, 0, 0).addScaledVector(eH, (h0 + h1) / 2).addScaledVector(eN, FOND); m.visible = false; scene.add(m); return { m, t, c: c.getContext('2d'), w, h }; };
  const vert = plaque(-31.3, -25.3, 110.3, 120.9, 288, 508), lampes = plaque(-40, -33.6, 110.3, 120.8, 256, 420);
  function montrer(o) {
    vue0 = '';    vert.m.visible = !!o; lampes.m.visible = !!(o && o.lampes); if (!o) return; const c = vert.c; c.clearRect(0, 0, vert.w, vert.h); c.fillStyle = '#7dff8e'; c.shadowColor = '#3dff66'; c.shadowBlur = 10; c.textAlign = 'right'; c.font = '800 58px "Baloo 2", monospace';
    c.fillText(o.prog, 268, 92); c.textAlign = 'left'; c.fillText(o.verbe, 24, 206); c.textAlign = 'right'; c.fillText(o.nom, 268, 206); c.font = '800 62px "Baloo 2", monospace'; o.lignes.forEach((l, i) => c.fillText(l, 272, 310 + i * 84)); vert.t.needsUpdate = true;
    if (o.lampes) { const l = lampes.c; l.clearRect(0, 0, 256, 420); for (let y = 0; y < 5; y++) for (let x = 0; x < 2; x++) { l.fillStyle = x ? 'rgba(255, 196, 60, .55)' : 'rgba(255, 244, 200, .55)'; l.fillRect(8 + x * 126, 8 + y * 60, 114, 48); } lampes.t.needsUpdate = true; }
  }

  /* ---------- le regard ---------- */
  let W = 1, H = 1, zone = null, cap = 0, haut = 0, vc = 0, vh = 0, place = 'assis', plan = null, va = false, doigts = new Map(), pince = 0, zoom = 1, appui = null, tic = 0, geste = null;
  const oeil = PLACES.assis.oeil.clone(), q = new THREE.Quaternion(), qb = new THREE.Quaternion(), e = new THREE.Euler(0, 0, 0, 'YXZ'), but = V(), proj = V(), mat = new THREE.Matrix4(), HAUT = V(0, 1, 0), A = V(), B = V(); let champ = 60, glisse = null;
  function dimensions() { vue0 = ''; W = cv.clientWidth || innerWidth; H = cv.clientHeight || innerHeight; rendu.setSize(W, H, false); if (!zone) zone = { x: 0, y: 0, w: W, h: H }; cam.aspect = W / H; }
  // le champ qui convient à la partie de l'écran que le panneau laisse libre : large (l) et haut (h) en centimètres, à la distance d
  const large = () => zone.w / zone.h < 1 ? 88 : 64;
  function viser(p) { if (!p) { e.set(haut, -cap, 0); q.setFromEuler(e); but.copy(PLACES[place].oeil); return large() / zoom; } A.fromArray(p.oeil); B.fromArray(p.vers); mat.lookAt(A, B, HAUT); q.setFromRotationMatrix(mat); but.copy(A); const d = A.distanceTo(B), r = zone.w / zone.h; return borne(2 * Math.atan(Math.max(p.h, p.l / r) / 2 / d) * 180 / Math.PI, 8, 96); }
  function poserCamera(k) {
    const f = viser(plan); oeil.lerp(but, k); cam.quaternion.slerp(q, plan || k === 1 ? k : Math.max(k, .5)); champ += (f - champ) * k;
    // l'image est centrée dans la zone libre : le reste de l'écran voit plus large
    const plein = 2 * Math.atan(Math.tan(champ * Math.PI / 360) * H / zone.h) * 180 / Math.PI; cam.fov = borne(plein, 5, 150); cam.setViewOffset(W, H, W / 2 - (zone.x + zone.w / 2), H / 2 - (zone.y + zone.h / 2), W, H); cam.position.copy(oeil); cam.updateProjectionMatrix(); cam.updateMatrixWorld();
  }
  const pasDoigt = () => cam.fov * Math.PI / 180 / H;
  cv.addEventListener('pointerdown', ev => { try { cv.setPointerCapture(ev.pointerId); } catch (x) { /* doigt déjà parti */ } doigts.set(ev.pointerId, [ev.clientX, ev.clientY]); vc = vh = 0; appui = doigts.size === 1 ? { x: ev.clientX, y: ev.clientY, t: performance.now() } : null; if (geste && geste.bas) geste.bas(ev.clientX, ev.clientY); });
  cv.addEventListener('pointermove', ev => { const a = doigts.get(ev.pointerId); if (!a) return; const dx = ev.clientX - a[0], dy = ev.clientY - a[1]; a[0] = ev.clientX; a[1] = ev.clientY; if (appui && Math.hypot(ev.clientX - appui.x, ev.clientY - appui.y) > 9) appui = null;
    if (doigts.size === 2) { const [m, n] = [...doigts.values()], l = Math.hypot(m[0] - n[0], m[1] - n[1]); if (pince) zoom = borne(zoom * l / pince, 1, 2.6); pince = l; return; }
    if (geste && geste.glisse) { geste.glisse(dx, dy); return; } if (plan) return; const s = pasDoigt(); cap -= dx * s; haut = borne(haut + dy * s, -1.25, 1.45); vc = -dx * s; vh = dy * s; });
  const leve = ev => { if (!doigts.delete(ev.pointerId)) return; pince = 0; if (geste && geste.haut) geste.haut(); if (appui && performance.now() - appui.t < 500 && ev.type === 'pointerup' && dire.tape) dire.tape(ev.clientX, ev.clientY); appui = null; if (calme) vc = vh = 0; }; cv.addEventListener('pointerup', leve); cv.addEventListener('pointercancel', leve);
  cv.addEventListener('touchmove', ev => ev.preventDefault(), { passive: false }); cv.addEventListener('wheel', ev => { ev.preventDefault(); if (!plan) zoom = borne(zoom * (ev.deltaY < 0 ? 1.1 : .91), 1, 2.6); }, { passive: false });
  const touches = {}; addEventListener('keydown', ev => { if (/^Arrow/.test(ev.key) && !plan && !/INPUT|BUTTON/.test(document.activeElement.tagName)) { touches[ev.key] = 1; ev.preventDefault(); } }); addEventListener('keyup', ev => { delete touches[ev.key]; }); addEventListener('blur', () => { for (const k in touches) delete touches[k]; });

  /* ---------- le siège du milieu : k de 0 (en place) à 1 (rangé sous le gauche) : il se soulève un peu, passe devant, descend, glisse ---------- */
  let siege = 0, fin = null;
  function bouger(k) { siege = k; const a = doux(borne(k / .25, 0, 1)), b = doux(borne((k - .2) / .45, 0, 1)), c = doux(borne((k - .6) / .4, 0, 1)), m = P.milieu; m.position.copy(m.userData.repos).add(V(SOUS.x * c, 7 * a * (1 - b) + SOUS.y * b, SOUS.z * c)); u.sans.value = borne(k * 1.4, 0, 1); }
  const ranger = (vers, ms, apres) => { fin = { de: siege, vers, t: 0, d: calme ? 1 : ms, apres }; };

  function image1(t) {
    if (!va) return; requestAnimationFrame(image1); const dt = Math.min(.05, (t - tic) / 1000 || .016); tic = t; if (document.hidden) return;
    if (!plan) { const v = 1.3 * dt; if (touches.ArrowLeft) cap -= v; if (touches.ArrowRight) cap += v; if (touches.ArrowUp) haut = borne(haut + v, -1.25, 1.45); if (touches.ArrowDown) haut = borne(haut - v, -1.25, 1.45); if (!doigts.size && (vc || vh)) { cap += vc; haut = borne(haut + vh, -1.25, 1.45); vc *= .92; vh *= .92; if (Math.abs(vc) + Math.abs(vh) < 1e-4) vc = vh = 0; } }
    if (fin) { fin.t += dt * 1000; const k = Math.min(1, fin.t / fin.d); bouger(fin.de + (fin.vers - fin.de) * k); if (k === 1) { const f = fin.apres; fin = null; if (f) f(); } }
    poserCamera(calme ? 1 : 1 - Math.exp(-dt * (plan ? 4.2 : 9))); dessiner(dt);
  }
  // rien n'a bougé : l'image reste, la batterie aussi
  let lent = 0, images = 0, vue0 = ''; function dessiner(dt) { const v = [...cam.position, ...cam.quaternion, cam.fov, siege, zone.x, zone.y, zone.w, zone.h].map(x => x.toFixed(4)).join(); if (v === vue0) { images = 0; if (dire.image) dire.image(); return; } vue0 = v; rendu.render(scene, cam); if (dire.image) dire.image(); images++; if (images > 20 && !essai) { lent = lent * .95 + dt * .05; if (lent > .03 && finesse > 1) { finesse = Math.max(1, finesse - .25); lent = 0; images = 0; rendu.setPixelRatio(finesse); dimensions(); } } }      // un téléphone qui peine : moins de points, jamais moins d'images
  addEventListener('resize', () => { zone = null; dimensions(); }); document.addEventListener('visibilitychange', () => { tic = performance.now(); vue0 = ''; });
  cv.addEventListener('webglcontextlost', ev => ev.preventDefault()); cv.addEventListener('webglcontextrestored', () => location.reload());

  /* ce que l'on touche : le premier morceau de la cabine sous le doigt */
  const rayon = new THREE.Raycaster(), sol = new THREE.Vector2(), sousDoigt = (x, y) => { sol.set(x / W * 2 - 1, 1 - y / H * 2); rayon.setFromCamera(sol, cam); const r = rayon.intersectObjects(Object.values(P), false)[0]; return r ? { nom: r.object.name || r.object.parent.name, point: r.point } : null; };
  const rien = () => {}, seul = { jouer: rien, mine: rien, temps: rien, allure: rien, geste: () => '', objet: new THREE.Object3D() };      // secrets3d.js fait sauter un personnage : ici, il n'y en a pas
  dimensions(); cap = PLACES.assis.cap; haut = PLACES.assis.haut; poserCamera(1);
  return { heros: seul, scene, cam, P, rendu, sousDoigt, bouger, ranger, get siege() { return siege; }, get place() { return place; }, get plan0() { return plan; }, cadre: z => { zone = z; }, plan: p => { plan = p || null; }, gestes: g => { geste = g; },
    asseoir: (ou, c, h) => { place = ou; if (c !== undefined) { cap = c; haut = h; } zoom = 1; }, regarder: p => { const d = V(...p).sub(PLACES[place].oeil); cap = Math.atan2(d.x, -d.z); haut = Math.atan2(d.y, Math.hypot(d.x, d.z)); vc = vh = 0; }, regard: () => [cap, haut],
    ecran: (x, y, z) => { proj.set(x, y, z).project(cam); return { x: (proj.x + 1) / 2 * W, y: (1 - proj.y) / 2 * H, devant: proj.z < 1 && proj.z > -1 }; }, sec: () => { poserCamera(1); rendu.render(scene, cam); }, lancer: () => { if (!va) { va = true; tic = performance.now(); requestAnimationFrame(image1); } }, montrer, arret: rien, tourner: rien, memeSol: () => true, lueur: v => { u.lueur.value = v; vue0 = ''; } };
}
