/* Le décor du sentier : des îles flottantes, posées au fur et à mesure devant le personnage, et une ambiance par série. */
import { THREE, nouveauRendu, studio, tache } from '../joueurs/perso3d.js';
import { entier, ELAN } from '../joueurs/entier3d.js';
import { GLTFLoader } from '../ile-des-jeux/lib/GLTFLoader.js';
export const AMBIANCES = [
  { nom: 'matin', haut: '#5fb4ee', milieu: '#cfeafd', bas: '#fdf1d8', herbe: '#8ed268', soleil: '#fff0d2', force: 2.3, ciel: 0.75 },
  { nom: 'couchant', haut: '#6b6fc9', milieu: '#ffb9a0', bas: '#ffe3b0', herbe: '#b9cf62', soleil: '#ffc48e', force: 2.2, ciel: 0.7 },
  { nom: 'neige', haut: '#7fb0dc', milieu: '#dcecf8', bas: '#f6fbff', herbe: '#f4faff', soleil: '#fff6ea', force: 2.0, ciel: 0.85, neige: 1 },
  { nom: 'nuit', haut: '#131a48', milieu: '#38488f', bas: '#7b7ac0', herbe: '#5fa78a', soleil: '#b9ccff', force: 1.7, ciel: 0.55, etoiles: 1 }];
const lisse = k => k * k * (3 - 2 * k), hasard = n => { const x = Math.sin(n * 127.1 + 11.7) * 43758.5453; return x - Math.floor(x); };
export const place = i => new THREE.Vector3(i * 3.35, Math.sin(i * 0.9) * 0.34, Math.sin(i * 1.7) * 0.42);
function cristal() { const g = new THREE.OctahedronGeometry(0.15, 0); g.scale(0.8, 1.25, 0.8); return g; }

export async function ouvrir(toile, joueur, calme) {
  const rendu = nouveauRendu(toile, { alpha: false, powerPreference: 'high-performance' }); let net = Math.min(devicePixelRatio || 1, 1.75); rendu.setPixelRatio(net); rendu.shadowMap.enabled = true; rendu.shadowMap.type = THREE.PCFSoftShadowMap;
  const [g, perso] = await Promise.all([new GLTFLoader().loadAsync('modeles/decor.glb'), entier(joueur, { calme, maille: 1.6 })]);
  const F = {}, scene = new THREE.Scene(), cam = new THREE.PerspectiveCamera(30, 1, 0.1, 120), M = { herbe: new THREE.MeshStandardMaterial({ vertexColors: true, roughness: 0.85 }), decor: new THREE.MeshStandardMaterial({ vertexColors: true, roughness: 0.75 }), nuage: new THREE.MeshStandardMaterial({ vertexColors: true, roughness: 1, emissive: '#ffffff', emissiveIntensity: 0.18 }) };
  g.scene.children.forEach(n => { F[n.name] = n; }); const feuille = {};
  scene.environment = studio(rendu); scene.fog = new THREE.Fog('#ffffff', 26, 62);
  const l = new THREE.DirectionalLight('#ffffff', 2); l.castShadow = true; l.shadow.mapSize.set(1024, 1024); l.shadow.radius = 4; l.shadow.bias = -0.0008; l.shadow.normalBias = 0.015; Object.assign(l.shadow.camera, { left: -4.5, right: 4.5, top: 4.5, bottom: -4, near: 1, far: 22 }); scene.add(l, l.target);
  const dome = new THREE.Mesh(new THREE.SphereGeometry(60, 32, 24), new THREE.ShaderMaterial({ side: THREE.BackSide, depthWrite: false, fog: false, uniforms: { a: { value: new THREE.Color() }, b: { value: new THREE.Color() }, c: { value: new THREE.Color() } }, vertexShader: 'varying vec3 p;void main(){p=normalize(position);gl_Position=projectionMatrix*modelViewMatrix*vec4(position,1.);}', fragmentShader: 'uniform vec3 a,b,c;varying vec3 p;void main(){float h=p.y;vec3 k=h>0.?mix(b,a,smoothstep(0.,.55,h)):mix(b,c,smoothstep(0.,.5,-h));gl_FragColor=vec4(k,1.);\n#include <colorspace_fragment>\n}' })); scene.add(dome);
  const pts = new THREE.BufferGeometry(), xyz = []; for (let i = 0; i < 260; i++) { const a = hasard(i) * 6.283, h = 0.02 + hasard(i + 500) * 0.95, r = Math.sqrt(1 - h * h); xyz.push(Math.cos(a) * r * 55, h * 55, Math.sin(a) * r * 55); } pts.setAttribute('position', new THREE.Float32BufferAttribute(xyz, 3)); const etoiles = new THREE.Points(pts, new THREE.PointsMaterial({ color: '#ffffff', size: 2.6, sizeAttenuation: false, fog: false, transparent: true, opacity: 0.9 })); scene.add(etoiles);
  const flocons = new THREE.Points(new THREE.BufferGeometry(), new THREE.PointsMaterial({ color: '#ffffff', size: 0.07, transparent: true, opacity: 0.9 })), fx = []; for (let i = 0; i < 220; i++) fx.push((hasard(i) - 0.5) * 16, hasard(i + 40) * 9 - 2, (hasard(i + 90) - 0.6) * 10); flocons.geometry.setAttribute('position', new THREE.Float32BufferAttribute(fx, 3)); flocons.frustumCulled = false; scene.add(flocons);
  const groupe = new THREE.Group(); scene.add(groupe, perso.objet); const ombre = tache(0.6); scene.add(ombre);
  let ambiance = AMBIANCES[0]; const iles = new Map(), nuages = [], cristaux = [], matC = new THREE.MeshPhysicalMaterial({ color: '#ffc93c', roughness: 0.15, metalness: 0.1, clearcoat: 1, emissive: '#ff9d00', emissiveIntensity: 0.35, flatShading: true }), geoC = cristal();
  function clone(n, m) { const o = F[n].clone(true); o.traverse(x => { if (x.isMesh) { x.material = m || M.decor; x.castShadow = n !== 'nuage'; x.receiveShadow = n !== 'nuage'; } }); return o; }
  function petale(c) { return feuille[c] || (feuille[c] = new THREE.MeshStandardMaterial({ vertexColors: true, color: c, roughness: 0.7 })); }
  function ile(i, but) {
    if (iles.has(i)) return iles.get(i); const o = new THREE.Group(), p = place(i), r = n => hasard(i * 13 + n); o.position.copy(p); o.userData = { i, y: p.y, phase: r(1) * 6 };
    const s = new THREE.Group(); s.rotation.y = r(2) * 6.28; s.add(clone('herbe', M.herbe), clone('roche')); o.add(s);
    if (but) { const c = clone('coffre'), v = clone('couvercle'), m = clone('mat'), t = new THREE.Mesh(new THREE.PlaneGeometry(0.72, 0.42, 10, 1), new THREE.MeshStandardMaterial({ color: joueur.couleur, side: THREE.DoubleSide, roughness: 0.8 })); const k = new THREE.Group(); k.add(c, v); k.position.set(0.62, 0, -0.28); k.rotation.y = -0.35; m.position.set(-0.62, 0, -0.5); t.position.set(-0.24, 1.5, -0.5); t.castShadow = true; o.add(k, m, t); o.userData.couvercle = v; o.userData.voile = t; }
    else { const q = Math.floor(r(3) * 4), d = [[-0.62, -0.55], [0.66, -0.55], [0.1, -0.82]]; [['arbre', 'fleur', 'pierre'], ['sapin', 'champignon', 'fleur'], ['fleur', 'arbre', 'champignon'], ['pierre', 'sapin', 'fleur']][ambiance.neige ? (q % 2 ? 1 : 3) : q].forEach((n, a) => { const x = clone(n, n === 'fleur' ? petale(['#ff8fb1', '#ffffff', '#c79bff', '#ffb45e'][Math.floor(r(a + 5) * 4)]) : null); x.position.set(d[a][0], -0.01, d[a][1]); x.rotation.y = r(a + 8) * 6; x.scale.setScalar(n === 'fleur' ? 1.35 : 0.9 + r(a + 11) * 0.3); o.add(x); }); [0, 1, 2].forEach(a => { const x = clone('fleur', petale(['#ffffff', '#ffd75e', '#ff9fc0'][a])); x.position.set((r(a + 20) - 0.5) * 1.6, -0.01, 0.55 + r(a + 23) * 0.32); x.scale.setScalar(0.9); if (!ambiance.neige) o.add(x); }); }
    groupe.add(o); iles.set(i, o); return o;
  }
  for (let i = 0; i < 9; i++) { const n = clone('nuage', M.nuage); n.userData = { x: i * 4.2 - 12, y: -2.6 + hasard(i + 3) * 6.4, z: -7 - hasard(i + 8) * 11, v: 0.12 + hasard(i) * 0.2 }; n.scale.setScalar(1 + hasard(i + 5) * 1.3); scene.add(n); nuages.push(n); }
  function habiller(n) { ambiance = AMBIANCES[n % AMBIANCES.length]; const a = ambiance; dome.material.uniforms.a.value.set(a.haut); dome.material.uniforms.b.value.set(a.milieu); dome.material.uniforms.c.value.set(a.bas); scene.fog.color.set(a.milieu); M.herbe.color.set(a.herbe); l.color.set(a.soleil); l.intensity = a.force; scene.environmentIntensity = a.ciel; etoiles.visible = !!a.etoiles; flocons.visible = !!a.neige && !calme; M.nuage.emissiveIntensity = a.etoiles ? 0 : 0.18; }
  function semer(i, n) { cristaux.splice(0).forEach(c => groupe.remove(c)); const p = place(i); for (let k = 0; k < n; k++) { const c = new THREE.Mesh(geoC, matC), a = (k - (n - 1) / 2) * 0.46; c.position.set(p.x + a, p.y + 1.95 - Math.abs(a) * 0.35, p.z + 0.3); c.userData = { y: c.position.y, k }; c.castShadow = true; groupe.add(c); cristaux.push(c); } }

  /* ---------- la caméra : le personnage reste au milieu de la place que laisse le panneau ---------- */
  let ici = 0, saut = null, W = 1, H = 1, libre = { x: 0, y: 0, w: 1, h: 1 }, but = -1; const oeil = new THREE.Vector3(), cible = new THREE.Vector3(), pos = place(0).clone();
  function cadre(z) { libre = z; }
  function dimensions() { W = innerWidth; H = innerHeight; rendu.setSize(W, H, false); cam.aspect = W / H; }
  function camera(k) {
    const large = 5.2, haut = 3.5, t = Math.tan(cam.fov * Math.PI / 360), d = Math.min(25, Math.max(haut / (2 * t) * (H / libre.h), large / (2 * t * cam.aspect) * (W / libre.w))), c = new THREE.Vector3(pos.x + 1.35, pos.y * 0.6 + 0.92, pos.z * 0.4);
    if (k >= 1) cible.copy(c); else cible.lerp(c, k); oeil.set(cible.x - d * 0.10, cible.y + d * 0.20, cible.z + d * 0.97); cam.position.copy(oeil); cam.lookAt(cible);
    cam.setViewOffset(W, H, W / 2 - (libre.x + libre.w / 2), H / 2 - (libre.y + libre.h / 2), W, H); cam.updateProjectionMatrix(); dome.position.copy(cam.position); etoiles.position.copy(cam.position); flocons.position.x = cible.x;
  }
  /* ---------- ce que dit son visage : il s'étonne des cristaux, se concentre, cherche longtemps, se réjouit ---------- */
  let reve = 0, cherche = false, dernier = 0; const versPanneau = d => { const x = W / 2 - (libre.x + libre.w / 2), y = H / 2 - (libre.y + libre.h / 2); perso.regarder(x / W * 3, -Math.abs(y) / H * 3 - 0.25, d); };
  function chercher(neuf) { cherche = true; reve = 0; if (perso.geste() === 'salue') perso.jouer('attend'); perso.mine('concentre'); if (neuf >= 4 && neuf > dernier && !calme) { perso.mine('surprise', 1.1); perso.jouer('sursaute'); } if (neuf) { dernier = neuf; perso.regarder(0.85, 0.55, 1.3); } else versPanneau(1.5); }
  function taper() { if (!cherche) return; reve = 0; if (perso.geste() === 'pense') perso.jouer('attend'); versPanneau(1.2); }
  function humeur(n, d) { cherche = false; perso.mine(n, d); }
  function songer(dt) { if (!cherche || saut) return; reve += dt; if (reve > 9 && perso.geste() === 'attend') { perso.jouer('pense'); perso.regarder(-0.5, 0.8, 1.6); } }
  function aller(i, points) { return new Promise(ok => { cherche = false; perso.mine('joie'); perso.mine('effort', 0.3); perso.regarder(0.7, 0.3, 0.9); saut = { de: pos.clone(), a: place(i), t: -ELAN / 0.85, ok, i, points }; perso.jouer('vol'); }); }
  function poser(i, but_) { but = but_; ici = i; pos.copy(place(i)); for (const [k, o] of iles) if (k < i - 3 || k > i + 6) { groupe.remove(o); iles.delete(k); } for (let k = i - 2; k <= i + 5; k++) if (k >= 0) ile(k, k === but); }
  function effacer() { iles.forEach(o => groupe.remove(o)); iles.clear(); }
  let t = 0, avant = 0, lents = 0, tourne = false, coffre = 0;
  function image(m) {
    if (document.hidden) { tourne = false; return; } const brut = (m - avant) / 1000, dt = Math.min(0.05, brut); avant = m; t += dt;
    if (brut > 0.045 && brut < 1) { if (++lents > 40 && net > 0.8) { net = Math.max(0.8, net * 0.75); rendu.setPixelRatio(net); dimensions(); lents = 0; if (net < 1) l.castShadow = false; } } else if (lents) lents -= 0.5;      // tablette lente : une image moins fine plutôt que saccadée
    iles.forEach(o => { if (o.userData.i !== ici && !(saut && saut.i === o.userData.i)) o.position.y = o.userData.y + (calme ? 0 : Math.sin(t * 0.8 + o.userData.phase) * 0.05); else o.position.y += (o.userData.y - o.position.y) * Math.min(1, dt * 8); if (o.userData.voile) { const a = o.userData.voile.geometry.attributes.position; for (let i = 0; i < a.count; i++) a.setZ(i, Math.sin(t * 5 + a.getX(i) * 7) * 0.05 * (a.getX(i) + 0.36)); a.needsUpdate = true; o.userData.couvercle.rotation.x += (coffre * -1.7 - o.userData.couvercle.rotation.x) * Math.min(1, dt * 6); } });
    if (saut) { saut.t += dt / 0.85; const k = Math.max(0, Math.min(1, saut.t)), e = lisse(k); pos.lerpVectors(saut.de, saut.a, e); pos.y += Math.sin(k * Math.PI) * 1.35; if (k > 0.55 && cristaux.length && saut.points) cristaux.forEach(c => { c.userData.pris = 1; }); if (k >= 1) { const x = saut; saut = null; ici = x.i; pos.copy(x.a); perso.jouer('saute'); poser(ici, but); x.ok(); } }
    for (let i = cristaux.length - 1; i >= 0; i--) { const c = cristaux[i]; c.rotation.y = t * 2 + c.userData.k; if (c.userData.pris) { c.userData.f = (c.userData.f || 0) + dt * 2.2; c.position.y += dt * 2.4; c.scale.setScalar(Math.max(0.01, 1 - c.userData.f)); if (c.userData.f >= 1) { groupe.remove(c); cristaux.splice(i, 1); } } else if (!calme) c.position.y = c.userData.y + Math.sin(t * 2.4 + c.userData.k) * 0.06; }
    nuages.forEach(n => { const u = n.userData; u.x -= calme ? 0 : u.v * dt; const x = ((u.x - cible.x * 0.75) % 38 + 38) % 38 - 19; n.position.set(cible.x + x, u.y, u.z); });
    if (flocons.visible) { const a = flocons.geometry.attributes.position; for (let i = 0; i < a.count; i++) { let y = a.getY(i) - dt * (0.5 + hasard(i) * 0.5); if (y < -2.5) y = 6.5; a.setY(i, y); a.setX(i, a.getX(i) + Math.sin(t + i) * dt * 0.15); } a.needsUpdate = true; }
    perso.objet.position.copy(pos); perso.objet.rotation.y += ((saut ? 1.15 : 0.42) - perso.objet.rotation.y) * Math.min(1, dt * 8); songer(dt); perso.temps(dt); const s = iles.get(ici); ombre.position.set(pos.x, (s ? s.position.y : 0) + 0.012, pos.z); ombre.visible = !saut || saut.t < 0;
    l.position.set(pos.x - 3.2, pos.y + 7, pos.z + 5); l.target.position.set(pos.x + 0.8, pos.y, pos.z); camera(Math.min(1, dt * 4)); rendu.render(scene, cam); requestAnimationFrame(image);
  }
  function lancer() { if (!tourne) { tourne = true; avant = performance.now(); requestAnimationFrame(image); } }
  addEventListener('resize', dimensions); document.addEventListener('visibilitychange', () => { if (!document.hidden) lancer(); }); toile.addEventListener('webglcontextlost', e => { e.preventDefault(); }); toile.addEventListener('webglcontextrestored', lancer);
  dimensions(); habiller(0); poser(0, -1); perso.objet.position.copy(pos); camera(1); lancer();
  return { perso, habiller, poser, effacer, semer, aller, cadre, chercher, taper, humeur, coffre: o => { coffre = o ? 1 : 0; }, recadrer: () => camera(1), ou: () => { const p = pos.clone(); p.y += 2.2; p.project(cam); return { x: (p.x + 1) / 2 * W, y: (1 - p.y) / 2 * H }; }, etat: () => ({ ici, saut: !!saut, net, habits: perso.habits(), humeur: perso.humeur(), geste: perso.geste() }) };
}
