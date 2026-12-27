// L'établi : un objet en volume sur sa table, que l'on tourne, que l'on approche, et dont on touche les pièces.
// Un objet (voir calculer.js) : { groupe, toucher(nom, pièce), tourner?(nom, crans), valeur(), zero(), actions?() }. Une pièce qui se touche porte userData.g = son nom.
import * as THREE from '../../ile-des-jeux/lib/three.module.min.js';
export { THREE };
const CALME = matchMedia('(prefers-reduced-motion: reduce)');

// ---- les matières : un bois veiné, un métal qui reflète, une pierre
const memo = {};
const bois = (a, b) => memo[a + b] || (memo[a + b] = (() => {
  const c = document.createElement('canvas'), x = c.getContext('2d'); c.width = c.height = 512; x.fillStyle = a; x.fillRect(0, 0, 512, 512);
  let g = 7; const r = () => (g = g * 16807 % 2147483647) / 2147483647;
  for (let i = 0; i < 90; i++) { const y = r() * 512, h = 4 + r() * 16; x.strokeStyle = b; x.globalAlpha = .06 + r() * .16; x.lineWidth = 1 + r() * 4; x.beginPath(); x.moveTo(0, y); x.bezierCurveTo(170, y + h, 340, y - h, 512, y); x.stroke(); }
  const t = new THREE.CanvasTexture(c); t.colorSpace = THREE.SRGBColorSpace; t.wrapS = t.wrapT = THREE.RepeatWrapping; t.anisotropy = 4; return t;
})());
export const M = {
  bois: (a = '#b9763f', b = '#5d3016') => new THREE.MeshStandardMaterial({ map: bois(a, b), roughness: .55 }),
  laiton: (c = '#e0a93e') => new THREE.MeshStandardMaterial({ color: c, metalness: .6, roughness: .32 }),
  acier: () => new THREE.MeshStandardMaterial({ color: '#c9d1dc', metalness: .85, roughness: .3 }),
  mat: (c, r = .6) => new THREE.MeshStandardMaterial({ color: c, roughness: r }),
  lueur: c => new THREE.MeshBasicMaterial({ color: c })
};
export const piece = (geo, mat, x = 0, y = 0, z = 0, g) => { const m = new THREE.Mesh(geo, mat); m.position.set(x, y, z); m.castShadow = m.receiveShadow = true; if (g) m.userData.g = g; return m; };
// une boîte aux bords doux, posée à plat : l × h × p
export function pave(l, h, p, r = .06, b = .03) {
  const s = new THREE.Shape(), x = l / 2 - b, y = p / 2 - b; r = Math.min(r, x, y);
  s.moveTo(-x + r, -y); s.lineTo(x - r, -y); s.quadraticCurveTo(x, -y, x, -y + r); s.lineTo(x, y - r); s.quadraticCurveTo(x, y, x - r, y); s.lineTo(-x + r, y); s.quadraticCurveTo(-x, y, -x, y - r); s.lineTo(-x, -y + r); s.quadraticCurveTo(-x, -y, -x + r, -y);
  const g = new THREE.ExtrudeGeometry(s, { depth: h - 2 * b, bevelEnabled: true, bevelThickness: b, bevelSize: b, bevelSegments: 3, curveSegments: 6 });
  g.rotateX(-Math.PI / 2); g.translate(0, b, 0);
  const q = g.attributes.position, n = g.attributes.normal, u = g.attributes.uv; for (let i = 0; i < q.count; i++) { const a = Math.abs(n.getY(i)) > .7; u.setXY(i, q.getX(i) * .4 + (a ? 0 : q.getZ(i) * .4), (a ? q.getZ(i) : q.getY(i)) * .4); }
  return g;
}
// un écran ou une étiquette : un canevas que l'on redessine
export function toile(l, h, dessiner, clair) {
  const c = document.createElement('canvas'), x = c.getContext('2d'); c.width = l; c.height = h;
  const t = new THREE.CanvasTexture(c); t.colorSpace = THREE.SRGBColorSpace; t.anisotropy = 4;
  const o = { t, peindre: (...a) => { x.clearRect(0, 0, l, h); dessiner(x, l, h, ...a); t.needsUpdate = true; }, mat: new THREE[clair ? 'MeshBasicMaterial' : 'MeshStandardMaterial']({ map: t, transparent: true, ...(clair ? {} : { roughness: .6 }) }) };
  return o;
}
export const mot = (texte, coul, taille = 150, police = '"Baloo 2", system-ui, sans-serif') => { const o = toile(256, 256, (x, l, h) => { x.fillStyle = coul; x.font = '800 ' + taille + 'px ' + police; x.textAlign = 'center'; x.textBaseline = 'middle'; x.fillText(texte, l / 2, h / 2 + taille * .06); }); o.peindre(); return o.mat; };
export const plat = (l, p, mat, x, y, z, g) => { const m = piece(new THREE.PlaneGeometry(l, p), mat, x, y, z, g); m.rotation.x = -Math.PI / 2; m.castShadow = false; return m; };

// ---- le monde autour : des lampes douces, un reflet de studio
function studio(rendu) {
  const s = new THREE.Scene(), b = (c, i, x, y, z, l, h) => { const m = new THREE.Mesh(new THREE.PlaneGeometry(l, h), new THREE.MeshBasicMaterial({ color: new THREE.Color(c).multiplyScalar(i), side: THREE.DoubleSide })); m.position.set(x, y, z); m.lookAt(0, 0, 0); s.add(m); };
  s.background = new THREE.Color('#8d93a8'); b('#fff4de', 7, 3, 6, 3, 4, 4); b('#dfeaff', 4, -7, 3, 2, 3, 6); b('#ffe2c0', 3, 6, 1, -4, 3, 5); b('#6b5a4c', 1, 0, -5, 0, 14, 14);
  const p = new THREE.PMREMGenerator(rendu), t = p.fromScene(s, .04).texture; p.dispose(); return t;
}

export function etabli(cadre) {
  const rendu = new THREE.WebGLRenderer({ antialias: true, alpha: true, preserveDrawingBuffer: false }), scene = new THREE.Scene(), cam = new THREE.PerspectiveCamera(32, 1, .1, 80);
  rendu.shadowMap.enabled = true; rendu.shadowMap.type = THREE.PCFSoftShadowMap; rendu.toneMapping = THREE.ACESFilmicToneMapping; rendu.toneMappingExposure = 1.05; rendu.setPixelRatio(Math.min(2, devicePixelRatio || 1));
  cadre.append(rendu.domElement); scene.environment = studio(rendu); scene.environmentIntensity = 1;
  const soleil = new THREE.DirectionalLight('#fff1d6', 2.3); soleil.position.set(-3.5, 8, 4.5); soleil.castShadow = true; soleil.shadow.mapSize.set(2048, 2048); Object.assign(soleil.shadow.camera, { left: -6, right: 6, top: 6, bottom: -6, near: 1, far: 22 }); soleil.shadow.bias = -.0004; soleil.shadow.normalBias = .02; soleil.shadow.radius = 5; scene.add(soleil);
  const ombre = new THREE.Mesh(new THREE.CircleGeometry(14, 48), new THREE.ShadowMaterial({ opacity: .22 })); ombre.rotation.x = -Math.PI / 2; ombre.receiveShadow = true; scene.add(ombre);
  const pivot = new THREE.Group(); scene.add(pivot);
  // la nuit : de 0 (plein jour) à 1 (noir) ; l'objet éclaire lui-même
  const nuit = v => { soleil.intensity = 2.3 * (1 - v) ** 1.6; soleil.castShadow = v < .5; scene.environmentIntensity = (1 - v) ** 1.2; cadre.classList.toggle('nuit', v > 0); };
  let objet = null, tours = 0, haut = .8, zoom = 1, boucle = 0, vivant = true; const gestes = [], prises = new Map(), viseur = new THREE.Raycaster(), centre = new THREE.Vector3(), milieu = new THREE.Vector3(), coins = [];

  function cadrer() {
    const l = cadre.clientWidth || 10, h = cadre.clientHeight || 10; rendu.setSize(l, h, false); cam.aspect = l / h;
    // la plus petite distance où tout l'objet se voit, l'objet au milieu de l'image
    const dir = new THREE.Vector3(Math.sin(tours) * Math.cos(haut), Math.sin(haut), Math.cos(tours) * Math.cos(haut)), v = new THREE.Vector3(), dx = new THREE.Vector3(), dy = new THREE.Vector3(); let d = 14; centre.copy(milieu);
    cam.updateProjectionMatrix();
    for (let k = 0; k < 7; k++) {
      cam.position.copy(centre).addScaledVector(dir, d); cam.lookAt(centre); cam.updateMatrixWorld(); let x0 = 9, x1 = -9, y0 = 9, y1 = -9;
      coins.forEach(c => { v.copy(c).project(cam); x0 = Math.min(x0, v.x); x1 = Math.max(x1, v.x); y0 = Math.min(y0, v.y); y1 = Math.max(y1, v.y); });
      cam.matrixWorld.extractBasis(dx, dy, v); const H = d * Math.tan(cam.fov * Math.PI / 360); centre.addScaledVector(dx, (x0 + x1) / 2 * H * cam.aspect).addScaledVector(dy, (y0 + y1) / 2 * H); d = Math.max(3, d * Math.max(x1 - x0, y1 - y0) / 1.84);
    }
    cam.position.copy(centre).addScaledVector(dir, d / zoom); cam.lookAt(centre);
  }
  function image(t) {
    boucle = 0; if (!vivant) return;
    gestes.slice().forEach(g => { if (t < g.t) return; const u = Math.min(1, (t - g.t) / g.ms); g.f(g.droit ? u : u * u * (3 - 2 * u)); if (u === 1) { gestes.splice(gestes.indexOf(g), 1); g.fin(); } });   // dans l'ordre : le dernier geste a le dernier mot
    if (objet && objet.temps) objet.temps(t);
    rendu.render(scene, cam); if (gestes.length || (objet && objet.temps && (!CALME.matches || (objet.actif && objet.actif())))) demander();
  }
  const demander = () => { if (!boucle && vivant) boucle = requestAnimationFrame(image); };
  // un mouvement : f(0 → 1) en ms, après un délai ; `cle` : il remplace celui qui porte la même clé
  function geste(ms, f, o = {}) { if (o.cle) for (let i = gestes.length - 1; i >= 0; i--) if (gestes[i].cle === o.cle) gestes.splice(i, 1); return new Promise(fin => { gestes.push({ t: performance.now() + (CALME.matches ? 0 : o.delai || 0), ms: CALME.matches ? 1 : ms, f, droit: o.droit, cle: o.cle, fin }); demander(); }); }

  // ---- les doigts : une pièce répond, le vide tourne la table, deux doigts approchent
  const el = rendu.domElement; el.style.touchAction = 'none';
  const sous = e => { const r = el.getBoundingClientRect(); viseur.setFromCamera(new THREE.Vector2((e.clientX - r.left) / r.width * 2 - 1, 1 - (e.clientY - r.top) / r.height * 2), cam); let k = viseur.intersectObject(pivot, true).filter(x => x.object.visible)[0]; let m = k && k.object; while (m && !m.userData.g) m = m.parent; return m && m !== pivot ? { g: m.userData.g, m } : null; };
  const angle = (m, e) => { const r = el.getBoundingClientRect(), v = m.getWorldPosition(new THREE.Vector3()).project(cam); return Math.atan2(e.clientY - r.top - (1 - v.y) / 2 * r.height, e.clientX - r.left - (v.x + 1) / 2 * r.width); };
  el.addEventListener('pointerdown', e => { el.setPointerCapture(e.pointerId); const p = sous(e); prises.set(e.pointerId, { x: e.clientX, y: e.clientY, bouge: 0, p, a: p && objet.tourner ? angle(p.m, e) : 0, somme: 0 }); });
  el.addEventListener('pointermove', e => {
    const k = prises.get(e.pointerId); if (!k) { el.style.cursor = e.pointerType === 'mouse' && sous(e) ? 'pointer' : 'grab'; return; }
    const dx = e.clientX - k.x, dy = e.clientY - k.y, l = [...prises.values()];
    if (l.length === 2) { const autre = l[0] === k ? l[1] : l[0], av = Math.hypot(k.x - autre.x, k.y - autre.y), ap = Math.hypot(e.clientX - autre.x, e.clientY - autre.y); zoom = Math.max(.8, Math.min(2.4, zoom * ap / (av || 1))); l.forEach(z => { z.bouge = 99; }); }
    else if (k.p && objet.tourner && objet.tourner(k.p.g, 0)) { let d = angle(k.p.m, e) - k.a; if (d > Math.PI) d -= 2 * Math.PI; if (d < -Math.PI) d += 2 * Math.PI; k.a += d; k.somme += d; k.bouge += Math.abs(dx) + Math.abs(dy); const n = Math.trunc(k.somme / (Math.PI / 5)); if (n) { k.somme -= n * Math.PI / 5; k.tourne = 1; objet.tourner(k.p.g, n); } k.x = e.clientX; k.y = e.clientY; return; }
    else { k.bouge += Math.abs(dx) + Math.abs(dy); if (k.bouge > 9) { tours = Math.max(-1.1, Math.min(1.1, tours - dx * .007)); haut = Math.max(.25, Math.min(1.4, haut + dy * .006)); } }
    k.x = e.clientX; k.y = e.clientY; cadrer(); demander();
  });
  const lacher = e => { const k = prises.get(e.pointerId); prises.delete(e.pointerId); if (k && e.type === 'pointerup' && k.p && !k.tourne && k.bouge < 14) objet.toucher(k.p.g, k.p.m); };
  el.addEventListener('pointerup', lacher); el.addEventListener('pointercancel', lacher);
  el.addEventListener('wheel', e => { e.preventDefault(); zoom = Math.max(.8, Math.min(2.4, zoom * (e.deltaY < 0 ? 1.1 : .9))); cadrer(); demander(); }, { passive: false });
  const oeil = new ResizeObserver(() => { cadrer(); demander(); }); oeil.observe(cadre);

  function poser(o, vue) {
    if (objet) pivot.remove(objet.groupe); objet = o; pivot.add(o.groupe); nuit(o.nuit || 0); tours = vue && vue[0] || 0; haut = vue && vue[1] || .85; zoom = 1;
    new THREE.Box3().setFromObject(o.groupe).getCenter(milieu); coins.length = 0; o.groupe.updateMatrixWorld(true); o.groupe.traverse(m => { if (!m.isMesh || !m.geometry.attributes.position || m.material.opacity === 0) return; m.geometry.computeBoundingBox(); const b = m.geometry.boundingBox; if (b.isEmpty()) return; [b.min.x, b.max.x].forEach(x => [b.min.y, b.max.y].forEach(y => [b.min.z, b.max.z].forEach(z => coins.push(new THREE.Vector3(x, y, z).applyMatrix4(m.matrixWorld))))); }); cadrer(); demander();
  }
  // l'objet tourne sur lui-même, s'envole, et le suivant arrive
  async function evoluer(suivant, vue) {
    const a = objet.groupe; await geste(700, u => { a.rotation.y = u * u * 7; a.position.y = u * .5; a.scale.setScalar(Math.max(.001, 1 - u * u)); });
    a.rotation.y = a.position.y = 0; a.scale.setScalar(1); poser(suivant, vue); const b = suivant.groupe;
    await geste(900, u => { b.rotation.y = (1 - u) * -6; b.scale.setScalar(Math.max(.001, u < .8 ? u * 1.32 : 1.056 - (u - .8) * .28)); }); b.scale.setScalar(1); b.rotation.y = 0;
  }
  return { rendu, scene, cam, geste, demander, poser, evoluer, cadrer, el, attendre: () => gestes.length, ecran: nom => { let t = null; pivot.traverse(m => { if (!t && m.userData.g === nom) t = m; }); if (!t) return null; const v = new THREE.Box3().setFromObject(t).getCenter(new THREE.Vector3()).project(cam), r = el.getBoundingClientRect(); return [r.left + (v.x + 1) / 2 * r.width, r.top + (1 - v.y) / 2 * r.height]; },
    photo: () => { cadrer(); rendu.render(scene, cam); return el.toDataURL('image/png'); }, fermer: () => { vivant = false; cancelAnimationFrame(boucle); oeil.disconnect(); scene.traverse(m => { if (m.geometry) m.geometry.dispose(); }); rendu.dispose(); rendu.domElement.remove(); } };
}
