/* La vue en 3D : des briques sur une table, que l'on tourne au doigt. Rien n'est téléchargé que le moteur commun (joueurs/perso3d.js donne le rendu, la lumière et l'ombre) ; les briques sont calculées ici, une forme par type de pièce.
 * On ne redessine que si quelque chose bouge. L'unité est le plot (8 mm en vrai) ; une plaque fait 0,4 plot de haut, une brique 1,2 : les vraies proportions. */
import { THREE, nouveauRendu, studio } from '../joueurs/perso3d.js';
import { mergeGeometries } from '../ile-des-jeux/lib/BufferGeometryUtils.js';
const K = window.Briques, D = window.Dessins, H = 0.4, { min, max, abs, sin, cos, tan, PI } = Math, V = (x, y, z) => new THREE.Vector3(x, y, z), doux = k => k * k * (3 - 2 * k);

/* ---------- les formes ---------- */
const formes = {}, matieres = {}, aretes = {};
function prisme(points, prof, b) { const s = new THREE.Shape(); points.forEach(([x, y], i) => i ? s.lineTo(x, y) : s.moveTo(x, y)); s.closePath(); const g = new THREE.ExtrudeGeometry(s, { depth: prof - 2 * b, bevelEnabled: true, bevelSize: b, bevelThickness: b, bevelOffset: -b, bevelSegments: 2, steps: 1 }); g.translate(0, 0, b); return g; }
function forme(t) {
  if (formes[t]) return formes[t]; const q = K.T[t], h = q.h * H, j = 0.018, b = 0.045, L = [];
  if (q.lisse) { const c = 0.09, B = (w, y, d, x, z) => { const g = new THREE.BoxGeometry(w, y, d).toNonIndexed(); g.translate(x, 0, z); return g; }, bas = B(q.w - 0.02, c, q.d, 0, 0), haut = bas.clone(), dos = B(q.w - 0.02, h, c, 0, c / 2 - q.d / 2); bas.translate(0, c / 2, 0); haut.translate(0, h - c / 2 - 0.01, 0); dos.translate(0, h / 2, 0); return formes[t] = mergeGeometries([bas, haut, dos]); }
  L.push(q.pente ? prisme([[j, 0], [q.w - j, 0], [q.w - j, 0.24], [1, h], [j, h]], q.d - 2 * j, b) : prisme([[j, 0], [q.w - j, 0], [q.w - j, h], [j, h]], q.d - 2 * j, b)); L[0].translate(0, 0, j);
  K.plots({ t, x: 0, z: 0, y: 0, r: 0 }).forEach(([x, z]) => { const c = new THREE.LatheGeometry([[0.3, -0.02], [0.3, 0.165], [0.285, 0.195], [0.255, 0.21], [0, 0.21]].map(v => new THREE.Vector2(...v)), 20); c.translate(x + 0.5, h, z + 0.5); L.push(c); });
  const g = mergeGeometries(L.map(x => x.index ? x.toNonIndexed() : x)); g.translate(-q.w / 2, 0, -q.d / 2); L.forEach(x => x.dispose()); return formes[t] = g;
}
const matiere = c => matieres[c] || (matieres[c] = new THREE.MeshStandardMaterial({ color: D.C[c] || D.C.rouge, roughness: 0.36, metalness: 0 }));
function contour(t) { if (aretes[t]) return aretes[t]; const q = K.T[t], h = q.h * H, a = q.w / 2 + 0.01, d = q.d / 2 + 0.01, P = q.pente ? [[-a, 0], [a, 0], [a, 0.24], [1 - a, h], [-a, h]] : [[-a, 0], [a, 0], [a, h], [-a, h]], l = []; P.forEach((p, i) => { const r = P[(i + 1) % P.length]; [-d, d].forEach(z => l.push(...p, z, ...r, z)); l.push(...p, -d, ...p, d); }); const g = new THREE.BufferGeometry(); g.setAttribute('position', new THREE.Float32BufferAttribute(l, 3)); return aretes[t] = g; }
const pages = {}, PAPIER = new THREE.MeshStandardMaterial({ color: '#f3ecd9', roughness: 0.9 });      // un livre : sa couverture, et ses pages dedans
const TRAIT = new THREE.LineBasicMaterial({ color: '#ffffff' });
function place(o, p) { const s = K.taille(p); o.position.set(p.x + s[0] / 2, p.y * H, p.z + s[1] / 2); o.rotation.set(0, -(p.r || 0) * PI / 2, 0); }
function brique(p) { const m = new THREE.Mesh(forme(p.t), matiere(p.c)); m.castShadow = m.receiveShadow = true; if (K.T[p.t].lisse) { const q = K.T[p.t], f = new THREE.Mesh(pages[p.t] || (pages[p.t] = new THREE.BoxGeometry(q.w - 0.2, q.h * H - 0.16, q.d - 0.2)), PAPIER); f.position.set(0, q.h * H / 2, 0.02); f.castShadow = f.receiveShadow = true; m.add(f); m.userData.pages = f; } place(m, p); return m; }

export function creerVue(toile, calme) {
  const rendu = nouveauRendu(toile), scene = new THREE.Scene(), cam = new THREE.PerspectiveCamera(26, 1, 1, 400); rendu.shadowMap.enabled = true; rendu.shadowMap.type = THREE.PCFSoftShadowMap; rendu.shadowMap.autoUpdate = false;
  scene.environment = studio(rendu, '#eaf3ff', '#f1dfc4'); scene.environmentIntensity = 0.62; const lampe = new THREE.DirectionalLight('#fff2dc', 2.3); lampe.castShadow = true; lampe.shadow.mapSize.set(1024, 1024); lampe.shadow.radius = 4; lampe.shadow.bias = -0.0005; lampe.shadow.normalBias = 0.03; scene.add(lampe, lampe.target);
  const sol = new THREE.Mesh(new THREE.PlaneGeometry(200, 200), new THREE.ShadowMaterial({ opacity: 0.26 })); sol.rotation.x = -PI / 2; sol.receiveShadow = true; scene.add(sol);
  const tout = new THREE.Group(), extra = new THREE.Group(); scene.add(tout, extra); let grille = null;
  let l = [], O = [], sale = true, tourne = 0, anims = [], lacet = 0.5, tangage = 0.42, zoom = 1, B = [0, 0, 0, 4, 6, 2], cible = { p: V(0, 0, 0), d: 20, lacet: 0.5, tangage: 0.42 }, vuC = null, w = 1, h = 1, contours = [], vie = true;
  const bouge = () => { sale = true; if (!tourne && vie) tourne = requestAnimationFrame(image); }, ombrer = () => { rendu.shadowMap.needsUpdate = true; bouge(); };

  /* la caméra : assez loin pour tout voir, quel que soit le côté */
  function viser(dt) {
    const c = V((B[0] + B[3]) / 2, (B[1] + B[4]) / 2 * H, (B[2] + B[5]) / 2), f = tan(cam.fov * PI / 360) * 0.86, r = Math.hypot(B[3] - B[0], B[5] - B[2]) / 2, y = (B[4] - B[1]) / 2 * H + 0.2, st = sin(cible.tangage), ct = cos(cible.tangage); let d = 8;
    for (const s of [-1, 1]) for (let i = 0; i < 12; i++) { const a = i * PI / 6, rx = r * cos(a), rz = r * sin(a), z = rz * ct + s * y * st, v = s * y * ct - rz * st; d = max(d, z + abs(rx) / (f * cam.aspect), z + abs(v) / f); }
    cible.p.copy(c); cible.d = d / zoom; const k = !vuC || calme ? 1 : 1 - Math.exp(-dt * 7); if (!vuC) vuC = { p: c.clone(), d: cible.d, lacet: cible.lacet, tangage: cible.tangage };
    vuC.p.lerp(cible.p, k); vuC.d += (cible.d - vuC.d) * k; vuC.lacet += (cible.lacet - vuC.lacet) * k; vuC.tangage += (cible.tangage - vuC.tangage) * k; const u = abs(vuC.d - cible.d) > 0.01 || vuC.p.distanceTo(cible.p) > 0.005 || abs(vuC.lacet - cible.lacet) > 0.002 || abs(vuC.tangage - cible.tangage) > 0.002;
    const T = vuC.tangage, L = vuC.lacet; cam.position.set(vuC.p.x + vuC.d * cos(T) * sin(L), vuC.p.y + vuC.d * sin(T), vuC.p.z + vuC.d * cos(T) * cos(L)); cam.up.set(T > 1.5 ? -sin(L) : 0, T > 1.5 ? 0 : 1, T > 1.5 ? -cos(L) : 0); cam.lookAt(vuC.p); return u;
  }
  function eclairer() { const r = max(4, Math.hypot(B[3] - B[0], B[5] - B[2]) / 2 + (B[4] - B[1]) * H * 0.7 + 2), c = V((B[0] + B[3]) / 2, 0, (B[2] + B[5]) / 2); lampe.target.position.copy(c); lampe.position.copy(c).add(V(-5, 11, 6).normalize().multiplyScalar(40)); Object.assign(lampe.shadow.camera, { left: -r, right: r, top: r, bottom: -r, near: 5, far: 80 }); lampe.shadow.camera.updateProjectionMatrix(); }
  let avant = 0; function image(t) {
    tourne = 0; if (!vie) return; const dt = min(0.05, avant ? (t - avant) / 1000 : 0.016); avant = t; let ombre = false;
    const finies = []; anims = anims.filter(a => { a.t += dt; const k = a.s ? min(1, a.t / a.s) : 1; if (a.t >= 0) { a.f(k); ombre = true; } if (k >= 1 && a.t >= 0) { finies.push(a); return false; } return true; }); finies.forEach(a => a.fin && a.fin());      // une fin peut lancer la suite : on l'appelle quand la liste est refaite
    const suit = viser(dt); if (ombre) rendu.shadowMap.needsUpdate = true; rendu.render(scene, cam); sale = false; if (anims.length || suit) tourne = requestAnimationFrame(image); else avant = 0;
  }
  const animer = (s, f, fin, retard = 0) => { anims.push({ t: calme ? 0 : -retard, s: calme ? 0 : s, f, fin }); bouge(); };
  function finir() { const a = anims; anims = []; a.forEach(x => { x.f(1); x.fin && x.fin(); }); }
  function taille() { const r = toile.parentElement.getBoundingClientRect(), W = max(50, Math.round(r.width)), Y = max(50, Math.round(r.height)); if (W === w && Y === h) return; w = W; h = Y; rendu.setPixelRatio(min(2, window.devicePixelRatio || 1)); rendu.setSize(w, h, false); cam.aspect = w / h; cam.updateProjectionMatrix(); bouge(); }
  const guet = new ResizeObserver(taille); guet.observe(toile.parentElement); taille();

  /* ---------- les pièces ---------- */
  function vider() { anims = []; contours = []; tout.clear(); O = []; l = []; extra.clear(); }
  function cadrer(liste) { B = K.bornes(liste); eclairer(); bouge(); }
  function poser(liste, cadre) { vider(); l = liste.slice(); O = l.map(brique); O.forEach(o => tout.add(o)); if (l.length || cadre) cadrer(cadre || l); ombrer(); }
  function souligner(ids) { contours.forEach(c => c.parent && c.parent.remove(c)); contours = ids.map(i => { const c = new THREE.LineSegments(contour(l[i].t), TRAIT); O[i].add(c); return c; }); bouge(); }
  /* montre les pièces des étapes jusqu'à k ; celles de l'étape k tombent à leur place */
  function etape(k, tombe, clic) {
    finir(); const neuves = []; l.forEach((p, i) => { place(O[i], p); O[i].visible = p.e <= k; if (p.e === k) neuves.push(i); }); const vues = l.filter(p => p.e <= k); cadrer(vues.length ? vues : l); souligner(neuves);
    if (tombe) neuves.forEach((i, n) => { const y = O[i].position.y; O[i].position.y = y + 5; O[i].visible = false; animer(0.5, a => { O[i].visible = true; O[i].position.y = y + 5 * (1 - a) * (1 - a) * (1 + a * 0.4); }, () => clic && clic(), 0.12 + n * 0.28); }); ombrer();
  }
  function cote(L, T) { let d = L - cible.lacet; d -= Math.round(d / (2 * PI)) * 2 * PI; cible.lacet += d; if (T !== undefined) cible.tangage = T; bouge(); }
  /* le meilleur côté pour voir les pièces « ids » parmi « liste » : on garde le côté présent s'il va */
  function bonCote(liste, ids) { const note = L => { const d = [cos(cible.tangage) * sin(L), sin(cible.tangage) / H, cos(cible.tangage) * cos(L)]; return min(...ids.map(i => K.visible(liste, i, d))); }; if (note(cible.lacet) > 0.3) return; let m = -1, b = cible.lacet; for (let i = 0; i < 8; i++) { const L = cible.lacet + i * PI / 4, n = note(L) - (i % 7 ? 0.02 : 0); if (n > m) { m = n; b = L; } } cote(b); }

  /* ce qui tombe : chaque morceau d'un bloc, en se couchant du côté où il penche ; il ne traverse pas la table. sens : [x, z] ou rien */
  function chute(groupes, sens, fin) {
    let n = groupes.length; if (!n) { fin && fin(); return; } souligner([]); const C = [(B[0] + B[3]) / 2, (B[2] + B[5]) / 2];
    groupes.forEach((ids, g) => {
      const b = K.bornes(ids.map(i => l[i])), c = V((b[0] + b[3]) / 2, (b[1] + b[4]) / 2 * H, (b[2] + b[5]) / 2), d = sens ? sens(ids, g) : [c.x - C[0], (c.z - C[1]) + 0.01], L = Math.hypot(d[0], d[1]) || 1, dir = V(d[0] / L, 0, d[1] / L), axe = V(dir.z, 0, -dir.x), grp = new THREE.Group(), coins = []; grp.position.copy(c); tout.add(grp);
      ids.forEach(i => { const o = O[i]; o.position.sub(c); grp.add(o); const s = K.taille(l[i]); for (const x of [0, s[0]]) for (const z of [0, s[1]]) for (const y of [l[i].y, K.haut(l[i])]) coins.push(V(l[i].x + x, y * H, l[i].z + z).sub(c)); });
      const q = new THREE.Quaternion(), t = V(), haut = c.y - b[1] * H, long = 1.2 + haut * 0.9 + (b[1] ? 1.4 : 0);
      animer(1.05, k => { const a = doux(min(1, k * 1.05)); q.setFromAxisAngle(axe, a * PI / 2); grp.quaternion.copy(q); let bas = 0; coins.forEach(v => { bas = min(bas, t.copy(v).applyQuaternion(q).y); }); grp.position.set(c.x + dir.x * long * a, max(-bas, c.y - (b[1] ? 9 : 0) * k * k), c.z + dir.z * long * a); }, () => { grp.updateMatrixWorld(true); ids.forEach(i => tout.attach(O[i])); tout.remove(grp); if (!--n) { ombrer(); fin && fin(); } }, g * 0.08);
    });
  }
  function enlever(i, fin) { const o = O[i], y = o.position.y; souligner([i]); animer(0.55, k => { o.position.y = y + doux(k) * 3.5; o.scale.setScalar(1 - k * k * 0.98); }, () => { o.visible = false; o.scale.setScalar(1); o.position.y = y; souligner([]); fin && fin(); }); }
  function remettre() { finir(); O.forEach((o, i) => { tout.attach(o); o.visible = true; o.scale.setScalar(1); place(o, l[i]); }); souligner([]); ombrer(); }
  function secouer(ids, fin) { const X = ids.map(i => O[i].position.clone()); animer(0.7, k => { const a = sin(k * PI * 6) * 0.09 * (1 - k); ids.forEach((i, n) => { O[i].position.z = X[n].z + a * (0.4 + X[n].y * 0.35); }); }, () => { ids.forEach((i, n) => O[i].position.copy(X[n])); fin && fin(); }); }
  function teindre(f) { l.forEach((p, i) => { O[i].material = matiere(f ? f(i) : p.c); }); bouge(); }
  function glisser(i, p, s = 0.22, saut = 0.35) { l[i] = p; const o = O[i], a = o.position.clone(), r0 = o.rotation.y; place(o, p); const b = o.position.clone(); let r1 = o.rotation.y; r1 -= Math.round((r1 - r0) / (2 * PI)) * 2 * PI; animer(s, k => { o.position.lerpVectors(a, b, doux(k)); o.position.y += sin(k * PI) * saut; o.rotation.y = r0 + (r1 - r0) * doux(k); }); }
  function ajouter(p, clic) { l.push(p); const o = brique(p), y = o.position.y; O.push(o); tout.add(o); animer(0.28, k => { o.position.y = y + 2.4 * (1 - k * k); }, clic); }

  /* ---------- le bord d'une table, et ce qui montre l'équilibre ---------- */
  const decor = new THREE.Group(), marques = new THREE.Group(), fanions = {}; scene.add(decor, marques); let fond = 0, fil = null;
  const mat = (c, r = 0.7) => new THREE.MeshStandardMaterial({ color: c, roughness: r }), pave = (x0, x1, y0, y1, z0, z1, m) => { const o = new THREE.Mesh(new THREE.BoxGeometry(x1 - x0, y1 - y0, z1 - z0), m); o.position.set((x0 + x1) / 2, (y0 + y1) / 2, (z0 + z1) / 2); o.castShadow = o.receiveShadow = true; return o; };
  /* o : { long: longueur d'un objet, z: profondeur, bandes: combien de demi-longueurs sur la règle } ; rien : la table entière revient. La table finit à x = 0 ; la règle part de ce bord, au-dessus du vide */
  function bord(o) {
    [decor, marques].forEach(g => { g.traverse(x => { if (x.geometry) x.geometry.dispose(); }); g.clear(); }); fil = null; Object.keys(fanions).forEach(k => delete fanions[k]); fond = o ? -5 : 0; sol.position.y = fond; if (!o) { ombrer(); return; }
    const b = mat('#b9793f'), z = o.z; decor.add(pave(-60, 0, -0.9, 0, -1.5, z + 1.5, b), pave(-60, -1.2, -5, -0.9, -0.6, z + 0.6, mat('#8a5528'))); const C = ['#ffffff', '#3f86d8', '#ffffff', '#ef8a2b', '#ffffff', '#3f86d8']; for (let i = 0; i < o.bandes; i++) decor.add(pave(i * o.long / 2 + 0.02, (i + 1) * o.long / 2, -0.62, -0.12, z + 1.5, z + 1.62, mat(C[i], 0.5))); ombrer();
  }
  /* le fil à plomb : il part du milieu du poids (x, y en plaques) et pend jusque sous le bord. e : 'ok', 'juste' ou 'non' ; rien : on l'ôte */
  function aplomb(o) {
    if (!o) { if (fil) fil.visible = false; bouge(); return; } if (!fil) { const m = new THREE.MeshBasicMaterial({ color: '#1c7c43' }); fil = new THREE.Group(); const a = new THREE.Mesh(new THREE.SphereGeometry(0.26, 20, 14), m), c = new THREE.Mesh(new THREE.CylinderGeometry(0.045, 0.045, 1, 8), m), p = new THREE.Mesh(new THREE.ConeGeometry(0.27, 0.75, 20), m); p.rotation.x = PI; fil.add(a, c, p); fil.userData = { a, c, p, m, x: null }; marques.add(fil); }
    const u = fil.userData, y = o.y * H, bas = -1.7; fil.visible = true; u.m.color.set({ ok: '#1c7c43', juste: '#e07800', non: '#d02a1e' }[o.e]); u.a.position.y = y; u.c.position.y = (y + bas) / 2; u.c.scale.y = y - bas; u.p.position.y = bas - 0.3; const x0 = u.x === null || o.vite ? o.x : fil.position.x; u.x = o.x; animer(0.2, k => { fil.position.set(x0 + (o.x - x0) * doux(k), 0, o.z); });
  }
  /* un fanion planté sur la règle : le pari, le calcul, la mesure. y en plaques */
  function fanion(nom, x, y, z, c) { let f = fanions[nom]; if (x === null) { if (f) { marques.remove(f); delete fanions[nom]; bouge(); } return; } if (!f) { f = fanions[nom] = new THREE.Group(); const m = new THREE.Mesh(new THREE.CylinderGeometry(0.06, 0.06, 1, 8), mat('#3b4660')), d = new THREE.Mesh(new THREE.BoxGeometry(1.5, 0.85, 0.05), mat(c, 0.6)); d.position.x = 0.78; m.castShadow = d.castShadow = true; f.add(m, d); f.position.x = x; marques.add(f); } const Y = y * H, x0 = f.position.x; f.children[0].scale.y = Y + 0.6; f.children[0].position.y = (Y - 0.6) / 2; f.children[1].position.y = Y - 0.42; animer(0.18, k => f.position.set(x0 + (x - x0) * doux(k), 0, z)); }
  /* ce qui bascule par-dessus un bord : on tourne autour de lui, puis on tombe au sol. sens 1 : vers le vide ; -1 : en arrière */
  function basculer(ids, px, py, sens, fin) {
    const g = new THREE.Group(), pts = [], t = V(), q = new THREE.Quaternion(), axe = V(0, 0, -sens); g.position.set(px, py * H, 0); tout.add(g); ids.forEach(i => { O[i].position.sub(g.position); g.add(O[i]); const s = K.taille(l[i]); for (const x of [0, s[0]]) for (const y of [l[i].y, K.haut(l[i])]) pts.push(V(l[i].x + x - px, (y - py) * H, 0)); }); souligner([]);
    animer(1.15, k => { const a = k < 0.5 ? doux(k * 2) * 0.5 * 1.25 : 0.625 + (k - 0.5) * 2 * 0.95, u = max(0, k - 0.42) / 0.58; q.setFromAxisAngle(axe, a); g.quaternion.copy(q); let bas = 0; pts.forEach(v => { bas = min(bas, t.copy(v).applyQuaternion(q).y); }); g.position.set(px + sens * u * 3.2, max(sens > 0 ? fond - bas : -1e9, py * H - 15 * u * u), 0); }, () => { g.updateMatrixWorld(true); ids.forEach(i => tout.attach(O[i])); tout.remove(g); fin && fin(); });
  }

  /* une corde tendue de x0 à x1 ; la partie qui chante, de x0 à x, vibre quand on la pince */
  let corde = null; function tendre(o) { extra.clear(); corde = o; const T = 24, un = (a, b, c) => { const g = new THREE.TubeGeometry(new THREE.LineCurve3(V(a, 0, 0), V(b, 0, 0)), T, 0.09, 8), m = new THREE.Mesh(g, mat(c, 0.5)); m.position.set(0, o.y * H + 0.1, o.z); m.castShadow = true; extra.add(m); m.userData.repos = g.attributes.position.array.slice(); return m; }; corde.chante = un(o.x0, o.x, '#d8352a'); corde.muette = un(o.x, o.x1, '#8d97a3'); ombrer(); }
  function pincer(fin) { if (!corde) return; const P = corde.chante.geometry.attributes.position, R = corde.chante.userData.repos, moi = corde, n = corde.x - corde.x0; animer(0.9, k => { if (corde !== moi) return; const a = sin(k * PI * 2 * min(22, 120 / n)) * 0.42 * (1 - k) * (1 - k); for (let i = 0; i < P.count; i++) P.setY(i, R[i * 3 + 1] + a * sin(PI * (R[i * 3] - moi.x0) / n)); P.needsUpdate = true; }, fin); }

  /* une pomme, posée doucement ; elle tombe si on le demande */
  let fruit = null; function pomme(x, y, z, fin) { extra.clear(); fruit = new THREE.Group(); const g = new THREE.SphereGeometry(2.1, 28, 20), P = g.attributes.position; for (let i = 0; i < P.count; i++) { const v = V().fromBufferAttribute(P, i), r = Math.hypot(v.x, v.z) / 2.1; v.y *= 0.92; v.y -= Math.exp(-r * r * 9) * 0.58 * Math.sign(v.y); P.setY(i, v.y); } g.computeVertexNormals(); const m = new THREE.Mesh(g, new THREE.MeshStandardMaterial({ color: '#c8231d', roughness: 0.35 })), q = new THREE.Mesh(new THREE.CylinderGeometry(0.06, 0.09, 0.8, 8), new THREE.MeshStandardMaterial({ color: '#5b3a22' })), f = new THREE.Mesh(new THREE.SphereGeometry(0.42, 12, 8), new THREE.MeshStandardMaterial({ color: '#4c9a35' })); q.position.y = 1.85; q.rotation.z = -0.2; f.scale.set(1, 0.14, 0.5); f.position.set(0.5, 2.05, 0); m.castShadow = q.castShadow = f.castShadow = true; fruit.add(m, q, f); extra.add(fruit); const b = y * H + 1.93; animer(0.8, k => fruit.position.set(x, b + 5 * (1 - doux(k)), z), fin); }
  function pommeTombe(fin) { const p = fruit.position.clone(), s = min(0.6, p.y / 9); animer(0.35 + s, k => { fruit.position.y = max(1.93, p.y - (p.y + 3) * k * k); fruit.rotation.z = -k * 0.9; }, fin); }
  /* un petit drapeau planté : le but à atteindre */
  function drapeau(x, y, z) { extra.clear(); const m = new THREE.Mesh(new THREE.CylinderGeometry(0.05, 0.05, y * H + 1, 8), new THREE.MeshStandardMaterial({ color: '#46506a' })), f = new THREE.Mesh(new THREE.BoxGeometry(0.9, 0.55, 0.04), new THREE.MeshStandardMaterial({ color: '#19a05a' })); m.position.set(x, (y * H + 1) / 2, z); f.position.set(x + 0.45, y * H + 0.72, z); m.castShadow = f.castShadow = true; extra.add(m, f); ombrer(); }
  let fantome = null; function ombrePiece(p, bon) { if (fantome) { scene.remove(fantome); fantome = null; } if (p) { fantome = new THREE.Mesh(forme(p.t), new THREE.MeshStandardMaterial({ color: bon ? D.C[p.c] : '#d8352a', transparent: true, opacity: 0.5, depthWrite: false })); place(fantome, p); fantome.add(new THREE.LineSegments(contour(p.t), TRAIT)); scene.add(fantome); } bouge(); }
  function plaque(n) { if (grille) { scene.remove(grille); grille = null; } if (n) { const P = []; for (let i = -n; i < n; i++) for (let j = -n; j < n; j++) P.push([i + 0.5, j + 0.5]); grille = new THREE.InstancedMesh(new THREE.CircleGeometry(0.3, 16).rotateX(-PI / 2), new THREE.MeshBasicMaterial({ color: '#dcb886' }), P.length); const M = new THREE.Matrix4(); P.forEach(([x, z], i) => grille.setMatrixAt(i, M.makeTranslation(x, -0.01, z))); scene.add(grille); } ombrer(); }

  /* ---------- le doigt : glisser tourne, pincer rapproche, toucher désigne ---------- */
  const rayon = new THREE.Raycaster(), doigts = new Map(); let parti = null, ecart = 0; const evt = { touche: null, saisir: null }; let tenu = null;      // saisir(i, x) : un doigt se pose sur la pièce i ; s'il rend une fonction, elle reçoit de combien il avance vers la droite, puis null quand il se lève
  function sous(X, Y) { const r = toile.getBoundingClientRect(); rayon.setFromCamera(new THREE.Vector2((X - r.left) / r.width * 2 - 1, 1 - (Y - r.top) / r.height * 2), cam); const c = rayon.intersectObjects(O.filter(o => o.visible).flatMap(o => o.userData.pages ? [o, o.userData.pages] : [o]), false)[0]; if (c) { const n = c.face.normal.clone().transformDirection(c.object.matrixWorld), q = c.point.clone().addScaledVector(n, n.y > 0.4 ? -0.08 : 0.3); return { i: O.indexOf(O.includes(c.object) ? c.object : c.object.parent), pz: c.point.z, x: Math.floor(q.x), z: Math.floor(q.z), fx: q.x, fz: q.z }; } const s = rayon.ray.intersectPlane(new THREE.Plane(V(0, 1, 0), 0), V()); return s ? { i: -1, x: Math.floor(s.x), z: Math.floor(s.z), fx: s.x, fz: s.z } : null; }
  const enX = (X, Y, z) => { const r = toile.getBoundingClientRect(); rayon.setFromCamera(new THREE.Vector2((X - r.left) / r.width * 2 - 1, 1 - (Y - r.top) / r.height * 2), cam); const s = rayon.ray.intersectPlane(new THREE.Plane(V(0, 0, 1), -z), V()); return s ? s.x : 0; };      // où ce point de l'écran coupe le plan de face z
  toile.addEventListener('pointerdown', e => { if (evt.saisir && !doigts.size) { const r = sous(e.clientX, e.clientY), z = r && r.pz !== undefined ? r.pz : 4, x = enX(e.clientX, e.clientY, z), f = evt.saisir(r ? r.i : -1, x); if (f) { tenu = { f, x, z }; try { toile.setPointerCapture(e.pointerId); } catch (y) { /* doigt déjà levé */ } return; } } doigts.set(e.pointerId, [e.clientX, e.clientY]); try { toile.setPointerCapture(e.pointerId); } catch (x) { /* doigt déjà levé */ } parti = doigts.size === 1 ? [e.clientX, e.clientY, performance.now()] : null; ecart = 0; });
  toile.addEventListener('pointermove', e => { if (tenu) { tenu.f(enX(e.clientX, e.clientY, tenu.z) - tenu.x); return; } const a = doigts.get(e.pointerId); if (!a) return; const dx = e.clientX - a[0], dy = e.clientY - a[1]; doigts.set(e.pointerId, [e.clientX, e.clientY]); if (doigts.size > 1) { const [p, q] = [...doigts.values()], d = Math.hypot(p[0] - q[0], p[1] - q[1]); if (ecart) { zoom = min(2.5, max(0.7, zoom * d / ecart)); bouge(); } ecart = d; return; } if (parti && Math.hypot(e.clientX - parti[0], e.clientY - parti[1]) < 9) return; parti = null; cible.lacet -= dx * 0.0085; cible.tangage = min(1.35, max(0.08, cible.tangage + dy * 0.006)); vuC && (vuC.lacet = cible.lacet, vuC.tangage = cible.tangage); bouge(); });
  const leve = e => { if (tenu) { const f = tenu.f; tenu = null; f(null); } doigts.delete(e.pointerId); ecart = 0; if (e.type === 'pointerup' && parti && evt.touche) { const r = sous(e.clientX, e.clientY); parti = null; if (r) evt.touche(r); } parti = null; }; toile.addEventListener('pointerup', leve); toile.addEventListener('pointercancel', leve); toile.addEventListener('touchmove', e => e.preventDefault(), { passive: false });
  toile.addEventListener('wheel', e => { e.preventDefault(); zoom = min(2.5, max(0.7, zoom * Math.exp(-e.deltaY * 0.001))); bouge(); }, { passive: false });
  toile.addEventListener('webglcontextlost', e => { e.preventDefault(); }); toile.addEventListener('webglcontextrestored', () => ombrer());
  document.addEventListener('visibilitychange', () => { if (!document.hidden) bouge(); });

  return { THREE, evt, bord, aplomb, fanion, basculer, tendre, pincer, poser, etape, cadrer, cote, bonCote, souligner, chute, enlever, remettre, secouer, teindre, glisser, ajouter, pomme, pommeTombe, drapeau, ombrePiece, plaque, vider, finir, animer,
    dezoom: () => { zoom = 1; bouge(); }, lacet: () => cible.lacet, tangage: () => cible.tangage, bougeEncore: () => anims.length > 0, liste: () => l,
    ecran: i => { cam.updateMatrixWorld(); const r = toile.getBoundingClientRect(), o = O[i], v = V(); o.updateWorldMatrix(true, false); const q = K.T[l[i].t], L = []; for (let a = 0.5; a < q.w; a++) for (let b = 0.5; b < q.d; b++) L.push([a - q.w / 2, q.h * H * 0.98, b - q.d / 2]); for (let a = 0.5; a < q.w; a++) for (const s of [-1, 1]) L.push([a - q.w / 2, q.h * H / 2, s * q.d / 2 * 0.99]); for (let b = 0.5; b < q.d; b++) for (const s of [-1, 1]) L.push([s * q.w / 2 * 0.99, q.h * H / 3, b - q.d / 2]); for (const c of L) { v.set(...c).applyMatrix4(o.matrixWorld).project(cam); const X = r.left + (v.x + 1) / 2 * r.width, Y = r.top + (1 - v.y) / 2 * r.height, s = sous(X, Y); if (s && s.i === i && document.elementFromPoint(X, Y) === toile) return [X, Y]; } return null; },      // où toucher la pièce i (pour les robots)
    point: (x, y, z) => { cam.updateMatrixWorld(); const r = toile.getBoundingClientRect(), v = V(x, y * H, z).project(cam); return [r.left + (v.x + 1) / 2 * r.width, r.top + (1 - v.y) / 2 * r.height]; },
    photo: (W, Y, fond) => { vuC = null; rendu.setPixelRatio(1); rendu.setSize(W, Y, false); cam.aspect = W / Y; cam.updateProjectionMatrix(); viser(0); rendu.shadowMap.needsUpdate = true; if (fond) scene.background = new THREE.Color(fond); rendu.render(scene, cam); const u = toile.toDataURL('image/png'); scene.background = null; w = 0; taille(); return u; },
    direSale: () => sale, fermer: () => { vie = false; cancelAnimationFrame(tourne); guet.disconnect(); rendu.dispose(); } };
}
