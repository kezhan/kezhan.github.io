/* Un enfant en volume, qu'on tourne et qu'on approche : Lina, Tom, Mei et Sami (joueurs/heros3d.js).
 *   await charger(enfant) ; const v = ouvrir(boite, enfant, { cadre: 'corps' | 'visage', toucher(zone, x, y) });
 *   v.ou(zone) : [x, y, visible] à l'écran ;  v.indice(zone, oui) ;  v.montrer(zone) ;  v.content() ;  v.bouge() ;  v.fermer()
 * Un doigt tourne, deux doigts approchent l'endroit pincé, un petit appui touche. Pieds à y = 0, regard vers +z, x > 0 à la gauche de l'enfant. */
import { heros } from '../joueurs/heros3d.js';
import { nouveauRendu, scenePortrait, THREE } from '../joueurs/perso3d.js';
const { min, max, abs, hypot, sin, cos, PI } = Math, V = (x, y, z) => new THREE.Vector3(x, y, z), borne = (a, b, x) => max(a, min(b, x)), prets = {}, D2 = 26 * PI / 360;
export function charger(e) { const n = e.nom.toLowerCase(); return heros(n).then(h => { if (prets[n]) prets[n].fermer(); prets[n] = h; return h; }); }

// où montrer chaque partie, au repos (bras en croix) : x > 0, l'autre côté est son reflet
const LIEUX = { corps: { tete: [[0, 1.75, 0.45]], ventre: [[0, 0.8, 0.3]], poitrine: [[0, 1.05, 0.3]], bras: [[0.45, 1.1, 0.1], [0.62, 1.1, 0.1]], main: [[0.9, 1.1, 0.08]], jambe: [[0.17, 0.36, 0.13]], pied: [[0.17, 0.09, 0.24]], dos: [[0, 0.95, -0.3]], cou: [[0, 1.24, 0.2]], fesses: [[0, 0.55, -0.3]] },
  visage: { cheveux: [[0, 2.12, 0.1], [0.2, 2.02, 0.2], [0, 1.9, -0.45]], oreilles: [[0.5, 1.52, 0]], yeux: [[0.195, 1.6, 0.45]], nez: [[0, 1.52, 0.52]], bouche: [[0, 1.405, 0.42]], joues: [[0.29, 1.475, 0.36]], front: [[0, 1.8, 0.4]], menton: [[0, 1.31, 0.38]], cou: [[0, 1.2, 0.2]] } };
function zoneDe(cadre, p, partie, avant) {
  const tete = /yeux|nez|oreilles|cheveux|sourcils|peau|head/.test(partie), X = abs(p.x);
  if (cadre === 'corps') { if (tete) return 'tete'; if (/hand|wrist/.test(partie)) return 'main'; if (/arm/.test(partie)) return 'bras'; if (p.y > 0.22 && p.y < 0.5) return 'jambe'; if (/foot|toes|leg/.test(partie) && p.y <= 0.22) return 'pied'; if (/leg/.test(partie) && p.y < 0.5) return 'jambe'; if (p.y > 1.2) return 'cou'; if (!avant) return p.y < 0.62 ? 'fesses' : 'dos'; return p.y > 0.98 ? 'poitrine' : 'ventre'; }
  if (!tete) return 'cou'; if (partie === 'sourcils') return 'front'; if (/yeux|nez|oreilles|cheveux/.test(partie)) return partie;
  if (!avant || p.y < 1.25) return 'cou'; if (hypot((p.x) / 1.5, p.y - 1.405) < 0.075) return 'bouche'; if (X > 0.1 && X < 0.29 && p.y > 1.52 && p.y < 1.7) return 'yeux'; if (p.y > 1.68) return 'front'; if (p.y < 1.36 && X < 0.22) return 'menton'; return X < 0.1 && p.y > 1.47 ? 'nez' : 'joues';
}

export function ouvrir(boite, e, o) {
  const cv = document.createElement('canvas'); cv.className = 'trois'; cv.setAttribute('role', 'img'); cv.setAttribute('aria-label', e.nom + ' en volume. Glisse pour tourner, pince pour approcher, touche une partie du corps.');
  const r = nouveauRendu(cv), s = scenePortrait(r), cam = new THREE.PerspectiveCamera(26, 1, 0.05, 60), calme = matchMedia('(prefers-reduced-motion: reduce)').matches, visage = o.cadre === 'visage', objet = new THREE.Group(), g = prets[e.nom.toLowerCase()], LX = LIEUX[o.cadre]; r.setPixelRatio(min(devicePixelRatio || 1, 2)); boite.insertBefore(cv, boite.firstChild); s.add(objet); objet.add(g.objet); const os = g.os, T = g.taille, corps = g.corps; g.objet.traverse(x => { if (x.isMesh && x.visible && x.material.map && x.material.map.anisotropy < 8) x.material.map.anisotropy = 8; });
  const centre = visage ? 1.66 : T * 0.48, DEBUT = { b: 0.05, v: [0, centre, 0], z: 1 }, but = { a: visage ? -0.2 : -0.3, b: 0.05, v: DEBUT.v.slice(), z: 1 }, oeil = { a: calme ? but.a : but.a - 0.6, b: 0.05, v: DEBUT.v.slice(), z: calme ? 1 : 0.85 }; let L = 1, H = 1, base = 4, vivant = true, avant = 0, t = 0, joie = 0, tourne = 0;
  function taille() { L = boite.clientWidth; H = boite.clientHeight; if (!L || !H) return; r.setSize(L, H, false); cam.aspect = L / H; cam.updateProjectionMatrix(); const h = visage ? 1.42 : T * 1.2, w = visage ? 1.36 : 1.75, k = 2 * Math.tan(D2); base = max(h / k, w / k / cam.aspect) + (visage ? 0.4 : 0.3); }
  const ro = new ResizeObserver(taille); ro.observe(boite); taille();
  // un point au repos -> le sommet le plus proche, qui suit ensuite le squelette
  const sommets = {}, w1 = V(0, 0, 0), repos = corps.geometry.attributes.position;
  function centres(z) { return sommets[z] = sommets[z] || (LX[z] || []).flatMap(q => abs(q[0]) > 0.01 ? [q, [-q[0], q[1], q[2]]] : [q]).map(q => { let m = 0, x = 99; for (let i = 0; i < repos.count; i++) { const y = (repos.getX(i) - q[0]) ** 2 + (repos.getY(i) - q[1]) ** 2 + (repos.getZ(i) - q[2]) ** 2; if (y < x && zoneDe(o.cadre, w1.fromBufferAttribute(repos, i), g.partie(i), q[2] >= 0) === z) { x = y; m = i; } } return [corps, m]; }); }
  const place = ([p, i], v) => { p.getVertexPosition(i, v); return p.localToWorld(v); };
  // les indices : une lumière qui respire sur l'endroit cherché, visible à travers le corps
  const lum = new THREE.MeshBasicMaterial({ color: '#ffcf3a', transparent: true, opacity: 0, depthTest: false }), sphere = new THREE.SphereGeometry(1, 20, 14), halos = [0, 1, 2, 3].map(() => { const m = new THREE.Mesh(sphere, lum); m.scale.setScalar(visage ? 0.075 : 0.13); m.renderOrder = 9; m.visible = false; s.add(m); return m; }); let montre = '';
  function ecran(c) { place(c, w1); const d = w1.clone().sub(cam.position); w1.project(cam); return [(w1.x + 1) / 2 * L, (1 - w1.y) / 2 * H, d]; }
  const rayon = new THREE.Raycaster();
  function viser(x, y) {
    rayon.setFromCamera(new THREE.Vector2(x / L * 2 - 1, 1 - y / H * 2), cam); const h = rayon.intersectObject(corps, false)[0];
    if (h) { const q = V(0, 0, 0), f = h.face; [f.a, f.b, f.c].forEach(k => q.add(w1.fromBufferAttribute(repos, k))); q.multiplyScalar(1 / 3); if (h.barycoord) q.set(0, 0, 0).addScaledVector(w1.fromBufferAttribute(repos, f.a), h.barycoord.x).addScaledVector(w1.fromBufferAttribute(repos, f.b), h.barycoord.y).addScaledVector(w1.fromBufferAttribute(repos, f.c), h.barycoord.z); return zoneDe(o.cadre, q, g.partie(f.a), q.z > 0); }
    let m = null, q = 28; Object.keys(LX).forEach(z => centres(z).forEach(c => { const e1 = ecran(c), d = hypot(e1[0] - x, e1[1] - y); if (d < q) { q = d; m = z; } })); return m;      // un petit doigt vise mal
  }
  /* ---------- les doigts ---------- */
  let doigts = [], bouge = 0, ecart = 0, elan = 0; const ici = v => { const b = cv.getBoundingClientRect(); return [v.clientX - b.left, v.clientY - b.top]; }, limite = () => { but.z = borne(visage ? 0.4 : 0.22, 1.3, but.z); but.b = borne(-0.4, 0.9, but.b); but.v[1] = borne(0.05, T, but.v[1]); [0, 2].forEach(i => { but.v[i] = borne(-0.7, 0.7, but.v[i]); }); };
  function approcher(k, x, y) { const z0 = but.z; but.z = borne(visage ? 0.4 : 0.22, 1.3, z0 * k); k = but.z / z0; if (x !== undefined) { const u = 2 * Math.tan(D2) * base * z0 / H, dx = (x - L / 2) * u * (1 - k), dy = -(y - H / 2) * u * (1 - k); but.v[0] += dx * cos(oeil.a); but.v[2] -= dx * sin(oeil.a); but.v[1] += dy; } if (k > 1) for (let i = 0; i < 3; i++) but.v[i] += (DEBUT.v[i] - but.v[i]) * min(1, (k - 1) * 0.9); limite(); }
  cv.addEventListener('pointerdown', v => { try { cv.setPointerCapture(v.pointerId); } catch (x) { /* tant pis */ } const q = ici(v); doigts.push({ id: v.pointerId, x: q[0], y: q[1] }); if (doigts.length === 1) bouge = 0; else bouge = 99; ecart = 0; elan = 0; });
  cv.addEventListener('pointermove', v => { const d = doigts.filter(x => x.id === v.pointerId)[0]; if (!d) return; const q = ici(v), dx = q[0] - d.x, dy = q[1] - d.y; d.x = q[0]; d.y = q[1]; bouge += abs(dx) + abs(dy);
    if (doigts.length === 2) { const [a, b] = doigts, n = hypot(a.x - b.x, a.y - b.y); if (ecart) approcher(ecart / n, (a.x + b.x) / 2, (a.y + b.y) / 2); ecart = n; return; } if (bouge < 9) return; const k = 5.2 / min(L, 700); but.a -= dx * k; elan = -dx * k; but.b += dy * k * 0.6; limite(); });
  const lache = v => { const seul = doigts.length === 1; doigts = doigts.filter(x => x.id !== v.pointerId); ecart = 0; if (seul && bouge >= 9) but.a += elan * 5; if (v.type === 'pointerup' && seul && bouge < 9) { const q = ici(v), z = viser(q[0], q[1]), b = cv.getBoundingClientRect(); if (z) o.toucher(z, q[0] + b.left, q[1] + b.top); } };
  cv.addEventListener('pointerup', lache); cv.addEventListener('pointercancel', lache); cv.addEventListener('wheel', v => { v.preventDefault(); const q = ici(v); approcher(Math.exp(borne(-120, 120, v.deltaY) * 0.0018), q[0], q[1]); }, { passive: false });
  const barre = document.createElement('div'); barre.className = 'regard'; [['−', 'Reculer', () => approcher(1.45)], ['+', 'Approcher', () => approcher(0.7)], ['<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M19 12a7 7 0 1 1-2.200-5.100M19 3.500V8h-4.500"/></svg>', 'Tourner', () => { but.a += PI / 2; }]].forEach(([d, n, f]) => { const b = document.createElement('button'); b.type = 'button'; b.innerHTML = d; b.setAttribute('aria-label', n); b.onclick = f; barre.appendChild(b); }); boite.appendChild(barre);
  function placer() { cam.position.set(oeil.v[0] + sin(oeil.a) * cos(oeil.b) * base * oeil.z, oeil.v[1] + sin(oeil.b) * base * oeil.z, oeil.v[2] + cos(oeil.a) * cos(oeil.b) * base * oeil.z); cam.lookAt(oeil.v[0], oeil.v[1], oeil.v[2]); cam.updateMatrixWorld(); }
  function image(n) {
    if (!vivant) return; requestAnimationFrame(image); if (document.hidden) return; const dt = min(0.12, (n - avant) / 1000 || 0.016); avant = n; t += dt; const k = calme ? 1 : 1 - Math.exp(-dt * 9); ['a', 'b', 'z'].forEach(c => { oeil[c] += (but[c] - oeil[c]) * k; }); for (let i = 0; i < 3; i++) oeil.v[i] += (but.v[i] - oeil.v[i]) * k; placer();
    // il respire, il cligne, il suit du regard celui qui le regarde ; content, il saute de joie
    const a = Math.atan2(sin(oeil.a), cos(oeil.a)), suit = abs(a) < 1.5 ? borne(-0.45, 0.45, a * 0.5) : 0; joie = max(0, joie - dt * 0.6); g.avance(calme ? 0 : dt); g.sourire(joie > 0 ? 1 : 0); tourne += (suit - tourne) * k * 0.4; if (!calme) os.head.rotateY(tourne);
    if (visage && joie > 0 && !calme) os.head.rotateZ(joie * 0.09 * sin(t * 9)); if (montre) { objet.updateMatrixWorld(true); centres(montre).forEach((c, i) => { if (halos[i]) place(c, halos[i].position); }); } lum.opacity = montre ? 0.42 + 0.2 * sin(t * 6) : 0; r.render(s, cam);
  }
  placer(); requestAnimationFrame(image);
  return {
    ou(z) { objet.updateMatrixWorld(true); const b = cv.getBoundingClientRect(); let m = null; centres(z).forEach(c => { const e1 = ecran(c), vu = viser(e1[0], e1[1]) === z, d = -e1[2].length(); if (!m || (vu ? 9 : 0) + d > m[3]) m = [e1[0] + b.left, e1[1] + b.top, vu, (vu ? 9 : 0) + d]; }); return m; },
    zone: viser,
    bouge() { return abs(but.a - oeil.a) + abs(but.b - oeil.b) + abs(but.z - oeil.z) + hypot(but.v[0] - oeil.v[0], but.v[1] - oeil.v[1], but.v[2] - oeil.v[2]) > 0.03 || joie > 0.02 || !g.repos(); },
    indice(z, oui) { montre = oui ? z : ''; halos.forEach((m, i) => { m.visible = !!oui && i < centres(z).length; }); },
    // on ne peut pas trouver le dos de face : après deux essais, il se tourne tout seul
    montrer(z) { but.a = z === 'dos' || z === 'fesses' ? Math.round((oeil.a - PI) / (2 * PI)) * 2 * PI + PI - 0.3 : Math.round(oeil.a / (2 * PI)) * 2 * PI - (z === 'oreilles' ? 0.9 : 0.2); but.z = 1; but.v = DEBUT.v.slice(); but.b = DEBUT.b; }, content() { joie = 1; if (!visage && !calme) g.geste('Cheering', 1.25); }, oeil, but,
    fermer() { vivant = false; ro.disconnect(); cv.remove(); barre.remove(); objet.remove(g.objet); lum.dispose(); sphere.dispose(); r.dispose(); if (r.forceContextLoss) r.forceContextLoss(); }
  };
}
