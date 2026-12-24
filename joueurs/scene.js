/* La 3D de la page des joueurs : le personnage sur son estrade (on le tourne au doigt) et les petits portraits. Sans 3D, les dessins plats restent. */
import { creer, nouveauRendu, scenePortrait, THREE } from './perso3d.js';
const J = window.Joueurs, calme = matchMedia('(prefers-reduced-motion: reduce)').matches;
const HAUT = j => { const t = (j.tenue || {}).tete; return t === 'magicien' ? 2.62 : j.perso === 'lapin' ? 2.5 : t ? 2.2 : j.perso === 'renard' ? 2.12 : 2.02; };

/* ---------- les portraits : un seul rendu, l'un après l'autre ---------- */
let atelier = null, file = Promise.resolve(); const vus = new Map();
function photo(j, cadre) {
  if (!atelier) { const c = document.createElement('canvas'), r = nouveauRendu(c, { preserveDrawingBuffer: true }); r.setPixelRatio(1); r.setSize(208, 224, false); atelier = { c, r, s: scenePortrait(r, false), cam: new THREE.PerspectiveCamera(20, 208 / 224, 0.1, 40) }; }
  return creer(j, { ombres: false, calme: true }).then(p => {
    const a = atelier, h = HAUT(j), bas = cadre === 'tete' ? 0.80 : -0.05, m = (h + bas) / 2, d = Math.max(h - bas, cadre === 'tete' ? (j.perso === 'lion' ? 1.62 : 1.38) : 1.75) / 2 / Math.tan(Math.PI / 18) * 1.05, dos = j.tenue && j.tenue.dos && cadre !== 'tete';
    if (cadre === 'tete') Object.keys(p.parties).forEach(k => { p.parties[k].visible = k === 'tete'; });
    p.objet.rotation.y = dos ? 2.5 : -0.3; a.s.add(p.objet); a.cam.position.set(0, m + 0.25, d); a.cam.lookAt(0, m, 0); a.r.render(a.s, a.cam); a.s.remove(p.objet);
    return a.c.toDataURL('image/webp', 0.86);
  });
}
function portrait(j, cadre) {
  const s = cadre + J.signature(j);
  if (!vus.has(s)) { vus.set(s, file = file.then(() => photo(j, cadre)).catch(e => { vus.delete(s); return ''; })); }
  return vus.get(s).then(u => { if (u && j.id && cadre === 'tete') { const g = J.lire('joueurs-image-' + j.id, null); if (!g || g.s !== J.signature(j)) J.ecrire('joueurs-image-' + j.id, { s: J.signature(j), u }); } return u; });
}

/* ---------- l'estrade ---------- */
let e = null, perso = null, pour = '', demande = 0, angle = -0.3, vise = -0.3, vu = true, avant = 0;
function estrade() {
  const c = document.createElement('canvas'), r = nouveauRendu(c); r.setPixelRatio(Math.min(devicePixelRatio || 1, 2)); const s = scenePortrait(r), cam = new THREE.PerspectiveCamera(24, 1, 0.1, 40);
  e = { c, r, s, cam }; let x0 = null, a0 = 0, bouge = 0;
  c.addEventListener('pointerdown', v => { x0 = v.clientX; a0 = vise; bouge = 0; }); addEventListener('pointermove', v => { if (x0 === null) return; bouge = Math.max(bouge, Math.abs(v.clientX - x0)); vise = a0 + (v.clientX - x0) * 0.012; }); ['pointerup', 'pointercancel'].forEach(n => addEventListener(n, () => { x0 = null; }));
  c.addEventListener('click', v => { if (bouge > 8) v.stopPropagation(); });                                             // tourner n'est pas toucher
  [['tourneG', -0.8], ['tourneD', 0.8]].forEach(([id, d]) => { const b = document.getElementById(id); b.hidden = false; b.onclick = () => { vise += d; }; });
  new ResizeObserver(taille).observe(c); new IntersectionObserver(l => { vu = l[0].isIntersecting; if (vu) lancer(); }).observe(c); document.addEventListener('visibilitychange', () => { if (!document.hidden) lancer(); });
}
function taille() { const w = e.c.clientWidth, h = e.c.clientHeight; if (!w || !h) return; e.r.setSize(w, h, false); e.cam.aspect = w / h; cadrer(); }
function cadrer() { const h = 2.75, d = Math.max(h, 1.75 / e.cam.aspect) / 2 / Math.tan(Math.PI / 15) ; e.cam.position.set(0, 1.55, d); e.cam.lookAt(0, 1.24, 0); e.cam.updateProjectionMatrix(); }
let tourne = false;
function lancer() { if (!tourne && perso) { tourne = true; avant = performance.now(); requestAnimationFrame(image); } }
function image(t) {
  if (!vu || document.hidden || !e.c.isConnected) { tourne = false; return; }
  const dt = Math.min(0.05, (t - avant) / 1000); avant = t; angle += (vise - angle) * Math.min(1, dt * 9); perso.objet.rotation.y = angle; perso.temps(dt); e.r.render(e.s, e.cam); requestAnimationFrame(image);
}
function montrer(lieu, j) {
  if (!e) estrade(); if (e.c.parentNode !== lieu) { lieu.textContent = ''; lieu.appendChild(e.c); taille(); }
  const qui = j.perso, moi = ++demande;
  if (perso && pour === qui) { perso.vetir(j.tenue, j.couleur); return; }
  creer(j, { calme }).then(p => { if (moi !== demande) return montrer(lieu, J.un(j.id) || j); if (perso) e.s.remove(perso.objet); perso = p; pour = qui; e.s.add(p.objet); lancer(); p.jouer('salue'); }).catch(() => { lieu.innerHTML = J.dessin(j); });
}
function jouer(g) { if (perso) { vise = Math.round(vise / (2 * Math.PI)) * 2 * Math.PI - 0.3; perso.jouer(g); lancer(); } }

if (J && J.possible) try {
  const c = document.createElement('canvas'); if (!(c.getContext('webgl2'))) throw new Error('sans 3D');
  window.Scene3D = { portrait, montrer, jouer, pret: () => !!perso }; document.dispatchEvent(new Event('scene3d'));
} catch (x) { /* les dessins plats suffisent */ }
