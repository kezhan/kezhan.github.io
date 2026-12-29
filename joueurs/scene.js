/* La 3D de la page des joueurs : le personnage sur son estrade (on le tourne au doigt) et les petits portraits. Sans 3D, les dessins plats restent. */
import { creer, nouveauRendu, scenePortrait, THREE } from './perso3d.js';
import { entier } from './entier3d.js';
const J = window.Joueurs, calme = matchMedia('(prefers-reduced-motion: reduce)').matches;
const HAUT = j => { const t = (j.tenue || {}).tete; return t === 'magicien' ? 2.62 : j.perso === 'lapin' ? 2.5 : t ? 2.2 : j.perso === 'renard' ? 2.12 : 2.02; };

/* ---------- les portraits : un seul rendu, l'un après l'autre ---------- */
let atelier = null, entrer = null, file = new Promise(ok => { entrer = ok; });      // le grand personnage d'abord ; les portraits attendent qu'il soit là
const vus = new Map();
function photo(j, cadre, mine) {
  if (!atelier) { const c = document.createElement('canvas'), r = nouveauRendu(c, { preserveDrawingBuffer: true }); r.setPixelRatio(1); r.setSize(208, 224, false); atelier = { c, r, s: scenePortrait(r, false), cam: new THREE.PerspectiveCamera(20, 208 / 224, 0.1, 40) }; }
  return (cadre === 'tete' ? creer(j, { ombres: false, calme: true }) : entier(j, { ombres: false, calme: true, t: 0 })).then(p => {
    const a = atelier, h = HAUT(j), dos = j.tenue && j.tenue.dos && cadre !== 'tete', bas = cadre === 'tete' ? 0.80 : dos ? 0.3 : 0.62, m = (h + bas) / 2, d = Math.max(h - bas, cadre === 'tete' ? (j.perso === 'lion' ? 1.62 : 1.38) : 1.5) / 2 / Math.tan(Math.PI / 18) * 1.05;
    if (cadre === 'tete') Object.keys(p.parties).forEach(k => { p.parties[k].visible = k === 'tete'; });
    if (mine) { p.appuyer(1.7); p.mine(mine === 'joie' ? 'rire' : mine); if (mine === 'concentre') p.jouer('pense'); for (let i = 0; i < 20; i++) p.temps(0.05); p.regarder(0, 0, 9); for (let i = 0; i < 6; i++) p.temps(0.02); }
    p.objet.rotation.y = mine ? -0.12 : dos ? 2.5 : -0.3; a.s.add(p.objet); a.cam.position.set(0, m + (cadre === 'tete' || dos ? 0.25 : -0.25), d); a.cam.lookAt(0, m, 0); a.r.render(a.s, a.cam); a.s.remove(p.objet); if (p.jeter) p.jeter();
    return a.c.toDataURL('image/webp', 0.86);
  });
}
function portrait(j, cadre, mine) {
  const s = cadre + (mine || '') + J.signature(j);
  if (!vus.has(s)) { vus.set(s, file = file.then(() => photo(j, cadre, mine)).catch(e => { vus.delete(s); return ''; })); }
  return vus.get(s).then(u => { if (u && j.id && cadre === 'tete' && !mine) { const g = J.lire('joueurs-image-' + j.id, null); if (!g || g.s !== J.signature(j)) J.ecrire('joueurs-image-' + j.id, { s: J.signature(j), u }); } return u; });
}

/* ---------- l'estrade ---------- */
let e = null, perso = null, pour = '', demande = 0, angle = -0.3, vise = -0.3, vu = true, avant = 0;
function estrade() {
  const c = document.createElement('canvas'), r = nouveauRendu(c); r.setPixelRatio(Math.min(devicePixelRatio || 1, 2)); const s = scenePortrait(r), cam = new THREE.PerspectiveCamera(24, 1, 0.1, 40);
  e = { c, r, s, cam }; let x0 = null, a0 = 0, bouge = 0;
  c.addEventListener('pointerdown', v => { x0 = v.clientX; a0 = vise; bouge = 0; }); addEventListener('pointermove', v => { if (x0 === null) return; bouge = Math.max(bouge, Math.abs(v.clientX - x0)); vise = a0 + (v.clientX - x0) * 0.012; }); ['pointerup', 'pointercancel'].forEach(n => addEventListener(n, () => { x0 = null; }));
  c.addEventListener('click', v => { if (bouge > 8) v.stopPropagation(); });                                             // tourner n'est pas toucher
  [['tourneG', -0.8], ['tourneD', 0.8]].forEach(([id, d]) => { const b = document.getElementById(id); if (!b) return; b.hidden = false; b.onclick = () => { vise += d; }; });
  new ResizeObserver(taille).observe(c); new IntersectionObserver(l => { vu = l[0].isIntersecting; if (vu) lancer(); }).observe(c); document.addEventListener('visibilitychange', () => { if (!document.hidden) lancer(); });
}
function taille() { const w = e.c.clientWidth, h = e.c.clientHeight; if (!w || !h) return; e.r.setSize(w, h, false); e.cam.aspect = w / h; cadrer(); if (perso) e.r.render(e.s, e.cam); }      // changer de taille vide la toile : on la repeint aussitôt
function cadrer() { const h = 2.75, d = Math.max(h, 1.75 / e.cam.aspect) / 2 / Math.tan(Math.PI / 15) ; e.cam.position.set(0, 1.55, d); e.cam.lookAt(0, 1.24, 0); e.cam.updateProjectionMatrix(); }
let tourne = false;
function lancer() { if (!tourne && perso) { tourne = true; avant = performance.now(); requestAnimationFrame(image); } }
function image(t) {
  if (!vu || document.hidden || !e.c.isConnected) { tourne = false; return; }
  const dt = Math.min(0.05, (t - avant) / 1000); avant = t; angle += (vise - angle) * Math.min(1, dt * 9); perso.objet.rotation.y = angle; perso.temps(dt); e.r.render(e.s, e.cam); requestAnimationFrame(image);
}
function montrer(lieu, j) {
  if (!e) estrade(); const poser = () => { if (e.c.parentNode !== lieu) { lieu.textContent = ''; lieu.appendChild(e.c); taille(); } }; if (perso) poser(); else if (!lieu.firstChild) lieu.innerHTML = J.dessin(j);      // le dessin reste en place jusqu'à ce que la 3D soit vraiment prête
  const qui = j.perso, moi = ++demande;
  if (perso && pour === qui) { perso.vetir(j.tenue, j.couleur); if (perso.humeur() === 'concentre') perso.mine('calme'); return; }
  entier(j, { calme }).then(p => { if (moi !== demande) { p.jeter(); return; } if (perso) { e.s.remove(perso.objet); perso.jeter(); } perso = p; pour = qui; e.s.add(p.objet); poser(); memoire(j); lancer(); p.jouer('salue'); requestAnimationFrame(() => setTimeout(entrer, 60)); setTimeout(entrer, 600); }).catch(() => { lieu.innerHTML = J.dessin(j); entrer(); });
}
// la photo de la 3D, gardée pour la prochaine visite : l'accueil la montre tout de suite, à la place du dessin plat (une seule, celle du joueur actif)
function memoire(j) {
  if (!j.id || !e.c.width || !e.c.height) return; const a = J.lire('joueurs-corps', null), s = J.signature(j); if (a && a.id === j.id && a.s === s) return;
  try { angle = vise; perso.objet.rotation.y = angle; perso.temps(0); e.r.render(e.s, e.cam); const k = Math.min(1, 420 / e.c.height), c = document.createElement('canvas'); c.width = Math.round(e.c.width * k); c.height = Math.round(e.c.height * k); c.getContext('2d').drawImage(e.c, 0, 0, c.width, c.height); J.ecrire('joueurs-corps', { id: j.id, s, u: c.toDataURL('image/webp', 0.86) }); } catch (x) { /* plus de place : le dessin plat suffira */ }
}
// une émotion : le visage la garde un moment, et le corps l'accompagne
const GESTES = { joie: 'saute', surprise: 'sursaute', triste: 'triste', concentre: 'pense', effort: 'attend', calme: 'attend' }; let retour = 0;
function mine(n) { if (!perso) return; clearTimeout(retour); vise = Math.round(vise / (2 * Math.PI)) * 2 * Math.PI - 0.15; perso.jouer('attend'); if (n !== 'joie' || !calme) perso.jouer(calme && n !== 'concentre' ? 'attend' : GESTES[n]); perso.appuyer(1.6); perso.mine('calme'); perso.mine(n === 'joie' ? 'rire' : n, 5); perso.regarder(0, 0, 2.4); retour = setTimeout(() => { if (perso.geste() === 'pense') perso.jouer('attend'); }, 5000); lancer(); }
// il s'étonne d'un habit neuf, et regarde où il est posé
const OU = { tete: [0, 1], yeux: [0, 0.2], cou: [0, -1], dos: [-1, 0] };
function essayer(place) { if (!perso) return; jouer('sursaute'); perso.mine('joie', 2.4); perso.mine('surprise', 0.9); perso.regarder(...(OU[place] || [0, 0]), 1.1); setTimeout(() => perso.mine('joie', 1.4), 900); }
// ses yeux suivent le doigt ou la souris, partout sur la page
function suivre(v) { if (!perso || !vu || !e.c.isConnected) return; const r = e.c.getBoundingClientRect(), x = (v.clientX - r.left - r.width / 2) / Math.max(220, r.width), y = (r.top + r.height * 0.42 - v.clientY) / Math.max(220, r.height), a = Math.cos(angle) < 0.2 ? 0 : 1; perso.regarder(x * 1.6 * a, y * 1.5 * a, 1.6); }
['pointermove', 'pointerdown'].forEach(n => addEventListener(n, suivre, { passive: true }));
function jouer(g) { if (perso) { vise = Math.round(vise / (2 * Math.PI)) * 2 * Math.PI - 0.3; perso.jouer(g); lancer(); } }

if (J && J.possible) try {
  const c = document.createElement('canvas'); if (!(c.getContext('webgl2'))) throw new Error('sans 3D');
  window.Scene3D = { portrait, montrer, jouer, mine, essayer, pret: () => !!perso, etat: () => perso && ({ humeur: perso.humeur(), geste: perso.geste() }) }; document.dispatchEvent(new Event('scene3d')); if (!demande) entrer();
} catch (x) { /* les dessins plats suffisent */ }
