/* La fabrique de flocons.
 * Un papier plié est un « coin » : la part de disque comprise entre deux plis. Tout le jeu dessine ce coin une seule fois
 * (papier moins découpes) puis le recopie 2 x n fois, tourné ou retourné : c'est exactement ce que fait le dépliage.
 * Unités : le papier a un rayon de 100, le centre du flocon est en (0, 0), l'angle se mesure depuis le haut, dans le sens des aiguilles. */
(() => {
'use strict';

const $ = (s, el = document) => el.querySelector(s);
const R = 100, PAD = 6, TAU = Math.PI * 2;
const DPR = Math.min(window.devicePixelRatio || 1, 2);
const mq = matchMedia('(prefers-reduced-motion: reduce)');
let calme = mq.matches;
mq.addEventListener?.('change', e => { calme = e.matches; if (courant) courant.sale = true; });
const borne = (x, a, b) => Math.max(a, Math.min(b, x));
const doux = t => t < .5 ? 4 * t * t * t : 1 - Math.pow(-2 * t + 2, 3) / 2;
const al = n => Math.PI / n;                       // l'angle du coin plié
const pol = (r, t) => [r * Math.sin(t), -r * Math.cos(t)];
const toile = (w, h) => { const c = document.createElement('canvas'); c.width = w; c.height = h; return c; };

/* ---------- Mémoire (rien ne quitte l'appareil) ---------- */
const CLE = 'fabrique-flocons-v1';
const memo = { son: true, fait: { 4: [], 7: [] }, flocons: [] };
try {
  const lu = JSON.parse(localStorage.getItem(CLE) || '{}');
  if (typeof lu.son === 'boolean') memo.son = lu.son;
  for (const a of [4, 7]) if (lu.fait && Array.isArray(lu.fait[a])) memo.fait[a] = lu.fait[a].filter(i => Number.isInteger(i) && i >= 0 && i < 10);
  if (Array.isArray(lu.flocons)) memo.flocons = lu.flocons.filter(f => f && [1, 2, 4, 6].includes(f.n) && Array.isArray(f.cuts) && f.cuts.every(d => d && (Array.isArray(d.p) || ['rond', 'losange', 'carre', 'tri', 'etoile', 'coeur', 'goutte', 'lune'].includes(d.k)))).slice(-24);
} catch (e) { /* mémoire illisible : on repart de zéro */ }
const noter = () => { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* mode privé : le jeu marche sans */ } };

/* ---------- Formes ---------- */
const cercle = (n, r = 1) => Array.from({ length: n }, (_, i) => pol(r, i / n * TAU));
const coeurPts = (n, m) => Array.from({ length: n }, (_, i) => { const t = i / n * TAU;
  return [16 * Math.pow(Math.sin(t), 3) * m, -(13 * Math.cos(t) - 5 * Math.cos(2 * t) - 2 * Math.cos(3 * t) - Math.cos(4 * t)) * m]; });
const FORMES = {
  rond: cercle(30),
  losange: [[0, -1.4], [.7, 0], [0, 1.4], [-.7, 0]],
  carre: [[-.9, -.9], [.9, -.9], [.9, .9], [-.9, .9]],
  tri: [[0, -1.2], [1.1, .8], [-1.1, .8]],
  etoile: Array.from({ length: 10 }, (_, i) => pol(i % 2 ? .56 : 1.32, i / 10 * TAU)),
  coeur: coeurPts(36, 1 / 15).map(([x, y]) => [x, y - .12]),
  goutte: [[0, -1.55], ...Array.from({ length: 19 }, (_, i) => { const p = pol(.85, (38 + i * (284 / 18)) * Math.PI / 180); return [p[0], p[1] + .35]; })],
  lune: [...Array.from({ length: 22 }, (_, i) => pol(1.15, (150.3 + i * (239.4 / 21)) * Math.PI / 180)),
         ...Array.from({ length: 15 }, (_, i) => { const p = pol(1, (-2.9 - i * (174.2 / 14)) * Math.PI / 180); return [p[0] + .62, p[1]]; })],
};
// Une découpe est soit un emporte-pièce {k, x, y, s, a, fl}, soit un coup de ciseaux {p: [x0, y0, x1, y1…], w}.
function ptsDecoupe(d) {
  const c = Math.cos(d.a || 0), s = Math.sin(d.a || 0);
  return FORMES[d.k].map(([x, y]) => { if (d.fl) x = -x; x *= d.s; y *= d.s; return [d.x + x * c - y * s, d.y + x * s + y * c]; });
}
const RHO = { etoile: { 2: .5, 4: .5, 6: .55 }, fleur: { 2: .6, 4: .55, 6: .62 } };
const PAPIERS1 = {   // les décorations pliées en deux : la moitié droite du contour
  boule: Array.from({ length: 49 }, (_, i) => pol(R, i / 48 * Math.PI)),
  sapin: [[0, -95], [26, -52], [13, -52], [42, -8], [22, -8], [60, 42], [11, 42], [11, 72], [0, 72]],
  etoile: [0, 36, 72, 108, 144, 180].map((d, i) => pol(i % 2 ? 46 : 100, d * Math.PI / 180)),
  coeur: coeurPts(72, 5.4).slice(0, 37).map(([x, y]) => [Math.max(0, x), y - 12]),
};
function papier(n, forme) {
  if (n === 1) return PAPIERS1[forme] || PAPIERS1.boule;
  const a = al(n), pts = [[0, 0]];
  if (forme === 'etoile') pts.push(pol(R, 0), pol(R * RHO.etoile[n], a));
  else for (let i = 0; i <= 24; i++) { const u = i / 24, r = forme === 'fleur' ? R * (RHO.fleur[n] + (1 - RHO.fleur[n]) * Math.pow(Math.cos(Math.PI * u / 2), 2)) : R; pts.push(pol(r, u * a)); }
  return pts;
}
function tracer(c, pts) { c.moveTo(pts[0][0], pts[0][1]); for (let i = 1; i < pts.length; i++) c.lineTo(pts[i][0], pts[i][1]); c.closePath(); }
function remplirDecoupe(c, d) {
  c.beginPath();
  if (d.p) {
    c.moveTo(d.p[0], d.p[1]); for (let i = 2; i < d.p.length; i += 2) c.lineTo(d.p[i], d.p[i + 1]);
    if (d.w) { c.lineWidth = d.w; c.stroke(); }
    c.closePath(); if (!d.o) c.fill();
  } else { tracer(c, ptsDecoupe(d)); c.fill(); }
}

/* ---------- Le coin plié, dessiné une fois ---------- */
const TEINTES = { neige: ['#ffffff', '#d6e4ff'], glace: ['#f0fdff', '#8ed2f4'], or: ['#fffbe4', '#f6c85f'], rose: ['#fff4f7', '#f59ab8'], menthe: ['#f3fff9', '#7edcb0'] };
function sprite(spec, k, mode = 'papier') {
  const cv = toile(Math.ceil((R + 2 * PAD) * k), Math.ceil((2 * R + 2 * PAD) * k)), c = cv.getContext('2d');
  cv._k = k;
  c.setTransform(k, 0, 0, k, PAD * k, (R + PAD) * k);
  const n = spec.n, a = al(n), d = .45 / Math.sin(a / 2), b = pol(-d, a / 2);
  c.beginPath(); c.moveTo(b[0], b[1]);          // le coin, un rien élargi pour que les copies se recouvrent sans couture
  for (let i = 0; i <= 12; i++) { const p = pol(400, a * i / 12); c.lineTo(b[0] + p[0], b[1] + p[1]); }
  c.closePath(); c.clip();
  if (spec.reflet) { c.rotate(a / 2); c.scale(-1, 1); c.rotate(-a / 2); }   // le même flocon tourné d'un cran (pour la vérification)
  c.beginPath(); tracer(c, papier(n, spec.forme));
  if (mode === 'plat') c.fillStyle = '#fff';
  else if (mode === 'ombre') c.fillStyle = '#0a0f3c';
  else { const t = TEINTES[spec.teinte] || TEINTES.neige, g = c.createRadialGradient(0, 0, 8, 0, 0, R); g.addColorStop(0, t[0]); g.addColorStop(.55, t[0]); g.addColorStop(1, t[1]); c.fillStyle = g; }
  c.fill();
  if (mode === 'papier' || mode === 'plie') {     // les plis
    const e = pol(R, 0), f = pol(R, a);
    c.beginPath(); c.moveTo(e[0], e[1]); c.lineTo(0, 0); c.lineTo(f[0], f[1]);
    if (mode === 'plie') { c.setLineDash([3, 3]); c.lineWidth = 1.5; c.strokeStyle = 'rgba(29,35,64,.55)'; } else { c.lineWidth = 1.2; c.strokeStyle = 'rgba(50,70,160,.13)'; }
    c.globalCompositeOperation = 'source-atop'; c.stroke(); c.setLineDash([]);
  }
  c.globalCompositeOperation = 'destination-out'; c.fillStyle = c.strokeStyle = '#000'; c.lineJoin = c.lineCap = 'round';
  for (const cut of spec.cuts) remplirDecoupe(c, cut);
  return cv;
}
const poser = (c, s) => c.drawImage(s, -PAD, -(R + PAD), s.width / s._k, s.height / s._k);
function copie(c, n, j) { const a = al(n); if (j % 2 === 0) c.rotate(j * a); else { c.rotate((j + 1) * a); c.scale(-1, 1); } }
function flocon(c, s, n) { for (let j = 0; j < 2 * n; j++) { c.save(); copie(c, n, j); poser(c, s); c.restore(); } }
// Le flocon entier, avec son ombre, prêt à être recopié : px est le côté en pixels réels, le flocon en occupe 90 %.
function composer(spec, px, ombre = true) {
  px = Math.max(8, Math.round(px));
  const k = px * .9 / (2 * R), s = sprite(spec, k), nu = toile(px, px), c = nu.getContext('2d');
  c.setTransform(k, 0, 0, k, px / 2, px / 2); flocon(c, s, spec.n);
  if (!ombre) return nu;
  const cv = toile(px, px), d = cv.getContext('2d');
  d.shadowColor = 'rgba(3,6,36,.6)'; d.shadowBlur = px * .035; d.shadowOffsetY = px * .016; d.drawImage(nu, 0, 0);
  return cv;
}
// Ce qui diffère entre deux coins : un sprite corail, à recopier comme un flocon, et le nombre de pixels différents.
function ecart(a, b, k = 3) {
  const sa = sprite(a, k, 'plat'), sb = sprite(b, k, 'plat'), w = sa.width, h = sa.height;
  const da = sa.getContext('2d').getImageData(0, 0, w, h).data, db = sb.getContext('2d').getImageData(0, 0, w, h).data;
  const cv = toile(w, h), c = cv.getContext('2d'), im = c.createImageData(w, h), o = im.data;
  let nb = 0;
  for (let i = 3; i < da.length; i += 4) if ((da[i] > 127) !== (db[i] > 127)) { nb++; o[i - 3] = 255; o[i - 2] = 92; o[i - 1] = 120; o[i] = 255; }
  c.putImageData(im, 0, 0); cv._k = k;
  return { cv, nb };
}

function composerEcart(diff, n, px) {
  px = Math.max(8, Math.round(px)); const k = px * .9 / (2 * R), nu = toile(px, px), c = nu.getContext('2d'), cv = toile(px, px), d = cv.getContext('2d');
  c.setTransform(k, 0, 0, k, px / 2, px / 2); flocon(c, diff, n);
  d.shadowColor = '#ff5c78'; d.shadowBlur = px * .03; d.drawImage(nu, 0, 0); d.drawImage(nu, 0, 0);
  return cv;
}

/* ---------- Vues et dépliage ---------- */
function ajuster(cv) {
  const r = { width: cv.clientWidth, height: cv.clientHeight }, w = Math.max(1, Math.round(r.width * DPR)), h = Math.max(1, Math.round(r.height * DPR));   // la taille de mise en page, pas celle d'une animation CSS en cours
  if (cv.width !== w || cv.height !== h) { cv.width = w; cv.height = h; }
  const c = cv.getContext('2d'); c.setTransform(1, 0, 0, 1, 0, 0); c.clearRect(0, 0, w, h);
  return [c, r.width, r.height];
}
function vuePlie(n, w, h, m = .8) {
  const a = al(n), lw = n === 1 ? R : 2 * R * Math.sin(a / 2), lh = n === 1 ? 2 * R : R, s = Math.min(w * m / lw, h * m / lh);
  return n === 1 ? { x: w / 2 - R / 2 * s, y: h / 2, s, rot: 0 } : { x: w / 2, y: h / 2 + R / 2 * s, s, rot: -a / 2 };
}
const vueOuverte = (w, h, m = .86) => ({ x: w / 2, y: h / 2, s: Math.min(w, h) * m / (2 * R), rot: 0 });
const entre = (a, b, t) => ({ x: a.x + (b.x - a.x) * t, y: a.y + (b.y - a.y) * t, s: a.s + (b.s - a.s) * t, rot: a.rot + (b.rot - a.rot) * t });
function voir(c, v) { c.setTransform(DPR, 0, 0, DPR, 0, 0); c.translate(v.x, v.y); c.rotate(v.rot); c.scale(v.s, v.s); }
// Les étapes du dépliage : [pli d'ouverture, nombre de coins visibles ensuite]
const PAS = { 1: [[1, 2]], 2: [[1, 2], [2, 4]], 4: [[1, 2], [2, 4], [4, 8]], 6: [[1, 2], [2, 4], [4, 6], [6, 12]] };
function pile(c, S, force = 1) {       // l'épaisseur du papier plié
  for (const e of [2.6, 1.3]) { c.save(); c.globalAlpha = .34 * force; c.translate(e, e * .8); poser(c, S.ombre); c.restore(); }
}
function deplier(c, S, prog, v0, v1) {
  const pas = PAS[S.n], tot = pas.length; prog = borne(prog, 0, tot);
  voir(c, entre(v0, v1, calme ? (prog > 0 ? 1 : 0) : doux(borne(prog / Math.min(tot, 1.4), 0, 1))));
  let i = Math.min(tot - 1, Math.floor(prog)), f = prog >= tot ? 1 : prog - i;
  const m = i === 0 ? 1 : pas[i - 1][1], [k, vers] = pas[i], e = doux(f), co = Math.cos(Math.PI * e), phi = k * al(S.n);
  if (prog < 1) pile(c, S, 1 - prog);
  for (let j = 0; j < m; j++) { c.save(); c.globalAlpha = .3; c.translate(0, 2.4); copie(c, S.n, j); poser(c, S.ombre); c.restore(); }
  for (let j = 0; j < m; j++) { c.save(); copie(c, S.n, j); poser(c, S.spr); c.restore(); }
  for (let j = m; j < vers; j++) {
    c.save();
    if (calme) { c.globalAlpha = e; copie(c, S.n, j); poser(c, S.spr); }
    else {
      c.rotate(phi); c.scale(co, 1); c.rotate(-phi); copie(c, S.n, 2 * k - 1 - j); poser(c, S.spr);
      c.globalAlpha = .5 * (1 - Math.abs(co)) + (co > 0 ? .14 : 0); poser(c, S.ombre);
    }
    c.restore();
  }
}
function etincelles(c, t, rayon, nb, cx = 0, cy = 0) {
  if (calme) return;
  for (let i = 0; i < nb; i++) {
    const ph = (t / 1400 + i * .618) % 1, a = i * 2.399, r = rayon * (.78 + .4 * ((i * .37) % 1)), s = Math.sin(ph * Math.PI) * rayon * .07 * (1 + (i % 3) * .4);
    const x = cx + r * Math.cos(a), y = cy + r * Math.sin(a);
    c.fillStyle = i % 2 ? '#ffe9a6' : '#fff'; c.beginPath();
    c.moveTo(x, y - s); c.quadraticCurveTo(x, y, x + s, y); c.quadraticCurveTo(x, y, x, y + s); c.quadraticCurveTo(x, y, x - s, y); c.quadraticCurveTo(x, y, x, y - s); c.fill();
  }
}

/* ---------- Sons (Web Audio, fabriqués sur place) ---------- */
let AC = null, bruitBuf = null;
function audio() {
  if (!memo.son) return null;
  try { AC = AC || new (window.AudioContext || window.webkitAudioContext)(); if (AC.state === 'suspended') AC.resume(); } catch (e) { return null; }
  return AC;
}
function note(f, quand = 0, duree = .4, v = .14, type = 'sine') {
  const a = audio(); if (!a) return;
  const t = a.currentTime + quand, o = a.createOscillator(), g = a.createGain();
  o.type = type; o.frequency.setValueAtTime(f, t);
  g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(v, t + .012); g.gain.exponentialRampToValueAtTime(.0005, t + duree);
  o.connect(g).connect(a.destination); o.start(t); o.stop(t + duree + .05);
}
const cloche = (f, quand = 0, v = .13) => { note(f, quand, .9, v); note(f * 2.01, quand, .5, v * .35); note(f * 3.02, quand, .25, v * .15, 'triangle'); };
function souffle(quand, duree, f0, f1, v = .12) {
  const a = audio(); if (!a) return;
  if (!bruitBuf) { bruitBuf = a.createBuffer(1, a.sampleRate, a.sampleRate); const d = bruitBuf.getChannelData(0); for (let i = 0; i < d.length; i++) d[i] = Math.random() * 2 - 1; }
  const t = a.currentTime + quand, s = a.createBufferSource(), fl = a.createBiquadFilter(), g = a.createGain();
  s.buffer = bruitBuf; fl.type = 'bandpass'; fl.Q.value = 1.2; fl.frequency.setValueAtTime(f0, t); fl.frequency.exponentialRampToValueAtTime(f1, t + duree);
  g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(v, t + duree * .25); g.gain.exponentialRampToValueAtTime(.0005, t + duree);
  s.connect(fl).connect(g).connect(a.destination); s.start(t); s.stop(t + duree + .05);
}
const GAMME = [523.25, 587.33, 659.25, 783.99, 880, 1046.5, 1174.66, 1318.5];
const son = {
  clic() { note(740, 0, .07, .07, 'triangle'); },
  snip() { souffle(0, .06, 3500, 7000, .22); souffle(.07, .07, 2600, 6000, .2); },
  pop() { const a = audio(); if (!a) return; const t = a.currentTime, o = a.createOscillator(), g = a.createGain(); o.frequency.setValueAtTime(620, t); o.frequency.exponentialRampToValueAtTime(170, t + .12);
    g.gain.setValueAtTime(.2, t); g.gain.exponentialRampToValueAtTime(.0005, t + .16); o.connect(g).connect(a.destination); o.start(t); o.stop(t + .2); },
  pli(i) { souffle(0, .32, 500, 2400, .1); cloche(GAMME[borne(i, 0, 7)], .12, .09); },
  bravo() { [0, 2, 3, 5].forEach((g, i) => cloche(GAMME[g], i * .11, .13)); cloche(GAMME[7], .5, .1); },
  oups() { note(392, 0, .22, .1); note(329.6, .17, .34, .1); },
  garde() { [5, 6, 7].forEach((g, i) => cloche(GAMME[g], i * .09, .09)); souffle(.1, .7, 900, 5000, .05); },
};

/* ---------- La voix : à 4 ans on ne lit pas, tout ce qui compte est dit (à 7 ans, on lit) ---------- */
let consigne = '';
const taire = () => { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } };
function parler(texte) {
  if (!memo.son || age !== 4 || !texte || !window.speechSynthesis) return;
  try { taire(); const u = new SpeechSynthesisUtterance(texte); u.lang = 'fr-FR'; u.rate = .92; u.pitch = 1.08; speechSynthesis.speak(u); } catch (e) { /* pas de voix : les images suffisent */ }
}
function demander(texte) { consigne = age === 4 ? texte : ''; $('#btn-dire').hidden = !consigne || !window.speechSynthesis; parler(consigne); }   // la consigne de l'écran, que le bouton « bulle » répète
addEventListener('pagehide', taire);
document.addEventListener('visibilitychange', () => {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
  if (document.hidden) { taire(); if (AC && AC.state === 'running') AC.suspend(); } else if (AC && AC.state === 'suspended') AC.resume();
});

/* ---------- La neige : des points, et les flocons de l'enfant ---------- */
const neige = { cv: $('#neige'), points: [], gros: [], images: [], w: 0, h: 0, fixe: false };
const hasard = (a, b) => a + Math.random() * (b - a);
function taillerNeige() {
  const cv = neige.cv; neige.w = innerWidth; neige.h = innerHeight; cv.width = Math.round(neige.w * DPR); cv.height = Math.round(neige.h * DPR);
  neige.points = Array.from({ length: Math.round(borne(neige.w * neige.h / 14000, 30, 90)) }, () => ({ x: Math.random(), y: Math.random(), r: hasard(.8, 2.8), v: hasard(.018, .06), ph: hasard(0, TAU) }));
  semer(); neige.fixe = false;
}
function semer() {
  const nb = neige.images.length ? Math.min(16, 4 + neige.images.length * 2) : 0;
  neige.gros = Array.from({ length: nb }, (_, i) => ({ img: neige.images[i % neige.images.length], x: Math.random(), y: Math.random(), t: hasard(26, 62), v: hasard(.012, .03), rot: hasard(0, TAU), vr: hasard(-.4, .4), ph: hasard(0, TAU) }));
  neige.fixe = false;
}
const cielFait = new Map();     // un flocon déjà composé pour le ciel n'est pas recomposé à chaque réussite
function majCiel() {
  const specs = [...memo.fait[7].map(i => cibleDefi(i)), ...memo.fait[4].map(i => cibleMiroir(i)), ...memo.flocons];
  neige.images = specs.slice(-26).map(s => { const c = JSON.stringify(s); if (!cielFait.has(c)) cielFait.set(c, composer(s, 96, false)); return cielFait.get(c); }); semer();
}
function tomber(dt, t) {
  if (calme && neige.fixe) return;
  const c = neige.cv.getContext('2d'), { w, h } = neige;
  c.setTransform(DPR, 0, 0, DPR, 0, 0); c.clearRect(0, 0, w, h);
  c.fillStyle = '#fff';
  for (const p of neige.points) {
    if (!calme) { p.y += p.v * dt; if (p.y > 1.02) { p.y = -.02; p.x = Math.random(); } }
    c.globalAlpha = .35 + p.r * .2; c.beginPath(); c.arc(p.x * w + Math.sin(t / 1300 + p.ph) * 12, p.y * h, p.r, 0, TAU); c.fill();
  }
  for (const g of neige.gros) {
    if (!calme) { g.y += g.v * dt; g.rot += g.vr * dt; if (g.y > 1.1) { g.y = -.1; g.x = Math.random(); } }
    c.save(); c.globalAlpha = .9; c.translate(g.x * w + Math.sin(t / 1700 + g.ph) * 26, g.y * h); c.rotate(g.rot); c.drawImage(g.img, -g.t / 2, -g.t / 2, g.t, g.t); c.restore();
  }
  c.globalAlpha = 1; neige.fixe = true;
}

/* ---------- La fête ---------- */
const fete = { cv: $('#fete'), grains: [] };
function feter(x, y, nb = 46) {
  if (calme) return;
  const cv = fete.cv; if (cv.width !== Math.round(innerWidth * DPR)) { cv.width = Math.round(innerWidth * DPR); cv.height = Math.round(innerHeight * DPR); }
  const tons = ['#f6c85f', '#ffffff', '#d8443a', '#2f9e6e', '#bfe6ff'];
  for (let i = 0; i < nb; i++) { const a = hasard(0, TAU), v = hasard(120, 520); fete.grains.push({ x, y, vx: Math.cos(a) * v, vy: Math.sin(a) * v - 220, vie: 0, max: hasard(.9, 1.8), t: hasard(5, 12), c: tons[i % tons.length], r: hasard(0, TAU), vr: hasard(-6, 6) }); }
}
function animerFete(dt) {
  const cv = fete.cv; if (!fete.grains.length) { if (cv._plein) { cv.getContext('2d').clearRect(0, 0, cv.width, cv.height); cv._plein = false; } return; }
  const c = cv.getContext('2d'); c.setTransform(DPR, 0, 0, DPR, 0, 0); c.clearRect(0, 0, innerWidth, innerHeight); cv._plein = true;
  fete.grains = fete.grains.filter(g => (g.vie += dt) < g.max);
  for (const g of fete.grains) {
    g.vy += 620 * dt; g.vx *= .985; g.x += g.vx * dt; g.y += g.vy * dt; g.r += g.vr * dt;
    c.save(); c.translate(g.x, g.y); c.rotate(g.r); c.globalAlpha = borne((g.max - g.vie) * 2.5, 0, 1); c.strokeStyle = g.c; c.lineWidth = g.t * .28; c.lineCap = 'round';
    c.beginPath(); for (let k = 0; k < 3; k++) { const a = k * Math.PI / 3; c.moveTo(-Math.cos(a) * g.t, -Math.sin(a) * g.t); c.lineTo(Math.cos(a) * g.t, Math.sin(a) * g.t); } c.stroke(); c.restore();
  }
}
const centre = el => { const r = el.getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; };

/* ---------- Les défis ----------
 * 7 ans : la première option de chaque défi est la bonne ; `ordre` dit comment elles sont rangées à l'écran.
 * Une découpe se note [forme, f, r, taille] : f = 0 sur le premier pli, 1 sur le second, 0,5 au milieu ; r = distance au centre. */
const D = (k, f, r, s) => ({ k, f, r, s });
const DEFIS7 = [
  { n: 2, forme: 'disque', ordre: [1, 0, 2], options: [[D('rond', 0, 55, 17)], [D('rond', .5, 56, 15)], [D('rond', 0, 0, 24)]] },
  { n: 2, forme: 'disque', ordre: [0, 2, 1], options: [[D('rond', 0, 64, 13), D('losange', 1, 52, 13)], [D('rond', 0, 64, 13), D('losange', 0, 26, 10)], [D('rond', 0, 64, 13), D('losange', .5, 54, 13)]] },
  { n: 2, forme: 'fleur', ordre: [2, 1, 0], options: [[D('rond', 0, 0, 17), D('losange', 1, 36, 9)], [D('rond', 0, 0, 17), D('losange', 0, 60, 9)], [D('losange', 1, 36, 9), D('rond', 0, 60, 10)]] },
  { n: 4, forme: 'disque', ordre: [1, 2, 0], options: [[D('losange', 0, 58, 13)], [D('losange', .5, 62, 11)], [D('losange', 0, 28, 10)]] },
  { n: 4, forme: 'etoile', ordre: [2, 0, 3, 1], options: [[D('rond', 1, 30, 10)], [D('rond', 0, 30, 10)], [D('rond', .5, 40, 8)], [D('rond', 0, 64, 10)]] },
  { n: 4, forme: 'etoile', ordre: [0, 3, 1, 2], options: [
    [D('rond', 0, 0, 14), D('losange', 0, 62, 10), D('rond', 1, 32, 8)], [D('rond', 0, 0, 14), D('losange', 0, 62, 10), D('rond', 0, 33, 8)],
    [D('rond', 0, 0, 14), D('losange', 0, 62, 10), D('rond', .5, 42, 7)], [D('rond', 0, 0, 14), D('losange', 0, 38, 9), D('rond', 1, 32, 8)]] },
  { n: 4, forme: 'disque', ordre: [3, 1, 0, 2], options: [
    [D('losange', .5, 100, 13), D('carre', 0, 52, 10)], [D('losange', 0, 100, 13), D('carre', 0, 52, 10)],
    [D('losange', 1, 100, 13), D('carre', 0, 52, 10)], [D('losange', .5, 100, 13), D('carre', .5, 56, 9)]] },
  { n: 6, forme: 'etoile', ordre: [1, 0, 2, 3], options: [
    [D('rond', 0, 0, 13), D('losange', 0, 62, 9)], [D('rond', 0, 0, 13), D('losange', 1, 36, 8)],
    [D('losange', 0, 62, 9), D('rond', .5, 40, 6)], [D('rond', 0, 0, 13), D('losange', 0, 34, 8)]] },
  { n: 6, forme: 'disque', ordre: [2, 0, 3, 1], options: [
    [D('losange', 0, 100, 12), D('rond', 1, 62, 9), D('rond', 0, 0, 13)], [D('losange', 1, 100, 12), D('rond', 1, 62, 9), D('rond', 0, 0, 13)],
    [D('losange', 0, 100, 12), D('rond', .5, 66, 8), D('rond', 0, 0, 13)], [D('losange', 0, 100, 12), D('rond', 1, 32, 8), D('rond', 0, 0, 13)]] },
  { n: 6, forme: 'fleur', ordre: [3, 2, 0, 1], options: [
    [D('losange', 0, 70, 9), D('rond', 0, 41, 8), D('losange', 1, 38, 8), D('rond', 0, 0, 10)], [D('losange', 0, 70, 9), D('losange', 0, 41, 8), D('rond', 1, 38, 8), D('rond', 0, 0, 10)],
    [D('losange', 0, 70, 9), D('rond', 0, 41, 8), D('rond', 1, 38, 8), D('rond', 0, 0, 10)], [D('losange', 0, 58, 9), D('rond', 0, 29, 7), D('losange', 1, 38, 8), D('rond', 0, 0, 10)]] },
];
function specDefi(i, o) {
  const d = DEFIS7[i];
  return { n: d.n, forme: d.forme, teinte: 'neige', cuts: d.options[o].map(t => { const a = al(d.n) * t.f, p = pol(t.r, a); return { k: t.k, x: p[0], y: p[1], s: t.s, a }; }) };
}
const cibleDefi = i => specDefi(i, 0);
/* 4 ans : une décoration pliée en deux. `coupes` sont les trous de la moitié droite ; celui d'indice `manque` est à retrouver.
 * Chaque option remplace des propriétés du trou manquant ; la première ({}) est la bonne. */
const E = (k, x, y, s, a = 0) => ({ k, x, y, s, a });
const MIROIRS = [
  { forme: 'boule', teinte: 'rose', coupes: [E('rond', 48, 0, 22)], manque: 0, ordre: [1, 0], options: [{}, { k: 'etoile' }] },
  { forme: 'boule', teinte: 'glace', coupes: [E('coeur', 46, -26, 20), E('rond', 44, 42, 13)], manque: 0, ordre: [0, 1], options: [{}, { k: 'rond' }] },
  { forme: 'sapin', teinte: 'menthe', coupes: [E('rond', 25, 22, 11), E('rond', 16, -28, 7)], manque: 0, ordre: [2, 0, 1], options: [{}, { k: 'etoile' }, { k: 'carre' }] },
  { forme: 'boule', teinte: 'or', coupes: [E('rond', 50, -28, 24), E('rond', 42, 44, 11)], manque: 0, ordre: [1, 0], options: [{}, { s: 11 }] },
  { forme: 'coeur', teinte: 'rose', coupes: [E('etoile', 42, -18, 17)], manque: 0, ordre: [1, 2, 0], options: [{}, { s: 9 }, { s: 25 }] },
  { forme: 'boule', teinte: 'neige', coupes: [E('tri', 46, -32, 19), E('tri', 46, 38, 19, Math.PI)], manque: 0, ordre: [1, 0], options: [{}, { a: Math.PI }] },
  { forme: 'boule', teinte: 'glace', coupes: [E('lune', 46, 0, 26)], manque: 0, ordre: [0, 1], options: [{}, { fl: 1 }] },
  { forme: 'etoile', teinte: 'or', coupes: [E('goutte', 24, 2, 12, .7)], manque: 0, ordre: [2, 0, 1], options: [{}, { a: -.7 }, { a: 0 }] },
  { forme: 'sapin', teinte: 'menthe', coupes: [E('lune', 24, 24, 11), E('etoile', 15, -30, 7)], manque: 0, ordre: [1, 2, 0], options: [{}, { fl: 1 }, { k: 'rond' }] },
  { forme: 'boule', teinte: 'rose', coupes: [E('coeur', 50, -28, 20, .6), E('tri', 46, 40, 15, Math.PI / 2)], manque: 0, ordre: [3, 1, 0, 2], options: [{}, { a: -.6 }, { s: 11 }, { k: 'etoile', a: 0 }] },
];
// La moitié droite d'un miroir : o = undefined (le trou manque), ou le numéro de l'option posée.
function specMiroir(i, o) {
  const m = MIROIRS[i], cuts = m.coupes.filter((_, j) => j !== m.manque);
  if (o !== undefined) cuts.push({ ...m.coupes[m.manque], ...m.options[o] });
  return { n: 1, forme: m.forme, teinte: m.teinte, cuts };
}
const cibleMiroir = i => specMiroir(i, 0);

// Chaque défi a une seule bonne réponse : les mauvaises donnent un flocon nettement différent, même tourné d'un cran.
function verifier() {
  const SEUIL = 90, k = 2, lignes = [];
  const juge = (id, specs, ordre, tourne) => {
    const l = { id, ecarts: [], tournes: [], entreElles: Infinity, utiles: true };
    for (let j = 1; j < specs.length; j++) {
      l.ecarts.push(ecart(specs[0], specs[j], k).nb);
      if (tourne) l.tournes.push(ecart({ ...specs[0], reflet: true }, specs[j], k).nb);
      for (let m = j + 1; m < specs.length; m++) l.entreElles = Math.min(l.entreElles, ecart(specs[j], specs[m], k).nb);
    }
    for (const s of specs) s.cuts.forEach((_, q) => { if (ecart(s, { ...s, cuts: s.cuts.filter((_, z) => z !== q) }, k).nb < SEUIL) l.utiles = false; });
    const perm = ordre.length === specs.length && [...ordre].sort().every((v, q) => v === q);
    l.ok = perm && l.utiles && l.ecarts.every(v => v >= SEUIL) && l.tournes.every(v => v >= SEUIL) && (specs.length < 3 || l.entreElles >= SEUIL);
    lignes.push(l);
  };
  DEFIS7.forEach((d, i) => juge('7-' + (i + 1), d.options.map((_, o) => specDefi(i, o)), d.ordre, true));
  MIROIRS.forEach((m, i) => juge('4-' + (i + 1), m.options.map((_, o) => specMiroir(i, o)), m.ordre, false));
  return lignes;
}

/* ---------- Le paquet de Cartes des sciences ----------
 * Une série de dix défis terminée pose un paquet dans l'album de l'enfant, une seule fois par âge (la raison le garantit).
 * ../cartes/paquet.js fait ce travail ; s'il manque (jeu ouvert seul), la série se termine sans paquet. */
document.head.appendChild(document.createElement('script')).src = '../cartes/paquet.js';
const paquet = a => { try { return window.Paquet && memo.fait[a].length === 10 ? window.Paquet.donner(String(a), 'flocons-defis-' + a) || '' : ''; } catch (e) { return ''; } };
const melange = l => { const m = [...l]; for (let i = m.length - 1; i > 0; i--) { const j = Math.floor(Math.random() * (i + 1)); [m[i], m[j]] = [m[j], m[i]]; } return m; };

/* ---------- Écrans ---------- */
let age = 7, courant = null, change = 0;
const centreBarre = $('#barre-centre');
function points(i, liste) { return '<span class="points" aria-hidden="true">' + Array.from({ length: 10 }, (_, j) => `<i class="${j === i ? 'ici' : liste.includes(j) ? 'fait' : ''}"></i>`).join('') + '</span>'; }
function aller(nom, arg) {
  if (courant && courant.sortir) courant.sortir();
  for (const k in ecrans) $('#ecran-' + k).hidden = k !== nom;
  courant = ecrans[nom]; courant.nom = nom; courant.sale = true;
  $('#lien-jeux').hidden = nom !== 'accueil'; $('#btn-retour').hidden = nom === 'accueil';
  centreBarre.innerHTML = ''; taire(); demander('');
  for (const id of ['hub', 'atelier']) $('#ecran-' + id).classList.toggle('sans-texte', age === 4);
  courant.entrer && courant.entrer(arg);
  change = performance.now();
}
// Un double toucher ne doit pas agir sur l'écran qui vient d'arriver : le second toucher est ignoré.
addEventListener('click', e => { if (e.timeStamp - change < 400) { e.stopPropagation(); e.preventDefault(); } }, true);
$('#btn-retour').addEventListener('click', () => { son.clic(); aller(courant.nom === 'hub' ? 'accueil' : 'hub'); });
function majSon() { $('#ico-son').setAttribute('href', memo.son ? '#i-son' : '#i-muet'); $('#btn-son').setAttribute('aria-pressed', memo.son); $('#btn-son').setAttribute('aria-label', memo.son ? 'Couper le son' : 'Remettre le son'); }
$('#btn-son').addEventListener('click', () => { memo.son = !memo.son; noter(); majSon(); son.clic(); if (!memo.son) taire(); });
$('#btn-dire').addEventListener('click', () => parler(consigne));

/* Accueil : un flocon se déplie tout seul */
const HEROS = [[9, 'neige'], [7, 'glace'], [5, 'or'], [8, 'neige'], [6, 'rose']];
const Accueil = {
  entrer() { this.k = 0; this.t0 = 0; this.S = null; },
  preparer(px) {
    const [i, teinte] = HEROS[this.k % HEROS.length], spec = { ...cibleDefi(i), teinte }, k = Math.min(8, px * DPR / 170);
    this.S = { n: spec.n, spr: sprite(spec, k), ombre: sprite(spec, k, 'ombre'), plie: sprite(spec, k, 'plie'), compo: composer(spec, px * DPR), px };
  },
  dessiner(t) {
    const [c, w, h] = ajuster($('#heros')), cote = Math.min(w, h);
    if (!this.S || Math.abs(this.S.px - cote) > 2) this.preparer(cote);
    if (!this.t0) this.t0 = t;
    const S = this.S, tot = PAS[S.n].length, dt = (t - this.t0) / 1000, v1 = vueOuverte(w, h, .84), v0 = vuePlie(S.n, w, h, .62);
    const fin = 1.1 + tot * .8;
    if (calme || dt > fin) {
      const d = 2 * R * v1.s / .9, a = calme ? 0 : (dt - fin) * .12, ech = calme ? 1 : 1 + .05 * Math.sin(Math.min(1, (dt - fin) * 2) * Math.PI);
      c.setTransform(DPR, 0, 0, DPR, 0, 0); c.translate(w / 2, h / 2); c.rotate(a); c.scale(ech, ech);
      c.globalAlpha = calme ? 1 : borne((fin + 6.5 - dt) * 2, 0, 1); c.drawImage(S.compo, -d / 2, -d / 2, d, d); c.globalAlpha = 1;
      c.setTransform(DPR, 0, 0, DPR, w / 2, h / 2); etincelles(c, t, cote * .46, 9);
      if (!calme && dt > fin + 6.5) { this.k++; this.t0 = t; this.S = null; }
    } else if (dt < 1.1) { voir(c, v0); c.globalAlpha = borne(dt * 3, 0, 1); pile(c, S); poser(c, S.plie); c.globalAlpha = 1; }
    else deplier(c, S, (dt - 1.1) / .8, v0, v1);
  },
};
document.querySelectorAll('.age').forEach(b => b.addEventListener('click', () => { age = +b.dataset.age; son.clic(); aller('hub'); }));

/* L'atelier d'un âge */
const Hub = {
  entrer(fini) {
    centreBarre.textContent = age + ' ans';
    const liste = memo.fait[age], prochain = Array.from({ length: 10 }, (_, i) => i).find(i => !liste.includes(i));
    $('#hub-ico-use').setAttribute('href', age === 4 ? '#i-miroir' : '#i-etoile');
    $('#hub-titre').textContent = liste.length === 10 ? 'Tous les défis sont réussis\u00a0!' : 'Les défis';
    const ol = $('#chemin'); ol.innerHTML = '';
    for (let i = 0; i < 10; i++) {
      const li = document.createElement('li'), b = document.createElement('button'); b.type = 'button'; li.style.display = 'contents';
      b.className = 'boule' + (liste.includes(i) ? ' fait' : i === prochain ? ' prochain' : prochain !== undefined && i > prochain ? ' plus-tard' : '');
      b.textContent = i + 1; b.setAttribute('aria-label', `Défi ${i + 1}` + (liste.includes(i) ? ', réussi' : ''));
      if (liste.includes(i)) { const cv = document.createElement('canvas'); cv.dataset.i = i; b.append(cv); }
      b.addEventListener('click', () => { son.clic(); aller(age === 4 ? 'miroir' : 'defi', i); });
      li.append(b); ol.append(li);
    }
    $('#hub-nb').textContent = memo.flocons.length;
    const adresse = paquet(age), lien = $('#hub-paquet');          // un paquet attend aussi l'enfant qui avait tout fini avant
    lien.hidden = !adresse; if (adresse) lien.href = adresse;
    this.statique();
    demander(adresse ? 'Bravo\u00a0! Tu as tout réussi. Un paquet de cartes t’attend\u00a0!' : 'Touche une boule pour jouer, ou le grand papier pour découper un flocon.');
    if (fini || adresse) setTimeout(() => { son.bravo(); feter(innerWidth / 2, innerHeight * .4, 90); if (adresse) setTimeout(() => son.garde(), 700); }, 350);
  },
  statique() {
    document.querySelectorAll('#chemin canvas').forEach(cv => {
      const [c, w] = ajuster(cv), i = +cv.dataset.i;
      c.drawImage(composer(age === 4 ? cibleMiroir(i) : cibleDefi(i), w * DPR), 0, 0);
    });
    // la carte de l'atelier : un papier plié, une flèche, le flocon
    const [c, w, h] = ajuster($('#hub-pliage')), spec = { ...cibleDefi(age === 4 ? 5 : 9), teinte: 'glace' }, F = Math.min(w * .66, h * .6), u = F * .45;
    const k = u * DPR / 100, S = { ombre: sprite(spec, k, 'ombre') }, v = vuePlie(spec.n, u, u, .9), fx = w * .54, fy = h * .63;
    v.x += w * .08; v.y += h * .03; voir(c, v); pile(c, S); poser(c, sprite(spec, k, 'plie'));
    c.setTransform(DPR, 0, 0, DPR, 0, 0);
    c.drawImage(composer(spec, F * DPR), fx - F / 2, fy - F / 2, F, F);
    c.strokeStyle = '#d8443a'; c.lineWidth = Math.max(4, F * .028); c.lineCap = c.lineJoin = 'round'; c.beginPath();
    const ax = w * .08 + u * .95, ay = h * .03 + u * .5, bx = fx + F * .1, by = fy - F * .47;
    c.moveTo(ax, ay); c.quadraticCurveTo(bx, ay, bx, by); c.moveTo(bx - F * .06, by - F * .05); c.lineTo(bx, by); c.lineTo(bx + F * .055, by - F * .055); c.stroke();
    const [g, gw] = ajuster($('#hub-galerie-ico')); g.drawImage(composer({ ...cibleDefi(7), teinte: 'glace' }, gw * DPR, false), 0, 0);
  },
};
$('#hub-atelier').addEventListener('click', () => { son.clic(); aller('atelier'); });

/* Les défis des 7 ans */
function dessinerPliage(cv, spec) {
  const [c, w, h] = ajuster(cv), v = vuePlie(spec.n, w, h, .9), k = Math.min(8, v.s * DPR);
  voir(c, v); pile(c, { ombre: sprite(spec, k, 'ombre') }); poser(c, sprite(spec, k, 'plie'));
}
const Defi = {
  entrer(i) {
    const d = DEFIS7[i]; this.i = i; this.n = d.n; this.specs = d.options.map((_, o) => specDefi(i, o));
    this.essayes = new Set(); this.etat = 'choix'; this.axes = false; this.compo = null; this.S = null; this.diff = null;
    centreBarre.innerHTML = `<span>Défi ${i + 1}</span>` + points(i, memo.fait[7]);
    $('#defi-axes-nb').textContent = d.n + ' axes'; $('#defi-axes').setAttribute('aria-pressed', 'false');
    const zone = $('#defi-choix'); zone.innerHTML = ''; 
    this.nouveau = false;
    (memo.fait[7].includes(i) ? melange(d.ordre) : d.ordre).forEach((o, rang) => {
      const b = document.createElement('button'); b.type = 'button'; b.className = 'pliage'; b.dataset.o = o;
      b.setAttribute('aria-label', `Pliage ${rang + 1}`); b.append(document.createElement('canvas'));
      b.addEventListener('click', () => this.choisir(o)); zone.append(b);
    });
    this.montrerChoix(); this.statique();
  },
  montrerChoix() {
    this.etat = 'choix'; this.diff = this.diffCompo = null; this.sale = true;
    $('#defi-choix').hidden = false; $('#defi-scene').hidden = true; $('#defi-encore').hidden = true; $('#defi-suivant').hidden = true;
    $('#defi-question').textContent = 'Quel pliage donne ce flocon\u00a0?';
    const msg = $('#defi-msg'); msg.className = ''; msg.textContent = this.essayes.size ? 'Choisis un autre pliage.' : '';
    document.querySelectorAll('#defi-choix .pliage').forEach(b => { b.disabled = this.essayes.has(+b.dataset.o); });
  },
  statique() { if (this.etat === 'choix') document.querySelectorAll('#defi-choix .pliage').forEach(b => dessinerPliage(b.firstChild, this.specs[+b.dataset.o])); this.compo = null; this.S = null; this.sale = true; },
  choisir(o) {
    if (this.etat !== 'choix') return;
    son.clic(); this.o = o; this.etat = 'anim'; this.t0 = 0; this.pas = -1; this.S = null; this.compoChoix = null;
    $('#defi-choix').hidden = true; $('#defi-scene').hidden = false; $('#defi-msg').textContent = '';
    $('#defi-question').textContent = 'Ton pliage se déplie…';
  },
  verdict() {
    const e = ecart(this.specs[0], this.specs[this.o]), msg = $('#defi-msg');
    if (e.nb === 0) {
      this.etat = 'bravo'; son.bravo(); feter(...centre($('#defi-scene')));
      if (!memo.fait[7].includes(this.i)) { memo.fait[7].push(this.i); this.nouveau = true; noter(); majCiel(); }
      centreBarre.innerHTML = `<span>Défi ${this.i + 1}</span>` + points(this.i, memo.fait[7]);
      $('#defi-question').textContent = 'Les deux flocons sont pareils\u00a0!';
      msg.className = 'bravo'; msg.textContent = 'Bravo\u00a0!';
      const b = $('#defi-suivant'); b.hidden = false; b.firstChild.textContent = this.i === 9 || (this.nouveau && memo.fait[7].length === 10) ? 'Terminer' : 'Défi suivant'; b.focus({ preventScroll: true });
    } else {
      this.etat = 'diff'; this.diff = e.cv; this.essayes.add(this.o); son.oups();
      $('#defi-question').textContent = 'Presque\u00a0! Ce n\u2019est pas tout à fait le même.';
      msg.className = ''; msg.textContent = 'Regarde ce qui clignote\u00a0: c\u2019est là que les deux flocons sont différents.';
      $('#defi-encore').hidden = false; $('#defi-encore').focus({ preventScroll: true });
    }
  },
  dessiner(t) {
    const vivant = this.etat === 'anim' || this.etat === 'diff' || this.etat === 'bravo';
    if (!vivant && !this.sale) return; this.sale = false;
    const pouls = calme ? .9 : .55 + .45 * Math.sin(t / 190);
    // le modèle
    { const [c, w, h] = ajuster($('#defi-modele')), v = vueOuverte(w, h, .88), d = 2 * R * v.s / .9;
      if (!this.compo || Math.abs(this.compo.width - d * DPR) > 2) this.compo = composer(this.specs[0], d * DPR);
      c.setTransform(DPR, 0, 0, DPR, 0, 0); c.drawImage(this.compo, w / 2 - d / 2, h / 2 - d / 2, d, d);
      if (this.etat === 'diff') { if (!this.diffCompo) this.diffCompo = composerEcart(this.diff, this.n, d * DPR); c.globalAlpha = pouls; c.drawImage(this.diffCompo, w / 2 - d / 2, h / 2 - d / 2, d, d); c.globalAlpha = 1; }
      voir(c, v);
      if (this.axes) this.tracerAxes(c);
    }
    if (this.etat === 'choix') return;
    const [c, w, h] = ajuster($('#defi-scene')), v1 = vueOuverte(w, h, .88), v0 = vuePlie(this.n, w, h, .6), spec = this.specs[this.o];
    if (!this.S) { const k = Math.min(8, v0.s * DPR * .8); this.S = { n: this.n, spr: sprite(spec, k), ombre: sprite(spec, k, 'ombre') }; }
    if (this.etat === 'anim') {
      if (!this.t0) this.t0 = t;
      const tot = PAS[this.n].length, prog = ((t - this.t0) / 1000 - .55) / .78, pas = Math.floor(prog);
      if (pas > this.pas && pas < tot && prog >= 0) { this.pas = pas; son.pli(pas * 2); }
      deplier(c, this.S, prog, v0, v1);
      if (prog >= tot + .25) this.verdict();
      return;
    }
    const d = 2 * R * v1.s / .9;
    if (!this.compoChoix || Math.abs(this.compoChoix.width - d * DPR) > 2) this.compoChoix = composer(spec, d * DPR);
    c.setTransform(DPR, 0, 0, DPR, 0, 0); c.drawImage(this.compoChoix, w / 2 - d / 2, h / 2 - d / 2, d, d);
    if (this.etat === 'diff') { c.globalAlpha = pouls; c.drawImage(this.diffCompo, w / 2 - d / 2, h / 2 - d / 2, d, d); c.globalAlpha = 1; }
    voir(c, v1);
    if (this.axes) this.tracerAxes(c);
    if (this.etat === 'bravo') etincelles(c, t, R * 1.02, 10);
  },
  tracerAxes(c) {
    c.save(); c.strokeStyle = '#f6c85f'; c.lineWidth = 1.6; c.setLineDash([5, 4]); c.lineCap = 'round';
    for (let j = 0; j < this.n; j++) { const p = pol(R * 1.1, j * al(this.n)); c.beginPath(); c.moveTo(p[0], p[1]); c.lineTo(-p[0], -p[1]); c.stroke(); }
    c.restore();
  },
};
$('#defi-axes').addEventListener('click', e => { Defi.axes = !Defi.axes; e.currentTarget.setAttribute('aria-pressed', Defi.axes); Defi.sale = true; son.clic(); });
$('#defi-encore').addEventListener('click', () => { son.clic(); Defi.montrerChoix(); Defi.statique(); });
$('#defi-suivant').addEventListener('click', () => { son.clic(); const tout = memo.fait[7].length === 10; if (Defi.i === 9 || (Defi.nouveau && tout)) aller('hub', tout && Defi.nouveau); else aller('defi', Defi.i + 1); });

/* Les miroirs des 4 ans */
const HAUT = { boule: -100, sapin: -95, etoile: -100, coeur: -51 }, BAS = { boule: 100, sapin: 72, etoile: 46, coeur: 80 };
const Miroir = {
  entrer(i) {
    const m = MIROIRS[i]; this.i = i; this.m = m; this.trou = m.coupes[m.manque]; this.etat = 'choix'; this.o = undefined; this.essayes = new Set(); this.k = 0; this.pose = false; this.juste = null; this.t0 = 0;
    centreBarre.innerHTML = points(i, memo.fait[4]);
    const zone = $('#miroir-choix'); zone.innerHTML = '';
    zone.style.setProperty('--col', m.options.length > 3 ? 2 : 1); zone.style.setProperty('--nb', m.options.length); zone.style.setProperty('--cote', ['', '', 'min(200px, 30vh)', 'min(170px, 21vh)', 'min(150px, 26vh)'][m.options.length]);
    this.nouveau = false;
    (memo.fait[4].includes(i) ? melange(m.ordre) : m.ordre).forEach((o, rang) => {
      const b = document.createElement('button'); b.type = 'button'; b.className = 'piece'; b.dataset.o = o; b.setAttribute('aria-label', `Morceau ${rang + 1}`);
      b.append(document.createElement('canvas')); b.addEventListener('click', () => this.choisir(o, b)); zone.append(b);
    });
    $('#miroir-suivant').hidden = true; $('.miroir').classList.remove('attend');
    this.statique(); demander('Il manque un trou de ce côté. Touche le morceau qui va faire pareil des deux côtés.');
  },
  statique() {
    document.querySelectorAll('#miroir-choix .piece').forEach(b => {
      const [c, w, h] = ajuster(b.firstChild), d = { ...this.trou, ...this.m.options[+b.dataset.o], x: 0, y: 0 };
      c.setTransform(DPR, 0, 0, DPR, w / 2, h / 2); c.scale(w / 78, w / 78); c.fillStyle = '#1b2366'; c.beginPath(); tracer(c, ptsDecoupe(d)); c.fill();
    });
    this.k = 0; this.sale = true;
  },
  sprites(k) {
    const sp = o => { const s = specMiroir(this.i, o); return { spr: sprite(s, k), ombre: sprite(s, k, 'ombre') }; };
    this.k = k; this.G = sp(0); this.D = sp(this.pose ? this.o : undefined);
  },
  choisir(o, b) {
    if (this.etat !== 'choix') return;
    son.clic(); this.o = o; this.bouton = b; this.etat = 'pose'; this.t0 = 0; b.classList.add('choisie'); $('.miroir').classList.add('attend');
    this.juste = ecart(specMiroir(this.i, 0), specMiroir(this.i, o)); this.pose = false;
  },
  phase(etat, t) { this.etat = etat; this.t0 = t; this.annonce = false; },
  annoncer(bon) { this.annonce = true; bon ? son.bravo() : son.oups(); parler(bon ? 'Bravo\u00a0! C’est pareil des deux côtés. Touche le gros bouton jaune pour continuer.' : 'Regarde ce qui clignote\u00a0: ce n’est pas pareil. Essaie un autre morceau.'); },
  dessiner(t) {
    const [c, w, h] = ajuster($('#miroir-scene')), v = vueOuverte(w, h * .9, .9); v.y = h * .54;
    const k = Math.min(8, v.s * DPR);
    if (Math.abs(k - this.k) > .05) this.sprites(k);
    if (!this.t0) this.t0 = t;
    const dt = (t - this.t0) / 1000, bon = this.juste && this.juste.nb === 0;
    let pli = -1, halo = this.etat === 'choix', montreDiff = false, lueur = 0;
    if (this.etat === 'pose') {
      halo = true;
      if (dt >= .45 || calme) { this.pose = true; this.sprites(k); son.pop(); this.phase(calme ? 'tenu' : 'plie', t); if (!calme) setTimeout(() => son.pli(2), 250); }
    } else if (this.etat === 'plie') { const q = borne((dt - .3) / .75, 0, 1); pli = -Math.cos(Math.PI * doux(q)); if (q >= 1) { this.phase('tenu', t); this.annoncer(bon); } }
    else if (this.etat === 'tenu') { pli = calme ? -1 : 1; montreDiff = !bon; lueur = bon ? 1 : 0; if (calme && !this.annonce) this.annoncer(bon); if (dt > (bon ? 1 : 2.3)) this.phase('deplie', t); }
    else if (this.etat === 'deplie') {
      const q = calme ? 1 : borne(dt / .65, 0, 1); pli = Math.cos(Math.PI * doux(q));
      if (q >= 1) {
        if (bon) {
          this.phase('bravo', t); feter(...centre($('#miroir-scene')));
          if (!memo.fait[4].includes(this.i)) { memo.fait[4].push(this.i); this.nouveau = true; noter(); majCiel(); }
          centreBarre.innerHTML = points(this.i, memo.fait[4]); $('#miroir-suivant').hidden = false; $('#miroir-suivant').focus({ preventScroll: true });
        } else {
          this.essayes.add(this.o); this.bouton.disabled = true; this.bouton.classList.remove('choisie'); this.o = undefined; this.pose = false; this.sprites(k);
          this.phase('choix', t); $('.miroir').classList.remove('attend');
        }
      }
    }
    const balance = this.etat === 'bravo' && !calme ? Math.sin(dt * 2.2) * .07 * Math.exp(-dt * .25) : 0;
    voir(c, v); c.translate(0, HAUT[this.m.forme] - 60); c.rotate(balance); c.translate(0, -HAUT[this.m.forme] + 60);
    const haut = HAUT[this.m.forme], bas = BAS[this.m.forme];
    c.strokeStyle = '#d8443a'; c.lineWidth = 2.4; c.beginPath(); c.moveTo(0, haut + 4); c.lineTo(0, haut - 60); c.stroke();        // le ruban
    c.strokeStyle = '#f6c85f'; c.lineWidth = 3; c.beginPath(); c.arc(0, haut + 2, 6, 0, TAU); c.stroke();
    for (const [S, sx] of [[this.D, 1], [this.G, pli]]) {
      c.save(); c.globalAlpha = .28; c.translate(0, 3); c.scale(sx, 1); poser(c, S.ombre); c.restore();
    }
    c.save(); poser(c, this.D.spr); c.restore();
    c.save(); c.scale(pli, 1); poser(c, this.G.spr); c.globalAlpha = .45 * (1 - Math.abs(pli)) + (pli > 0 ? .1 : 0); poser(c, this.G.ombre); c.restore();
    c.strokeStyle = 'rgba(216,68,58,.85)'; c.lineWidth = 1.5; c.setLineDash([4, 4]); c.beginPath(); c.moveTo(0, haut + 12); c.lineTo(0, bas - 3); c.stroke(); c.setLineDash([]);   // le pli
    const tr = this.trou, pouls = calme ? .9 : .6 + .4 * Math.sin(t / 260);
    if (halo && !this.pose) {             // là où il manque un trou, et son jumeau de l'autre côté
      const r = tr.s * 1.55;
      c.lineWidth = 2.6; c.setLineDash([5, 5]); c.lineDashOffset = calme ? 0 : -t / 60;
      c.strokeStyle = `rgba(216,68,58,${pouls})`; c.beginPath(); c.arc(tr.x, tr.y, r * (1 + (calme ? 0 : .06 * Math.sin(t / 260))), 0, TAU); c.stroke();
      c.strokeStyle = `rgba(246,200,95,${.5 + pouls * .4})`; c.beginPath(); c.arc(-tr.x, tr.y, r, 0, TAU); c.stroke(); c.setLineDash([]);
      if (this.etat === 'pose') {         // le morceau choisi vient se poser
        const q = borne(dt / .45, 0, 1), d = { ...tr, ...this.m.options[this.o], x: 0, y: 0 };
        c.save(); c.translate(tr.x, tr.y); c.scale(1 + (1 - q) * 1.3, 1 + (1 - q) * 1.3); c.globalAlpha = q; c.fillStyle = '#1b2366'; c.beginPath(); tracer(c, ptsDecoupe(d)); c.fill(); c.restore();
      }
    }
    if (montreDiff) { c.save(); c.globalAlpha = calme ? .85 : .5 + .45 * Math.sin(t / 170); poser(c, this.juste.cv); c.restore(); }
    if (lueur && !calme) { c.save(); c.globalAlpha = .5 * Math.sin(Math.min(1, dt) * Math.PI); c.strokeStyle = '#f6c85f'; c.lineWidth = 5; c.beginPath(); c.arc(tr.x, tr.y, tr.s * 1.7 + dt * 26, 0, TAU); c.stroke(); c.restore(); }
    if (this.etat === 'bravo') etincelles(c, t, R * 1.02, 11);
  },
};
$('#miroir-suivant').addEventListener('click', () => { son.clic(); const tout = memo.fait[4].length === 10; if (Miroir.i === 9 || (Miroir.nouveau && tout)) aller('hub', tout && Miroir.nouveau); else aller('miroir', Miroir.i + 1); });

/* L'atelier libre */
const TAILLE = { 1: 17, 2: 15, 4: 12, 6: 9 };
const At = {
  n: 4, teinte: 'neige', cuts: [], outil: 'ciseaux', etat: 'plie', trait: null, apercu: null, chutes: [], k: 0, vue: null,
  spec() { return { n: this.n, forme: 'disque', teinte: this.teinte, cuts: this.cuts }; },
  entrer() {
    centreBarre.textContent = age === 4 ? '' : 'Atelier libre';
    if (this.pourAge !== age) { this.pourAge = age; this.n = age === 4 ? 4 : 6; this.cuts = []; this.outil = 'ciseaux'; }
    const outils = age === 4 ? ['ciseaux', 'rond', 'etoile', 'coeur', 'losange'] : ['ciseaux', 'rond', 'etoile', 'coeur', 'losange', 'tri', 'goutte'];
    const noms = { ciseaux: 'Ciseaux', rond: 'Rond', etoile: 'Étoile', coeur: 'Cœur', losange: 'Losange', tri: 'Triangle', goutte: 'Goutte' };
    $('#outils').innerHTML = outils.map(o => `<button type="button" class="outil o-${o}" data-o="${o}" aria-label="${noms[o]}" aria-pressed="${o === this.outil}">` +
      (o === 'ciseaux' ? '<svg><use href="#i-ciseaux"/></svg>' : `<svg viewBox="-1.7 -1.7 3.4 3.4"><path fill="currentColor" d="M${FORMES[o].map(p => p[0].toFixed(2) + ' ' + p[1].toFixed(2)).join('L')}z"/></svg>`) + '</button>').join('');
    $('#axes').innerHTML = [1, 2, 4, 6].map(n => { const a = al(n), p = pol(15, a), lignes = Array.from({ length: n }, (_, j) => { const q = pol(17, j * a); return `<path d="M${q[0].toFixed(1)} ${q[1].toFixed(1)}L${(-q[0]).toFixed(1)} ${(-q[1]).toFixed(1)}"/>`; }).join('');
      return `<button type="button" class="pli" data-n="${n}" aria-label="${n === 1 ? 'Un pli : papier plié en deux' : n + ' axes de symétrie'}" aria-pressed="${n === this.n}"><svg viewBox="-27 -20 54 40"><circle r="15" fill="none" stroke="currentColor" stroke-opacity=".35" stroke-width="1.4"/>` +
        `<path d="M0 0V-15A15 15 0 0 1 ${p[0].toFixed(2)} ${p[1].toFixed(2)}z" fill="#f6c85f" stroke="currentColor" stroke-width="1.2" stroke-linejoin="round"/><g stroke="currentColor" stroke-width="1.1" stroke-dasharray="2 2" stroke-opacity=".8">${lignes}</g></svg></button>`; }).join('');
    $('#teintes').innerHTML = Object.keys(TEINTES).map(k => `<button type="button" class="teinte" data-t="${k}" aria-label="Papier ${k}" aria-pressed="${k === this.teinte}" style="background:radial-gradient(circle at 35% 30%, ${TEINTES[k][0]}, ${TEINTES[k][1]})"></button>`).join('');
    this.etat = 'plie'; this.panneaux(); this.refaire();
    demander('Touche le papier pour faire des trous. Puis touche le gros bouton jaune pour le déplier.');
  },
  panneaux() { $('#at-plie').hidden = this.etat !== 'plie'; $('#at-ouvert').hidden = this.etat !== 'ouvert'; $('#at-annuler').disabled = !this.cuts.length; $('#at-deplier').classList.toggle('calme', !this.cuts.length); },
  refaire() { this.k = 0; this.masque = null; this.S = null; this.compo = null; this.sale = true; },
  preparer(k) { const s = this.spec(); this.k = k; this.plie = sprite(s, k, 'plie'); this.ombre = sprite(s, k, 'ombre'); },
  lireMasque(cuts = this.cuts) { const m = sprite({ ...this.spec(), cuts }, 2, 'plat'); return { d: m.getContext('2d').getImageData(0, 0, m.width, m.height).data, w: m.width, h: m.height }; },
  aire(m) { let nb = 0; for (let i = 3; i < m.d.length; i += 4) if (m.d[i] > 127) nb++; return nb; },
  dedans(p) { const m = this.masque || (this.masque = this.lireMasque()), x = Math.round((p[0] + PAD) * 2), y = Math.round((p[1] + R + PAD) * 2); return x >= 0 && y >= 0 && x < m.w && y < m.h && m.d[(y * m.w + x) * 4 + 3] > 127; },
  point(e) { const r = $('#atelier-scene').getBoundingClientRect(), v = this.vue, dx = (e.clientX - r.left - v.x) / v.s, dy = (e.clientY - r.top - v.y) / v.s, c = Math.cos(v.rot), s = Math.sin(v.rot); return [dx * c + dy * s, -dx * s + dy * c]; },
  couper(cut) {
    const avant = this.aire(this.masque || (this.masque = this.lireMasque())), reste = this.lireMasque([...this.cuts, cut]), apres = this.aire(reste);
    if (avant - apres < 6) return false;                                     // à côté du papier
    if (!this.entier || this.entier.n !== this.n) this.entier = { n: this.n, aire: this.aire(this.lireMasque([])) };   // le papier sans découpe : calculé une fois par pliage
    if (apres < this.entier.aire * .08) { son.oups(); return false; }   // il ne resterait plus rien
    if (!calme && this.plie) {                                               // la chute de papier
      const s = toile(this.plie.width, this.plie.height), c = s.getContext('2d'); s._k = this.k;
      c.setTransform(this.k, 0, 0, this.k, PAD * this.k, (R + PAD) * this.k); c.fillStyle = c.strokeStyle = '#fff'; c.lineJoin = c.lineCap = 'round'; remplirDecoupe(c, cut);
      c.setTransform(1, 0, 0, 1, 0, 0); c.globalCompositeOperation = 'source-in'; c.drawImage(this.plie, 0, 0);
      this.chutes.push({ s, t0: performance.now(), vr: hasard(-.5, .5), vx: hasard(-12, 12) });
    }
    this.cuts.push(cut); this.dejaCoupe = true; this.refaire(); this.masque = reste; this.panneaux(); return true;   // le masque déjà lu sert à la découpe suivante
  },
  finTrait(pts) {
    let long = 0; for (let i = 1; i < pts.length; i++) long += Math.hypot(pts[i][0] - pts[i - 1][0], pts[i][1] - pts[i - 1][1]);
    const arr = v => Math.round(v * 10) / 10;
    if (long < 7) { const p = pts[0]; if (this.couper({ k: 'losange', x: arr(p[0]), y: arr(p[1]), s: TAILLE[this.n] * .8, a: arr(this.n === 1 ? 0 : Math.atan2(p[0], -p[1])) })) son.snip(); return; }
    const plat = q => q.flatMap(p => [arr(p[0]), arr(p[1])]), a = pts[0], b = pts[pts.length - 1];
    let cut = { p: plat(pts), w: 3.5 };
    if (!this.dedans(a) && !this.dedans(b)) {       // d'un bord à l'autre : le plus petit des deux morceaux tombe
      const ce = this.n === 1 ? [45, 0] : pol(55, al(this.n) / 2), ang = p => Math.atan2(p[1] - ce[1], p[0] - ce[0]), base = this.masque || (this.masque = this.lireMasque());
      let mieux = null;
      for (const sens of [1, -1]) {
        let d = ang(a) - ang(b); if (sens > 0) while (d < 0) d += TAU; else while (d > 0) d -= TAU;
        const tour = pts.slice(); for (let i = 0; i <= 18; i++) { const an = ang(b) + d * i / 18; tour.push([ce[0] + 420 * Math.cos(an), ce[1] + 420 * Math.sin(an)]); }
        const essai = { p: plat(tour), w: 0 }, reste = this.aire(this.lireMasque([...this.cuts, essai]));
        if (!mieux || reste > mieux.reste) mieux = { reste, essai };
      }
      if (this.aire(base) - mieux.reste > 6) cut = mieux.essai;
    }
    if (this.couper(cut)) son.snip();
  },
  deplier() {
    if (this.etat !== 'plie') return;
    son.clic(); this.etat = 'anim'; this.sens = 1; this.t0 = 0; this.pas = -1; this.chutes = []; this.trait = this.apercu = null; this.panneaux();
  },
  dessiner(t) {
    const cv = $('#atelier-scene'), montre = this.etat === 'plie' && !this.cuts.length && !this.dejaCoupe && !this.trait && !this.apercu,
      anime = this.etat === 'anim' || this.etat === 'ouvert' || this.etat === 'envol' || this.chutes.length || this.trait || this.apercu || (montre && !calme);
    if (!anime && !this.sale) return; this.sale = false;
    const [c, w, h] = ajuster(cv), v0 = vuePlie(this.n, w, h, .8), v1 = vueOuverte(w, h, .86), k = Math.min(8, v0.s * DPR);
    this.vue = v0;
    c.setTransform(DPR, 0, 0, DPR, 0, 0);
    const g = c.createRadialGradient(w / 2, h / 2, 10, w / 2, h / 2, Math.min(w, h) * .6); g.addColorStop(0, 'rgba(150,180,255,.20)'); g.addColorStop(1, 'rgba(150,180,255,0)'); c.fillStyle = g; c.fillRect(0, 0, w, h);
    if (this.etat === 'envol') return;
    if (this.etat === 'plie') {
      if (Math.abs(k - this.k) > .05) this.preparer(k);
      voir(c, v0); pile(c, this); poser(c, this.plie);
      const maintenant = performance.now(); this.chutes = this.chutes.filter(ch => maintenant - ch.t0 < 900);
      for (const ch of this.chutes) { const q = (maintenant - ch.t0) / 900; c.save(); c.globalAlpha = 1 - q; c.translate(ch.vx * q, 90 * q * q); c.rotate(ch.vr * q); poser(c, ch.s); c.restore(); }
      if (this.trait && this.trait.length > 1) {
        c.lineJoin = c.lineCap = 'round'; c.beginPath(); c.moveTo(...this.trait[0]); for (const p of this.trait) c.lineTo(...p);
        c.strokeStyle = 'rgba(9,12,40,.55)'; c.lineWidth = 3.4; c.stroke(); c.strokeStyle = '#d8443a'; c.lineWidth = 1.7; c.setLineDash([4, 3]); c.stroke(); c.setLineDash([]);
        const p = this.trait[this.trait.length - 1]; c.fillStyle = '#d8443a'; c.beginPath(); c.arc(p[0], p[1], 3, 0, TAU); c.fill();
      }
      if (montre) {                        // rien n'est encore découpé : « touche ici »
        const p = this.n === 1 ? [45, 0] : pol(56, al(this.n) / 2), q = calme ? .5 : (t / 1400) % 1, r = TAILLE[this.n] * .75;
        c.lineWidth = 2.2; c.strokeStyle = `rgba(216,68,58,${calme ? .9 : 1 - q})`; c.beginPath(); c.arc(p[0], p[1], r * (.7 + q * 1.3), 0, TAU); c.stroke();
        c.fillStyle = 'rgba(216,68,58,.85)'; c.beginPath(); c.arc(p[0], p[1], r * .5, 0, TAU); c.fill();
      }
      if (this.apercu) { c.beginPath(); tracer(c, ptsDecoupe(this.apercu)); c.fillStyle = 'rgba(216,68,58,.35)'; c.fill(); c.strokeStyle = '#d8443a'; c.lineWidth = 1.4; c.setLineDash([3, 3]); c.stroke(); c.setLineDash([]); }
      return;
    }
    if (!this.S) { const s = this.spec(); this.S = { n: this.n, spr: sprite(s, k), ombre: this.ombre || sprite(s, k, 'ombre') }; }
    const tot = PAS[this.n].length;
    if (this.etat === 'anim') {
      if (!this.t0) this.t0 = t;
      const dt = (t - this.t0) / 1000, prog = this.sens > 0 ? (dt - .15) / .8 : tot - dt / .3;
      if (this.sens > 0) { const pas = Math.floor(prog); if (pas > this.pas && pas < tot && prog >= 0) { this.pas = pas; son.pli(pas * 2); } }
      deplier(c, this.S, prog, v0, v1);
      if (this.sens > 0 && prog >= tot + .1) { this.etat = 'ouvert'; this.t0 = t; this.panneaux(); son.bravo(); feter(...centre(cv), 30); $('#at-garder').disabled = false; parler('Oh, le beau flocon\u00a0! Touche le cœur pour le garder.'); $('#at-garder').focus({ preventScroll: true }); }
      if (this.sens < 0 && prog <= 0) { this.etat = 'plie'; this.panneaux(); this.sale = true; }
      return;
    }
    const d = 2 * R * v1.s / .9;
    if (!this.compo || Math.abs(this.compo.width - d * DPR) > 2) this.compo = composer(this.spec(), d * DPR);
    const dt = (t - this.t0) / 1000, ech = calme ? 1 : 1 + .06 * Math.sin(Math.min(1, dt * 2.2) * Math.PI);
    c.translate(w / 2, h / 2); c.scale(ech, ech); c.drawImage(this.compo, -d / 2, -d / 2, d, d);
    voir(c, v1); etincelles(c, t, R * 1.02, 10);
  },
  garder() {
    if (this.etat !== 'ouvert') return;
    const arr = v => Math.round(v * 10) / 10;
    memo.flocons.push({ n: this.n, forme: 'disque', teinte: this.teinte, cuts: this.cuts.map(d => d.p ? { p: d.p, w: d.w } : { k: d.k, x: arr(d.x), y: arr(d.y), s: d.s, a: arr(d.a) }) });
    memo.flocons = memo.flocons.slice(-24); noter(); majCiel(); son.garde(); $('#at-garder').disabled = true;
    const r = $('#atelier-scene').getBoundingClientRect(), cote = Math.min(r.width, r.height) * .9, img = this.compo, vol = document.createElement('canvas');
    const suite = () => { vol.remove(); this.cuts = []; this.etat = 'plie'; this.refaire(); this.panneaux(); };
    if (calme || !img) return suite();
    vol.width = img.width; vol.height = img.height; vol.getContext('2d').drawImage(img, 0, 0); vol.className = 'envol';
    Object.assign(vol.style, { left: r.left + r.width / 2 - cote / 2 + 'px', top: r.top + r.height / 2 - cote / 2 + 'px', width: cote + 'px', height: cote + 'px' });
    document.body.append(vol); this.etat = 'envol'; this.sale = true;
    requestAnimationFrame(() => requestAnimationFrame(() => { vol.style.transform = `translate(${innerWidth * .2}px, ${-r.top - cote}px) scale(.18) rotate(200deg)`; vol.style.opacity = '.2'; }));
    setTimeout(suite, 1150);
  },
};
{
  const cv = $('#atelier-scene');
  cv.addEventListener('pointerdown', e => {
    if (At.etat !== 'plie' || !At.vue || e.timeStamp - change < 400 || At.trait || At.apercu) return;   // un seul doigt découpe : la paume ou un second doigt ne compte pas
    At.doigt = e.pointerId; e.preventDefault(); try { cv.setPointerCapture(e.pointerId); } catch (x) { /* pas grave */ }
    const p = At.point(e); audio();
    if (At.outil === 'ciseaux') At.trait = [p]; else At.apercu = { k: At.outil, x: p[0], y: p[1], s: TAILLE[At.n], a: At.n === 1 ? 0 : Math.atan2(p[0], -p[1]) };
  });
  cv.addEventListener('pointermove', e => {
    if (e.pointerId !== At.doigt) return;
    if (At.trait) { const p = At.point(e), q = At.trait[At.trait.length - 1]; if (Math.hypot(p[0] - q[0], p[1] - q[1]) > 1.6 && At.trait.length < 400) At.trait.push(p); }
    else if (At.apercu) { const p = At.point(e); At.apercu.x = p[0]; At.apercu.y = p[1]; At.apercu.a = At.n === 1 ? 0 : Math.atan2(p[0], -p[1]); }
  });
  const fin = e => {
    if (e.pointerId !== At.doigt) return;
    if (At.trait) { const pts = At.trait; At.trait = null; if (e.type === 'pointerup') { let q = pts; while (q.length > 70) q = q.filter((_, i) => i % 2 === 0 || i === q.length - 1); At.finTrait(q); } }
    else if (At.apercu) { const d = At.apercu; At.apercu = null; if (e.type === 'pointerup' && At.couper({ k: d.k, x: d.x, y: d.y, s: d.s, a: d.a })) son.pop(); }
    At.sale = true;
  };
  cv.addEventListener('pointerup', fin); cv.addEventListener('pointercancel', fin);
  $('#outils').addEventListener('click', e => { const b = e.target.closest('.outil'); if (!b) return; At.outil = b.dataset.o; son.clic(); document.querySelectorAll('.outil').forEach(o => o.setAttribute('aria-pressed', o === b)); });
  $('#axes').addEventListener('click', e => { const b = e.target.closest('.pli'); if (!b || +b.dataset.n === At.n) return; At.n = +b.dataset.n; At.cuts = []; At.chutes = []; son.clic(); document.querySelectorAll('.pli').forEach(o => o.setAttribute('aria-pressed', o === b)); At.refaire(); At.panneaux(); });
  $('#teintes').addEventListener('click', e => { const b = e.target.closest('.teinte'); if (!b) return; At.teinte = b.dataset.t; son.clic(); document.querySelectorAll('.teinte').forEach(o => o.setAttribute('aria-pressed', o === b)); At.refaire(); });
  $('#at-annuler').addEventListener('click', () => { if (At.cuts.pop()) { son.clic(); At.refaire(); At.panneaux(); } });
  $('#at-deplier').addEventListener('click', () => At.deplier());
  $('#at-garder').addEventListener('click', () => At.garder());
  $('#at-replier').addEventListener('click', () => { if (At.etat !== 'ouvert') return; son.clic(); At.etat = 'anim'; At.sens = -1; At.t0 = 0; At.panneaux(); if (calme) { At.etat = 'plie'; At.panneaux(); At.sale = true; } });
  $('#at-nouveau').addEventListener('click', () => { if (At.etat !== 'ouvert') return; son.clic(); At.cuts = []; At.etat = 'plie'; At.refaire(); At.panneaux(); });
}

/* Les flocons gardés */
function ouvrirGalerie() {
  const g = $('#galerie-grille'); g.innerHTML = ''; g.classList.remove('tri'); $('#galerie-tri').setAttribute('aria-pressed', 'false');
  $('#galerie-vide').hidden = memo.flocons.length > 0; $('#galerie-tri').hidden = !memo.flocons.length;
  $('#galerie').hidden = false;
  if (!memo.flocons.length) parler('Pas encore de flocon. Découpes-en un, puis touche le cœur pour le garder.');
  memo.flocons.forEach((f, i) => {
    const d = document.createElement('div'), cv = document.createElement('canvas'), b = document.createElement('button'); d.className = 'case'; b.type = 'button';
    b.setAttribute('aria-label', `Jeter le flocon ${i + 1}`); b.innerHTML = '<svg><use href="#i-croix"/></svg>';
    b.addEventListener('click', () => { memo.flocons.splice(memo.flocons.indexOf(f), 1); noter(); majCiel(); d.remove(); $('#hub-nb').textContent = memo.flocons.length; $('#galerie-vide').hidden = memo.flocons.length > 0; });
    d.append(cv, b); g.append(d);
    const [c, w] = ajuster(cv); c.drawImage(composer(f, w * DPR), 0, 0);
  });
  $('#galerie-fermer').focus({ preventScroll: true });
}
$('#hub-galerie').addEventListener('click', () => { son.clic(); ouvrirGalerie(); });
$('#galerie-fermer').addEventListener('click', () => { $('#galerie').hidden = true; $('#hub-galerie').focus({ preventScroll: true }); });
$('#galerie').addEventListener('click', e => { if (e.target.id === 'galerie') $('#galerie').hidden = true; });
$('#galerie-tri').addEventListener('click', e => { const on = $('#galerie-grille').classList.toggle('tri'); e.currentTarget.setAttribute('aria-pressed', on); });
addEventListener('keydown', e => { if (e.key === 'Escape' && !$('#galerie').hidden) $('#galerie').hidden = true; });

const ecrans = { accueil: Accueil, hub: Hub, defi: Defi, miroir: Miroir, atelier: At };

/* ---------- Mise en route ---------- */
{ // les étoiles du ciel
  let s = ''; for (let i = 0; i < 70; i++) s += `<circle cx="${(hasard(0, 1200)).toFixed(0)}" cy="${(hasard(0, 470)).toFixed(0)}" r="${hasard(.6, 1.9).toFixed(1)}" style="animation-delay:-${hasard(0, 3.2).toFixed(1)}s" opacity="${hasard(.4, 1).toFixed(2)}"/>`;
  $('#etoiles').innerHTML = s;
}
let dernier = 0, attente = 0;
function boucle(t) {
  const dt = Math.min(.05, (t - dernier) / 1000 || 0); dernier = t;
  tomber(dt, t); animerFete(dt);
  if (courant && courant.dessiner) courant.dessiner(t);
  requestAnimationFrame(boucle);
}
addEventListener('resize', () => { clearTimeout(attente); attente = setTimeout(() => { taillerNeige(); if (courant) { courant.sale = true; courant.statique && courant.statique(); if (courant === At) At.refaire(); } }, 120); });
majSon(); taillerNeige(); majCiel(); aller('accueil'); requestAnimationFrame(boucle);
window.__flocons = { verifier, aller: (nom, a, arg) => { if (a) age = a; aller(nom, arg); }, memo };
})();
