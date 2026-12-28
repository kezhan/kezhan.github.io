// Le stade et ses athlètes de papier, partagés par « Le secret des champions » (physique.js) et « Histoires vraies » (esprit.js). Longueurs en pixels de l'image ; gens() vient du dojo.
import { c, W, H, U, T, borne, typo } from '../jeu-notions/parcours.js';
import { gens, trait, PEAUX } from '../jeu-karate/peintures-sports.js';
export { gens, trait, PEAUX };
export const TAU = Math.PI * 2, ENCRE = '#2c2a3a', ROUGE = '#d23b2a', VERT = '#1f7a45', BLANC = '#fffdf4', BLEU = '#2560a8';

/* ───── le dessin ───── */
export const rond = (x, y, r, col) => { c.fillStyle = col; c.beginPath(); c.arc(x, y, Math.max(.1, r), 0, TAU); c.fill(); }, boite = (x, y, w, h, r, col) => { c.fillStyle = col; c.beginPath(); c.roundRect(x, y, w, h, r); c.fill(); };
export const corps = k => Math.max(16, Math.min(U * .32, 30) * (k || 1));
const indice = document.getElementById('geste');
export function mot(t, x, y, col, k) { if (indice && indice.textContent && y > H - 58) y = H - 58;      // l'indice du geste est écrit tout en bas : le mot passe au-dessus
  c.font = `800 ${corps(k)}px "Baloo 2", "Trebuchet MS", sans-serif`; c.textAlign = 'center'; c.textBaseline = 'middle'; const l = c.measureText(typo(t)).width, h = corps(k); x = borne(x, l / 2 + 14, W - l / 2 - 14); boite(x - l / 2 - 10, y - h * .72, l + 20, h * 1.4, h * .7, 'rgba(255,253,244,.92)'); c.fillStyle = col || ENCRE; c.fillText(typo(t), x, y + 1); }
export function fleche(x, y, X, Y, col, e) { const a = Math.atan2(Y - y, X - x), l = Math.hypot(X - x, Y - y), p = Math.min(e * 2.4, l * .7); if (l < 4) return; c.strokeStyle = c.fillStyle = col; c.lineWidth = e; c.lineCap = 'round'; c.beginPath(); c.moveTo(x, y); c.lineTo(X - Math.cos(a) * p * .8, Y - Math.sin(a) * p * .8); c.stroke(); c.beginPath(); c.moveTo(X, Y); c.lineTo(X - Math.cos(a - .5) * p, Y - Math.sin(a - .5) * p); c.lineTo(X - Math.cos(a + .5) * p, Y - Math.sin(a + .5) * p); c.fill(); }
export function pointille(P, col, e) { c.setLineDash([2, e * 2.4]); c.lineCap = 'round'; c.lineWidth = e; c.strokeStyle = col; c.beginPath(); P.forEach((p, i) => c[i ? 'lineTo' : 'moveTo'](p[0], p[1])); c.stroke(); c.setLineDash([]); }
export function centre(x, y, r) { rond(x, y, r + 3, ENCRE); rond(x, y, r, BLANC); c.fillStyle = ROUGE; [0, 2].forEach(i => { c.beginPath(); c.moveTo(x, y); c.arc(x, y, r, i * TAU / 4, (i + 1) * TAU / 4); c.fill(); }); }
/* le stade : ciel, gradins, sol. sol : y du sol ; genre : piste, herbe, glace, tapis */
export function stade(sol, genre) {
  const g = c.createLinearGradient(0, 0, 0, sol); g.addColorStop(0, '#6cc3ec'); g.addColorStop(1, '#dff3f5'); c.fillStyle = g; c.fillRect(0, 0, W, H); const h = Math.min(H * .15, 90), y = sol - h; [[.12, .16, 1], [.62, .1, .8], [.9, .24, .7]].forEach(([a, b, k]) => { c.fillStyle = 'rgba(255,255,255,.85)'; [[0, 0, 20], [22, -8, 24], [46, 0, 19]].forEach(q => { c.beginPath(); c.arc(W * a + q[0] * k, H * b + q[1] * k, q[2] * k, 0, TAU); c.fill(); }); });
  for (let j = 0; j < 3; j++) { c.fillStyle = ['#d7c3a3', '#cbb592', '#bfa782'][j]; c.fillRect(0, y + j * h / 3, W, h / 3 + 1); for (let i = 0; i < W / 17 + 1; i++) { const n = (i * 7 + j * 13) % 11; if (n < 8) { const x = i * 17 + (j % 2) * 8, z = y + j * h / 3 + h * .13 + Math.sin(T * 3 + n * 2) * 1.2; rond(x, z + h * .13, 6.500, ['#e07a5f', '#3d8b9c', '#e9b44c', '#6a8f4f', '#9b6aa8', '#f2f0e6', '#2f6fc4', '#c8352b'][n]); rond(x, z, 4.600, PEAUX[n % 5]); } } }
  c.fillStyle = { piste: '#d2694a', herbe: '#7dbb62', glace: '#e6f4fb', tapis: '#4f7fb8' }[genre]; c.fillRect(0, sol, W, H - sol); if (genre === 'piste') { c.fillStyle = 'rgba(255,255,255,.8)'; [.35, .75].forEach(k => c.fillRect(0, sol + (H - sol) * k, W, 3)); } if (genre === 'herbe') { c.fillStyle = 'rgba(255,255,255,.12)'; for (let i = 0; i < 6; i += 2) c.fillRect(i * W / 6, sol, W / 6, H - sol); } if (genre === 'glace') { c.strokeStyle = 'rgba(120,170,205,.45)'; c.lineWidth = 2; for (let i = 0; i < 6; i++) { c.beginPath(); c.arc((i * .19 + .04) * W, sol + (H - sol) * (.3 + (i % 3) * .25), 40 + i * 7, .2, 1.4); c.stroke(); } }
}
export const lisse = t => { t = borne(t, 0, 1); return t * t * (3 - 2 * t); }, mel = (a, b, t) => a + (b - a) * t;
export const TENUES = [{ haut: '#e2543b', bas: '#23335c', short: 1, peau: PEAUX[1], bottes: '#fffdf4' }, { haut: '#2f8fd0', bas: '#fdfcf7', short: 1, peau: PEAUX[3], bottes: '#f2b63c' }, { haut: '#f2b63c', bas: '#1f7a45', short: 1, peau: PEAUX[4], bottes: '#fffdf4', queue: 1, cheveux: '#6d3d22' }];
export const DEBOUT = { g: [[20, -72], [20, 0]], d: [[-20, -72], [-20, 0]], G: [[50, -200], [44, -140]], D: [[-50, -200], [-44, -140]] };
export const foulee = p => { const s = Math.sin(p), q = Math.sin(p + Math.PI), j = z => [[14 + z * 46, -92 - Math.max(0, z) * 26], [z * 74 + (z < 0 ? -20 : 0), z < 0 ? z * 70 : -Math.abs(Math.cos(p)) * 24]]; return { b: [0, -142], c: [20, -256], g: j(s), d: j(q), G: [[14 + q * 42, -196], [q * 74 + 30, -186 - q * 30]], D: [[14 + s * 42, -196], [s * 74 + 30, -186 - s * 30]], r: 1 }; };
