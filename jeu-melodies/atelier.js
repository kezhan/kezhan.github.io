// L'atelier des sons : ce que partagent « D'où viennent les notes ? » (notes.js) et « La voix et l'oreille » (voix.js) : les sons fabriqués par la page, et les pinceaux.
// Jamais de note très aiguë ni forte : entre 55 et 2 000 hertz, volume limité.
import { c, W, H, U, V, muet, borne, typo } from '../jeu-notions/parcours.js';
export const TAU = Math.PI * 2, OR = '#ffd66b', CIEL = '#7fd6ff', ROSE = '#ff9ac1', VERT = '#8fe3a5', BLANC = '#fffaf0';

/* ───── les sons ───── */
let ctx = null, sortie = null; export const tenus = {}, brefs = new Set();
export function pret() { if (muet) return false; try { if (!ctx) { ctx = new (window.AudioContext || window.webkitAudioContext)(); const k = ctx.createDynamicsCompressor(); sortie = ctx.createGain(); sortie.gain.value = .34; sortie.connect(k).connect(ctx.destination); } if (ctx.state === 'suspended') ctx.resume(); return true; } catch (e) { return false; } }
export const sage = f => f >= 55 && f <= 2000, doux = f => Math.min(1, Math.pow(500 / f, .55)), onde = h => ctx.createPeriodicWave(new Float32Array(h.length + 1), new Float32Array([0, ...h]));
export const FLUTE = [1, .22, .1, .03], CORDE = [1, .55, .38, .22, .16, .1];
export function tenir(cle, f, h, vol) {      // un son qui dure ; on peut changer sa hauteur, sa force ou sa forme sans le couper
  if (!sage(f) || !pret()) return lacher(cle); const g = (vol === undefined ? .6 : vol) * doux(f), forme = (h || FLUTE).map(x => x.toFixed(2)).join(), t = ctx.currentTime; let s = tenus[cle];
  if (!s) { s = tenus[cle] = { o: ctx.createOscillator(), g: ctx.createGain() }; s.g.gain.value = 0; s.o.frequency.value = f; s.o.connect(s.g).connect(sortie); s.o.start(); } if (s.forme !== forme) { s.o.setPeriodicWave(onde(h || FLUTE)); s.forme = forme; } s.o.frequency.setTargetAtTime(f, t, .02); s.g.gain.setTargetAtTime(g, t, .03);
}
export function lacher(cle) { const s = tenus[cle]; if (!s) return; delete tenus[cle]; s.g.gain.setTargetAtTime(0, ctx.currentTime, .04); s.o.stop(ctx.currentTime + .35); }
export function pincer(f, dans, duree, h, vol) { if (!sage(f) || !pret()) return; const t = ctx.currentTime + (dans || 0) + .01, o = ctx.createOscillator(), g = ctx.createGain(), d = duree || 1.2; o.setPeriodicWave(onde(h || CORDE)); o.frequency.value = f; g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime((vol || .7) * doux(f), t + .008); g.gain.exponentialRampToValueAtTime(.001, t + d); o.connect(g).connect(sortie); o.start(t); o.stop(t + d + .05); brefs.add(o); o.onended = () => brefs.delete(o); }
export function vibrer(cle) { const s = tenus[cle]; if (!s || s.l) return; const g = ctx.createGain(); s.l = ctx.createOscillator(); s.l.frequency.value = 5.4; g.gain.value = 16; s.l.connect(g).connect(s.o.detune); s.l.start(); s.o.onended = () => s.l.stop(); }      // le tremblement d'une voix qui tient sa note
let bruitBlanc = null; const blanc = () => { if (!bruitBlanc) { bruitBlanc = ctx.createBuffer(1, ctx.sampleRate * 2, ctx.sampleRate); const d = bruitBlanc.getChannelData(0); for (let i = 0; i < d.length; i++) d[i] = Math.random() * 2 - 1; } return bruitBlanc; };
export function souffler(cle, f, q, vol) {      // un bruit qui dure : des nombres au hasard, filtrés autour de f
  if (!pret()) return; const t = ctx.currentTime; let s = tenus[cle]; blanc();
  if (!s) { s = tenus[cle] = { o: ctx.createBufferSource(), g: ctx.createGain(), f: ctx.createBiquadFilter() }; s.o.buffer = bruitBlanc; s.o.loop = true; s.f.type = 'bandpass'; s.f.frequency.value = f; s.g.gain.value = 0; s.o.connect(s.f).connect(s.g).connect(sortie); s.o.start(); } s.f.frequency.setTargetAtTime(f, t, .03); s.f.Q.setTargetAtTime(q, t, .03); s.g.gain.setTargetAtTime(vol, t, .03);
}
export function frapper(f, dans, vol) { if (!pret()) return; const t = ctx.currentTime + (dans || 0) + .01, o = ctx.createOscillator(), g = ctx.createGain(); o.frequency.setValueAtTime(f, t); o.frequency.exponentialRampToValueAtTime(Math.max(55, f / 2), t + .09); g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(vol, t + .006); g.gain.exponentialRampToValueAtTime(.001, t + .26); o.connect(g).connect(sortie); o.start(t); o.stop(t + .3); brefs.add(o); o.onended = () => brefs.delete(o); }      // un coup de grosse caisse
export function claquer(f, dans, duree, vol) { if (!pret()) return; const t = ctx.currentTime + (dans || 0) + .01, o = ctx.createBufferSource(), q = ctx.createBiquadFilter(), g = ctx.createGain(); o.buffer = blanc(); q.type = 'bandpass'; q.frequency.value = f; q.Q.value = .8; g.gain.setValueAtTime(vol, t); g.gain.exponentialRampToValueAtTime(.001, t + duree); o.connect(q).connect(g).connect(sortie); o.start(t, Math.random()); o.stop(t + duree + .02); brefs.add(o); o.onended = () => brefs.delete(o); }      // une main, une cymbale : un petit bout de bruit
export function tais() { Object.keys(tenus).forEach(lacher); brefs.forEach(o => { try { o.stop(); } catch (e) { /* déjà fini */ } }); brefs.clear(); V.on = false; V.joue = []; }
/* un son tenu par un bouton : ce que fait la question quand on l'allume, et ce qui le suit quand on tire un curseur */
export const bouton = (t, f) => [t, () => { V.on = !V.on; V.on ? f() : tais(); }, () => V.on], suivre = f => () => { if (V.on) f(); };

/* ───── le dessin ───── */
export function nuit(a, b) { const g = c.createLinearGradient(0, 0, 0, H); g.addColorStop(0, a || '#2b2350'); g.addColorStop(1, b || '#54388f'); c.fillStyle = g; c.fillRect(0, 0, W, H); }
export const rond = (x, y, r, col) => { c.fillStyle = col; c.beginPath(); c.arc(x, y, Math.max(.1, r), 0, TAU); c.fill(); }, boite = (x, y, w, h, r, col) => { c.fillStyle = col; c.beginPath(); c.roundRect(x, y, w, h, r); c.fill(); };
export const corps = k => Math.max(16, Math.min(U * .32, 30) * (k || 1));
export function mot(t, x, y, col, k, al) { c.font = `800 ${corps(k)}px "Baloo 2", "Trebuchet MS", sans-serif`; c.textAlign = al || 'center'; c.textBaseline = 'middle'; const l = c.measureText(typo(t)).width; if (!al) x = borne(x, l / 2 + 8, W - l / 2 - 8); c.fillStyle = col || BLANC; c.fillText(typo(t), x, y); }
export function vague(f, x0, x1, y, col, e) { c.lineWidth = e || 5; c.lineJoin = c.lineCap = 'round'; c.strokeStyle = col; c.beginPath(); for (let x = x0; x <= x1; x += 1.5) { const v = y - f((x - x0) / (x1 - x0)); x === x0 ? c.moveTo(x, v) : c.lineTo(x, v); } c.stroke(); }
export function lueur(col, f) { c.save(); c.shadowColor = col; c.shadowBlur = 14; f(); c.restore(); }
export const somme = (h, p) => h.reduce((s, a, i) => s + a * Math.sin(TAU * p * (i + 1)), 0), sommet = h => { let m = .01; for (let i = 0; i < 200; i++) m = Math.max(m, Math.abs(somme(h, i / 200))); return m; };
export const NOMS = ['do', 'do♯', 'ré', 'ré♯', 'mi', 'fa', 'fa♯', 'sol', 'sol♯', 'la', 'la♯', 'si'], DO = 261.63;
