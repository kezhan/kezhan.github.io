// Les secrets de la pyramide — les murs peints : tout est tracé ici, dans le style des tombeaux égyptiens (visage et
// jambes de profil, épaules et œil de face), sans copier une œuvre précise.
import { toile, alea } from './matieres.js';
import { peintSigne } from './signes.js';

const C = { fond: '#ecd6a0', rouge: '#a8442c', brun: '#9a5230', blanc: '#f7efdc', noir: '#211a18', bleu: '#24559c', turq: '#2b9c94', or: '#dba236', vert: '#4d8a4e' };

function perso(x, u, v, h, o = {}) {          // un personnage de hauteur h, les pieds en (u, v) ; sens : 1 regarde à droite
  const s = h / 100; x.save(); x.translate(u, v); x.scale(s * (o.sens || 1), s); x.lineJoin = x.lineCap = 'round';
  const peau = o.peau || C.brun, P = (d, c) => { x.fillStyle = c; x.fill(new Path2D(d)); }, L = (d, c, e) => { x.strokeStyle = c; x.lineWidth = e; x.stroke(new Path2D(d)); };
  if (o.robe) { P('M-7 -62L8 -62L11 -4L-9 -4Z', C.blanc); P('M-9 -4h20l5 4h-25z', peau); L('M-8 -8h18', C.rouge, 1.4); }
  else { P('M-12 0l4 -4 5 -30h7l-4 30v4zM4 0v-4l-1 -30h8l3 30 7 2v2z', peau); P('M-6 -56h13l9 26h-24z', o.pagne || C.blanc); L('M0 -54l6 24M4 -54l9 24', '#cbb98f', .8); L('M-6 -56h13', C.or, 2.6); }
  P('M-14 -76h28c-1 8-6 14-7 20h-13c-1-7-7-12-8-20z', o.robe ? C.blanc : peau); P('M-2.5 -82h6v8h-6z', peau);
  L('M-12 -75c-4 9-3 16-4 26', peau, 4);
  if (o.offre) { L('M12 -75l6 10 12 -4', peau, 4); P('M24 -72h14l-3 6h-8z', C.or); P('M27 -72c0-7 8-7 8 0z', C.rouge); }
  else if (o.sceptre) { L('M12 -75l5 12 8 0', peau, 4); L('M26 -90V0', C.noir, 1.8); L('M21 -90l6 -3 3 3', C.noir, 1.8); }
  else if (o.leve) { L('M12 -75l9 -6 5 -10', peau, 4); L('M-12 -75l14 0 10 -14', peau, 3.6); }
  else L('M12 -75c4 9 2 16 4 26', peau, 4);
  L('M-9 -75c4 6 14 6 18 0', C.turq, 3); L('M-8 -77c4 4 12 4 16 0', C.or, 1.6);
  const t = o.tete || 'h';
  if (t === 'h') { P('M-9 -99c3-4 13-4 16 2l1 4 3 3-3 2c0 5-3 6-7 6h-9z', peau); P('M-10 -100c4-6 15-5 17 2l-6 2-1 9-4 1 0 8h-9c-1-7-1-15 3-22z', o.nemes ? C.or : C.noir); if (o.nemes) L('M-9 -96h8M-10 -91h7M-11 -86h7', C.bleu, 1.5); }
  if (t === 'ibis') { P('M-9 -98c3-5 13-5 15 1 6 2 10 8 11 15-3-5-7-9-13-10-2 5-6 7-12 6z', C.noir); P('M-10 -98c3-3 7-3 9 0l-2 20h-9z', C.bleu); }
  if (t === 'faucon') { P('M-9 -97c3-6 13-6 16 0 1 3 3 4 3 8l-5-2c-2 5-6 6-12 6z', C.blanc); L('M3 -93c1 3 0 5-1 7', C.noir, 1.4); P('M-10 -98c3-3 7-3 9 0l-2 20h-9z', C.bleu); }
  if (t === 'chacal') { P('M-9 -93l-1-15 5 9 3-9 3 11 14 7-1 3-12 1-4 5h-7z', C.noir); P('M-10 -93h7l-1 15h-8z', C.bleu); }
  if (t === 'lionne') { P('M-10 -97c4-6 14-5 17 1l4 5-3 5-10 1-8 0z', '#c98a3c'); P('M-10 -98h7l-1 20h-8z', C.bleu); }
  x.fillStyle = C.noir; x.beginPath(); x.ellipse(1, -94, 1.9, .9, 0, 0, 7); if (t === 'h') x.fill();
  if (o.disque) { x.fillStyle = '#d2502e'; x.beginPath(); x.arc(-1, -108, 7, 0, 7); x.fill(); L('M-1 -115a7 7 0 1 0 .1 0', C.or, 1.2); }
  if (o.couronne) { P('M-9 -99h15l1-7h-3c2-8-1-16-5-18-5 3-8 11-8 25z', C.blanc); }
  x.restore();
}
function bande(x, y, l, h, pas = 26) {        // une frise de petits rectangles de couleur
  x.fillStyle = C.noir; x.fillRect(0, y, l, h); const n = Math.round(l / pas), w = l / n, c = [C.bleu, C.or, C.rouge, C.or, C.turq, C.or];
  for (let i = 0; i < n; i++) { x.fillStyle = c[i % 6]; x.fillRect(i * w + 1.5, y + 2, w - 3, h - 4); }
}
function kheker(x, y, l, h) {                 // une rangée de bottes de roseaux nouées, en haut des murs
  const n = Math.round(l / (h * .62)), w = l / n;
  for (let i = 0; i < n; i++) {
    const u = i * w + w / 2; x.fillStyle = [C.bleu, C.rouge, C.vert][i % 3];
    x.beginPath(); x.moveTo(u - w * .36, y + h); x.quadraticCurveTo(u - w * .42, y + h * .5, u - w * .1, y + h * .36); x.lineTo(u - w * .3, y); x.lineTo(u + w * .3, y); x.lineTo(u + w * .1, y + h * .36); x.quadraticCurveTo(u + w * .42, y + h * .5, u + w * .36, y + h); x.fill();
    x.fillStyle = C.or; x.fillRect(u - w * .13, y + h * .3, w * .26, h * .1); x.beginPath(); x.arc(u, y + h * .72, w * .13, 0, 7); x.fill();
  }
}
const SUITE = ['chouette', 'eau', 'bouche', 'roseau', 'pain', 'soleil', 'lion', 'jambe', 'etoffe', 'poussin', 'main', 'corbeille', 'tabouret', 'vipere', 'ankh', 'vautour', 'colline', 'roseaux'];
function colonnes(x, u, v, n, w, h, r) {      // des colonnes de signes décoratifs (elles ne forment pas un vrai texte)
  for (let i = 0; i < n; i++) {
    x.fillStyle = '#f3e4ba'; x.fillRect(u + i * w, v, w, h); x.strokeStyle = C.bleu; x.lineWidth = 2; x.strokeRect(u + i * w, v, w, h);
    const t = w * .74; for (let y = v + 5; y < v + h - t; y += t + 3) peintSigne(x, SUITE[r() * SUITE.length | 0], u + i * w + (w - t) / 2, y, t, [C.noir, C.rouge, C.bleu, C.vert][r() * 4 | 0], '#f3e4ba');
  }
}
function patine(x, l, h, r, force = 1) {
  for (let i = 0; i < 260; i++) { const u = r() * l, v = r() * h, s = 8 + r() * 60, g = x.createRadialGradient(u, v, 0, u, v, s); g.addColorStop(0, `rgba(${r() < .5 ? '90,60,25' : '255,240,200'},${.10 * force})`); g.addColorStop(1, 'rgba(0,0,0,0)'); x.fillStyle = g; x.fillRect(u - s, v - s, s * 2, s * 2); }
  for (let i = 0; i < 26 * force; i++) { x.fillStyle = `rgba(222,190,130,${.5 + r() * .4})`; x.beginPath(); const u = r() * l, v = r() * h; for (let k = 0; k < 8; k++) { const a = k / 8 * 6.28, s = 2 + r() * 9; x.lineTo(u + Math.cos(a) * s, v + Math.sin(a) * s); } x.fill(); }
}
export function murTombeau(l, h, scene, seme) {
  return toile(l, h, x => {
    const r = alea(seme); x.fillStyle = C.fond; x.fillRect(0, 0, l, h);
    kheker(x, h * .02, l, h * .1); bande(x, h * .13, l, h * .035); x.fillStyle = C.rouge; x.fillRect(0, h * .8, l, h * .012); x.fillStyle = C.or; x.fillRect(0, h * .812, l, h * .03); x.fillStyle = C.noir; x.fillRect(0, h * .842, l, h * .012); x.fillStyle = '#7e3524'; x.fillRect(0, h * .854, l, h * .146);
    const sol = h * .8, H = h * .52, cw = h * .066;
    if (scene === 'dieux') {
      const g = [{ tete: 'chacal', sceptre: 1 }, { tete: 'h', nemes: 1, offre: 1, sens: 1 }, { tete: 'faucon', disque: 1, sceptre: 1, sens: -1 }, { robe: 1, disque: 1, leve: 1, peau: '#cf9a5a', sens: -1 }, { tete: 'ibis', sceptre: 1, sens: 1 }, { tete: 'lionne', disque: 1, robe: 1, sceptre: 1, peau: '#cf9a5a', sens: -1 }];
      const n = Math.max(2, Math.round(l / (h * .46))), w = l / n;
      for (let i = 0; i < n; i++) { const o = g[(i + seme) % g.length]; perso(x, w * (i + .5), sol, H, o); colonnes(x, w * i + w * (o.sens === -1 ? .78 : .02), h * .19, o.sens === -1 ? 1 : 1, cw, h * .26, r); }
    } else if (scene === 'barque') {
      // la barque du soleil
      const m = l / 2, y = h * .66, L = h * .85; x.strokeStyle = C.bleu; x.lineWidth = 3; for (let k = 0; k < 3; k++) { x.beginPath(); for (let u = 0; u <= l; u += 10) x.lineTo(u, h * .735 + k * 11 + ((u / 10) % 2 ? 5 : 0)); x.stroke(); }
      x.fillStyle = C.or; x.beginPath(); x.moveTo(m - L * .62, y - h * .2); x.quadraticCurveTo(m - L * .5, y + h * .07, m, y + h * .07); x.quadraticCurveTo(m + L * .5, y + h * .07, m + L * .62, y - h * .2); x.quadraticCurveTo(m + L * .42, y, m, y); x.quadraticCurveTo(m - L * .42, y, m - L * .62, y - h * .2); x.fill(); x.strokeStyle = C.vert; x.lineWidth = 4; x.stroke();
      x.fillStyle = '#d2502e'; x.beginPath(); x.arc(m, y - h * .27, h * .105, 0, 7); x.fill(); x.strokeStyle = C.or; x.lineWidth = 6; x.stroke(); peintSigne(x, 'scarabee', m - h * .06, y - h * .33, h * .12, C.noir, '#d2502e');
      perso(x, m - L * .3, y, H * .66, { tete: 'faucon', sceptre: 1, disque: 1 }); perso(x, m + L * .3, y, H * .66, { robe: 1, leve: 1, sens: -1, peau: '#cf9a5a' });
      colonnes(x, h * .06, h * .2, Math.max(1, Math.floor((m - L * .68 - h * .06) / cw)), cw, h * .52, r); const k = Math.max(1, Math.floor((m - L * .68 - h * .06) / cw)); colonnes(x, l - h * .06 - k * cw, h * .2, k, cw, h * .52, r);
    } else {
      // la moisson et le lin : des travaux des champs
      const n = Math.round(l / (h * .34)); for (let i = 0; i < n; i++) { const u = l * (i + .5) / n; if (i % 3 === 2) { x.strokeStyle = C.or; x.lineWidth = 3; for (let k = -5; k <= 5; k++) { x.beginPath(); x.moveTo(u + k * 7, sol); x.quadraticCurveTo(u + k * 7, sol - H * .4, u + k * 9, sol - H * .55); x.stroke(); x.fillStyle = C.or; x.beginPath(); x.ellipse(u + k * 9, sol - H * .6, 4, 13, 0, 0, 7); x.fill(); } } else perso(x, u, sol, H, i % 3 ? { robe: 1, offre: 1, peau: '#cf9a5a' } : { offre: 1 }); }
      colonnes(x, h * .05, h * .19, 2, cw, h * .3, r);
    }
    patine(x, l, h, r, 1);
  });
}
export function plafond() {                   // le ciel des tombeaux : des étoiles jaunes à cinq branches sur un bleu de nuit
  return toile(512, 512, (x, l, h) => {
    const r = alea(3); x.fillStyle = '#17315f'; x.fillRect(0, 0, l, h);
    for (let j = 0; j < 8; j++) for (let i = 0; i < 8; i++) { const u = i * 64 + 32, v = j * 64 + 32; x.strokeStyle = '#e3b64a'; x.lineWidth = 6; x.lineCap = 'round'; for (let k = 0; k < 5; k++) { const a = k / 5 * 6.283 - 1.57; x.beginPath(); x.moveTo(u, v); x.lineTo(u + Math.cos(a) * 19, v + Math.sin(a) * 19); x.stroke(); } x.fillStyle = '#c2492a'; x.beginPath(); x.arc(u, v, 4, 0, 7); x.fill(); }
    patine(x, l, h, r, .7);
  });
}
export function murAtelier(l, h, seme) {      // un enduit clair, une plinthe, une frise de lotus
  return toile(l, h, x => {
    const r = alea(seme); x.fillStyle = '#ead8b4'; x.fillRect(0, 0, l, h); x.fillStyle = '#b8683c'; x.fillRect(0, h * .72, l, h * .28); x.fillStyle = '#2c2320'; x.fillRect(0, h * .71, l, h * .014); x.fillStyle = C.or; x.fillRect(0, h * .69, l, h * .02);
    bande(x, h * .07, l, h * .035, 30); const n = Math.round(l / (h * .13)), w = l / n;
    for (let i = 0; i < n; i++) { peintSigne(x, 'lotus', i * w + w * .1, h * .12, w * .8, i % 2 ? C.bleu : C.turq, '#ead8b4'); x.strokeStyle = C.rouge; x.lineWidth = 3; x.beginPath(); x.arc((i + 1) * w, h * .12 + w * .45, w * .34, .2, 2.94); x.stroke(); }
    patine(x, l, h, r, .8);
  });
}
