/* Before a hidden game, a small real task (ticket GR47): twenty seconds with the finger on a thing of the place, which gives the reason to open the game.
 * Six kinds of gesture, each fed by data (avant-lieux.js): peser (a balance), pendule (the hands of a clock), ajuster (a key or a wheel, until two things agree),
 * trouver (the right one among several), verser (pour, and stop in time), ranger (put in order).
 *   const avant = avants({ carte, $, Son, age, niveau, tr, jouer, fermer, gagner, fois, dedans, ville, page })
 *   avant.pour(place, game) → the task, or null ; avant.ouvrir(place, j) opens the card of game j with its task ; the button « Jouer » is there from the first moment: nothing blocks.
 * A kind: neuf(d, n, k, o) a new state e (d the task, n 0 before reading, 1 primary school, 2 eleven and over, k how many times this task was met: never the same twice running),
 * bas / bouge / haut (e, x, y, dx, dy) the finger on a 600 × 400 drawing, pas(e, dt) time, fait(e) it is done, aide(e, t) where the ghost finger shows the gesture, dessin(g, e, t).
 * e.mot: what a mistake explains, said once ; e.plus: one more sentence at the end ; e.n e.n2 e.h e.h2 e.x e.y: what the sentences of the task are filled with. */
import { TACHES, PARLE, LANGUE, nombre } from './avant-lieux.js?v=1';
const { PI, sin, cos, abs, min, max, floor, hypot, atan2, round, sign, exp } = Math, W = 600, H = 400, ENCRE = '#1d2340', T2 = 2 * PI;
const borne = (x, a, b) => max(a, min(b, x)), al = i => { const x = sin(i * 127.1 + 3.7) * 43758.5453; return x - floor(x); }, tourne = (l, k) => l[((k % l.length) + l.length) % l.length];
const mele = (l, k) => { const r = l.slice(); for (let i = r.length - 1; i > 0; i--) { const j = floor(al(k * 31.7 + i * 5.3) * (i + 1)); [r[i], r[j]] = [r[j], r[i]]; } return r; };
const desordre = (l, k, cle) => { const r = mele(l, k); return r.every((x, i) => !i || cle(r[i - 1]) <= cle(x)) ? r.reverse() : r; };      // never handed over already in order
const rvb = c => [1, 3, 5].map(i => parseInt(c.slice(i, i + 2), 16)), mel = (a, b, t) => { const p = rvb(a), q = rvb(b); return '#' + p.map((v, i) => round(v + (q[i] - v) * borne(t, 0, 1)).toString(16).padStart(2, '0')).join(''); };
// small drawing words: a disc, an oval, a box, a line, a shape, a text
const trait = (g, c, bord) => { if (c) { g.fillStyle = c; g.fill(); } if (bord) { g.lineWidth = bord === true ? 3 : bord; g.strokeStyle = ENCRE; g.lineJoin = 'round'; g.stroke(); } };
const rd = (g, x, y, r, c, bord) => { g.beginPath(); g.arc(x, y, max(0, r), 0, T2); trait(g, c, bord); };
const ov = (g, x, y, a, b, c, bord, rot = 0) => { g.beginPath(); g.ellipse(x, y, max(0, a), max(0, b), rot, 0, T2); trait(g, c, bord); };
const bt = (g, x, y, w, h, c, r = 0, bord) => { g.beginPath(); g.roundRect(x, y, w, h, r); trait(g, c, bord); };
const tr = (g, l, c, w = 3) => { g.beginPath(); l.forEach(([x, y], i) => i ? g.lineTo(x, y) : g.moveTo(x, y)); g.lineWidth = w; g.strokeStyle = c; g.lineCap = g.lineJoin = 'round'; g.stroke(); };
const forme = (g, l, c, bord) => { g.beginPath(); l.forEach(([x, y], i) => i ? g.lineTo(x, y) : g.moveTo(x, y)); g.closePath(); trait(g, c, bord); };
const mot = (g, t, x, y, p = 24, c = ENCRE, cote = 'center') => { g.font = '800 ' + p + 'px "Baloo 2", system-ui, sans-serif'; g.textAlign = cote; g.textBaseline = 'middle'; g.fillStyle = c; g.fillText(t, x, y); };
const fond = (g, haut, bas, y = 300) => { g.fillStyle = haut; g.fillRect(0, 0, W, H); g.fillStyle = bas; g.fillRect(0, y, W, H - y); g.fillStyle = 'rgba(29,35,64,.12)'; g.fillRect(0, y, W, 5); };
const poly = (x, y, r, n, a0 = -PI / 2) => Array.from({ length: n }, (_, i) => [x + cos(a0 + i * T2 / n) * r, y + sin(a0 + i * T2 / n) * r]);
const etoile = (x, y, r) => Array.from({ length: 10 }, (_, i) => [x + cos(-PI / 2 + i * PI / 5) * (i % 2 ? r * .45 : r), y + sin(-PI / 2 + i * PI / 5) * (i % 2 ? r * .45 : r)]);
const coche = (g, x, y, s = 1) => { rd(g, x, y, 17 * s, '#58c46a', true); tr(g, [[x - 8 * s, y], [x - 2 * s, y + 7 * s], [x + 9 * s, y - 7 * s]], '#fff', 4 * s); };
const va = (a, b, t) => { const k = t < .15 ? 0 : t > .85 ? 1 : (t - .15) / .7; return [a[0] + (b[0] - a[0]) * k, a[1] + (b[1] - a[1]) * k]; };      // the ghost finger: it waits, goes, waits
const hm = (t, douze) => { let h = floor(t / 60), m = round(t - h * 60); h = douze ? ((h + 11) % 12) + 1 : ((h % 24) + 24) % 24; return h + ' h' + (m ? ' ' + String(m).padStart(2, '0') : ''); };
const COUL = ['#e2543b', '#3f78cf', '#58a65c', '#f0b429', '#9a5fc4'];

// ---------- peser: what is weighed, and the weights
const CHOSES = {
  lettre(g, x, y, c) { bt(g, x - 50, y - 60, 100, 60, '#fffdf6', 6, true); tr(g, [[x - 48, y - 58], [x, y - 26], [x + 48, y - 58]], ENCRE, 2.5); bt(g, x + 20, y - 24, 20, 18, COUL[c], 2, 2); },
  farine(g, x, y, c) { forme(g, [[x - 40, y], [x - 46, y - 62], [x - 30, y - 78], [x + 30, y - 78], [x + 46, y - 62], [x + 40, y]], '#f7efdc', true); tr(g, [[x - 34, y - 64], [x + 34, y - 64]], ENCRE, 2.5); bt(g, x - 22, y - 50, 44, 34, COUL[c], 6, 2); tr(g, [[x, y - 22], [x, y - 44]], '#fff8ec', 3); [-1, 1].forEach(s => [0, 1].forEach(i => ov(g, x + s * 7, y - 30 - i * 9, 6, 3, '#fff8ec', 0, s * -.7))); }
};
const RANG = { 1: 1, 5: 0, 10: 1, 20: 2, 50: 3, 100: 4 };
function poids(g, p, n) {
  const k = RANG[p.m], w = n ? 28 + k * 4 : 28, h = n ? 24 + k * 5 : 28, x = p.x, y = p.y;
  if (!n) return bt(g, x - w / 2, y - h, w, h, '#7aa6d8', 6, true);
  forme(g, [[x - w / 2, y], [x - w / 2 + 4, y - h], [x + w / 2 - 4, y - h], [x + w / 2, y]], '#e0b04c', true); bt(g, x - 5, y - h - 7, 10, 8, '#e0b04c', 3, 2); mot(g, String(p.m), x, y - h / 2 + 1, p.m > 99 ? 14 : 16);
}
// ---------- pendule: a clock face, t in minutes ; rouge: the hand one turns (1 the small one, 2 the big one)
function cadran(g, x, y, r, t, rouge, chiffres) {
  rd(g, x, y, r + r * .09, '#3a4466', true); rd(g, x, y, r, '#fffdf6');
  for (let i = 0; i < 60; i++) { if (i % 5 && r < 90) continue; const a = i * T2 / 60, k = i % 5 ? .94 : .88; tr(g, [[x + sin(a) * r * k, y - cos(a) * r * k], [x + sin(a) * r * .98, y - cos(a) * r * .98]], ENCRE, i % 5 ? 1.5 : r > 90 ? 4 : 2.5); }
  if (chiffres) for (let i = 1; i <= 12; i++) mot(g, String(i), x + sin(i * PI / 6) * r * .73, y - cos(i * PI / 6) * r * .73, r * .18);
  const ah = (t % 720) / 720 * T2, am = (t % 60) / 60 * T2;
  tr(g, [[x, y], [x + sin(ah) * r * .5, y - cos(ah) * r * .5]], rouge === 1 ? '#e2543b' : ENCRE, r * .075); tr(g, [[x, y], [x + sin(am) * r * .82, y - cos(am) * r * .82]], rouge === 2 ? '#e2543b' : ENCRE, r * .05); rd(g, x, y, r * .06, ENCRE);
}
// ---------- the key of a string or the wheel of a lens: a round knob one turns by sliding the finger up and down
const BOUTON = [505, 215, 62];
function molette(g, v, c) {
  const [x, y, r] = BOUTON; rd(g, x, y, r, c, true); for (let i = 0; i < 12; i++) { const a = v * 9 + i * PI / 6; rd(g, x + cos(a) * (r - 11), y + sin(a) * (r - 11), 4.5, 'rgba(29,35,64,.45)'); } rd(g, x, y, 15, '#fff8ec', 2);
  forme(g, [[x, y - r - 34], [x - 13, y - r - 14], [x + 13, y - r - 14]], ENCRE); forme(g, [[x, y + r + 34], [x - 13, y + r + 14], [x + 13, y + r + 14]], ENCRE);
}
const SUJETS = {
  feuille(g, x, y) { for (let i = -3; i <= 3; i++) for (let j = -3; j <= 3; j++) { const cx = x + i * 48 + (j & 1) * 24, cy = y + j * 42; forme(g, poly(cx, cy, 25, 6), ((i + j) & 1) ? '#9ed07c' : '#86c26a', 2); rd(g, cx + 6, cy - 4, 5, '#3e7d3a'); } tr(g, [[x - 150, y + 60], [x + 150, y - 50]], '#4d8f45', 9); },
  trace(g, x, y) { [[-46, 30, -.3], [52, -36, .25]].forEach(([dx, dy, a]) => { g.save(); g.translate(x + dx, y + dy); g.rotate(a); ov(g, 0, 18, 30, 24, '#5b3d24'); [[-32, -16], [-12, -34], [12, -34], [32, -16]].forEach(([u, v]) => ov(g, u, v, 10, 14, '#5b3d24')); g.restore(); }); }
};
// ---------- trouver: the marks (a shape, a number, a letter, a road sign) and the things that carry them
const FORMES = [(g, x, y, r, c) => rd(g, x, y, r, c, 2), (g, x, y, r, c) => bt(g, x - r * .85, y - r * .85, r * 1.7, r * 1.7, c, 2, 2), (g, x, y, r, c) => forme(g, poly(x, y + r * .15, r * 1.1, 3), c, 2), (g, x, y, r, c) => forme(g, etoile(x, y, r * 1.15), c, 2)];
const CLASSES = ['danger', 'interdit', 'oblige', 'info'];
const PANNEAU = {      // two true signs of each family: a bend and a crossroads, no vehicles and 30, turn right and straight on, parking and hospital
  danger(g, x, y, r, v) { forme(g, poly(x, y + r * .12, r * 1.12, 3), '#fffdf6'); g.lineWidth = r * .2; g.strokeStyle = '#d63a2f'; g.lineJoin = 'round'; g.stroke(); if (v) { tr(g, [[x - r * .22, y + r * .08], [x + r * .22, y + r * .48]], ENCRE, r * .13); tr(g, [[x + r * .22, y + r * .08], [x - r * .22, y + r * .48]], ENCRE, r * .13); } else { tr(g, [[x, y - r * .2], [x, y + r * .22]], ENCRE, r * .15); rd(g, x, y + r * .46, r * .09, ENCRE); } },
  interdit(g, x, y, r, v) { rd(g, x, y, r * .9, '#fffdf6'); g.lineWidth = r * .22; g.strokeStyle = '#d63a2f'; g.stroke(); if (v) mot(g, '30', x, y + 1, r * .78); },
  oblige(g, x, y, r, v) { rd(g, x, y, r, '#2f6fd0', 2); const f = v ? [[x, y - r * .6], [x - r * .38, y - r * .1], [x - r * .13, y - r * .1], [x - r * .13, y + r * .6], [x + r * .13, y + r * .6], [x + r * .13, y - r * .1], [x + r * .38, y - r * .1]] : [[x + r * .6, y], [x + r * .1, y - r * .38], [x + r * .1, y - r * .13], [x - r * .6, y - r * .13], [x - r * .6, y + r * .13], [x + r * .1, y + r * .13], [x + r * .1, y + r * .38]]; forme(g, f, '#fff'); },
  info(g, x, y, r, v) { bt(g, x - r * .9, y - r * .9, r * 1.8, r * 1.8, '#2f6fd0', r * .2, 2); mot(g, v ? 'H' : 'P', x, y + 2, r * 1.25, '#fff'); }
};
const DIT_CLASSE = { danger: 'Celui-ci est un triangle bordé de rouge : il annonce un danger.', interdit: 'Celui-ci est rond et bordé de rouge : il interdit.', oblige: 'Celui-ci est rond et bleu : il oblige.', info: 'Celui-ci est carré et bleu : il informe.' };
const FIN_CLASSE = { danger: 'Un triangle bordé de rouge annonce un danger.', interdit: 'Un rond bordé de rouge interdit.', oblige: 'Un rond bleu oblige.', info: 'Un carré bleu informe.' };
const CHERCHE = [{ danger: 'un panneau en triangle', interdit: 'un panneau rond et bordé de rouge', oblige: 'un panneau rond et bleu', info: 'un panneau carré et bleu' }, { danger: 'un panneau qui annonce un danger', interdit: 'un panneau qui interdit', oblige: 'un panneau qui oblige', info: 'un panneau qui informe' }];
// the mark of a thing: marque(g, it, x, y, r, e)
function marque(g, it, x, y, r, e) {
  if (it.cl) return PANNEAU[it.cl](g, x, y, r, it.var);
  if (e.genre === 'forme') return FORMES[it.v](g, x, y, r * .72, COUL[e.c]);
  mot(g, String(it.v), x, y + 2, e.genre === 'lettre' ? r * 1.5 : String(it.v).length > 1 ? r * 1.15 : r * 1.4);
}
const PORTEUR = {
  bornes(g, it, x, y, e) { bt(g, x - 26, y - 6, 52, 64, '#d63a2f', 10, true); bt(g, x - 33, y + 50, 66, 14, '#b02a22', 5, true); ov(g, x, y - 8, 30, 12, '#e2543b', true); rd(g, x, y - 20, 8, '#b02a22', 2); [-1, 1].forEach(s => bt(g, x + s * 26 - 8, y + 16, 16, 16, '#b02a22', 4, 2)); bt(g, x - 34, y - 88, 68, 58, '#fffdf6', 8, true); tr(g, [[x, y - 30], [x, y - 20]], ENCRE, 3); marque(g, it, x, y - 59, 22, e); if (it.tape) for (let i = 0; i < 5; i++) ov(g, x + 44 + i * 9, y + 24 + i * i * 2.2, 5, 7, '#6fb6ee', 1.5); },
  quais(g, it, x, y, e) { tr(g, [[x, y - 30], [x, y + 64]], '#56607c', 8); bt(g, x - 44, y - 92, 88, 66, '#2b4a86', 10, true); bt(g, x - 36, y - 84, 72, 50, '#fffdf6', 6); marque(g, it, x, y - 59, 22, e); },
  lettres(g, it, x, y, e) { bt(g, x - 38, y - 52, 76, 88, tourne(['#ffe2a8', '#cfe6ff', '#d8f0c8', '#ffd3d0'], it.i), 12, true); marque(g, it, x, y - 8, 30, e); },
  panneaux(g, it, x, y, e) { tr(g, [[x, y - 10], [x, y + 64]], '#8a93a8', 8); marque(g, it, x, y - 36, 38, e); }
};
const DECOR = { bornes: ['#dbeaf5', '#c9c2b6', 318], quais: ['#e9edf5', '#b9b2a6', 318], lettres: ['#f6ecd6', '#e3cfa6', 330], panneaux: ['#d7ecf7', '#b8d79a', 318] };
// ---------- ranger: the pictures of a story, one after the other
const main = (g, x, y, s = 1, c = '#f3c9a5') => { for (let i = 0; i < 4; i++) bt(g, x - 17 * s + i * 9 * s, y - 28 * s - (i === 1 || i === 2 ? 5 * s : 0), 7.5 * s, 24 * s, c, 4 * s, 2); bt(g, x - 18 * s, y - 10 * s, 36 * s, 30 * s, c, 8 * s, 2); ov(g, x - 21 * s, y + 2 * s, 6 * s, 11 * s, c, 2, -.5); };
const gouttes = (g, l) => l.forEach(([x, y]) => { forme(g, [[x, y - 9], [x - 5, y + 1], [x + 5, y + 1]], '#6fb6ee'); rd(g, x, y + 2, 5.2, '#6fb6ee'); });
const sol = (g, x, y) => bt(g, x - 34, y + 22, 68, 12, '#8a5a34', 5, 2);
const SUITES = {
  pain: [
    (g, x, y) => { tr(g, [[x, y + 32], [x, y - 12]], '#b98a2c', 4); for (let i = 0; i < 4; i++) [-1, 1].forEach(s => ov(g, x + s * 8, y - 8 - i * 8, 8, 4.5, '#e9b93a', 1.5, s * -.8)); ov(g, x, y - 38, 5, 8, '#e9b93a', 1.5); },
    (g, x, y) => { for (let i = 0; i < 9; i++) ov(g, x - 24 + (i % 3) * 24 + (floor(i / 3) % 2) * 6, y - 14 + floor(i / 3) * 15, 9, 5.5, '#e9b93a', 1.5, .5); },
    (g, x, y) => { forme(g, [[x - 26, y + 32], [x - 30, y - 14], [x - 18, y - 30], [x + 18, y - 30], [x + 30, y - 14], [x + 26, y + 32]], '#fbf6ea', 2.5); tr(g, [[x - 22, y - 18], [x + 22, y - 18]], ENCRE, 2); ov(g, x - 6, y - 38, 12, 5, '#fff', 1.5); ov(g, x + 8, y - 36, 9, 4, '#fff', 1.5); },
    (g, x, y) => { g.beginPath(); g.ellipse(x, y + 14, 30, 34, 0, PI, T2); trait(g, '#f3e2bd', 2.5); forme(g, [[x - 36, y + 12], [x + 36, y + 12], [x + 26, y + 34], [x - 26, y + 34]], '#c8642f', 2.5); },
    (g, x, y) => { ov(g, x, y + 6, 36, 24, '#c98742', 2.5); [-16, 0, 16].forEach(d => tr(g, [[x + d - 6, y - 6], [x + d + 6, y + 10]], '#f3dfb4', 5)); }
  ],
  plante: [
    (g, x, y) => { sol(g, x, y); ov(g, x, y + 8, 12, 8, '#8a6232', 2.5, -.3); },
    (g, x, y) => { sol(g, x, y); ov(g, x, y + 8, 12, 8, '#8a6232', 2.5, -.3); tr(g, [[x + 2, y + 2], [x + 6, y - 12]], '#6cae4f', 4); tr(g, [[x - 2, y + 14], [x - 8, y + 26]], '#fff8ec', 3); },
    (g, x, y) => { sol(g, x, y); tr(g, [[x, y + 22], [x, y - 16]], '#4f9d57', 4); [-1, 1].forEach(s => ov(g, x + s * 13, y - 18, 13, 7, '#6cae4f', 2, s * -.5)); },
    (g, x, y) => { sol(g, x, y); tr(g, [[x, y + 22], [x, y - 14]], '#4f9d57', 4); [-1, 1].forEach(s => ov(g, x + s * 12, y + 6, 11, 6, '#6cae4f', 2, s * -.5)); for (let i = 0; i < 5; i++) rd(g, x + cos(i * T2 / 5) * 11, y - 22 + sin(i * T2 / 5) * 11, 7.5, '#f6b6d0', 1.5); rd(g, x, y - 22, 6, '#f0b429', 1.5); },
    (g, x, y) => { sol(g, x, y); tr(g, [[x, y + 22], [x, y - 24], [x + 14, y - 30]], '#4f9d57', 4); [-1, 1].forEach(s => ov(g, x + s * 12, y + 8, 11, 6, '#6cae4f', 2, s * -.5)); rd(g, x + 14, y - 14, 15, '#e2543b', 2.5); forme(g, etoile(x + 14, y - 28, 7), '#4f9d57'); }
  ],
  mains: [
    (g, x, y) => { main(g, x, y + 12, .95); gouttes(g, [[x - 14, y - 32], [x + 2, y - 38], [x + 17, y - 30]]); },
    (g, x, y) => { main(g, x - 8, y + 10, .95); bt(g, x + 6, y - 38, 32, 20, '#f6a6c4', 8, 2.5); },
    (g, x, y) => { main(g, x - 12, y + 12, .8); main(g, x + 14, y + 12, .8); [[-20, -30, 8], [-2, -36, 11], [18, -30, 7], [30, -18, 5]].forEach(([u, v, r]) => rd(g, x + u, y + v, r, '#fff', 2)); },
    (g, x, y) => { main(g, x, y + 14, .95); bt(g, x - 26, y - 42, 34, 9, '#9aa3b8', 4, 2); [-4, 4].forEach(d => tr(g, [[x + d, y - 32], [x + d, y - 22]], '#6fb6ee', 4)); gouttes(g, [[x - 22, y + 34], [x + 22, y + 32]]); },
    (g, x, y) => { main(g, x - 10, y + 10, .9); bt(g, x - 2, y - 34, 34, 62, '#fffdf6', 5, 2.5); [-20, -4, 12].forEach(d => tr(g, [[x, y + d], [x + 30, y + d]], '#3f78cf', 4)); }
  ]
};
const NOMS = [['Marchand', 'Martin', 'Masson', 'Mercier', 'Meunier', 'Michel', 'Morel', 'Moulin'], ['Dubois', 'Dufour', 'Dumas', 'Dupont', 'Dupuis', 'Durand', 'Duval'], ['Barbier', 'Baron', 'Benoit', 'Bernard', 'Berger', 'Blanc', 'Bonnet']];
const GAMME = [262, 294, 330, 349, 392, 440, 494, 523];
const OBJET = {      // one thing on the shelf: (g, it, x, y the foot, e)
  livres(g, it, x, y) { bt(g, x - it.w / 2, y - it.h, it.w, it.h, it.c, 5, true); bt(g, x - it.w / 2 + 5, y - it.h + 10, it.w - 10, 8, 'rgba(255,255,255,.6)', 3); if (it.t) { g.save(); g.translate(x, y - it.h / 2 + 6); if (it.t.length > 1) g.rotate(-PI / 2); mot(g, it.t, 0, 1, it.t.length > 1 ? 21 : 34, '#fffdf6'); g.restore(); } },
  etapes(g, it, x, y, e) { g.save(); g.translate(x, y); g.scale(e.pas / 100, e.pas / 100); bt(g, -44, -96, 88, 96, '#fffdf6', 12, true); it.f(g, 0, -50); g.restore(); },
  lames(g, it, x, y) { const m = y - 128; bt(g, x - 21, m - it.h / 2, 42, it.h, it.c, 8, true); rd(g, x, m - it.h / 2 + 15, 4, ENCRE); rd(g, x, m + it.h / 2 - 15, 4, ENCRE); if (it.son > 0) { g.globalAlpha = it.son; rd(g, x, m, 34, 0, 4); g.globalAlpha = 1; } },
  wagons(g, it, x, y) { bt(g, x - 44, y - 64, 88, 52, it.c, 8, true); [-24, 24].forEach(d => { rd(g, x + d, y - 8, 11, '#3a4466', true); rd(g, x + d, y - 8, 3, '#fff8ec'); }); tr(g, [[x - 44, y - 22], [x - 56, y - 22]], ENCRE, 5); if (it.pts) for (let i = 0; i < it.v; i++) rd(g, x - 26 + (i % 3) * 26, y - 48 + floor(i / 3) * 20, 7.5, '#fffdf6', 2); else mot(g, String(it.v), x, y - 37, String(it.v).length > 3 ? 24 : 30, '#fffdf6'); }
};
const RAYON = { livres: ['#f3ead7', '#b9875a', 306], etapes: ['#eef3f8', '#d9c49a', 292], lames: ['#f6ecd6', '#d9b98a', 330], wagons: ['#dcecf7', '#b9b2a6', 306] };

export const GESTES = {
  // ----- a balance: the thing on the left, weights to put on the right until the beam is level
  peser: {
    neuf(d, n, k) { const M = n > 1 ? tourne([135, 85, 175, 65, 155, 35, 115, 165], k) : n ? tourne([70, 40, 90, 30, 80, 60], k) : tourne([3, 2, 4], k), P = n > 1 ? [100, 50, 20, 10, 5] : n ? [50, 20, 20, 10] : [1, 1, 1, 1, 1]; const e = { M, n: M, c: k % 5, pd: P.map((m, i) => ({ m, i, on: 0, x: 0, y: 0 })), a: -.28, v: 0, tenu: null, calme: 0, niv: n }; e.pd.forEach(p => { [p.x, p.y] = this.chez(e, p); }); return e; },
    chez: (e, p) => [300 - (e.pd.length - 1) * 38 + p.i * 76, 372], pose: e => e.pd.filter(p => p.on).reduce((s, p) => s + p.m, 0),
    plateau(e) { return [300 + 170 * cos(e.a), 96 + 170 * sin(e.a) + 104]; },
    bas(e, x, y) { const p = e.pd.map(p => [hypot(p.x - x, p.y - 14 - y), p]).sort((a, b) => a[0] - b[0])[0]; e.tenu = p[0] < 60 ? p[1] : null; if (e.tenu) { e.tenu.on = 0; e.tenu.x = x; e.tenu.y = y + 12; } },
    bouge(e, x, y) { if (e.tenu) { e.tenu.x = x; e.tenu.y = y + 12; } },
    haut(e, x, y) { if (!e.tenu) return; e.tenu.on = x > 360 && y < 330 ? 1 : 0; e.tenu = null; if (e.S) e.S.bruit('tape'); if (this.pose(e) > e.M) e.mot = 'Ton plateau descend : il y a trop de poids dessus. Enlèves-en un.'; },
    pas(e, dt) {
      const la = e.pd.filter(p => p.on), [rx, ry] = this.plateau(e), ec = e.niv ? 33 : 29; e.pd.forEach(p => { if (p === e.tenu) return; const j = la.indexOf(p), [tx, ty] = j < 0 ? this.chez(e, p) : [rx + (j - (la.length - 1) / 2) * ec, ry - 4], k = min(1, dt * 16); p.x += (tx - p.x) * k; p.y += (ty - p.y) * k; });
      const d = this.pose(e) - e.M, but = d ? sign(d) * (.1 + .18 * min(1, abs(d) / (e.M * .6))) : 0; e.v += ((but - e.a) * 30 - e.v * 5) * dt; e.a += e.v * dt; e.calme = !e.tenu && !d && abs(e.a) < .015 && abs(e.v) < .06 ? e.calme + dt : 0;
    },
    fait: e => e.calme > .4,
    aide(e, t) { const s = this.pose(e), [rx, ry] = this.plateau(e); if (s > e.M) { const p = e.pd.filter(p => p.on).sort((a, b) => b.m - a.m)[0]; return va([p.x, p.y - 14], this.chez(e, p), t); } const p = e.pd.filter(p => !p.on && p.m <= e.M - s).sort((a, b) => b.m - a.m)[0] || e.pd[0]; return va([p.x, p.y - 14], [rx, ry - 30], t); },
    dessin(g, e, t, d) {
      fond(g, '#fdf3dc', '#e7c58f', 340); const ca = cos(e.a), sa = sin(e.a), L = [300 - 170 * ca, 96 - 170 * sa], R = [300 + 170 * ca, 96 + 170 * sa];
      bt(g, 291, 96, 18, 236, '#8a6a4a', 6, true); bt(g, 236, 326, 128, 16, '#8a6a4a', 8, true); tr(g, [L, R], ENCRE, 13); tr(g, [L, R], '#c9a06a', 7); rd(g, 300, 96, 12, '#f0b429', true);
      [L, R].forEach(([x, y]) => { tr(g, [[x, y], [x - 64, y + 102]], ENCRE, 2); tr(g, [[x, y], [x + 64, y + 102]], ENCRE, 2); ov(g, x, y + 104, 80, 12, '#d8dde6', true); });
      CHOSES[d.chose](g, L[0], L[1] + 98, e.c); e.pd.forEach(p => { if (p !== e.tenu) poids(g, p, e.niv); }); if (e.tenu) poids(g, e.tenu, e.niv);
    } },
  // ----- the hands of a clock: the board says when the train leaves, the clock must say the same
  pendule: {
    neuf(d, n, k) {
      if (!n) { const h = tourne([3, 9, 6, 1, 10, 4, 7], k); return { c: h * 60, t: (((h + 2 + k % 4) % 12) + 1) * 60, niv: 0, petite: 1 }; }
      const [h, m] = n > 1 ? tourne([[17, 40], [14, 25], [19, 5], [16, 50], [21, 35], [13, 10], [18, 20], [15, 55]], k) : tourne([[8, 30], [9, 15], [7, 45], [10, 30], [8, 15], [11, 45], [9, 30], [7, 15]], k), c = h * 60 + m, t = n > 1 ? (h - 1) * 60 + [0, 30, 15][k % 3] : h * 60;
      return { c, t, niv: n, min: t - 120, max: t + 240, h: hm(c), h2: hm(c, true) };
    },
    bas(e, x, y) { e.tenu = !e.ok && hypot(x - 205, y - 210) < 165; e.ang = atan2(x - 205, 210 - y); if (e.tenu && e.petite) this.bouge(e, x, y); },
    bouge(e, x, y) { if (!e.tenu) return; const a = atan2(x - 205, 210 - y); if (e.petite) e.t = (round(((a / T2 * 12) + 12) % 12) || 12) * 60; else { e.t = borne(e.t + atan2(sin(a - e.ang), cos(a - e.ang)) / T2 * 60, e.min, e.max); e.ang = a; } },
    haut(e) { if (!e.tenu) return; e.tenu = false; if (!e.petite) e.t = round(e.t / 5) * 5; if (e.S) e.S.bruit('tape'); if ((e.t - e.c) % 720 === 0) { e.ok = 1; e.depuis = 0; } else e.mot = e.petite ? 'Pas encore pareil. Regarde où est la petite aiguille sur le tableau.' : 'Ta pendule dit ' + hm(e.t, e.niv < 2) + '. Le tableau dit ' + e.h + '.'; },
    pas(e, dt) { if (e.ok) e.depuis += dt; }, fait: e => e.ok && e.depuis > .3,
    aide(e, t) { const r = e.petite ? 62 : 102, a0 = e.petite ? (e.t % 720) / 720 * T2 : (e.t % 60) / 60 * T2, a1 = e.petite ? (e.c % 720) / 720 * T2 : a0 + borne((e.c - e.t) / 60, -.25, .25) * T2, k = va([0, 0], [1, 0], t)[0], a = a0 + (e.petite ? atan2(sin(a1 - a0), cos(a1 - a0)) : a1 - a0) * k; return [205 + sin(a) * r, 210 - cos(a) * r]; },
    dessin(g, e, t) {
      fond(g, '#e6eef8', '#c9c2b6', 352); cadran(g, 205, 210, 128, e.t, e.petite ? 1 : 2, true);
      bt(g, 392, 64, 180, 262, '#24304f', 14, true); mot(g, t('Départ'), 482, 98, 26, '#ffd76a'); tr(g, [[410, 120], [554, 120]], '#ffd76a', 2);
      if (e.petite) cadran(g, 482, 196, 56, e.c, 0, false); else mot(g, t(e.h), 482, 190, 46, '#ffd76a');
      bt(g, 440, 268, 70, 30, '#e2543b', 8, 2); bt(g, 492, 252, 22, 18, '#e2543b', 4, 2); [452, 476, 500].forEach(x => rd(g, x, 300, 8, '#fff8ec', 2)); rd(g, 540, 284, 13, e.ok ? '#58c46a' : '#e2543b', 2.5);
    } },
  // ----- a key or a wheel: one value, turned until two things agree (two strings sing the same note, a blurred picture gets sharp)
  ajuster: {
    neuf(d, n, k) { const c = tourne([.62, .35, .78, .45, .7, .28, .55], k), v = c > .5 ? c - .3 - al(k) * .15 : c + .3 + al(k) * .15; return { c, v, tol: [.09, .05, .03][n], amp: [0, 0], ph: 0, niv: n, corde: d.skin === 'corde', sujet: d.sujet, att: 0 }; },
    pince(e, i) { e.amp[i] = 1; if (e.S && e.S.note) e.S.note(196 * 2 ** (i ? e.v : e.c)); },
    bas(e, x, y) { if (e.ok) return; e.tenu = hypot(x - BOUTON[0], y - BOUTON[1]) < 105; if (!e.tenu && e.corde && x < 440) { if (abs(y - 125) < 45) this.pince(e, 0); else if (abs(y - 255) < 45) this.pince(e, 1); } },
    bouge(e, x, y, dx, dy) { if (e.tenu) e.v = borne(e.v - dy / 260, 0, 1); },
    haut(e) { if (!e.tenu) return; e.tenu = false; const d = e.v - e.c; if (e.corde) { this.pince(e, 0); e.att = .4; } if (abs(d) <= e.tol) { e.ok = 1; e.depuis = 0; } else e.mot = !e.corde ? 'C’est encore flou. Tourne la molette doucement, dans un sens, puis dans l’autre.' : d < 0 ? 'Ta corde sonne plus grave que l’autre : elle n’est pas assez tendue. Tourne la clé vers le haut.' : 'Ta corde sonne plus aigu que l’autre : elle est trop tendue. Tourne la clé vers le bas.'; },
    pas(e, dt) { e.ph += dt; e.amp = e.amp.map(a => a * exp(-dt * 1.5)); if (e.att > 0) { e.att -= dt; if (e.att <= 0) this.pince(e, 1); } if (e.ok) e.depuis += dt; }, fait: e => e.ok && e.depuis > .7,
    aide(e, t) { const [x, y] = BOUTON, s = sign(e.c - e.v) || 1; return va([x, y + s * 40], [x, y - s * 40], t); },
    dessin(g, e) {
      if (e.corde) {
        fond(g, '#f6ead2', '#d9b98a', 352); bt(g, 34, 70, 410, 240, '#b97a45', 20, true); [130, 220, 310, 400].forEach(x => tr(g, [[x, 72], [x, 308]], '#e8d9b8', 4)); rd(g, 58, 125, 9, '#f0b429', 2); rd(g, 58, 255, 9, '#3f78cf', 2);
        [[125, e.c, '#f0b429'], [255, e.v, '#6fa8ee']].forEach(([y, f, c], i) => { const l = []; for (let u = 0; u <= 1.001; u += .02) l.push([58 + u * 374, y + e.amp[i] * 15 * sin(PI * u) * sin(PI * u * (2 + round(f * 6))) * cos(e.ph * (26 + f * 30))]); tr(g, l, ENCRE, 7); tr(g, l, c, 4); });
        molette(g, e.v, '#e8e2d2'); tr(g, [[444, 255], [BOUTON[0] - BOUTON[2], 240]], ENCRE, 5);
        g.beginPath(); g.arc(240, 392, 56, PI, T2); trait(g, '#fffdf6', true); g.beginPath(); g.moveTo(240, 392); g.arc(240, 392, 54, -PI / 2 - e.tol * 3.2, -PI / 2 + e.tol * 3.2); g.closePath(); trait(g, '#9fdf9f'); const a = borne((e.v - e.c) * 3.2, -1.35, 1.35); tr(g, [[240, 392], [240 + sin(a) * 50, 392 - cos(a) * 50]], '#e2543b', 5); rd(g, 240, 392, 7, ENCRE);
      } else {
        fond(g, '#e9f3e6', '#c9d9b8', 352); rd(g, 215, 200, 170, '#2b3350', true); g.save(); g.beginPath(); g.arc(215, 200, 154, 0, T2); g.clip(); g.fillStyle = e.sujet === 'trace' ? '#c9a777' : '#dff0c8'; g.fillRect(40, 30, 350, 350);
        const d = abs(e.v - e.c), net = d <= e.tol, n = net ? 1 : 8; for (let i = 0; i < n; i++) { g.globalAlpha = net ? 1 : .2; SUJETS[e.sujet](g, 215 + (net ? 0 : cos(i * T2 / n) * (8 + d * 110)), 200 + (net ? 0 : sin(i * T2 / n) * (8 + d * 110))); } g.globalAlpha = 1; g.restore(); rd(g, 215, 200, 154, 0, 4);
        molette(g, e.v, '#c9d1e2');
      }
      if (e.ok) coche(g, 412, 58);
    } },
  // ----- the right one among several: the same drawing for the smallest, a number one reads (sometimes in the language of the city), a letter, a road sign
  trouver: {
    neuf(d, n, k, o = {}) {
      const e = { niv: n, decor: d.decor, faux: 0, c: k % 5 }, N = [4, 6, 8][n]; let l;
      if (d.decor === 'panneaux') { const s = CLASSES[k % 4], v = (k >> 2) % 2; e.genre = 'panneau'; l = CLASSES.map(cl => ({ cl, var: n ? 0 : cl === s ? v : (v + CLASSES.indexOf(cl)) % 2 })); if (n) CLASSES.filter(cl => n > 1 || cl !== s).slice(0, N - 4).forEach(cl => l.push({ cl, var: 1 })); l.forEach(q => { q.bon = q.cl === s; }); if (n) { e.x = CHERCHE[n - 1][s]; e.plus = FIN_CLASSE[s]; } else e.modele = l.find(q => q.bon); }
      else if (d.decor === 'lettres') { e.genre = 'lettre'; const P = n > 1 ? 'DBPQHNUA' : n ? 'AEGRBNTDMLFH' : 'AOSTMXELRB', s = P[k % P.length], r = n > 1 ? [...P] : mele([...P].filter(c => c !== s), k).slice(0, N - 1).concat(s); l = r.map(c => ({ v: n ? c.toLowerCase() : c, bon: c === s })); e.x = s; e.y = n ? s.toLowerCase() : s; e.modele = { v: s }; }
      else if (!n) { e.genre = 'forme'; l = [0, 1, 2, 3].map(v => ({ v, bon: v === k % 4 })); e.c = (k >> 2) % 5; e.modele = l[k % 4]; }
      else {
        e.genre = 'nombre'; let s, r; if (n > 1) { const [a, b, c] = tourne([[4, 7, 2], [3, 8, 5], [2, 9, 6], [5, 6, 3], [6, 9, 4], [3, 7, 8]], k >> 1); r = [a * 10 + b, b * 10 + a, a * 11, b * 11, a * 10 + c, c * 10 + a, b * 10 + c, c * 10 + b]; s = r[k % 2]; } else { s = tourne([7, 3, 11, 5, 9, 2, 12, 6, 4, 8, 10], k); r = mele([1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12].filter(v => v !== s), k).slice(0, N - 1).concat(s); }
        l = r.map(v => ({ v, bon: v === s })); e.n = s; const L = o.ville && o.ville !== o.page && nombre(s, o.ville) ? o.ville : null;
        if (L) { e.dit = nombre(s, L); e.voix = LANGUE[L][1]; e.plus = '« ' + e.dit + ' » veut dire ' + s + ' en ' + LANGUE[L][0] + '.'; } else if (n > 1) e.dit = floor(s / 10) + ' dizaines et ' + s % 10 + ' unités'; else e.dit = nombre(s, o.page) || nombre(s, 'fr');
      }
      const col = N > 6 ? 4 : N > 4 ? 3 : 4, lig = Math.ceil(N / col), haut = 120, bas = 392, h = (bas - haut) / lig; e.it = mele(l, k + 3).map((q, i) => Object.assign(q, { i, x: 300 + (i % col - (col - 1) / 2) * (520 / col) + (lig > 1 ? (floor(i / col) ? .2 : -.2) * 520 / col : 0), y: haut + h * (floor(i / col) + .5) + (lig > 1 ? 14 : 4), s: lig > 1 ? .82 : 1.15, non: 0 })); return e;
    },
    bas(e, x, y) {
      if (e.ok) return; if (y < 104) { if (e.dit && e.voix && e.S) e.S.dire(e.dit, e.voix); return; }
      const q = e.it.map(q => [hypot(q.x - x, q.y - 12 * q.s - y), q]).sort((a, b) => a[0] - b[0])[0]; if (q[0] > 78) return; const it = q[1];
      if (it.bon) { e.ok = 1; e.depuis = 0; it.tape = 1; return; } it.non = .5; e.faux++; if (e.S) e.S.bruit('non');
      e.mot = e.modele && !e.niv ? 'Ce n’est pas le même dessin. Regarde bien le modèle, en haut.' : e.genre === 'panneau' ? DIT_CLASSE[it.cl] : e.genre === 'lettre' ? 'Ici, c’est « ' + it.v + ' ». On cherche « ' + e.y + ' », la minuscule de « ' + e.x + ' ».' : 'Ici, c’est le ' + it.v + '. On cherche le ' + e.n + '.';
    },
    pas(e, dt) { e.it.forEach(q => { q.non = max(0, q.non - dt); }); if (e.ok) e.depuis += dt; }, fait: e => e.ok && e.depuis > .3,
    aide(e, t) { const b = e.it.find(q => q.bon); return e.faux > 1 ? [b.x + 8, b.y + 10 + sin(t * T2) * 6] : [300 + 90 + sin(t * T2) * 6, 64]; },
    dessin(g, e, t) {
      const D = DECOR[e.decor]; fond(g, D[0], D[1], D[2]);
      if (e.modele) { bt(g, 252, 8, 96, 92, '#fffdf6', 14, true); marque(g, e.modele, 300, 54, e.genre === 'panneau' ? 34 : 30, e); }
      else { const txt = e.voix !== undefined ? e.dit : t(e.x || e.dit);      /* a word of the city stays as it is */ g.font = '800 30px "Baloo 2", system-ui, sans-serif'; const w = min(560, max(150, g.measureText(txt).width + 70)); bt(g, 300 - w / 2, 14, w, 72, '#fffdf6', 24, true); forme(g, [[300 - 16, 85], [300 + 16, 85], [300, 106]], '#fffdf6'); tr(g, [[300 - 16, 86], [300, 106], [300 + 16, 86]], ENCRE, 3); mot(g, txt, 300, 51, g.measureText(txt).width > 480 ? 24 : 30); }
      e.it.forEach(q => { g.save(); g.translate(q.x + (q.non ? sin(q.non * 50) * 7 : 0), q.y); g.scale(q.s, q.s); PORTEUR[e.decor](g, q, 0, 0, e); if (q.tape) coche(g, 38, -84, 1.1); g.restore(); });
    } },
  // ----- pour, and stop in time: water for the plant that is thirsty, milk up to the right line
  verser: {
    neuf(d, n, k) {
      if (d.skin === 'pichet') { const e = { niv: n, pichet: 1, c: k % 3, s: [500, 120], chez: [500, 120], verse: -1, calme: 0 }; let c; if (!n) c = tourne([.5, .72, .3, .6, .4], k); else if (n < 2) { const q = tourne([2, 4, 1, 3], k); c = q * .2; e.x = ['un quart de litre', 'un demi-litre', 'trois quarts de litre', 'un litre'][q - 1]; } else { e.n = tourne([750, 300, 450, 650, 150, 850, 550, 350], k); c = e.n / 1250; } e.C = [{ x: 290, niv: 0, c, tol: [.06, .035, .022][n], soif: 1 }]; return e; }
      const N = n > 1 ? 4 : 3, a = k % N, b = n > 1 ? (a + 1 + (floor(k / 4) % 3)) % 4 : -1, cs = n > 1 ? (k % 2 ? [.45, .75] : [.75, .45]) : [n ? tourne([.6, .5, .7], k) : .6];
      return { niv: n, c: k % 5, s: [70, 70], chez: [70, 70], verse: -1, calme: 0, C: Array.from({ length: N }, (_, i) => { const soif = i === a || i === b, c = soif ? cs[i === a ? 0 : 1] : .6 + al(k * 3 + i) * .12; return { x: 300 + (i - (N - 1) / 2) * (N > 3 ? 118 : 140) + 20, niv: soif ? .08 : c, c, tol: soif ? [.25, .13, .1][n] : 1, soif, vig: soif ? 0 : 1, sou: 0, fl: (k + i) % 4 }; }) };
    },
    bec: e => e.s[0] + (e.pichet ? -52 : 50),
    bas(e, x, y) { e.tenu = hypot(x - e.s[0], y - e.s[1]) < 75; if (e.tenu) e.s = [x, y]; else if (e.pichet && abs(x - 290) < 80 && y > 100) { e.C[0].niv = max(0, e.C[0].niv - .06); e.calme = 0; if (e.S) e.S.bruit('tape'); } },
    bouge(e, x, y) { if (e.tenu) e.s = [x, y]; },
    haut(e) {
      if (!e.tenu) return; e.tenu = false; const C = e.C[0]; if (!e.pichet || !e.a_verse) return; e.a_verse = 0; const d = C.niv - C.c; if (abs(d) <= C.tol) return;
      const ml = round(C.niv * 125) * 10; e.mot = e.niv > 1 ? (d > 0 ? 'Il y a à peu près ' + ml + ' millilitres : c’est trop. Touche le pichet pour en reverser un peu.' : 'Il y a à peu près ' + ml + ' millilitres : il en faut ' + e.n + '.') : d > 0 ? 'C’est au-dessus du trait. Touche le pichet pour en reverser un peu.' : 'Pas encore au trait : verse encore un peu.';
    },
    pas(e, dt) {
      if (!e.tenu) e.s = e.s.map((v, i) => v + (e.chez[i] - v) * min(1, dt * 9)); const b = this.bec(e); e.verse = e.tenu && e.s[1] < (e.pichet ? 175 : 205) ? e.C.findIndex(C => abs(b - C.x) < (e.pichet ? 60 : 46)) : -1;
      e.C.forEach((C, i) => {
        if (i === e.verse) { e.a_verse = 1; C.niv += (e.pichet ? .3 : .34) * dt; if (!C.soif && !C.dit) { C.dit = 1; e.mot = 'Celle-ci n’avait pas soif : ses feuilles sont droites, sa terre est foncée. Ce qui est en trop coule dans la soucoupe.'; } if (C.niv > 1) { C.niv = 1; if (e.pichet) e.mot = 'Le pichet est plein ! Touche-le pour en reverser un peu.'; } if (!e.pichet && C.soif && C.niv > C.c + C.tol && !C.trop) { C.trop = 1; e.mot = 'Trop d’eau ! Ce qui est en trop coule dans la soucoupe.'; } }
        else if (!e.pichet) { const m = C.soif ? C.c + C.tol * .7 : C.c; if (C.niv > m) { C.niv = max(m, C.niv - .16 * dt); C.sou = min(1, C.sou + dt * .8); } }
        if (!e.pichet) C.vig += (borne(C.niv / .4, 0, 1) - C.vig) * min(1, dt * 1.6);
      });
      e.calme = !e.tenu && e.C.every(C => !C.soif || abs(C.niv - C.c) <= C.tol) ? e.calme + dt : 0;
    },
    fait: e => e.calme > .5,
    aide(e, t) { const C = e.C.find(C => C.soif && abs(C.niv - C.c) > C.tol) || e.C[0]; return va(e.chez, [C.x - (e.pichet ? -52 : 50), e.pichet ? 80 : 110], t); },
    dessin(g, e, t) {
      const [sx, sy] = e.s, b = this.bec(e), coule = e.verse >= 0;
      if (e.pichet) {
        fond(g, '#eef3f8', '#d9c49a', 352); const C = e.C[0], y0 = 340, h = 230; bt(g, 230, y0 - h - 12, 120, h + 12, '#d3e6f1', 10, true); g.beginPath(); g.arc(356, 200, 42, -PI / 2, PI / 2); g.lineWidth = 12; g.strokeStyle = ENCRE; g.stroke(); g.lineWidth = 6; g.strokeStyle = '#d3e6f1'; g.stroke();
        if (C.niv > .004) bt(g, 233, y0 - h * C.niv, 114, h * C.niv - 3, '#fffdf6', 6); if (C.niv > .004) tr(g, [[234, y0 - h * C.niv], [346, y0 - h * C.niv]], '#b9b09a', 2.5);
        if (!e.niv) tr(g, [[226, y0 - h * C.c], [354, y0 - h * C.c]], '#e2543b', 6);
        else if (e.niv < 2) ['¼', '½', '¾', '1 L'].forEach((m, i) => { const y = y0 - h * (i + 1) * .2; tr(g, [[232, y], [270, y]], ENCRE, 3); mot(g, m, 276, y, 20, ENCRE, 'left'); });
        else for (let i = 1; i <= 10; i++) { const y = y0 - h * i * .08; tr(g, [[232, y], [i % 2 ? 252 : 268, y]], ENCRE, i % 2 ? 2 : 3); if (i % 2 === 0) mot(g, String(i * 100), 274, y, 17, ENCRE, 'left'); }
        if (coule) tr(g, [[b, sy + 18], [b, y0 - h * C.niv]], '#fffdf6', 9);
        g.save(); g.translate(sx, sy); g.rotate(coule ? -1.25 : e.tenu ? -.5 : 0); bt(g, -24, -30, 48, 86, '#fffdf6', 10, true); bt(g, -13, -56, 26, 30, '#fffdf6', 6, true); bt(g, -15, -64, 30, 12, COUL[e.c], 4, 2); bt(g, -24, 4, 48, 26, COUL[e.c], 0, 2); g.restore();
        if (e.calme > .5) coche(g, 186, 110);
      } else {
        fond(g, '#eef6e4', '#d9c49a', 352);
        e.C.forEach(C => {
          const x = C.x, v = C.vig; ov(g, x, 346, 50, 9, '#c9793f', 2.5); if (C.sou > 0) ov(g, x, 345, 44 * C.sou, 5, '#6fb6ee');
          const c = mel('#c9ad48', '#4f9d57', v), hy = 262 - 50 - v * 34, hx = x - (1 - v) * 30; tr(g, [[x, 262], [x - (1 - v) * 6, 262 - 34 - v * 10], [hx, hy]], mel('#9a9a4a', '#4f9d57', v), 5);
          [[.35, -1], [.6, 1], [.82, -1]].forEach(([u, s]) => { const lx = x + (hx - x) * u, ly = 262 + (hy - 262) * u, a = s * (.5 - (1 - v) * 1.55); ov(g, lx + s * 17 * cos(a), ly - 17 * sin(a * s) * 1, 19, 8, c, 2, -a); });
          if (C.fl % 2 === 0) { for (let i = 0; i < 5; i++) rd(g, hx + cos(i * T2 / 5) * 10, hy + sin(i * T2 / 5) * 10 + (1 - v) * 8, 7, COUL[C.fl], 1.5); rd(g, hx, hy + (1 - v) * 8, 6, '#f0b429', 1.5); } else ov(g, hx, hy - 6, 9, 15, c, 2);
          forme(g, [[x - 44, 262], [x + 44, 262], [x + 34, 342], [x - 34, 342]], '#d9824a', true); ov(g, x, 262, 44, 9, mel('#d2b07a', '#5b3d24', C.niv / .6), 2.5);
          bt(g, x + 38, 270, 13, 68, '#fffdf6', 6, 2); bt(g, x + 40, 336 - 64 * C.niv, 9, 64 * C.niv, '#6fb6ee', 4); if (e.niv && C.soif) tr(g, [[x + 34, 336 - 64 * C.c], [x + 55, 336 - 64 * C.c]], '#e2543b', 5);
          if (C.soif && abs(C.niv - C.c) <= C.tol && v > .8) coche(g, x - 30, 236, .8);
        });
        if (coule) for (let i = 0; i < 4; i++) tr(g, [[b + i * 5 - 7, sy + 26], [b + i * 4 - 6, 250]], '#6fb6ee', 3);
        g.save(); g.translate(sx, sy); g.rotate(coule ? .55 : 0); bt(g, -30, -22, 56, 48, COUL[e.c], 10, true); forme(g, [[24, 6], [56, -22], [62, -14], [26, 22]], COUL[e.c], true); ov(g, 60, -19, 8, 5, '#fffdf6', 2, .7); g.beginPath(); g.arc(-8, -24, 20, PI, T2); g.lineWidth = 6; g.strokeStyle = ENCRE; g.stroke(); g.restore();
      }
    } },
  // ----- put in order: books on a shelf, the pictures of a story, the bars of a xylophone, the wagons of a train
  ranger: {
    neuf(d, n, k) {
      const D = d.decor; let l;
      if (D === 'livres') l = !n ? [0, 1, 2].map(v => ({ v, h: 84 + v * 44, w: 54 })) : n < 2 ? (s => [0, 2, 3, 6].map(j => ({ v: s + j, t: String.fromCharCode(65 + s + j), h: 130 + al(k + j) * 40, w: 54 })))((k * 5) % 20) : mele(tourne(NOMS, k), k).slice(0, 5).sort().map((t, v) => ({ v, t, h: 168 + al(k + v) * 16, w: 46 }));
      else if (D === 'etapes') l = (n > 1 ? [0, 1, 2, 3, 4] : n ? tourne([[0, 1, 2, 4], [0, 2, 3, 4], [0, 1, 3, 4], [1, 2, 3, 4], [0, 1, 2, 3]], k) : tourne([[0, 2, 4], [0, 1, 4], [0, 3, 4], [1, 2, 4], [0, 2, 3]], k)).map(v => ({ v, f: SUITES[d.suite][v] }));
      else if (D === 'lames') l = (n > 1 ? [0, 1, 2, 3, 4, 5, 6, 7] : n ? tourne([[0, 1, 2, 3, 4], [0, 2, 4, 5, 7], [1, 3, 4, 6, 7]], k) : tourne([[0, 4, 7], [0, 2, 5], [2, 4, 7], [0, 3, 6]], k)).map(v => ({ v, h: 206 - v * 17, f: GAMME[v], son: 0 }));
      else l = (n > 1 ? tourne([[1010, 1100, 1001, 990, 1090], [2500, 2050, 2005, 5200, 2250], [909, 990, 1009, 919, 999], [7007, 7070, 7700, 777, 7077], [3030, 3300, 3003, 330, 3330], [4100, 4010, 4001, 1400, 4110]], k) : n ? tourne([[12, 21, 8, 30], [45, 54, 9, 40], [17, 71, 70, 7], [26, 62, 60, 16], [38, 83, 33, 80], [19, 91, 9, 90]], k) : tourne([[1, 2, 3], [2, 3, 5], [1, 3, 4], [2, 4, 6]], k)).map(v => ({ v, pts: !n }));
      l.forEach((q, i) => { q.c = D === 'lames' ? '#e0a95a' : COUL[(i * 2 + k) % 5]; });
      const it = desordre(l, k + 1, q => q.v), N = it.length, pas = D === 'wagons' ? 94 : min(D === 'etapes' ? 138 : 112, 520 / N), x0 = D === 'wagons' ? 158 + 94 * (5 - N) / 2 : 300 - (N - 1) / 2 * pas;
      return { niv: n, decor: D, it, xs: it.map((_, i) => x0 + i * pas), pas, y: RAYON[D][2], tenu: -1, coups: 0, regle: Array.isArray(d.regle) ? d.regle[min(n, d.regle.length - 1)] : d.regle, joue: -1 };
    },
    range: e => e.it.every((q, i) => !i || e.it[i - 1].v < q.v), ou: (e, x) => e.xs.map((v, i) => [abs(v - x), i]).sort((a, b) => a[0] - b[0])[0][1],
    bas(e, x, y) { if (e.ok || y < 70) return; const i = this.ou(e, x); if (abs(e.xs[i] - x) > e.pas * .6) return; e.tenu = i; e.p = [x, y]; e.d0 = [x - e.xs[i], y - e.y]; e.dist = 0; },
    bouge(e, x, y, dx, dy) { if (e.tenu >= 0) { e.p = [x, y]; e.dist += hypot(dx, dy); } },
    haut(e) {
      const i = e.tenu; if (i < 0) return; e.tenu = -1; const j = this.ou(e, e.p[0] - e.d0[0]);
      if (e.dist < 10 || j === i) { const q = e.it[i]; if (q.f > 0) { q.son = 1; if (e.S && e.S.note) e.S.note(q.f); } return; }
      [e.it[i], e.it[j]] = [e.it[j], e.it[i]]; e.coups++; if (e.S) e.S.bruit('tape'); if (this.range(e)) { e.ok = 1; e.depuis = 0; } else if (e.coups > 1 && e.coups % 2 === 0) e.mot = e.regle;
    },
    pas(e, dt) { e.it.forEach(q => { if (q.son > 0) q.son = max(0, q.son - dt * 2); }); if (!e.ok) return; e.depuis += dt; if (e.decor === 'lames') { const i = floor(e.depuis / .22); if (i > e.joue && i < e.it.length) { e.joue = i; e.it[i].son = 1; if (e.S && e.S.note) e.S.note(e.it[i].f); } } },
    fait: e => e.ok && e.depuis > (e.decor === 'lames' ? e.it.length * .22 + .2 : .5),
    aide(e, t) { const tri = e.it.slice().sort((a, b) => a.v - b.v), i = e.it.findIndex((q, i) => q !== tri[i]), j = e.it.indexOf(tri[i]), y = e.y - (e.decor === 'lames' ? 128 : 44); return i < 0 ? [300, 200] : va([e.xs[j], y], [e.xs[i], y], t); },
    dessin(g, e) {
      const D = e.decor, R = RAYON[D]; fond(g, R[0], R[1], R[2]);
      if (D === 'livres') { bt(g, 20, R[2], 560, 16, '#8a5a34', 5, true); bt(g, 20, 60, 14, 262, '#8a5a34', 5, true); bt(g, 566, 60, 14, 262, '#8a5a34', 5, true); }
      if (D === 'lames') { tr(g, [[30, R[2] - 52], [570, R[2] - 96]], '#8a5a34', 12); tr(g, [[30, R[2] - 204], [570, R[2] - 160]], '#8a5a34', 12); }
      if (D === 'wagons') { tr(g, [[0, R[2] + 2], [600, R[2] + 2]], '#56607c', 5); const dx = e.ok ? 16 * (1 - exp(-e.depuis * 2)) : 0; if (e.ok) [0, 1, 2].forEach(i => rd(g, 34 + dx - i * 16, R[2] - 112 - i * 22 - (e.depuis * 30) % 22, 9 + i * 4, 'rgba(255,255,255,.85)', 1.5)); g.save(); g.translate(dx, 0); bt(g, 14, R[2] - 74, 86, 62, '#e2543b', 10, true); bt(g, 58, R[2] - 106, 42, 40, '#e2543b', 8, true); bt(g, 66, R[2] - 98, 26, 20, '#cfe6ff', 4, 2); bt(g, 24, R[2] - 96, 16, 24, '#3a4466', 4, 2); [34, 80].forEach(x => { rd(g, x, R[2] - 8, 12, '#3a4466', true); rd(g, x, R[2] - 8, 3, '#fff8ec'); }); g.restore(); }
      const tri = e.niv ? null : e.it.slice().sort((a, b) => a.v - b.v);
      e.it.forEach((q, i) => { if (i === e.tenu) return; const dx = D === 'wagons' && e.ok ? 16 * (1 - exp(-e.depuis * 2)) : 0, saut = e.ok && D !== 'wagons' && D !== 'lames' ? -abs(sin(max(0, e.depuis * 9 - i * .6))) * 12 * max(0, 1 - e.depuis) : 0; OBJET[D](g, q, e.xs[i] + dx, e.y + saut, e); if (tri && tri[i] === q && !e.ok) rd(g, e.xs[i], e.y + 34, 7, '#58c46a', 2); });
      if (e.tenu >= 0) { g.globalAlpha = .92; OBJET[D](g, e.it[e.tenu], e.p[0] - e.d0[0], e.p[1] - e.d0[1] - 10, e); g.globalAlpha = 1; }
      if (e.ok) coche(g, 560, 40);
    } }
};

const ESP = t => String(t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (?=\d{3}(?!\d))/g, '$1\u202f');
export function avants({ carte, $, Son, age, niveau, tr: t = x => x, jouer, fermer, gagner, fois, dedans, ville, page }) {
  let n = 0;
  const pour = (lieu, jeu) => (TACHES[lieu] || {})[jeu] || null, choix = (l, n) => Array.isArray(l) ? l[min(n, l.length - 1)] : l;
  const remplir = (s, e) => String(s).replace(/\{=?(n2|h2|n|h|x|y)\}/g, (m, c) => e[c] === undefined ? m : e[c]);
  // k: how many times this very task was met, when one wants a given one (the robot) ; otherwise the journal counts
  function ouvrir(lieu, j, k) {
    const d = pour(lieu, j.d); if (!d) return null; const G = GESTES[d.g], niv = min(2, niveau()), moi = ++n, cle = lieu + '.' + j.d, pl = page(), vl = PARLE[ville()] || null;
    if (k === undefined) k = fois(cle); const e = G.neuf(d, niv, k, { ville: vl, page: pl }); e.S = Son; let fini = false, dit = '', touche = 0, temps = 0, dernier = 0, avant = performance.now();
    carte({ nom: j.titre, texte: remplir(choix(d.dit, niv), e), dessin: '<canvas class="dessinGens geste avant" width="' + W + '" height="' + H + '" role="img"></canvas>', suite: [['Jouer', () => jouer(j)], [dedans() ? 'Regarder les autres' : 'Plus tard', fermer, true]] });
    const cv = $('carte').querySelector('canvas.avant'), g = cv.getContext('2d'), z = min(2, window.devicePixelRatio || 1); cv.width = W * z; cv.height = H * z; cv.setAttribute('aria-label', j.titre); cv.dataset.geste = d.g; cv.dataset.lieu = lieu;
    const ecrire = s => { $('texte').textContent = ESP(s); if (age() < 9) Son.dire(s); };
    const suivre = () => { if (fini) return; if (G.fait(e)) { fini = true; cv.dataset.fait = '1'; Son.bruit('juste'); ecrire(remplir(choix(d.fin, niv), e) + (e.plus ? ' ' + e.plus : '')); if (j.mot && !$('carte').querySelector('.note.avant')) { const p = document.createElement('p'); p.className = 'note avant'; p.textContent = ESP(j.mot); cv.after(p); } gagner('avant-' + d.g + '-' + niv); } else if (e.mot && e.mot !== dit) { dit = e.mot; cv.dataset.mot = dit; ecrire(dit); } };
    const ou = q => { const r = cv.getBoundingClientRect(); return [(q.clientX - r.left) / r.width * W, (q.clientY - r.top) / r.height * H]; }; let id = null, px = 0, py = 0;
    const bas = (x, y) => { px = x; py = y; touche++; dernier = temps; if (!fini && G.bas) G.bas(e, x, y); suivre(); }, bouge = (x, y) => { dernier = temps; if (!fini && G.bouge) G.bouge(e, x, y, x - px, y - py); px = x; py = y; }, haut = () => { if (!fini && G.haut) G.haut(e, px, py); suivre(); };
    cv.addEventListener('pointerdown', q => { if (id !== null) return; id = q.pointerId; try { cv.setPointerCapture(id); } catch (x) { /* gone already */ } bas(...ou(q)); q.preventDefault(); });
    cv.addEventListener('pointermove', q => { if (q.pointerId === id) bouge(...ou(q)); });
    const fin = q => { if (q.pointerId !== id) return; id = null; haut(); }; cv.addEventListener('pointerup', fin); cv.addEventListener('pointercancel', fin);
    const pas = dt => { temps += dt; G.pas(e, dt); suivre(); };
    const dessin = () => { g.setTransform(z, 0, 0, z, 0, 0); g.clearRect(0, 0, W, H); g.globalAlpha = 1; g.setLineDash([]); G.dessin(g, e, t, d); if (!fini && id === null && (!touche ? temps > 1.2 : temps - dernier > 6)) { const [x, y] = G.aide(e, temps * .4 % 1); g.globalAlpha = .8; rd(g, x, y, 17, '#fff8ec', true); rd(g, x, y, 28, 0, 2); bt(g, x - 9, y, 18, 40, '#fff8ec', 9, true); rd(g, x, y, 15, '#fff8ec'); g.globalAlpha = 1; } };
    const boucle = () => { if (moi !== n || !cv.isConnected || $('carte').hidden) return; const m = performance.now(), dt = min(.05, (m - avant) / 1000); avant = m; pas(dt); dessin(); requestAnimationFrame(boucle); }; dessin(); requestAnimationFrame(boucle);
    if (e.dit && e.voix && age() >= 9) setTimeout(() => { if (moi === n && !fini) Son.dire(e.dit, e.voix); }, 900);
    // for the robot: the state, the finger without a screen, time that runs at once
    return { e, d, k, niv, cv, get fait() { return fini; }, bas(x, y) { bas(x, y); dessin(); }, bouge(x, y) { bouge(x, y); dessin(); }, haut() { haut(); dessin(); }, avance(s) { for (; s > 0; s -= .03) pas(.03); dessin(); } };
  }
  return { pour, ouvrir };
}
