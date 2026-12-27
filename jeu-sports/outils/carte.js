// node jeu-sports/outils/carte.js : écrit ../carte.js, les terres en un seul tracé (Natural Earth, domaine public, par jeu-tour-du-monde/monde.js). Longitude et latitude en degrés, le nord en haut.
'use strict';
const fs = require('fs'), path = require('path'), w = {}; new Function('window', fs.readFileSync(path.join(__dirname, '../../jeu-tour-du-monde/monde.js'), 'utf8'))(w);
let d = '';
// Douglas-Peucker : on enlève les points qui ne changent presque rien (un demi-degré) ; un contour fermé se coupe en deux
function plus(l, tol) { if (l.length < 3) return l; const a = l[0], b = l[l.length - 1], n = Math.hypot(b[0] - a[0], b[1] - a[1]); let m = 0, k = 0; l.forEach((p, i) => { const e = n ? Math.abs((b[0] - a[0]) * (a[1] - p[1]) - (a[0] - p[0]) * (b[1] - a[1])) / n : Math.hypot(p[0] - a[0], p[1] - a[1]); if (e > m) { m = e; k = i; } }); return m <= tol ? [a, b] : plus(l.slice(0, k + 1), tol).slice(0, -1).concat(plus(l.slice(k), tol)); }
w.MONDE.forEach(p => p[2].forEach(a => {
  const l = []; for (let i = 0; i < a.length; i += 2) l.push([a[i] / 10 + 180, 90 - a[i + 1] / 10]);
  // une terre à cheval sur le bord (180°) : on la déroule, et on la dessine aussi un tour plus loin
  for (let i = 1; i < l.length; i++) { while (l[i][0] - l[i - 1][0] > 180) l[i][0] -= 360; while (l[i][0] - l[i - 1][0] < -180) l[i][0] += 360; }
  const x = l.map(q => q[0]), y = l.map(q => q[1]); if (Math.min(...y) > 148 || Math.max(...x) - Math.min(...x) < 0.9 && Math.max(...y) - Math.min(...y) < 0.9) return;      // ni Antarctique, ni miettes
  const bouts = Math.min(...x) < 0 ? [0, 360] : Math.max(...x) > 360 ? [0, -360] : [0], mi = l.length >> 1; bouts.forEach(tour => { let av = null; d += plus(l.slice(0, mi + 1), 0.45).concat(plus(l.slice(mi), 0.45)).map(q => { const t = [q[0] + tour, q[1]].map(v => v.toFixed(1).replace(/\.0$/, '')).join(' '); if (t === av) return ''; const r = (av ? 'L' : 'M') + t; av = t; return r; }).join('') + 'Z'; });
}));
fs.writeFileSync(path.join(__dirname, '../carte.js'), '/* Écrit par outils/carte.js : ne pas modifier à la main. Terres : Natural Earth 1:110m, domaine public. x = longitude + 180, y = 90 - latitude. */\nwindow.CarteSports = "' + d + '";\n'); console.log(d.length);
