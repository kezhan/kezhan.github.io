// J'apprends à dessiner — « Sur du papier » : on dessine sur une vraie feuille, on la prend en photo, on la cadre ; le jeu blanchit la feuille,
// regarde l'ensemble et donne des points selon ce qu'il peut vraiment mesurer (place, couleurs ou gris, détails, traits). Il ne juge pas si c'est beau et le dit.
// Tout se passe sur l'appareil : aucune image n'est envoyée. Plus tard : Gemini, avec l'accord d'un parent (outils-jeux/tickets/H12.md).
(function () {
'use strict';
var SUJETS = [
  { id: 'maison', nom: 'Ma maison', ico: 'maison', idees: ['la porte et les fenêtres', 'le toit et la cheminée', 'ce qu’il y a autour'] },
  { id: 'chat', nom: 'Un chat', ico: 'chat', idees: ['les oreilles et les moustaches', 'les quatre pattes et la queue', 'l’endroit où il dort'] },
  { id: 'fleur', nom: 'Un jardin', ico: 'fleur', idees: ['trois fleurs différentes', 'les tiges et les feuilles', 'un petit animal caché'] },
  { id: 'camion', nom: 'Un camion', ico: 'camion', idees: ['les roues et les phares', 'la personne qui conduit', 'la route'] },
  { id: 'famille', nom: 'Ma famille', ico: 'appeler', idees: ['les mains et les cheveux', 'les habits de chacun', 'ce que vous faites ensemble'] },
  { id: 'oiseau', nom: 'Un oiseau', ico: 'oiseau', idees: ['le bec et les yeux', 'les plumes des ailes', 'le ciel ou l’arbre'] },
  { id: 'doudou', nom: 'Mon doudou', ico: 'doudou', idees: ['sa tête et ses oreilles', 'la couleur de son ventre', 'son endroit préféré'] },
  { id: 'gateau', nom: 'Un gâteau géant', ico: 'gateau', idees: ['plusieurs étages', 'des fruits et des bougies', 'ceux qui vont le manger'] },
  { id: 'velo', nom: 'Un vélo', ico: 'velo', idees: ['deux roues bien rondes', 'le guidon et les pédales', 'le chemin'] },
  { id: 'objet', nom: 'Un objet devant toi', ico: 'pomme', idees: ['sa forme, regardée longtemps', 'le côté clair et le côté sombre', 'son ombre sur la table'] },
  { id: 'reve', nom: 'Un pays inventé', ico: 'plan', idees: ['un animal qui n’existe pas', 'une drôle de maison', 'quelqu’un qui arrive'] },
  { id: 'libre', nom: 'Ce que tu veux', ico: 'bulle', idees: ['ton idée, en grand', 'ce qu’il y a autour', 'un détail qui surprend'] }
];
var CRITERES = {
  place: { nom: 'La place', bien: 'Tu as bien rempli ta feuille.', idee: 'Dessine plus grand, ou ajoute ce qu’il y a autour.' },
  couleurs: { nom: 'Les couleurs', bien: 'Tes couleurs, ou tes gris, sont bien variés.', idee: 'Ajoute une couleur, ou un gris plus foncé pour l’ombre.' },
  details: { nom: 'Les détails', bien: 'Il y a plein de choses à regarder.', idee: 'Ajoute de petites choses : des yeux, des feuilles, des boutons.' },
  traits: { nom: 'Les traits', bien: 'Tes traits se voient très bien.', idee: 'Repasse les traits importants, en appuyant un peu plus.' }
};

/* ───── la photo : des calculs, sans page, pour pouvoir les vérifier ───── */
// la feuille : la plus grande tache claire et peu colorée ; ses quatre coins, de 0 à 1 (haut gauche, haut droite, bas droite, bas gauche)
function coins(d, w, h) {
  var n = w * h, g = new Uint8Array(n), hist = new Array(256).fill(0), i, x, y, somme = 0, sB = 0, wB = 0, max = 0, seuil = 128;
  for (i = 0; i < n; i++) { var r = d[4 * i], v = d[4 * i + 1], b = d[4 * i + 2], hi = Math.max(r, v, b), lo = Math.min(r, v, b); g[i] = Math.max(0, hi - 1.1 * (hi - lo)); hist[g[i]]++; somme += g[i]; }
  for (i = 0; i < 256; i++) { wB += hist[i]; if (!wB || wB === n) continue; sB += i * hist[i]; var e = wB * (n - wB) * Math.pow(sB / wB - (somme - sB) / (n - wB), 2); if (e > max) { max = e; seuil = i; } }
  var vu = new Uint8Array(n), mieux = null, taille = 0; for (var s = 0; s < n; s++) { if (vu[s] || g[s] <= seuil) continue; var pile = [s], l = 0, c = [[1e9], [-1e9], [-1e9], [-1e9]]; vu[s] = 1;
    while (pile.length) { i = pile.pop(); l++; x = i % w; y = (i - x) / w; if (x + y < c[0][0]) c[0] = [x + y, x, y]; if (x - y > c[1][0]) c[1] = [x - y, x, y]; if (x + y > c[2][0]) c[2] = [x + y, x, y]; if (y - x > c[3][0]) c[3] = [y - x, x, y];
      if (x && !vu[i - 1] && g[i - 1] > seuil) { vu[i - 1] = 1; pile.push(i - 1); } if (x < w - 1 && !vu[i + 1] && g[i + 1] > seuil) { vu[i + 1] = 1; pile.push(i + 1); } if (y && !vu[i - w] && g[i - w] > seuil) { vu[i - w] = 1; pile.push(i - w); } if (y < h - 1 && !vu[i + w] && g[i + w] > seuil) { vu[i + w] = 1; pile.push(i + w); } }
    if (l > taille) { taille = l; mieux = c; } }
  var tout = [[.02, .02], [.98, .02], [.98, .98], [.02, .98]]; if (!mieux) return tout; var q = mieux.map(function (c) { return [c[1] / (w - 1), c[2] / (h - 1)]; }), a = aire(q);
  return a < .2 || a > .95 || !convexe(q) || taille / n < a * .55 ? tout : q;
}
function aire(q) { var a = 0; q.forEach(function (p, i) { var s = q[(i + 1) % 4]; a += p[0] * s[1] - s[0] * p[1]; }); return Math.abs(a) / 2; }
function convexe(q) { return q.every(function (p, i) { var b = q[(i + 1) % 4], c = q[(i + 2) % 4]; return (b[0] - p[0]) * (c[1] - b[1]) - (b[1] - p[1]) * (c[0] - b[0]) > .002; }); }
// redresser : du carré unité vers le quadrilatère
function perspective(q) {
  var x0 = q[0][0], y0 = q[0][1], x1 = q[1][0], y1 = q[1][1], x2 = q[2][0], y2 = q[2][1], x3 = q[3][0], y3 = q[3][1], dx1 = x1 - x2, dx2 = x3 - x2, sx = x0 - x1 + x2 - x3, dy1 = y1 - y2, dy2 = y3 - y2, sy = y0 - y1 + y2 - y3, det = dx1 * dy2 - dx2 * dy1, g = (sx * dy2 - dx2 * sy) / det, h = (dx1 * sy - sx * dy1) / det;
  var a = x1 - x0 + g * x1, b = x3 - x0 + h * x3, d = y1 - y0 + g * y1, e = y3 - y0 + h * y3; return function (u, v) { var w = g * u + h * v + 1; return [(a * u + b * v + x0) / w, (d * u + e * v + y0) / w]; };
}
function redresse(src, w, h, q, grand) { // q en pixels
  var L = function (a, b) { return Math.hypot(a[0] - b[0], a[1] - b[1]); }, l = (L(q[0], q[1]) + L(q[3], q[2])) / 2, H = (L(q[0], q[3]) + L(q[1], q[2])) / 2, k = grand / Math.max(l, H), W2 = Math.max(8, Math.round(l * k)), H2 = Math.max(8, Math.round(H * k)), o = new Uint8ClampedArray(W2 * H2 * 4), f = perspective(q);
  for (var y = 0; y < H2; y++) for (var x = 0; x < W2; x++) { var p = f((x + .5) / W2, (y + .5) / H2), X = Math.max(0, Math.min(w - 1.001, p[0])), Y = Math.max(0, Math.min(h - 1.001, p[1])), i = Math.floor(X), j = Math.floor(Y), a = X - i, b = Y - j, s = 4 * (j * w + i), t = 4 * (y * W2 + x); for (var c = 0; c < 3; c++) o[t + c] = (src[s + c] * (1 - a) + src[s + 4 + c] * a) * (1 - b) + (src[s + 4 * w + c] * (1 - a) + src[s + 4 * w + 4 + c] * a) * b; o[t + 3] = 255; }
  return { d: o, w: W2, h: H2 };
}
// blanchir : la couleur du papier se lit par carreaux (la partie claire de chacun), puis chaque point est divisé par le papier à cet endroit
function blanchit(im) {
  var N = 14, d = im.d, w = im.w, h = im.h, pap = [0, 1, 2].map(function () { return new Float32Array(N * N); }), lum = new Float32Array(N * N), i, j, c, x, y, k;
  for (j = 0; j < N; j++) for (i = 0; i < N; i++) { var l = []; for (y = Math.floor(j * h / N); y < (j + 1) * h / N; y += 3) for (x = Math.floor(i * w / N); x < (i + 1) * w / N; x += 3) { k = 4 * (Math.min(h - 1, y) * w + Math.min(w - 1, x)); l.push([d[k] + d[k + 1] + d[k + 2], k]); }
    l.sort(function (a, b) { return b[0] - a[0]; }); var m = l.slice(Math.floor(l.length * .04), Math.max(1, Math.ceil(l.length * .2))); if (!m.length) m = l; for (c = 0; c < 3; c++) pap[c][j * N + i] = m.reduce(function (s, p) { return s + d[p[1] + c]; }, 0) / m.length; lum[j * N + i] = (pap[0][j * N + i] + pap[1][j * N + i] + pap[2][j * N + i]) / 3; }
  // un carreau tout colorié n'a plus de papier : il prend celui de ses voisins clairs
  var med = Array.prototype.slice.call(lum).sort(function (a, b) { return a - b; })[Math.floor(N * N * .7)], sain = function (k) { var a = pap[0][k], b = pap[1][k], e = pap[2][k], hi = Math.max(a, b, e); return lum[k] > med * .72 && hi - Math.min(a, b, e) < hi * .24; }, bons = []; for (k = 0; k < N * N; k++) if (sain(k)) bons.push(k);
  if (bons.length) { var neuf = pap.map(function (p) { return Float32Array.from(p); }); for (k = 0; k < N * N; k++) { if (sain(k)) continue; var sw = 0, sc = [0, 0, 0]; bons.forEach(function (b) { var u = 1 / (Math.pow(b % N - k % N, 2) + Math.pow(Math.floor(b / N) - Math.floor(k / N), 2)); u *= u; sw += u; for (c = 0; c < 3; c++) sc[c] += pap[c][b] * u; }); for (c = 0; c < 3; c++) neuf[c][k] = sc[c] / sw; } pap = neuf; }
  var o = new Uint8ClampedArray(d.length); for (y = 0; y < h; y++) { var Y = Math.max(0, Math.min(N - 1.001, (y + .5) / h * N - .5)), J = Math.floor(Y), b = Y - J; for (x = 0; x < w; x++) { var X = Math.max(0, Math.min(N - 1.001, (x + .5) / w * N - .5)), I = Math.floor(X), a = X - I, z = J * N + I, t = 4 * (y * w + x), v = [];
    for (c = 0; c < 3; c++) { var p = (pap[c][z] * (1 - a) + pap[c][z + 1] * a) * (1 - b) + (pap[c][z + N] * (1 - a) + pap[c][z + N + 1] * a) * b; v[c] = Math.min(1, d[t + c] / Math.max(30, p)); }
    var g = (v[0] + v[1] + v[2]) / 3; for (c = 0; c < 3; c++) { var r = g + (v[c] - g) * 1.35; r = (r - .12) / .8; o[t + c] = 255 * Math.max(0, Math.min(1, r)); } o[t + 3] = 255; } }
  return { d: o, w: w, h: h };
}
// ce que l'on peut mesurer sur la feuille blanchie ; exigence : 0,6 pour un petit, 1 pour un grand. Chaque note va de 0 à 3.
function regarde(im, exigence) {
  var w = im.w, h = im.h, d = im.d, pas = Math.max(1, Math.floor(Math.max(w, h) / 320)), W = Math.floor(w / pas), H = Math.floor(h / pas), e = new Uint8Array(W * H), teintes = {}, gris = [0, 0, 0], encre = 0, noir = 0, x, y, i, N = 10, cases = new Uint16Array(N * N), bords = new Uint16Array(N * N), G = new Float32Array(W * H);
  var bx = Math.round(W * .035), by = Math.round(H * .035); for (y = by; y < H - by; y++) for (x = bx; x < W - bx; x++) { var r = 0, v = 0, b = 0, q = 0; for (var u = 0; u < pas; u += 2) for (var t = 0; t < pas; t += 2) { var k = 4 * ((y * pas + u) * w + x * pas + t); r += d[k]; v += d[k + 1]; b += d[k + 2]; q++; } r /= 255 * q; v /= 255 * q; b /= 255 * q;
    var hi = Math.max(r, v, b), lo = Math.min(r, v, b), s = hi - lo, g = (r + v + b) / 3; i = y * W + x; G[i] = g; if (g > .9 && s < .14) continue; e[i] = 1; encre++; noir += 1 - lo; cases[Math.floor(y * N / H) * N + Math.floor(x * N / W)]++;
    if (s > .2) { var a = hi === r ? ((v - b) / s + 6) % 6 : hi === v ? (b - r) / s + 2 : (r - v) / s + 4, n = Math.round(a * 1.5) % 9; if (n <= 1 && hi < .62) n = 'brun'; teintes[n] = (teintes[n] || 0) + 1; } else gris[g < .3 ? 0 : g < .58 ? 1 : 2]++; }
  for (y = by + 1; y < H - by; y++) for (x = bx + 1; x < W - bx; x++) { i = y * W + x; if (Math.abs(G[i] - G[i - 1]) > .16 || Math.abs(G[i] - G[i - W]) > .16) bords[Math.floor(y * N / H) * N + Math.floor(x * N / W)]++; }
  var aireU = (W - 2 * bx) * (H - 2 * by), part = encre / aireU, pleines = 0, riches = 0, parCase = aireU / (N * N); for (i = 0; i < N * N; i++) { if (cases[i] > parCase * .012) pleines++; if (bords[i] > parCase * .085) riches++; }
  var nT = Object.keys(teintes).filter(function (k) { return teintes[k] > Math.max(aireU * .0012, encre * .015); }).length, nG = gris.filter(function (n) { return n > encre * .1; }).length, fort = encre ? noir / encre : 0, z = exigence || 1;
  var note = function (v, l) { return l.filter(function (s) { return v >= s * z; }).length; };
  return { vide: part < .0025, part: part, cases: pleines, riches: riches, teintes: nT, gris: nG, fort: fort, notes: { place: note(pleines, [18, 44, 72]), couleurs: Math.max(note(nT, [1, 3.4, 5.8]), Math.min(2, nG - 1) + (nG === 3 && riches > 34 * z ? 1 : 0)), details: note(riches, [10, 30, 52]), traits: note(fort, [.3, .42, .54]) } };
}
function flou(d, w, h) { // le plus fort changement entre voisins : une photo nette a des bords francs
  var l = []; for (var y = 2; y < h - 2; y += 2) for (var x = 2; x < w - 2; x += 2) { var i = 4 * (y * w + x) + 1; l.push(Math.abs(4 * d[i] - d[i - 8] - d[i + 8] - d[i - 8 * w] - d[i + 8 * w])); } l.sort(function (a, b) { return b - a; }); return l[Math.floor(l.length * .004)] || 0;
}
function points(n) { var s = n.place + n.couleurs + n.details + n.traits; return 3 + Math.round(s / 12 * 7); }
// l'empreinte : 16 carreaux sur 16, comparés à leur moyenne ; deux photos de la même feuille se ressemblent
function empreinte(im) { var N = 16, c = new Float32Array(N * N), n = new Float32Array(N * N), m = 0, i; for (var y = 0; y < im.h; y += 2) for (var x = 0; x < im.w; x += 2) { i = Math.floor(y * N / im.h) * N + Math.floor(x * N / im.w); var k = 4 * (y * im.w + x); c[i] += im.d[k] + im.d[k + 1] + im.d[k + 2]; n[i]++; } for (i = 0; i < N * N; i++) { c[i] /= n[i]; m += c[i] / (N * N); } var t = ''; for (i = 0; i < N * N; i += 4) { var v = 0; for (var j = 0; j < 4; j++) v = v * 2 + (c[i + j] < m - 6 ? 1 : 0); t += v.toString(16); } return t; }
function ecart(a, b) { if (a.length !== b.length) return 999; var n = 0; for (var i = 0; i < a.length; i++) { var x = parseInt(a[i], 16) ^ parseInt(b[i], 16); while (x) { n += x & 1; x >>= 1; } } return n; }
window.Papier = { SUJETS: SUJETS, CRITERES: CRITERES, coins: coins, convexe: convexe, perspective: perspective, redresse: redresse, blanchit: blanchit, regarde: regarde, flou: flou, points: points, empreinte: empreinte, ecart: ecart };
if (typeof document === 'undefined') return;

/* ───── ce que partage la page « Sur une vraie feuille » du cahier d'écriture (jeu-ecriture/feuille.js) ───── */
// un fichier d'image devient un canevas, pas plus grand que maxi
function ouvre(f, maxi, oui, non) { var url = URL.createObjectURL(f), im = new Image(); im.onerror = function () { URL.revokeObjectURL(url); non(); }; im.onload = function () { var k = Math.min(1, maxi / Math.max(im.naturalWidth, im.naturalHeight)), c = document.createElement('canvas'); c.width = Math.max(2, Math.round(im.naturalWidth * k)); c.height = Math.max(2, Math.round(im.naturalHeight * k)); c.getContext('2d', { willReadFrequently: true }).drawImage(im, 0, 0, c.width, c.height); URL.revokeObjectURL(url); oui(c); }; im.src = url; }
function petit(c, g) { var k = g / Math.max(c.width, c.height), p = document.createElement('canvas'); p.width = Math.round(c.width * k); p.height = Math.round(c.height * k); var x = p.getContext('2d', { willReadFrequently: true }); x.drawImage(c, 0, 0, p.width, p.height); return { d: x.getImageData(0, 0, p.width, p.height).data, w: p.width, h: p.height }; }
function toile(im) { var c = document.createElement('canvas'); c.width = im.w; c.height = im.h; c.getContext('2d').putImageData(new ImageData(im.d, im.w, im.h), 0, 0); return c; }
// les quatre ronds à poser sur les coins : E.src (le canevas) et E.q (les coins) ; rend la fonction qui montre une nouvelle photo
function Cadreur(E) {
  var $ = function (i) { return document.getElementById(i); };
  function poseCoins() { $('contour').setAttribute('points', E.q.map(function (p) { return p[0] * 100 + ',' + p[1] * 100; }).join(' ')); Array.prototype.forEach.call(document.querySelectorAll('.coin'), function (c, i) { c.style.left = E.q[i][0] * 100 + '%'; c.style.top = E.q[i][1] * 100 + '%'; }); }
  Array.prototype.forEach.call(document.querySelectorAll('.coin'), function (c, i) { var pris = false; function va(x, y) { var n = E.q.map(function (p) { return p.slice(); }); n[i] = [Math.max(0, Math.min(1, x)), Math.max(0, Math.min(1, y))]; if (convexe(n) && aire(n) > .03) { E.q = n; poseCoins(); } }
    c.onpointerdown = function (e) { pris = true; c.setPointerCapture(e.pointerId); e.preventDefault(); }; c.onpointermove = function (e) { if (!pris) return; var r = $('cadre').getBoundingClientRect(); va((e.clientX - r.left) / r.width, (e.clientY - r.top) / r.height); }; c.onpointerup = c.onpointercancel = function () { pris = false; };
    c.onkeydown = function (e) { var v = { ArrowLeft: [-.01, 0], ArrowRight: [.01, 0], ArrowUp: [0, -.01], ArrowDown: [0, .01] }[e.key]; if (v) { e.preventDefault(); va(E.q[i][0] + v[0], E.q[i][1] + v[1]); } }; });
  return function () { var p = petit(E.src, 260), v = $('photo'); E.q = coins(p.d, p.w, p.h); v.width = E.src.width; v.height = E.src.height; v.getContext('2d').drawImage(E.src, 0, 0); $('cadre').style.aspectRatio = E.src.width + ' / ' + E.src.height; $('cadre').style.setProperty('--r', E.src.width / E.src.height); poseCoins(); };
}
// la feuille redressée, bord rogné d'un cheveu
function feuille(E, grand) { var c = E.src, d = c.getContext('2d').getImageData(0, 0, c.width, c.height).data; return redresse(d, c.width, c.height, E.q.map(function (p, i) { var o = E.q[(i + 2) % 4]; return [(p[0] + (o[0] - p[0]) * .012) * (c.width - 1), (p[1] + (o[1] - p[1]) * .012) * (c.height - 1)]; }), grand); }
Object.assign(window.Papier, { ouvre: ouvre, petit: petit, toile: toile, Cadreur: Cadreur, feuille: feuille });
if (!document.getElementById('sujets')) return;

var D = window.Dessins, JR = window.Joueurs, $ = function (i) { return document.getElementById(i); }, CLE = 'atelier-du-peintre-1-journal', MAXI = 80, PAR_JOUR = 3;
var qui = JR && JR.actif && JR.actif(), moi = qui ? qui.id : 'seul', J; try { J = JSON.parse(localStorage.getItem(CLE)); } catch (e) { J = null; } if (!J || typeof J !== 'object' || Array.isArray(J)) J = {}; if (!Array.isArray(J.vus)) J.vus = []; J.vus = J.vus.filter(function (v) { return v && typeof v.e === 'string' && isFinite(v.p); });
function noter() { try { localStorage.setItem(CLE, JSON.stringify(J)); } catch (e) { /* mémoire pleine */ } }
function typo(t) { return String(t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
function dire(t) { if (J.muet || !window.speechSynthesis) return; try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; u.rate = .93; var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); u.voice = v.filter(function (x) { return /FR/.test(x.lang); })[0] || v[0] || null; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } }
/* la base du navigateur : les images y ont la place qu'il faut */
function base(mode, f) { return new Promise(function (oui, non) { var r; try { r = indexedDB.open('dessins-papier', 1); } catch (e) { non(e); return; } r.onupgradeneeded = function () { r.result.createObjectStore('dessins', { keyPath: 'id' }).createIndex('qui', 'qui'); }; r.onerror = function () { non(r.error); }; r.onsuccess = function () { var b = r.result, t = b.transaction('dessins', mode), q = f(t.objectStore('dessins')); t.oncomplete = function () { b.close(); oui(q && q.result); }; t.onerror = t.onabort = function () { b.close(); non(t.error); }; }; }); }
var tous = function () { return base('readonly', function (s) { return s.index('qui').getAll(moi); }).then(function (l) { return l.sort(function (a, b) { return b.id - a.id; }); }); };

var E = { sujet: null, suite: null, src: null, q: null, r: null }, mot = '';
function ecran(n) { ['sujets', 'papier', 'cadrage', 'bilan', 'galerie'].forEach(function (k) { $(k).hidden = k !== n; }); document.body.dataset.ecran = n; window.scrollTo(0, 0); if (window.speechSynthesis) speechSynthesis.cancel(); }
function parle(t) { mot = t; dire(t); }
function sujets() { ecran('sujets'); E.suite = null; mot = 'Prends une feuille et des crayons. Que vas-tu dessiner ?'; $('liste').innerHTML = SUJETS.map(function (s, i) { return '<button type="button" class="sujet" data-i="' + i + '">' + D.un(s.ico) + '<b>' + typo(s.nom) + '</b></button>'; }).join(''); Array.prototype.forEach.call($('liste').children, function (b) { b.onclick = function () { papier(SUJETS[+b.dataset.i]); }; }); }
function papier(s) { E.sujet = s; ecran('papier'); $('pTitre').textContent = typo(s.nom); $('pImage').innerHTML = D.un(s.ico); $('idees').innerHTML = s.idees.map(function (t) { return '<li>' + typo(t) + '</li>'; }).join(''); $('alerte').textContent = ''; parle(s.nom + '. Dessine sur ta feuille, prends ton temps. Tu peux ajouter : ' + s.idees.join(', ') + '. Quand tu as fini, prends ton dessin en photo.'); }

/* la photo arrive */
function recoit(input) { var f = input.files && input.files[0]; input.value = ''; if (!f) return; $('alerte').textContent = 'Je regarde ta photo…'; ouvre(f, 1500, function (c) { E.src = c; cadre(); }, function () { alerte('Je n’arrive pas à ouvrir cette image. Reprends la photo.'); }); }
function alerte(t) { $('alerte').textContent = typo(t); parle(t); }
var cadreur = Cadreur(E);
function cadre() { ecran('cadrage'); $('alerte').textContent = ''; cadreur(); parle('Mets les quatre ronds sur les coins de ta feuille.'); }

function regardeTout() {
  $('cadreOk').disabled = true; $('cadreOk').textContent = 'Je regarde…'; setTimeout(function () {
    $('cadreOk').disabled = false; $('cadreOk').textContent = 'C’est bien cadré'; var brut = feuille(E, 1100), net = blanchit(brut);
    var f = JR && JR.difficulte && JR.difficulte(), z = !f ? .8 : f < 5.5 ? .6 : f < 7 ? .72 : f < 9 ? .86 : 1, r = regarde(net, z), p = petit(toile(brut), 500);
    if (r.vide) { papier(E.sujet); alerte('Je ne vois presque pas de trait. Mets la feuille près d’une fenêtre, ou appuie un peu plus sur le crayon.'); return; }
    if (flou(p.d, p.w, p.h) < 26) { papier(E.sujet); alerte('La photo est un peu floue. Tiens la tablette à deux mains et reprends-la.'); return; }
    juge(brut, net, r);
  }, 60);
}
function juge(brut, net, r) {
  var p = points(r.notes), e = empreinte(net), jour = new Date().toDateString(), avant = E.suite ? E.suite.p : 0, deja = 0, anciens = J.vus.filter(function (v) { return ecart(v.e, e) <= 14; }); anciens.forEach(function (v) { deja = Math.max(deja, v.p); });
  var payes = J.vus.filter(function (v) { return v.j === jour && v.g > 0 && v.n; }).length, neuf = !avant && !deja, gagne = neuf ? payes >= PAR_JOUR ? 0 : p : avant ? Math.max(0, p - Math.max(avant, deja)) : 0;      // une feuille déjà vue ne gagne que si l'enfant dit qu'il l'a complétée
  J.vus.push({ e: e, p: Math.max(p, avant, deja), j: jour, g: gagne, n: neuf ? 1 : 0 }); J.vus = J.vus.slice(-300); noter();
  if (gagne && qui && JR.mouvement) { var x = JR.mouvement(moi, gagne, 'jeu', 'Dessin sur papier : ' + E.sujet.nom, { j: 'jeu-dessin' }); if (x && JR.annoncer) JR.annoncer(JR.actif(), x.p, x.habit || 0); }
  var id = E.suite ? E.suite.id : Date.now(), img = toile(net).toDataURL('image/jpeg', .86), o = toile(brut).toDataURL('image/jpeg', .8), fiche = { id: id, qui: moi, sujet: E.sujet.id, nom: E.sujet.nom, d: Date.now(), net: img, brut: o, notes: r.notes, p: Math.max(p, avant) }; E.r = fiche;
  montre(fiche, gagne, neuf ? (payes >= PAR_JOUR ? 'Trois dessins ont déjà gagné des points aujourd’hui. Celui-ci est gardé.' : '') : gagne ? 'Tu l’as rendu plus riche !' : 'Je connais déjà ce dessin. Ajoute quelque chose sur ta feuille : elle peut encore gagner des points.');
  tous().then(function (l) { if (!l.some(function (f) { return f.id === id; }) && l.length >= MAXI) throw new Error('pleine'); return base('readwrite', function (s) { return s.put(fiche); }); }).then(function () { E.suite = null; }, function (x) { $('garde').textContent = typo(x && x.message === 'pleine' ? 'La galerie est pleine. Enlève un dessin, ou enregistre celui-ci en image.' : 'Je n’ai pas pu le ranger dans la galerie. Enregistre-le en image.'); });
}
function etoiles(n) { return '<span class="etoiles" role="img" aria-label="' + n + ' sur 3">' + [1, 2, 3].map(function (i) { return '<svg viewBox="0 0 24 24" class="' + (i <= n ? 'or' : '') + '" aria-hidden="true"><path d="M12 2.5l2.9 6.2 6.8.8-5 4.7 1.3 6.7-6-3.3-6 3.3 1.3-6.7-5-4.7 6.8-.8z"/></svg>'; }).join('') + '</span>'; }
function montre(f, gagne, note) {
  ecran('bilan'); var l = Object.keys(CRITERES), n = f.notes, haut = l.slice().sort(function (a, b) { return n[b] - n[a]; })[0], bas = l.slice().sort(function (a, b) { return n[a] - n[b]; })[0], idee = n[bas] >= 3 ? 'Et si tu dessinais la suite de l’histoire ?' : CRITERES[bas].idee;
  $('avantApres').innerHTML = '<img src="' + f.net + '" alt="Ton dessin, feuille blanchie">'; $('voir').textContent = 'Voir la photo'; $('voir').onclick = function () { var i = $('avantApres').firstChild, b = i.src === f.net; i.src = b ? f.brut : f.net; this.textContent = b ? 'Voir la feuille blanchie' : 'Voir la photo'; };
  $('gagne').textContent = gagne ? '+ ' + gagne : ''; $('gagne').hidden = !gagne; $('bTitre').textContent = typo(f.nom); $('notes').innerHTML = l.map(function (k) { return '<li><b>' + CRITERES[k].nom + '</b>' + etoiles(n[k]) + '</li>'; }).join('');
  $('bien').textContent = typo(CRITERES[haut].bien); $('idee').textContent = typo(idee); $('garde').textContent = typo(note || ''); $('garde').hidden = false; parle(CRITERES[haut].bien + ' ' + (gagne ? 'Tu gagnes ' + gagne + ' points. ' : '') + 'Une idée : ' + idee);
  $('mieux').onclick = function () { E.suite = f; var s = SUJETS.filter(function (x) { return x.id === f.sujet; })[0] || SUJETS[SUJETS.length - 1]; papier(s); $('alerte').textContent = typo('Ajoute ce que tu veux sur ta feuille, puis reprends la photo.'); };
  $('enregistre').onclick = function () { var a = document.createElement('a'); a.href = f.net; a.download = 'mon-dessin-' + new Date(f.d).toISOString().slice(0, 10) + '.jpg'; document.body.appendChild(a); a.click(); a.remove(); };
  var o = $('ote'); o.textContent = 'Enlever'; o.classList.remove('sur'); o.onclick = function () { if (!o.classList.contains('sur')) { o.classList.add('sur'); o.textContent = 'Enlever pour toujours ?'; return; } base('readwrite', function (s) { return s.delete(f.id); }).then(galerie, galerie); };
}
function galerie() { ecran('galerie'); E.suite = null; $('mur').innerHTML = ''; mot = 'Voici tes dessins sur papier.'; tous().then(function (l) { $('vide').hidden = l.length > 0; $('mur').innerHTML = l.map(function (f, i) { return '<button type="button" class="tableau" data-i="' + i + '"><img alt="" src="' + f.net + '"><b></b></button>'; }).join(''); Array.prototype.forEach.call($('mur').children, function (b, i) { b.lastChild.textContent = l[i].nom; b.onclick = function () { E.sujet = SUJETS.filter(function (x) { return x.id === l[i].sujet; })[0] || SUJETS[0]; montre(l[i], 0, new Date(l[i].d).toLocaleDateString('fr-FR', { day: 'numeric', month: 'long' })); }; }); }, function () { $('vide').hidden = false; $('vide').textContent = typo('Ce navigateur ne peut pas garder d’images. Enregistre tes dessins en image.'); }); }

$('prendre').onchange = function () { recoit(this); }; $('choisir').onchange = function () { recoit(this); }; $('cadreOk').onclick = regardeTout; $('reprendre').onclick = function () { papier(E.sujet); };
$('versMur').onclick = galerie; $('autre').onclick = sujets; $('dessine').onclick = sujets; $('retour').onclick = function (e) { if ($('sujets').hidden) { e.preventDefault(); sujets(); } };
$('son').onclick = function () { J.muet = !J.muet; noter(); $('son').setAttribute('aria-pressed', !!J.muet); if (J.muet && window.speechSynthesis) speechSynthesis.cancel(); }; $('son').setAttribute('aria-pressed', !!J.muet); $('dis').onclick = function () { if (J.muet) $('son').click(); dire(mot); }; window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
sujets();
})();
