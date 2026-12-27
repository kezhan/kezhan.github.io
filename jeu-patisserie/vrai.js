// La petite pâtisserie — « Le vrai gâteau » : cinq vraies recettes, du début à la fin. On choisit la quantité (la moitié, la recette, le double), on pèse sur une vraie balance,
// on casse les œufs, on mélange, on règle le four, on calcule l'heure, on partage ; et la fiche s'imprime pour la faire à la maison avec un adulte.
// Quantités et cuissons vérifiées : outils-jeux/sources.md, « jeu-patisserie ». Tout est ouvert ; une erreur explique et l'on continue.
(function () {
'use strict';
/* f : les quantités proposées [facteur, nom, ce que cela donne]. Une étape = [geste, produit, quantité de la recette] ; g, mL, pots, unités.
   four : [degrés, minutes] ; repos : minutes ; poele : ce qu'on y cuit ; part : 'rond' ou 'cake' se coupent, 'pile' se compte. */
var RECETTES = [
  { id: 'yaourt', nom: 'Le gâteau au yaourt', pays: 'France', ou: 'Le pot de yaourt sert de mesure : pas besoin de balance !', dessin: 'yaourt', pate: '#f6e2ae', cuit: '#e0a552', f: [[1, 'La recette', 'un gâteau'], [2, 'Le double', 'deux gâteaux']],
    etapes: [['pots', 'yaourt', 1], ['pots', 'sucre', 2], ['oeufs', 'oeuf', 3], ['pots', 'farine', 3], ['demi', 'huile', 0.5], ['melange'], ['four', 180, 35], ['partage', 'rond']],
    plus: ['1 sachet de levure chimique, avec la farine'], faire: ['Vide le yaourt dans un saladier. Lave et sèche le pot : il sert de mesure.', 'Ajoute le sucre et les œufs. Mélange.', 'Ajoute la farine et la levure, puis l’huile. Mélange bien.', 'Verse dans un moule beurré.'] },
  { id: 'quatrequarts', nom: 'Le quatre-quarts', pays: 'France', ou: 'Quatre ingrédients, le même poids de chacun : un quart, un quart, un quart, un quart.', dessin: 'quatrequarts', pate: '#f7dd92', cuit: '#dda04a', f: [[2 / 3, 'Avec 2 œufs', 'un petit gâteau'], [1, 'Avec 3 œufs', 'un gâteau'], [4 / 3, 'Avec 4 œufs', 'un grand gâteau']],
    etapes: [['peseoeufs', 'oeuf', 3], ['peser', 'sucre', 180], ['peser', 'beurre', 180], ['peser', 'farine', 180], ['melange'], ['four', 170, 50], ['partage', 'cake']],
    plus: ['1 cuillère à café de levure chimique, avec la farine'], faire: ['Pèse les œufs avec leur coquille : ce poids sert pour tout le reste.', 'Un parent fait fondre le beurre. Mélange-le avec le sucre, puis ajoute les œufs un par un.', 'Ajoute la farine et la levure. Mélange.', 'Verse dans un moule à cake beurré.'] },
  { id: 'sables', nom: 'Les sablés écossais', pays: 'Écosse', ou: 'Un, deux, trois ! Une part de sucre, deux de beurre, trois de farine.', dessin: 'ecossais', pate: '#f5e0ae', cuit: '#ecc57f', f: [[0.5, 'La moitié', 'un petit rond'], [1, 'La recette', 'un rond'], [2, 'Le double', 'deux ronds']],
    etapes: [['peser', 'sucre', 100], ['peser', 'beurre', 200], ['peser', 'farine', 300], ['melange'], ['four', 160, 50], ['partage', 'rond']],
    plus: [], faire: ['Mélange le beurre mou et le sucre.', 'Ajoute la farine. Forme une boule avec les mains, sans trop la travailler.', 'Aplatis-la en rond, épais comme un doigt. Pique avec une fourchette et marque les parts.', 'Pose le rond sur du papier cuisson.'] },
  { id: 'crepes', nom: 'Les crêpes', pays: 'Bretagne, France', ou: 'On les fait sauter, surtout à la Chandeleur, le 2 février.', dessin: 'crepes', pate: '#fae9bd', cuit: '#eabb6c', f: [[1, 'La recette', 'environ 20 crêpes'], [2, 'Le double', 'environ 40 crêpes']],
    etapes: [['peser', 'farine', 250], ['oeufs', 'oeuf', 3], ['verser', 'lait', 500], ['melange'], ['repos', 60], ['poele', 'crepe'], ['partage', 'pile', 20]],
    plus: ['1 pincée de sel'], faire: ['Mets la farine et le sel dans un saladier. Casse les œufs au milieu.', 'Verse le lait petit à petit, en mélangeant : pas de grumeaux !', 'Laisse reposer la pâte 1 heure.', 'Un parent cuit les crêpes, une louche à la fois, des deux côtés.'] },
  { id: 'chapatis', nom: 'Les chapatis', pays: 'Inde', ou: 'Un pain plat et rond, cuit à la poêle. Il se mange avec les doigts.', dessin: 'chapatis', pate: '#ddb988', cuit: '#d9ac72', f: [[1, 'La recette', '6 chapatis'], [2, 'Le double', '12 chapatis']],
    etapes: [['peser', 'complete', 225], ['verser', 'eau', 150], ['melange'], ['repos', 30], ['poele', 'chapati'], ['partage', 'pile', 6]],
    plus: ['1 pincée de sel'], faire: ['Mets la farine complète et le sel dans un saladier.', 'Ajoute l’eau petit à petit. Pétris la pâte avec les mains, au moins 5 minutes.', 'Laisse reposer 30 minutes sous un torchon.', 'Fais des boules et aplatis-les au rouleau. Un parent les cuit dans une poêle chaude, sans huile.'] }
];
var DE = { yaourt: 'de yaourt', sucre: 'de sucre', farine: 'de farine', complete: 'de farine complète', huile: 'd’huile', beurre: 'de beurre', lait: 'de lait', eau: 'd’eau', oeuf: 'œufs' };
var POIDS_OEUF = 60;                                       // un œuf moyen, avec sa coquille
function combien(e, f) { return Math.round(e[2] * f * 100) / 100; }
function maxi(v) { return v <= 400 ? 500 : v <= 800 ? 1000 : 1200; }
function crans(max) { return max === 1200 ? 12 : 10; }
function juste(v, c) { return Math.abs(v - c) <= Math.max(5, c * 0.03); }
function heure(m) { m = ((m % 1440) + 1440) % 1440; var r = m % 60; return Math.floor(m / 60) + ' h' + (r ? ' ' + (r < 10 ? '0' : '') + r : ''); }
function duree(m) { return m === 60 ? '1 heure' : m + ' minutes'; }
function heures(debut, m) {                                // la bonne heure, et deux erreurs qu'on fait vraiment
  var b = debut + m, l = [b, b + (m % 60 ? 60 : 30), b - 10], v = []; l.forEach(function (x) { if (v.indexOf(x) < 0) v.push(x); }); return v;
}
function partager(n, a) { return { chacun: Math.floor(n / a), reste: n % a }; }
function pots(n) { return n === 0.5 ? '½ pot' : n + (n > 1 ? ' pots' : ' pot'); }
function dose(e, v) { return e[0] === 'pots' || e[0] === 'demi' ? pots(v) + ' ' + DE[e[1]] : e[0] === 'oeufs' || e[0] === 'peseoeufs' ? v + ' œufs' : v + (e[0] === 'verser' ? ' mL ' : ' g ') + DE[e[1]]; }
var PESE = { pots: 1, demi: 1, oeufs: 1, peseoeufs: 1, peser: 1, verser: 1 };
var api = { RECETTES: RECETTES, combien: combien, maxi: maxi, juste: juste, heures: heures, heure: heure, partager: partager, dose: dose, PESE: PESE, POIDS_OEUF: POIDS_OEUF };
if (typeof document === 'undefined') { module.exports = api; return; }

/* ───── ce qui sert partout ───── */
var D = window.Dessins, JR = window.Joueurs, $ = function (i) { return document.getElementById(i); }, CALME = matchMedia('(prefers-reduced-motion: reduce)').matches;
function lire(k, d) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' ? v : d; } catch (e) { return d; } }
function ecrire(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* mémoire pleine */ } }
var J = lire('patisserie-v1-journal', {}), muet = J.muet === true, faits = lire('patisserie-v1-vrais', []);
faits = (Array.isArray(faits) ? faits : []).filter(function (x, i, t) { return typeof x === 'string' && t.indexOf(x) === i; });
function niveau() { try { var d = JR && JR.difficulte && JR.actif() ? JR.difficulte() : null; return d === null || isNaN(d) ? 7 : d; } catch (e) { return 7; } }
var petit = niveau() < 6;
function resultat(ok) { try { if (JR && JR.actif()) JR.resultat(ok); } catch (e) { /* sans joueur */ } }
function typo(t) { return String(t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (g|mL|h|°C|min|œufs|pots?|minutes)(?![a-zà-ü])/g, '$1\u00a0$2'); }
function alea(a, b) { return a + Math.floor(Math.random() * (b - a + 1)); }
function melange(a) { a = a.slice(); for (var i = a.length - 1; i > 0; i--) { var j = alea(0, i), t = a[i]; a[i] = a[j]; a[j] = t; } return a; }
function parle(t) { return t.replace(/<[^>]+>/g, '').replace(/½ pot/g, 'un demi-pot').replace(/(\d+)\s?mL/g, '$1 millilitres').replace(/(\d+)\s?g\b/g, '$1 grammes').replace(/°C/g, ' degrés').replace(/×/g, 'fois').replace(/÷/g, 'divisé par').replace(/(\d+)\s?h\b/g, '$1 heures').replace(/\b1 heures/g, 'une heure'); }
function dire(t) { if (muet || !window.speechSynthesis) return; try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(parle(t)); u.lang = 'fr-FR'; u.rate = .93; var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); u.voice = v.filter(function (x) { return /FR/.test(x.lang); })[0] || v[0] || null; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } }
var ctx = null;
function notes(l, sorte, vol) { if (muet) return; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); l.forEach(function (f, i) { var o = ctx.createOscillator(), g = ctx.createGain(), t = ctx.currentTime + i * .1; o.type = sorte || 'triangle'; o.frequency.value = f; g.gain.setValueAtTime(.0001, t); g.gain.exponentialRampToValueAtTime(vol || .13, t + .02); g.gain.exponentialRampToValueAtTime(.0001, t + .26); o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + .3); }); } catch (e) { /* sans son */ } }
var bien = function () { notes([523, 659, 784]); }, oups = function () { notes([330, 262]); }, clic = function () { notes([520]); }, grain = function (v) { notes([260 + v * .5], 'sine', .05); };

/* ───── les dessins ───── */
function r1(x) { return Math.round(x * 10) / 10; }
function ici(x, y, k, s) { return '<g transform="translate(' + r1(x) + ' ' + r1(y) + ') scale(' + k + ')">' + s + '</g>'; }
function rep(n, f) { var s = ''; for (var i = 0; i < n; i++) s += f(i); return s; }
var SAC = '#c58d53';
var ING = Object.assign({}, D.ing, { complete: D.ing.farine.replace(/fill="#fff[a-f0-9]*"/i, 'fill="#e9cfa3"') });
var ASSIETTE = '<ellipse cx="100" cy="152" rx="88" ry="13" fill="#5a3327" opacity=".12"/><ellipse cx="100" cy="146" rx="86" ry="15" fill="#fff"/>';
/* le rond de sablé, marqué en huit parts, le bord pincé, piqué à la fourchette */
var ECOSSAIS = ASSIETTE + '<path d="M26 112V124A74 28 0 0 0 174 124V112Z" fill="#d9a85f"/><ellipse cx="100" cy="112" rx="74" ry="28" fill="#f0cf90"/><ellipse cx="100" cy="112" rx="64" ry="22" fill="#f5dba6"/>' + rep(4, function (i) { var a = i * Math.PI / 4 + .2, x = Math.cos(a) * 74, y = Math.sin(a) * 28; return '<path d="M' + r1(100 - x) + ' ' + r1(112 - y) + 'L' + r1(100 + x) + ' ' + r1(112 + y) + '" stroke="#cf9d55" stroke-width="3"/>'; }) + rep(24, function (i) { var a = i * Math.PI / 12 + .1, k = i % 2 ? .62 : .42; return '<ellipse cx="' + r1(100 + Math.cos(a) * 74 * k) + '" cy="' + r1(112 + Math.sin(a) * 28 * k) + '" rx="2" ry="1.4" fill="#bd8a45"/>'; }) + rep(30, function (i) { var a = i * Math.PI / 15; return '<ellipse cx="' + r1(100 + Math.cos(a) * 71) + '" cy="' + r1(112 + Math.sin(a) * 26.5) + '" rx="5" ry="3" fill="#e3b872"/>'; });
var GATEAUX = Object.assign({}, D.gateaux, { ecossais: ECOSSAIS, chapatis: '<ellipse cx="100" cy="152" rx="88" ry="13" fill="#5a3327" opacity=".12"/><ellipse cx="100" cy="146" rx="86" ry="15" fill="#fff"/>' + rep(6, function (i) { return pain(100 + (i % 2 ? 3 : -3), 138 - i * 9, 66, 17, '#d9ac72'); }) });
function pain(x, y, a, b, c) { return '<ellipse cx="' + x + '" cy="' + (y + 4) + '" rx="' + a + '" ry="' + b + '" fill="#b98546"/><ellipse cx="' + x + '" cy="' + y + '" rx="' + a + '" ry="' + b + '" fill="' + c + '"/>' + [[-.5, -.2, .13], [.1, .3, .1], [.45, -.25, .15], [-.1, -.5, .08], [-.35, .4, .09]].map(function (p) { return '<ellipse cx="' + r1(x + p[0] * a) + '" cy="' + r1(y + p[1] * b) + '" rx="' + r1(p[2] * a) + '" ry="' + r1(p[2] * b) + '" fill="#a86a35" opacity=".45"/>'; }).join(''); }
function svg(s, v) { return '<svg viewBox="' + (v || '0 0 100 100') + '" aria-hidden="true">' + s + '</svg>'; }
function SOURIS(h) { return D.souris(h); }
var AMIS = Object.keys(D.amis).map(function (k) { return D.amis[k]; }).concat([ici(-8, -20, .95, D.souris('joie').replace(/^<svg[^>]*>|<\/svg>$/g, ''))]);
var FOND = '<defs><pattern id="car" width="60" height="60" patternUnits="userSpaceOnUse"><rect width="60" height="60" fill="#d8efe8"/><rect x="2" y="2" width="56" height="56" rx="5" fill="#e6f6f0"/></pattern><linearGradient id="bois" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#e8b87c"/><stop offset="1" stop-color="#cf955a"/></linearGradient></defs>'
  + '<rect x="-400" y="-300" width="1400" height="720" fill="url(#car)"/><rect x="-400" y="404" width="1400" height="600" fill="url(#bois)"/><rect x="-400" y="404" width="1400" height="10" fill="#f6d3a2"/>';
function ombre(x, y, a) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + a + '" ry="' + r1(a * .13) + '" fill="#5a3327" opacity=".18"/>'; }
var TAS = { farine: '#fffaf0', complete: '#e3c393', sucre: '#fdfdff', beurre: '#ffdc6a', yaourt: '#ffffff', huile: '#f6d24a', lait: '#ffffff', eau: '#bfe4f7' };
/* le saladier en verre : m = ce qu'il contient, de 0 à 1 */
function saladier(x, y, k, plein, couleur, dessus) {
  var h = 26 + plein * 74, l = 92 + plein * 44;
  return ici(x, y, k, ombre(0, 6, 120) + '<path d="M-150 -130Q-140 0 -60 4H60Q140 0 150 -130Z" fill="#fff" opacity=".45"/>'
    + (plein > 0 ? '<path d="M' + -l + ' ' + -h + 'Q' + (-l * .8) + ' -4 -58 -2H58Q' + (l * .8) + ' -4 ' + l + ' ' + -h + 'Z" fill="' + couleur + '"/><ellipse cx="0" cy="' + -h + '" rx="' + l + '" ry="' + r1(l * .17) + '" fill="' + couleur + '"/><ellipse cx="0" cy="' + -h + '" rx="' + l + '" ry="' + r1(l * .17) + '" fill="#fff" opacity=".28"/>' + (dessus ? '<g transform="translate(0 ' + -h + ')">' + dessus + '</g>' : '') : '')
    + '<path d="M-150 -130Q-140 0 -60 4H60Q140 0 150 -130" fill="none" stroke="#8cc3d6" stroke-width="6" stroke-linecap="round"/><ellipse cx="0" cy="-130" rx="150" ry="24" fill="none" stroke="#8cc3d6" stroke-width="6"/><path d="M-118 -96Q-108 -46 -80 -26" stroke="#fff" stroke-width="8" stroke-linecap="round" fill="none" opacity=".8"/>');
}
function flacon(q, verse) { return '<g class="flacon' + (verse ? ' verse' : '') + '">' + ici(-75, -75, 1.5, ING[q].replace(/<ellipse[^>]*opacity="\.13"\/>/, '')) + '</g>'; }
function balance(v, max, but, q, verse, oeufs) {
  var a = function (x) { return x / max * 300 - 150; }, pt = function (x, r) { var t = (a(x) - 90) * Math.PI / 180; return r1(300 + Math.cos(t) * r) + ' ' + r1(424 + Math.sin(t) * r); }, s = FOND + ombre(300, 512, 150);
  s += '<path d="M196 332H404L434 494Q436 510 420 510H180Q164 510 166 494Z" fill="#ef6f8a"/><path d="M196 332H404L410 366H190Z" fill="#d24f6e" opacity=".5"/><rect x="270" y="312" width="60" height="24" fill="#a9b6bd"/><path d="M160 300H440L424 318H176Z" fill="#cfd9de"/>';
  s += '<circle cx="300" cy="424" r="80" fill="#fffdf8" stroke="#5a3327" stroke-width="5"/>';
  if (but !== null) s += '<path d="M' + pt(Math.max(0, but - max * .018), 66) + 'A66 66 0 0 1 ' + pt(but + max * .018, 66) + '" stroke="#5aa894" stroke-width="16" fill="none"/>';
  for (var i = 0, N = crans(max); i <= N; i++) { s += '<path d="M' + pt(max * i / N, 74) + 'L' + pt(max * i / N, i % 2 ? 66 : 60) + '" stroke="#5a3327" stroke-width="' + (i % 2 ? 2 : 3.4) + '"/>'; if (!(i % 2)) { var p = pt(max * i / N, 46).split(' '); s += '<text x="' + p[0] + '" y="' + (+p[1] + 5) + '" class="grad">' + max * i / N + '</text>'; } }
  s += '<g transform="rotate(' + r1(a(Math.min(v, max * 1.04))) + ' 300 424)"><path d="M296 428L300 362L304 428Z" fill="#d24f6e"/></g><circle cx="300" cy="424" r="8" fill="#5a3327"/>';
  if (oeufs !== undefined) return s + rep(oeufs, function (k) { return ici(300 - oeufs * 27 + k * 54 - 6, 226, .75, D.ing.oeuf); });
  var pl = v / max;
  if (q === 'beurre') s += rep(Math.min(24, Math.ceil(v / max * 24)), function (k) { var l = [8, 7, 5, 4], r = 0, n = k; while (n >= l[r]) { n -= l[r]; r++; } var x = 300 - l[r] * 14 + n * 28, y = 274 - r * 24; return '<rect x="' + x + '" y="' + y + '" width="26" height="24" rx="4" fill="#ffdc6a" stroke="#e8b93c" stroke-width="2"/><rect x="' + (x + 3) + '" y="' + (y + 3) + '" width="20" height="6" rx="3" fill="#fff3bd"/>'; });
  else s += saladier(300, 300, .78, Math.max(pl > 0 ? .02 : 0, pl), TAS[q], pl > .02 ? '<path d="M-60 0Q-20 -30 0 -34Q24 -30 60 0Z" fill="' + TAS[q] + '"/>' : '');
  return s + (verse ? jet(q, 332, q === 'beurre' ? 250 : 214) : '') + '<g transform="translate(400 130)">' + flacon(q, verse) + '</g>';
}
function jet(q, x, bas) { if (q === 'beurre') return '<rect class="tombe" x="' + (x - 12) + '" y="150" width="26" height="24" rx="4" fill="#ffdc6a"/>'; return '<path class="jet" d="M' + x + ' 138Q' + (x - 6) + ' 180 ' + (x - 6) + ' ' + bas + '" stroke="' + (TAS[q] === '#ffffff' ? '#fff' : TAS[q]) + '" stroke-width="13" stroke-linecap="round" fill="none"/>'; }
function verre(v, max, but, q, verse) {
  var y = function (x) { return 492 - x / max * 250; }, l = function (yy) { return 92 + (492 - yy) * .09; }, s = FOND + ombre(300, 506, 130) + '<path d="M406 290Q474 280 470 350Q468 420 402 418" fill="none" stroke="#8cc3d6" stroke-width="18"/>', h = y(Math.min(v, max * 1.03));
  s += '<path d="M178 216H422L396 500Q394 506 386 506H214Q206 506 204 500Z" fill="#fff" opacity=".5"/>';
  if (v > 0) s += '<path d="M' + r1(300 - l(h)) + ' ' + r1(h) + 'H' + r1(300 + l(h)) + 'L390 498H210Z" fill="' + (q === 'lait' ? '#fffdf5' : '#9fd6f2') + '"/><path d="M' + r1(300 - l(h)) + ' ' + r1(h) + 'H' + r1(300 + l(h)) + '" stroke="' + (q === 'lait' ? '#dccfb8' : '#5db5ea') + '" stroke-width="5"/>';
  if (but !== null) s += '<rect x="212" y="' + r1(y(but) - 9) + '" width="176" height="18" rx="9" fill="#5aa894" opacity=".55"/>';
  for (var i = 1, N = crans(max); i <= N; i++) { var g = max * i / N; s += '<path d="M' + (i % 2 ? 352 : 330) + ' ' + r1(y(g)) + 'H384" stroke="#5a3327" stroke-width="' + (i % 2 ? 2.5 : 4) + '"/>'; if (!(i % 2)) s += '<text x="300" y="' + r1(y(g) + 8) + '" class="grad gros">' + g + '</text>'; }
  s += '<path d="M168 206L178 216L204 500Q206 506 214 506H386Q394 506 396 500L422 216" fill="none" stroke="#8cc3d6" stroke-width="7" stroke-linejoin="round" stroke-linecap="round"/>';
  return s + (verse ? jet(q, 336, r1(Math.max(h, 180))) : '') + '<g transform="translate(404 128)">' + flacon(q, verse) + '</g>';
}
function pot(n, q, etiq) {      // un pot de yaourt vide, rempli à n (de 0 à 1)
  var h = 84 - n * 60, d = (84 - h) * .09; return '<ellipse cx="50" cy="90" rx="26" ry="4" fill="#5a3327" opacity=".15"/><path d="M22 18H78L72 88H28Z" fill="#fff" stroke="#c9b8ad" stroke-width="3"/>' + (n > 0 ? '<path d="M' + r1(29 - d) + ' ' + h + 'H' + r1(71 + d) + 'L70 86H30Z" fill="' + (q === 'huile' ? '#f6d24a' : q === 'yaourt' ? '#fdeef2' : TAS[q] === '#fdfdff' ? '#e8eef7' : '#f3e2c2') + '"/>' : '') + (etiq ? '<path d="M24 54H76" stroke="#d24f6e" stroke-width="2.5" stroke-dasharray="5 4"/>' : '') + '<rect x="19" y="13" width="62" height="8" rx="4" fill="#8fd0c0"/>';
}
function contenu() { return S.dedans.length ? S.r.pate : '#fff'; }
function plein() { return S.dedans.length ? Math.min(1, .12 + S.dedans.length * .16) : 0; }
function taches() { return rep(Math.min(7, S.dedans.length * 2), function (i) { var q = S.dedans[i % S.dedans.length], x = Math.cos(i * 2.4) * 66, y = Math.sin(i * 2.4) * 9; return q === 'oeuf' ? '<ellipse cx="' + r1(x) + '" cy="' + r1(y) + '" rx="20" ry="7" fill="#ffb52b"/>' : '<ellipse cx="' + r1(x) + '" cy="' + r1(y) + '" rx="28" ry="8" fill="' + TAS[q] + '"/>'; }); }
function plan(haut) { return FOND + haut; }
function cadran(m, x, y, r) { var a = m % 60 * 6, h = m % 720 / 2; return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="#fffdf8" stroke="#5a3327" stroke-width="7"/>' + rep(12, function (i) { var t = i * Math.PI / 6; return '<circle cx="' + r1(x + Math.sin(t) * r * .8) + '" cy="' + r1(y - Math.cos(t) * r * .8) + '" r="' + (i % 3 ? 3 : 5.5) + '" fill="#5a3327"/>'; }) + '<path d="M' + x + ' ' + (y + 6) + 'V' + r1(y - r * .48) + '" transform="rotate(' + r1(h) + ' ' + x + ' ' + y + ')" stroke="#5a3327" stroke-width="9" stroke-linecap="round"/><path d="M' + x + ' ' + (y + 8) + 'V' + r1(y - r * .7) + '" transform="rotate(' + r1(a) + ' ' + x + ' ' + y + ')" stroke="#ef6f8a" stroke-width="6" stroke-linecap="round"/><circle cx="' + x + '" cy="' + y + '" r="7" fill="#5a3327"/>'; }
function four(t, chaud, leve, cuit) {
  var g = leve * 46, c = cuit ? S.r.cuit : S.r.pate, plat = S.r.id === 'sables';
  return FOND + ombre(300, 536, 220) + '<rect x="100" y="86" width="400" height="446" rx="26" fill="#8fd0c0"/><rect x="100" y="86" width="400" height="86" rx="26" fill="#5aa894"/><rect x="222" y="102" width="156" height="54" rx="14" fill="#33282c"/><text x="300" y="141" class="ecran">' + t + ' °C</text>'
    + '<circle cx="160" cy="129" r="24" fill="#fffdf8"/><path d="M160 129V110" transform="rotate(' + (t - 100) * 1.6 + ' 160 129)" stroke="#5a3327" stroke-width="6" stroke-linecap="round"/><circle cx="440" cy="129" r="24" fill="#fffdf8"/><circle cx="440" cy="129" r="9" fill="' + (chaud ? '#ff7a3c' : '#d6cdc6') + '"/>'
    + '<rect x="134" y="196" width="332" height="16" rx="8" fill="#fffdf8"/><rect x="134" y="230" width="332" height="270" rx="22" fill="#33282c"/><rect x="150" y="246" width="300" height="238" rx="14" fill="' + (chaud ? '#8a3b1e' : '#57494a') + '"/>' + (chaud ? '<rect class="braise" x="164" y="466" width="272" height="8" rx="4" fill="#ff8a3c"/><rect class="braise" x="164" y="256" width="272" height="6" rx="3" fill="#ff8a3c"/>' : '')
    + '<path d="M156 432H444" stroke="#b9aaa3" stroke-width="5"/>' + (plat ? '<path d="M196 428Q196 ' + r1(410 - g * .2) + ' 226 ' + r1(410 - g * .2) + 'H374Q404 ' + r1(410 - g * .2) + ' 404 428Z" fill="' + c + '"/>' : '<path d="M208 372Q212 ' + r1(366 - g * 1.6) + ' 300 ' + r1(364 - g * 1.7) + 'Q388 ' + r1(366 - g * 1.6) + ' 392 372V384H208Z" fill="' + c + '"/><path d="M198 368H402L388 428H212Z" fill="#cfd9de" stroke="#97a5ac" stroke-width="4"/>');
}
function poele(etat, n, quoi) {
  var c = etat === 0 ? S.r.pate : S.r.cuit, s = '<g transform="translate(248 330)">' + ombre(0, 96, 190) + '<rect x="150" y="26" width="210" height="28" rx="14" fill="#5a3327"/><ellipse cx="0" cy="44" rx="190" ry="76" fill="#4a4045"/><ellipse cx="0" cy="34" rx="190" ry="76" fill="#6a5d63"/><ellipse cx="0" cy="38" rx="160" ry="60" fill="#3b3236"/>';
  s += '<g class="' + (etat === 2 ? 'saute' : '') + '"><ellipse cx="0" cy="36" rx="128" ry="46" fill="' + c + '"/>' + (etat ? rep(9, function (i) { return '<ellipse cx="' + r1(Math.cos(i * 2.1) * (30 + i * 9)) + '" cy="' + r1(36 + Math.sin(i * 2.1) * (10 + i * 3)) + '" rx="' + (9 + i % 3 * 3) + '" ry="5" fill="#b87333" opacity=".5"/>'; }) : rep(5, function (i) { return '<circle class="bulle" cx="' + (-70 + i * 34) + '" cy="' + (26 + i % 2 * 20) + '" r="6" fill="#fff" opacity=".6"/>'; })) + '</g></g>';
  return FOND + s + ici(462, 500, 1, ombre(0, 4, 84) + '<ellipse cx="0" cy="0" rx="86" ry="17" fill="#fff"/>' + rep(n, function (i) { return pain(0, -6 - i * 9, 66, 13, S.r.cuit); }));
}
/* le gâteau vu de dessus, coupé en n parts ; donnees = combien sont déjà servies */
function gateau(forme, n, servies, x, y, k) {
  var s = '', i;
  if (forme === 'cake') { for (i = servies; i < n; i++) s += '<rect x="' + r1(-150 + 300 * i / n + 1.5) + '" y="-52" width="' + r1(300 / n - 3) + '" height="104" rx="' + Math.min(14, 90 / n) + '" fill="' + S.r.cuit + '" stroke="#a86a35" stroke-width="3"/><rect x="' + r1(-150 + 300 * i / n + 300 / n * .3) + '" y="-30" width="' + r1(300 / n * .4) + '" height="60" rx="5" fill="#f7dd92" opacity=".7"/>'; return ici(x, y, k, '<rect x="-176" y="-74" width="352" height="148" rx="30" fill="#fff"/><rect x="-164" y="-64" width="328" height="128" rx="24" fill="#f3e6dc"/>' + s); }
  for (i = servies; i < n; i++) { var a = i / n * 2 * Math.PI - Math.PI / 2, b = (i + 1) / n * 2 * Math.PI - Math.PI / 2, m = (a + b) / 2, d = n > 1 ? 4 : 0; s += n === 1 ? '<circle r="104" fill="' + S.r.cuit + '" stroke="#a86a35" stroke-width="4"/>' : '<path transform="translate(' + r1(Math.cos(m) * d) + ' ' + r1(Math.sin(m) * d) + ')" d="M0 0L' + r1(Math.cos(a) * 104) + ' ' + r1(Math.sin(a) * 104) + 'A104 104 0 ' + (n === 1 ? 1 : 0) + ' 1 ' + r1(Math.cos(b) * 104) + ' ' + r1(Math.sin(b) * 104) + 'Z" fill="' + S.r.cuit + '" stroke="#a86a35" stroke-width="4" stroke-linejoin="round"/><circle cx="' + r1(Math.cos(m) * 70) + '" cy="' + r1(Math.sin(m) * 70) + '" r="' + Math.min(9, 60 / n) + '" fill="#fff" opacity=".5"/>'; }
  return ici(x, y, k, '<circle r="128" fill="#fff"/><circle r="116" fill="#f3e6dc"/>' + s);
}
function morceau(forme) { return forme === 'pile' ? pain(0, 0, 17, 6, S.r.cuit) : forme === 'cake' ? '<rect x="-6" y="-12" width="13" height="24" rx="4" fill="' + S.r.cuit + '" stroke="#a86a35" stroke-width="2"/>' : '<path d="M-10 -10Q0 -16 10 -10L0 12Z" fill="' + S.r.cuit + '" stroke="#a86a35" stroke-width="2" stroke-linejoin="round"/>'; }
function table(forme, n, servies, amis) {
  var s = FOND.replace('y="404" width="1400" height="600"', 'y="-300" width="1400" height="1300"').replace('y="404" width="1400" height="10"', 'y="-300" width="1400" height="1"') , l = 440 / amis;
  s += forme === 'pile' ? ici(300, 250, 1, ombre(0, 12, 150) + '<ellipse cx="0" cy="2" rx="150" ry="30" fill="#fff"/>' + rep(Math.min(20, n - servies), function (i) { return pain(0, -8 - i * 8, 104, 19, S.r.cuit); })) : gateau(forme, n, servies, 300, 212, 1);
  for (var i = 0; i < amis; i++) {
    var x = 80 + l * (i + .5), a = Math.floor(servies / amis) + (i < servies % amis ? 1 : 0), w = Math.min(86, l - 6); s += ici(x - w / 2, 346, w / 100, AMIS[i % AMIS.length]) + '<ellipse cx="' + r1(x) + '" cy="478" rx="' + r1(w / 2) + '" ry="24" fill="#fff"/><ellipse cx="' + r1(x) + '" cy="477" rx="' + r1(w / 2 - 9) + '" ry="16" fill="#f3e6dc"/>';
    s += a > 4 ? ici(x - 10, 474, .9, morceau(forme)) + '<text x="' + r1(x + 14) + '" y="484" class="grad gros">' + a + '</text>' : rep(a, function (k) { return ici(x + (k - (a - 1) / 2) * Math.min(20, w / 5), 474, .9, morceau(forme)); });
  }
  return s;
}

/* ───── le déroulé ───── */
var S = null, minuteurs = [], boucle = 0;
function plusTard(f, ms) { minuteurs.push(setTimeout(f, CALME ? Math.min(ms, 60) : ms)); }
function arreter() { minuteurs.forEach(clearTimeout); minuteurs = []; cancelAnimationFrame(boucle); if (window.speechSynthesis) speechSynthesis.cancel(); }
function ecran(n) { ['choix', 'fiche', 'jeu', 'fin'].forEach(function (i) { $(i).hidden = i !== n; }); document.body.dataset.ecran = n; scrollTo(0, 0); $('retour').lastChild.textContent = n === 'choix' ? 'Retour' : 'Recettes'; }
function scene(s) { $('scene').innerHTML = '<svg viewBox="0 0 600 600" preserveAspectRatio="xMidYMid slice" role="img">' + s + '</svg>'; }
var dernier = '';
function consigne(t, sorte, sansVoix) { dernier = t; $('dit').innerHTML = typo(t); $('consigne').className = sorte || ''; $('consigne').querySelector('.chef').innerHTML = SOURIS(sorte === 'bien' ? 'joie' : sorte === 'non' ? 'pense' : ''); if (!sansVoix) dire(t); }
/* « avec un parent » : une marque, toujours la même, partout où ça chauffe, ça coupe ou ça brûle */
var DEUX = '<svg viewBox="0 0 48 40" aria-hidden="true"><circle cx="16" cy="8" r="6.500" fill="#c4432f"/><path d="M6 38V24a10 10 0 0 1 20 0v14z" fill="#c4432f"/><circle cx="37" cy="17" r="5" fill="#2f8f4a"/><path d="M30 38v-7a7 7 0 0 1 14 0v7z" fill="#2f8f4a"/><path d="M24 26l9 5" stroke="#3a2e39" stroke-width="4" stroke-linecap="round"/></svg>';
function parent(mot) { return '<span class="parent">' + DEUX + (mot || 'Avec un parent') + '</span>'; }
function chaud(e, r) { return e[0] === 'four' || e[0] === 'poele' || e[0] === 'partage' && e[1] !== 'pile' || e[0] === 'melange' && r.id === 'quatrequarts'; }
function bas(h) { $('bas').innerHTML = h; }
function bouton(id, mot, sorte) { return '<button type="button" class="' + (sorte || 'reponse') + '" data-a="' + id + '">' + typo(mot) + '</button>'; }
function reussi(t) { bien(); consigne(t, 'bien'); bas(''); $('suite').hidden = false; $('suite').textContent = S.n === S.r.etapes.length - 1 ? 'La fiche pour la maison' : 'Continuer'; }

function choix() {
  arreter(); S = null; ecran('choix');
  $('recettes').innerHTML = RECETTES.map(function (r, i) { return '<button type="button" class="recette' + (faits.some(function (x) { return x.indexOf(r.id + '-') === 0; }) ? ' faite' : '') + '" data-i="' + i + '">' + svg(GATEAUX[r.dessin], '0 0 200 170') + '<b>' + typo(r.nom) + '</b><span>' + typo(r.ou) + '</span><small>' + r.pays + '</small>' + parent('À faire avec un parent') + '</button>'; }).join('');
  dernier = 'Quelle recette veux-tu faire ?'; if (petit) dire(dernier);
}
function fraction(f, r) { return r.id === 'quatrequarts' ? '' : f === 1 ? '' : f === 2 ? '× 2' : '÷ 2'; }
function fiche(r, k) {
  arreter(); S = { r: r, f: r.f[k][0], k: k, n: 0, dedans: [] }; ecran('fiche');
  var doser = r.etapes.filter(function (e) { return PESE[e[0]]; }), qq = r.id === 'quatrequarts', cache = !petit && S.f !== 1 && !qq;
  $('fiche').innerHTML = '<h1>' + typo(r.nom) + '</h1><p class="avis">' + parent('Avec un parent') + ' Ici, tu t’entraînes. Dans la vraie cuisine, un parent reste avec toi du début à la fin.</p><p class="sous">Combien en fais-tu ?</p><div class="quantites" role="group">' + r.f.map(function (x, i) { return '<button type="button" class="quantite" data-k="' + i + '" aria-pressed="' + (i === k) + '"><b>' + typo(x[1]) + '</b><span>' + typo(x[2]) + '</span></button>'; }).join('') + '</div>'
    + '<ul class="liste">' + doser.map(function (e) { var v = combien(e, S.f), base = combien(e, 1); return '<li>' + svg(ING[e[1]]) + '<span>' + (S.f === 1 || qq ? '' : '<s>' + typo(dose(e, base)) + '</s><em>' + fraction(S.f, r) + '</em>') + '<b>' + (cache ? '?' : qq && e[0] === 'peser' ? 'Autant ' + DE[e[1]] : typo(dose(e, v))) + '</b></span></li>'; }).join('') + '</ul>'
    + (cache ? '<p class="sous">' + typo('Les quantités changent toutes : tu les trouveras en cuisinant.') + '</p>' : '') + '<button type="button" class="gros" id="cuisiner">Au travail !</button>';
}
function demande(e) {          // la phrase d'une dose : le nombre pour un petit, le calcul pour un plus grand
  var v = combien(e, S.f), b = combien(e, 1);
  if (S.r.id === 'quatrequarts') return 'Les œufs pèsent <b>' + v + ' g</b>. Mets le même poids ' + DE[e[1]] + '.';
  if (petit || S.f === 1) return (e[0] === 'peser' ? 'Pèse ' : e[0] === 'verser' ? 'Verse ' : 'Mets ') + '<b>' + dose(e, v) + '</b>.' + (petit && (e[0] === 'peser' || e[0] === 'verser') ? ' Arrête-toi dans le vert !' : '');
  return 'La recette dit ' + dose(e, b) + '. ' + (S.f === 2 ? 'Tu fais le double.' : 'Tu fais la moitié.') + ' Combien faut-il ?';
}
function calcul(e) { var v = combien(e, S.f), b = combien(e, 1), u = e[0] === 'peser' ? ' g' : e[0] === 'verser' ? ' mL' : ''; return S.f === 1 || S.r.id === 'quatrequarts' ? 'Il faut ' + dose(e, v) + '.' : S.f === 2 ? 'Le double de ' + b + ', c’est ' + b + ' + ' + b + ' = <b>' + v + u + '</b>.' : 'La moitié de ' + b + u + ' : ' + v + ' + ' + v + ' = ' + b + '. Il faut <b>' + v + u + '</b>.'; }

function etape() {
  arreter(); ecran('jeu'); $('suite').hidden = true; var e = S.r.etapes[S.n], t = e[0]; S.e = e; S.v = 0; S.temps = 0; S.cuisson = 0; S.faute = 0; S.verse = false; S.phase = 0;
  $('points').innerHTML = S.r.etapes.map(function (x, i) { return '<i class="' + (i < S.n ? 'ok' : i === S.n ? 'la' : '') + '"></i>'; }).join(''); document.body.dataset.geste = t; $('avec').hidden = !chaud(e, S.r); $('avec').innerHTML = parent(t === 'partage' ? 'Couteau : avec un parent' : t === 'melange' ? 'Beurre fondu : avec un parent' : 'Ça brûle : avec un parent');
  if (PESE[t]) S.but = combien(e, S.f);
  if (t === 'peser' || t === 'verser') { S.max = maxi(S.but); montre(); consigne(demande(e)); bas('<p class="mesure" id="mesure"></p>' + bouton('moins', '−', 'rond" aria-label="J’en retire') + '<button type="button" class="verser" id="verser">' + svg(ING[e[1]]) + '<span>Appuie longtemps</span></button>' + bouton('ok', 'C’est bon !', 'valider')); lit(); }
  else if (t === 'pots' || t === 'oeufs' || t === 'peseoeufs') {
    if (t === 'peseoeufs') consigne('On commence par peser les œufs, avec leur coquille. Pose <b>' + S.but + ' œufs</b> sur la balance.'); else consigne(t === 'oeufs' && !(petit || S.f === 1) ? 'La recette dit 3 œufs. Tu fais le double. Combien en faut-il ?' : t === 'oeufs' ? 'Casse <b>' + S.but + ' œufs</b>.' : demande(e));
    bas('<p class="mesure" id="mesure"></p>' + bouton('enleve', '−', 'rond" aria-label="J’en retire un') + '<button type="button" class="verser" data-a="un">' + (t === 'pots' ? svg(pot(1, e[1])) : svg(ING[e[1]])) + '<span>' + (t === 'pots' ? 'Un pot' : 'Un œuf') + '</span></button>' + bouton('ok', 'C’est bon !', 'valider')); montre(); lit();
  } else if (t === 'demi') { consigne(S.f === 1 ? 'Il faut <b>un demi-pot</b> d’huile. Quel pot est rempli à la moitié ?' : 'La recette dit un demi-pot d’huile. ' + (petit ? 'Le double, c’est un demi-pot et encore un demi-pot. Lequel choisis-tu ?' : 'Tu fais le double. Quel pot choisis-tu ?')); montre(); bas(melange([.25, .5, 1]).map(function (v) { return '<button type="button" class="carte" data-pot="' + v + '" aria-label="Un pot rempli ' + (v === 1 ? 'en entier' : v === .5 ? 'à la moitié' : 'au quart') + '">' + svg(pot(v, 'huile', 1)) + '</button>'; }).join('')); }
  else if (t === 'melange') { S.tour = 0; S.ang = null; S.doigt = [0, 0]; consigne(S.r.id === 'chapatis' ? 'Pétris la pâte : tourne avec ton doigt dans le saladier.' : S.r.id === 'quatrequarts' ? 'Les œufs sont cassés. Tourne avec ton doigt dans le saladier pour tout mélanger.' : 'Tourne avec ton doigt dans le saladier pour tout mélanger.'); bas(bouton('tourne', 'Un tour de cuillère')); montre(); }
  else if (t === 'repos') { S.debut = alea(13, 16) * 60 + alea(1, 10) * 5; repos(e[1], 'La pâte se repose ' + duree(e[1]) + '.', 'La farine boit le liquide : la pâte devient souple.'); }
  else if (t === 'four') { S.t = 100; S.temps = 0; S.debut = alea(9, 16) * 60 + alea(1, 10) * 5; consigne('Un parent allume le four, et il y met le plat. Règle-le sur <b>' + e[1] + ' °C</b>.'); bas(bouton('froid', '−', 'rond" aria-label="Moins chaud') + '<p class="mesure" id="mesure"></p>' + bouton('chaud', '+', 'rond" aria-label="Plus chaud') + bouton('ok', 'C’est réglé !', 'valider')); montre(); lit(); }
  else if (t === 'poele') { S.n2 = 0; S.cuit = 0; consigne('La poêle est très chaude : c’est un parent qui la tient. Toi, tu dis quand la retourner. Attends qu’elle soit dorée !'); bas(bouton('retourne', 'Retourne !')); montre(); cuire(); }
  else if (t === 'partage') { S.amis = petit ? alea(2, 4) : alea(3, 5); S.parts = e[1] === 'pile' ? e[2] * S.f : 1; S.servies = 0; partage(); }
}
function lit() {
  var m = $('mesure'); if (!m) return; var t = S.e[0]; m.textContent = typo(t === 'peser' ? S.v + ' g' : t === 'verser' ? S.v + ' mL' : t === 'pots' ? pots(S.v) : t === 'four' ? S.t + ' °C' : t === 'peseoeufs' ? S.v + (S.v > 1 ? ' œufs' : ' œuf') + ' : ' + S.v * POIDS_OEUF + ' g' : S.v + (S.v > 1 ? ' œufs' : ' œuf')); if (t === 'pots' && !S.v) m.textContent = typo('0 pot');
}
function montre() {
  var e = S.e, t = e[0], vert = petit ? S.but : null;
  if (t === 'peser') scene(balance(S.v, S.max, vert, e[1], S.verse));
  else if (t === 'verser') scene(verre(S.v, S.max, vert, e[1], S.verse));
  else if (t === 'peseoeufs') scene(balance(S.v * POIDS_OEUF, 500, null, 'oeuf', false, S.v));
  else if (t === 'pots' || t === 'oeufs') { var g = S.dedans; if (S.v) S.dedans = g.concat([e[1]]); scene(plan(saladier(300, 470, 1.12, plein(), contenu(), taches()) + rep(S.v, function (i) { return ici(300 - S.v * 34 + i * 68 - 5, 180, .78, t === 'pots' ? pot(0, e[1]) : '<path d="M22 50L34 42L44 54L54 42L66 54L78 46A29 34 0 0 1 22 50Z" transform="translate(0 18)" fill="#f6dcc0" stroke="#d9b48c" stroke-width="2.5"/>'); }))); S.dedans = g; }
  else if (t === 'demi') scene(plan(saladier(300, 470, 1.12, plein(), contenu(), taches()) + (S.v ? '<path class="jet" d="M330 190Q322 260 322 380" stroke="#f6d24a" stroke-width="13" stroke-linecap="round" fill="none"/>' : '') + '<g transform="translate(400 170)">' + flacon('huile', !!S.v) + '</g>'));
  else if (t === 'melange') { var p = Math.min(1, S.tour / 5), a = S.tour * 2 * Math.PI, x = Math.cos(a) * 60, y = Math.sin(a) * 12; scene(plan(saladier(300, 490, 1.35, Math.max(.75, plein()), S.r.pate, '<g opacity="' + r1(1 - p) + '" transform="rotate(' + r1(Math.sin(a) * 4) + ')">' + taches() + '</g>' + (p > .1 ? '<path d="M-70 0Q-30 -14 10 -6T80 0" stroke="#fff" stroke-width="6" fill="none" opacity=".5" transform="scale(' + r1(Math.cos(a)) + ' 1)"/>' : '') + '<g transform="translate(' + r1(x) + ' ' + r1(y) + ') rotate(' + r1(12 + x * .12) + ')"><rect x="-8" y="-190" width="16" height="180" rx="8" fill="#c58d53"/><ellipse cx="0" cy="-4" rx="20" ry="10" fill="#b57c44"/></g>') )); }
  else if (t === 'repos') scene(plan(cadran(S.debut + S.temps, 300, 190, 104) + ici(300, 510, .8, ombre(0, 6, 120) + '<path d="M-150 -90Q-140 0 -60 4H60Q140 0 150 -90Z" fill="#8cc3d6"/><path d="M-164 -84Q-80 ' + r1(-150 - S.temps * .3) + ' 0 ' + r1(-150 - S.temps * .3) + 'T164 -84Q120 -58 0 -58T-164 -84Z" fill="#fff"/><path d="M-120 -88Q-60 -118 0 -120" stroke="#ef6f8a" stroke-width="7" fill="none"/>')));
  else if (t === 'four') scene(four(S.t, S.phase > 0, S.cuisson || 0, (S.cuisson || 0) > .6) + (S.phase === 2 || S.phase === 1 ? cadran(S.debut + S.temps, 466, 226, 58) : ''));
  else if (t === 'poele') scene(poele(S.cuit, S.n2, e[1]));
  else if (t === 'partage') scene(table(e[1], S.parts, S.servies, S.amis));
}
/* l'heure : « il est… il faut… à quelle heure ? » ; un petit regarde l'horloge avancer */
function repos(m, t, apres) {
  S.duree = m; S.apres = apres; S.phase = 1; montre();
  if (petit) { consigne(t + ' Regarde la grande aiguille avancer.'); bas(''); plusTard(avance, 1500); return; }
  consigne(t + ' Il est ' + heure(S.debut) + '. À quelle heure est-ce prêt ?'); bas(melange(heures(S.debut, m)).map(function (h) { return '<button type="button" class="reponse" data-h="' + h + '">' + typo(heure(h)) + '</button>'; }).join(''));
}
function avance() {
  var d = performance.now(), T = CALME || window.__vite ? 60 : 3400; S.phase = 2; bas('');
  (function pas(t) { if (!S) return; var p = Math.min(1, Math.max(0, (t - d) / T)); S.temps = Math.round(S.duree * p); if (S.e[0] === 'four') S.cuisson = p; montre(); if (p < 1) boucle = requestAnimationFrame(pas); else { notes([784, 784, 988]); if (S.e[0] === 'four') { consigne('Dring ! ' + (S.r.id === 'sables' ? 'Les bords sont juste dorés' : 'Un parent plante un couteau au milieu. La lame ressort sèche') + ' : c’est cuit !', 'bien'); reussi(dernier); } else reussi(S.apres); } })(d);
}
function cuire() { S.cuit = 0; montre(); plusTard(function () { if (!S || S.e[0] !== 'poele') return; S.cuit = 1; montre(); notes([660], 'sine', .06); }, 1700); }
/* le partage : on coupe en parts égales, ou on distribue une pile */
function partage() {
  var pile = S.e[1] === 'pile'; S.phase = 0; S.servies = 0; montre(); $('suite').hidden = true;
  if (pile) {
    var q = partager(S.parts, S.amis); consigne('Il y a <b>' + S.parts + ' ' + (S.r.id === 'crepes' ? 'crêpes' : 'chapatis') + '</b> et vous êtes <b>' + S.amis + '</b>. ' + (petit ? 'Une pour toi, une pour toi… Distribue !' : 'Combien pour chacun ?'));
    if (petit) return bas(bouton('distribue', 'Distribuer'));
    var l = [q.chacun, q.chacun + 1, q.chacun > 1 ? q.chacun - 1 : q.chacun + 2]; if (!q.reste && l.indexOf(S.amis) < 0) l[2] = S.amis; return bas(melange(l).map(function (v) { return '<button type="button" class="reponse" data-c="' + v + '">' + v + '</button>'; }).join(''));
  }
  consigne('Vous êtes <b>' + S.amis + '</b> à table. Coupe des parts égales, pour que chacun ait autant et qu’il ne reste rien.');
  bas(bouton('mpart', '−', 'rond" aria-label="Moins de parts') + '<p class="mesure" id="nparts"></p>' + bouton('ppart', '+', 'rond" aria-label="Plus de parts') + bouton('servir', 'Servir', 'valider')); npart();
}
function npart() { $('nparts').textContent = typo(S.parts + (S.parts > 1 ? ' parts' : ' part')); }
function servir() {
  bas(''); var pile = S.e[1] === 'pile', q = partager(S.parts, S.amis), but = q.reste && pile ? q.chacun * S.amis : S.parts, pas = pile ? Math.max(1, S.amis) : 1;
  (function un() {
    if (!S) return; if (S.servies < but) { S.servies = Math.min(but, S.servies + pas); montre(); grain(S.servies * 30); return plusTard(un, window.__vite ? 10 : pile ? 230 : 260); }
    var p = pile ? '' : q.chacun > 1 ? ' parts' : ' part';
    if (!q.reste) return reussi(S.parts + ' ÷ ' + S.amis + ' = ' + q.chacun + ' : ' + q.chacun + p + ' pour chacun, et il ne reste rien. ' + (pile ? 'Bon appétit !' : S.parts > S.amis ? 'Chacun mange ' + q.chacun + ' parts sur ' + S.parts + '.' : 'Chacun mange une part sur ' + S.parts + '.'));
    if (pile) return reussi(q.chacun + ' chacun, et il en reste ' + q.reste + '. ' + S.amis + ' × ' + q.chacun + ' = ' + S.amis * q.chacun + ', plus ' + q.reste + ' = ' + S.parts + '. Que faites-vous du reste ?');
    oups(); consigne(q.chacun ? 'Avec ' + S.parts + ' parts, ' + (q.reste > 1 ? q.reste + ' amis en ont' : 'un ami en a') + ' une de plus. Ce n’est pas égal !' : 'Avec ' + S.parts + (S.parts > 1 ? ' parts' : ' part') + ', il en manque pour ' + (S.amis - S.parts) + '.', 'non');
    bas(bouton('recoupe', 'Je recoupe autrement'));
  })();
}
function valide() {
  var t = S.e[0];
  if (t === 'four') { if (S.t !== S.e[1]) { oups(); return consigne('Il faut ' + S.e[1] + ' °C. ' + (S.t < S.e[1] ? 'Monte encore.' : 'Trop chaud, le dessus brûlerait ! Redescends.'), 'non'); } clic(); $('bas').innerHTML = ''; return repos(S.e[2], 'Au four pendant ' + duree(S.e[2]) + '.', ''); }
  var ok = t === 'peser' || t === 'verser' ? juste(S.v, S.but) : S.v === S.but;
  if (ok) {
    if (!S.faute || S.faute === 1) resultat(!S.faute); if (t === 'peseoeufs') { S.dedans.push('oeuf'); return reussi(S.but + ' œufs pèsent ' + S.but * POIDS_OEUF + ' g. Maintenant, le même poids de sucre, de beurre et de farine : quatre quarts !'); }
    S.dedans.push(S.e[1]); return reussi(S.f === 1 || petit || S.r.id === 'quatrequarts' ? (melange(['Parfait', 'Bien mesuré', 'Pile ce qu’il faut'])[0] + ' ! ' + dose(S.e, S.but) + '.') : 'Oui ! ' + calcul(S.e));
  }
  S.faute++; oups(); var trop = S.v > S.but; consigne((S.v ? trop ? 'C’est trop. ' : 'Pas encore assez. ' : 'Il n’y a rien encore. ') + (S.r.id === 'quatrequarts' && S.e[0] === 'peser' ? 'Les œufs pèsent ' + S.but + ' g : il en faut autant.' : S.faute > 1 || petit || S.f === 1 || S.r.id === 'quatrequarts' ? calcul(S.e) : S.f === 2 ? 'Le double, c’est deux fois la quantité.' : 'La moitié : on partage en deux.') + (trop && S.v ? ' Retires-en avec le moins.' : ''), 'non');
}
function finVraie() {
  arreter(); ecran('fin'); var r = S.r, f = S.f, cle = r.id + '-' + S.k; if (faits.indexOf(cle) < 0) { faits.push(cle); ecrire('patisserie-v1-vrais', faits); }
  var fr = r.etapes.filter(function (e) { return e[0] === 'four'; })[0], ex = f === 1 ? '' : f === 2 ? ' (le double)' : f === .5 ? ' (la moitié)' : '';
  $('fin').innerHTML = '<div class="bravo">' + svg(GATEAUX[r.dessin], '0 0 200 170') + '<div><h1>C’est prêt !</h1><p>Et maintenant, pour de vrai, avec un parent.</p></div></div><article class="papier"><h2>' + typo(r.nom + ex) + '</h2><p class="sous">' + typo(r.f[S.k][2]) + ' · ' + r.pays + '</p><p class="avis">' + parent('Avec un parent') + ' Un parent, ou un autre adulte, reste dans la cuisine du début à la fin.</p><h3>Il faut</h3><ul>' + r.etapes.filter(function (e) { return PESE[e[0]]; }).map(function (e) { return '<li>' + typo(e[0] === 'peser' && r.id === 'quatrequarts' ? 'le poids des œufs ' + DE[e[1]].replace(/^de /, 'en ') + ' (environ ' + combien(e, f) + ' g)' : dose(e, combien(e, f))) + '</li>'; }).join('') + r.plus.map(function (x) { return '<li>' + typo(f === 2 ? x.replace(/^1 sachet/, '2 sachets').replace(/^1 pincée/, '2 pincées') : x) + '</li>'; }).join('') + '</ul><h3>Je fais</h3><ol>' + r.faire.map(function (x) { var p = /parent/.test(x); return '<li' + (p ? ' class="adeux"' : '') + '>' + (p ? parent() : '') + typo(x) + '</li>'; }).join('') + (fr ? '<li class="adeux">' + parent() + typo('Un parent met au four à ' + fr[1] + ' °C, environ ' + fr[2] + ' minutes' + (f === .5 || f < 1 ? ' : un peu moins, le gâteau est plus petit' : '') + '. ' + (r.id === 'sables' ? 'C’est cuit quand les bords sont juste dorés. On coupe les parts tout de suite.' : 'C’est cuit quand la lame d’un couteau ressort sèche.')) + '</li>' : '') + '</ol><p class="note">' + typo('Lave-toi les mains d’abord. Le four, la poêle et le couteau pointu, c’est pour l’adulte. Le plat reste brûlant longtemps après la cuisson. Demande si quelqu’un est allergique à un ingrédient.') + '</p></article>'
    + '<div class="boutons"><button type="button" class="gros" id="imprimer">Imprimer la fiche</button><button type="button" class="gros clair" id="autre">Une autre recette</button></div>';
  dernier = 'C’est prêt ! Et maintenant, fais-la pour de vrai, avec un parent.'; bien(); dire(dernier);
}

/* ───── les gestes ───── */
var tenu = 0;
function ajoute(d) { S.v = Math.max(0, Math.min(Math.round(S.max * 1.04 / 5) * 5, S.v + d)); }
function commence(ev) {
  if (!S || !S.e || !$('suite').hidden || S.e[0] !== 'peser' && S.e[0] !== 'verser' || S.verse) return; if (ev) ev.preventDefault(); var debut = performance.now(), avant = debut, garde = 0; S.verse = true; tenu++; var moi = tenu; ajoute(5); montre(); lit(); grain(S.v);
  (function pas(t) { if (!S || !S.verse || tenu !== moi) return; var d = Math.max(0, t - debut); if (d > 260) { garde += (t - avant) / 1000 * Math.min(S.max * .24, 50 + d * .06); if (garde >= 5) { var n = Math.floor(garde / 5) * 5; garde -= n; ajoute(n); montre(); lit(); if (S.v % 25 === 0) grain(S.v); } } avant = t; boucle = requestAnimationFrame(pas); })(debut);
}
function arrete() { if (S && S.verse) { S.verse = false; tenu++; cancelAnimationFrame(boucle); montre(); lit(); } }
$('bas').addEventListener('pointerdown', function (ev) { if (ev.target.closest('#verser')) commence(ev); });
$('bas').addEventListener('keydown', function (ev) { if (ev.target.closest('#verser') && (ev.key === 'Enter' || ev.key === ' ') && !ev.repeat) commence(ev); });
$('bas').addEventListener('contextmenu', function (ev) { ev.preventDefault(); });
['pointerup', 'pointercancel', 'blur', 'keyup'].forEach(function (n) { addEventListener(n, arrete); });
document.addEventListener('visibilitychange', arrete);
function point(ev) { var s = $('scene').querySelector('svg'), p = s.createSVGPoint(); p.x = ev.clientX; p.y = ev.clientY; p = p.matrixTransform(s.getScreenCTM().inverse()); return [p.x, p.y]; }
var doigt = false;
$('scene').addEventListener('pointerdown', function (ev) { if (!S) return; if (S.e[0] === 'melange' && $('suite').hidden) { doigt = true; var p = point(ev); S.ang = Math.atan2((p[1] - 370) * 1.6, p[0] - 300); try { $('scene').setPointerCapture(ev.pointerId); } catch (e) { /* rien */ } } else commence(ev); });
$('scene').addEventListener('pointermove', function (ev) { if (!doigt || !S || S.e[0] !== 'melange' || !$('suite').hidden) return; var p = point(ev), a = Math.atan2((p[1] - 370) * 1.6, p[0] - 300), d = a - S.ang; while (d > Math.PI) d -= 2 * Math.PI; while (d < -Math.PI) d += 2 * Math.PI; S.ang = a; tourne(Math.abs(d) / 2 / Math.PI); });
addEventListener('pointerup', function () { doigt = false; });
function tourne(d) { var n = Math.floor(S.tour); S.tour += d; montre(); if (Math.floor(S.tour) > n) grain(150 + S.tour * 60); if (S.tour >= 5) { doigt = false; reussi(S.r.id === 'chapatis' ? 'La pâte est lisse et souple, comme une boule de pâte à modeler.' : S.r.id === 'sables' ? 'La pâte fait une belle boule.' : 'Plus un seul grumeau ! La pâte est toute lisse.'); } }

document.addEventListener('click', function (ev) {
  var b = ev.target.closest('button, a'); if (!b) return;
  if (b.id === 'retour') { if (S) { ev.preventDefault(); clic(); choix(); } return; }
  if (b.id === 'son') { muet = !muet; ecrire('patisserie-v1-journal', { muet: muet }); majSon(); if (muet && window.speechSynthesis) speechSynthesis.cancel(); else clic(); return; }
  if (b.id === 'dis') return dire(dernier);
  if (b.classList.contains('recette')) { clic(); var r = RECETTES[+b.dataset.i], u = r.f.findIndex(function (x) { return x[0] === 1; }); return fiche(r, u); }
  if (b.classList.contains('quantite')) { clic(); return fiche(S.r, +b.dataset.k); }
  if (b.id === 'cuisiner') { clic(); return etape(); }
  if (b.id === 'suite') { clic(); if (S.n === S.r.etapes.length - 1) return finVraie(); S.n++; return etape(); }
  if (b.id === 'imprimer') return window.print(); if (b.id === 'autre') { clic(); return choix(); }
  if (!S || !S.e || !$('suite').hidden) return; var a = b.dataset.a;
  if (b.dataset.pot) { if (+b.dataset.pot === S.but) { resultat(!S.faute); S.v = 1; montre(); S.dedans.push('huile'); return reussi(S.f === 1 ? 'Oui, un demi-pot : l’huile arrive juste au milieu.' : 'Oui ! Un demi-pot et un demi-pot font un pot entier.'); } S.faute++; oups(); b.disabled = true; return consigne(S.f === 1 ? 'Un demi, c’est la moitié : l’huile s’arrête au milieu, sur les pointillés.' : 'Une moitié et une autre moitié : le pot est rempli jusqu’en haut.', 'non'); }
  if (b.dataset.h) { if (+b.dataset.h === S.debut + S.duree) { resultat(!S.faute); clic(); consigne('Oui, à ' + heure(S.debut + S.duree) + '. Attendons un peu…', 'bien'); return avance(); } S.faute++; oups(); b.disabled = true; var d = 60 - S.debut % 60; return consigne('Pars de ' + heure(S.debut) + '. ' + (S.duree === 60 ? 'Une heure de plus : seul le nombre des heures change.' : S.duree > d ? 'Encore ' + d + ' minutes, et c’est ' + heure(S.debut + d) + '. Puis il reste ' + (S.duree - d) + ' minutes.' : 'Ajoute ' + S.duree + ' minutes : ' + S.debut % 60 + ' + ' + S.duree + ' = ' + (S.debut % 60 + S.duree) + '.'), 'non'); }
  if (b.dataset.c) { var q = partager(S.parts, S.amis); if (+b.dataset.c === q.chacun) { resultat(!S.faute); clic(); return servir(); } S.faute++; oups(); b.disabled = true; return consigne('Si chacun en prend ' + b.dataset.c + ', cela fait ' + S.amis + ' × ' + b.dataset.c + ' = ' + S.amis * b.dataset.c + '. ' + (+b.dataset.c > q.chacun ? 'Il n’y en a que ' + S.parts + '.' : 'Il en reste assez pour un tour de plus.'), 'non'); }
  if (a === 'ok') return valide();
  if (a === 'moins') { ajoute(S.v > S.but + 60 ? -25 : -5); montre(); lit(); return grain(S.v); }
  if (a === 'un') { if (S.v < 8) S.v++; montre(); lit(); return notes([420 + S.v * 40]); }
  if (a === 'enleve') { if (S.v) S.v--; montre(); lit(); return grain(0); }
  if (a === 'chaud' || a === 'froid') { S.t = Math.max(50, Math.min(250, S.t + (a === 'chaud' ? 10 : -10))); montre(); lit(); return grain(S.t); }
  if (a === 'tourne') return tourne(1);
  if (a === 'retourne') { if (!S.cuit) { oups(); return consigne('Elle est encore toute blanche. Attends que le bord soit doré.', 'non'); } if (S.cuit === 2) return; S.cuit = 2; montre(); notes([523, 784]); return plusTard(function () { S.n2++; if (S.n2 < 3) { consigne('Hop ! ' + S.n2 + (S.n2 > 1 ? ' sont prêtes' : ' est prête') + '. On recommence.', 'bien', true); cuire(); } else { S.n2 = 9; S.cuit = 1; montre(); reussi('Et ainsi de suite… Il y en a ' + S.r.etapes[S.n + 1][2] * S.f + ' en tout !'); } }, window.__vite ? 30 : 900); }
  if (a === 'distribue') return servir();
  if (a === 'mpart' || a === 'ppart') { S.parts = Math.max(1, Math.min(24, S.parts + (a === 'ppart' ? 1 : -1))); montre(); npart(); return grain(S.parts * 20); }
  if (a === 'servir') return servir(); if (a === 'recoupe') { clic(); return partage(); }
});
function majSon() { $('son').setAttribute('aria-pressed', String(muet)); $('son').setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son'); }
api.etat = function () { return S; }; window.Vrai = api;
document.querySelector('#choix .chef').innerHTML = SOURIS('joie'); majSon(); choix();
})();
