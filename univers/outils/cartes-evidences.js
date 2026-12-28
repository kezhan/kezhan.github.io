/* Les réponses des grandes cartes qui n'ont pas besoin d'une adresse. Lu par univers/verifier-cartes.js.
 * CALCULS : le calcul est refait ici, et rend les mots que la réponse doit contenir. Si la réponse change et se trompe, le contrôle rate.
 * EVIDENCES : rien à calculer, chacun peut le voir ou l'essayer. [des mots de la réponse, pourquoi c'est évident]. Ce ne sont pas des faits « vérifiés » : c'est dit ainsi dans sources.md. */
'use strict';
const MOTS = ['zéro', 'une', 'deux', 'trois', 'quatre', 'cinq', 'six', 'sept', 'huit', 'neuf', 'dix', 'onze', 'douze', 'treize', 'quatorze', 'quinze', 'seize', 'dix-sept', 'dix-huit'], mot = n => { if (!Number.isInteger(n) || !MOTS[n]) throw new Error('pas un petit nombre : ' + n); return MOTS[n]; }, grand = t => t[0].toUpperCase() + t.slice(1);
const suite = n => Array.from({ length: n }, (x, i) => i + 1), pgcd = (a, b) => b ? pgcd(b, a % b) : a, exige = (v, t) => { if (!v) throw new Error(t); };
const deux = () => { const t = {}; for (const a of suite(6)) for (const b of suite(6)) t[a + b] = (t[a + b] || 0) + 1; return t; };
// les plis d'une forme : on retourne ses points autour d'une droite qui passe par le milieu, un degré après l'autre, et l'on regarde s'ils retombent sur eux-mêmes
const plis = P => suite(180).filter(d => { const a = 2 * (d - 1) * Math.PI / 180, c = Math.cos(a), s = Math.sin(a); return P.every(([x, y]) => P.some(([u, v]) => Math.hypot(x * c + y * s - u, x * s - y * c - v) < 1e-6)); }).length;
const CALCULS = {
  // une chute tout droit dure un demi-tour d'une orbite deux fois plus courte (Kepler) : le tour de la Lune, 27,32 jours, divisé par 4 fois la racine de 2
  'phys.tourner 3': () => [mot(Math.round(27.32 / (4 * Math.SQRT2))) + ' jours'],
  'maths.zero 1': () => { exige(Number('5' + '0') === 5 * 10, 'le zéro au bout de 5'); return ['Cinquante', mot(50 / 5) + ' fois plus']; },
  'maths.zero 2': () => { exige(suite(1000).every(x => 0 * x !== 8), 'zéro fois quelque chose'); return ['Impossible', 'toujours ' + mot(0 * 7), 'jamais ' + mot(8)]; },
  'maths.doubler 1': () => [2 ** (10 - 1) + ' grains'],
  'maths.doubler 2': () => { let total = 0; for (let g = 1, c = 1; c <= 30; c++, g *= 2) { exige(g === total + 1, 'case ' + c); total += g; } return ['autant que tout ce qu’on avait', 'un de plus']; },
  'maths.doubler 3': () => [mot(Number((2n ** 64n - 1n) / 10n ** 18n)) + ' milliards de milliards', 'Plus de'],
  'maths.malin 1': () => { exige(10 * 8 - 8 === 9 * 8, '9 fois 8'); return ['10 × 8, moins 8 : ' + 9 * 8]; },
  'maths.malin 2': () => { exige(suite(100).every(x => 9 * x === 10 * x - x), 'neuf paquets'); return ['Neuf paquets de huit', 'dix paquets de huit, moins un paquet']; },
  'maths.malin 3': () => { exige(100 * 7 - 7 === 99 * 7, '99 fois 7'); return ['Cent fois 7, moins 7 : ' + 99 * 7]; },
  'maths.fois 1': () => { let a = 0, b = 0; for (const l of suite(3)) for (const c of suite(6)) a++; for (const l of suite(6)) for (const c of suite(3)) b++; exige(a === b, '3 fois 6'); return ['rectangle', 'tourne-le']; },
  'maths.fois 2': () => { exige(6 - 3 !== 3 - 6, '6 moins 3'); return ['6 moins 3 n’est pas 3 moins 6']; },
  'maths.moitie 1': () => ['Le ' + (1 / 4 > 1 / 8 ? 'quart' : 'huitième')],
  'maths.moitie 2': () => { exige(2 / 4 === 1 / 2, 'deux quarts'); return ['une moitié']; },
  'maths.moitie 3': () => [mot(8 / 4) + ' huitièmes', mot((1 / 4 + 1 / 8) * 8) + ' huitièmes'],
  // mille triangles au hasard, leurs trois coins mesurés
  'maths.triangle 1': () => { for (const k of suite(1000)) { const P = [[0, 0], [1 + k % 7, k % 3], [k % 5 - 2, 1 + k % 11]], ang = i => { const [a, b, c] = [P[i], P[(i + 1) % 3], P[(i + 2) % 3]], t = Math.atan2(b[1] - a[1], b[0] - a[0]) - Math.atan2(c[1] - a[1], c[0] - a[0]); return Math.abs(Math.atan2(Math.sin(t), Math.cos(t))); }; exige(Math.abs(ang(0) + ang(1) + ang(2) - Math.PI) < 1e-9 || Math.abs((P[1][0]) * (P[2][1]) - (P[1][1]) * (P[2][0])) < 1e-9, 'triangle ' + k); } return ['le bord est tout droit']; },
  'maths.triangle 3': () => { exige(4 * 90 === 2 * 180 && 2 * 180 === 360, 'les coins du carré'); return [mot(4 * 90 / 180) + ' triangles', mot(4 * 90 / 180) + ' demi-tours', 'un tour entier']; },
  'maths.plier 1': () => [grand(mot(plis([[1, 1], [1, -1], [-1, -1], [-1, 1]]))) + ' :', mot(plis([[1, 1], [1, -1], [-1, -1], [-1, 1]]) / 2) + ' plis droits'],
  'maths.plier 2': () => { const rond = suite(360).map(d => [Math.cos(d * Math.PI / 180), Math.sin(d * Math.PI / 180)]); exige(plis(rond) === 180, 'chaque pli essayé doit marcher'); return ['Autant qu’on veut', 'par le milieu']; },
  'maths.cloture 1': () => { const aire = 36, tours = suite(6).map(a => 2 * (a + aire / a)); exige(tours.every((t, i) => !i || t < tours[i - 1]) && Math.min(...tours) === 4 * Math.sqrt(aire), 'même place, clôtures différentes'); return ['Le carré', 'plus son tour est long']; },
  'maths.sac 1': () => { exige(3 / 4 > 1 / 2 && 1 / 4 > 0, 'le sac'); return ['Plus souvent une rouge', 'la bleue peut sortir']; },
  'maths.sac 2': () => [mot(3) + ' rouges sur ' + mot(3 + 1)],
  // toutes les suites de six lancers : après cinq piles, autant de piles que de faces
  'maths.piece 1': () => { const s = Array.from({ length: 64 }, (x, i) => i).filter(i => i >> 1 === 31); exige(s.filter(i => i & 1).length * 2 === s.length, 'le sixième lancer'); return ['Une chance sur ' + mot(s.length)]; },
  'maths.piece 2': () => { exige(1 / 2 ** 6 < 0.02, 'six piles de suite'); return ['Six pile de suite, c’est rare', 'les cinq premiers sont déjà faits']; },
  'maths.des 1': () => { const t = deux(); exige(Object.keys(t).every(s => s === '7' || t[s] < t[7]), 'le 7 sort le plus'); return [mot(t[7]) + ' façons', mot(t[12]) + ' seule de faire 12']; },
  'maths.des 2': () => ['une chance sur ' + mot(suite(6).length)],
  'mus.cloche 2': () => { const n = 2 * 3 / pgcd(2, 3), t = suite(n).map(x => x - 1); exige(t.filter(x => x % 2 === 0).length === 3 && t.filter(x => x % 3 === 0).length === 2, 'trois contre deux'); return ['Compte ' + mot(n) + ' petits temps', 'un temps sur ' + mot(2), 'un temps sur ' + mot(3)]; },
  'mus.cloche 3': () => { const n = suite(20).find(x => x % 2 === 0 && x % 3 === 0); return ['Tous les ' + mot(n) + ' temps', grand(mot(n)) + ' est le premier nombre']; },
  'mus.prelude 3': () => { const reste = (3 / 2) ** 12 / 2 ** 7; exige(reste > 1 && reste < 1.02, 'le petit reste'); return [grand(mot(12)) + ' quintes justes dépassent un peu ' + mot(7) + ' octaves']; }
};
const EVIDENCES = {
  'phys.briques 1': ['Deux atomes d’hydrogène attachés à un atome d’oxygène', 'c’est la lecture de la formule écrite dans la question'],
  'maths.coudee 1': ['Nos pieds ne sont pas de la même taille', 'on le voit en posant deux pieds côte à côte'],
  'mots.ordre 1': ['Le premier, c’est lui qui suit', 'on le lit dans les deux phrases'],
  'mots.virgule 1': ['Avec elle, on parle aux enfants', 'on le lit dans les deux phrases'],
  'mots.gant 2': ['Un portemanteau, un tire-bouchon, un arc-en-ciel', 'les deux mots se voient dans chaque mot']
};
module.exports = { CALCULS, EVIDENCES };
