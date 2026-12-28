// La ferme des quatre saisons — « Ma ferme » : une ferme à soi, mois après mois. On sème au bon moment, on range les œufs par six, on fait le travail de la saison,
// on tient le marché, et la ferme grandit : une ruche, un verger, un moulin… Rien ne meurt, rien ne se perd, et tout est ouvert. Quand on revient un autre jour, les poules ont pondu.
// Mois de semis et de récolte vérifiés (outils-jeux/sources.md, « jeu-ferme ») ; ils valent pour la France et changent un peu d'une région à l'autre.
(function () {
'use strict';
var MOIS = ['janvier', 'février', 'mars', 'avril', 'mai', 'juin', 'juillet', 'août', 'septembre', 'octobre', 'novembre', 'décembre'];
function saison(m) { return m === 12 || m < 3 ? 'hiver' : m < 6 ? 'printemps' : m < 9 ? 'ete' : 'automne'; }
/* s : premier et dernier mois de semis ; d : mois à attendre ; r : le mois de récolte s'il est toujours le même ; n : ce qu'on récolte ; prix d'une pièce */
var CULTURES = {
  radis: { nom: 'le radis', s: [3, 9], d: 1, n: 6, prix: 1, un: 'radis', des: 'radis', mot: 'Le radis est le plus rapide du potager.' },
  salade: { nom: 'la salade', s: [3, 7], d: 2, n: 4, prix: 2, un: 'salade', des: 'salades', mot: 'La salade a besoin de deux mois.' },
  carotte: { nom: 'la carotte', s: [3, 6], d: 3, n: 6, prix: 1, un: 'carotte', des: 'carottes', mot: 'La carotte grandit cachée sous la terre.' },
  petitspois: { nom: 'le petit pois', s: [3, 4], d: 3, n: 4, prix: 2, un: 'panier de petits pois', des: 'paniers de petits pois', mot: 'Le petit pois aime la fraîcheur du printemps.' },
  pdt: { nom: 'la pomme de terre', s: [3, 5], d: 4, n: 8, prix: 1, un: 'pomme de terre', des: 'pommes de terre', mot: 'Une seule pomme de terre plantée en donne plusieurs.' },
  mais: { nom: 'le maïs', s: [4, 6], d: 4, n: 4, prix: 2, un: 'épi de maïs', des: 'épis de maïs', mot: 'Le maïs aime la chaleur.' },
  tomate: { nom: 'la tomate', s: [5, 6], d: 2, n: 6, prix: 2, un: 'tomate', des: 'tomates', mot: 'La tomate craint le gel : on attend la mi-mai pour la planter dehors.' },
  citrouille: { nom: 'la citrouille', s: [5, 6], d: 5, n: 2, prix: 4, un: 'citrouille', des: 'citrouilles', mot: 'La citrouille prend son temps : tout l’été pour grossir.' },
  ble: { nom: 'le blé', s: [10, 11], r: 7, n: 5, prix: 2, un: 'gerbe de blé', des: 'gerbes de blé', mot: 'Le blé d’hiver passe l’hiver en herbe et mûrit au soleil de juillet.' }
};
var PRODUITS = { oeuf: { prix: 3, un: 'boîte de 6 œufs', des: 'boîtes de 6 œufs' }, lait: { prix: 2, un: 'bouteille de lait', des: 'bouteilles de lait' }, laine: { prix: 4, un: 'pelote de laine', des: 'pelotes de laine' },
  fromage: { prix: 5, un: 'fromage', des: 'fromages' }, miel: { prix: 5, un: 'pot de miel', des: 'pots de miel' }, pain: { prix: 4, un: 'pain', des: 'pains' }, pomme: { prix: 1, un: 'pomme', des: 'pommes' } };
Object.keys(CULTURES).forEach(function (k) { PRODUITS[k] = CULTURES[k]; });
var BOUTIQUE = { poule: { nom: 'Une poule', prix: 8, dit: 'Une poule de plus : le panier se remplira plus vite !' }, mouton: { nom: 'Un mouton', prix: 12, dit: 'Il donnera sa laine au printemps.' }, lapin: { nom: 'Un lapin', prix: 10, dit: 'Il a déjà trouvé le coin d’herbe le plus tendre.' }, mare: { nom: 'Une mare', prix: 15, dit: 'Une mare, et un canard est arrivé tout seul !' },
  ruche: { nom: 'Une ruche', prix: 15, dit: 'Les abeilles visitent les fleurs. Il y aura du miel en été.' }, arbre_ete: { nom: 'Un verger', prix: 20, dit: 'Trois pommiers ! Les pommes se cueillent en automne.' }, chevre: { nom: 'Une chèvre', prix: 20, dit: 'Avec son lait, on fait du fromage.' }, moulin: { nom: 'Un moulin', prix: 30, dit: 'Il écrase le blé en farine. Ton blé deviendra du pain !' } };
var PLUSIEURS = { poule: 6, mouton: 4 };
function semable(k, m) { return m >= CULTURES[k].s[0] && m <= CULTURES[k].s[1]; }
function attente(k, m) { var c = CULTURES[k]; return c.r ? (c.r - m + 12) % 12 : c.d; }
function plusMois(m, n) { return (m - 1 + n) % 12 + 1; }
var PONTE = [1, 2, 3, 4, 5, 5, 5, 4, 4, 3, 2, 1];             // œufs par poule et par semaine : moins quand les jours sont courts
function au(a, b) { return a + Math.floor(Math.random() * (b - a + 1)); }
function melange(a) { a = a.slice(); for (var i = a.length - 1; i > 0; i--) { var j = au(0, i), t = a[i]; a[i] = a[j]; a[j] = t; } return a; }
function s(n, un, des) { return n + ' ' + (n > 1 ? des : un); }
function trois(bon, faux) { var l = [bon]; faux.concat([bon + 1, bon + 2, bon + 3]).forEach(function (x) { if (l.length < 3 && x > 0 && l.indexOf(x) < 0) l.push(x); }); return melange(l); }
function graines(m) {                                      // trois sachets : ce qui se sème ce mois-ci, et des erreurs qui s'expliquent
  var ok = melange(Object.keys(CULTURES).filter(function (k) { return semable(k, m); })), non = melange(Object.keys(CULTURES).filter(function (k) { return !semable(k, m); })); if (!ok.length) return []; var n = Math.min(ok.length, 2); return melange(ok.slice(0, n).concat(non).slice(0, 3));
}
function periode(k) { var c = CULTURES[k].s; return 'de ' + MOIS[c[0] - 1] + ' à ' + MOIS[c[1] - 1]; }
/* le travail de la saison : une question qui se voit sur l'image. d = les données, pour le contrôle */
function travail(m, f, petit) {
  var a, b, n;
  if (m === 12 || m < 3) { n = Math.min(4, 2 + (f.a.chevre ? 1 : 0) + (f.a.mouton > 1 ? 1 : 0)); a = petit ? au(2, 3) : au(4, 9); return { t: 'partage', d: { n: n, k: a }, icone: 'foin', nom: 'Le foin', texte: 'En hiver, l’herbe ne pousse presque plus. Partage <b>' + n * a + ' bottes de foin</b> entre <b>' + n + ' animaux</b> : combien chacun ?', bon: a, choix: trois(a, [a + 1, a - 1, n]), aide: 'Donne une botte à chacun, puis encore une… Il faut que ' + n + ' fois ta réponse fasse ' + n * a + '.', fin: n * a + ' ÷ ' + n + ' = ' + a + '. Chacun a ' + s(a, 'botte', 'bottes') + ' : personne n’aura faim.' }; }
  if (m === 3) { n = petit ? au(5, 8) : 8; if (petit) { a = au(1, n - 2); return { t: 'couvee', d: { n: n, a: a }, icone: 'poussin', nom: 'La couvée', texte: 'La poule couve <b>' + n + ' œufs</b>. <b>' + s(a, 'poussin est né', 'poussins sont nés') + '</b>. Combien d’œufs restent à éclore ?', bon: n - a, choix: trois(n - a, [n - a + 1, n - a - 1, a]), aide: 'Compte les œufs qui sont encore entiers.', fin: n + ' − ' + a + ' = ' + (n - a) + '. Un poussin grandira ici : tu as une poule de plus !' }; }
    a = au(5, 18); return { t: 'couvee', d: { n: n, jours: a }, icone: 'poussin', nom: 'La couvée', texte: 'Un poussin sort de l’œuf au bout de <b>21 jours</b>. La poule couve depuis <b>' + a + ' jours</b>. Dans combien de jours naîtront les poussins ?', bon: 21 - a, choix: trois(21 - a, [22 - a, 20 - a, 31 - a]), aide: 'Pars de ' + a + ' et avance jusqu’à 21.', fin: '21 − ' + a + ' = ' + (21 - a) + '. Un des poussins restera ici : tu as une poule de plus !' }; }
  if (m < 6) { n = f.a.mouton; a = petit ? 2 : au(3, 6); return { t: 'tonte', d: { n: n, k: a }, icone: 'laine', nom: 'La tonte', texte: 'On tond les moutons avant la chaleur. <b>' + s(n, 'mouton', 'moutons') + '</b>, et <b>' + a + ' pelotes</b> de laine chacun : combien de pelotes en tout ?', bon: n * a, choix: trois(n * a, [n + a, n * a + a, n * a - 1]), aide: 'Compte ' + a + ' pelotes pour chaque mouton.', fin: n + ' × ' + a + ' = ' + n * a + ' pelotes. Et les moutons ont moins chaud !', donne: ['laine', n * a] }; }
  if (m < 9) { a = petit ? au(2, 3) : au(3, 7); b = petit ? au(2, 4) : au(4, 9); n = m === 6; return { t: 'bottes', d: { a: a, b: b, foin: n }, icone: n ? 'foin' : 'paille', nom: n ? 'Les foins' : 'La paille', texte: (n ? 'L’herbe coupée a séché au soleil : c’est du foin.' : 'Le blé est moissonné : ses tiges font la paille.') + ' <b>' + a + ' rangées de ' + b + ' bottes</b>. Combien en tout ?', bon: a * b, choix: trois(a * b, [a + b, a * b + b, a * b - 1]), aide: 'Compte par rangées : ' + b + ', ' + 2 * b + (a > 2 ? ', ' + 3 * b : '') + (a > 3 ? '…' : '.'), fin: a + ' × ' + b + ' = ' + a * b + ' bottes, bien à l’abri dans la grange.' }; }
  if (petit) { a = au(3, 8); return { t: 'pommes', d: { a: a, n: 10 }, icone: 'pomme', nom: 'Les pommes', texte: 'Une caisse a <b>10 places</b>. Il y a déjà <b>' + a + ' pommes</b>. Combien en faut-il encore ?', bon: 10 - a, choix: trois(10 - a, [11 - a, 9 - a, a]), aide: 'Compte les places vides dans la caisse.', fin: a + ' + ' + (10 - a) + ' = 10. La caisse est pleine !', donne: ['pomme', f.a.arbre_ete ? 10 : 4] }; }
  a = au(2, 6); b = au(2, 9); return { t: 'pommes', d: { a: a * 10 + b, n: 10, c: a }, icone: 'pomme', nom: 'Les pommes', texte: 'Il y a <b>' + (a * 10 + b) + ' pommes</b> cueillies, et <b>10 places</b> par caisse. Combien de caisses pour toutes les ranger ?', bon: a + 1, choix: trois(a + 1, [a, b, a * 10 + b - 10]), aide: 'Avec ' + a + ' caisses, tu ranges ' + a * 10 + ' pommes. Et les autres ?', fin: a + ' caisses pleines, et une de plus pour les ' + b + ' dernières : ' + (a + 1) + ' caisses.', donne: ['pomme', f.a.arbre_ete ? 10 : 4] };
}
function client(f, petit, fort) {
  var l = Object.keys(f.s).filter(function (k) { return f.s[k] > 0; }); if (!l.length) return null; var k = l[au(0, l.length - 1)], p = PRODUITS[k], n = au(1, Math.min(f.s[k], petit ? Math.max(1, Math.floor(8 / p.prix)) : fort ? 9 : 6)), t = n * p.prix, g = [5, 10, 20, 50].filter(function (x) { return x > t; })[0];
  if (petit || !fort) return { k: k, n: n, total: t, texte: 'Bonjour ! Je voudrais <b>' + s(n, p.un, p.des) + '</b>. ' + (n > 1 ? 'Chaque ' + p.un + ' coûte ' : 'Cela coûte ') + s(p.prix, 'pièce', 'pièces') + '. Je te dois combien ?', bon: t, choix: trois(t, [n + p.prix, t + p.prix, t - 1]), aide: n > 1 ? 'Compte ' + s(p.prix, 'pièce', 'pièces') + ' pour chaque ' + p.un + '.' : 'Regarde les pièces sous l’image, et compte-les.', fin: (n > 1 ? n + ' × ' + p.prix + ' = ' + t + '. ' : '') + 'Tu gagnes ' + s(t, 'pièce', 'pièces') + '.' };
  return { k: k, n: n, total: t, donne: g, texte: 'Je voudrais <b>' + s(n, p.un, p.des) + '</b>, à ' + s(p.prix, 'pièce', 'pièces') + ' l’unité. Voici <b>' + g + ' pièces</b>. Combien me rends-tu ?', bon: g - t, choix: trois(g - t, [t, g - t + 1, g - n]), aide: 'Le prix : ' + n + ' × ' + p.prix + ' = ' + t + '. Puis va de ' + t + ' jusqu’à ' + g + '.', fin: g + ' − ' + t + ' = ' + (g - t) + '. Tu gagnes ' + s(t, 'pièce', 'pièces') + '.' };
}
function neuve() { return { m: 3, an: 1, or: 10, a: { poule: 2, mouton: 2 }, p: [null, null, null, null, null, null], s: { lait: 1 }, o: 3, fait: {}, jour: '' }; }
function entier(x, a, b, d) { return Number.isInteger(x) && x >= a && x <= b ? x : d; }
function relire(x) {                                         // une ferme abîmée est réparée : on garde tout ce qui a un sens
  var f = neuve(); if (!x || typeof x !== 'object') return f; f.m = entier(x.m, 1, 12, 3); f.an = entier(x.an, 1, 999, 1); f.or = entier(x.or, 0, 99999, 10); f.o = entier(x.o, 0, 99, 0); f.jour = typeof x.jour === 'string' ? x.jour : '';
  var a = x.a && typeof x.a === 'object' ? x.a : {}, st = x.s && typeof x.s === 'object' ? x.s : null; Object.keys(BOUTIQUE).forEach(function (k) { var n = entier(a[k], 0, PLUSIEURS[k] || 1, 0); if (n > (f.a[k] || 0)) f.a[k] = n; }); if (st) { f.s = {}; Object.keys(PRODUITS).forEach(function (k) { var n = entier(st[k], 0, 999, 0); if (n) f.s[k] = n; }); }
  if (Array.isArray(x.p)) f.p = f.p.map(function (_, i) { var q = x.p[i]; return q && CULTURES[q.k] ? { k: q.k, r: entier(q.r, 0, 12, 0), d: Math.max(1, entier(q.d, 1, 12, 1)) } : null; }); ['oeufs', 'travail', 'marche'].forEach(function (k) { if (x.fait && x.fait[k]) f.fait[k] = k === 'marche' ? entier(x.fait[k], 0, 9, 0) : 1; }); return f;
}
/* un mois passe : ce qui pousse avance, la vache donne son lait ; ce qui est mûr attend */
function avancer(f) {
  f.m = plusMois(f.m, 1); if (f.m === 3) f.an++; f.fait = {}; f.p.forEach(function (q) { if (q && q.r) q.r--; }); ajoute(f, 'lait', 1); if (f.a.chevre) ajoute(f, 'fromage', 1); if (f.a.ruche && f.m > 5 && f.m < 9) ajoute(f, 'miel', 1); return f;
}
function ajoute(f, k, n) { f.s[k] = Math.min(999, (f.s[k] || 0) + n); }
function panier(f) { return f.a.poule * PONTE[f.m - 1] + f.o; }
var api = { CULTURES: CULTURES, PRODUITS: PRODUITS, BOUTIQUE: BOUTIQUE, MOIS: MOIS, semable: semable, attente: attente, plusMois: plusMois, graines: graines, travail: travail, client: client, neuve: neuve, relire: relire, avancer: avancer, panier: panier };
if (typeof document === 'undefined') { module.exports = api; return; }

/* ───── ce qui sert partout ───── */
var D = window.Dessins, JR = window.Joueurs, $ = function (i) { return document.getElementById(i); }, CLE = 'ferme-quatre-saisons-1-journal', CLE2 = 'ferme-quatre-saisons-1-mienne';
function lire(k, d) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' ? v : d; } catch (e) { return d; } }
function ecrire(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* mémoire pleine */ } }
var J = lire(CLE, {}), F = relire(J.ferme), muet = J.muet === true, faits = lire(CLE2, []); faits = (Array.isArray(faits) ? faits : []).filter(function (x, i, t) { return typeof x === 'string' && t.indexOf(x) === i; });
function garder() { ecrire(CLE, { muet: muet, ferme: F }); }
function noter(x) { if (faits.indexOf(x) < 0) { faits.push(x); ecrire(CLE2, faits); } }      // une fois chacun : première récolte, chaque achat, chaque année
function niveau() { try { var d = JR && JR.difficulte && JR.actif() ? JR.difficulte() : null; return d === null || isNaN(d) ? 7 : d; } catch (e) { return 7; } }
var petit = niveau() < 6.5, fort = niveau() >= 7.5;
function resultat(ok) { try { if (JR && JR.actif()) JR.resultat(ok); } catch (e) { /* sans joueur */ } }
function typo(t) { return String(t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/ ([×÷=−+]) /g, '\u00a0$1\u00a0').replace(/(\d) (œufs|jours|mois|pièces?|bottes?|pelotes?|pommes?)/g, '$1\u00a0$2'); }
function parle(t) { return t.replace(/<[^>]+>/g, '').replace(/×/g, 'fois').replace(/÷/g, 'divisé par').replace(/−/g, 'moins'); }
window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); }); document.addEventListener('visibilitychange', function () { if (document.hidden && window.speechSynthesis) speechSynthesis.cancel(); });
function dire(t) { if (muet || !window.speechSynthesis) return; try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(parle(t)); u.lang = 'fr-FR'; u.rate = .95; var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); u.voice = v.filter(function (x) { return /FR/.test(x.lang); })[0] || v[0] || null; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } }
var ctx = null;
function notes(l, sorte, vol) { if (muet) return; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); l.forEach(function (f, i) { var o = ctx.createOscillator(), g = ctx.createGain(), t = ctx.currentTime + i * .1; o.type = sorte || 'triangle'; o.frequency.value = f; g.gain.setValueAtTime(.0001, t); g.gain.exponentialRampToValueAtTime(vol || .13, t + .02); g.gain.exponentialRampToValueAtTime(.0001, t + .26); o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + .3); }); } catch (e) { /* sans son */ } }
var bien = function () { notes([523, 659, 784]); }, oups = function () { notes([330, 262]); }, clic = function () { notes([520]); };

/* ───── la ferme, dessinée ───── */
var K = '#3b2a20', TRAIT = 'stroke="' + K + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"';
var CIEL = { printemps: ['#bfe6ff', '#f2fbff'], ete: ['#8fd3fb', '#fff6d2'], automne: ['#d6e4ec', '#ffe9c9'], hiver: ['#c4d6e6', '#f3f8fc'] }, PRE = { printemps: ['#bfe58a', '#94d25c'], ete: ['#e9d873', '#9fcf5a'], automne: ['#e8b36c', '#c5bd62'], hiver: ['#e3ecf4', '#f8fbfe'] };
function rep(n, g) { var t = ''; for (var i = 0; i < n; i++) t += g(i); return t; }
function mets(id, x, y, t, miroir) { return '<svg x="' + x + '" y="' + y + '" width="' + t + '" height="' + t + '" viewBox="0 0 100 100" overflow="visible">' + (miroir ? '<g transform="translate(100 0) scale(-1 1)">' + D.g(id) + '</g>' : D.g(id)) + '</svg>'; }
function bete(id, x, y, t, c, miroir) { return '<g class="vit ' + (c || '') + '" data-b="' + id + '"><ellipse cx="' + (x + t / 2) + '" cy="' + (y + t * .9) + '" rx="' + t * .34 + '" ry="' + t * .06 + '" fill="' + K + '" opacity=".14"/>' + mets(id, x, y, t, miroir) + '</g>'; }
function x0(p, k, x, y, j) { return p < (k === 'ble' ? .1 : .3) ? '<g fill="#ffe0a3" stroke="' + K + '" stroke-width="2"><ellipse cx="' + (x + 9) + '" cy="' + (y + 24 + j % 2 * 14) + '" rx="6" ry="4"/><ellipse cx="' + (x + 20) + '" cy="' + (y + 52 - j % 2 * 12) + '" rx="6" ry="4"/></g>' : mets(k === 'ble' ? 'blevert' : 'pousse', x - 4, y + 12 - p * 12, 36 + p * 14); }
// sur un petit téléphone debout, deux rangées de carrés seraient trop petites pour le doigt : une seule rangée, plus haute
function rangee() { var r = $('scene').getBoundingClientRect(), e = Math.min(r.width, r.height) / 600, l = Math.min(140, (r.width / e - 24) / 6); return e * 80 < 40 && l * e >= 46 ? l : 0; }
function carre(q, i, choisi) {
  var g = rangee(), L = g ? g - 6 : 140, H = g ? 150 : 80, x = g ? 300 + (i - 3) * g + 3 : 82 + i % 3 * 147, y0 = g ? 426 : 416 + Math.floor(i / 3) * 88, y = y0 + (H - 80) / 2, hiver = saison(F.m) === 'hiver', t = '<g data-p="' + i + '" role="button" tabindex="0" aria-label="Carré ' + (i + 1) + (q ? ' : ' + CULTURES[q.k].nom + (q.r ? '' : ', à récolter') : ' : vide') + '"><rect x="' + x + '" y="' + y0 + '" width="' + L + '" height="' + H + '" rx="16" fill="' + (hiver && !q ? '#b59a86' : '#9a6440') + '" stroke="' + (choisi ? '#fff' : K) + '" stroke-width="' + (choisi ? 7 : 3) + '"/>' + rep(g ? 5 : 3, function (j) { var o = (L - 28) / 4; return '<path d="M' + (x + 14) + ' ' + (y0 + 24 + j * (g ? 26 : 20)) + 'q' + o + ' -7 ' + 2 * o + ' 0t' + 2 * o + ' 0" fill="none" stroke="#7b4a2b" stroke-width="4" stroke-linecap="round"/>'; });
  x -= (140 - L) / 2; if (q) { var p = 1 - q.r / q.d; t += q.r ? rep(3, function (j) { return x0(p, q.k, x + 6 + j * 31, y, j); }) + '<path d="M' + (x + 117) + ' ' + (y + 74) + 'V' + (y + 40) + '" stroke="#e8c9a0" stroke-width="6" stroke-linecap="round"/><rect x="' + (x + 98) + '" y="' + (y + 8) + '" width="38" height="38" rx="9" fill="#fff8ea" ' + TRAIT + '/>' + mets(q.k, x + 101, y + 11, 32) : '<g class="mur">' + rep(3, function (j) { return mets(q.k, x + 3 + j * 43, y - 8 + j % 2 * 12, 50); }) + '</g>'; } else if (hiver) t += '<path d="M' + (x + 16) + ' ' + (y + 12) + 'q50 -12 108 2" stroke="#fff" stroke-width="9" stroke-linecap="round" fill="none"/>';
  return t + '</g>';
}
function ferme(choisi) {
  var z = saison(F.m), a = F.a, arbre = 'arbre_' + z, c = PRE[z], t = '<defs><linearGradient id="cl" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="' + CIEL[z][0] + '"/><stop offset="1" stop-color="' + CIEL[z][1] + '"/></linearGradient></defs><rect x="-500" y="-400" width="1600" height="700" fill="url(#cl)"/>';
  t += z === 'ete' ? mets('ete', 96, 34, 86) : '<g fill="#fff" opacity=".9"><ellipse cx="170" cy="86" rx="52" ry="20"/><ellipse cx="190" cy="70" rx="28" ry="20"/><ellipse cx="368" cy="50" rx="40" ry="15"/></g>';
  t += '<path d="M-500 214Q-80 110 200 196T700 170T1100 200V420H-500Z" fill="' + c[0] + '" ' + TRAIT + '/>' + (a.moulin ? mets('moulin', 232, 84, 128) : '') + (a.arbre_ete ? mets(arbre, 78, 112, 92) + mets(arbre, 136, 92, 92) + mets(arbre, 178, 128, 88) : mets(arbre, 96, 104, 100)) + mets('etable', 362, 74, 160);
  t += '<path d="M-500 238Q60 206 300 230T1100 224V1000H-500Z" fill="' + c[1] + '" ' + TRAIT + '/>' + '<g data-b="poulailler">' + mets('poulailler', 80, 214, 96) + '</g>';
  if (a.ruche) t += mets('ruche', 462, 222, 60); if (a.mare) t += mets('mare', 350, 290, 118) + bete('canard', 372, 270, 56, 'c');
  t += bete('vache', 236, 226, 104, 'b'); for (var i = 0; i < a.mouton; i++) t += bete('mouton', [404, 330, 452, 288][i], [230, 216, 262, 304][i], 70, i % 2 ? 'c' : '', i % 2);
  if (a.chevre) t += bete('chevre', 244, 312, 70, 'b'); if (a.lapin) t += bete('lapin', 470, 326, 52, 'c'); for (i = 0; i < a.poule; i++) t += bete('poule', [92, 146, 184, 118, 72, 206][i], [296, 322, 284, 330, 328, 326][i], 48, ['', 'b', 'c'][i % 3], i % 2);
  t += '<path d="M-500 404H1100M-500 390H1100" stroke="#a8703f" stroke-width="6"/>' + rep(24, function (j) { return '<rect x="' + (-504 + j * 68) + '" y="376" width="11" height="36" rx="4" fill="#e8c9a0" ' + TRAIT + '/>'; }) + F.p.map(function (q, j) { return carre(q, j, choisi === j); }).join('');
  if (z === 'hiver') t += '<g class="neige" fill="#fff">' + rep(26, function (j) { return '<circle cx="' + (j * 83 % 620 - 10) + '" cy="' + j * 47 % 380 + '" r="' + (3 + j % 3) + '" style="animation-delay:-' + j * .7 % 6 + 's"/>'; }) + '</g>';
  scene(t);
}
function scene(t) { $('scene').innerHTML = '<svg viewBox="0 0 600 600" preserveAspectRatio="' + (t.indexOf(TABLE) === 0 ? 'xMidYMid meet' : 'xMidYMax meet') + '" role="img"><g class="arrive">' + t + '</g></svg>'; }
var TABLE = '<rect x="-500" y="-400" width="1600" height="1600" fill="#f7dfb4"/><path d="M-500 130H1100M-500 270H1100M-500 410H1100M-500 550H1100" stroke="#e6c48d" stroke-width="5"/>';
function piece(x, y, r) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="#ffcf33" stroke="#b97a12" stroke-width="' + r * .2 + '"/><path d="M' + (x - r * .4) + ' ' + (y - r * .35) + 'q' + r * .3 + ' ' + -r * .3 + ' ' + r * .6 + ' 0" stroke="#fff3b0" stroke-width="' + r * .18 + '" fill="none" stroke-linecap="round"/>'; }

/* ───── le déroulé ───── */
var S = {}, dernier = '';
function consigne(t, sorte, sansVoix) { dernier = t; $('dit').innerHTML = typo(t); $('consigne').className = sorte || ''; $('consigne').querySelector('.chef').innerHTML = D.svg('poule'); if (!sansVoix) dire(t); }
function bas(h, c) { $('bas').className = c || ''; $('bas').innerHTML = h; }
function tete() { var m = MOIS[F.m - 1]; $('mois').textContent = m[0].toUpperCase() + m.slice(1); $('bourse').textContent = F.or; $('bourse').setAttribute('aria-label', F.or + ' pièces'); document.body.dataset.saison = saison(F.m); }
function bouton(a, mot, c) { return '<button type="button" class="' + (c || 'reponse') + '" data-a="' + a + '">' + typo(mot) + '</button>'; }
function menu(t, sorte) {
  S = { e: 'menu' }; tete(); ferme(); garder(); var mur = F.p.filter(function (q) { return q && !q.r; }).length, libre = F.p.filter(function (q) { return !q; }).length, w = travail(F.m, F, petit), st = Object.keys(F.s).reduce(function (x, k) { return x + F.s[k]; }, 0), n = panier(F), froid = !graines(F.m).length;
  consigne(t || accueil(), sorte); var tuile = function (a, img, mot, sous, c) { return '<button type="button" class="travail ' + (c || '') + '" data-a="' + a + '">' + D.svg(img) + '<span>' + typo(mot) + '<small>' + typo(sous) + '</small></span></button>'; };
  bas(tuile('potager', 'pousse', 'Le potager', mur ? mur + ' à récolter' : libre ? froid ? 'la terre se repose' : s(libre, 'carré libre', 'carrés libres') : 'tout pousse', mur ? 'pret' : libre && !froid ? '' : 'fait') + tuile('oeufs', 'oeuf', 'Les œufs', F.fait.oeufs ? 'bien rangés' : s(n, 'œuf à ranger', 'œufs à ranger'), F.fait.oeufs ? 'fait' : '') + tuile('travail', w.icone, w.nom, F.fait.travail ? 'c’est fait' : 'le travail du mois', F.fait.travail ? 'fait' : '') + tuile('marche', 'grains', 'Le marché', st ? s(st, 'chose à vendre', 'choses à vendre') : 'le panier est vide', st ? '' : 'fait') + bouton('suivant', 'Mois suivant', 'gros'), 'menu');
}
function accueil() { var z = { printemps: 'Au printemps, la terre se réchauffe. C’est le moment de semer !', ete: 'En été, tout pousse et tout mûrit.', automne: 'En automne, on récolte, et on sème le blé.', hiver: 'En hiver, la terre se repose. Pas les fermiers !' }; return z[saison(F.m)]; }
function potager(i, t, sorte) {
  if (i === undefined || i === null) { i = F.p.findIndex(function (q) { return q && !q.r; }); if (i < 0) i = F.p.findIndex(function (q) { return !q; }); if (i < 0) i = 0; }
  var q = F.p[i], c = q && CULTURES[q.k]; S = { e: 'potager', i: i, faute: 0 }; tete();
  if (q && !q.r) return recolter(i); ferme(i);
  if (q) { consigne((t ? t + ' ' : '') + c.nom[0].toUpperCase() + c.nom.slice(1) + ' pousse. On récolte en <b>' + MOIS[plusMois(F.m, q.r) - 1] + '</b>, dans ' + q.r + ' mois.', sorte); return bas(bouton('menu', 'Toute la ferme', 'retourne'), ''); }
  var g = graines(F.m); if (!g.length) { consigne('En ' + MOIS[F.m - 1] + ', il fait trop froid pour semer dehors. La terre se repose jusqu’en mars.'); return bas(bouton('menu', 'Toute la ferme', 'retourne'), ''); }
  consigne((t ? t + ' ' : '') + 'Nous sommes en <b>' + MOIS[F.m - 1] + '</b>. Que peut‑on semer ou planter dans ce carré ?', sorte); bas(g.map(function (k) { return '<button type="button" class="carte" data-g="' + k + '">' + D.svg(k) + typo(c2(k)) + '</button>'; }).join('') + bouton('menu', 'Toute la ferme', 'retourne'), 'trois');
}
function c2(k) { var n = CULTURES[k].nom; return n[0].toUpperCase() + n.slice(1); }
function semer(k, b) {
  var i = S.i, c = CULTURES[k]; if (!semable(k, F.m)) { S.faute++; oups(); b.disabled = true; return consigne(c2(k) + ', c’est ' + (c.s[1] - c.s[0] === 1 ? 'en ' + MOIS[c.s[0] - 1] + ' ou en ' + MOIS[c.s[1] - 1] : periode(k)) + '. ' + (k === 'ble' ? 'Il passe l’hiver dans la terre.' : F.m < c.s[0] ? 'Il fait encore trop froid.' : 'Maintenant, c’est trop tard : le froid arriverait avant la récolte.'), 'non'); }
  resultat(!S.faute); var n = attente(k, F.m), r = plusMois(F.m, n); F.p[i] = { k: k, r: n, d: n }; garder(); notes([392, 494, 587]); ferme(i);
  if (petit) { consigne('Bien vu ! ' + c.mot + ' On récolte en <b>' + MOIS[r - 1] + '</b>.', 'bien'); return apresCarre(); }
  S.faute = 0; S.mois = r; consigne(c.mot + ' On est en <b>' + MOIS[F.m - 1] + '</b>, et il lui faut <b>' + n + ' mois</b>. En quel mois va‑t‑on récolter ?', 'bien'); bas(melange([r, plusMois(r, 1), plusMois(r, 11)]).map(function (m) { return '<button type="button" class="reponse" data-m="' + m + '">' + MOIS[m - 1] + '</button>'; }).join(''), 'reponses');
}
function apresCarre() { var libre = F.p.some(function (q) { return !q || !q.r; }); bas((libre ? bouton('autreCarre', 'Un autre carré', 'gros') : '') + bouton('menu', 'Toute la ferme', libre ? 'retourne' : 'gros'), ''); }
function recolter(i) {
  var q = F.p[i], c = CULTURES[q.k], pain = q.k === 'ble' && F.a.moulin, n = c.n; F.p[i] = null; ajoute(F, pain ? 'pain' : q.k, n); noter('recolte-' + q.k); garder(); bien(); ferme(i); S = { e: 'recolte', i: i };
  consigne('Belle récolte ! <b>' + s(n, c.un, c.des) + '</b>' + (pain ? '. Le moulin en fait de la farine, et le four, <b>' + n + ' pains</b>.' : ', au panier pour le marché.'), 'bien'); apresCarre();
}
/* les œufs, par boîtes de six */
function oeufs() { var n = panier(F); S = { e: 'oeufs', n: n, r: 0, faute: 0 }; if (F.fait.oeufs) return menu('Les œufs de ce mois-ci sont déjà rangés' + (F.o ? '. Il en reste ' + F.o + ' pour la prochaine boîte.' : ' !')); dessineOeufs(); var b = Math.floor(n / 6);
  if (petit) { consigne('Voici les œufs de la semaine : <b>' + n + '</b>. Touche-les pour les ranger, 6 par boîte.'); return bas(bouton('range', 'Ranger un œuf', 'gros') + bouton('menu', 'Toute la ferme', 'retourne'), ''); } questionOeufs(b); }
function questionOeufs(b) { var n = S.n, r = n % 6, l = [[b, r]], ajout = function (x, y) { if (l.length < 3 && x >= 0 && y >= 0 && !l.some(function (z) { return z[0] === x && z[1] === y; })) l.push([x, y]); }; ajout(b + 1, r); if (r) ajout(b, r - 1); ajout(b, r + 1); if (b) ajout(b - 1, r); S.b = b; S.rep = l;
  consigne((petit ? 'C’est rangé ! ' : 'Voici les <b>' + n + ' œufs</b> de la semaine. On les range par <b>6</b>. ') + 'Combien de boîtes pleines, et combien d’œufs restent ?'); bas(melange(l).map(function (x) { return '<button type="button" class="reponse" data-o="' + x.join('-') + '">' + typo(s(x[0], 'boîte', 'boîtes') + ', reste\u00a0' + x[1]) + '</button>'; }).join('') + bouton('menu', 'Toute la ferme', 'retourne'), 'reponses'); }
function dessineOeufs() {
  var n = S.n - S.r, B = Math.ceil(S.n / 6), P = 7, t = TABLE, co = B > 4 ? 3 : 2, L = co === 3 ? 148 : 200, H = co === 3 ? 92 : 112, e = L / 3.5; t += rep(n, function (i) { var l = n > 21 ? 11 : P, w = 430 / l; return '<g data-q="1">' + mets('oeuf', 85 + i % l * w + (w - Math.min(62, w * 1.05)) / 2, 74 + Math.floor(i / l) * Math.min(72, w * 1.15), Math.min(62, w * 1.05)) + '</g>'; });
  t += rep(B, function (b) { var x = 300 - Math.min(co, B) * (L + 10) / 2 + b % co * (L + 10) + 5, y = 314 + Math.floor(b / co) * (H + 14), dedans = Math.max(0, Math.min(6, S.r - b * 6)); return '<rect x="' + x + '" y="' + y + '" width="' + L + '" height="' + H + '" rx="16" fill="' + (dedans === 6 ? '#bfe2a4' : '#b8c9d6') + '" ' + TRAIT + '/>' + rep(6, function (i) { var cx = x + L * (.2 + i % 3 * .3), cy = y + H * (.28 + Math.floor(i / 3) * .45); return '<circle cx="' + cx + '" cy="' + cy + '" r="' + e * .4 + '" fill="#8ea3b3"/>' + (i < dedans ? mets('oeuf', cx - e * .5, cy - e * .58, e) : ''); }); }); scene(t);
}
function rangeUn() { if (S.e !== 'oeufs' || S.r >= S.n || !petit) return; S.r++; notes([400 + S.r % 6 * 50]); dessineOeufs(); if (S.r === S.n) questionOeufs(Math.floor(S.n / 6)); }
/* une question avec trois réponses : le travail du mois, le marché */
function poser(o, e) { S = { e: e, o: o, faute: 0 }; consigne(o.texte); bas(o.choix.map(function (x) { return '<button type="button" class="reponse" data-r="' + x + '">' + x + '</button>'; }).join('') + bouton('menu', 'Toute la ferme', 'retourne'), 'trois'); }
function dessineTravail(o, fini) {
  var d = o.d, t = TABLE, i;
  if (o.t === 'partage') { var A = ['vache', 'mouton', 'mouton', F.a.chevre ? 'chevre' : 'mouton'].slice(0, d.n), w = 440 / d.n; if (F.a.chevre) A[d.n - 1] = 'chevre'; t += A.map(function (x, j) { var k = Math.min(108, w - 6); return mets(x, 80 + j * w + (w - k) / 2, 440 - k * .35, k) + '<rect x="' + (84 + j * w) + '" y="' + 326 + '" width="' + (w - 8) + '" height="66" rx="14" fill="#fff" opacity=".6"/>' + (fini ? rep(d.k, function (z) { var c = Math.ceil(d.k / 2), p = Math.min(38, (w - 14) / c); return mets('foin', 88 + j * w + z % c * p, 326 + Math.floor(z / c) * 30, Math.min(38, p * 1.15)); }) : ''); }).join(''); if (!fini) { var T = d.n * d.k, c = T > 20 ? 9 : 6, p = 430 / c; t += rep(T, function (z) { return mets('foin', 85 + z % c * p, 86 + Math.floor(z / c) * p * .84, p); }); } }
  if (o.t === 'couvee') { t += mets('poule', 190, 64, 220) + '<path d="M70 330Q300 270 530 330L496 520Q300 580 104 520Z" fill="#dba955" ' + TRAIT + '/>' + rep(d.n, function (j) { var ne = fini && !d.a || d.a && (j < d.a || fini); return mets(ne ? 'poussin' : 'oeuf', 108 + j % 4 * 98, 316 + Math.floor(j / 4) * 100, 92); }); if (d.jours) t += '<rect x="376" y="92" width="150" height="104" rx="18" fill="#fff" ' + TRAIT + '/><path d="M376 122H526" stroke="#e5483b" stroke-width="18"/><text x="451" y="172" font-size="42">jour ' + d.jours + '</text>'; }
  if (o.t === 'tonte') t += rep(d.n, function (j) { var w = 440 / d.n, k = Math.min(168, w); return mets('mouton', 80 + j * w + (w - k) / 2, 150, k) + rep(d.k, function (z) { var c = Math.min(3, d.k), p = Math.min(58, (w - 6) / c); return mets('laine', 80 + j * w + (w - p * c) / 2 + z % c * p, 340 + Math.floor(z / c) * p, p); }); });
  if (o.t === 'bottes') { var p2 = Math.min(440 / d.b, 440 / d.a, 92); t += rep(d.a * d.b, function (z) { return mets(d.foin ? 'foin' : 'paille', 300 - d.b * p2 / 2 + z % d.b * p2, 320 - d.a * p2 / 2 + Math.floor(z / d.b) * p2, p2); }); }
  if (o.t === 'pommes') { if (d.c === undefined) { t += '<rect x="80" y="190" width="440" height="220" rx="20" fill="#d9a066" ' + TRAIT + '/>' + rep(10, function (z) { var x = 122 + z % 5 * 89, y = 246 + Math.floor(z / 5) * 100; return '<circle cx="' + x + '" cy="' + y + '" r="37" fill="#b87b45"/>' + (z < d.a || fini ? mets('pomme', x - 40, y - 44, 80) : ''); }); } else { var nb = d.c + 1; t += rep(fini ? nb : d.c, function (j) { var x = 82 + j % 3 * 148, y = 120 + Math.floor(j / 3) * 124, m = Math.min(10, d.a - j * 10); return '<rect x="' + x + '" y="' + y + '" width="140" height="104" rx="14" fill="#d9a066" ' + TRAIT + '/>' + rep(m, function (z) { return mets('pomme', x + 5 + z % 5 * 26, y + 14 + Math.floor(z / 5) * 40, 28); }); }); if (!fini) t += rep(d.a - d.c * 10, function (z) { return mets('pomme', 86 + z * 48, 520, 46); }); } }
  scene(t);
}
function marche() {
  tete(); var c = client(F, petit, fort); if (!c) { S = { e: 'marche' }; scene(TABLE + mets('grains', 170, 220, 260)); consigne('Ton panier est vide. Récolte au potager ou range les œufs : tu auras de quoi vendre !'); return bas(bouton('boutique', 'Agrandir la ferme', 'gros') + bouton('menu', 'Toute la ferme', 'retourne'), ''); }
  if ((F.fait.marche || 0) >= 3) { S = { e: 'marche' }; scene(etal()); consigne('Le marché est fini pour ce mois-ci. Il te reste ' + s(Object.keys(F.s).reduce(function (x, k) { return x + F.s[k]; }, 0), 'chose', 'choses') + ' à vendre le mois prochain.'); return bas(bouton('boutique', 'Agrandir la ferme', 'gros') + bouton('menu', 'Toute la ferme', 'retourne'), ''); }
  poser(c, 'client'); S.qui = ['renard', 'chien', 'herisson', 'chouette', 'cochon', 'cheval'][au(0, 5)]; dessineClient(); $('bas').insertAdjacentHTML('beforeend', bouton('boutique', 'Agrandir la ferme', 'retourne'));
}
function boite(x, y, L, H) { return '<rect x="' + x + '" y="' + y + '" width="' + L + '" height="' + H + '" rx="12" fill="#bfe2a4" ' + TRAIT + '/>' + rep(6, function (i) { return mets('oeuf', x + L * (.2 + i % 3 * .3) - H * .23, y + H * (.27 + Math.floor(i / 3) * .46) - H * .23, H * .46); }); }
function dessineClient() { var c = S.o, p = PRODUITS[c.k], co = c.n > 6 ? 5 : 3, w = Math.min(150, 440 / Math.min(co, c.n)), l = Math.ceil(c.n / co), h = l > 1 ? 118 : 150, e = Math.min(25, (w - 14) / p.prix); scene(TABLE + mets(S.qui, 200, 54, 200) + '<rect x="70" y="250" width="460" height="300" rx="26" fill="#fff8ea" ' + TRAIT + '/>' + rep(c.n, function (i) { var g = i % co, x = 300 + (g - (Math.min(co, c.n - (i - g)) - 1) / 2) * w, y = (l > 1 ? 262 : 312) + (i - g) / co * 142, k = Math.min(h - 34, w - 8); return (c.k === 'oeuf' ? boite(x - k * .48, y + 8, k * .96, k * .7) : mets(c.k, x - k / 2, y, k)) + rep(p.prix, function (j) { return piece(x + (j - (p.prix - 1) / 2) * e, y + h - 12, Math.min(11, e * .47)); }); })); }
function etal() { var l = Object.keys(F.s).filter(function (k) { return F.s[k]; }).slice(0, 12); return TABLE + l.map(function (k, i) { var x = 90 + i % 4 * 108, y = 120 + Math.floor(i / 4) * 134; return (k === 'oeuf' ? boite(x, y + 12, 92, 64) : mets(k, x, y, 90)) + '<text x="' + (x + 45) + '" y="' + (y + 118) + '" font-size="24">' + F.s[k] + '</text>'; }).join(''); }
function boutique(t, sorte) {
  S = { e: 'boutique' }; tete(); ferme(); consigne(t || 'Que veux-tu ajouter à ta ferme ? Tu as <b>' + s(F.or, 'pièce', 'pièces') + '</b>.', sorte);
  bas(Object.keys(BOUTIQUE).map(function (k) { var b = BOUTIQUE[k], eu = (F.a[k] || 0) >= (PLUSIEURS[k] || 1); return '<button type="button" class="carte' + (eu ? ' eu' : '') + '" data-achat="' + k + '">' + D.svg(k) + '<span>' + b.nom.replace(/^Une? /, '') + '</span><span class="prix">' + (eu ? '✓' : '<i class="piece"></i>' + b.prix) + '</span></button>'; }).join('') + bouton('menu', 'Toute la ferme', 'retourne'), 'etal');
}
function acheter(k) {
  var b = BOUTIQUE[k], n = F.a[k] || 0; if (n >= (PLUSIEURS[k] || 1)) { clic(); return consigne(b.dit); } if (F.or < b.prix) { oups(); return consigne(b.nom + ' coûte ' + b.prix + ' pièces. Tu en as ' + F.or + ' : il t’en manque <b>' + (b.prix - F.or) + '</b>. Vends au marché, et reviens !', 'non'); }
  F.or -= b.prix; F.a[k] = n + 1; noter('achat-' + k + '-' + F.a[k]); garder(); bien(); boutique(b.dit, 'bien');
}
function suivant() {
  var an = F.an; avancer(F); if (F.an !== an) noter('an-' + (F.an - 1)); garder(); notes([392, 523]); var mur = F.p.filter(function (q) { return q && !q.r; }), t = F.an !== an ? 'Une année entière ! ' : ''; menu(t + (mur.length ? c2(mur[0].k) + (mur.length > 1 ? ' et d’autres récoltes sont mûres' : (/^la /.test(CULTURES[mur[0].k].nom) ? ' est mûre' : ' est mûr')) + ' ! ' : '') + (mur.length && !petit ? '' : accueil()), mur.length ? 'bien' : '');
}
function reponse(v, b) {
  var o = S.o; if (!o || S.ok) return; if (v !== o.bon) { S.faute++; oups(); b.disabled = true; return consigne(o.aide, 'non'); } S.ok = true; resultat(!S.faute); bien();
  if (S.e === 'client') { F.or += o.total; F.s[o.k] -= o.n; if (!F.s[o.k]) delete F.s[o.k]; F.fait.marche = (F.fait.marche || 0) + 1; garder(); tete(); consigne(o.fin, 'bien'); var reste = F.fait.marche < 3 && Object.keys(F.s).length; return bas((reste ? bouton('marche', 'Client suivant', 'gros') : bouton('boutique', 'Agrandir la ferme', 'gros')) + bouton('menu', 'Toute la ferme', 'retourne'), ''); }
  F.fait.travail = 1; F.or += 2; if (o.donne) ajoute(F, o.donne[0], o.donne[1]); if (o.t === 'couvee' && F.a.poule < PLUSIEURS.poule) F.a.poule++; garder(); tete(); dessineTravail(o, true); consigne(o.fin + ' Et 2 pièces pour ton aide.', 'bien'); bas(bouton('menu', 'Toute la ferme', 'gros'), '');
}
var DITS = { vache: 'La vache broute l’herbe du pré. Elle nous donne du lait.', mouton: 'Le mouton : on tond sa laine au printemps, et elle repousse.', poule: 'La poule picore des graines et des insectes. Elle pond moins quand les jours sont courts.', canard: 'Le canard nage avec ses pattes palmées.', chevre: 'La chèvre grimpe partout. Son lait fait de bons fromages.', lapin: 'Le lapin aime l’herbe et le foin.' };

/* ───── les gestes ───── */
function touche(ev) {
  var p = ev.target.closest('[data-p]'), q = ev.target.closest('[data-q]'), b = ev.target.closest('[data-b]'); if (p) { clic(); return potager(+p.dataset.p); } if (q) return rangeUn(); if (b && S.e === 'menu') { if (b.dataset.b === 'poulailler') { clic(); return oeufs(); } notes([b.dataset.b === 'poule' ? 700 : 240, b.dataset.b === 'poule' ? 760 : 200]); consigne(DITS[b.dataset.b] || ''); }
}
$('scene').addEventListener('click', touche); $('scene').addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); touche(ev); } });
document.addEventListener('click', function (ev) {
  var b = ev.target.closest('button'); if (!b) return; var a = b.dataset.a;
  if (b.id === 'son') { muet = !muet; garder(); majSon(); if (muet && window.speechSynthesis) speechSynthesis.cancel(); else clic(); return; } if (b.id === 'dis') return dire(dernier);
  if (b.dataset.g) return semer(b.dataset.g, b); if (b.dataset.achat) return acheter(b.dataset.achat); if (b.dataset.r) return reponse(+b.dataset.r, b);
  if (b.dataset.m) { if (+b.dataset.m === S.mois) { resultat(!S.faute); bien(); consigne('Oui, en ' + MOIS[S.mois - 1] + ' ! Rendez-vous à la récolte.', 'bien'); return apresCarre(); } S.faute++; oups(); b.disabled = true; return consigne(F.p[S.i].r === 1 ? 'Un mois plus tard : c’est le mois juste après ' + MOIS[F.m - 1] + '.' : 'Compte les mois après ' + MOIS[F.m - 1] + ' : ' + [1, 2, 3].slice(0, F.p[S.i].r > 3 ? 3 : Math.max(1, F.p[S.i].r - 1)).map(function (n) { return MOIS[plusMois(F.m, n) - 1]; }).join(', ') + '… Il faut en compter ' + F.p[S.i].r + '.', 'non'); }
  if (b.dataset.o) { var x = b.dataset.o.split('-').map(Number), n = S.n; if (S.ok) return; if (x[0] * 6 + x[1] !== n || x[1] > 5) { S.faute++; oups(); b.disabled = true; return consigne(petit ? 'Compte les boîtes où les 6 places sont prises. Puis les œufs de la dernière boîte.' : s(x[0], 'boîte', 'boîtes') + ' et ' + x[1] + ', cela ferait ' + x[0] + ' × 6 + ' + x[1] + ' = ' + (x[0] * 6 + x[1]) + ' œufs. Il y en a ' + n + '.', 'non'); }
    S.ok = true; resultat(!S.faute); bien(); S.r = n; dessineOeufs(); if (x[0]) ajoute(F, 'oeuf', x[0]); F.o = x[1]; F.fait.oeufs = 1; garder(); consigne('Oui : ' + x[0] + ' × 6 + ' + x[1] + ' = ' + n + '. ' + (x[0] ? 'Au marché : ' + s(x[0], 'boîte', 'boîtes') + (x[1] ? ', et ' + s(x[1], 'œuf attend', 'œufs attendent') + ' la prochaine.' : ' !') : 'Pas encore de boîte pleine : les œufs attendent.'), 'bien'); return bas(bouton('menu', 'Toute la ferme', 'gros'), ''); }
  if (!a) return; if (a === 'range') return rangeUn(); clic();
  if (a === 'menu') return menu(); if (a === 'potager') return potager(); if (a === 'autreCarre') return potager(); if (a === 'oeufs') return oeufs(); if (a === 'marche') return marche(); if (a === 'boutique') return boutique(); if (a === 'suivant') return suivant();
  if (a === 'travail') { if (F.fait.travail) return menu('Le travail du mois est fait. Bravo ! Il y en aura un autre le mois prochain.'); var o = travail(F.m, F, petit); poser(o, 'travail'); return dessineTravail(o); }
});
function majSon() { $('son').setAttribute('aria-pressed', String(muet)); $('son').setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son'); }
api.etat = function () { return { S: S, F: F }; }; window.Ferme = api; majSon();
/* on revient un autre jour : les poules ont pondu ; on ne perd jamais rien pour être parti */
(function () { var d = new Date(), j = d.getFullYear() + '-' + (d.getMonth() + 1) + '-' + d.getDate(), avant = F.jour; F.jour = j; if (avant && avant !== j) { F.o = Math.min(60, F.o + 6); F.fait.oeufs = 0; menu('Te revoilà ! Les poules ont pondu pendant ton absence : <b>6 œufs de plus</b> dans le panier.', 'bien'); } else menu(avant ? '' : 'Bienvenue dans ta ferme ! Nous sommes en mars. Touche un carré de terre pour semer.'); })();
})();
