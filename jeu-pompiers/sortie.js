// La caserne des pompiers — « Au feu ! » : trois exercices où l'on agit. Le détecteur sonne, la fumée descend, on se baisse, on touche la porte,
// on sort ou on reste à l'abri, on appelle le 112, les pompiers arrivent. La leçon : porte froide et chemin libre, je sors ; porte chaude ou escalier enfumé, je reste, porte fermée.
// Consignes vérifiées : outils-jeux/sources.md, « jeu-pompiers ». Personne n'est blessé ; une erreur explique et l'on continue. Tout est ouvert, rien n'est noté.
(function () {
'use strict';
var ADRESSES = [['4', 'rue des Lilas'], ['12', 'rue du Moulin'], ['7', 'rue de la Fontaine'], ['25', 'rue des Écoles'], ['9', 'place du Marché'], ['31', 'rue du Pont']];
/* une étape : [sorte, scène, consigne, …]. choix : cartes [dessin, mot, bon ?, explication] */
var REVEIL = ['choix', 'chambre', 'Bip ! Bip ! Le détecteur de fumée sonne. Que fais-tu ?', [['appeler', 'Je crie « Au feu ! »', 1, 'Tout le monde t’entend et se réveille.'], ['cacher', 'Je me cache', 0, 'Sous le lit, les pompiers ne te trouveraient pas. On ne se cache jamais.'], ['coussin', 'Je me rendors', 0, 'Le détecteur sonne pour te réveiller. Il faut agir tout de suite.']]];
var BAISSE = ['choix', 'chambre', 'La fumée descend du plafond. Où est le bon air ?', [['baisser', 'En bas : je me baisse', 1, 'La fumée est chaude, elle monte. Près du sol, on respire et on voit mieux.'], ['echelleBois', 'En haut : je grimpe', 0, 'La fumée est chaude, elle monte. En haut, c’est là qu’il y en a le plus.']]];
var FENETRE = ['choix', 'abri', 'La fumée n’entre plus. Comment les pompiers vont-ils te trouver ?', [['fenetre', 'Je me montre à la fenêtre', 1, 'Tu fais de grands signes. On te voit !'], ['placard', 'J’attends dans l’armoire', 0, 'Dans l’armoire, personne ne te voit. On se montre à la fenêtre.']]];
var LINGE = ['linge', 'abri', 'Glisse le linge mouillé en bas de la porte, pour bloquer la fumée.', 'Bien bouché ! Porte fermée et linge mouillé : la fumée reste dehors.'];
var HISTOIRES = [
  { id: 'maison', nom: 'Sortir de la maison', dit: 'La porte est froide, le chemin est libre.', ico: 'sortir', regle: 'Porte froide, chemin libre : je sors, je ferme la porte, et je ne reviens pas.', etapes: [REVEIL, BAISSE,
    ['porte', 'chambre', 'Le feu est-il derrière la porte ? Touche-la avec le dos de la main.', 0, 'Elle est froide. Tu peux l’ouvrir.'],
    ['rampe', 'couloir', 'Avance vers la sortie avec ton doigt. Reste sous la fumée !', 'Bravo, tu es resté dans le bon air.'],
    ['choix', 'sortie', 'Te voilà à la porte de la maison. Et derrière toi ?', [['porte', 'Je ferme la porte', 1, 'Une porte fermée retient le feu et la fumée. Mais jamais à clé !'], ['fenetre', 'J’ouvre toutes les fenêtres', 0, 'L’air qui entre nourrit le feu. On ferme et on sort.']]],
    ['choix', 'jardin', 'Tu es dehors ! Où vas-tu ?', [['rassemblement', 'Au grand arbre, avec ma famille', 1, 'C’est votre point de rassemblement. On se compte : tout le monde est là !'], ['flamme', 'Voir le feu de près', 0, 'On s’éloigne du feu. On se retrouve au grand arbre pour se compter.']]],
    ['choix', 'jardin', 'Oh ! Ton doudou est resté dedans.', [['stop', 'Je reste dehors', 1, 'On ne retourne jamais dans une maison en feu. Je le dis aux pompiers.'], ['doudou', 'Je cours le chercher', 0, 'Jamais. La fumée va plus vite que toi. Les pompiers, eux, sont équipés.']]],
    ['appel', 'jardin', 0], ['lance', 'incendie', 'Les pompiers arrivent ! Aide-les : vise le bas des flammes.', 'Tout est éteint. Et regarde qui revient avec les pompiers : le doudou !']] },
  { id: 'chaude', nom: 'La porte est chaude', dit: 'Le feu est juste derrière. On fait autrement.', ico: 'fenetre', regle: 'Porte chaude : je ne l’ouvre pas. Je bouche le bas et je me montre à la fenêtre.', etapes: [REVEIL, BAISSE,
    ['porte', 'chambre', 'Le feu est-il derrière la porte ? Touche-la avec le dos de la main.', 1, 'Aïe, elle est chaude ! Le feu est derrière.'],
    ['choix', 'chambre', 'La porte est chaude. Que fais-tu ?', [['stop', 'Je la laisse fermée', 1, 'La porte te protège du feu et de la fumée.'], ['sortir', 'Je l’ouvre très vite', 0, 'Surtout pas : le feu et la fumée entreraient. La porte te protège.']]],
    LINGE, FENETRE, ['echelle', 'facade', 'Les pompiers t’ont vu ! Déplie la grande échelle jusqu’à ta fenêtre.', 'Tu es sauvé ! Un pompier descend avec toi.'], ['lance', 'incendie', 'Et maintenant, le feu. Vise le bas des flammes.', 'Tout est éteint. Bravo, l’équipe !']] },
  { id: 'immeuble', nom: 'Dans l’immeuble', dit: 'L’escalier est plein de fumée.', ico: 'escalier', regle: 'Fumée dans l’escalier : je reste chez moi, porte fermée, et j’appelle le 112.', etapes: [
    ['choix', 'palier', 'Il y a le feu plus bas, chez un voisin. L’escalier est plein de fumée. Que fais-tu ?', [['maison', 'Je reste chez moi', 1, 'Ton logement est à l’abri. La fumée de l’escalier est le plus grand danger.'], ['escalier', 'Je descends en courant', 0, 'On ne traverse jamais la fumée, même en courant. On rentre et on ferme la porte.'], ['ascenseur', 'Je prends l’ascenseur', 0, 'Jamais d’ascenseur : il peut se bloquer et se remplir de fumée.']]],
    LINGE, ['appel', 'abri', 1], FENETRE, ['echelle', 'facade', 'Les pompiers t’ont vu ! Déplie la grande échelle jusqu’à ta fenêtre.', 'Un pompier est avec toi. Tu as bien fait de rester à l’abri.'], ['lance', 'incendie', 'Aide les pompiers : vise le bas des flammes.', 'Tout est éteint. L’immeuble est sauvé !']] }
];
var CHEZNOUS = [['detecteur', 'Trouver le détecteur de fumée, et écouter son bruit'], ['rassemblement', 'Choisir ensemble notre point de rassemblement'], ['maison', 'Savoir dire mon adresse par cœur'], ['sortir', 'Faire l’exercice pour de vrai, un jour, en famille']];
window.Sortie = { HISTOIRES: HISTOIRES, ADRESSES: ADRESSES, CHEZNOUS: CHEZNOUS };
if (typeof document === 'undefined') return;

var D = window.Dessins, K = D.K, R = D.R, O = D.O, C = D.C, P = D.P, L = D.L, SS = D.S, ici = D.ici, T = ' stroke="none"', $ = function (i) { return document.getElementById(i); };
function lire(k, d) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' ? v : d; } catch (e) { return d; } }
function ecrire(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* mémoire pleine */ } }
function tab(v) { return Array.isArray(v) ? v : []; }
var J = lire('pompiers-v1-journal', {}), chez = tab(J.chez).filter(function (n) { return n >= 0 && n < CHEZNOUS.length; }), muet = J.muet === true;
var faites = tab(lire('pompiers-v1-sorties', [])).filter(function (i) { return HISTOIRES.some(function (h) { return h.id === i; }); });
function noter() { ecrire('pompiers-v1-journal', { chez: chez, muet: muet }); }
function typo(t) { return String(t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
function melange(a) { a = a.slice(); for (var i = a.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), t = a[i]; a[i] = a[j]; a[j] = t; } return a; }
function dire(t) { if (muet || !window.speechSynthesis) return; try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance((window.Langues && Langues.dit || function (e, d) { return d; })(t, t.replace(/112/g, 'cent douze'))); u.lang = 'fr-FR'; u.rate = .93; var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); u.voice = v.filter(function (x) { return /FR/.test(x.lang); })[0] || v[0] || null; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } }
var ctx = null;
function notes(l, sorte, vol) { if (muet) return; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); l.forEach(function (f, i) { var o = ctx.createOscillator(), g = ctx.createGain(), t = ctx.currentTime + i * .11; o.type = sorte || 'triangle'; o.frequency.value = f; g.gain.setValueAtTime(.0001, t); g.gain.exponentialRampToValueAtTime(vol || .15, t + .02); g.gain.exponentialRampToValueAtTime(.0001, t + .2); o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + .25); }); } catch (e) { /* sans son */ } }
var bien = function () { notes([523, 659, 784]); }, oups = function () { notes([330, 262]); }, clic = function () { notes([520]); }, bip = function () { notes([1900, 0.001, 1900], 'sine', .05); };

/* ───── les dessins ───── */
function tete(x, y, s, humeur) { return ici(x - 50 * s, y - 50 * s, s, C(50, 52, 34, K.peau) + P('M16 48C14 18 34 10 50 10C70 10 88 22 84 48C76 36 66 32 58 32C48 38 28 36 16 48Z', '#a56a3a') + C(38, 54, 3.6, K.noir, T) + C(62, 54, 3.6, K.noir, T) + (humeur === 'tousse' ? O(50, 72, 6, 7, '#8c3b33') : humeur === 'crie' ? O(50, 71, 11, 10, '#8c3b33') : L('M41 68q9 9 18 0', K.noir, 3.4)) + C(28, 64, 4.5, '#f7a8b8', T) + C(72, 64, 4.5, '#f7a8b8', T)); }
/* l'enfant, les pieds en (0, 0) */
function debout(h, bras) { return '<g class="corps">' + R(-19, -46, 16, 44, K.bleu2, 6) + R(3, -46, 16, 44, K.bleu2, 6) + O(-13, -2, 12, 6, K.blanc) + O(12, -2, 12, 6, K.blanc) + R(-24, -96, 48, 56, K.bleu, 15) + (bras === 'signe' ? '<g class="signe">' + L('M-20-86L-46-124', K.noir, 17) + L('M-20-86L-46-124', K.bleu, 11) + L('M20-86L46-124', K.noir, 17) + L('M20-86L46-124', K.bleu, 11) + C(-48, -128, 8, K.peau) + C(48, -128, 8, K.peau) + '</g>' : L('M-22-84L-36-54M22-84L36-54', K.noir, 17) + L('M-22-84L-36-54M22-84L36-54', K.bleu, 11) + C(-37, -50, 7, K.peau) + C(37, -50, 7, K.peau)) + tete(0, -122, .84, h) + '</g>'; }
function quatre(h) { return '<g class="corps">' + '<g class="patte a">' + R(-50, -34, 14, 32, K.bleu2, 6) + '</g><g class="patte b">' + R(-32, -34, 14, 32, K.bleu2, 6) + '</g><g class="patte b">' + R(22, -36, 13, 33, K.bleu, 6) + C(29, -5, 7, K.peau) + '</g>' + R(-56, -64, 104, 38, K.bleu, 18) + '<g class="patte a">' + R(38, -38, 13, 35, K.bleu, 6) + C(45, -5, 7, K.peau) + '</g>' + tete(66, -66, .7, h) + '</g>'; }
function grand(x, y, s, robe, cheveux) { return ici(x, y, s, R(-19, -46, 16, 44, K.marine, 6) + R(3, -46, 16, 44, K.marine, 6) + R(-26, -106, 52, 66, robe, 16) + L('M-24-94L-37-58M24-94L37-58', K.noir, 17) + L('M-24-94L-37-58M24-94L37-58', robe, 11) + C(-38, -54, 7, K.peau) + C(38, -54, 7, K.peau) + C(0, -130, 26, K.peau) + P('M-27-130C-32-164 32-164 27-130C18-146-10-144-27-130Z', cheveux) + C(-9, -129, 2.8, K.noir, T) + C(9, -129, 2.8, K.noir, T) + L('M-7-118q7 6 14 0', K.noir, 3)); }
function pompier(x, y, s) { return ici(x, y, s, R(-20, -46, 17, 44, K.marine, 6) + R(3, -46, 17, 44, K.marine, 6) + R(-20, -20, 40, 6, K.jaune, 0, T) + R(-27, -106, 54, 66, K.marine, 16) + R(-27, -76, 54, 8, K.jaune, 0, T) + C(0, -128, 25, K.peau) + P('M-34-132C-30-172 30-172 34-132Z', K.rouge) + R(-6, -166, 12, 30, K.jaune, 4) + C(-9, -122, 2.8, K.noir, T) + C(9, -122, 2.8, K.noir, T) + L('M-7-112q7 6 14 0', K.noir, 3)); }
function fumee(y, couche) { var d = 'M-600-900H1240V' + y, i; for (i = 0; i < 23; i++) d += 'q-40 ' + (i % 2 ? 46 : 62) + '-80 0'; return '<g class="fumee f' + couche + '">' + P(d + 'Z', couche ? '#7d858c' : '#a6adb3', T) + '</g>'; }
function porte(x, chaude) { return '<g class="porte' + (chaude ? ' chaude' : '') + '">' + R(x, 176, 118, 244, K.bois2, 5) + R(x + 9, 186, 100, 234, K.bois, 3) + R(x + 22, 202, 74, 78, 'none', 3, SS(K.bois2, 4)) + R(x + 22, 300, 74, 92, 'none', 3, SS(K.bois2, 4)) + C(x + 98, 304, 7, K.jaune) + '</g>'; }
function detecteur(x) { return '<g class="alarme">' + O(x, 34, 40, 11, K.blanc) + R(x - 30, 34, 60, 12, K.acier, 6) + C(x, 47, 5, K.rouge) + L('M' + (x - 56) + ' 40q-12 14 0 28M' + (x + 56) + ' 40q12 14 0 28', K.rouge, 4) + '</g>'; }
function flamme(x, y, s, i) { return '<g class="feu" data-f="' + i + '" transform="translate(' + x + ' ' + y + ') scale(' + s + ')"><g class="danse">' + '<path d="M0-88C8-66 32-56 28-28C25-8 14 0 0 0C-14 0-27-10-27-30C-27-44-19-50-15-62C-10-54-7-50-5-56C-2-66-4-78 0-88Z" fill="' + K.orange + '"/><path d="M0-46C5-36 14-30 13-18C12-8 6-3 0-3C-7-3-13-9-13-18C-13-28-4-36 0-46Z" fill="' + K.jaune + '" stroke="none"/></g></g>'; }
function arbre(x, y, s) { return ici(x, y, s, R(-13, -84, 26, 86, K.bois2, 6) + C(0, -132, 58, K.vert) + C(-46, -100, 38, K.vert) + C(46, -100, 38, K.vert) + C(0, -100, 40, K.vert, T)); }
function fenetreD(x, y, l, h, jour) { return R(x, y, l, h, jour || '#33476e', 5, SS(K.bois2, 7)) + L('M' + (x + l / 2) + ' ' + y + 'v' + h + 'M' + x + ' ' + (y + h / 2) + 'h' + l, K.bois2, 5); }
function plaque(x, y) { var a = E.adresse; return R(x, y, 128, 62, K.bleu2, 9) + '<text x="' + (x + 64) + '" y="' + (y + 30) + '" class="num">' + a[0] + '</text><text x="' + (x + 64) + '" y="' + (y + 51) + '" class="rue">' + a[1] + '</text>'; }
function piece(mur, sol) { return R(-900, -900, 2400, 1320, mur, 0, T) + R(-900, 420, 2400, 900, sol, 0, T) + (/a9db8c|b9bec4/.test(sol) ? '' : R(-900, 412, 2400, 10, K.blanc, 0, T)); }
var SCENES = {
  chambre: function () { var e = E.pas; return piece('#dcd6f2', '#d8b48a') + fenetreD(210, 120, 120, 120) + C(300, 152, 11, '#fff1b8', T) + R(196, 262, 150, 8, K.bois2, 3) + ici(200, 208, .56, D.G.cubes) + ici(276, 206, .58, D.G.livre) + O(300, 470, 130, 24, '#b9a7e6', T) + porte(446, e && e[0] === 'porte' && e[3]) +
    R(6, 300, 14, 130, K.bois2, 5) + R(14, 356, 176, 58, K.blanc, 14) + R(22, 338, 62, 34, K.blanc, 14) + R(180, 340, 14, 90, K.bois2, 5) + (E.leve ? R(96, 356, 92, 58, K.vert, 14) : tete(60, 340, .74, '') + R(74, 344, 114, 70, K.vert, 18)) + detecteur(384) +
    fumee(E.bas ? 150 : E.leve ? 84 : 20, 0) + fumee(E.bas ? 124 : E.leve ? 60 : 0, 1) + (E.leve ? '<g id="moi" transform="translate(' + (E.bas ? 330 : 270) + ' 474)">' + (E.bas ? quatre('') : debout('crie')) + '</g>' : ''); },
  couloir: function () { return piece('#f3e2c8', '#c99f72') + R(-900, 446, 2400, 46, '#c65f55', 0, T) + [70, 250].map(function (x) { return R(x, 200, 84, 66, K.creme, 3, SS(K.bois2, 6)) + ici(x + 14, 206, .55, x < 100 ? D.G.fleur : D.G.canard); }).join('') + R(484, 176, 128, 244, K.vert2, 5) + R(496, 188, 104, 232, '#bfe6f7', 3) + ici(510, 236, .76, D.G.sortir) + fumee(290, 0) + fumee(262, 1) + '<g id="moi" transform="translate(40 474)">' + quatre('') + '</g>'; },
  sortie: function () { return piece('#bfe6f7', '#a9db8c') + R(-900, 60, 1160, 362, '#f3d9a8', 0, SS(K.noir, 3)) + R(120, 176, 118, 244, '#4b4248', 4) + ici(120, 250, 1.18, D.G.fumee) + '<g class="battant">' + P('M238 176l54 26v240l-54-22z', K.bois) + C(280, 324, 6, K.jaune) + '</g>' + arbre(500, 420, 1.1) + '<g id="moi" transform="translate(380 480)">' + debout('') + '</g>'; },
  jardin: function () { var l = E.leve2; return piece('#bfe6f7', '#a9db8c') + R(20, 200, 236, 222, '#f3d9a8', 3) + P('M4 204L138 96l134 108z', K.rouge) + R(110, 312, 58, 110, K.bois2, 4) + fenetreD(44, 236, 56, 52, '#4b4248') + fenetreD(180, 236, 56, 52, '#4b4248') + flamme(72, 292, .62, 'x') + ici(40, 8, 1, D.G.fumee) + ici(110, 40, .8, D.G.fumee) + L('M300 420v-54', K.gris2, 7) + plaque(236, 306) + arbre(500, 424, 1.3) + grand(446, 476, .92, K.violet, '#5a3a2a') + grand(566, 474, .94, K.vert2, '#3a2c28') + '<g id="moi" transform="translate(' + (l ? 506 : 342) + ' 492) scale(.86)">' + debout('') + '</g>'; },
  abri: function () { return piece('#dcefe0', '#d8b48a') + fenetreD(60, 130, 150, 130, '#cfeaf8') + porte(446, true) + '<g class="filet">' + ici(410, 366, .5, D.G.fumee) + ici(500, 372, .5, D.G.fumee) + '</g>' + R(18, 340, 190, 74, K.jaune2, 20) + R(6, 318, 206, 46, K.jaune, 18) + (E.adresse && E.pas[0] === 'appel' ? plaque(250, 150) + '<text x="314" y="236" class="etage">' + E.etage + (E.etage === 1 ? 'er' : 'e') + ' étage</text>' : '') +
    '<g id="linge" transform="translate(' + (E.bouche ? 505 : 270) + ' ' + (E.bouche ? 424 : 476) + ')">' + R(-62, -14, 124, 26, K.bleu, 12) + L('M-44-4h88', K.ciel, 4) + '<g class="gouttes">' + P('M-20 18q-6 9 0 11 6-2 0-11zM24 18q-6 9 0 11 6-2 0-11z', K.bleu) + '</g></g><g id="moi" transform="translate(' + (E.pas[0] === 'linge' ? 330 : 300) + ' 500)">' + (E.signe ? debout('', 'signe') : quatre('')) + '</g>'; },
  palier: function () { return piece('#e6e2da', '#b9bec4') + ici(20, 170, 2.5, D.G.escalier) + ici(270, 212, 2.1, D.G.ascenseur) + porte(476, false) + ici(20, 260, 1.3, D.G.fumee) + ici(110, 220, 1.3, D.G.fumee) + ici(60, 330, 1.2, D.G.fumee) + fumee(170, 0) + '<g id="moi" transform="translate(440 494) scale(.9)">' + debout('') + '</g>'; },
  facade: function () { return piece('#bfe6f7', '#b9bec4') + R(330, -900, 900, 1320, '#eacb98', 0, SS(K.noir, 3)) + [40, 170, 300].map(function (y) { return [350, 500].map(function (x) { return fenetreD(x, y, 86, 84, x === 350 && y === 40 ? '#cfeaf8' : '#5a6f93'); }).join(''); }).join('') + ici(393, 121, .5, debout('', 'signe')) + R(344, 112, 98, 14, K.bois2, 3) + flamme(544, 262, .7, 'x') +
    '<g id="echelle" transform="rotate(-7 130 400)"><path class="barres" d="" fill="none" stroke="' + K.gris2 + '" stroke-width="6"/></g>' + ici(6, 298, 1.75, D.G.camion) + '<g class="poignee"></g>'; },
  incendie: function () { return piece('#bfe6f7', '#a9db8c') + (E.h.id === 'maison' ? R(270, 190, 300, 232, '#f3d9a8', 3) + P('M246 196L420 74l174 122z', K.rouge) : R(270, -900, 300, 1322, '#eacb98', 3) + [120, 10, -100, -210].map(function (y) { return fenetreD(296, y, 68, 64, '#cfeaf8') + fenetreD(478, y, 68, 64, '#cfeaf8'); }).join('')) + R(392, 310, 62, 112, K.bois2, 4) + fenetreD(296, 230, 68, 60, '#4b4248') + fenetreD(478, 230, 68, 60, '#4b4248') + ici(330, 10, 1.3, D.G.fumee) + [[330, 292, .95], [512, 292, .95], [300, 424, 1.2], [500, 424, 1.2]].map(function (f, i) { return flamme(f[0], f[1], f[2], i); }).join('') + '<path id="eau" fill="none" stroke="#5db5ea" stroke-width="13" opacity="0"/><g id="eclat" opacity="0">' + C(0, 0, 18, '#cfeaf8', T) + C(-20, -8, 7, '#8fd0f2', T) + C(20, -10, 8, '#8fd0f2', T) + '</g>' + pompier(80, 496, 1.05) + ici(66, 370, .7, D.G.lance); }
};

/* ───── le déroulement ───── */
var E = {}, temps = [], anim = 0, jeton = 0;
function apres(f, ms) { var j = jeton; temps.push(setTimeout(function () { if (j === jeton) f(); }, ms)); }
function arrete() { jeton++; temps.forEach(clearTimeout); temps = []; cancelAnimationFrame(anim); $('scene').onpointerdown = $('scene').onpointermove = $('scene').onpointerup = $('scene').onpointercancel = null; document.onkeydown = touches; if (window.speechSynthesis) speechSynthesis.cancel(); }
function peins(n) { $('scene').innerHTML = '<svg viewBox="0 0 600 520" preserveAspectRatio="xMidYMid meet" role="img" aria-label="La scène">' + D.TRAIT + SCENES[n]() + '</g></svg>'; $('scene').dataset.scene = n; }
function parle(t, sorte) { $('dit').textContent = typo(t); $('consigne').className = sorte || ''; E.mot = t; dire(t); }
function pt(e) { var s = $('scene').firstChild, m = s.getScreenCTM().inverse(), p = s.createSVGPoint(); p.x = e.clientX; p.y = e.clientY; p = p.matrixTransform(m); return p; }
function ecran(n) { ['choix', 'jeu', 'fin'].forEach(function (k) { $(k).hidden = k !== n; }); document.body.dataset.ecran = n; window.scrollTo(0, 0); }

function menu() {
  arrete(); ecran('choix'); $('histoires').innerHTML = HISTOIRES.map(function (h, i) { return '<button type="button" class="histoire' + (faites.indexOf(h.id) >= 0 ? ' faite' : '') + '" data-i="' + i + '">' + D.un(h.ico) + '<b>' + typo(h.nom) + '</b><span>' + typo(h.dit) + '</span></button>'; }).join('');
  Array.prototype.forEach.call(document.querySelectorAll('.histoire'), function (b) { b.onclick = function () { clic(); joue(+b.dataset.i); }; }); E.mot = 'C’est un exercice, comme à l’école. Choisis une sortie.';
}
function joue(i) { arrete(); var h = HISTOIRES[i]; E = { h: h, i: i, n: 0, adresse: ADRESSES[Math.floor(Math.random() * ADRESSES.length)], etage: 1 + Math.floor(Math.random() * 5) }; ecran('jeu'); etape(); }
function etape() {
  arrete(); var e = E.pas = E.h.etapes[E.n]; $('bas').innerHTML = ''; $('suite').hidden = true; $('points').innerHTML = E.h.etapes.map(function (_, i) { return '<i class="' + (i < E.n ? 'ok' : i === E.n ? 'la' : '') + '"></i>'; }).join('');
  $('scene').className = ''; peins(e[1]); SORTES[e[0]](e);
}
function reussi(t) { bien(); parle(t, 'bien'); dire(t + ' Touche « Continuer ».'); $('bas').innerHTML = ''; $('suite').hidden = false; $('suite').focus({ preventScroll: true }); }
$('suite').onclick = function () { clic(); E.n++; if (E.n < E.h.etapes.length) etape(); else fin(); };

var SORTES = {
  choix: function (e) {
    var fini = false; parle(e[2]); if (e === REVEIL) { bip(); apres(function encore() { if (!fini) { bip(); apres(encore, 2600); } }, 2600); }
    $('bas').innerHTML = melange(e[3]).map(function (c) { return '<button type="button" class="carte" data-k="' + e[3].indexOf(c) + '" data-ok="' + c[2] + '">' + D.un(c[0]) + '<span>' + typo(c[1]) + '</span></button>'; }).join('');
    Array.prototype.forEach.call($('bas').children, function (b) { b.onclick = function () {
      if (fini) return; var c = e[3][+b.dataset.k]; if (!c[2]) { oups(); b.disabled = true; parle(c[3], 'non'); return; }
      fini = true; if (e === REVEIL) E.leve = true; if (e === BAISSE) E.bas = true; if (e === FENETRE) E.signe = true; if (e[1] === 'jardin') E.leve2 = true; peins(e[1]); if (e[1] === 'sortie') $('scene').classList.add('ferme'); else $('scene').classList.remove('ferme'); reussi(c[3]); }; });
  },
  porte: function (e) { // toucher la porte du dos de la main
    parle(e[2]); var fait = false, g = $('scene').querySelector('.porte'); g.classList.add('appel'); g.setAttribute('tabindex', 0); g.setAttribute('role', 'button'); g.setAttribute('aria-label', 'Toucher la porte');
    var va = function () { if (fait) return; fait = true; g.classList.remove('appel'); $('moi').setAttribute('transform', 'translate(392 474)'); g.classList.add(e[3] ? 'brule' : 'froide'); g.insertAdjacentHTML('beforeend', ici(462, 268, .8, D.G.toucher)); if (e[3]) oups(); reussi(e[4]); };
    g.onclick = va; g.onkeydown = function (k) { if (k.key === 'Enter' || k.key === ' ') { k.preventDefault(); va(); } };
  },
  rampe: function (e) { // avancer sous la fumée : le personnage suit le doigt ; dans la fumée, il tousse et recule
    parle(e[2]); var x = 40, but = 40, haut = false, tient = false, fini = false, dans = 0, m = $('moi'), pose = 'bas', dernier = 0;
    function mets(p) { if (p === pose) return; pose = p; m.innerHTML = p === 'bas' ? quatre('') : debout('tousse'); if (p !== 'bas') { oups(); parle('Kof, kof ! Baisse-toi, l’air est meilleur en bas.', 'non'); } }
    $('scene').onpointerdown = function (v) { tient = true; try { $('scene').setPointerCapture(v.pointerId); } catch (z) { /* rien */ } suis(v); }; function suis(v) { if (!tient) return; var p = pt(v); but = Math.max(40, Math.min(470, p.x)); haut = p.y < 318; } $('scene').onpointermove = suis; $('scene').onpointerup = $('scene').onpointercancel = function () { tient = false; but = x; haut = false; };
    document.onkeydown = function (k) { if (k.key === 'ArrowRight') { but = Math.min(470, x + 60); haut = false; } touches(k); }; $('scene').classList.add('attend');
    (function tour(t) { if (fini) return; var dt = Math.min(50, t - dernier || 16); dernier = t; if (haut) { dans += dt; if (dans > 180) mets('haut'); x = Math.max(40, x - dt * .05); } else { dans = 0; mets('bas'); if (Math.abs(but - x) > 2) x += Math.sign(but - x) * Math.min(Math.abs(but - x), dt * .17); } m.setAttribute('transform', 'translate(' + x.toFixed(1) + ' 474)'); m.classList.toggle('marche', !haut && Math.abs(but - x) > 2); if (x >= 440) { fini = true; m.classList.remove('marche'); $('scene').classList.remove('attend'); arretePointe(); reussi(e[3]); return; } anim = requestAnimationFrame(tour); })(performance.now());
  },
  linge: function (e) { // poser le linge en bas de la porte
    E.bouche = false; peins('abri'); parle(e[2]); var l = $('linge'), pris = false, fini = false; l.classList.add('appel');
    function pose() { if (fini) return; fini = true; E.bouche = true; arretePointe(); peins('abri'); $('scene').classList.add('bouche'); reussi(e[3]); }
    $('scene').onpointerdown = function (v) { var p = pt(v); if (Math.hypot(p.x - 270, p.y - 476) < 110) { pris = true; try { $('scene').setPointerCapture(v.pointerId); } catch (z) { /* rien */ } } else if (p.x > 430 && p.y > 330) pose(); };
    $('scene').onpointermove = function (v) { if (!pris) return; var p = pt(v); l.setAttribute('transform', 'translate(' + p.x + ' ' + p.y + ')'); if (p.x > 440 && p.y > 370) pose(); }; $('scene').onpointerup = $('scene').onpointercancel = function () { if (!pris || fini) return; pris = false; l.setAttribute('transform', 'translate(270 476)'); };
    document.onkeydown = function (k) { if (k.key === 'Enter' && !fini) { k.preventDefault(); pose(); } else touches(k); }; $('scene').classList.remove('bouche');
  },
  appel: function (e) { // composer le 112, puis répondre : où, quoi, qui
    var n = '', a = E.adresse, immeuble = e[2]; parle('Appelle les pompiers. Quel numéro marche partout en Europe ?');
    $('bas').innerHTML = '<div class="telephone"><output id="ecranTel" aria-label="Numéro">&nbsp;</output><div class="touches">' + ['1', '2', '3', '4', '5', '6', '7', '8', '9', 'Effacer', '0', 'Appeler'].map(function (t) { return '<button type="button" data-t="' + t + '" class="' + (t.length > 1 ? 'mot ' + t.toLowerCase() : '') + '">' + (t === 'Effacer' ? '⌫' : t === 'Appeler' ? '✆' : t) + '</button>'; }).join('') + '</div></div>';
    Array.prototype.forEach.call(document.querySelectorAll('.touches button'), function (b) { var t = b.dataset.t; if (t.length > 1) b.setAttribute('aria-label', t); b.onclick = function () {
      if (t === 'Appeler') { if (n === '112' || n === '18') { bien(); questions(); } else { oups(); parle(n ? 'Ce n’est pas ce numéro. Fais le 1, encore le 1, puis le 2.' : 'Fais d’abord le numéro : 1, 1, 2.', 'non'); n = ''; $('ecranTel').textContent = '\u00a0'; } return; }
      notes([400 + 40 * (+t || 0)], 'sine'); n = t === 'Effacer' ? n.slice(0, -1) : (n + t).slice(0, 6); $('ecranTel').textContent = n || '\u00a0'; }; });
    function questions() {
      var faux = melange(ADRESSES.filter(function (x) { return x !== a; })), ou = function (x, k) { return x[0] + ' ' + x[1] + (immeuble ? ', ' + k + (k === 1 ? 'er' : 'e') + ' étage' : ''); }, autre = E.etage % 5 + 1;
      var Q = [['« Pompiers, bonjour. Où êtes-vous ? »', [[ou(a, E.etage), 1], [immeuble ? ou(a, autre) : ou([faux[0][0], a[1]], 1), 0, 'Regarde bien la plaque bleue' + (immeuble ? ' et l’étage.' : '.')], ['Chez moi !', 0, 'Les pompiers ne savent pas où c’est, chez toi. Lis l’adresse sur la plaque bleue.']]],
        ['« Que se passe-t-il ? »', [[immeuble ? 'Il y a de la fumée dans l’escalier.' : 'Il y a le feu dans la maison.', 1], ['J’ai peur !', 0, 'C’est normal d’avoir peur. Dis d’abord ce que tu vois : le feu, la fumée.'], ['Mon chat s’appelle Minou.', 0, 'Dis ce qui est important : le feu, la fumée.']]],
        [immeuble ? '« Où es-tu maintenant ? »' : '« Y a-t-il encore quelqu’un dans la maison ? »', immeuble ? [['Dans l’appartement, porte fermée.', 1], ['Je descends l’escalier.', 0, 'Tu es resté à l’abri : dis-le-leur.']] : [['Non, tout le monde est dehors.', 1], ['Je vais aller voir.', 0, 'On n’y retourne jamais. Vous vous êtes comptés : tout le monde est dehors.']]],
        ['« Très bien. Les pompiers partent ! »', [['Je reste en ligne et j’écoute.', 1], ['Je raccroche tout de suite.', 0, 'On ne raccroche pas le premier : ils ont peut-être encore une question.']]]], k = 0;
      (function pose() { var q = Q[k]; parle(q[0]); $('bas').innerHTML = melange(q[1]).map(function (r) { return '<button type="button" class="reponse" data-k="' + q[1].indexOf(r) + '" data-ok="' + r[1] + '">' + typo(r[0]) + '</button>'; }).join('');
        Array.prototype.forEach.call($('bas').children, function (b) { b.onclick = function () { var r = q[1][+b.dataset.k]; if (!r[1]) { oups(); b.disabled = true; parle(r[2], 'non'); return; } bien(); if (++k < Q.length) pose(); else reussi('Où, quoi, qui : tu as tout dit. Les pompiers sont en route !'); }; }); })();
    }
  },
  echelle: function (e) { // déplier l'échelle : on tire vers le haut
    parle(e[2]); var l = 60, fini = false, tient = false, b = $('scene').querySelector('.barres'); $('scene').classList.add('attend');
    function trace() { var d = 'M186 306v' + -l + 'M218 306v' + -l; for (var y = 0; y < l; y += 22) d += 'M186 ' + (306 - y) + 'h32'; b.setAttribute('d', d); } $('echelle').setAttribute('transform', 'rotate(38 202 306)'); trace();
    function va(n) { if (fini) return; l = Math.max(l, Math.min(240, n)); trace(); if (l >= 236) { fini = true; $('scene').classList.remove('attend'); arretePointe(); $('scene').querySelector('.poignee').innerHTML = pompier(344, 124, .5); reussi(e[3]); } }
    $('scene').onpointerdown = function (v) { tient = true; try { $('scene').setPointerCapture(v.pointerId); } catch (z) { /* rien */ } va(l + 26); }; $('scene').onpointermove = function (v) { if (!tient) return; var p = pt(v); va(Math.min(l + 14, Math.hypot(p.x - 202, p.y - 306) + 10)); }; $('scene').onpointerup = $('scene').onpointercancel = function () { tient = false; };
    document.onkeydown = function (k) { if (k.key === 'ArrowUp') { k.preventDefault(); va(l + 30); } else touches(k); };
  },
  lance: function (e) { // arroser : seul le bas des flammes compte
    parle(e[2]); var F = [].map.call($('scene').querySelectorAll('.feu[data-f]'), function (g) { var m = /translate\(([\d.]+) ([\d.]+)\) scale\(([\d.]+)/.exec(g.getAttribute('transform')); return { g: g, x: +m[1], y: +m[2], s: +m[3], v: 1 }; }), v = null, der = 0, hautDit = false, fini = false, eau = $('eau'), ec = $('eclat'); $('scene').classList.add('attend');
    $('scene').onpointerdown = function (z) { v = pt(z); try { $('scene').setPointerCapture(z.pointerId); } catch (q) { /* rien */ } }; $('scene').onpointermove = function (z) { if (v) v = pt(z); }; $('scene').onpointerup = $('scene').onpointercancel = function () { v = null; };
    document.onkeydown = function (k) { if (k.key === ' ' || k.key === 'Enter') { var f = F.filter(function (q) { return q.v > 0; })[0]; if (f && !fini) { k.preventDefault(); v = { x: f.x, y: f.y - 10 }; } } else touches(k); }; document.onkeyup = function () { if (E.pas === e) v = null; };
    (function tour(t) { if (fini) return; var dt = Math.min(50, t - der || 16); der = t; eau.setAttribute('opacity', v ? .85 : 0); ec.setAttribute('opacity', v ? 1 : 0);
      if (v) { eau.setAttribute('d', 'M132 392Q' + (132 + v.x) / 2 + ' ' + (Math.min(392, v.y) - 90) + ' ' + v.x + ' ' + v.y); ec.setAttribute('transform', 'translate(' + v.x + ' ' + v.y + ')');
        F.forEach(function (f) { if (f.v <= 0 || Math.abs(v.x - f.x) > 46 * f.s) return; var h = f.y - v.y; if (h > -34 && h < 46 * f.s) { f.v -= dt / 1100; if (f.v <= 0) { f.v = 0; f.g.style.display = 'none'; notes([660, 880]); } else f.g.setAttribute('transform', 'translate(' + f.x + ' ' + f.y + ') scale(' + f.s * (.35 + .65 * f.v) + ')'); } else if (h >= 46 * f.s && h < 110 * f.s && !hautDit) { hautDit = true; parle('Plus bas ! C’est le bas des flammes qu’il faut mouiller.', 'non'); } }); }
      if (F.every(function (f) { return f.v <= 0; })) { fini = true; $('scene').classList.remove('attend'); arretePointe(); eau.setAttribute('opacity', 0); ec.setAttribute('opacity', 0); if (E.h.id === 'maison') $('scene').querySelector('svg > g').insertAdjacentHTML('beforeend', ici(150, 400, .95, D.G.doudou)); reussi(e[3]); return; } anim = requestAnimationFrame(tour); })(performance.now());
  }
};
function arretePointe() { $('scene').onpointerdown = $('scene').onpointermove = $('scene').onpointerup = $('scene').onpointercancel = null; document.onkeydown = touches; }
function fin() {
  arrete(); if (faites.indexOf(E.h.id) < 0) { faites.push(E.h.id); ecrire('pompiers-v1-sorties', faites); } notes([523, 659, 784, 1047]); ecran('fin');
  $('fin').innerHTML = '<div class="bilan"><div class="chien">' + D.svg(D.pimpon('joie'), '0 0 100 150') + '</div><div><h1>Bien joué !</h1><p class="regle">' + typo(E.h.regle) + '</p></div></div><div class="chez"><h2>Et chez nous ?</h2><p>Avec un adulte. Coche ce qui est fait.</p>' + CHEZNOUS.map(function (c, i) { return '<button type="button" class="coche" data-i="' + i + '" aria-pressed="' + (chez.indexOf(i) >= 0) + '">' + D.un(c[0]) + '<span>' + typo(c[1]) + '</span><i></i></button>'; }).join('') + '</div><div class="boutons"><button type="button" class="gros" id="autre">Une autre sortie</button><button type="button" class="gros clair" id="encore">Recommencer</button></div>';
  Array.prototype.forEach.call(document.querySelectorAll('.coche'), function (b) { b.onclick = function () { var i = +b.dataset.i, k = chez.indexOf(i); if (k < 0) { chez.push(i); bien(); } else { chez.splice(k, 1); clic(); } noter(); b.setAttribute('aria-pressed', k < 0); }; });
  $('autre').onclick = function () { clic(); menu(); }; var i = E.i; $('encore').onclick = function () { clic(); joue(i); }; E.mot = E.h.regle; dire('Bien joué ! ' + E.h.regle);
}
function touches(k) { if (k.key === 'Escape' && !$('jeu').hidden) menu(); }
$('retour').onclick = function (v) { if ($('choix').hidden) { v.preventDefault(); clic(); menu(); } };
$('dis').onclick = function () { if (muet) coupe(); dire(E.mot || ''); };
function coupe() { muet = !muet; noter(); $('son').setAttribute('aria-pressed', muet); $('son').setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son'); if (muet && window.speechSynthesis) speechSynthesis.cancel(); }
$('son').onclick = coupe; $('son').setAttribute('aria-pressed', muet); window.addEventListener('pagehide', arrete);
Array.prototype.forEach.call(document.querySelectorAll('.chef'), function (c) { c.innerHTML = D.svg(D.tete('joie', true), '0 0 100 100'); });
document.addEventListener('visibilitychange', function () { if (document.hidden && window.speechSynthesis) speechSynthesis.cancel(); });
menu();
})();
