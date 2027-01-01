// Les olympiades des animaux — « Mon carnet de records » : de vraies épreuves, mesurées. Sur le stade : le 100 m, le saut en longueur, le javelot, le feu vert.
// Pour de vrai : sauter sans élan, tenir sur un pied, courir un aller-retour, avec un chronomètre et un mètre. On se compare à soi, puis on regarde les grands records à la même échelle.
// Rien n'est envoyé ; on ne compare jamais deux enfants. Records vérifiés : outils-jeux/sources.md, « jeu-olympiades ».
(function () {
'use strict';
var MAX = 40;                                              // essais gardés pour chaque épreuve
function virgule(x, n) { return x.toFixed(n).replace('.', ','); }
var petit = false;                                         // à un petit, on écrit « 4 m 09 » ; à un plus grand, « 4,09 m »
function enM(c) { return petit ? (c >= 100 ? Math.floor(c / 100) + ' m ' + ('0' + c % 100).slice(-2) : c + ' cm') : virgule(c / 100, 2) + ' m'; }
/* haut : le plus grand gagne ; moins : pour un temps, le plus petit. Les valeurs sont entières : centièmes de seconde, centimètres, millièmes, dixièmes. */
var EPREUVES = [
  { id: 'course', nom: 'Le 100 mètres', ou: 'stade', court: 'Un pied, l’autre, vite !', dit: function (v) { return virgule(v / 100, 2) + ' s'; }, bornes: [900, 9000],
    demande: ['Vitesse', 'Attention', 'Force des jambes'], savoir: 'Un sprinteur pousse très fort sur la pointe des pieds. À la fin du 100 mètres, même les champions ralentissent un peu.',
    grands: [['Le guépard Sarah', 595, '#ff8a3c'], ['Usain Bolt, 2009', 958, '#3f9ad6'], ['Florence Griffith-Joyner, 1988', 1049, '#8e63c7']] },
  { id: 'longueur', nom: 'Le saut en longueur', ou: 'stade', court: 'Saute juste avant la ligne.', haut: 1, dit: enM, bornes: [50, 900],
    demande: ['Vitesse', 'Précision', 'Souplesse'], savoir: 'Le saut se mesure à partir de la planche, pas du pied. Si tu pars 30 cm trop tôt, tu perds 30 cm !',
    grands: [['Un kangourou roux', 1280, '#ff8a3c'], ['Mike Powell, 1991', 895, '#3f9ad6'], ['Galina Chistyakova, 1988', 752, '#8e63c7']] },
  { id: 'javelot', nom: 'Le javelot', ou: 'stade', court: 'Trouve le meilleur angle.', haut: 1, dit: enM, bornes: [100, 9900],
    demande: ['Force du bras', 'Précision', 'Souplesse'], savoir: 'Trop haut, le javelot monte et retombe tout près. Trop bas, il touche vite le sol. Le meilleur angle est au milieu, un peu plus bas que 45 degrés.',
    grands: [['Jan Železný, 1996', 9848, '#3f9ad6'], ['Barbora Špotáková, 2008', 7228, '#8e63c7']] },
  { id: 'reaction', nom: 'Le feu vert', ou: 'stade', court: 'Touche dès que ça change.', dit: function (v) { return virgule(v / 1000, 2) + ' s'; }, bornes: [80, 3000],
    demande: ['Attention', 'Calme'], savoir: 'Tes yeux voient le vert, ton cerveau décide, ta main bouge : tout cela prend un petit moment. À la course, partir moins d’un dixième de seconde après le signal compte comme un faux départ.', grands: [] },
  { id: 'saut', nom: 'Sauter sans élan', ou: 'vrai', court: 'Avec un mètre', haut: 1, dit: enM, bornes: [10, 400],
    demande: ['Force des jambes', 'Équilibre'], savoir: 'Plie les genoux, lance les bras vers l’avant : tes bras t’aident à aller plus loin. Essaie une fois sans les bras, pour voir la différence !',
    grands: [['Un kangourou roux, avec élan', 1280, '#ff8a3c'], ['Arne Tvervaag, 1968', 371, '#3f9ad6']] },
  { id: 'pied', nom: 'Tenir sur un pied', ou: 'vrai', court: 'Avec le chronomètre', haut: 1, dit: function (v) { return virgule(v / 10, 1) + ' s'; }, bornes: [5, 600],
    demande: ['Équilibre', 'Calme'], savoir: 'Tes yeux, le fond de tes oreilles et tes muscles aident ton cerveau à tenir debout. Près d’un mur, avec un adulte, essaie les yeux fermés : c’est bien plus dur !', grands: [] },
  { id: 'navette', nom: 'L’aller-retour', ou: 'vrai', court: 'Avec le chronomètre', dit: function (v) { return virgule(v / 10, 1) + ' s'; }, bornes: [20, 1200],
    demande: ['Vitesse', 'Souffle', 'Agilité'], savoir: 'Le plus long, ce n’est pas de courir : c’est de freiner et de repartir. Baisse-toi au moment de tourner. Après la course, pose la main sur ton cœur : il bat plus vite !', grands: [] },
  { id: 'trente', nom: 'Trente secondes', ou: 'vrai', court: 'Compte tes sauts', haut: 1, duree: 30, crans: [-10, -1, 1, 10], part: 20, dit: function (v) { return v + ' fois'; }, bref: String, bornes: [1, 200],
    demande: ['Souffle', 'Rythme'], savoir: 'Partir trop vite fatigue trop vite ! Essaie un rythme que tu peux garder jusqu’au bout, comme les coureurs de fond.', grands: [] },
  { id: 'lancer', nom: 'Le lancer assis', ou: 'vrai', court: 'Des chaussettes en boule', haut: 1, crans: [-100, -10, 10, 100], part: 200, dit: enM, bornes: [10, 2000],
    demande: ['Force du bras', 'Précision'], savoir: 'Assis, tes jambes ne poussent plus : tout vient du dos et du bras. C’est ainsi que l’on lance dans plusieurs épreuves des Jeux paralympiques.', grands: [] },
  { id: 'coeur', nom: 'Écouter mon cœur', ou: 'vrai', court: 'Au calme, puis après', neutre: 1, duree: 15, crans: [-5, -1, 1, 5], part: 20, dit: function (v) { return v + ' par minute'; }, bref: String, bornes: [32, 240],
    demande: ['Calme', 'Patience'], savoir: 'Quand tu bouges, tes muscles demandent plus d’oxygène. Le sang l’apporte, alors le cœur bat plus vite. Chaque cœur a son rythme : il n’y a ni bon ni mauvais nombre.', grands: [] }
];
/* bouger autrement : la même épreuve, assis, en fauteuil, avec un seul bras. Et ce que l'enfant fait, dit à l'enfant. */
var AUTREMENT = {
  saut: 'Autrement : en fauteuil ou sur un tapis, donne une seule poussée. Mesure jusqu’où tu glisses.',
  pied: 'Autrement : assis sans t’appuyer au dossier, lève les bras ou les pieds. Combien de temps tiens-tu ?',
  navette: 'Autrement : en fauteuil, en marchant ou à quatre pattes. Le même chemin, à ta façon.',
  trente: 'Autrement : assis, tape dans tes mains ou fais rebondir un ballon. Compte pareil.',
  lancer: 'Autrement : d’une main ou de l’autre, assis ou couché. Pars toujours du même endroit.',
  coeur: 'Autrement : bouge comme tu veux. Lève les bras, pousse tes roues, danse sur ta chaise.'
};
function meilleur(e, l) { if (e.neutre) return l.length ? l[l.length - 1] : null; return l.length ? l.reduce(function (a, b) { return (e.haut ? b > a : b < a) ? b : a; }) : null; }
/* le javelot : la même force à chaque fois ; lancé très haut, le bras pousse un peu moins bien. Lâché à 1,8 m du sol. */
var G = 9.81, H0 = 1.8;
function elan(a) { return 23 * (1 - 0.0032 * a); }
function vol(a) { var r = a * Math.PI / 180, v = elan(a), vy = v * Math.sin(r); return { vx: v * Math.cos(r), vy: vy, t: (vy + Math.sqrt(vy * vy + 2 * G * H0)) / G }; }
function portee(a) { var o = vol(a); return Math.round(o.vx * o.t * 100); }
/* la foulée : chaque appui, un pied puis l'autre, donne un élan qui s'use ; la vitesse a une limite, comme pour tout le monde */
function vitesse(x) { return 10.4 * (1 - Math.exp(-x / 7)); }
function ecartChoix(d, e) {                                 // la bonne différence, et deux erreurs plausibles
  var l = [d, d + (e.id === 'course' ? 100 : 10), d > 10 ? d - 10 : d + 1, d + 1], v = []; l.forEach(function (x) { if (x > 0 && v.indexOf(x) < 0) v.push(x); }); return v.slice(0, 3);
}
var api = { AUTREMENT: AUTREMENT, EPREUVES: EPREUVES, meilleur: meilleur, portee: portee, vol: vol, vitesse: vitesse, ecartChoix: ecartChoix, MAX: MAX };
if (typeof document === 'undefined') { module.exports = api; return; }

/* ───── ce qui sert partout ───── */
var D = window.Dessins, K = D.K, JR = window.Joueurs, $ = function (i) { return document.getElementById(i); }, CALME = matchMedia('(prefers-reduced-motion: reduce)').matches;
function lire(k, d) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' ? v : d; } catch (e) { return d; } }
function ecrire(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* mémoire pleine */ } }
var J = lire('olympiades-v1-journal', {}), faits = lire('olympiades-v1-carnet', []); if (Array.isArray(J)) J = {};
faits = (Array.isArray(faits) ? faits : []).filter(function (x, i, t) { return EPREUVES.some(function (e) { return e.id === x; }) && t.indexOf(x) === i; });
/* un essai = [valeur, jour] ; tout ce qui n'a pas de sens est laissé de côté */
var essais = {}; EPREUVES.forEach(function (e) { var l = J.essais && J.essais[e.id]; essais[e.id] = (Array.isArray(l) ? l : []).filter(function (x) { return Array.isArray(x) && Number.isInteger(x[0]) && x[0] >= e.bornes[0] && x[0] <= e.bornes[1] && typeof x[1] === 'string'; }).slice(-MAX); });
var fantome = Array.isArray(J.fantome) && J.fantome.every(function (x) { return typeof x === 'number'; }) ? J.fantome : [], muet = J.muet === true;
function garder() { ecrire('olympiades-v1-journal', { muet: muet, essais: essais, fantome: fantome }); }
function valeurs(e) { return essais[e.id].map(function (x) { return x[0]; }); }
function niveau() { try { var d = JR && JR.difficulte && JR.actif() ? JR.difficulte() : null; return d === null || isNaN(d) ? 7 : d; } catch (e) { return 7; } }
petit = niveau() < 6.5;
function resultat(ok) { try { if (JR && JR.actif()) JR.resultat(ok); } catch (e) { /* sans joueur */ } }
function typo(t) { return String(t).replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (cm|m|s|mètres|secondes|degrés|centièmes)(?![a-zà-ü])/g, '$1\u00a0$2').replace(/(\d\u00a0m) (\d\d)(?!\d)/g, '$1\u00a0$2'); }
function alea(a, b) { return a + Math.floor(Math.random() * (b - a + 1)); }
function melange(a) { a = a.slice(); for (var i = a.length - 1; i > 0; i--) { var j = alea(0, i), t = a[i]; a[i] = a[j]; a[j] = t; } return a; }
function parle(t) { return t.replace(/<[^>]+>/g, '').replace(/(\d+),(\d+)\s?m(?![a-zà-ü])/g, '$1 mètres $2').replace(/(\d+)\s?m\s(\d\d)(?!\d)/g, '$1 mètres $2').replace(/(\d+)\s?cm\b/g, '$1 centimètres').replace(/(\d)\s?s(?![a-zà-ü])/g, '$1 secondes').replace(/°/g, ' degrés'); }
window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); }); document.addEventListener('visibilitychange', function () { if (document.hidden && window.speechSynthesis) speechSynthesis.cancel(); });
function dire(t) { if (muet || !window.speechSynthesis) return; try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(t, parle(t)) : parle(t)); u.lang = 'fr-FR'; u.rate = .95; var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); u.voice = v.filter(function (x) { return /FR/.test(x.lang); })[0] || v[0] || null; speechSynthesis.speak(u); } catch (e) { /* sans voix */ } }
var ctx = null;
function notes(l, sorte, vol) { if (muet) return; try { ctx = ctx || new (window.AudioContext || window.webkitAudioContext)(); if (ctx.state === 'suspended') ctx.resume(); l.forEach(function (f, i) { var o = ctx.createOscillator(), g = ctx.createGain(), t = ctx.currentTime + i * .1; o.type = sorte || 'triangle'; o.frequency.value = f; g.gain.setValueAtTime(.0001, t); g.gain.exponentialRampToValueAtTime(vol || .13, t + .02); g.gain.exponentialRampToValueAtTime(.0001, t + .26); o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + .3); }); } catch (e) { /* sans son */ } }
var bien = function () { notes([523, 659, 784]); }, oups = function () { notes([330, 262]); }, clic = function () { notes([520]); }, pas = function (g) { notes([g ? 150 : 180], 'sine', .1); };

/* ───── les dessins ───── */
function r1(x) { return Math.round(x * 10) / 10; }
function rep(n, f) { var s = ''; for (var i = 0; i < n; i++) s += f(i); return s; }
var ici = D.ici, VERT = D.ANIMAUX.grenouille.coul, STYLO = 'stroke="' + K.noir + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"';
/* Bondi de côté, les pieds en (0, 0) ; les membres tournent sur la hanche et l'épaule. */
function membre(c, x, y, l, w, pied) { return '<g class="' + c + '" transform="translate(' + x + ' ' + y + ')"><g><path d="M0 0L' + l[0] + ' ' + l[1] + 'L' + l[2] + ' ' + l[3] + '" fill="none" stroke="' + K.noir + '" stroke-width="' + (w + 5) + '" stroke-linejoin="round" stroke-linecap="round"/><path d="M0 0L' + l[0] + ' ' + l[1] + 'L' + l[2] + ' ' + l[3] + '" fill="none" stroke="' + VERT + '" stroke-width="' + w + '" stroke-linejoin="round" stroke-linecap="round"/>' + (pied ? '<ellipse cx="' + (l[2] + 9) + '" cy="' + (l[3] + 2) + '" rx="15" ry="7" fill="#fff" ' + STYLO + '/>' : '') + '</g></g>'; }
function bondi(plus) { return '<g class="bondi">' + membre('jg', -2, -46, [8, 22, 0, 42], 12, 1) + membre('bg', 4, -78, [-14, 10, 2, 24], 9) + '<ellipse cx="0" cy="-66" rx="25" ry="31" fill="' + VERT + '" ' + STYLO + '/><path d="M-22 -60Q0 -48 23 -60L22 -80Q0 -70 -21 -80Z" fill="#fff" ' + STYLO + '/><text x="0" y="-60" font-size="15">1</text>' + membre('jd', 4, -44, [8, 22, 0, 42], 12, 1) + '<g transform="translate(-34 -150) scale(.78)" ' + STYLO + '>' + D.tete('grenouille', '') + '</g>' + membre('bd', 2, -78, [12, 12, 24, 0], 9) + (plus || '') + '</g>'; }
function pose(g, jd, jg, bd, bg) { if (!g) return; [['jd', jd], ['jg', jg], ['bd', bd], ['bg', bg]].forEach(function (p) { var m = g.querySelector('.' + p[0] + ' > g'); if (m) m.setAttribute('transform', 'rotate(' + r1(p[1]) + ')'); }); }
var DEFS = '<defs><pattern id="gens" width="56" height="44" patternUnits="userSpaceOnUse"><rect width="56" height="44" fill="#9cc7e6"/><circle cx="14" cy="16" r="9" fill="#ffd9a8"/><circle cx="42" cy="34" r="9" fill="#e8b98a"/><path d="M2 40Q14 20 26 40Z" fill="#ef7a6a"/><path d="M30 24Q42 8 54 24Z" fill="#ffd25e" opacity=".7"/></pattern><linearGradient id="cielo" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#a9defa"/><stop offset="1" stop-color="#e9f7ff"/></linearGradient></defs>';
function decor(sol) { return DEFS + '<rect x="-500" y="-400" width="1600" height="800" fill="url(#cielo)"/><g id="loin"><rect x="-1200" y="226" width="6000" height="132" fill="url(#gens)"/><rect x="-1200" y="352" width="6000" height="20" fill="#3f9ad6"/></g><rect x="-500" y="370" width="1600" height="700" fill="' + (sol || K.herbe) + '"/>'; }
function scene(s) { $('scene').innerHTML = '<svg viewBox="0 0 600 600" preserveAspectRatio="xMidY' + (E && (E.id === 'reaction' || E.id === 'pied' || E.id === 'navette') ? 'Mid' : 'Max') + ' slice" role="img">' + s + '</svg>'; }
function bouge(id, x, y) { var e = $(id); if (e) e.setAttribute('transform', 'translate(' + r1(x) + ' ' + r1(y || 0) + ')'); }
var PIED = '<svg viewBox="0 0 60 60" aria-hidden="true"><ellipse cx="29" cy="37" rx="13" ry="19" fill="#5fc26b" ' + STYLO + '/><circle cx="16" cy="13" r="6" fill="#5fc26b" ' + STYLO + '/><circle cx="29" cy="9" r="6" fill="#5fc26b" ' + STYLO + '/><circle cx="42" cy="13" r="6" fill="#5fc26b" ' + STYLO + '/></svg>';
function metre(l) { return '<g><rect x="0" y="0" width="' + l + '" height="26" fill="#ffc93c" ' + STYLO + '/>' + rep(Math.floor(l / 12), function (i) { return '<path d="M' + (i + 1) * 12 + ' 0v' + (i % 5 === 4 ? 15 : 8) + '" stroke="#2e2a3b" stroke-width="2"/>'; }) + '</g>'; }
var VIGNETTES = {
  course: '<rect y="86" width="200" height="34" fill="#e0764e"/><path d="M0 103H200" stroke="#fff" stroke-width="3"/>' + ici(96, 104, .62, bondi()),
  longueur: '<rect y="92" width="70" height="28" fill="#e0764e"/><rect x="70" y="92" width="130" height="28" fill="#f6dc9c"/><path d="M40 84Q100 -6 172 88" fill="none" stroke="#fff" stroke-width="5" stroke-dasharray="3 11" stroke-linecap="round"/>' + ici(110, 82, .52, bondi()),
  javelot: '<rect y="92" width="200" height="28" fill="#7ccb6a"/><path d="M112 58L188 20" stroke="#2e2a3b" stroke-width="6" stroke-linecap="round"/><path d="M176 20L194 16L182 32Z" fill="#cfd5dd"/>' + ici(74, 106, .6, bondi()),
  reaction: '<rect x="66" y="8" width="68" height="104" rx="22" fill="#2e2a3b"/><circle cx="100" cy="38" r="20" fill="#7b2f33"/><circle cx="100" cy="82" r="20" fill="#5fe07a"/><circle cx="100" cy="82" r="26" fill="none" stroke="#5fe07a" stroke-width="4" opacity=".6"/>',
  saut: '<rect y="94" width="200" height="26" fill="#d9a066"/><path d="M34 84V104" stroke="#ef5350" stroke-width="6" stroke-linecap="round"/>' + ici(110, 86, .52, bondi()) + '<g transform="translate(34 100) scale(1 .6)">' + metre(140) + '</g>',
  pied: '<rect y="98" width="200" height="22" fill="#d9a066"/>' + ici(80, 104, .62, bondi()) + '<g transform="translate(150 52)"><circle r="26" fill="#fff" stroke="#3f9ad6" stroke-width="6"/><path d="M0 4V-15M-5 -38h10" stroke="#ef5350" stroke-width="5" stroke-linecap="round"/></g>',
  trente: '<rect y="94" width="200" height="26" fill="#d9a066"/><path d="M58 88Q42 56 58 26M142 88Q158 56 142 26" fill="none" stroke="#3f9ad6" stroke-width="6" stroke-linecap="round" stroke-dasharray="2 12"/>' + ici(98, 84, .56, bondi()) + '<g transform="translate(168 34)"><circle r="24" fill="#fff" stroke="#3f9ad6" stroke-width="5"/><text y="8" font-size="22" font-weight="800" text-anchor="middle" fill="#2e2a3b">30</text></g>',
  lancer: '<rect y="94" width="200" height="26" fill="#d9a066"/><path d="M30 28V96M30 66H74V96" fill="none" stroke="#8a5a34" stroke-width="9" stroke-linecap="round" stroke-linejoin="round"/><g transform="translate(52 92) scale(.52)">' + bondi() + '</g><path d="M80 50Q118 8 152 62" fill="none" stroke="#fff" stroke-width="5" stroke-dasharray="3 11" stroke-linecap="round"/><g transform="translate(160 80)"><circle r="16" fill="#ef7a6a" ' + STYLO + '/><path d="M-13 -6Q0 4 14 -5M-12 6Q0 14 12 7" fill="none" stroke="#fff" stroke-width="4"/></g>',
  coeur: '<rect width="200" height="120" fill="#ffe3e0"/><path d="M100 104C40 66 40 24 72 20C88 18 98 30 100 38C102 30 112 18 128 20C160 24 160 66 100 104Z" fill="#ef5350" ' + STYLO + '/><path d="M8 66H74L86 44L102 84L114 58L122 66H192" fill="none" stroke="#fff" stroke-width="6" stroke-linecap="round" stroke-linejoin="round"/>',
  navette: '<rect y="86" width="200" height="34" fill="#e0764e"/><path d="M26 86V120M174 86V120" stroke="#fff" stroke-width="6"/><path d="M50 22H146m-14-11 14 11-14 11M146 58" fill="none" stroke="#2a6fa5" stroke-width="7" stroke-linecap="round" stroke-linejoin="round"/>' + ici(98, 112, .5, bondi())
};
function vignette(id) { return '<svg viewBox="0 0 200 120" preserveAspectRatio="xMidYMid slice" aria-hidden="true">' + VIGNETTES[id] + '</svg>'; }

/* ───── les écrans ───── */
var quand = '', E = null, S = null, image = 0, minuteurs = [];
function plusTard(f, ms) { minuteurs.push(setTimeout(f, ms)); }
function arreter() { cancelAnimationFrame(image); minuteurs.forEach(clearTimeout); minuteurs = []; S = null; if (window.speechSynthesis) speechSynthesis.cancel(); }
function boucle(f) { var moi = S, avant = performance.now(); (function un(t) { if (S !== moi || !S) return; var d = Math.min(.05, Math.max(0, (t - avant) / 1000)); avant = t; if (f(d) !== false && S === moi) image = requestAnimationFrame(un); })(avant); }
function ecran(n) { ['choix', 'jeu', 'fin'].forEach(function (i) { $(i).hidden = i !== n; }); document.body.dataset.ecran = n; $('autre').hidden = true; $('retour').lastChild.textContent = n === 'choix' ? 'Retour' : 'Carnet'; document.querySelector('main').scrollTop = 0; }
var dernier = '';
function consigne(t, sorte, sansVoix) { dernier = t; $('dit').innerHTML = typo(t); $('consigne').className = sorte || ''; $('consigne').querySelector('.chef').innerHTML = D.svg(D.tete('grenouille', sorte === 'bien' ? 'joie' : '')); if (!sansVoix) dire(t); }
function mesure(t) { $('mesure').hidden = !t; $('mesure').textContent = typo(t || ''); }
function bas(h, c) { $('bas').className = c || ''; $('bas').innerHTML = h; }
function bouton(a, mot, c) { return '<button type="button" class="' + (c || 'reponse') + '" data-a="' + a + '">' + typo(mot) + '</button>'; }
function choix() {
  arreter(); E = null; ecran('choix');
  ['stade', 'vrai'].forEach(function (o) { $(o).innerHTML = EPREUVES.filter(function (e) { return e.ou === o; }).map(function (e) { var m = meilleur(e, valeurs(e)); return '<button type="button" class="epreuve" data-e="' + e.id + '">' + vignette(e.id) + '<b>' + typo(e.nom) + '</b><span>' + typo(e.court) + '</span><i>' + (m === null ? 'À toi !'.replace(' ', '\u00a0') : typo(e.dit(m))) + '</i></button>'; }).join(''); });
  if (!$('grand')) $('vrai').insertAdjacentHTML('beforebegin', '<p id="grand">' + typo('<b>Pour le grand :</b> un sol sec et dégagé, de la place autour, de l’eau à portée. Restez tout près. On s’arrête dès que quelque chose fait mal ou que la tête tourne. Aucun nombre n’est à atteindre.') + '</p>');
  dernier = 'Choisis une épreuve. Le record à battre, c’est le tien !'; if (petit) dire(dernier);
}
function ouvrir(id) { arreter(); E = EPREUVES.filter(function (e) { return e.id === id; })[0]; ecran('jeu'); document.body.dataset.epreuve = id; $('autre').hidden = !AUTREMENT[id]; mesure(''); JOUE[id](); }

/* ───── sur le stade ───── */
var M100 = 58;                                             // pixels pour un mètre de piste
var JOUE = {
  course: function () {
    S = { etat: 'pret', x: 0, elan: 0, t: 0, cote: '', foulee: 0, trace: [] };
    var piste = '<g id="piste"><rect x="-900" y="392" width="8000" height="150" fill="#e0764e"/>' + rep(4, function (i) { return '<path d="M-900 ' + (392 + i * 50) + 'H7100" stroke="#fff" stroke-width="4"/>'; }) + rep(11, function (i) { return '<path d="M' + i * 10 * M100 + ' 392V542" stroke="#fff" stroke-width="' + (i % 10 ? 4 : 14) + '" opacity="' + (i % 10 ? .55 : 1) + '"/><g transform="translate(' + i * 10 * M100 + ' 330)"><path d="M0 0V60" stroke="#2e2a3b" stroke-width="5"/><rect x="-38" y="-24" width="76" height="40" rx="10" fill="#fff" stroke="#2e2a3b" stroke-width="4"/><text y="6" font-size="25">' + i * 10 + '</text></g>'; }) + '</g>';
    scene(decor() + piste + (fantome.length ? '<g id="fantome" opacity=".38">' + ici(0, 0, .85, bondi()) + '</g>' : '') + '<g id="moi">' + bondi() + '</g>'); bouge('moi', 230, 524); bouge('piste', 230); bouge('fantome', 230, 470);
    mesure('0,00 s'); bas('<button type="button" class="pied" data-pied="g">' + PIED + 'Gauche</button><button type="button" class="pied" data-pied="d">' + PIED + 'Droite</button>', 'pieds');
    consigne('Un pied, puis l’autre ! ' + (fantome.length ? 'L’ombre, c’est ton record. ' : '') + 'Attends le signal…'); depart();
  },
  longueur: function () {
    S = { etat: 'pret', x: -24, v: 0, t: 0, foulee: 0 };
    scene(decor() + '<g id="piste"><rect x="-2600" y="404" width="2606" height="120" fill="#e0764e"/><path d="M-2600 464H-10" stroke="#fff" stroke-width="4"/><rect x="60" y="404" width="1400" height="120" fill="#f6dc9c"/><path d="M60 404H1460M60 524H1460" stroke="#d9a066" stroke-width="8"/><rect id="planche" x="-26" y="404" width="26" height="120" fill="#fff" stroke="#2e2a3b" stroke-width="4"/><rect x="0" y="404" width="10" height="120" fill="#ef5350"/>' + rep(9, function (i) { return '<g transform="translate(' + (i + 1) * M100 * 1.4 + ' 560)"><path d="M0 -30V-12" stroke="#2e2a3b" stroke-width="5"/><text y="12" font-size="24">' + (i + 1) + ' m</text></g>'; }) + '<g id="trace"></g></g><g id="moi">' + bondi() + '</g>');
    placeSaut(); bas('<button type="button" class="action" data-a="saute">Je cours !</button>'); consigne('Bondi va courir. Touche le bouton quand son pied arrive sur la planche blanche, juste avant la ligne rouge.');
  },
  javelot: function () {
    S = { etat: 'pret', angle: petit ? 0 : 60, lances: [] }; dessineJavelot(); reglageJavelot();
    consigne(petit ? 'Bondi lance toujours avec la même force. Comment doit partir le javelot ? Tu as trois essais.' : 'Bondi lance toujours avec la même force. Toi, tu choisis l’angle. Tu as trois essais pour trouver le meilleur.');
  },
  reaction: function () { S = { etat: 'pret', l: [] }; feu('gris'); mesure(''); consigne('Pose ton doigt près du feu. Dès qu’il devient vert, touche ! On fait cinq essais.'); bas(bouton('feu', 'Je suis prêt', 'gros')); },
  saut: function () {
    S = { etat: 'regle', v: meilleur(E, valeurs(E)) || 100 }; dessineSaut();
    consigne('Colle un ruban par terre. Pieds derrière, saute ! Un adulte mesure du ruban jusqu’à ton talon. Écris la mesure ici.');
    bas([-10, -1, 1, 10].map(function (d) { return '<button type="button" class="cran" data-cran="' + d + '" aria-label="' + (d < 0 ? 'Enlever ' : 'Ajouter ') + Math.abs(d) + ' centimètre' + (Math.abs(d) > 1 ? 's' : '') + '">' + (d < 0 ? '−' : '+') + Math.abs(d) + '</button>'; }).join('') + bouton('note', 'Écrire dans mon carnet', 'gros'), 'regle');
  },
  pied: function () { chrono('Mets-toi près d’un mur, sans chaussettes qui glissent. Quand tu lèves un pied, un adulte appuie. Quand ton pied se pose, il arrête.'); },
  navette: function () { chrono('Marque deux lignes à cinq grands pas l’une de l’autre, là où rien ne gêne. Va toucher l’autre ligne et reviens, deux fois. Un adulte tient le chronomètre.'); }
};
function depart() {
  S.etat = 'pret'; S.x = 0; S.elan = 0; S.t = 0; S.trace = []; S.cote = ''; var moi = S;
  plusTard(function () { if (S !== moi) return; consigne('À vos marques… Prêts…', '', true); notes([330]); S.etat = 'marques'; plusTard(function () { if (S !== moi || S.etat !== 'marques') return; S.etat = 'course'; notes([880, 880], 'square', .08); consigne('Partez !', 'bien', true); boucle(cours); }, alea(1200, 2600)); }, petit && !muet ? 2600 : 1500);
}
function foule(c) {
  if (!S) return; if (S.etat === 'marques') { oups(); S.etat = 'faux'; consigne('Faux départ ! On attend le signal. On recommence…', 'non'); return depart(); }
  if (S.etat !== 'course') return; if (c === S.cote) { consigne('L’autre pied ! Une fois à gauche, une fois à droite.', 'non', true); return; }
  if ($('consigne').className === 'non') consigne('Oui, continue !', 'bien', true);
  S.cote = c; S.elan += 1.1; S.foulee++; pas(c === 'g'); $('bas').querySelectorAll('.pied').forEach(function (b) { b.classList.toggle('tour', b.dataset.pied !== c); });
}
function cours(d) {
  S.t += d; S.elan *= Math.exp(-.65 * d); var v = vitesse(S.elan); S.x += v * d; var n = Math.floor(S.t * 4); while (S.trace.length < n) S.trace.push(r1(S.x));
  var a = Math.sin(S.x * 2.6), f = Math.min(1, v / 5); pose($('moi'), a * 46 * f, -a * 46 * f, -a * 50 * f, a * 50 * f); bouge('moi', 230, 524 - Math.abs(a) * 9 * f); bouge('piste', 230 - S.x * M100); bouge('loin', -S.x * 14 % 560);
  if (fantome.length && $('fantome')) { var k = S.t * 4, i = Math.floor(k), p = i ? fantome[Math.min(fantome.length, i) - 1] : 0, q = fantome[Math.min(fantome.length - 1, i)], x = p + (q - p) * (k - i); bouge('fantome', 230 + (x - S.x) * M100, 470); var b = Math.sin(x * 2.6); pose($('fantome'), b * 46, -b * 46, -b * 50, b * 50); }
  mesure(virgule(S.t, 2) + ' s');
  if (S.x >= 100) { var t = Math.max(958, Math.round(S.t * 100)), m = meilleur(E, valeurs(E)); if (m === null || t < m) fantome = S.trace.concat([100]).slice(0, 400); S.etat = 'fini'; bien(); bas(''); consigne('Arrivée !', 'bien'); plusTard(function () { fini(t); }, 900); return false; }
  if (S.t > 88) { consigne('On reprend son souffle, et on recommence !'); depart(); return false; }
}
function placeSaut() { bouge('piste', 210 - Math.min(S.x, 1.4) * M100 * 1.4); bouge('loin', -(S.x + 24) * 14 % 560); bouge('moi', 210 + (S.x - Math.min(S.x, 1.4)) * M100 * 1.4, 480 - (S.y || 0) * 80); }
function courtSaut(d) {
  var vmax = petit ? 4.6 : 6.6; S.v = Math.min(vmax, S.v + 3.4 * d); S.x += S.v * d; var a = Math.sin(S.x * 2.6); pose($('moi'), a * 46, -a * 46, -a * 50, a * 50); placeSaut(); var p = $('planche'); if (p) p.setAttribute('fill', S.x > -1.7 ? '#ffc93c' : '#fff');
  if (S.x > (petit ? .35 : .12)) { S.etat = 'mordu'; oups(); pose($('moi'), 0, 0, 0, 0); consigne('Le pied a dépassé la ligne rouge : on dit que le saut est mordu, il ne compte pas. Touche un peu plus tôt !', 'non'); bas(bouton('encoreSaut', 'Je recommence', 'gros')); return false; }
}
function envol() { S.etat = 'vol'; S.perdu = Math.max(0, Math.round(-S.x * 100)); S.x0 = S.x; S.tv = 0; S.jambes = 0; notes([392, 523, 659]); bas('<button type="button" class="action" data-a="jambes">Les jambes devant !</button>'); consigne('Il vole ! Touche encore, au plus haut du saut.', 'bien', true); boucle(vole); }
function vole(d) {
  S.tv += d * (petit ? .75 : 1); var T = .95, p = Math.min(1, S.tv / T), L = (petit ? 3.4 : 4.9) + S.jambes; S.x = S.x0 + L * p; S.y = 4 * 1.25 * p * (1 - p); var j = S.jambes ? 1 : 0; pose($('moi'), -30 - j * 50, 20 - j * 90, -100, -80); placeSaut();
  if (p >= 1) { S.y = 0; S.etat = 'mesure'; notes([196], 'sine', .2); var cm = Math.max(50, Math.round(S.x * 100)); pose($('moi'), -70, -60, -60, -40); placeSaut(); $('trace').innerHTML = '<ellipse cx="' + r1(S.x * M100 * 1.4) + '" cy="486" rx="34" ry="9" fill="#d9a066"/><g transform="translate(0 498)">' + metre(Math.max(12, Math.round(S.x * M100 * 1.4))) + '</g>'; bouge('piste', 90 - Math.max(0, S.x - 4.6) * M100 * 1.4); bouge('moi', 90 + (S.x - Math.max(0, S.x - 4.6)) * M100 * 1.4 + 34, 470);
    mesure(enM(cm)); bas(bouton('voirSaut', 'Voir le résultat', 'gros')); S.cm = cm; consigne((S.perdu > 5 ? 'Tu as sauté ' + S.perdu + ' cm avant la ligne : ' + S.perdu + ' cm perdus. ' : 'Juste sur la planche, bravo ! ') + (S.jambes > .3 ? 'Et les jambes bien devant.' : 'La prochaine fois, lance les jambes devant au plus haut.'), 'bien'); return false; }
}
/* le javelot : tout est à l'échelle, les anciens lancers restent dessinés */
var PX = 8.3, BASE = 430, X0 = 96, TEINTES = ['#ef5350', '#8e63c7', '#e29a12'];
function trajet(a, f) { var o = vol(a), s = '', n = 36; for (var i = 0; i <= n * f; i++) { var t = o.t * i / n; s += (i ? 'L' : 'M') + r1(X0 + o.vx * t * PX) + ' ' + r1(BASE - (H0 + o.vy * t - G * t * t / 2) * PX); } return s; }
function lance(x, y, a, c) { return '<g transform="translate(' + r1(x) + ' ' + r1(y) + ') rotate(' + r1(-a) + ')"><path d="M-46 0H40" stroke="' + K.noir + '" stroke-width="8" stroke-linecap="round"/><path d="M-46 0H40" stroke="' + (c || '#ffc93c') + '" stroke-width="4" stroke-linecap="round"/><path d="M36 -6L58 0L36 6Z" fill="#cfd5dd" ' + STYLO + '/></g>'; }
function dessineJavelot(enVol) {
  var a = S.angle || 0, s = decor() + rep(6, function (i) { return '<path d="M' + (X0 + i * 10 * PX) + ' 430V520" stroke="#fff" stroke-width="5" opacity=".8"/><text x="' + (X0 + i * 10 * PX) + '" y="552" font-size="24">' + i * 10 + '</text>'; }) + '<text x="' + (X0 + 250) + '" y="584" font-size="20">mètres</text>';
  S.lances.forEach(function (l, i) { s += '<path d="' + trajet(l, 1) + '" fill="none" stroke="' + TEINTES[i] + '" stroke-width="5" stroke-dasharray="2 11" stroke-linecap="round"/><g transform="translate(' + r1(X0 + portee(l) / 100 * PX) + ' ' + (440 + i * 22) + ')"><path d="M0 0V-40L26 -30L0 -20" fill="' + TEINTES[i] + '" ' + STYLO + '/></g>'; });
  s += ici(X0 - 24, 486, .84, bondi());
  if (!enVol) s += (S.etat === 'pret' && (a || !petit) ? '<path d="M' + X0 + ' 415h70" stroke="#2e2a3b" stroke-width="3" stroke-dasharray="6 6"/><path d="M' + (X0 + 50) + ' 415A50 50 0 0 0 ' + r1(X0 + 50 * Math.cos(a * Math.PI / 180)) + ' ' + r1(415 - 50 * Math.sin(a * Math.PI / 180)) + '" fill="none" stroke="#ef5350" stroke-width="5"/>' : '') + (S.etat === 'pret' ? lance(X0 + 4, 415, a) : ''); else s += enVol;
  scene(s); pose($('scene').querySelector('.bondi'), 24, -24, -60 - a * .3, 40);
}
function reglageJavelot() {
  if (petit) { mesure(''); return bas([[15, 'Presque à plat'], [40, 'Un peu en l’air'], [70, 'Tout en haut']].map(function (x) { return '<button type="button" class="carte" data-angle="' + x[0] + '" aria-label="' + x[1] + '"' + (S.lances.indexOf(x[0]) >= 0 ? ' disabled' : '') + '><svg viewBox="0 0 100 80" aria-hidden="true"><path d="M8 72H92" stroke="#3b914b" stroke-width="5" stroke-linecap="round"/><g transform="translate(18 66) rotate(' + -x[0] + ')"><path d="M0 0H56m-14-10 14 10-14 10" fill="none" stroke="#1f5f93" stroke-width="7" stroke-linecap="round" stroke-linejoin="round"/></g></svg>' + x[1] + '</button>'; }).join(''), 'trois'); }
  mesure(S.angle + '°'); bas([-10, -1, 1, 10].map(function (d) { return '<button type="button" class="cran" data-angle-plus="' + d + '" aria-label="' + (d < 0 ? 'Baisser de ' : 'Lever de ') + Math.abs(d) + ' degré' + (Math.abs(d) > 1 ? 's' : '') + '">' + (d < 0 ? '−' : '+') + Math.abs(d) + '°</button>'; }).join('') + bouton('lance', 'Je lance', 'gros'), 'regle');
}
function lancer() {
  if (S.etat !== 'pret') return; S.etat = 'vol'; S.tv = 0; bas(''); notes([392, 587]); var a = S.angle, o = vol(a), c = TEINTES[S.lances.length], T = CALME ? .1 : 1.5;
  boucle(function (d) {
    S.tv += d; var p = Math.min(1, S.tv / T), t = o.t * p, vy = o.vy - G * t; dessineJavelot('<path d="' + trajet(a, p) + '" fill="none" stroke="' + c + '" stroke-width="5" stroke-linecap="round"/>' + lance(X0 + o.vx * t * PX, BASE - (H0 + o.vy * t - G * t * t / 2) * PX, Math.atan2(vy, o.vx) * 180 / Math.PI)); mesure(enM(Math.round(portee(a) * p)));
    if (p < 1) return; notes([220], 'sine', .2); S.lances.push(a); S.etat = 'pose'; var n = S.lances.length, v = portee(a), av = n > 1 ? portee(S.lances[n - 2]) : 0; dessineJavelot();
    if (n === 3) { var m = Math.max.apply(null, S.lances.map(portee)), w = S.lances[S.lances.map(portee).indexOf(m)]; consigne('Ton meilleur lancer : ' + enM(m) + (petit ? '.' : ', avec un angle de ' + w + '°.') + ' Ni trop haut, ni trop bas !', 'bien'); mesure(enM(m)); bien(); bas(bouton('voirJavelot', 'Voir le résultat', 'gros')); return false; }
    consigne((n === 1 ? enM(v) + '.' : v > av ? 'Plus loin ! ' + enM(v) + '.' : v < av ? 'Moins loin : ' + enM(v) + '.' : 'Pareil : ' + enM(v) + '.') + ' Et si tu changeais l’angle ?', n > 1 && v > av ? 'bien' : ''); S.etat = 'pret'; reglageJavelot(); mesure(petit ? enM(v) : S.angle + '°'); dessineJavelot(); return false;
  });
}
/* le feu vert */
function feu(c) {
  scene(decor() + '<rect x="176" y="70" width="248" height="430" rx="80" fill="#2e2a3b"/><rect x="286" y="490" width="28" height="90" fill="#2e2a3b"/><circle cx="300" cy="180" r="84" fill="' + (c === 'rouge' ? '#ff5a52' : '#5e3236') + '"/><circle cx="300" cy="386" r="84" fill="' + (c === 'vert' ? '#5fe07a' : '#2c5238') + '"/>' + (c === 'vert' ? '<circle cx="300" cy="386" r="104" fill="none" stroke="#5fe07a" stroke-width="12" opacity=".6"/>' : ''));
}
function attendVert() { S.etat = 'attend'; feu('rouge'); mesure('Essai ' + (S.l.length + 1) + ' sur 5'); bas('<button type="button" class="action" data-a="touche">Touche au vert !</button>'); consigne('Attends… attends…', '', true); var moi = S; plusTard(function () { if (S !== moi) return; feu('vert'); S.etat = 'vert'; requestAnimationFrame(function (t) { if (S === moi) S.t0 = t; }); S.t0 = performance.now(); }, alea(1300, 3800)); }
function touche(quand) {
  if (!S || E.id !== 'reaction') return; if (S.etat === 'attend') { minuteurs.forEach(clearTimeout); minuteurs = []; S.etat = 'pause'; oups(); consigne('Trop tôt ! Le feu était encore rouge. On refait cet essai.', 'non'); return bas(bouton('feu', 'Je suis prêt', 'gros')); }
  if (S.etat !== 'vert') return; var ms = Math.round(quand - S.t0); if (ms < 80) { S.etat = 'pause'; consigne('Ça, c’était de la chance ! On refait cet essai.', 'non'); return bas(bouton('feu', 'Je suis prêt', 'gros')); }
  ms = Math.min(3000, ms); S.l.push(ms); S.etat = 'pause'; notes([700]); mesure(E.dit(ms));
  if (S.l.length < 5) { consigne((ms === Math.min.apply(null, S.l) && S.l.length > 1 ? 'Ton plus rapide ! ' : 'Vu ! ') + 'Encore ' + (5 - S.l.length) + '.', 'bien', true); bas(''); return plusTard(attendVert, 1100); }
  var tri = S.l.slice().sort(function (a, b) { return a - b; }), v = tri[2]; S.v = v; bien(); consigne('Tes cinq temps, du plus court au plus long : ' + tri.map(E.dit).join(', ') + '. On garde celui du milieu : ' + E.dit(v) + '.', 'bien'); mesure(E.dit(v)); bas(bouton('voirFeu', 'Voir le résultat', 'gros'));
}
/* ───── pour de vrai ───── */
function dessineSaut() {
  var l = 60 + S.v / 400 * 430, h = Math.min(130, 60 + S.v * .3); scene(DEFS + '<rect x="-500" y="-400" width="1600" height="830" fill="#ddf0e4"/><rect x="-500" y="430" width="1600" height="700" fill="#d9a066"/><path d="M-500 470H1100M-500 530H1100" stroke="#c48a50" stroke-width="4"/><path d="M70 420V520" stroke="#ef5350" stroke-width="12" stroke-linecap="round"/><path d="M70 416Q' + r1(70 + l * .4) + ' ' + r1(416 - h * 2) + ' ' + r1(70 + l * .84) + ' 416" fill="none" stroke="#3f9ad6" stroke-width="6" stroke-dasharray="3 14" stroke-linecap="round"/><g transform="translate(70 486)">' + metre(Math.round(l * .84)) + '</g><g id="moi">' + bondi() + '</g>');
  bouge('moi', 70 + l * .84 + 14, 470); pose($('moi'), -10, 12, -70, -40); mesure(enM(S.v));
}
function chrono(t) { S = { etat: 'pret', t: 0 }; cadran(); mesure('0,0 s'); consigne(t); bas('<button type="button" class="action" data-a="go">C’est parti !</button>'); }
function cadran() {
  var a = S.t % 60 * 6, r = a * Math.PI / 180; scene(DEFS + '<rect x="-500" y="-400" width="1600" height="1600" fill="#cdeed3"/><rect x="272" y="62" width="56" height="60" rx="12" fill="#8d97a6" ' + STYLO + '/><path d="M452 150l28-28" stroke="#2e2a3b" stroke-width="22" stroke-linecap="round"/><circle cx="300" cy="320" r="206" fill="#fffdf8" stroke="#1f5f93" stroke-width="22"/>' + (S.t > .05 ? '<path d="M300 320V160A160 160 0 ' + (a > 180 ? 1 : 0) + ' 1 ' + r1(300 + Math.sin(r) * 160) + ' ' + r1(320 - Math.cos(r) * 160) + 'Z" fill="#ffe6a3"/>' : '') + rep(60, function (i) { return '<path d="M300 ' + (i % 5 ? 140 : 134) + 'V' + (i % 5 ? 148 : 156) + '" transform="rotate(' + i * 6 + ' 300 320)" stroke="#2e2a3b" stroke-width="' + (i % 5 ? 3 : 6) + '"/>'; }) + rep(12, function (i) { var b = i * Math.PI / 6; return '<text x="' + r1(300 + Math.sin(b) * 138) + '" y="' + r1(330 - Math.cos(b) * 138) + '" font-size="27">' + (i ? i * 5 : 60) + '</text>'; }) + '<path d="M300 344V172" transform="rotate(' + r1(a) + ' 300 320)" stroke="#ef5350" stroke-width="9" stroke-linecap="round"/><circle cx="300" cy="320" r="14" fill="#2e2a3b"/>');
}
function go() { S.etat = 'compte'; S.debut = performance.now(); notes([880], 'square', .08); consigne(E.id === 'coeur' ? 'Compte chaque coup, dans ta tête…' : E.id === 'trente' ? 'C’est parti ! Compte bien. Un rythme que tu peux garder…' : E.id === 'pied' ? 'Le chronomètre tourne. Regarde un point droit devant toi, sans bouger les yeux.' : 'Cours ! Touche bien chaque ligne.', '', true); bas('<button type="button" class="action" data-a="stop">Stop !</button>'); var n = 0, max = E.duree || E.bornes[1] / 10; boucle(function () { S.t = Math.min(max, (performance.now() - S.debut) / 1000); mesure(virgule(S.t, 1) + ' s'); if (n++ % 6 === 0) cadran(); if (S.t >= max) { stop(); return false; } }); }
function stop() { if (!S || S.etat !== 'compte') return; if (E.duree) { if (S.t < E.duree - .05) { clic(); return ouvrir(E.id); } S.t = E.duree; cadran(); bien(); consigne(E.id === 'coeur' ? 'Stop ! Combien de coups as-tu comptés ? Fois quatre, cela fait une minute.' : 'Stop ! Combien en as-tu compté ?', 'bien'); return regle(); } S.t = Math.min(E.bornes[1] / 10, (performance.now() - S.debut) / 1000); S.etat = 'arret'; cadran(); mesure(virgule(S.t, 1) + ' s'); if (S.t * 10 < E.bornes[0]) { consigne('C’est trop court pour compter. On recommence ?', 'non'); return bas('<button type="button" class="action" data-a="go">C’est parti !</button>'); } bien(); consigne(S.t >= 60 && E.id === 'pied' ? 'Une minute entière ! On arrête là, c’est magnifique.' : 'C’est arrêté. On l’écrit dans le carnet ?', 'bien'); bas(bouton('noteChrono', 'Écrire', 'gros') + bouton('refaire', 'Refaire sans écrire')); }

/* compter pendant trente ou quinze secondes, puis écrire son nombre ; ou écrire une longueur mesurée */
function regle() { S.etat = 'ecrit'; S.v = E.part; bas(E.crans.map(function (d) { return '<button type="button" class="cran" data-cran="' + d + '" aria-label="' + (d < 0 ? 'Enlever ' : 'Ajouter ') + Math.abs(d) + (E.id === 'lancer' ? ' centimètres' : '') + '">' + (d < 0 ? '−' : '+') + Math.abs(d) + '</button>'; }).join('') + bouton('note', 'Écrire', 'gros'), 'regle'); dessineNombre(); }
function dessineNombre() {
  if (E.id === 'saut') return dessineSaut(); mesure(E.id === 'coeur' ? S.v + ' × 4 = ' + S.v * 4 : E.dit(S.v));
  if (E.id === 'lancer') { var x = 170 + S.v / 2000 * 350, h = 60 + S.v / 2000 * 230; return scene(DEFS + '<rect x="-500" y="-400" width="1600" height="850" fill="#ddf0e4"/><rect x="-500" y="450" width="1600" height="700" fill="#d9a066"/><path d="M-500 500H1100M-500 560H1100" stroke="#c48a50" stroke-width="4"/><path d="M58 250V455M58 372H168V455" fill="none" stroke="#8a5a34" stroke-width="20" stroke-linecap="round" stroke-linejoin="round"/><g transform="translate(114 448) scale(1.05)">' + bondi() + '</g><path d="M170 330Q' + r1((170 + x) / 2) + ' ' + r1(330 - h * 1.6) + ' ' + r1(x) + ' 436" fill="none" stroke="#3f9ad6" stroke-width="6" stroke-dasharray="3 14" stroke-linecap="round"/><g transform="translate(' + r1(x) + ' 446)"><circle r="24" fill="#ef7a6a" ' + STYLO + '/><path d="M-19 -8Q0 6 20 -7M-18 9Q0 20 18 10" fill="none" stroke="#fff" stroke-width="5"/></g><g transform="translate(114 492)">' + metre(Math.round(x - 114)) + '</g>'); }
  scene(DEFS + '<rect x="-500" y="-400" width="1600" height="1600" fill="' + (E.id === 'coeur' ? '#ffe3e0' : '#cdeed3') + '"/>' + (E.id === 'coeur' ? '<path d="M300 520C70 380 70 190 190 170C255 160 292 206 300 240C308 206 345 160 410 170C530 190 530 380 300 520Z" fill="#ef5350" ' + STYLO + '/>' : '<circle cx="300" cy="320" r="190" fill="#fffdf8" stroke="#1f5f93" stroke-width="20"/>') + '<text class="' + (E.id === 'coeur' ? 'clair' : '') + '" x="300" y="368" font-size="130">' + S.v + '</text>');
}
function duree(t) { S = { etat: 'pret', t: 0 }; cadran(); mesure(E.duree + ' s'); consigne(t); bas('<button type="button" class="action" data-a="go">C’est parti !</button>'); }
JOUE.trente = function () { duree('Saute sur place, pieds joints, et compte à voix haute. Le chronomètre s’arrête tout seul.'); };
JOUE.lancer = function () { S = {}; consigne('Assis contre un mur, lance une paire de chaussettes en boule. Un grand mesure du mur jusqu’à la boule. Combien ?'); regle(); };
JOUE.coeur = function () { S = { etat: 'choix', t: 0 }; cadran(); mesure(''); consigne('Pose la main sur ton cœur, ou deux doigts sur ton cou, avec un grand. Es-tu au calme, ou viens-tu de bouger une minute ?'); bas(bouton('calme', 'Au calme') + bouton('bouge', 'J’ai bougé')); };

/* ───── le résultat ───── */
function fini(v) {
  v = Math.max(E.bornes[0], Math.min(E.bornes[1], Math.round(v))); var avant = valeurs(E), m = meilleur(E, avant), d = new Date(); essais[E.id].push([v, d.getFullYear() + '-' + ('0' + (d.getMonth() + 1)).slice(-2) + '-' + ('0' + d.getDate()).slice(-2)].concat(E.neutre ? [quand] : []));
  if (essais[E.id].length > MAX) { var i = valeurs(E).indexOf(meilleur(E, valeurs(E))); essais[E.id].splice(i === 0 ? 1 : 0, 1); } garder(); if (faits.indexOf(E.id) < 0) { faits.push(E.id); ecrire('olympiades-v1-carnet', faits); }
  resume(v, avant, m);
}
function resume(v, avant, m) {
  var e = E, record = m !== null && (e.haut ? v > m : v < m), der = avant.length ? avant[avant.length - 1] : null; arreter(); ecran('fin');
  var t = m === null ? 'C’est ta première mesure. Voilà ton record à battre !' : record ? 'Nouveau record ! Avant, c’était ' + e.dit(m) + '.' : v === m ? 'Pile ton record !' : 'Ton record reste ' + e.dit(m) + '. Chaque essai compte.';
  if (e.neutre) t = suiteCoeur(e);
  $('fin').innerHTML = '<div class="tableau"><div class="chef">' + D.svg(D.tete('grenouille', 'joie')) + '</div><div><h1>' + typo(e.dit(v)) + '</h1><p>' + typo(t) + '</p></div></div>' + (!e.neutre && der !== null && der !== v ? '<div class="bloc" id="question"></div>' : '') + (valeurs(e).length > 1 ? '<div class="bloc"><h2>Mes essais</h2>' + courbe(e) + '</div>' : '') + (e.grands.length ? '<div class="bloc"><h2>' + typo(e.id === 'course' ? 'Quand le guépard arrive, où sont les autres ?' : 'À la même échelle') + '</h2>' + echelle(e, meilleur(e, valeurs(e))) + '</div>' : '')
    + (e.ou === 'vrai' ? '<div class="bloc" id="vu">' + vu(e) + '</div>' : '') + '<div class="bloc"><h2>Ce que ça demande</h2><p class="demande">' + e.demande.map(function (x) { return '<span>' + x + '</span>'; }).join('') + '</p><p>' + typo(e.savoir) + '</p>' + (AUTREMENT[e.id] ? '<p class="autrement">' + typo(AUTREMENT[e.id]) + '</p>' : '') + '</div><div class="boutons">' + bouton('encore', 'Encore !', 'gros') + bouton('carnet', 'Une autre épreuve', 'gros clair') + '</div>' + (e.ou === 'vrai' ? bouton('efface', 'Je me suis trompé : effacer cette mesure', 'mini') : '');
  dernier = e.dit(v) + '. ' + t; if (record || m === null) bien(); dire(dernier); if ($('question')) question(e, v, der);
}
function suiteCoeur(e) {
  var l = essais[e.id], un = function (q) { return l.filter(function (x) { return x[2] === q; }).slice(-1)[0]; }, c = un('calme'), b = un('bouge');
  return !b ? 'C’est ton cœur au calme. Maintenant, bouge une minute, et recompte tout de suite.' : !c ? 'C’est ton cœur après avoir bougé. Repose-toi un peu, puis recompte au calme.' : 'Au calme : ' + c[0] + '. Après avoir bougé : ' + b[0] + '. ' + (b[0] > c[0] ? 'Il a accéléré pour nourrir tes muscles !' : 'Presque pareil ? Compter son cœur est difficile, essaie encore.');
}
/* un parent dit oui (joueurs/missions.js) : les points viennent d'avoir bougé, jamais du nombre obtenu. Une fois par jour et par épreuve. */
function vu(e) {
  var M = window.Missions, j = JR && JR.actif(); if (!M || !j) return '<p>' + typo('Montre ta mesure à un grand, et raconte-lui comment tu as fait.') + '</p>';
  var x = M.une(j.id, 'sport/' + e.id), d = new Date(), matin = new Date(d.getFullYear(), d.getMonth(), d.getDate()).getTime();
  if (x && x.attend) return '<p>' + typo('Un grand doit encore dire oui. Va lui raconter !') + '</p><a href="../joueurs/parents.html">Je suis un grand</a>'; if (x && x.dernier >= matin) return '<p>' + typo('Cette épreuve est déjà comptée aujourd’hui. Continue pour le plaisir !') + '</p>';
  return '<p>' + typo('Un grand était là ? Il peut dire oui : ' + (x && x.fois ? 5 : 10) + ' points pour avoir bougé, quel que soit ton nombre.') + '</p>' + bouton('vu', 'Un grand m’a vu');
}
/* se comparer à soi : pour un petit, plus ou moins ; pour un grand, de combien */
function question(e, v, der) {
  var mieux = e.haut ? v > der : v < der, d = Math.abs(v - der), q = $('question'), rate = false, temps = e.id === 'course' || e.id === 'reaction' || e.id === 'pied' || e.id === 'navette';
  var dit = function (x) { return temps ? e.dit(x) : x >= 100 ? enM(x) : x + ' cm'; }, reac = e.id === 'reaction', bon, l;
  if (petit || reac) { bon = v > der ? 'plus' : 'moins'; l = [['plus', temps ? 'Plus long' : 'Plus loin'], ['moins', temps ? 'Plus court' : 'Moins loin']]; if (reac && e.dit(v) === e.dit(der)) { q.remove(); return; } }
  else { bon = String(d); l = melange(ecartChoix(d, e)).map(function (x) { return [String(x), dit(x)]; }); }
  q.innerHTML = '<p>' + typo('La fois d’avant : <b>' + e.dit(der) + '</b>. Cette fois : <b>' + e.dit(v) + '</b>. ' + (petit || reac ? temps ? 'Ce temps est-il plus long ou plus court ?' : 'Est-ce plus loin ou moins loin ?' : 'Quelle est la différence ?')) + '</p><div class="choixrep">' + l.map(function (x) { return '<button type="button" class="reponse" data-q="' + x[0] + '">' + typo(x[1]) + '</button>'; }).join('') + '</div><p class="explique" aria-live="polite" hidden></p>';
  q.onclick = function (ev) {
    var b = ev.target.closest('[data-q]'); if (!b || b.disabled || q.dataset.ok) return; var p = q.querySelector('.explique'), ok = b.dataset.q === bon, g = Math.max(v, der), k = Math.min(v, der), t; p.hidden = false;
    if (ok) { q.dataset.ok = 1; bien(); b.classList.add('juste'); resultat(!rate); t = 'Oui ! ' + (petit || reac ? '' : e.dit(g) + ' − ' + e.dit(k) + ' = ' + dit(d) + '. ') + (e.haut ? mieux ? 'C’est mieux que la fois d’avant.' : 'La fois d’avant, c’était mieux : ça arrive aux champions aussi.' : mieux ? 'Un temps plus court : c’est plus rapide !' : 'Un temps plus long : c’est un peu moins rapide. Ça arrive aux champions aussi.'); q.querySelectorAll('.reponse').forEach(function (x) { x.disabled = x !== b; }); }
    else { rate = true; oups(); b.disabled = true; t = petit || reac ? 'Compare les deux nombres : ' + e.dit(g) + ' est plus grand que ' + e.dit(k) + '.' : 'Pars de ' + e.dit(k) + ' et avance jusqu’à ' + e.dit(g) + '. Combien as-tu ajouté ?'; }
    p.textContent = typo(t); dire(t);
  };
}
function echelle(e, v) {
  var l = e.grands.concat([['Mon record', v, '#3b914b', 1]]), f = e.id === 'course' ? function (x) { return 595 / x; } : null, max = Math.max.apply(null, l.map(function (x) { return x[1]; })); l.sort(function (a, b) { return e.haut ? b[1] - a[1] : a[1] - b[1]; });
  return l.map(function (x) { var p = f ? f(x[1]) : x[1] / max; return '<div class="barre' + (x[3] ? ' moi' : '') + '"><span>' + typo(x[0]) + '</span><div><i style="width:' + r1(p * 62) + '%;background:' + x[2] + '"></i><b>' + typo(f ? Math.round(p * 100) + ' m' : e.dit(x[1])) + '</b></div></div>'; }).join('') + (f ? '<p>' + typo('Si chacun garde la même vitesse. Sarah a couru 100 mètres en 5,95 s, Usain Bolt en 9,58 s, et toi en ' + e.dit(v) + '.') + '</p>' : '');
}
function courbe(e) {
  var l = essais[e.id].slice(-8), n = l.length, t = l.map(function (x) { return x[0]; }), m = meilleur(e, t), max = Math.max.apply(null, t), W = 600, L = W / Math.max(4, n); return '<svg class="courbe" viewBox="0 0 600 190" role="img" aria-label="Mes derniers essais"><path d="M0 150H600" stroke="#2e2a3b" stroke-width="3"/>' + l.map(function (x, i) { var h = Math.max(6, x[0] / max * 116), cx = L * (i + .5), b = Math.min(64, L - 14); return '<rect x="' + r1(cx - b / 2) + '" y="' + r1(150 - h) + '" width="' + b + '" height="' + r1(h) + '" rx="9" fill="' + (e.neutre ? x[2] === 'calme' ? '#8fc4ea' : '#ef8f80' : x[0] === m ? '#ffc93c' : '#8fc4ea') + '" stroke="#2e2a3b" stroke-width="3"/><text x="' + r1(cx) + '" y="' + r1(142 - h) + '">' + typo((e.bref || e.dit)(x[0])) + '</text><text x="' + r1(cx) + '" y="172">' + (e.neutre ? x[2] === 'calme' ? 'calme' : 'bougé' : (+x[1].slice(8)) + '/' + (+x[1].slice(5, 7))) + '</text>'; }).join('') + '</svg><p>' + typo(e.neutre ? 'En bleu, au calme. En rouge, après avoir bougé.' : 'En jaune, le meilleur' + (e.haut ? ' : le plus grand.' : ' : le temps le plus court.')) + '</p>';
}

/* ───── les gestes ───── */
document.addEventListener('pointerdown', function (ev) {
  if (!S || !E) return; var b = ev.target.closest('button'), dans = ev.target.closest('#scene');
  if (b && b.dataset.pied) { ev.preventDefault(); return foule(b.dataset.pied); }
  if (E.id === 'course' && dans) { var q = dans.getBoundingClientRect(); return foule(ev.clientX < q.left + q.width / 2 ? 'g' : 'd'); }
  if (E.id === 'reaction' && (dans || b && b.dataset.a === 'touche')) { ev.preventDefault(); return touche(performance.now()); }
  if (E.id === 'longueur' && (dans && S.etat !== 'pret' || b && (b.dataset.a === 'saute' && S.etat === 'court' || b.dataset.a === 'jambes'))) { ev.preventDefault(); geste(); }
});
function geste() {
  if (S.etat === 'court') { if (S.x < -4.5) return consigne('Attends un peu : la planche est encore loin !', 'non', true); return envol(); }
  if (S.etat === 'vol' && !S.jambes) { var p = S.tv / .95; S.jambes = Math.max(.08, .5 - Math.abs(p - .5) * 1); notes([784]); bas(''); }
}
document.addEventListener('keydown', function (ev) { if (!S || !E || ev.repeat) return; if (E.id === 'course' && (ev.key === 'ArrowLeft' || ev.key === 'ArrowRight')) { ev.preventDefault(); foule(ev.key === 'ArrowLeft' ? 'g' : 'd'); } });
document.addEventListener('click', function (ev) {
  var b = ev.target.closest('button, a'); if (!b) return; var a = b.dataset.a;
  if (b.id === 'retour') { if (E) { ev.preventDefault(); clic(); choix(); } return; }
  if (b.id === 'son') { muet = !muet; garder(); majSon(); if (muet && window.speechSynthesis) speechSynthesis.cancel(); else clic(); return; }
  if (b.id === 'autre') { clic(); return consigne(AUTREMENT[E.id]); }
  if (b.id === 'dis') return dire(dernier);
  if (b.dataset.e) { clic(); return ouvrir(b.dataset.e); }
  if (a === 'encore') { clic(); return ouvrir(E.id); } if (a === 'carnet') { clic(); return choix(); }
  if (a === 'vu') { var jo = JR.actif(), ep = E, va = valeurs(ep).slice(-1)[0]; clic(); if (!Missions.essayer(jo.id, 'sport/' + ep.id, ep.nom, 'J’ai mesuré : ' + ep.dit(va) + '.', 0)) { $('vu').innerHTML = '<p>' + typo('Il y a déjà beaucoup de choses à montrer. Va d’abord voir un grand.') + '</p>'; } else $('vu').innerHTML = vu(ep); return dire($('vu').querySelector('p').textContent); }
  if (a === 'efface') { clic(); essais[E.id].pop(); garder(); return choix(); }
  if (!S) return;
  if (b.dataset.pied && ev.detail === 0) return foule(b.dataset.pied);                         // au clavier
  if (a === 'touche' && ev.detail === 0) return touche(performance.now());
  if (a === 'saute') { if (S.etat === 'pret') { S.etat = 'court'; clic(); b.textContent = typo('Saute !'); consigne('Il court… Touche sur la planche !', '', true); boucle(function (d) { return S.etat === 'court' ? courtSaut(d) : false; }); } else if (ev.detail === 0) geste(); return; }
  if (a === 'jambes' && ev.detail === 0) return geste();
  if (a === 'encoreSaut') { clic(); return ouvrir('longueur'); } if (a === 'voirSaut') return fini(S.cm);
  if (b.dataset.angle) { S.angle = +b.dataset.angle; return lancer(); } if (b.dataset.anglePlus) { S.angle = Math.max(5, Math.min(85, S.angle + +b.dataset.anglePlus)); notes([300 + S.angle * 6], 'sine', .06); mesure(S.angle + '°'); return dessineJavelot(); }
  if (a === 'lance') return lancer(); if (a === 'voirJavelot') return fini(Math.max.apply(null, S.lances.map(portee)));
  if (a === 'feu') { clic(); return attendVert(); } if (a === 'voirFeu') return fini(S.v);
  if (b.dataset.cran) { var bas0 = E.id === 'coeur' ? 8 : E.bornes[0], haut0 = E.id === 'coeur' ? 60 : E.bornes[1]; S.v = Math.max(bas0, Math.min(haut0, S.v + +b.dataset.cran)); notes([300 + 400 * S.v / haut0], 'sine', .06); return dessineNombre(); }  if (a === 'calme' || a === 'bouge') { clic(); quand = a; return duree(a === 'calme' ? 'Assieds-toi, souffle doucement. Prêt ? Compte les coups pendant quinze secondes.' : 'Vite, avant qu’il se calme ! Compte les coups pendant quinze secondes.'); } if (a === 'note') return fini(E.id === 'coeur' ? S.v * 4 : S.v);
  if (a === 'go') return go(); if (a === 'stop') return stop(); if (a === 'noteChrono') return fini(S.t * 10); if (a === 'refaire') { clic(); return ouvrir(E.id); }
});
function majSon() { $('son').setAttribute('aria-pressed', String(muet)); $('son').setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son'); }
api.etat = function () { return S; }; api.essais = essais; window.Records = api;
document.querySelector('#choix .chef').innerHTML = D.svg(D.tete('grenouille', 'joie')); majSon();
if (location.hash === '#en-vrai') { var stade = $('stade'), rang = stade.previousElementSibling; $('choix').appendChild(rang); $('choix').appendChild(stade); }      // venu de l'île du sport : les défis en vrai d'abord
choix();
})();
