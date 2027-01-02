// Le labo des petits savants : le jeu. Les dessins sont dans dessin.js, les simulations dans sims-*.js, les expériences dans donnees.js.
(function () {
'use strict';
var D = window.D, S = window.S, L = window.Labo, EXP = window.EXPERIENCES;
var $ = function (s) { return document.querySelector(s); };
var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
L.calme = CALME.matches;
(CALME.addEventListener ? CALME.addEventListener.bind(CALME, 'change') : CALME.addListener.bind(CALME))(function () { L.calme = CALME.matches; });

/* ───────────── ce qui est gardé dans le navigateur (rien ne sort de l'appareil) ───────────── */
var CLE = 'labo-matiere', mem = { son: true, faits: { 4: {}, 7: {}, 9: {} } };
try {
  var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
  if (lu && typeof lu === 'object') { if (lu.son === false) mem.son = false; [4, 7, 9].forEach(function (a) { if (lu.faits && lu.faits[a] && typeof lu.faits[a] === 'object') EXP[a].forEach(function (e) { if (lu.faits[a][e.id]) mem.faits[a][e.id] = 1; }); }); }
} catch (e) { /* navigation privée : on joue sans mémoire */ }
function noter() { try { localStorage.setItem(CLE, JSON.stringify(mem)); } catch (e) { /* tant pis */ } }

/* ───────────── sons (Web Audio) et voix ───────────── */
var ac = null, voix = null, sansVoixFr = false, bruit = null, dernierSon = {};
function audio() {
  if (!mem.son) return null;
  try { if (!ac) ac = new (window.AudioContext || window.webkitAudioContext)(); if (ac.state === 'suspended') ac.resume(); } catch (e) { ac = null; }
  return ac;
}
function note(f, quand, duree, type, vol, glisse) {
  var a = audio(); if (!a) return;
  var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + (quand || 0);
  o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (glisse) o.frequency.exponentialRampToValueAtTime(glisse, t + duree);
  g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.2, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
  o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
}
function souffle(duree, f, q, vol, glisse) { // un bruit filtré : plouf, sable, air
  var a = audio(); if (!a) return;
  if (!bruit) { bruit = a.createBuffer(1, a.sampleRate, a.sampleRate); var d = bruit.getChannelData(0); for (var i = 0; i < d.length; i++) d[i] = Math.random() * 2 - 1; }
  var s = a.createBufferSource(), fl = a.createBiquadFilter(), g = a.createGain(), t = a.currentTime;
  s.buffer = bruit; fl.type = 'bandpass'; fl.frequency.setValueAtTime(f, t); if (glisse) fl.frequency.exponentialRampToValueAtTime(glisse, t + duree); fl.Q.value = q;
  g.gain.setValueAtTime(vol, t); g.gain.exponentialRampToValueAtTime(0.0001, t + duree); s.connect(fl); fl.connect(g); g.connect(a.destination); s.start(t, Math.random() * 0.5, duree + 0.05);
}
var SONS = {
  clic: function () { note(520, 0, 0.07, 'triangle', 0.1); },
  plouf: function () { souffle(0.45, 900, 0.8, 0.5, 220); note(180, 0, 0.25, 'sine', 0.22, 70); },
  toc: function () { note(150, 0, 0.09, 'sine', 0.3, 80); },
  clac: function () { note(1500, 0, 0.05, 'square', 0.1); note(240, 0, 0.1, 'sine', 0.3, 110); },
  ding: function () { note(1047, 0, 0.5, 'sine', 0.16); note(1568, 0.08, 0.5, 'sine', 0.1); },
  glou: function () { for (var i = 0; i < 6; i++) note(260 + Math.random() * 260, i * 0.11, 0.12, 'sine', 0.1, 180 + Math.random() * 200); },
  goutte: function () { note(900 + Math.random() * 500, 0, 0.12, 'sine', 0.12, 380); },
  bulle: function () { note(300 + Math.random() * 300, 0, 0.09, 'sine', 0.08, 700); },
  tinte: function () { note(1900 + Math.random() * 500, 0, 0.12, 'sine', 0.06); },
  pouic: function () { note(300, 0, 0.14, 'sine', 0.16, 620); },
  pfff: function () { souffle(0.2, 2400, 1.5, 0.12, 1200); },
  sable: function () { souffle(0.12, 3800, 2, 0.07); },
  oups: function () { note(392, 0, 0.16, 'triangle', 0.12); note(330, 0.14, 0.24, 'triangle', 0.12); },
  monte: function () { note(500 + Math.random() * 300, 0, 0.08, 'sine', 0.06, 900); },
  descend: function () { note(700 - Math.random() * 300, 0, 0.08, 'sine', 0.06, 300); },
  bravo: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.09, 0.3, 'triangle', 0.16); }); },
  fanfare: function () { [523, 523, 659, 784, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.14, 0.3, 'triangle', 0.17); }); note(2093, 1, 0.5, 'sine', 0.06); }
};
L.son = function (n) { var t = performance.now(); if (!SONS[n] || t - (dernierSon[n] || 0) < 70) return; dernierSon[n] = t; SONS[n](); };
function choisirVoix() {
  if (!window.speechSynthesis) return;
  var l = window.Langues && Langues.active ? Langues.langue : 'fr', v = speechSynthesis.getVoices().filter(function (x) { return x.lang.slice(0, 2).toLowerCase() === l; });      // la voix de la langue choisie : langues.js traduit ce qu'on dit
  voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
  sansVoixFr = !voix && speechSynthesis.getVoices().length > 0; // des voix, mais aucune en français : mieux vaut se taire que lire avec un accent étranger
}
function dire(txt) {
  if (!mem.son || !window.speechSynthesis || sansVoixFr) return;
  try {
    speechSynthesis.cancel(); if (!voix) choisirVoix();
    txt = String(txt).replace(/<[^>]+>/g, ''); var lu = txt.replace(/ ?\(°C\)/g, '').replace(/°C/g, 'degrés').replace(/−/g, 'moins '), u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(txt, lu) : lu); // Langues.dit : l'autre langue retrouve la phrase écrite
    u.lang = 'fr-FR'; u.rate = 0.92; u.pitch = 1.08; if (voix) u.voice = voix;
    speechSynthesis.speak(u);
  } catch (e) { /* pas de voix : les images et le texte suffisent */ }
}
function taire() { if (window.speechSynthesis) try { speechSynthesis.cancel(); } catch (e) { /* rien */ } }

/* ───────────── Pipo, la petite fiole qui explique ───────────── */
function pipo() {
  return '<svg viewBox="0 0 120 150" aria-hidden="true"><g stroke="#2b2140" stroke-width="5" stroke-linejoin="round" stroke-linecap="round">' +
    '<path d="M44 12h32M48 12v34C22 58 8 82 12 106c4 24 24 36 48 36s44-12 48-36c4-24-10-48-36-60V12" fill="#fffaf0"/>' +
    '<path class="jus" d="M16 92c10-8 20 6 30-1s20-9 30-2 20 4 28-3c2 6 4 12 4 20-4 24-24 36-48 36s-44-12-48-36c0-5 1-10 4-14z" fill="#42c6a5"/>' +
    '<path d="M48 12v34C22 58 8 82 12 106c4 24 24 36 48 36s44-12 48-36c4-24-10-48-36-60V12" fill="none"/>' +
    '<circle cx="44" cy="84" r="11" fill="#fff"/><circle cx="78" cy="84" r="11" fill="#fff"/><path d="M55 84h12M33 82l-12-6M89 82l12-6" fill="none" stroke-width="4"/></g>' +
    '<g class="yeux" fill="#2b2140"><circle cx="46" cy="85" r="4.5"/><circle cx="80" cy="85" r="4.5"/></g>' +
    '<path d="M50 108q10 10 20 0" fill="none" stroke="#2b2140" stroke-width="5" stroke-linecap="round"/>' +
    '<circle cx="34" cy="26" r="5" fill="#42c6a5" stroke="#2b2140" stroke-width="3.5"/><circle cx="94" cy="14" r="7" fill="#ffc93c" stroke="#2b2140" stroke-width="3.5"/></svg>';
}

/* ───────────── les écrans ───────────── */
var age = 4, exps = window.MARCHES_MATIERE[0], iExp = 0, exp = null, essais = [], dernierTirage = {}, iE = 0, es = null, sim = null, simNom = '', phase = '', prevu = null, minuteries = [], texteBulle = '';
var gele = 0; // juste après un changement d'écran ou d'étape, on ignore les touchers : le deuxième coup d'un double toucher ne choisit rien
function geler(ms) { // garde anti double-toucher ; sur un appareil lent, elle tient encore 250 ms après l'affichage du nouvel écran
  gele = performance.now() + (ms || 380);
  requestAnimationFrame(function () { requestAnimationFrame(function () { gele = Math.max(gele, performance.now() + 250); }); });
}
function pret() { return performance.now() >= gele; }
function melanger(t) { for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
function apres(ms, fn) { var id = setTimeout(function () { minuteries.splice(minuteries.indexOf(id), 1); fn(); }, ms); minuteries.push(id); }
function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; taire(); desarmerAide(); $('#bravo').hidden = true; $('#carnet').hidden = true; finFete(); }
function montrer(ecran) {
  document.body.dataset.ecran = ecran;
  ['accueil', 'menu', 'jeu'].forEach(function (k) { $('#' + k).hidden = k !== ecran; });
  $('#maison').hidden = ecran === 'accueil'; $('#progres').hidden = ecran !== 'jeu'; $('#redire').hidden = ecran !== 'jeu' && !(ecran === 'menu' && aVoix()); $('#carnetB').hidden = ecran === 'accueil';
  if (ecran !== 'jeu') { sim = null; simNom = ''; phase = ''; doigt = null; tenu = false; }
}
/* ───────────── six étapes, une par année d'école (annees.js) ; l'enfant arrive à la sienne, et toutes restent ouvertes ───────────── */
var MARCHES = window.MARCHES_MATIERE, JR = window.Joueurs, marche = 0, fautes = 0;
function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (x) { return null; } }
function choisirMarche(porte) { // la première étape : le niveau du joueur ; sans joueur, la porte touchée
  if (!joueur()) return porte === 4 ? 0 : 2; var c = JR.difficulte();
  return c < 5 || c < 6 && !toutFait(0) ? 0 : c < 7 ? 1 : c < 8 ? 2 : c < 9 ? 3 : c < 10.5 ? 4 : 5;
}
function toutFait(m) { return MARCHES[m].every(fait); }
function aVoix() { return marche < 3; } // jusqu'à la deuxième année, tout est lu à voix haute
function nomMarche(m) { return m ? 'Étape ' + m : 'Étape étoile, pour la maternelle'; }
function majMarches() {
  $('#marches').innerHTML = MARCHES.map(function (l, m) { var ici = m === marche; return '<button type="button" class="marche' + (toutFait(m) ? ' faite' : '') + (ici ? ' ici' : '') + '" data-m="' + m + '" aria-pressed="' + ici + '" aria-label="' + nomMarche(m) + '">' + (m || '★') + '</button>'; }).join('');
}
function entrer(m) { marche = m; age = m < 2 ? 4 : 7; exps = MARCHES[m]; document.body.dataset.age = age; allerMenu(); }
function fait(e) { return !!mem.faits[e.serie][e.id]; }
function nbFaits() { return exps.filter(fait).length; }
function ouverte() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer

function icone(k, t) { // un petit canvas avec le pictogramme k
  var c = document.createElement('canvas'), r = Math.min(2, window.devicePixelRatio || 1), px = Math.round(t * r), cle = k + '@' + px, m = modeles[cle]; c.width = c.height = px; c.style.width = c.style.height = t + 'px'; c.setAttribute('aria-hidden', 'true');
  if (!m) { m = modeles[cle] = document.createElement('canvas'); m.width = m.height = px; var g = m.getContext('2d'); g.scale(r, r); g.translate(t / 2, t / 2); D.icone(g, k, t); }
  c.getContext('2d').drawImage(m, 0, 0); return c;
}
var modeles = {};
function allerMenu() {
  toutArreter(); montrer('menu'); geler();
  $('#menuTitre').textContent = age === 4 ? 'Choisis une expérience' : 'Tes expériences';
  $('#compte').textContent = nbFaits() + ' / ' + exps.length; majMarches();
  var ul = $('#liste'), grand = window.innerWidth >= 960 && window.innerHeight >= 660 && window.innerWidth > window.innerHeight; ul.innerHTML = ''; ul.dataset.n = exps.length;
  var prochaine = -1; exps.forEach(function (e, i) { if (prochaine < 0 && !fait(e)) prochaine = i; });
  exps.forEach(function (e, i) {
    var li = document.createElement('li'), b = document.createElement('button'), ok = ouverte(i);
    b.type = 'button'; b.className = 'exp' + (fait(e) ? ' fait' : '') + (ok ? '' : ' verrou') + (i === prochaine ? ' ici' : ''); b.dataset.i = i; b.disabled = !ok;
    b.setAttribute('aria-label', 'Expérience ' + (i + 1) + '\u00a0: ' + e.titre + (fait(e) ? ' (réussie)' : ok ? '' : ' (pas encore ouverte)'));
    var n = document.createElement('i'); n.textContent = i + 1; b.appendChild(n); b.appendChild(icone(e.icone, grand ? (window.innerHeight >= 760 ? 180 : 140) : Math.min(window.innerWidth, window.innerHeight) >= 700 ? 120 : window.innerWidth > 900 && window.innerHeight > 620 ? 104 : 76));
    var s = document.createElement('span'); s.textContent = e.titre; b.appendChild(s);
    if (fait(e)) b.insertAdjacentHTML('beforeend', '<svg class="tampon" viewBox="0 0 40 40" aria-hidden="true"><circle cx="20" cy="20" r="17"/><path d="M11 21l6 6 12-13"/></svg>');
    else if (!ok) b.insertAdjacentHTML('beforeend', '<svg class="cadenas" viewBox="0 0 40 40" aria-hidden="true"><path d="M13 19v-5a7 7 0 0 1 14 0v5"/><rect x="9" y="19" width="22" height="16" rx="4"/></svg>');
    li.appendChild(b); ul.appendChild(li);
  });
  if (aVoix()) { texteBulle = prochaine < 0 ? 'Tu as tout essayé ! Choisis une expérience pour recommencer.' : 'Touche l’expérience entourée de jaune.'; dire(texteBulle); }
}
function ouvrirCarnet() {
  var ul = $('#pages'); ul.innerHTML = ''; $('#carnetAge').textContent = 'Carnet de laboratoire · ' + nbFaits() + ' / ' + exps.length;
  exps.forEach(function (e, i) {
    var li = document.createElement('li'); li.className = fait(e) ? 'ecrite' : 'vide'; li.appendChild(icone(fait(e) ? e.icone : 'x', 64));
    var d = document.createElement('div'); d.innerHTML = '<b></b><p></p>'; d.firstChild.textContent = (i + 1) + '. ' + e.titre; d.lastChild.textContent = fait(e) ? e.carnet : 'Page blanche\u00a0: fais l’expérience pour la remplir.';
    li.appendChild(d); ul.appendChild(li);
  });
  $('#carnet').hidden = false; ul.scrollTop = 0; $('#fermer').focus({ preventScroll: true }); geler();
  if (aVoix()) direVoile((nbFaits() ? 'Voici ton carnet. Tu as réussi ' + nbFaits() + (nbFaits() > 1 ? ' expériences.' : ' expérience.') : 'Ton carnet est encore vide. Fais une expérience pour le remplir.') + ' Pour fermer, touche le bouton vert.');
}
var ditVoile = '';                                     // ce que disent le carnet et la fête : le bouton « réécouter » le redit
function direVoile(t) { ditVoile = t; dire(t); }

/* ───────────── la scène : un canvas de 1000 × 600, mis à l'échelle ───────────── */
var toile = $('#toile'), g = toile.getContext('2d'), ech = 1, boucle = false, avant = 0, doigt = null, tenu = false, aide = null, aideId = 0, parle = $('#parle'), scene = $('#scene'), fond = null, fondCle = '', ici = [0, 0];
function tailler() {
  if ($('#jeu').hidden) return;
  var W = window.innerWidth, Hh = window.innerHeight, j = $('#jeu').getBoundingClientRect(), portrait = W < 700 || W < Hh * 0.95, w, h, pan = $('#panneau'), R = D.H / D.W;
  // tablette en largeur : la paillasse est limitée par la largeur, il reste de la hauteur ; la bulle de Pipo passe alors au-dessus d'elle,
  // en grand, et le panneau de droite ne garde que les choix (sinon : bulle étroite, et un grand vide sous les choix)
  var HB = age === 4 ? 124 : 112, enHaut = !portrait && Hh > 560 && Math.min(j.width - Math.max(236, Math.min(280, W * 0.22)) - 12, (j.height - HB - 10) / R) >= Math.min(j.width - Math.max(250, Math.min(310, W * 0.25)) - 12, j.height / R) * 0.97;
  document.body.classList.toggle('portrait', portrait); document.body.classList.toggle('bulleHaut', enHaut);
  if (enHaut !== (parle.parentNode === scene)) { if (enHaut) scene.insertBefore(parle, toile); else pan.insertBefore(parle, $('#choix')); }
  if (portrait) { w = j.width; h = Math.min(w * R, j.height * 0.52); } else { w = j.width - pan.getBoundingClientRect().width - 12; h = j.height - (enHaut ? HB + 10 : 0); }
  w = Math.max(120, Math.min(w, h / R) - 8); h = w * R; parle.style.width = enHaut ? Math.floor(w) + 'px' : ''; parle.style.height = enHaut ? HB + 'px' : '';
  var r = Math.min(2, window.devicePixelRatio || 1);
  toile.style.width = Math.floor(w) + 'px'; toile.style.height = Math.floor(h) + 'px';
  var cw = Math.round(w * r), chh = Math.round(h * r); if (toile.width !== cw || toile.height !== chh) { toile.width = cw; toile.height = chh; }
  ech = cw / D.W; cale(); reveille();
}
// le texte de la bulle rapetisse un peu plutôt que de déborder ou de faire défiler le panneau
function cale() {
  var b = $('#bulle'), pan = $('#panneau'), haut = parle.parentNode === scene, t, n = 0; var ch = $('#choix'); b.style.fontSize = ''; ch.classList.remove('serre'); if ($('#jeu').hidden) return;
  if (!haut && pan.scrollHeight > pan.clientHeight + 1) ch.classList.add('serre'); // trop de choix pour la hauteur : image à côté du mot
  t = parseFloat(getComputedStyle(b).fontSize) || 16; var mini = window.innerHeight < 520 ? 11 : Math.max(12, t * 0.72);
  while ((haut ? b.offsetHeight > parle.clientHeight : pan.scrollHeight > pan.clientHeight + 1) && t > mini && n++ < 20) { t -= 1; b.style.fontSize = t + 'px'; }
}
function decal() { return sim && sim.decor === 'dessus' ? 30 : 0; } // les scènes vues du dessus sont centrées dans la hauteur
function versScene(e) { var r = toile.getBoundingClientRect(); return [(e.clientX - r.left) / r.width * D.W, (e.clientY - r.top) / r.height * D.H - decal()]; }
function reveille() { if (!boucle && sim) { boucle = true; avant = performance.now(); requestAnimationFrame(tour); } }
function tour(t) { // si une image échoue, la boucle n'est pas perdue : le prochain geste la relance
  var ok = false; try { image(t); ok = true; } finally { if (!ok) boucle = false; }
}
function image(t) {
  if (!sim) { boucle = false; return; }
  var dt = Math.min(0.034, Math.max(0.001, (t - avant) / 1000)); avant = t;
  var actif = sim.maj(dt) || tenu;
  var cle = sim.decor + '/' + toile.width + '/' + toile.height; // le décor ne change pas : dessiné une fois, recopié à chaque image
  if (cle !== fondCle) { fond = fond || document.createElement('canvas'); fond.width = toile.width; fond.height = toile.height; var gf = fond.getContext('2d'); gf.setTransform(ech, 0, 0, ech, 0, 0); D.decor(gf, sim.decor); fondCle = cle; }
  g.setTransform(1, 0, 0, 1, 0, 0); g.drawImage(fond, 0, 0); g.setTransform(ech, 0, 0, ech, 0, 0); g.translate(0, decal()); sim.dessine(g);
  if (aide) { actif = true; dessineAide(dt); }
  if (phase === 'prevoir') { g.fillStyle = 'rgba(255,250,240,.28)'; g.fillRect(0, -40, D.W, D.H + 40); }
  if (phase === 'essayer' && sim.fini) { phase = 'attente'; desarmerAide(); apres(650, expliquer); }
  if (actif) requestAnimationFrame(tour); else boucle = false;
}

// la main qui montre le geste, quand l'enfant ne sait pas quoi faire
function points(st) { return st.chemin || (st.tap ? [st.tap, st.tap] : [st.de, st.a]); }
function armerAide(ms) { desarmerAide(); aideId = setTimeout(function () { aideId = 0; if (phase !== 'essayer' || !sim || sim.fini || tenu) return; var st = sim.geste()[0]; if (!st) { armerAide(3000); return; }
  if (st.bouton !== undefined) { var b = $('#actions').children[st.bouton]; if (b) { b.classList.add('appel'); setTimeout(function () { b.classList.remove('appel'); }, 2400); } armerAide(6000); return; }
  var p = points(st), lg = [0]; for (var i = 1; i < p.length; i++) lg.push(lg[i - 1] + Math.hypot(p[i][0] - p[i - 1][0], p[i][1] - p[i - 1][1]));
  aide = { p: p, lg: lg, t: 0, tap: !!st.tap, duree: Math.max(1.5, Math.min(4, lg[lg.length - 1] / 420)), tours: 0 }; reveille(); }, ms === undefined ? (age === 4 ? 2600 : 5000) : ms); }
function desarmerAide() { clearTimeout(aideId); aideId = 0; aide = null; }
function dessineAide(dt) {
  var a = aide, tot = a.lg[a.lg.length - 1], u, x, y, i;
  a.t += dt / a.duree; if (a.t >= 1.25) { a.t = 0; a.tours++; if (a.tours >= 2) { aide = null; armerAide(5500); return; } }
  u = Math.min(1, a.t) * tot; if (L.calme) u = tot;
  for (i = 1; i < a.lg.length - 1 && a.lg[i] < u; i++) { /* on avance */ }
  var f = a.lg[i] > a.lg[i - 1] ? (u - a.lg[i - 1]) / (a.lg[i] - a.lg[i - 1]) : 0; x = a.p[i - 1][0] + (a.p[i][0] - a.p[i - 1][0]) * f; y = a.p[i - 1][1] + (a.p[i][1] - a.p[i - 1][1]) * f;
  g.save(); g.setLineDash([12, 12]); D.trait(g, 6, 'rgba(255,107,94,.8)'); g.beginPath(); g.moveTo(a.p[0][0], a.p[0][1]); for (var k = 1; k < i; k++) g.lineTo(a.p[k][0], a.p[k][1]); g.lineTo(x, y); g.stroke(); g.restore();
  var appui = a.tap ? 0.8 + 0.2 * Math.cos(a.t * 12) : 1;
  g.save(); g.translate(x, y); g.scale(appui, appui); if (a.tap) { D.rond(g, 0, 0, 44); D.trait(g, 5, 'rgba(255,107,94,.7)'); g.stroke(); }
  g.rotate(-0.35); D.rr(g, -13, -6, 26, 62, 13); D.pf(g, '#fffaf0'); D.rr(g, -28, 26, 62, 52, 20); D.pf(g, '#fffaf0'); g.fillStyle = '#fffaf0'; g.fillRect(-10, 24, 20, 12); g.restore();
}

toile.addEventListener('pointerdown', function (e) {
  if (!sim || doigt !== null) return; audio();
  if (phase === 'prevoir') { var c = $('#choix'); c.classList.remove('secoue'); void c.offsetWidth; c.classList.add('secoue'); return; }
  if (phase !== 'essayer' && phase !== 'expliquer' && phase !== 'attente') return;
  var p = versScene(e); desarmerAide(); ici = p;
  if (sim.bas(p[0], p[1])) { doigt = e.pointerId; tenu = true; try { toile.setPointerCapture(e.pointerId); } catch (x) { /* rien */ } reveille(); e.preventDefault(); }
  else if (phase === 'essayer') armerAide(1200);
});
toile.addEventListener('pointermove', function (e) { if (e.pointerId !== doigt || !sim) return; var p = ici = versScene(e); sim.bouge(p[0], p[1]); reveille(); e.preventDefault(); });
// le doigt se lève (ou le système nous le reprend : annule = vrai, et alors ce n'est jamais compté comme un « toucher »)
function lache(e, annule) {
  if (e.pointerId !== doigt) return; doigt = null; tenu = false;
  if (sim) { var p = annule ? ici : versScene(e); sim.haut(p[0], p[1], !!annule); reveille(); if (phase === 'essayer') armerAide(); }
}
toile.addEventListener('pointerup', function (e) { lache(e, false); });
toile.addEventListener('pointercancel', function (e) { lache(e, true); });
toile.addEventListener('lostpointercapture', function (e) { lache(e, true); });
toile.addEventListener('contextmenu', function (e) { e.preventDefault(); });
window.addEventListener('blur', function () { if (doigt !== null) lache({ pointerId: doigt }, true); });

/* ───────────── le déroulé d'une expérience : je prévois, j'essaie, je conclus ───────────── */
function bulle(txt, voixAussi) { texteBulle = txt; var b = $('#bulle'); b.textContent = txt.replace(/ ([:;!?»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); cale(); b.classList.remove('neuf'); void b.offsetWidth; b.classList.add('neuf'); if (voixAussi) dire(txt); }
L.dit = function (txt) { bulle(txt, aVoix()); };
function etape(n) { var c = $('#etapes').children; for (var i = 0; i < c.length; i++) { c[i].classList.toggle('ici', i === n); c[i].classList.toggle('vu', i < n); } }
function majProgres() {
  var ol = $('#progres'); ol.innerHTML = ''; var n = essais.length + (exp.conclusion ? 1 : 0);
  for (var i = 0; i < n; i++) { var li = document.createElement('li'); if (i < iE || phase === 'fin') li.className = 'fait'; else if (i === iE) li.className = 'ici'; if (i >= essais.length) li.classList.add('etoile'); ol.appendChild(li); }
  ol.setAttribute('aria-label', 'Essai ' + Math.min(n, iE + 1) + ' sur ' + n);
}
function vider(el) { el.innerHTML = ''; el.hidden = true; }
// les essais de cette partie : ordre tiré au sort quand il est libre, variantes, cachette de l'aimant… et jamais deux fois de suite le même tirage
function tirer(e) {
  var n = e.libre === 1 ? e.essais.length : e.libre || 0, cle = e.serie + e.id, l, sig, k = 0, c1 = Math.random() < 0.5 ? 0 : 2, c2 = (c1 + 1 + Math.floor(Math.random() * 2)) % 3, nb = 0;
  do {
    l = e.essais.map(function (x) { return x.ou ? x.ou[Math.floor(Math.random() * x.ou.length)] : x; }); l = melanger(l.slice(0, n)).concat(l.slice(n));
    sig = l.map(function (x) { return JSON.stringify(x.o); }).join('|') + c1 + c2;
  } while (sig === dernierTirage[cle] && ++k < 12);
  dernierTirage[cle] = sig;
  // la première cachette n'est jamais la boîte du milieu : la boussole part juste en dessous, et son aiguille n'y serait pas déviée
  return l.map(function (x) { if (!x.o || x.o.cache !== 'hasard') return x; var y = Object.create(x); y.o = { mode: x.o.mode, cache: nb++ ? c2 : c1 }; return y; });
}
function ouvrir(i) {
  toutArreter(); iExp = i; exp = exps[i]; essais = tirer(exp); iE = 0; fautes = 0; sim = null; simNom = ''; montrer('jeu');
  $('#titreExp').textContent = exp.titre; $('#etapes').hidden = age === 4; $('#etapes').lastElementChild.hidden = !exp.conclusion;
  tailler(); lancerEssai();
}
function lancerEssai() {
  es = essais[iE]; var nom = es.sim || exp.sim; doigt = null; tenu = false; geler();
  if (nom !== simNom) { sim = S[nom](); simNom = nom; }
  sim.essai(es.o); prevu = null; vider($('#choix')); vider($('#actions')); $('#suite').hidden = true; $('#panneau').dataset.humeur = '';
  if (es.choix) {
    phase = 'prevoir'; etape(0); bulle(es.q, aVoix());
    var c = $('#choix'); c.hidden = false; c.className = es.choix.length > 2 ? 'trois' : '';
    es.choix.forEach(function (ch) {
      var b = document.createElement('button'); b.type = 'button'; b.className = 'choix' + (ch[2] ? '' : ' mots'); b.dataset.r = ch[0];
      if (ch[2]) b.appendChild(icone(ch[2], tailleImage())); var s = document.createElement('span'); s.textContent = ch[1]; b.appendChild(s); c.appendChild(b);
    });
  } else { phase = 'essayer'; etape(1); bulle(es.q + ' ' + es.faire, aVoix()); boutonsSim(); armerAide(); }
  majProgres(); cale(); reveille();
}
function tailleImage() { var c = document.body.classList, grand = c.contains('portrait') && window.innerWidth >= 600; return age === 4 ? (grand ? 136 : c.contains('bulleHaut') ? 104 : 92) : (grand ? 84 : c.contains('bulleHaut') ? 70 : 60); }
function boutonsSim() {
  var a = $('#actions'); vider(a); if (!sim.boutons.length) return; a.hidden = false;
  sim.boutons.forEach(function (bt) { var b = document.createElement('button'); b.type = 'button'; b.textContent = bt.mot; b.addEventListener('click', function () { if (!pret()) return; bt.fn(); reveille(); desarmerAide(); armerAide(); }); a.appendChild(b); });
}
function prevoir(r) {
  if (phase !== 'prevoir') return; prevu = r; phase = 'essayer'; etape(1); L.son('clic');
  [].forEach.call($('#choix').children, function (b) { b.disabled = true; b.classList.toggle('pris', b.dataset.r === r); });
  bulle((age === 4 ? '' : 'Vérifions ! ') + es.faire, aVoix()); boutonsSim(); cale(); reveille(); armerAide();
}
function expliquer() {
  if (phase !== 'attente') return; phase = 'expliquer';
  var juste = prevu === null ? null : prevu === sim.resultat;
  if (juste === false && exp.serie === 9) fautes++; // dans ces expériences, on peut calculer avant de répondre
  var debut = juste === null ? 'Bravo ! ' : juste ? (age === 4 ? 'Bien vu ! ' : 'Bien prévu ! ') : (age === 4 ? 'Surprise ! ' : 'Surprise ! C’est l’expérience qui décide. ');
  [].forEach.call($('#choix').children, function (b) { b.classList.toggle('vrai', b.dataset.r === sim.resultat); });
  $('#panneau').dataset.humeur = juste === false ? 'surprise' : 'joie'; L.son(juste === false ? 'ding' : 'bravo');
  bulle(debut + es.pourquoi, aVoix()); vider($('#actions'));
  iE++; majProgres(); iE--;
  var s = $('#suite'); s.hidden = false; s.setAttribute('aria-label', 'Continuer'); cale(); if (!tenu) s.focus({ preventScroll: true });
}
function suite() {
  if ((phase !== 'expliquer' && phase !== 'conclu') || !pret()) return; // un deuxième toucher trop rapide ne fait rien (et ne coupe pas la voix)
  $('#suite').hidden = true; taire(); L.son('clic');
  if (phase === 'expliquer') { iE++; if (iE < essais.length) lancerEssai(); else if (exp.conclusion) conclure(); else terminer(); }
  else terminer();
}
function conclure() {
  phase = 'conclure'; etape(2); majProgres(); vider($('#actions')); $('#panneau').dataset.humeur = ''; geler();
  var cc = exp.conclusion, c = $('#choix'); bulle('Je conclus. ' + cc.q, false); if (aVoix()) apres(0, function () { texteBulle = 'Je conclus. ' + cc.q + ' ' + [].map.call(c.children, function (b) { return cc.choix[+b.dataset.c][0]; }).join(' '); dire(texteBulle); }); c.innerHTML = ''; c.hidden = false; c.className = 'phrases';
  var ordre = melanger(cc.choix.map(function (x, i) { return i; })); // la bonne phrase n'est jamais deux parties de suite à la même place
  if (ordre.indexOf(0) === dernierTirage['c' + exp.id]) ordre.push(ordre.shift()); dernierTirage['c' + exp.id] = ordre.indexOf(0);
  ordre.forEach(function (i) { var b = document.createElement('button'); b.type = 'button'; b.className = 'choix mots'; b.dataset.c = i; var s = document.createElement('span'); s.textContent = cc.choix[i][0]; b.appendChild(s); c.appendChild(b); });
  cale();
}
function conclureAvec(b) {
  if (phase !== 'conclure') return; var ch = exp.conclusion.choix[+b.dataset.c];
  if (ch[1]) { phase = 'conclu'; b.classList.add('vrai'); [].forEach.call($('#choix').children, function (x) { x.disabled = true; }); $('#panneau').dataset.humeur = 'joie'; L.son('bravo'); bulle('Exactement ! ' + exp.carnet, aVoix()); iE++; majProgres(); $('#suite').hidden = false; cale(); $('#suite').focus({ preventScroll: true }); }
  else { fautes++; b.disabled = true; b.classList.add('ecarte'); $('#panneau').dataset.humeur = 'surprise'; L.son('ding'); bulle('Pas tout à fait. ' + ch[2] + ' Relis les autres phrases.', aVoix()); }
  geler(250);
}
function terminer() {
  phase = 'fin'; desarmerAide(); geler(650); var neuf = !fait(exp), adresse = '';
  if (neuf) { if (joueur()) JR.resultat(fautes < 2); mem.faits[exp.serie][exp.id] = 1; noter(); try { if (window.Paquet && window.Paquet.donner) adresse = window.Paquet.donner(exp.serie === 4 ? '4' : '7', 'matiere-' + exp.serie + '-' + exp.id) || ''; } catch (e) { adresse = ''; } }
  var tout = nbFaits() === exps.length, suivante = -1;
  for (var k = 1; k <= exps.length && suivante < 0; k++) { var j = (iExp + k) % exps.length; if (!fait(exps[j]) && ouverte(j)) suivante = j; }
  $('#bravoSur').textContent = tout ? 'Carnet complet\u00a0!' : 'Expérience réussie\u00a0!';
  $('#bravoTitre').textContent = tout ? 'Bravo, tu as tout essayé\u00a0!' : exp.titre;
  $('#bravoNote').textContent = exp.carnet; $('#bravoCompte').textContent = nbFaits() + ' / ' + exps.length + (nbFaits() > 1 ? ' pages remplies' : ' page remplie');
  var p = $('#paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
  var sv = $('#suivante'); sv.hidden = suivante < 0; sv.dataset.i = suivante;
  $('#bravo').hidden = false; (suivante < 0 ? $('#versMenu') : sv).focus({ preventScroll: true });
  L.son(tout ? 'fanfare' : 'bravo'); feter();
  if (aVoix()) direVoile((tout ? 'Bravo ! Ton carnet est complet ! ' : 'Bravo ! Une page de plus dans ton carnet. ') + exp.carnet + (suivante < 0 ? '' : ' Touche le bouton vert pour continuer.'));
}

/* ───────────── la fête : des bulles de toutes les couleurs ───────────── */
// des bulles en HTML, animées par transform et opacity seulement : c'est le compositeur qui travaille, pas le script
var feteId = 0;
function finFete() { clearTimeout(feteId); var c = $('#fete'); c.hidden = true; c.innerHTML = ''; }
function feter() {
  finFete(); if (L.calme) return; var c = $('#fete'), cs = ['#ffc93c', '#ff6b5e', '#42c6a5', '#3aa7e8', '#e85fb0'], h = '';
  for (var i = 0; i < 30; i++) h += '<i style="left:' + (2 + Math.random() * 94).toFixed(1) + '%;width:' + (14 + Math.random() * 30).toFixed(0) + 'px;background:' + cs[i % 5] + ';--d:' + (1.9 + Math.random() * 1.3).toFixed(2) + 's;--t:' + (Math.random() * 0.7).toFixed(2) + 's;--dx:' + (Math.random() * 90 - 45).toFixed(0) + 'px"></i>';
  c.innerHTML = h; c.hidden = false; feteId = setTimeout(finFete, 4200);
}

/* ───────────── l'image de l'accueil ───────────── */
function heros() {
  var c = $('#herosToile'), bo = c.parentNode.getBoundingClientRect(), r = Math.min(2, window.devicePixelRatio || 1), w = Math.max(160, Math.min(bo.width, bo.height / 0.6 || bo.width)), x = c.getContext('2d'), T = D.TABLE, i;
  c.style.width = Math.floor(w) + 'px'; c.style.height = Math.floor(w * 0.6) + 'px'; c.width = Math.round(w * r); c.height = Math.round(w * 0.6 * r);
  x.setTransform(c.width / D.W, 0, 0, c.width / D.W, 0, 0); D.decor(x, 'labo');
  var B = { x: 330, y: 190, w: 420, h: 330 }, su = 290;
  x.fillStyle = 'rgba(255,255,255,.35)'; x.fillRect(B.x, B.y, B.w, B.h); x.save(); D.interieur(x, B.x, B.y, B.w, B.h); x.clip();
  x.beginPath(); x.moveTo(B.x, su); for (i = 0; i <= 14; i++) x.lineTo(B.x + i * 30, su + Math.sin(i * 1.1) * 5); x.lineTo(B.x + B.w, 600); x.lineTo(B.x, 600); x.closePath(); x.fillStyle = '#a9e1f7'; x.fill();
  [['pomme', 440, su + 32, 0], ['caillou', 560, 474, 0], ['bouchon', 650, su - 26, 0.15], ['cle', 420, 490, 0]].forEach(function (o) { x.save(); x.translate(o[1], o[2]); x.rotate(o[3]); D.O[o[0]].d(x); x.restore(); });
  x.fillStyle = 'rgba(70,170,232,.3)'; x.fillRect(B.x, su + 4, B.w, 400); D.trait(x, 3, 'rgba(255,255,255,.9)'); [[520, 430, 7], [540, 380, 5], [512, 340, 8], [600, 410, 5]].forEach(function (b) { D.rond(x, b[0], b[1], b[2]); x.stroke(); });
  x.beginPath(); x.moveTo(B.x, su); for (i = 0; i <= 14; i++) x.lineTo(B.x + i * 30, su + Math.sin(i * 1.1) * 5); D.trait(x, 5, 'rgba(255,255,255,.95)'); x.stroke(); x.restore(); D.verre(x, B.x, B.y, B.w, B.h);
  x.save(); x.translate(170, 190); x.rotate(-0.2); D.aimantU(x, 1.05); x.restore(); x.save(); x.translate(186, 328); x.rotate(1.45); D.O.clou.d(x); x.restore(); x.save(); x.translate(120, 322); x.rotate(1.3); x.scale(0.8, 0.8); D.O.trombone.d(x); x.restore();
  x.save(); x.translate(160, T - 46); D.O.glacon.d(x); x.restore(); x.save(); x.translate(870, 330); x.scale(1.5, 1.2); D.thermo(x, 300, 0.72, '#ef4d4d'); x.restore();
}

/* ───────────── boutons, clavier, démarrage ───────────── */
function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', String(!mem.son)); b.setAttribute('aria-label', mem.son ? 'Couper le son' : 'Remettre le son'); }
function demarrer() {
  $('#pipoA').innerHTML = pipo(); $('#pipo').innerHTML = pipo(); $('#pipoB').innerHTML = pipo(); majSon(); heros();
  [].forEach.call(document.querySelectorAll('.age'), function (b) { b.addEventListener('click', function () { if (!pret()) return; audio(); L.son('clic'); entrer(choisirMarche(+b.dataset.age)); }); });
  $('#marches').addEventListener('click', function (e) { var b = e.target.closest('.marche'); if (!b || !pret()) return; audio(); L.son('clic'); entrer(+b.dataset.m); });
  $('#liste').addEventListener('click', function (e) { var b = e.target.closest('button.exp'); if (b && !b.disabled && pret()) { audio(); L.son('clic'); ouvrir(+b.dataset.i); } });
  $('#choix').addEventListener('click', function (e) { var b = e.target.closest('button.choix'); if (!b || b.disabled || !pret()) return; audio(); if (b.dataset.c !== undefined) conclureAvec(b); else prevoir(b.dataset.r); });
  $('#suite').addEventListener('click', suite);
  $('#maison').addEventListener('click', function () { if (!pret()) return; L.son('clic'); if (document.body.dataset.ecran === 'menu') { toutArreter(); montrer('accueil'); geler(); heros(); } else allerMenu(); });
  $('#redire').addEventListener('click', function () { if (!mem.son) { mem.son = true; noter(); majSon(); } dire(texteBulle); });
  [].forEach.call(document.querySelectorAll('.ecoute'), function (b) { b.innerHTML = $('#redire').innerHTML; b.addEventListener('click', function () { if (!mem.son) { mem.son = true; noter(); majSon(); } dire(ditVoile); }); });
  $('#son').addEventListener('click', function () { mem.son = !mem.son; noter(); majSon(); if (!mem.son) taire(); else L.son('clic'); });
  $('#carnetB').addEventListener('click', function () { if (!pret()) return; L.son('clic'); ouvrirCarnet(); });
  $('#fermer').addEventListener('click', function () { if (!pret()) return; $('#carnet').hidden = true; taire(); geler(); });
  $('#suivante').addEventListener('click', function () { if (!pret()) return; L.son('clic'); ouvrir(+this.dataset.i); });
  $('#versMenu').addEventListener('click', function () { if (!pret()) return; L.son('clic'); allerMenu(); });
  $('#versCarnet').addEventListener('click', function () { if (!pret()) return; L.son('clic'); allerMenu(); ouvrirCarnet(); });
  document.addEventListener('keydown', function (e) { if (e.key === 'Escape') { if (!$('#carnet').hidden) { $('#carnet').hidden = true; taire(); } } });
  var rz = 0; window.addEventListener('resize', function () { clearTimeout(rz); rz = setTimeout(function () { tailler(); if (!$('#accueil').hidden) heros(); }, 80); });
  window.addEventListener('pagehide', taire);
  document.addEventListener('visibilitychange', function () { if (document.hidden) taire(); else reveille(); });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(function () { modeles = {}; fondCle = ''; if (!$('#accueil').hidden) heros(); tailler(); reveille(); });
  // pour les essais automatiques : où en est le jeu, et où poser le doigt
  window.__labo = { pret: pret, etat: function () { return { phase: phase, age: age, marche: marche, exp: exp && exp.id, essai: iE, fini: !!(sim && sim.fini), resultat: sim && sim.resultat, boucle: boucle }; },
    geste: function () { return sim ? sim.geste() : []; }, ecran: function (p) { var r = toile.getBoundingClientRect(); return [r.left + p[0] / D.W * r.width, r.top + (p[1] + decal()) / D.H * r.height]; } };
}
demarrer();
})();
