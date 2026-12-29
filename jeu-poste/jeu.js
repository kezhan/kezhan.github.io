// La poste des petits facteurs : le jeu. Les activités sont dans donnees.js, les dessins dans dessins.js.
// Ici : les écrans, le doigt, la souris et le clavier, les sons, la voix, et un petit moteur par sorte de manche
// (T.choix, T.tri, T.place, T.chemin, T.tournee, T.timbres, T.carte, T.atelier, T.info). Rien ne sort du navigateur.
(function () {
  'use strict';
  var P = window.Poste, D = window.Dessins;
  var $ = function (s, d) { return (d || document).querySelector(s); };
  var $$ = function (s, d) { return Array.prototype.slice.call((d || document).querySelectorAll(s)); };
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var TOUT = /[?&]tout\b/.test(location.search);            // ?tout : toutes les activités ouvertes (pour les parents pressés)
  var GRAINE = (/[?&]graine=(\d+)/.exec(location.search) || [])[1];   // ?graine=3 : toujours les mêmes tirages (pour les essais)
  var PRESSE = /[?&]presse\b/.test(location.search);       // ?presse : pas d'attente entre deux défis (pour les essais automatiques)
  var CLE = 'poste-v1';
  var scene = $('#scene'), bas = $('#bas'), corps = $('#corps');
  var age = 4, activites = [], jeu = { k: 0, i: 0, m: null, erreurs: 0, T: null, parle: '', aide: '', bloque: false };

  /* ───────── ce qu'on retient (dans ce navigateur seulement) ───────── */
  var memo = { fait: { 4: [], 7: [], 9: [] }, etoiles: { 4: {}, 7: {}, 9: {} }, paquets: {}, muet: false, lettre: null };
  function connus(t, a) { var vus = {}; return (Array.isArray(t) ? t : []).filter(function (id) { var bon = !vus[id] && P.ACTIVITES[a].some(function (m) { return m.id === id; }); vus[id] = 1; return bon; }); }
  function chaine(x, max) { return typeof x === 'string' ? x.slice(0, max) : ''; }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || '{}');
    if (lu && typeof lu === 'object') {
      if (lu.fait && typeof lu.fait === 'object') { [4, 7, 9].forEach(function (a) { memo.fait[a] = connus(lu.fait[a], a); }); }
      [4, 7, 9].forEach(function (a) { var e = lu.etoiles && lu.etoiles[a]; memo.fait[a].forEach(function (id) { var v = e && +e[id]; memo.etoiles[a][id] = v >= 1 && v <= 3 ? Math.round(v) : 1; }); });
      if (lu.paquets && typeof lu.paquets === 'object' && !Array.isArray(lu.paquets)) memo.paquets = lu.paquets;
      if (lu.lettre && typeof lu.lettre === 'object') memo.lettre = { appel: chaine(lu.lettre.appel, 60), corps: chaine(lu.lettre.corps, 600), fin: chaine(lu.lettre.fin, 80), signe: chaine(lu.lettre.signe, 40), papier: chaine(lu.lettre.papier, 10) };
      memo.muet = !!lu.muet;
    }
  } catch (e) { /* mode privé : le jeu marche sans mémoire */ }
  /* ───────── le niveau suit l'enfant (joueurs.js) ; NIVEAUX : le cran où chaque activité devient facile ───────── */
  var JR = window.Joueurs, NIVEAUX = { 4: [3, 3.4, 3.8, 4.2, 4.5, 4.8, 5.2, 5.6], 7: [6, 6.3, 6.6, 6.9, 7.1, 7.4, 7.7, 8, 8.3, 8.6], 9: [8.8, 9.1, 9.5, 9.9, 10.3, 10.8, 11.3, 11.8, 12.3] }, avances = {}, loin = 0;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return memo.fait[a].length >= P.ACTIVITES[a].length; }
  function serieDe(porte) { return porte === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && memo.fait[9].length > 0) ? 9 : porte; }
  function dAvance(a) {
    if (!joueur()) return 0;
    var porte = a === 4 ? 4 : 7;
    if (document.documentElement.getAttribute('data-palier') === String(porte)) avances[porte] = JR.avance(porte === 4 ? NIVEAUX[4] : NIVEAUX[7].concat(NIVEAUX[9]));
    return Math.max(0, Math.min(P.ACTIVITES[a].length - 1, (avances[porte] || 0) - (a === 9 ? P.ACTIVITES[7].length : 0)));
  }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* tant pis */ } }

  /* ───────── le hasard (le même à chaque fois avec ?graine) ───────── */
  var grain = GRAINE ? +GRAINE : 0;
  function hasard() { if (!GRAINE) return Math.random(); grain = (grain * 1103515245 + 12345) % 2147483648; return grain / 2147483648; }
  function melange(t) { var r = t.slice(), i, j, x; for (i = r.length - 1; i > 0; i--) { j = Math.floor(hasard() * (i + 1)); x = r[i]; r[i] = r[j]; r[j] = x; } return r; }
  function suiteDe(n) { var r = [], i; for (i = 0; i < n; i++) r.push(i); return r; }
  // mélange sans jamais laisser l'ordre de départ (sinon la manche est déjà faite)
  function brouille(n) { var r, essais = 0; do { r = melange(suiteDe(n)); essais++; } while (n > 1 && essais < 20 && r.every(function (x, i) { return x === i; })); return r; }

  /* ───────── sons (Web Audio, rien à télécharger) et voix ───────── */
  var ctx = null;
  function audio() {
    if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (A) { try { ctx = new A(); } catch (e) { ctx = null; } } }
    if (ctx && ctx.state === 'suspended') ctx.resume();
  }
  var finSon = 0;   // l'heure où le dernier bruitage aura fini (ou presque) : la voix attend ce moment pour parler
  function note(f, quand, dur, type, vol, vers) {
    if (memo.muet || !ctx) return;
    finSon = Math.max(finSon, Date.now() + ((quand || 0) + Math.min(dur, 0.45)) * 1000);
    var t = ctx.currentTime + (quand || 0), o = ctx.createOscillator(), g = ctx.createGain();
    o.type = type || 'sine'; o.frequency.setValueAtTime(f, t);
    if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + dur);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.15, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + dur);
    o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + dur + 0.05);
  }
  function souffle(quand, dur, freq, vol) {
    if (memo.muet || !ctx) return;
    var k = Math.floor(ctx.sampleRate * dur), b = ctx.createBuffer(1, k, ctx.sampleRate), d = b.getChannelData(0), i;
    for (i = 0; i < k; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / k);
    var s = ctx.createBufferSource(), f = ctx.createBiquadFilter(), g = ctx.createGain(), t = ctx.currentTime + (quand || 0);
    s.buffer = b; f.type = 'bandpass'; f.frequency.value = freq; f.Q.value = 1.2; g.gain.value = vol || 0.12;
    s.connect(f); f.connect(g); g.connect(ctx.destination); s.start(t);
  }
  function cloche(f, quand, dur, vol) { note(f, quand, dur, 'sine', vol); note(f * 2.01, quand, dur * 0.7, 'sine', vol * 0.4); }
  var sons = {
    prend: function () { note(520, 0, 0.07, 'triangle', 0.1, 700); },
    pose: function () { note(240, 0, 0.09, 'triangle', 0.16, 150); souffle(0, 0.05, 1800, 0.08); },
    plop: function () { note(300, 0, 0.14, 'sine', 0.16, 620); },
    tampon: function () { note(140, 0, 0.1, 'triangle', 0.2, 90); souffle(0, 0.07, 700, 0.14); },
    glisse: function () { souffle(0, 0.22, 3200, 0.1); note(700, 0.16, 0.1, 'sine', 0.08, 380); },
    velo: function () { cloche(1568, 0, 0.3, 0.08); cloche(1568, 0.16, 0.5, 0.08); },
    oups: function () { note(392, 0, 0.16, 'sine', 0.09); note(330, 0.14, 0.24, 'sine', 0.09); },
    oui: function () { cloche(784, 0, 0.5, 0.1); cloche(1046.5, 0.1, 0.5, 0.1); cloche(1318.5, 0.2, 0.9, 0.1); },
    bravo: function () {
      var air = [[523.3, 1], [659.3, 1], [784, 1], [1046.5, 2], [880, 1], [1046.5, 1], [1174.7, 1], [1318.5, 3]], x = 0.05;
      air.forEach(function (k) { cloche(k[0], x, k[1] * 0.3, 0.1); note(k[0] / 2, x, k[1] * 0.2, 'triangle', 0.05); x += k[1] * 0.15; });
    }
  };
  var voix = null, voixFr = true, tVoix = 0, ditEcran = '';   // ditEcran : ce que « réécouter » redit au bureau et à la fête
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    var toutes = speechSynthesis.getVoices() || [], v = toutes.filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
    voixFr = !toutes.length || !!voix;                    // une voix étrangère qui lit du français ne se comprend pas : on se tait
  }
  function pourVoix(t) {
    return String(t).replace(/<[^>]+>/g, ' ').replace(/[«»]/g, '').replace(/\u00a0/g, ' ').replace(/(\d+) g\b/g, '$1 grammes').replace(/(\d+) c\b/g, '$1 centimes').replace(/(\d+) h\b/g, '$1 heures')
      .replace(/\bMme\b/g, 'Madame').replace(/\bM\. /g, 'Monsieur ').replace(/–/g, ',');
  }
  function taire() { clearTimeout(tVoix); if (window.speechSynthesis) { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } } }
  function muet() { return memo.muet || !window.speechSynthesis || !voixFr; }
  function traduit(t) { return window.Langues && Langues.active ? Langues.t(t) : t; }   // un texte que le jeu recopie dans la lettre de l'enfant
  function parler(txt, libre) {   // dit sans changer ce que « réécouter » répète
    taire();
    if (muet() || !txt) return;
    tVoix = setTimeout(function attend() {
      var reste = finSon - Date.now();
      if (reste > 0) tVoix = setTimeout(attend, reste + 60); else if (!document.hidden) prononcer(txt, libre);
    }, 20);
  }
  function prononcer(txt, libre) {   // « libre » : la lettre de l'enfant, écrite dans la langue choisie
    try {
      var d = libre ? txt : pourVoix(txt), u = new SpeechSynthesisUtterance(d), autre = window.Langues && Langues.active && Langues.langue !== 'fr';
      if (autre && !libre) Langues.dit(txt, d);
      u.lang = 'fr-FR'; u.rate = age === 4 ? 0.88 : 0.95; u.pitch = 1.1; if (voix) u.voice = voix;
      if (autre && libre) { var f = window.LANGUES && LANGUES.langues[Langues.langue]; if (!f || !f.voix) return; u.lang = f.voix; u.voice = null; }
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : les images suffisent */ }
  }

  /* ───────── petits outils ───────── */
  var minuteries = [], tour = 0;
  function plusTard(f, ms) { var t = tour, id = setTimeout(function () { if (t === tour) f(); }, PRESSE ? Math.min(ms, 90) : ms); minuteries.push(id); return id; }
  function toutArreter() {
    tour++; minuteries.forEach(clearTimeout); minuteries = []; taire();
    finGlisse(); jeu.T = null; jeu.bloque = false;
  }
  function secoue(elt) { if (!elt || !elt.classList) return; elt.classList.remove('non'); void elt.getBoundingClientRect(); elt.classList.add('non'); }
  function eclats(x, y, k) {
    if (CALME.matches) return;
    for (var i = 0; i < k; i++) {
      var e = document.createElement('i'), a = Math.random() * 6.283, r = 50 + Math.random() * 110;
      e.className = 'eclat'; e.style.left = x + 'px'; e.style.top = y + 'px'; e.style.background = D.COULEURS[i % D.COULEURS.length];
      e.style.setProperty('--dx', Math.round(Math.cos(a) * r) + 'px'); e.style.setProperty('--dy', Math.round(Math.sin(a) * r - 40) + 'px');
      document.body.appendChild(e); setTimeout(function (z) { z.remove(); }, 800, e);
    }
  }
  function attr(s) { return String(s).replace(/&/g, '&amp;').replace(/"/g, '&quot;').replace(/</g, '&lt;'); }
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function im(nom, cl) { return '<span class="im' + (cl ? ' ' + cl : '') + '">' + D.un(nom) + '</span>'; }
  // ranger n cases (hauteur = r × largeur) dans une boîte W × H : le nombre de colonnes qui donne les plus grandes cases
  function cases(n, W, H, r, trou, max) {
    var mieux = null, c, l, w;
    for (c = 1; c <= n; c++) {
      l = Math.ceil(n / c); w = Math.min((W - trou * (c - 1)) / c, (H - trou * (l - 1)) / l / r);
      if (max && w > max) w = max;
      if (!mieux || w > mieux.w + 0.5) mieux = { c: c, l: l, w: Math.floor(w) };
    }
    return mieux;
  }
  function boite() { return { W: Math.max(60, scene.clientWidth), H: Math.max(60, scene.clientHeight) }; }
  var VALIDER = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12.5l4.500 4.500L19 7.500" fill="none"/></svg>';
  var BRAVOS = ['Bravo\u00a0!', 'Très bien\u00a0!', 'Super\u00a0!', 'Parfait\u00a0!', 'Bien joué\u00a0!'];

  /* ───────── les écrans ───────── */
  function montrer(id) {
    ['accueil', 'bureau', 'jeu', 'fete'].forEach(function (s) { $('#' + s).hidden = s !== id; });
    document.body.dataset.ecran = id;
    $('#maison').hidden = id === 'accueil'; $('#ou').hidden = id !== 'jeu'; $('#redire').hidden = !(id === 'jeu' || id === 'accueil' || age === 4);
    $('#maison').setAttribute('aria-label', id === 'bureau' ? 'Changer d’âge' : 'Revenir au bureau de poste');
  }
  function estFait(m) { return memo.fait[age].indexOf(m.id) >= 0; }
  function ouvert() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer
  function grade() { var g = P.GRADES[age], n = memo.fait[age].length, r = 0; g.forEach(function (x, i) { if (n >= x[0]) r = i; }); return { rang: r, nom: g[r][1] }; }
  var BONJOUR = 'Bonjour\u00a0! Je suis Plume, le facteur. Le courrier vient d’arriver\u00a0: va à la salle de tri, ou au guichet.';
  function accueil() {
    toutArreter(); montrer('accueil');
    [4, 7].forEach(function (porte) { var a = serieDe(porte), n = memo.fait[a].length, t = P.ACTIVITES[a].length; $('#age' + porte + ' .ou').textContent = n ? n + ' sur ' + t + (n === t ? ' : bravo\u00a0!' : '') : ''; });
  }
  function choisirAge(a) { age = a; loin = dAvance(a); document.body.dataset.serie = a; activites = P.ACTIVITES[a]; document.body.dataset.age = a; bureau(); if (a === 4) parler('Bonjour\u00a0! Je suis Plume, le facteur. ' + ditEcran); }
  function bureau(retour) {
    toutArreter(); montrer('bureau');
    var n = memo.fait[age].length;
    $('#plusFacile').hidden = age === 4; $('#plusDifficile').hidden = age === 9 || age === 7 && !(TOUT || finie(7) || memo.fait[9].length > 0 || cran() >= 8.8);
    $('#grade').innerHTML = '<b>' + grade().nom + '</b> · ' + n + ' activité' + (n > 1 ? 's' : '') + ' sur ' + activites.length;
    $('#liste').innerHTML = activites.map(function (m, i) {
      var o = ouvert(i), e = memo.etoiles[age][m.id] || 0;
      return '<button type="button" class="mission' + (estFait(m) ? ' faite' : '') + '" data-i="' + i + '"' + (o ? '' : ' disabled') + ' aria-label="' + attr(m.nom + (o ? '' : ' (fermée pour l’instant)') + (e ? ', ' + e + ' étoile' + (e > 1 ? 's' : '') : '')) + '">' +
        im(o ? m.img : 'cadenas') + '<b>' + m.nom + '</b>' + (age !== 4 ? '<span class="quoi">' + m.quoi + '</span>' : '') +
        '<span class="etoiles" aria-hidden="true">' + [1, 2, 3].map(function (x) { return '<i' + (x <= e ? '' : ' class="vide"') + '>★</i>'; }).join('') + '</span></button>';
    }).join('');
    $('#liste').dataset.n = activites.length;
    ditEcran = 'Touche une image pour choisir ton travail. Les cadenas s’ouvriront plus tard.';
    if (activites.every(function (m, i) { return ouvert(i); })) ditEcran = 'Touche une image pour choisir ton travail.';
    if (age === 4) parler(ditEcran);
    if (retour) { var b = $('.mission[data-i="' + retour.i + '"]'); if (b && retour.clavier) b.focus(); }
  }

  /* ───────── le déroulé d'une activité ───────── */
  function lancer(k) {
    toutArreter();
    jeu.k = k; jeu.m = activites[k]; jeu.i = 0; jeu.erreurs = 0;
    if (GRAINE) grain = +GRAINE + k * 7919 + age;
    montrer('jeu'); $('#titre').textContent = jeu.m.nom;
    manche();
  }
  function points() { $('#pts').innerHTML = jeu.m.manches.map(function (_, i) { return '<i' + (i < jeu.i ? ' class="fait"' : i === jeu.i ? ' class="ici"' : '') + '></i>'; }).join(''); }
  function manche() {
    var M = jeu.m.manches[jeu.i], essais = 0, t, avant = jeu.tire;
    // une manche tirée au hasard, jamais deux fois de suite la même
    if (M.gen) { do { t = P.tirer(M.gen, hasard); jeu.tire = JSON.stringify([t.d, t.lignes, t.carton]); } while (jeu.tire === avant && essais++ < 9); t.t = M.t; M = t; }
    jeu.bloque = false; points();
    corps.dataset.t = M.t; corps.dataset.vue = M.vue || ''; corps.dataset.pose = M.options && M.options[0].env ? 'dessous' : '';
    jeu.T = T[M.t](M);
    consigne(jeu.T.dit || M.dit, '');
    rendre();
  }
  function consigne(txt, humeur, muet) {
    $('#texte').innerHTML = txt; $('#tete').innerHTML = D.tete(humeur || '');
    jeu.aide = humeur === 'oups' ? txt : '';
    if (humeur !== 'oups' && humeur !== 'joie') jeu.parle = txt;
    if (!muet) parler(txt);
  }
  function rendre() {
    if (!jeu.T) return;
    var a = document.activeElement, k = a && corps.contains(a) && a.getAttribute('data-k');
    jeu.T.dessine();
    if (k) { var e = $('[data-k="' + k + '"]', corps); if (e && !e.disabled) e.focus({ preventScroll: true }); }
  }
  function rate(elt, aide) {
    jeu.erreurs++; sons.oups(); secoue(elt);
    consigne(aide || 'Pas tout à fait. Essaie encore\u00a0!', 'oups');
  }
  function gagne(apres, elt) {
    jeu.bloque = true; sons.oui();
    var txt = apres || BRAVOS[Math.floor(hasard() * BRAVOS.length)];
    consigne(txt, 'joie');
    var r = (elt || scene).getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + r.height / 2, 14);
    plusTard(function () { jeu.i++; if (jeu.i < jeu.m.manches.length) manche(); else feter(); }, muet() ? 1300 + txt.length * 45 : 1100 + txt.length * (age === 4 ? 82 : 72));   // avec la voix, le temps qu'elle finisse sa phrase
  }
  // réécouter : l'aide affichée puis la consigne ; ailleurs, ce que l'écran a dit
  function redire() {
    if (document.body.dataset.ecran === 'accueil') { audio(); parler(BONJOUR); return; }
    audio(); if (document.body.dataset.ecran !== 'jeu') { parler(ditEcran); return; }
    if (jeu.bloque) return;
    if (jeu.aide) parler(jeu.aide + ' ' + jeu.parle); else { $('#texte').innerHTML = jeu.parle; parler(jeu.parle); }
  }

  /* ───────── les morceaux de dessin en HTML : enveloppes, maisons ───────── */
  function env(o) {
    return '<span class="env' + (o.cl ? ' ' + o.cl : '') + '"' + (o.style ? ' style="' + o.style + '"' : '') + '><span class="tb">' + (o.timbre ? D.un(o.timbre === 1 ? 'timbre' : o.timbre) : '') + '</span>' +
      '<span class="adr">' + (o.l || []).map(function (x) { return '<b>' + x + '</b>'; }).join('') + '</span>' + (o.plus || '') + '</span>';
  }
  var MURS = ['#fff3dc', '#fde4e1', '#e6f4e4', '#e3effb', '#f4e9fb'], TOITS = [D.C.rouge, D.C.vert, D.C.violet, D.C.nuit, D.C.orange];
  function points10(n) { var s = '', i; for (i = 0; i < n; i++) s += '<i></i>'; return '<span class="des n' + n + '">' + s + '</span>'; }
  function brut(t) { return /^[A-Z]{5,7}$/.test(t) ? ' translate="no"' : ''; }   // un mot du courrier secret ne se traduit pas : il est déjà dans la langue choisie
  function optHTML(o, i, st, plus) {
    var faux = st.faux[i];
    return '<button type="button" class="opt' + (faux ? ' faux' : '') + (plus || '') + '" data-i="' + i + '" data-k="o' + i + '"' + (faux ? ' disabled' : '') + (o.txt ? '' : ' aria-label="' + attr(o.dit || (o.env ? o.env.l.join(', ') + (o.env.timbre ? ', avec un timbre' : ', sans timbre') : '')) + '"') + '>' +
      (o.img ? im(o.img) : '') + (o.txt ? '<span class="t"' + brut(o.txt) + '>' + o.txt + '</span>' : '') + (o.env ? env(o.env) : '') + '</button>';
  }
  function optsHTML(M, st) {
    var o = M.options, sorte = o[0].env ? 'envs' : o[0].img && o[0].txt ? 'mix' : o[0].img ? 'img' : 'txt';
    return '<div class="opts ' + sorte + '">' + st.ordre.map(function (i) { return optHTML(o[i], i, st); }).join('') + '</div>';
  }
  function semaine(M) {
    var d = P.JOURS.indexOf(M.depart), a = P.JOURS.indexOf(M.arrivee);
    return '<div class="semaine">' + P.JOURS.map(function (j, i) {
      var quoi = !M.inverse && i === d ? im('vBoite') : M.inverse && i === a ? im('vRecu') : '';
      return '<span class="jour' + (quoi ? ' marque' : '') + '"><b>' + j.slice(0, 3) + '.</b>' + quoi + '</span>';
    }).join('') + '</div><p class="legende">' + (M.inverse ? 'Arrivée\u00a0: ' + M.arrivee + ' · voyage\u00a0: ' + M.jours + ' jours' : 'Départ\u00a0: ' + M.depart + ' · voyage\u00a0: ' + M.jours + ' jours') + '</p>';
  }
  function tarifsHTML(ici, boutons, st) {
    return '<div class="tarifs">' + P.TARIFS.map(function (t, i) {
      var dedans = '<span>jusqu’à <b>' + t.max + '\u00a0g</b></span><b class="prix">' + P.prix(t.prix) + '</b>';
      return boutons ? '<button type="button" class="opt ligne' + (st.faux[i] ? ' faux' : '') + '" data-i="' + i + '" data-k="o' + i + '"' + (st.faux[i] ? ' disabled' : '') + '>' + dedans + '</button>' : '<span class="ligne' + (i === ici ? ' ici' : '') + '">' + dedans + '</span>';
    }).join('') + '</div>';
  }

  /* ───────── les vues des manches « choix » et « info » : ce qu'on montre en haut, ce qu'on met en bas ───────── */
  var vues = {
    maisons: function (M, st) {
      return { bas: '<div class="ref">' + env({ cl: 'nom', l: [M.noms[M.bon]], timbre: 1 }) + '</div>', scene: function (W, H) {
        var g = cases(M.noms.length, W, H, 1.2, 10, 250);
        return '<div class="rangee" style="--cw:' + g.w + 'px;--cols:' + g.c + '">' + st.ordre.map(function (i) {
          return '<button type="button" class="opt mais' + (st.faux[i] ? ' faux' : '') + '" data-i="' + i + '" data-k="o' + i + '"' + (st.faux[i] ? ' disabled' : '') + ' aria-label="' + attr('La maison de ' + maj(M.noms[i].toLowerCase())) + '">' +
            '<span class="im">' + D.maison(MURS[i % 5], TOITS[i % 5]) + '</span><b class="ini">' + M.noms[i].charAt(0) + '</b><span class="plaque">' + M.noms[i] + '</span></button>';
        }).join('') + '</div>';
      } };
    },
    rue: function (M, st) {
      return { bas: '<div class="ref">' + env({ cl: 'numero', l: [String(M.bon)], timbre: 1, plus: points10(M.bon) }) + '</div>', scene: function (W, H) {
        var deux = M.nums.length > 5, w = Math.floor(Math.min((W - 4 * 6) / 5, (H - 34 - (deux ? 12 : 6)) / (deux ? 2 : 1) / 1.05, 170));
        function cote(nums) { return '<div class="cote">' + nums.map(function (n) { return '<button type="button" class="opt mais num' + (st.faux[n] ? ' faux' : '') + '" data-i="' + n + '" data-k="o' + n + '"' + (st.faux[n] ? ' disabled' : '') + ' aria-label="Maison numéro ' + n + '"><span class="im">' + D.maison('#fff8ea', n % 2 ? D.C.bleu : D.C.orange) + '</span><b class="ini">' + n + '</b></button>'; }).join('') + '</div>'; }
        return '<div class="rue" style="--cw:' + w + 'px">' + (deux ? cote(M.nums.filter(function (n) { return n % 2; })) + '<div class="voie"><i></i></div>' + cote(M.nums.filter(function (n) { return n % 2 === 0; })) : cote(M.nums) + '<div class="voie"><i></i></div>') + '</div>';
      } };
    },
    plan: function (M, st) {
      var a = M.adr;
      return { bas: '<div class="ref">' + env({ cl: 'adresse', l: [a.qui, a.num + ' ' + a.rue, a.cp + ' ' + a.ville], timbre: 1 }) + '</div>', scene: function (W, H) {
        var enLigne = W > H * 1.5, serre = enLigne && W < 640, w = Math.floor(enLigne ? Math.min((W - (serre ? 46 : 104)) / 12, (H - 40) / 1.9, 84) : Math.min((W - 18) / 4, ((H - 20) / 3 - 40) / 1.9, 84));
        function cote(r, nums) { return '<div class="cote">' + nums.map(function (n) { var i = r * 10 + n; return '<button type="button" class="opt mais num' + (st.faux[i] ? ' faux' : '') + '" data-i="' + i + '" data-k="o' + i + '"' + (st.faux[i] ? ' disabled' : '') + ' aria-label="' + attr(n + ' ' + P.RUES[r]) + '"><span class="im">' + D.maison(MURS[(r + 1) % 5], TOITS[r]) + '</span><b class="ini">' + n + '</b></button>'; }).join('') + '</div>'; }
        return '<div class="plan' + (enLigne ? ' ligne' : '') + (serre ? ' serre' : '') + '" style="--cw:' + w + 'px">' + P.RUES.map(function (rue, r) { return '<div class="rue">' + cote(r, P.COTES.impair) + '<div class="voie"><b>' + rue + '</b></div>' + cote(r, P.COTES.pair) + '</div>'; }).join('') + '</div>';
      } };
    },
    image: function (M, st) { return { bas: optsHTML(M, st), scene: function (W, H) { return '<div class="grand" style="--cw:' + Math.floor(Math.min(W, H, 420)) + 'px">' + D.un(M.img) + '</div>'; } }; },
    titre: function (M, st) {
      return { bas: optsHTML(M, st), scene: function (W, H) {
        return M.pli ? '<div class="ref" style="font-size:' + Math.max(11, Math.floor(Math.min(W / 17, H / 11, 22))) + 'px">' + env({ cl: 'adresse', l: M.pli, timbre: 1 }) + '</div>' : '<div class="grand" style="--cw:' + Math.floor(Math.min(W, H, 240)) + 'px">' + D.un(M.img) + '</div>';
      } };
    },
    texte: function (M, st) {
      var c = M.carton;
      return { bas: optsHTML(M, st), scene: function () { return '<div class="carton-lu"><h3>' + c.titre + '</h3>' + c.lignes.map(function (l, i) { return '<p' + (i === c.lignes.length - 1 ? ' class="signe"' : '') + brut(l) + '>' + l + '</p>'; }).join('') + '</div>'; } };
    },
    semaine: function (M, st) { return { bas: optsHTML(M, st), scene: function () { return '<div class="bloc-semaine">' + semaine(M) + '</div>'; } }; },
    histoire: function (M) {
      return { scene: function (W, H) { var g = cases(M.images.length, W, H, 1, 10, 220); return '<div class="rangee" style="--cw:' + g.w + 'px;--cols:' + g.c + '">' + M.images.map(function (x, i) { return '<span class="vignette"><b>' + (i + 1) + '</b>' + D.un(x) + '</span>'; }).join('') + '</div>'; } };
    },
    code: function () {
      return { scene: function () { return '<div class="lecon"><p class="code"><b><u>35</u>000</b> Rennes</p><p class="fleche">les deux premiers chiffres</p><p class="dep"><b>35</b> Ille-et-Vilaine</p></div>'; } };
    },
    tarifs: function () {
      return { scene: function () { return '<div class="lecon"><h3>Les tarifs de la poste de Plume</h3>' + tarifsHTML(-1, false) + '<p class="petit">Tarifs inventés pour le jeu.</p><div class="carnet">' + P.TIMBRES.map(function (v) { return '<span class="im">' + D.timbre(v) + '</span>'; }).join('') + '</div></div>'; } };
    }
  };

  /* ───────── les moteurs ───────── */
  var T = {};

  // une question, plusieurs réponses (en bas, ou dans le décor : maisons, rue, plan)
  T.choix = function (M) {
    var n = M.options ? M.options.length : 0, st = { faux: {}, ordre: M.options ? brouille(n) : M.noms ? melange(suiteDe(M.noms.length)) : [] };
    function bon() { return M.vue === 'plan' ? M.adr.r * 10 + M.adr.num : M.bon; }
    function tous() { return M.vue === 'plan' ? [0, 1, 2].reduce(function (t, r) { return t.concat(P.COTES.impair.concat(P.COTES.pair).map(function (x) { return r * 10 + x; })); }, []) : M.vue === 'rue' ? M.nums : suiteDe(M.vue === 'maisons' ? M.noms.length : n); }
    return {
      dessine: function () { var v = vues[M.vue](M, st), b; bas.innerHTML = v.bas || ''; b = boite(); scene.innerHTML = v.scene(b.W, b.H); },
      clic: function (b) {
        if (!b.classList.contains('opt')) return;
        var i = +b.dataset.i, o = M.options && M.options[i];
        if (i === bon()) { b.classList.add('bon'); sons.plop(); gagne(M.apres, b); return; }
        st.faux[i] = 1;
        var dit = o && o.dit && age === 4 ? o.dit + ' ' : M.vue === 'maisons' ? 'Ici, c’est la maison de ' + maj(M.noms[i].toLowerCase()) + '. ' : M.vue === 'rue' ? 'Ici, c’est le numéro ' + i + '. ' : M.vue === 'plan' ? 'Ici, c’est le ' + (i % 10) + ' ' + P.RUES[Math.floor(i / 10)] + '. ' : '';
        rate(b, dit + (M.aide || ''));
        plusTard(rendre, 450);
      },
      indice: function () { var f = tous().filter(function (i) { return i !== bon() && !st.faux[i]; }); return { bon: ['.opt[data-i="' + bon() + '"]'], faux: f.length ? ['.opt[data-i="' + f[0] + '"]'] : null }; }
    };
  };

  // une explication, puis « J'ai compris »
  T.info = function (M) {
    return {
      dit: M.dit + (age === 4 ? ' Ensuite, touche le bouton vert.' : ''),
      dessine: function () { var v = vues[M.vue](M), b; bas.innerHTML = '<button type="button" class="btn vert" id="valider" data-k="v">' + VALIDER + '<span>' + M.bouton + '</span></button>'; b = boite(); scene.innerHTML = v.scene(b.W, b.H); },
      clic: function (b) { if (b.id === 'valider') { sons.plop(); jeu.bloque = true; jeu.i++; taire(); manche(); } },
      indice: function () { return { bon: ['#valider'], faux: null }; }
    };
  };

  // un calcul : les données en haut, un pavé de chiffres en bas (ou le clavier)
  T.calcul = function (M) {
    var st = { dit: '', rates: 0, juste: false };
    function lire(n) { return String(n).replace(/\B(?=(\d{3})+$)/g, '\u00a0'); }
    function montrer() { var o = $('.saisie', bas); if (o) { o.innerHTML = '<b>' + (st.dit ? lire(st.dit) : '…') + '</b> <small>' + M.unite + '</small>'; o.classList.toggle('juste', st.juste); } }
    function touche(v, nom, dedans) { return '<button type="button" class="touche' + (v === 'ok' ? ' ok' : '') + '" data-t="' + v + '" data-k="n' + v + '" aria-label="' + nom + '">' + dedans + '</button>'; }
    function tape(v) {
      if (v === 'efface') { st.dit = st.dit.slice(0, -1); sons.prend(); montrer(); return; }
      if (v !== 'ok') { if (st.dit.length < 6) st.dit = st.dit === '0' ? v : st.dit + v; sons.prend(); montrer(); return; }
      if (!st.dit) { consigne('Tape ta réponse sur les touches, puis touche la coche.', ''); return; }
      var n = +st.dit, o = $('.saisie', bas);
      if (n === M.bon) { st.juste = true; montrer(); gagne(M.fait, o); return; }
      st.dit = ''; montrer(); st.rates++;
      rate(o, st.rates > 1 ? M.fait : M.pieges[n] || M.aide);
    }
    function clics(n) { return ['.touche[data-t="efface"]'].concat(String(n).split('').map(function (c) { return '.touche[data-t="' + c + '"]'; }), '.touche[data-t="ok"]'); }
    return {
      dit: M.dit, tape: tape,
      dessine: function () {
        scene.innerHTML = '<div class="donnees">' + (M.tarifs ? '<div class="grille-tarifs">' + P.TARIFS.map(function (t) { return '<span>≤ ' + t.max + '\u00a0g <b>' + P.prix(t.prix) + '</b></span>'; }).join('') + '</div>' : '') +
          M.lignes.map(function (l) { return '<div class="donnee">' + im(l[0]) + '<span>' + l[1] + '</span><b>' + l[2] + '</b></div>'; }).join('') + '</div>';
        bas.innerHTML = '<div class="pave"><output class="saisie" aria-live="polite"></output>' + [1, 2, 3, 4, 5, 6, 7, 8, 9].map(function (n) { return touche(n, n, n); }).join('') + touche('efface', 'Effacer', '⌫') + touche(0, 0, 0) + touche('ok', 'Valider', VALIDER) + '</div>';
        montrer();
      },
      clic: function (b) { if (b.classList.contains('touche')) tape(b.dataset.t); },
      indice: function () { return { bon: clics(M.bon), faux: clics(M.bon + 1) }; }
    };
  };

  // un objet à la fois, à ranger dans le bon bac (toucher le bac, ou y glisser l'objet)
  T.tri = function (M) {
    var st = { file: M.melange === false ? suiteDe(M.objets.length) : melange(suiteDe(M.objets.length)), pos: 0 };
    function objet() { return M.objets[st.file[st.pos]]; }
    function dedans(o) {
      return o.pli ? env({ cl: 'adresse', l: o.pli, timbre: 1 }) : o.mot ? '<span class="bulle">' + o.mot + '</span>' : o.num ? env({ cl: 'numero', l: [String(o.num)], timbre: 1, plus: points10(o.num) }) : im(o.img, o.taille ? 't-' + o.taille : '');
    }
    function essai(b) {
      var o = objet(), id = b.dataset.id;
      if (id !== o.bac) { rate(b, M.aideCode ? 'Regarde les deux premiers chiffres\u00a0: ' + o.bac + '. Cherche le sac ' + o.bac + '.' : (age === 4 && o.dit ? o.dit + ' ' : '') + ((M.aide && M.aide[o.bac]) || '')); return; }
      sons.pose(); st.pos++;
      if (st.pos >= M.objets.length) { rendre(); gagne(M.apres, b); return; }
      rendre(); var c = $('.bac[data-id="' + id + '"]', bas); if (c) c.classList.add('bon');
      if (age === 4 && objet().dit) parler(objet().dit);
    }
    return {
      dessine: function () {
        bas.innerHTML = '<div class="bacs n' + M.bacs.length + '">' + M.bacs.map(function (b, i) {
          return '<button type="button" class="bac cible' + (b.coul ? ' c-' + b.coul : '') + '" data-id="' + b.id + '" data-k="b' + i + '">' + (b.img ? im(b.img) : '<b class="gros">' + b.gros + '</b>') + '<span class="nom">' + b.nom + '</span></button>';
        }).join('') + '</div>';
        var b = boite(), o = st.pos < M.objets.length ? objet() : null, sorte = o && (o.pli || o.num ? 'pli' : o.mot ? 'mot' : 'img');
        scene.innerHTML = '<div class="pile"><span class="reste" aria-label="Encore ' + (M.objets.length - st.pos) + '">' + M.objets.map(function (_, i) { return '<i' + (i < st.pos ? ' class="fait"' : '') + '></i>'; }).join('') + '</span>' +
          (o ? '<button type="button" class="objet glisse ' + sorte + '" data-k="obj" style="--cw:' + Math.floor(Math.min(b.W, (b.H - 26) * (sorte === 'img' ? 1 : 1.5), sorte === 'img' ? 360 : 480)) + 'px" aria-label="' + attr(o.dit || o.mot || '') + '">' + dedans(o) + '</button>' : '') + '</div>';
      },
      clic: function (b) { if (b.classList.contains('bac')) essai(b); else if (b.classList.contains('objet') && age === 4) parler(objet().dit); },
      lache: function (src, cible) { if (cible.classList.contains('bac')) essai(cible); },
      indice: function () { var o = objet(), f = M.bacs.filter(function (b) { return b.id !== o.bac; }); return { bon: ['.bac[data-id="' + o.bac + '"]'], faux: ['.bac[data-id="' + f[0].id + '"]'], glisse: ['.objet', '.bac[data-id="' + o.bac + '"]'] }; }
    };
  };

  // des étiquettes à poser sur des emplacements (toucher l'étiquette puis l'emplacement, ou glisser)
  var placer = {
    timbre: function (M, st, trou) {
      return function (W, H) {
        var w = Math.floor(Math.min(W, H * 1.5, 620));
        return '<div class="grande-env' + (M.carte ? ' carte' : '') + (M.coul ? ' c-' + M.coul : '') + '" style="--cw:' + w + 'px">' + (M.carte ? '<i class="lignes g"></i><i class="trait"></i>' : '<i class="rabat"></i>') + '<i class="lignes"></i>' +
          ['hg', 'hd', 'bg', 'bd'].map(function (z) { return trou(z, 'coin ' + z + (M.modele && z === 'hd' ? ' modele' : ''), { hg: 'En haut à gauche', hd: 'En haut à droite', bg: 'En bas à gauche', bd: 'En bas à droite' }[z]); }).join('') + '</div>';
      };
    },
    ordre: function (M, st, trou) {
      return function (W, H) {
        var n = M.jetons.length;
        if (M.colonne) return '<div class="carte-ecrite">' + M.jetons.map(function (_, i) { return trou(i, 'rang', M.noms[i], '<span class="role">' + M.noms[i] + '</span>'); }).join('') + '</div>';
        var g = cases(n, W, H, 1.12, 10, 190);
        return '<div class="rangee" style="--cw:' + g.w + 'px;--cols:' + g.c + '">' + M.jetons.map(function (_, i) { return trou(i, 'case', 'Place ' + (i + 1), '<b class="rg">' + (i + 1) + '</b>'); }).join('') + '</div>';
      };
    },
    envNum: function (M, st, trou) {
      return function (W, H) {
        var large = W > H * 1.25, f = Math.max(10, Math.floor(large ? Math.min(W * 0.5 / 16.5, H / 19) : Math.min(W / 18.2, (H - 170) / 7.4)));
        var a = M.adr, e = M.exp;
        return '<div class="env-num' + (large ? ' large' : '') + '" style="font-size:' + f + 'px"><div class="envs">' +
          env({ cl: 'adresse face', l: [a.qui + '<i class="pin">1</i>', a.num + ' ' + a.rue + '<i class="pin">2</i>', '<u>' + a.cp + '<i class="pin">3</i></u> <u>' + a.ville + '<i class="pin">4</i></u>'], timbre: 1, plus: '<i class="pin pt">5</i>' }) +
          '<span class="env dos"><i class="rabat"></i><span class="exp"><b>' + e.qui + '</b><b>' + e.rue + '</b><b>' + e.cp + ' ' + e.ville + '</b></span><i class="pin">6</i><em>le dos</em></span></div>' +
          '<div class="liste">' + M.jetons.map(function (_, i) { return trou(i, 'rang', 'Numéro ' + (i + 1), '<b class="rg">' + (i + 1) + '</b>'); }).join('') + '</div></div>';
      };
    },
    envVide: function (M, st, trou) {
      return function (W, H) {
        var w = Math.floor(Math.min(W, H * 1.45, 640));
        return '<div class="grande-env ecrire" style="--cw:' + w + 'px">' + trou('t', 'coin hd', 'Le coin du timbre') + '<div class="lignes-a">' + [0, 1, 2].map(function (i) { return trou(i, 'rang', 'Ligne ' + (i + 1)); }).join('') + '</div></div>';
      };
    }
  };
  T.place = function (M) {
    var st = { places: {}, pris: null, ordre: brouille(M.jetons.length) };
    function reste() { return st.ordre.filter(function (j) { return !Object.keys(st.places).some(function (s) { return st.places[s] === j; }); }); }
    function jeton(j, dans) { var o = M.jetons[j]; return (o.img ? im(o.img) : '') + (o.txt ? '<span class="t">' + o.txt + '</span>' : '') + (dans || ''); }
    function trou(s, cl, nom, deco) {
      var j = st.places[s], plein = j !== undefined;
      return '<button type="button" class="trou cible ' + cl + (plein ? ' plein' : '') + '" data-s="' + s + '" data-k="t' + s + '"' + (plein ? ' disabled' : '') + ' aria-label="' + attr(nom + (plein ? '\u00a0: ' + (M.jetons[j].txt || M.jetons[j].dit || 'le timbre') : '')) + '">' + (deco || '') + (plein ? jeton(j) : '') + '</button>';
    }
    function tente(j, s, elt) {
      var o = M.jetons[j];
      if (String(o.trou) !== String(s)) { rate(elt, M.aide); return; }
      st.places[s] = j; st.pris = null; (o.img && /^timbre/.test(o.img) ? sons.tampon : sons.pose)();
      rendre();
      if (!reste().length) gagne(M.apres, $('.trou[data-s="' + s + '"]', scene));
    }
    return {
      dessine: function () {
        var r = reste(), b;
        if (r.length === 1) st.pris = r[0];
        bas.innerHTML = '<div class="jetons ' + (M.jetons[0].txt && !M.jetons[0].img ? 'txt' : M.jetons[0].txt ? 'mix' : 'img') + ' n' + M.jetons.length + '">' + r.map(function (j) {
          return '<button type="button" class="jeton glisse' + (st.pris === j ? ' pris' : '') + '" data-j="' + j + '" data-k="j' + j + '" aria-pressed="' + (st.pris === j) + '"' + (M.jetons[j].txt ? '' : ' aria-label="' + attr(M.jetons[j].dit || 'Le timbre') + '"') + '>' + jeton(j) + '</button>';
        }).join('') + '</div>';
        b = boite(); scene.innerHTML = placer[M.vue](M, st, trou)(b.W, b.H);
      },
      clic: function (b) {
        if (b.classList.contains('jeton')) { var j = +b.dataset.j; st.pris = st.pris === j && reste().length > 1 ? null : j; sons.prend(); if (age === 4 && M.jetons[j].dit) parler(M.jetons[j].dit); rendre(); return; }
        if (b.classList.contains('trou')) { if (st.pris === null) { consigne(age === 4 ? 'Touche d’abord une image, en bas.' : 'Choisis d’abord une étiquette.', 'oups'); secoue($('.jetons', bas)); return; } tente(st.pris, b.dataset.s, b); }
      },
      lache: function (src, cible) { if (src.classList.contains('jeton') && cible.classList.contains('trou') && !cible.disabled) { st.pris = +src.dataset.j; tente(st.pris, cible.dataset.s, cible); } },
      indice: function () {
        var j = reste()[0], o = M.jetons[j], libres = $$('.trou:not(.plein)', scene).map(function (x) { return x.dataset.s; }).filter(function (s) { return String(s) !== String(o.trou); });
        return { bon: ['.jeton[data-j="' + j + '"]', '.trou[data-s="' + o.trou + '"]'], faux: libres.length ? ['.jeton[data-j="' + j + '"]', '.trou[data-s="' + libres[0] + '"]'] : null, glisse: ['.jeton[data-j="' + j + '"]', '.trou[data-s="' + o.trou + '"]'] };
      }
    };
  };

  // 4 ans : suivre le chemin du facteur, maison après maison
  T.chemin = function (M) {
    var st = { n: 0 };
    return {
      dessine: function () {
        bas.innerHTML = '';
        var b = boite(), debout = b.H > b.W, LW = debout ? 60 : 100, LH = debout ? 100 : 60, u = Math.min(b.W / LW, b.H / LH, 9);
        function pt(p) { return debout ? [p[1], p[0]] : p; }
        var pts = [M.depart].concat(M.maisons).map(pt), ici = pts[st.n], d = 'M' + pts[0].join(' ');
        pts.slice(1).forEach(function (p, i) { var a = pts[i], mx = (a[0] + p[0]) / 2, my = (a[1] + p[1]) / 2; d += ' Q' + (debout ? a[0] + ' ' + my : mx + ' ' + a[1]) + ' ' + mx + ' ' + my + ' T' + p.join(' '); });
        scene.innerHTML = '<div class="terrain" style="width:' + Math.floor(LW * u) + 'px;height:' + Math.floor(LH * u) + 'px;--u:' + u + 'px">' +
          '<svg viewBox="0 0 ' + LW + ' ' + LH + '" aria-hidden="true"><path d="' + d + '" fill="none" stroke="#e9d3a6" stroke-width="7" stroke-linecap="round" stroke-linejoin="round"/><path d="' + d + '" fill="none" stroke="#fff" stroke-width="1" stroke-dasharray="3 3" stroke-linecap="round"/></svg>' +
          '<span class="depart" style="left:' + pts[0][0] * u + 'px;top:' + pts[0][1] * u + 'px">' + D.un('poste') + '</span>' +
          M.maisons.map(function (_, i) {
            var p = pts[i + 1], fait = i < st.n;
            return '<button type="button" class="arret' + (fait ? ' fait' : '') + '" data-i="' + i + '" data-k="a' + i + '"' + (fait ? ' disabled' : '') + ' style="left:' + p[0] * u + 'px;top:' + p[1] * u + 'px" aria-label="' + (fait ? 'Maison déjà servie' : 'Une maison') + '">' + D.maison(MURS[i % 5], TOITS[i % 5]) + (fait ? '<i class="recu">' + D.un('enveloppe') + '</i>' : '') + '</button>';
          }).join('') +
          '<span class="facteur" style="left:' + ici[0] * u + 'px;top:' + ici[1] * u + 'px">' + D.plume(st.n ? 'joie' : '') + '</span></div>';
      },
      clic: function (b) {
        if (!b.classList.contains('arret')) return;
        var i = +b.dataset.i;
        if (i !== st.n) { rate(b, M.aide); return; }
        st.n++; sons.velo(); rendre();
        if (st.n >= M.maisons.length) gagne('Toutes les maisons ont leur courrier\u00a0!', $('.facteur', scene));
      },
      indice: function () { return { bon: ['.arret[data-i="' + st.n + '"]'], faux: st.n + 1 < M.maisons.length ? ['.arret[data-i="' + (M.maisons.length - 1) + '"]'] : null }; }
    };
  };

  // 7 ans : choisir l'ordre des maisons pour la tournée la plus courte
  T.tournee = function (M) {
    var st = { ordre: [] }, toutes = P.tournees(M), mini = toutes[0].d, LETTRES = 'ABCDEF';
    function complet() { return st.ordre.length === M.maisons.length; }
    function etapes() { var pts = [M.depart].concat(st.ordre.map(function (i) { return M.maisons[i]; })); if (complet()) pts.push(M.depart); return pts; }
    return {
      dessine: function () {
        var pts = etapes(), legs = [], total = 0, i;
        for (i = 1; i < pts.length; i++) { legs.push(P.distance(pts[i - 1], pts[i])); total += legs[i - 1]; }
        bas.innerHTML = '<div class="compte"><p class="calcul" aria-live="polite">' + (legs.length ? legs.join(' + ') + (legs.length > 1 ? ' = <b>' + total + '</b>' : '') + ' case' + (total > 1 ? 's' : '') : 'Touche une première maison.') + '</p>' +
          '<div class="boutons"><button type="button" class="btn clair" id="effacer" data-k="e"' + (st.ordre.length ? '' : ' disabled') + '>Effacer</button><button type="button" class="btn vert" id="valider" data-k="v"' + (complet() ? '' : ' disabled') + '>' + VALIDER + '<span>Valider</span></button></div></div>';
        var b = boite(), debout = b.H > b.W, C = debout ? 5 : 7, L = debout ? 7 : 5, u = Math.floor(Math.min(b.W / C, b.H / L, 110));
        function pt(p) { return debout ? [p[1], p[0]] : p; }
        function px(p) { p = pt(p); return [(p[0] + 0.5) * u, (p[1] + 0.5) * u]; }
        var lignes = '', x, y, trajet = '';
        for (x = 0; x < C; x++) lignes += '<path d="M' + (x + 0.5) * u + ' ' + u * 0.5 + 'V' + (L - 0.5) * u + '"/>';
        for (y = 0; y < L; y++) lignes += '<path d="M' + u * 0.5 + ' ' + (y + 0.5) * u + 'H' + (C - 0.5) * u + '"/>';
        for (i = 1; i < pts.length; i++) { var a = px(pts[i - 1]), z = px(pts[i]); trajet += '<path d="M' + a[0] + ' ' + a[1] + (debout ? 'V' + z[1] + 'H' + z[0] : 'H' + z[0] + 'V' + z[1]) + '" class="t' + (i % 4) + '"/>'; }
        var po = px(M.depart);
        scene.innerHTML = '<div class="quartier" style="width:' + C * u + 'px;height:' + L * u + 'px;--u:' + u + 'px"><svg viewBox="0 0 ' + C * u + ' ' + L * u + '" aria-hidden="true"><g class="rues">' + lignes + '</g><g class="trajet">' + trajet + '</g></svg>' +
          '<span class="depart" style="left:' + po[0] + 'px;top:' + po[1] + 'px">' + D.un('poste') + '</span>' +
          M.maisons.map(function (m, k) {
            var p = px(m), rang = st.ordre.indexOf(k);
            return '<button type="button" class="arret' + (rang >= 0 ? ' fait' : '') + '" data-i="' + k + '" data-k="a' + k + '"' + (rang >= 0 ? ' disabled' : '') + ' style="left:' + p[0] + 'px;top:' + p[1] + 'px" aria-label="Maison ' + LETTRES[k] + (rang >= 0 ? ', arrêt numéro ' + (rang + 1) : '') + '">' + D.maison(MURS[k % 5], TOITS[k % 5]) + '<b class="lettre">' + LETTRES[k] + '</b>' + (rang >= 0 ? '<i class="no">' + (rang + 1) + '</i>' : '') + '</button>';
          }).join('') + '</div>';
      },
      clic: function (b) {
        if (b.classList.contains('arret')) { st.ordre.push(+b.dataset.i); sons.velo(); rendre(); if (complet()) consigne('Plume revient à la poste. Compte les cases, puis valide… ou efface pour essayer un autre ordre.', '', true); return; }
        if (b.id === 'effacer') { st.ordre = []; sons.prend(); rendre(); return; }
        if (b.id === 'valider' && complet()) {
          var d = P.longueur(M.depart, M.maisons, st.ordre);
          if (d === mini) { gagne('Bravo\u00a0! ' + d + ' cases\u00a0: c’est la tournée la plus courte.', b); return; }
          rate(b, 'Ta tournée fait ' + d + ' cases. On peut faire plus court\u00a0: ' + mini + ' cases. Essaie un autre ordre\u00a0!');
          st.ordre = []; plusTard(rendre, 500);
        }
      },
      indice: function () {
        function clics(o) { return o.map(function (i) { return '.arret[data-i="' + i + '"]'; }).concat('#valider'); }
        var avant = st.ordre.length ? ['#effacer'] : [];
        return { bon: avant.concat(clics(toutes[0].ordre)), faux: avant.concat(clics(toutes[toutes.length - 1].ordre)) };
      }
    };
  };

  // 7 ans : lire le poids, choisir le tarif, puis coller des timbres pour faire la somme juste
  T.timbres = function (M) {
    var st = { etape: 0, faux: {}, colles: [] }, bon = P.tarifPour(M.poids), prix = P.TARIFS[bon].prix;
    function somme() { return st.colles.reduce(function (a, b) { return a + b; }, 0); }
    function pesee(w) { return '<div class="pesee" style="--cw:' + w + 'px"><span class="dessus">' + D.un(M.img) + '</span>' + D.un('balance') + '<b class="ecran">' + M.poids + '\u00a0g</b></div>'; }
    var T1 = {
      dit: 'Plume pèse ' + M.objet + '\u00a0: ' + M.poids + '\u00a0g. Quel est le bon tarif\u00a0?' + (M.astuce ? ' ' + M.astuce : ''),
      dessine: function () {
        var b;
        if (st.etape === 0) {
          bas.innerHTML = tarifsHTML(-1, true, st); b = boite();
          scene.innerHTML = pesee(Math.floor(Math.min(b.W, b.H / 1.2, 300)));
        } else {
          bas.innerHTML = '<div class="carnet">' + P.TIMBRES.map(function (v) { return '<button type="button" class="tb-b" data-v="' + v + '" data-k="s' + v + '" aria-label="Timbre de ' + P.prixDit(v) + '"' + (st.colles.length >= P.MAX_TIMBRES ? ' disabled' : '') + '>' + D.timbre(v) + '</button>'; }).join('') +
            '<button type="button" class="btn vert" id="valider" data-k="v"' + (st.colles.length ? '' : ' disabled') + '>' + VALIDER + '<span>Valider</span></button></div>';
          b = boite();
          var large = b.W > b.H * 1.6, w = Math.floor(Math.min(large ? b.W * 0.26 : b.W * 0.4, large ? b.H * 0.8 : b.H * 0.34, 190)), cw = Math.floor(Math.max(44, Math.min(((large ? b.W - w - 30 : b.W) - 5 * 6 - 24) / 6, 84)));
          var cases6 = ''; for (var i = 0; i < P.MAX_TIMBRES; i++) cases6 += i < st.colles.length ? '<button type="button" class="colle" data-c="' + i + '" data-k="c' + i + '" aria-label="Enlever le timbre de ' + P.prixDit(st.colles[i]) + '">' + D.timbre(st.colles[i]) + '</button>' : '<i class="vide"></i>';
          scene.innerHTML = '<div class="affranchir' + (large ? ' large' : '') + '">' + pesee(w) + '<div class="bande" style="--cw:' + cw + 'px"><p class="tarif">Tarif\u00a0: <b>' + P.prix(prix) + '</b></p><div class="colles">' + cases6 + '</div><p class="total" aria-live="polite">Tes timbres\u00a0: <b>' + (st.colles.length ? P.prix(somme()) : '0\u00a0c') + '</b></p></div></div>';
        }
      },
      clic: function (b) {
        if (st.etape === 0 && b.classList.contains('opt')) {
          var i = +b.dataset.i;
          if (i !== bon) { st.faux[i] = 1; rate(b, i < bon ? M.poids + '\u00a0g, c’est plus lourd que ' + P.TARIFS[i].max + '\u00a0g. Cherche la ligne suivante.' : 'C’est trop cher\u00a0! Prends la première ligne qui convient\u00a0: ' + M.poids + '\u00a0g, c’est ' + (M.poids === P.TARIFS[bon].max ? 'juste ' : 'moins que ') + P.TARIFS[bon].max + '\u00a0g.'); plusTard(rendre, 450); return; }
          sons.plop(); st.etape = 1; corps.dataset.vue = 'coller';
          consigne('Oui\u00a0! Il faut ' + P.prix(prix) + '. Colle des timbres pour faire exactement cette somme, puis valide.', ''); rendre(); return;
        }
        if (b.classList.contains('tb-b')) { if (st.colles.length < P.MAX_TIMBRES) { st.colles.push(+b.dataset.v); sons.tampon(); rendre(); } return; }
        if (b.classList.contains('colle')) { st.colles.splice(+b.dataset.c, 1); sons.prend(); rendre(); return; }
        if (b.id === 'valider') {
          var s = somme();
          if (s === prix) { gagne('Bravo\u00a0! ' + st.colles.map(P.prix).join(' + ') + ' = ' + P.prix(prix) + '. Le courrier peut partir\u00a0!', $('.colles', scene)); return; }
          rate($('.total', scene), s < prix ? 'Il manque ' + P.prix(prix - s) + '. Ajoute des timbres.' : 'Il y a ' + P.prix(s - prix) + ' de trop. Touche un timbre collé pour l’enlever.');
        }
      },
      indice: function () {
        if (st.etape === 0) { var f = suiteDe(P.TARIFS.length).filter(function (i) { return i !== bon && !st.faux[i]; }); return { bon: ['.opt[data-i="' + bon + '"]'], faux: f.length ? ['.opt[data-i="' + f[0] + '"]'] : null }; }
        var vider = st.colles.map(function () { return '.colle[data-c="0"]'; });
        return { bon: vider.concat(P.monnaie(prix).map(function (v) { return '.tb-b[data-v="' + v + '"]'; }), '#valider'), faux: vider.concat('.tb-b[data-v="10"]', '.tb-b[data-v="10"]', '#valider') };
      }
    };
    return T1;
  };

  // 4 ans : composer une carte (pour qui, quelle image, quels mots), puis la poster. Tout est juste : on choisit.
  T.carte = function (M) {
    var st = { e: 0, pour: -1, image: -1, mots: -1 };
    function apercu(w) {
      return '<div class="ma-carte" style="--cw:' + w + 'px"><span class="vue">' + (st.image >= 0 ? D.un(M.images[st.image].img) : '') + '</span>' +
        '<span class="pour">' + (st.pour >= 0 ? im(M.pour[st.pour].img) + '<b>Pour ' + M.pour[st.pour].nom + '</b>' : '') + '</span><span class="mots">' + (st.mots >= 0 ? M.mots[st.mots] : '') + '</span></div>';
    }
    return {
      dit: M.dits[0],
      dessine: function () {
        var b;
        bas.innerHTML = st.e === 0 ? '<div class="opts img">' + M.pour.map(function (o, i) { return optHTML(o, i, { faux: {} }); }).join('') + '</div>' :
          st.e === 1 ? '<div class="opts img">' + M.images.map(function (o, i) { return optHTML(o, i, { faux: {} }); }).join('') + '</div>' :
            st.e === 2 ? '<div class="opts txt mots">' + M.mots.map(function (m, i) { return '<button type="button" class="opt' + (st.mots === i ? ' choisi' : '') + '" data-i="' + i + '" data-k="o' + i + '" aria-pressed="' + (st.mots === i) + '"><svg class="hp" viewBox="0 0 24 24" aria-hidden="true"><path d="M4 9v6h4l5 4V5L8 9H4z"/><path d="M16 8.500a5 5 0 0 1 0 7" fill="none"/></svg><span class="t">' + m + '</span></button>'; }).join('') +
              '<button type="button" class="btn vert" id="valider" data-k="v"' + (st.mots >= 0 ? '' : ' disabled') + ' aria-label="Je choisis ces mots">' + VALIDER + '</button></div>' :
              '<div class="opts img"><button type="button" class="opt poster" data-i="0" data-k="o0" aria-label="Poster ma carte dans la boîte aux lettres">' + im('boiteNuit') + '</button></div>';
        b = boite(); scene.innerHTML = apercu(Math.floor(Math.min(b.W, b.H * 1.4, 520)));
      },
      clic: function (b) {
        var i = +b.dataset.i;
        if (b.id === 'valider' && st.e === 2 && st.mots >= 0) { st.e = 3; sons.plop(); consigne(M.dits[3], ''); rendre(); return; }
        if (!b.classList.contains('opt')) return;
        if (st.e === 0) { st.pour = i; st.e = 1; sons.plop(); rendre(); consigne(M.pour[i].dit + ' ' + M.dits[1], ''); }
        else if (st.e === 1) { st.image = i; st.e = 2; sons.plop(); rendre(); consigne(M.images[i].dit + ' ' + M.dits[2], ''); }
        else if (st.e === 2) { st.mots = i; sons.prend(); rendre(); parler(M.mots[i]); }
        else { sons.glisse(); var c = $('.ma-carte', scene); if (c) c.classList.add('part'); gagne('Ta carte s’envole\u00a0! ' + M.pour[st.pour].dit + ' ' + M.mots[st.mots], b); }
      },
      indice: function () { return { bon: st.e === 2 ? ['.opt[data-i="1"]', '.opt[data-i="2"]', '#valider'] : ['.opt[data-i="' + (st.e === 3 ? 0 : 1) + '"]'], faux: null }; }
    };
  };

  // 7 ans : l'atelier libre. On écrit sa lettre, on la garde dans ce navigateur, on peut l'imprimer.
  T.atelier = function (M) {
    var L = memo.lettre || { appel: '', corps: '', fin: '', signe: '', papier: 'blanc' }, st = { conseil: false };
    if (M.papiers.indexOf(L.papier) < 0) L.papier = 'blanc';
    function lire() { ['appel', 'corps', 'fin', 'signe'].forEach(function (c) { var e = $('#l-' + c); if (e) L[c] = e.value; }); }
    function garder() { lire(); memo.lettre = { appel: L.appel, corps: L.corps, fin: L.fin, signe: L.signe, papier: L.papier }; noter(); }
    function entier() { return [L.appel, L.corps, L.fin, L.signe].filter(function (x) { return x.trim(); }).join('\n'); }
    function puces(champ, liste) { return '<span class="puces">' + liste.map(function (x, i) { return '<button type="button" class="puce" data-champ="' + champ + '" data-x="' + attr(x) + '" data-k="p' + champ + i + '">' + x.trim() + (champ === 'appel' ? '…' : '') + '</button>'; }).join('') + '</span>'; }
    return {
      fixe: true,
      dessine: function () {
        bas.innerHTML = '<div class="outils"><span class="papiers" role="group" aria-label="Le papier">' + M.papiers.map(function (p, i) { return '<button type="button" class="papier p-' + p + (L.papier === p ? ' choisi' : '') + '" data-p="' + p + '" data-k="pp' + i + '" aria-pressed="' + (L.papier === p) + '" aria-label="Papier ' + { blanc: 'blanc', ciel: 'bleu ciel', pois: 'à pois', lignes: 'à lignes' }[p] + '"></button>'; }).join('') + '</span>' +
          '<button type="button" class="btn clair" id="ecouter" data-k="ec">Écouter</button><button type="button" class="btn clair" id="garder" data-k="ga">Garder</button><button type="button" class="btn clair" id="imprimer" data-k="im">Imprimer</button>' +
          '<button type="button" class="btn vert" id="valider" data-k="v">' + VALIDER + '<span>J’ai fini</span></button></div>';
        scene.innerHTML = '<div class="feuille p-' + L.papier + '">' +
          '<label for="l-appel">À qui écris-tu\u00a0?</label><div class="rang"><input id="l-appel" data-k="la" type="text" maxlength="60" autocomplete="off" autocapitalize="sentences" placeholder="Chère Mamie," value="' + attr(L.appel) + '">' + puces('appel', M.appels) + '</div>' +
          '<label for="l-corps">Ton message</label><textarea id="l-corps" data-k="lc" maxlength="600" rows="4" placeholder="Écris ton message ici…">' + attr(L.corps) + '</textarea>' +
          '<label for="l-fin">Ta formule de politesse</label><div class="rang"><input id="l-fin" data-k="lf" type="text" maxlength="80" autocomplete="off" placeholder="Je t’embrasse." value="' + attr(L.fin) + '">' + puces('fin', M.fins) + '</div>' +
          '<label for="l-signe">Ta signature</label><input id="l-signe" data-k="ls" type="text" maxlength="40" autocomplete="off" placeholder="Ton prénom" value="' + attr(L.signe) + '"></div>';
      },
      clic: function (b) {
        lire();
        if (b.classList.contains('puce')) { var e = $('#l-' + b.dataset.champ); e.value = traduit(b.dataset.x.trim()) + (b.dataset.champ === 'appel' ? ' ' : ''); L[b.dataset.champ] = e.value; e.focus(); try { e.setSelectionRange(e.value.length, e.value.length); } catch (err) { /* rien */ } sons.prend(); return; }
        if (b.classList.contains('papier')) { L.papier = b.dataset.p; $('.feuille', scene).className = 'feuille p-' + L.papier; $$('.papier', bas).forEach(function (x) { var c = x === b; x.classList.toggle('choisi', c); x.setAttribute('aria-pressed', c); }); sons.prend(); return; }
        if (b.id === 'ecouter') { if (entier()) parler(entier(), true); else consigne('Ta lettre est encore vide. Écris d’abord ton message.', 'oups'); return; }
        if (b.id === 'garder') { garder(); sons.pose(); consigne('Ta lettre est gardée dans cet appareil. Tu la retrouveras ici la prochaine fois.', 'joie'); return; }
        if (b.id === 'imprimer') {
          garder();
          $('#impression').innerHTML = '<div translate="no" class="feuille p-' + L.papier + '">' + [['appel', L.appel], ['corps', L.corps], ['fin', L.fin], ['signe', L.signe]].map(function (x) { return x[1].trim() ? '<p class="i-' + x[0] + '">' + attr(x[1]).replace(/\n/g, '<br>') + '</p>' : ''; }).join('') + '</div>';
          try { window.print(); } catch (err) { /* pas d'imprimante */ }
          return;
        }
        if (b.id === 'valider') {
          var c = L.corps.trim();
          if (!c) { consigne('Ta lettre est encore vide. Écris d’abord ton message.', 'oups'); secoue($('#l-corps')); return; }
          if (!st.conseil && (c.charAt(0) !== c.charAt(0).toUpperCase() || !/[.!?…]$/.test(c))) { st.conseil = true; consigne('Un conseil de facteur\u00a0: une majuscule au début de ton message, et un point à la fin. Corrige si tu veux, puis touche «\u00a0J’ai fini\u00a0».', ''); return; }
          garder(); gagne('Quelle belle lettre\u00a0! Elle est gardée ici. Tu peux aussi l’imprimer et la poster pour de vrai.', $('.feuille', scene));
        }
      },
      indice: function () { return { bon: ['#valider', { ecrit: ['#l-corps', 'merci pour le beau colis'] }, '.puce[data-champ="appel"]', '.puce[data-champ="fin"]', { ecrit: ['#l-signe', 'Sami'] }, '.papier[data-p="pois"]', '#ecouter', '#garder', '#imprimer', '#valider', { ecrit: ['#l-corps', 'Merci pour le beau colis\u00a0!'] }, '#valider'], faux: null }; }
    };
  };

  /* ───────── glisser (au doigt ou à la souris) ───────── */
  var gl = null, avale = 0;
  function finGlisse() { if (gl) { if (gl.f) gl.f.remove(); if (gl.src) gl.src.classList.remove('part'); $$('.cible.vise').forEach(function (c) { c.classList.remove('vise'); }); } gl = null; }
  function cibleSous(x, y) { var e = document.elementFromPoint(x, y); return e && e.closest ? e.closest('.cible') : null; }
  document.addEventListener('pointerdown', function (ev) {
    var s = ev.target.closest && ev.target.closest('.glisse');
    if (!s || jeu.bloque || ev.button > 0 || gl) return;
    gl = { src: s, x: ev.clientX, y: ev.clientY, id: ev.pointerId, f: null };
  });
  document.addEventListener('pointermove', function (ev) {
    if (!gl || ev.pointerId !== gl.id) return;
    if (!gl.f) {
      if (Math.abs(ev.clientX - gl.x) + Math.abs(ev.clientY - gl.y) < 12) return;
      var r = gl.src.getBoundingClientRect();
      gl.f = gl.src.cloneNode(true); gl.f.removeAttribute('data-k'); gl.f.classList.add('fantome'); gl.f.classList.remove('glisse');
      gl.f.style.width = r.width + 'px'; gl.f.style.height = r.height + 'px'; gl.dx = ev.clientX - r.left; gl.dy = ev.clientY - r.top;
      document.body.appendChild(gl.f); gl.src.classList.add('part'); audio(); sons.prend();
    }
    gl.f.style.left = (ev.clientX - gl.dx) + 'px'; gl.f.style.top = (ev.clientY - gl.dy) + 'px';
    var c = cibleSous(ev.clientX, ev.clientY);
    $$('.cible.vise').forEach(function (x) { if (x !== c) x.classList.remove('vise'); }); if (c) c.classList.add('vise');
  });
  function leve(ev) {
    if (!gl || ev.pointerId !== gl.id) return;
    var g = gl, c = g.f && ev.type === 'pointerup' ? cibleSous(ev.clientX, ev.clientY) : null, glisse = !!g.f;
    finGlisse();
    if (!glisse) return;
    // on attend la fin du geste pour redessiner : retirer l'objet touché avant « touchend » fait perdre le toucher suivant
    var t = tour; avale = 1;
    setTimeout(function () { avale = 0; if (c && t === tour && jeu.T && jeu.T.lache && !jeu.bloque && document.contains(c) && document.contains(g.src)) jeu.T.lache(g.src, c); }, 0);
  }
  document.addEventListener('pointerup', leve); document.addEventListener('pointercancel', leve);
  // pendant qu'on porte un objet, le navigateur ne doit pas y voir un défilement (sinon il avale le toucher suivant)
  document.addEventListener('touchmove', function (ev) { if (gl && gl.f && ev.cancelable) ev.preventDefault(); }, { passive: false });
  document.addEventListener('click', function (ev) { if (avale) { avale = 0; ev.stopPropagation(); ev.preventDefault(); } }, true);

  /* ───────── la fête ───────── */
  function feter() {
    toutArreter();
    var m = jeu.m, deja = estFait(m), paquet = '', offert = false, nb, raison, suivant = -1, e = jeu.erreurs === 0 ? 3 : jeu.erreurs <= 3 ? 2 : 1, avant = grade().rang;
    if (!deja) memo.fait[age].push(m.id);
    memo.etoiles[age][m.id] = Math.max(e, memo.etoiles[age][m.id] || 0);
    nb = memo.fait[age].length;
    if (!deja) { try { if (joueur()) JR.resultat(e >= 2); } catch (err) { /* sans joueur */ } }   // avant noter() : la sauvegarde ferait compter la réussite deux fois
    // toutes les trois activités réussies : un paquet de cartes, une seule fois par palier et par âge
    raison = 'poste-' + age + '-' + Math.floor(nb / 3);
    if (!deja && nb % 3 === 0 && !memo.paquets[raison]) {
      var demande = false;
      try { if (window.Paquet && window.Paquet.donner) { paquet = window.Paquet.donner(age === 4 ? '4' : '7', raison) || ''; demande = true; } } catch (err) { paquet = ''; }
      memo.paquets[raison] = demande ? 1 : 0; offert = true;
    }
    noter();
    activites.forEach(function (x, i) { if (suivant < 0 && !estFait(x) && ouvert(i)) suivant = i; });
    var tout = nb === activites.length && !deja, g = grade(), promu = !deja && g.rang > avant;
    var titre = tout ? 'Tu es chef de la poste\u00a0!' : 'Activité réussie\u00a0!';
    $('#fete').innerHTML = '<div class="carton' + (offert ? ' garni' : '') + '"><div class="haut"><div class="chef">' + D.plume('joie') + '</div><div><div class="etoiles" aria-label="' + e + ' étoile' + (e > 1 ? 's' : '') + ' sur 3">' + [1, 2, 3].map(function (x) { return '<i' + (x <= e ? '' : ' class="vide"') + '>★</i>'; }).join('') + '</div>' +
      '<h2>' + titre + '</h2></div></div>' + (promu ? '<p class="promu">Tu deviens <b>' + g.nom + '</b>\u00a0!</p>' : '') + '<p class="retenir"><b>À retenir\u00a0:</b> ' + m.retenir + '</p>' +
      '<p class="vrai">' + im('enveloppe') + '<span><b>Pour de vrai\u00a0:</b> ' + m.vrai + '</span></p>' +
      (offert ? '<div class="cadeau"><span class="cartes" aria-hidden="true"><i></i><i></i><i></i></span><p><b>' + nb + ' activités réussies\u00a0!</b>' +
        (paquet ? ' Tu gagnes un paquet de cartes.</p><a class="btn or petit" href="' + paquet + '">Ouvrir mon paquet</a>' : ' Quel beau travail\u00a0!</p>') + '</div>' : '') +
      '<div class="suite">' + (suivant >= 0 ? '<button type="button" class="btn" id="suivant">Activité suivante</button>' : '') + '<button type="button" class="btn clair" id="encore">Rejouer</button><button type="button" class="btn clair" id="versBureau">Le bureau</button></div></div>';
    montrer('fete');
    ditEcran = (tout ? 'Bravo\u00a0! Tu es chef de la poste\u00a0! ' : 'Bravo\u00a0! ') + (age === 4 ? m.retenir + (paquet ? ' Tu gagnes un paquet de cartes\u00a0: touche le bouton jaune pour l’ouvrir.' : '') +
      (suivant >= 0 ? ' Pour continuer, touche le bouton bleu.' : ' Touche la petite maison, en haut, pour revenir au bureau.') : '');
    sons.bravo(); parler(ditEcran);
    var r = $('#fete .carton').getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + 40, 26);
    if ($('#suivant')) $('#suivant').addEventListener('click', function () { audio(); lancer(suivant); });
    $('#encore').addEventListener('click', function () { audio(); lancer(jeu.k); });
    $('#versBureau').addEventListener('click', function () { audio(); bureau(); });
    var p = $('#suivant') || $('#versBureau'); if (p && clavier) p.focus();
  }

  /* ───────── les commandes ───────── */
  var clavier = false;
  document.addEventListener('keydown', function (ev) {
    clavier = true;
    if (document.body.dataset.ecran === 'jeu' && jeu.T && jeu.T.tape && !jeu.bloque && !ev.ctrlKey && !ev.metaKey && !ev.altKey) {
      var surBouton = document.activeElement && document.activeElement.closest('button, a');
      if (/^[0-9]$/.test(ev.key) || ev.key === 'Backspace') { ev.preventDefault(); audio(); jeu.T.tape(ev.key === 'Backspace' ? 'efface' : ev.key); return; }
      if (ev.key === 'Enter' && !surBouton) { ev.preventDefault(); audio(); jeu.T.tape('ok'); return; }
    }
    if (ev.key === 'Escape') { var e = document.body.dataset.ecran; if (e === 'jeu' || e === 'fete') bureau(); else if (e === 'bureau') accueil(); }
  });
  document.addEventListener('pointerdown', function () { clavier = false; }, true);
  corps.addEventListener('mousedown', function (ev) { if (ev.target.closest('.touche')) ev.preventDefault(); });   // la touche ne prend pas le focus : Entrée valide toujours
  $('#age4').addEventListener('click', function () { audio(); choisirAge(serieDe(4)); });
  $('#age7').addEventListener('click', function () { audio(); choisirAge(serieDe(7)); });
  $('#plusFacile').addEventListener('click', function () { audio(); sons.plop(); choisirAge(age === 9 ? 7 : 4); });
  $('#plusDifficile').addEventListener('click', function () { audio(); sons.plop(); choisirAge(age === 4 ? 7 : 9); });
  $('#liste').addEventListener('click', function (ev) { var b = ev.target.closest && ev.target.closest('.mission'); if (!b || b.disabled) return; audio(); lancer(+b.getAttribute('data-i')); });
  $('#maison').addEventListener('click', function () { audio(); if (document.body.dataset.ecran === 'bureau') accueil(); else bureau(); });
  $('#redire').addEventListener('click', redire); $('#tete').addEventListener('click', redire);
  corps.addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('button');
    if (!b || b.disabled || jeu.bloque || !jeu.T || !corps.contains(b)) return;
    audio(); jeu.T.clic(b);
  });
  var attente = 0;
  window.addEventListener('resize', function () { clearTimeout(attente); attente = setTimeout(function () { if (document.body.dataset.ecran === 'jeu' && jeu.T && !jeu.T.fixe) rendre(); }, 80); });
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); document.body.classList.toggle('muet', memo.muet); }
  $('#son').addEventListener('click', function () { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) taire(); else { audio(); sons.plop(); } });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', taire);
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { taire(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });

  /* ───────── au départ ───────── */
  $('#bureau .chef').innerHTML = D.plume('');
  majSon();
  AccueilPoste({ sons: sons, note: note, audio: audio, parler: parler, bonjour: function () { parler(BONJOUR); } });
  accueil();
  // pour les essais automatiques (outils/jouer.js) : où en est-on, et que faut-il toucher ?
  window.PosteEssai = { indice: function () { return jeu.T && !jeu.bloque ? jeu.T.indice() : null; }, etat: function () { return { ecran: document.body.dataset.ecran, age: age, k: jeu.k, i: jeu.i, erreurs: jeu.erreurs, bloque: jeu.bloque, id: jeu.m && jeu.m.id }; } };
})();
