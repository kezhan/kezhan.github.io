// Le métro des explorateurs : le jeu. Les défis sont fabriqués dans donnees.js, les dessins dans dessins.js.
// Ici : les écrans, le doigt, la souris et le clavier, les sons, la voix, et un petit moteur par sorte de manche
// (T.choix, T.tri, T.suivre, T.arrets, T.wagons, T.station, T.trajet, T.panier, T.batir, T.regul, T.calcul).
// Rien ne sort du navigateur.
(function () {
  'use strict';
  var M = window.Metro, D = window.Dessins;
  var $ = function (s, d) { return (d || document).querySelector(s); };
  var $$ = function (s, d) { return Array.prototype.slice.call((d || document).querySelectorAll(s)); };
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var TOUT = /[?&]tout\b/.test(location.search);            // ?tout : tous les voyages ouverts (pour les parents pressés)
  var GRAINE = (/[?&]graine=(\d+)/.exec(location.search) || [])[1];   // ?graine=3 : toujours les mêmes tirages (pour les essais)
  var PRESSE = /[?&]presse\b/.test(location.search);       // ?presse : pas d'attente entre deux défis (pour les essais automatiques)
  var CLE = 'metro-v1';

  /* ───────── ce qu'on retient (dans ce navigateur seulement) ───────── */
  var memo = { fait: { 4: [], 7: [], 9: [] }, etoiles: { 4: {}, 7: {}, 9: {} }, paquets: {}, muet: false };
  function connus(t, a) { var vus = {}; return (Array.isArray(t) ? t : []).filter(function (id) { var bon = !vus[id] && M.MISSIONS[a].some(function (m) { return m.id === id; }); vus[id] = 1; return bon; }); }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || '{}');
    if (lu && typeof lu === 'object') {
      if (lu.fait && typeof lu.fait === 'object') { memo.fait[4] = connus(lu.fait[4], 4); memo.fait[7] = connus(lu.fait[7], 7); memo.fait[9] = connus(lu.fait[9], 9); }
      [4, 7, 9].forEach(function (a) { var e = lu.etoiles && lu.etoiles[a]; memo.fait[a].forEach(function (id) { var v = e && +e[id]; memo.etoiles[a][id] = v >= 1 && v <= 3 ? Math.round(v) : 1; }); });
      if (lu.paquets && typeof lu.paquets === 'object' && !Array.isArray(lu.paquets)) memo.paquets = lu.paquets;
      memo.muet = !!lu.muet;
    }
  } catch (e) { /* mode privé : le jeu marche sans mémoire */ }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* tant pis */ } }

  /* ───────── sons (Web Audio, rien à télécharger) et voix ───────── */
  var ctx = null;
  function audio() {
    if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (A) { try { ctx = new A(); } catch (e) { ctx = null; } } }
    if (ctx && ctx.state === 'suspended') ctx.resume();
  }
  function note(f, quand, dur, type, vol, vers) {
    if (memo.muet || !ctx) return;
    var t = ctx.currentTime + (quand || 0), o = ctx.createOscillator(), g = ctx.createGain();
    o.type = type || 'sine'; o.frequency.setValueAtTime(f, t);
    if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + dur);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.15, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + dur);
    o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + dur + 0.05);
  }
  function souffle(quand, dur, freq, vol) {
    if (memo.muet || !ctx) return;
    var k = Math.floor(ctx.sampleRate * dur), b = ctx.createBuffer(1, k, ctx.sampleRate), d = b.getChannelData(0), i;
    for (i = 0; i < k; i++) d[i] = (Math.random() * 2 - 1) * Math.sin(Math.PI * i / k);
    var s = ctx.createBufferSource(), f = ctx.createBiquadFilter(), g = ctx.createGain(), t = ctx.currentTime + (quand || 0);
    s.buffer = b; f.type = 'bandpass'; f.frequency.value = freq; f.Q.value = 1.1; g.gain.value = vol || 0.12;
    s.connect(f); f.connect(g); g.connect(ctx.destination); s.start(t);
  }
  function cloche(f, quand, dur, vol) { note(f, quand, dur, 'sine', vol); note(f * 2.01, quand, dur * 0.7, 'sine', vol * 0.4); note(f * 3.02, quand, dur * 0.4, 'sine', vol * 0.2); }
  var sons = {
    tic: function () { note(1400, 0, 0.03, 'triangle', 0.05); },
    pas: function () { note(520, 0, 0.09, 'triangle', 0.12, 660); },
    pose: function () { note(240, 0, 0.09, 'triangle', 0.16, 150); souffle(0, 0.05, 1800, 0.08); },
    plop: function () { note(300, 0, 0.14, 'sine', 0.16, 620); },
    retour: function () { note(520, 0, 0.12, 'sine', 0.1, 300); },
    roule: function () { souffle(0, 0.5, 300, 0.25); note(90, 0, 0.5, 'sawtooth', 0.04, 130); },
    ding: function () { cloche(880, 0, 0.5, 0.1); cloche(659.3, 0.16, 0.6, 0.1); },
    bip: function () { note(1320, 0, 0.12, 'square', 0.05); note(1760, 0.12, 0.16, 'square', 0.05); },
    oups: function () { note(392, 0, 0.16, 'sine', 0.09); note(330, 0.14, 0.24, 'sine', 0.09); },
    oui: function () { cloche(784, 0, 0.5, 0.1); cloche(1046.5, 0.1, 0.5, 0.1); cloche(1318.5, 0.2, 0.9, 0.1); },
    bravo: function () {
      var air = [[523.3, 1], [659.3, 1], [784, 1], [1046.5, 2], [784, 1], [1046.5, 4]], x = 0.05;
      air.forEach(function (k) { cloche(k[0], x, k[1] * 0.3, 0.1); note(k[0] / 2, x, k[1] * 0.2, 'triangle', 0.05); x += k[1] * 0.16; });
    },
    // les bruits des transports
    bus: function () { note(95, 0, 0.9, 'sawtooth', 0.05, 120); note(415, 0.5, 0.22, 'square', 0.07); note(330, 0.5, 0.22, 'square', 0.05); note(415, 0.85, 0.3, 'square', 0.07); note(330, 0.85, 0.3, 'square', 0.05); },
    metro: function () { souffle(0, 1.1, 500, 0.3); note(70, 0, 1.1, 'sawtooth', 0.05, 160); note(988, 1.15, 0.22, 'sine', 0.12); note(784, 1.4, 0.4, 'sine', 0.12); },
    tram: function () { cloche(1568, 0, 0.5, 0.14); cloche(1568, 0.32, 0.7, 0.14); souffle(0.6, 0.7, 700, 0.1); },
    velo: function () { for (var i = 0; i < 6; i++) note(2400 + (i % 2) * 300, i * 0.07, 0.07, 'triangle', 0.1); for (i = 0; i < 6; i++) note(2400 + (i % 2) * 300, 0.6 + i * 0.07, 0.07, 'triangle', 0.1); },
    bateau: function () { note(147, 0, 1.3, 'sawtooth', 0.12); note(110, 0, 1.3, 'square', 0.06); note(220.5, 0, 1.3, 'sine', 0.1); }
  };
  var voix = null;
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
  }
  function pourVoix(t) {
    return String(t).replace(/<[^>]+>/g, '').replace(/[«»]/g, '').replace(/(\d+)\u00a0h\u00a00?(\d+)/g, function (x, h, m) { return h + ' heures' + (+m ? ' ' + m : ''); })
      .replace(/(\d)\u00a0min\b/g, '$1 minutes').replace(/(\d)\u00a0€/g, '$1 euros').replace(/ = /g, ' égale ').replace(/ \+ /g, ' plus ');
  }
  function dire(txt) {
    jeu.parle = txt || '';
    if (memo.muet || !window.speechSynthesis || !txt) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(txt, pourVoix(txt)) : pourVoix(txt));
      u.lang = 'fr-FR'; u.rate = 0.92; u.pitch = 1.1; if (voix) u.voice = voix;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : les images suffisent */ }
  }

  /* ───────── petits outils ───────── */
  var minuteries = [], tour = 0;                       // tour : change dès qu'on quitte l'écran en cours
  function plusTard(f, ms) { var t = tour, id = setTimeout(function () { if (t === tour) f(); }, PRESSE ? Math.min(ms, 200) : ms); minuteries.push(id); return id; }
  function toutArreter() {
    tour++; minuteries.forEach(clearTimeout); minuteries = []; if (window.speechSynthesis) speechSynthesis.cancel();
    if (jeu.T && jeu.T.fin) jeu.T.fin(); jeu.T = null; jeu.S = null; jeu.bloque = false;
  }
  function secoue(elt) { if (!elt || !elt.classList) return; elt.classList.remove('non'); void elt.getBoundingClientRect(); elt.classList.add('non'); }
  function pop(elt) { if (!elt || !elt.classList) return; elt.classList.remove('pop'); void elt.getBoundingClientRect(); elt.classList.add('pop'); }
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
  function pl(n, mot) { return n + ' ' + mot + (n > 1 ? 's' : ''); }
  function img(nom, o) { return '<span class="dessin">' + D.un(nom, o) + '</span>'; }

  /* ───────── les écrans ───────── */
  var age = 4, missions = M.MISSIONS[4];
  var jeu = { m: null, k: -1, i: 0, d: null, T: null, S: null, erreurs: 0, gagnee: false, bloque: false, vus: {}, rnd: Math.random, parle: '', haut: false };
  var scene = $('#scene'), bas = $('#bas'), texte = $('#texte'), btnSuite = $('#suite');
  function montrer(nom) {
    document.body.dataset.ecran = nom;
    ['accueil', 'reseau', 'jeu', 'fete'].forEach(function (k) { $('#' + k).hidden = k !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#redire').hidden = nom !== 'jeu' && nom !== 'accueil' && age !== 4;   // l'accueil se réécoute, et à 4 ans la carte et la fête aussi
    $('#ou').hidden = nom !== 'jeu';
  }
  /* ───────── trois séries, et le niveau qui suit l'enfant (joueurs.js) ───────── */
  var SERIES = [4, 7, 9], JR = window.Joueurs, avances = {}, loin = 0;
  var NIVEAUX = { 4: [3, 3.5, 4, 4.3, 4.6, 4.9, 5.3, 5.7], 7: [6, 6.3, 6.6, 6.9, 7.1, 7.3, 7.6, 7.9, 8.1, 8.4, 8.7], 9: [8.8, 9.2, 9.6, 10, 10.4, 10.8, 11.2, 11.7, 12.3] };
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return memo.fait[a].length >= M.MISSIONS[a].length; }
  function serieDe(porte) { return porte === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && memo.fait[9].length > 0) ? 9 : porte; }
  function dAvance(a) {                                // les voyages ouverts d'avance à un enfant qui les sait sans doute
    if (!joueur()) return 0;
    var porte = a === 4 ? 4 : 7;
    if (document.documentElement.getAttribute('data-palier') === String(porte)) avances[porte] = JR.avance(porte === 4 ? NIVEAUX[4] : NIVEAUX[7].concat(NIVEAUX[9]));
    return Math.max(0, Math.min(M.MISSIONS[a].length - 1, (avances[porte] || 0) - (a === 9 ? M.MISSIONS[7].length : 0)));
  }
  function estFait(m) { return memo.fait[age].indexOf(m.id) >= 0; }
  function ouvert() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer
  function grade() { var n = memo.fait[age].length, t = missions.length, r = n >= t ? 4 : n >= Math.ceil(t * 0.7) ? 3 : n >= Math.ceil(t * 0.4) ? 2 : n >= 1 ? 1 : 0; return { rang: r, nom: M.GRADES[r] }; }

  var BONJOUR = 'Bonjour\u00a0! Je suis Pistache, la taupe du métro. Monte dans la rame, ou viens lire le grand plan.';
  function accueil() {
    toutArreter(); jeu.d = null; hors = BONJOUR;
    [4, 7].forEach(function (p) { var a = serieDe(p); $('#age' + p + ' .ou').textContent = memo.fait[a].length + ' / ' + M.MISSIONS[a].length; });
    montrer('accueil');
  }
  var hors = '';                                       // ce qui se dit en dehors d'une manche : la carte, la fête
  function direHors(t) { hors = t; dire(t); }
  function choisirAge(a) {
    age = a; missions = M.MISSIONS[a]; document.body.dataset.age = a;
    reseau(null, true);
    direHors(memo.fait[age].length ? (a === 4 ? hors : 'Choisis un voyage.') : 'Bienvenue à Bellefeuille\u00a0! Je suis Pistache, la taupe du métro. Touche le premier voyage.');
  }
  function reseau(nouveau, muet) {
    toutArreter(); jeu.d = null;
    loin = dAvance(age); document.body.dataset.serie = age;
    $('#plusFacile').hidden = age === 4; $('#plusDifficile').hidden = age === 9 || age === 7 && !(finie(7) || memo.fait[9].length > 0 || cran() >= 8.8);
    var prochain = -1, g = grade();
    missions.forEach(function (m, i) { if (prochain < 0 && !estFait(m)) prochain = i; });
    $('#voyages').innerHTML = missions.map(function (m, i) {
      var fait = estFait(m), etat = fait ? 'fait' : i === prochain ? 'prochain' : ouvert(i) ? 'libre' : 'ferme', e = memo.etoiles[age][m.id] || 0;
      return '<button type="button" class="mission ' + etat + (nouveau === m.id ? ' nouveau' : '') + (e ? ' e' + e : '') + '" data-i="' + i + '"' + (etat === 'ferme' ? ' disabled' : '') + ' style="--teinte:' + m.teinte + '"' +
        ' aria-label="' + (i + 1) + '. ' + attr(m.nom) + (fait ? ' (réussi, ' + e + ' étoile' + (e > 1 ? 's' : '') + ')' : etat === 'ferme' ? ' (pas encore ouvert)' : '') + '">' +
        '<span class="image">' + D.un(m.ico) + '</span><span class="nom">' + m.nom + '</span>' +
        (fait ? '<span class="etoiles3" aria-hidden="true">' + [1, 2, 3].map(function (x) { return '<i' + (x <= e ? ' class="or"' : '') + '>★</i>'; }).join('') + '</span>' : etat === 'ferme' ? '<span class="cadenas" aria-hidden="true"><svg viewBox="0 0 24 24"><path d="M7 11V8a5 5 0 0 1 10 0v3" fill="none"/><rect x="5" y="11" width="14" height="10" rx="2.5"/></svg></span>' : '') + '</button>';
    }).join('');
    $('#voyages').dataset.n = missions.length;
    $('#grade').innerHTML = '<b>' + g.nom + '</b> · ' + memo.fait[age].length + ' / ' + missions.length;
    montrer('reseau');
    hors = prochain < 0 ? 'Tout est réussi\u00a0! Choisis un voyage pour rejouer.' : 'Touche le voyage entouré de jaune.'; if (age === 4 && !muet) dire(hors);
    var b = $('#voyages .prochain') || $('#voyages .mission'); if (b) b.focus({ preventScroll: true });
  }

  function majPts() { $('#pts').innerHTML = jeu.m.manches.map(function (x, i) { return '<i class="' + (i < jeu.i ? 'ok' : i === jeu.i ? 'ici' : '') + '"></i>'; }).join(''); }
  function humeur(h) { $('#tete').innerHTML = D.svg(D.tete(h)); }
  // ce que dit Pistache : classe '' (la consigne), 'aide' (on s'est trompé), 'su' (la manche est réussie)
  function poser(txt, cls, parle) { texte.textContent = txt; texte.className = cls || ''; if (parle !== false) dire(parle || txt); else jeu.parle = txt; }
  function estHaut() { var r = scene.getBoundingClientRect(); return r.width > 0 ? r.height > r.width * 1.02 : window.innerHeight > window.innerWidth; }
  function lancer(k) {
    toutArreter();
    jeu.m = missions[k]; jeu.k = k; jeu.i = 0; jeu.erreurs = 0; jeu.vus = {};
    jeu.rnd = GRAINE ? M.alea(+GRAINE * 1000 + age * 100 + k) : Math.random;
    $('#titre').textContent = jeu.m.nom;
    montrer('jeu'); manche();
  }
  function manche() {
    toutArreter();
    var d = M.concret(jeu.m.manches[jeu.i], jeu.rnd, jeu.vus);
    jeu.d = d; jeu.gagnee = false; jeu.S = null; jeu.T = T[d.t];
    btnSuite.hidden = true; scene.innerHTML = ''; bas.innerHTML = ''; scene.className = 't-' + d.t; bas.className = 't-' + d.t; scene.removeAttribute('data-vide'); bas.removeAttribute('data-vide');
    $('#jeu').dataset.t = d.t;
    majPts(); humeur('');
    texte.textContent = d.txt; texte.className = '';
    jeu.haut = estHaut();
    var plus = jeu.T.debut(d) || '';
    jeu.haut = estHaut();
    poser(d.txt, '', d.txt + (plus ? ' ' + plus : ''));
  }
  function faute(aide, elt) {
    jeu.erreurs++; sons.oups(); secoue(elt); humeur('oups');
    poser(aide || 'Pas tout à fait. Essaie encore\u00a0!', 'aide');
    plusTard(function () { if (!jeu.gagnee) humeur(''); }, 1400);
  }
  // un conseil : on aide sans compter d'erreur
  function conseil(txt, elt) { sons.tic(); secoue(elt); poser(txt, 'aide'); }
  function gagne(elt, mot) {
    if (jeu.gagnee) return;
    jeu.gagnee = true; jeu.bloque = false; sons.oui(); humeur('joie');
    if (elt && elt.getBoundingClientRect) { var r = elt.getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + r.height / 2, 14); }
    poser(mot || jeu.d.savoir, 'su', (mot || jeu.d.savoir) + (age === 4 ? ' Touche la flèche pour continuer.' : ''));
    $$('button', bas).forEach(function (b) { b.disabled = true; });
    btnSuite.hidden = false; btnSuite.focus({ preventScroll: true });
  }
  function suite() { if (!jeu.gagnee) return; jeu.i++; if (jeu.i >= jeu.m.manches.length) feter(); else manche(); }
  function sel(s) { return s; }

  var T = {};
  /* ───────── choix : une question, deux à quatre réponses ───────── */
  function vuePlan(d, o) {
    o = o || {}; o.haut = jeu.haut;
    var P = D.plan(d.R, o);
    return '<div class="plan' + (o.haut ? ' haut' : '') + '">' + D.svg(P.html, P.vb, ' class="plansvg"') + '</div>';
  }
  function vue(d) {
    var v = d.vue, s;
    if (!v) return '<div class="vue image pist">' + D.svg(D.pistache(''), '0 0 100 150') + '</div>';
    if (v.sorte === 'etude') return '<div class="etude"><div class="tableau">' + D.etude(v.dessin, v.o) + '</div><div class="donnees">' + v.cartes.map(function (c) { return '<p' + (c[1] === null ? ' class="trou"' : '') + '><span>' + c[0] + '</span><b>' + (c[1] === null ? '?' : c[1]) + '</b></p>'; }).join('') + '</div></div>';
    if (v.sorte === 'plan') return vuePlan(v, { marque: v.marque, but: v.but });
    if (v.sorte === 'image') return '<div class="vue image">' + D.un(v.img) + '</div>';
    if (v.sorte === 'son') return '<button type="button" class="ecoute" id="ecoute" aria-label="Réécouter le bruit">' + D.un('son') + '<span>Écouter</span></button>';
    if (v.sorte === 'panneau') return '<div class="quai"><span class="pist">' + D.svg(D.pistache(''), '0 0 100 150') + '</span><span class="pancarte">' + (v.icone ? D.un(v.icone) : '<i style="background:' + v.coul + '"></i>') + '</span></div>';
    if (v.sorte === 'fiche') {
      s = '<div class="fiche"><div class="entete" style="--c:' + v.coul.c + '"><i></i><div><b>Station ' + v.station + '</b><span>Direction ' + v.dir + '</span></div></div><div class="heures">' +
        v.T.map(function (t) { return '<span>' + M.typo(M.hm(t)) + '</span>'; }).join('') + '</div>' +
        (v.now ? '<p class="ilest">' + D.un('icoHorloge') + '<span>Il est <b>' + M.typo(M.hm(v.now)) + '</b></span></p>' : '') + '</div>';
      return s;
    }
    if (v.sorte === 'billet') {
      return '<div class="carnet">' + [['Départ', v.dep], ['Durée', v.dur], ['Arrivée', v.arr]].map(function (x) { return '<p' + (x[1] === '?' ? ' class="trou"' : '') + '><span>' + x[0] + '</span><b>' + M.typo(x[1]) + '</b></p>'; }).join('') + '</div>';
    }
    if (v.sorte === 'ruban') {
      var n = v.noms.length, H = jeu.haut, W = H ? 380 : 700, HT = H ? 520 : 200, k;
      s = '';
      function X(i) { return H ? 110 : 70 + i * (560 / (n - 1)); }
      function Y(i) { return H ? 50 + i * (420 / (n - 1)) : 80; }
      for (k = 0; k < n - 1; k++) {
        var dedans = k >= v.a && k < v.b;
        s += '<path d="M' + X(k) + ' ' + Y(k) + ' L' + X(k + 1) + ' ' + Y(k + 1) + '" stroke="' + v.coul.c + '" stroke-width="10" stroke-linecap="round" opacity="' + (dedans ? 1 : 0.3) + '"/>' +
          '<g class="minute gros" transform="translate(' + (H ? X(k) + 46 : (X(k) + X(k + 1)) / 2) + ' ' + (H ? (Y(k) + Y(k + 1)) / 2 : Y(k) - 36) + ')" opacity="' + (dedans ? 1 : 0.4) + '"><rect x="-38" y="-17" width="76" height="34" rx="17"/><text y="7" text-anchor="middle">' + v.mins[k] + ' min</text></g>';
      }
      for (k = 0; k < n; k++) {
        var bout = k === v.a || k === v.b;
        s += '<g class="st' + (bout ? ' marque' : '') + '"><circle class="halo" cx="' + X(k) + '" cy="' + Y(k) + '" r="21"/><circle class="rond" cx="' + X(k) + '" cy="' + Y(k) + '" r="' + (bout ? 14 : 9) + '"/>' +
          (bout ? '<text class="lettre" x="' + X(k) + '" y="' + (Y(k) + 6) + '" text-anchor="middle">' + (k === v.a ? 'D' : 'A') + '</text>' : '') +
          '<text class="nomst" x="' + (H ? X(k) - 30 : X(k)) + '" y="' + (H ? Y(k) + 6 : Y(k) + 44) + '" text-anchor="' + (H ? 'end' : 'middle') + '">' + v.noms[k] + '</text></g>';
      }
      if (v.dep) s += '<g class="minute gros dep" transform="translate(' + (H ? 250 : X(v.a)) + ' ' + (H ? Y(v.a) : 150) + ')"><rect x="-70" y="-18" width="140" height="36" rx="18"/><text y="7" text-anchor="middle">Départ ' + M.typo(v.dep) + '</text></g>';
      return '<div class="plan ruban' + (H ? ' haut' : '') + '">' + D.svg(s, '0 0 ' + W + ' ' + HT, ' class="plansvg"') + '</div>';
    }
    if (v.sorte === 'tarifs') {
      var t = v.tarif;
      return '<div class="guichet"><div class="tarifs"><h3>Tarifs</h3><p>' + img('ticket') + '<span>Billet enfant</span><b>' + t.enfant + '\u00a0€</b></p>' +
        (v.carnet ? '<p>' + img('ticket', { coul: '#cfeeff' }) + '<span>Carnet de 10 billets enfant</span><b>' + t.carnet + '\u00a0€</b></p>' : '<p>' + img('ticket', { coul: '#ffd0b0' }) + '<span>Billet adulte</span><b>' + t.adulte + '\u00a0€</b></p>') + '</div>' +
        (v.fam ? famille(v.fam, v.adulte, v.enfant) : '') + '</div>';
    }
    if (v.sorte === 'caisse') {
      return '<div class="caisse"><p><span>Prix</span><b>' + v.prix + '\u00a0€</b></p><p><span>Tu donnes</span>' + img('billet', { mot: v.donne + ' €', coul: v.donne === 5 ? '#bfe3b4' : v.donne === 10 ? '#f7c3b0' : '#b9d7f7' }) + '</p><p class="trou"><span>On te rend</span><b>?</b></p></div>';
    }
    return '';
  }
  function famille(f, a, e) {
    var s = '<div class="famille" role="img" aria-label="' + pl(a, 'adulte') + ' et ' + pl(e, 'enfant') + '">', i;
    for (i = 0; i < a; i++) s += '<span class="grand">' + D.un(f) + '</span>';
    for (i = 0; i < e; i++) s += '<span class="petit">' + D.un(f) + '</span>';
    return s + '</div>';
  }
  T.choix = {
    debut: function (d) {
      var imgs = d.rep.every(function (r) { return r.img; }), courts = d.rep.every(function (r) { return r.mot.length <= 8; });
      bas.innerHTML = '<div class="reps ' + (imgs ? 'tuiles' : courts ? 'courts' : 'textes') + '" data-n="' + d.rep.length + '">' + d.rep.map(function (r, k) {
        return '<button type="button" class="option" data-k="' + k + '"' + (r.sansMot ? ' aria-label="' + attr(r.mot) + '"' : '') + '>' + (r.img ? img(r.img, r) : '') + (r.sansMot ? '' : '<span class="mot">' + r.mot + '</span>') + '</button>';
      }).join('') + '</div>';
      jeu.haut = estHaut(); this.rendre(d);
      if (d.son) plusTard(function () { if (!jeu.gagnee) sons[d.son](); }, PRESSE ? 10 : 2600);
    },
    rendre: function (d) { scene.innerHTML = vue(d); },
    clic: function (b, d) {
      if (b.id === 'ecoute') { sons[d.son](); pop(b); return; }
      if (jeu.gagnee || !b.classList.contains('option')) return;
      var r = d.rep[+b.dataset.k];
      if (r.ok) { b.classList.add('bon'); if (d.son) sons[d.son](); gagne(b); $$('.option', bas).forEach(function (x) { if (x !== b) x.classList.add('eteint'); }); }
      else { b.classList.add('faux'); b.disabled = true; faute(r.aide, b); }
    },
    solution: function (d) { var bon = [], faux = []; d.rep.forEach(function (r, k) { (r.ok ? bon : faux).push('.option[data-k="' + k + '"]'); }); return { bon: [bon[0]], faux: [faux[0]] }; }
  };

  /* ───────── calcul : un dessin, des données, un pavé de chiffres (un nombre, ou une heure) ───────── */
  T.calcul = {
    debut: function (d) {
      jeu.S = { saisie: '' };
      function touche(a, v, nom, dedans, cls) { return '<button type="button" class="touche ' + (cls || '') + '" data-a="' + a + '"' + (v !== null ? ' data-v="' + v + '"' : '') + ' aria-label="' + nom + '">' + dedans + '</button>'; }
      bas.innerHTML = '<div class="pave"><div class="ligne"><output class="saisie"></output>' + touche('efface', null, 'Effacer', '⌫') +
        touche('valider', null, 'Valider', '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12.5l4.8 5L19.5 7" fill="none"/></svg>', 'ok') + '</div><div class="chiffres">' +
        [1, 2, 3, 4, 5, 6, 7, 8, 9, 0].map(function (k) { return touche('chiffre', k, String(k), k); }).join('') + '</div></div>';
      this.montre(d); this.rendre(d);
    },
    rendre: function (d) { scene.innerHTML = vue(d); },
    montre: function (d) {
      var s = jeu.S.saisie, t;
      if (d.heure) t = s ? (s.length > 2 ? +s.slice(0, -2) : 0) + '\u00a0h\u00a0' + ('0' + s).slice(-2) : '<i>…\u00a0h\u00a0…</i>';
      else t = (s ? M.ecritNombre(+s) : '<i>?</i>') + '<small>\u00a0' + d.unite + '</small>';
      $('.saisie', bas).innerHTML = t;
    },
    clic: function (b, d) { if (b.dataset.a) this.action(b.dataset.a, b.dataset.v, d); },
    action: function (a, v, d) {
      if (jeu.gagnee) return;
      var S = jeu.S, n;
      $('.saisie', bas).classList.remove('non');
      if (a === 'chiffre') { if (S.saisie.length < (d.heure ? 4 : 5)) S.saisie = S.saisie === '0' ? String(v) : S.saisie + v; sons.tic(); }
      else if (a === 'efface') { S.saisie = S.saisie.slice(0, -1); sons.retour(); }
      else if (!S.saisie) { conseil(d.heure ? 'Tape l’heure sur les touches\u00a0: les heures, puis les minutes.' : 'Tape ta réponse sur les touches, puis touche la coche.', $('.saisie', bas)); return; }
      else {
        n = +S.saisie;
        if (n === d.val) { this.montre(d); gagne($('.saisie', bas)); return; }
        S.saisie = ''; this.montre(d);
        faute(d.pieges[n] || (d.heure && n % 100 > 59 ? 'Une heure n’a que 60 minutes\u00a0: après 59, on passe à l’heure suivante.' : d.aide), $('.saisie', bas)); return;
      }
      this.montre(d);
    },
    clavier: function (k, d) {
      if (/^\d$/.test(k)) this.action('chiffre', k, d); else if (k === 'Backspace') this.action('efface', null, d); else if (k === 'Enter') this.action('valider', null, d); else return false;
      return true;
    },
    solution: function (d) {
      function frappe(n) { return String(n).split('').map(function (c) { return '.touche[data-v="' + c + '"]'; }).concat(['.touche.ok']); }
      var p = Object.keys(d.pieges)[0];
      return { bon: frappe(d.val), faux: frappe(p || d.val + 1) };
    }
  };

  /* ───────── tri : une carte à la fois, deux cases ───────── */
  T.tri = {
    debut: function (d) {
      jeu.S = { i: 0 };
      scene.innerHTML = '<div class="pile"><div class="carte" id="carte"></div><div class="reste" id="reste"></div></div>';
      bas.innerHTML = '<div class="bacs">' + d.bacs.map(function (b) { return '<button type="button" class="bac" data-b="' + b.id + '">' + img(b.img) + '<span class="mot">' + b.mot + '</span></button>'; }).join('') + '</div>';
      this.carte(d, true);
      return d.cartes[0].mot;
    },
    carte: function (d, premier) {
      var c = d.cartes[jeu.S.i], e = $('#carte');
      e.innerHTML = img(c.img) + '<span class="mot">' + c.mot + '</span>'; e.className = 'carte'; pop(e);
      $('#reste').innerHTML = d.cartes.map(function (x, k) { return '<i class="' + (k < jeu.S.i ? 'ok' : k === jeu.S.i ? 'ici' : '') + '"></i>'; }).join('');
      if (!premier) { poser(d.txt, '', false); dire(c.mot); jeu.parle = d.txt + ' ' + c.mot; }
    },
    clic: function (b, d) {
      if (jeu.gagnee || jeu.bloque || !b.classList.contains('bac')) return;
      var S = jeu.S, c = d.cartes[S.i], moi = this;
      if (b.dataset.b !== c.bac) { faute(c.bac === 'oui' ? 'Si, c’est un bon geste\u00a0! ' + c.mot : 'Oh non, ce n’est pas un bon geste\u00a0! ' + c.mot + ' Vraiment\u00a0?', $('#carte')); return; }
      sons.pose(); pop(b); S.i++;
      if (S.i >= d.cartes.length) { $('#reste').innerHTML = d.cartes.map(function () { return '<i class="ok"></i>'; }).join(''); $('#carte').classList.add('rangee'); gagne(b); return; }
      jeu.bloque = true; $('#carte').classList.add('rangee');
      plusTard(function () { jeu.bloque = false; moi.carte(d); }, 380);
    },
    solution: function (d) { var c = d.cartes[Math.min(jeu.S.i, d.cartes.length - 1)]; return { bon: ['.bac[data-b="' + c.bac + '"]'], faux: ['.bac[data-b="' + (c.bac === 'oui' ? 'non' : 'oui') + '"]'] }; }
  };

  /* ───────── suivre : suivre une ligne de couleur du doigt, d'arrêt en arrêt ───────── */
  T.suivre = {
    debut: function (d) {
      jeu.S = { k: 0 };
      bas.dataset.vide = '1';
      this.rendre(d);
    },
    rendre: function (d) {
      var H = jeu.haut, n = d.lignes.length, W = H ? 440 : 700, HT = H ? 720 : Math.max(300, n * 120 + 20), s = '', S = jeu.S;
      function X(c, r) { return H ? (n === 1 ? 220 : 70 + r * (300 / (n - 1))) : 70 + c * 140; }
      function Y(c, r) { return H ? 60 + c * 150 : (HT - (n - 1) * 120) / 2 + r * 120; }
      d.lignes.forEach(function (L) {
        var p = '', c;
        for (c = 0; c < 5; c++) {
          var x = X(c, L.rangs[c]), y = Y(c, L.rangs[c]);
          if (!c) p += 'M' + x + ' ' + y;
          else { var x0 = X(c - 1, L.rangs[c - 1]), y0 = Y(c - 1, L.rangs[c - 1]); p += H ? ' C' + x0 + ' ' + (y0 + 75) + ' ' + x + ' ' + (y - 75) + ' ' + x + ' ' + y : ' C' + (x0 + 70) + ' ' + y0 + ' ' + (x - 70) + ' ' + y + ' ' + x + ' ' + y; }
        }
        s += '<path d="' + p + '" fill="none" stroke="#fffdf6" stroke-width="22" stroke-linecap="round"/><path d="' + p + '" fill="none" stroke="' + L.coul.c + '" stroke-width="13" stroke-linecap="round"/>';
      });
      d.lignes.forEach(function (L, li) {
        for (var c = 0; c < 5; c++) {
          var x = X(c, L.rangs[c]), y = Y(c, L.rangs[c]), fait = li === d.cible && c <= S.k, ici = li === d.cible && c === S.k;
          s += '<g class="arret' + (fait ? ' fait' : '') + (c === 4 ? ' bout' : '') + '" data-l="' + li + '" data-c="' + c + '" role="button" tabindex="0" aria-label="Ligne ' + L.coul.id + ', ' + (c === 0 ? 'départ' : c === 4 ? 'station ' + attr(L.icone.de) : 'arrêt ' + c) + '">' +
            '<circle class="zone" cx="' + x + '" cy="' + y + '" r="52"/>' +
            (c === 4 ? '<circle cx="' + x + '" cy="' + y + '" r="40" fill="#fffdf6" stroke="' + L.coul.c + '" stroke-width="7"/>' + D.place(x - 29, y - 29, 0.58, D.dedans(L.icone.id))
              : '<circle cx="' + x + '" cy="' + y + '" r="' + (c === 0 ? 24 : 19) + '" fill="' + (fait || c === 0 ? L.coul.c : '#fffdf6') + '" stroke="' + (fait || c === 0 ? '#3b3350' : L.coul.c) + '" stroke-width="' + (fait || c === 0 ? 4 : 7) + '"/>') +
            (ici ? D.place(x - 27, y - 30, 0.54, D.tete(jeu.gagnee ? 'joie' : '')) : '') + '</g>';
        }
      });
      scene.innerHTML = '<div class="plan suivre' + (H ? ' haut' : '') + '">' + D.svg(s, '0 0 ' + W + ' ' + HT, ' class="plansvg"') + '</div>';
    },
    avance: function (d) {
      var S = jeu.S; S.k++; sons.pas();
      if (S.k >= 4) { jeu.gagnee = true; this.rendre(d); jeu.gagnee = false; sons.ding(); gagne($('.arret.bout[data-l="' + d.cible + '"]')); }
      else this.rendre(d);
    },
    clic: function (b, d) {
      if (jeu.gagnee || !b.classList.contains('arret')) return;
      var l = +b.dataset.l, c = +b.dataset.c, S = jeu.S;
      if (l !== d.cible) { faute('Ça, c’est la ligne ' + d.lignes[l].coul.id + '. Suis la ligne ' + d.lignes[d.cible].coul.id + '\u00a0!', b); return; }
      if (c === S.k + 1) { this.avance(d); var f = $('.arret[data-l="' + l + '"][data-c="' + Math.min(4, S.k + 1) + '"]'); if (f && !jeu.gagnee) f.focus({ preventScroll: true }); }
      else if (c > S.k + 1) conseil('Pas si vite\u00a0! Suis la ligne d’arrêt en arrêt, sans en sauter.', b);
    },
    // le doigt (ou la souris appuyée) glisse le long de la ligne : chaque arrêt atteint compte
    glisse: function (ev, d) {
      if (jeu.gagnee || !(ev.buttons || ev.pointerType === 'touch')) return;
      var a = $('.arret[data-l="' + d.cible + '"][data-c="' + (jeu.S.k + 1) + '"] .zone'); if (!a) return;
      var r = a.getBoundingClientRect(), dx = ev.clientX - (r.left + r.width / 2), dy = ev.clientY - (r.top + r.height / 2), lim = Math.max(16, r.width * 0.32);
      if (dx * dx + dy * dy < lim * lim) this.avance(d);
    },
    solution: function (d) {
      var autre = d.cible === 0 ? 1 : 0;
      return { bon: ['.arret[data-l="' + d.cible + '"][data-c="' + (jeu.S.k + 1) + '"]'], faux: jeu.S.k === 0 ? ['.arret[data-l="' + autre + '"][data-c="1"]'] : null };
    }
  };

  /* ───────── arrets : rouler, compter les arrêts, descendre au bon ───────── */
  var NOMBRES = ['', 'Un', 'Deux', 'Trois', 'Quatre', 'Cinq', 'Six'];
  T.arrets = {
    debut: function (d) {
      jeu.S = { k: 0 };
      bas.innerHTML = '<div class="commandes"><button type="button" class="btn gros" id="rouler"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 12h14M12 5l7 7-7 7" fill="none"/></svg><span>Rouler</span></button>' +
        '<button type="button" class="btn or gros" id="descendre"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M6 21V4h12v17M4 21h16M14.5 12.5h.01" fill="none"/></svg><span>Descendre</span></button></div>';
      this.rendre(d);
    },
    rendre: function (d) {
      var H = jeu.haut, n = d.total, W = H ? 420 : 760, HT = H ? 740 : 300, s = '', S = jeu.S, i;
      function X(i) { return H ? 150 : 60 + i * (640 / n); }
      function Y(i) { return H ? 50 + i * (640 / n) : 170; }
      s += '<path d="M' + X(0) + ' ' + Y(0) + ' L' + X(n) + ' ' + Y(n) + '" stroke="#fffdf6" stroke-width="22" stroke-linecap="round"/><path d="M' + X(0) + ' ' + Y(0) + ' L' + X(n) + ' ' + Y(n) + '" stroke="' + d.coul.c + '" stroke-width="13" stroke-linecap="round"/>';
      for (i = 0; i <= n; i++) {
        s += '<circle cx="' + X(i) + '" cy="' + Y(i) + '" r="' + (i ? 15 : 10) + '" fill="' + (i && i <= S.k ? d.coul.c : '#fffdf6') + '" stroke="#3b3350" stroke-width="4"/>';
        if (i) s += D.place(H ? X(i) + 70 : X(i) - 32, H ? Y(i) - 32 : Y(i) - 130, 0.64, D.dedans(d.icones[i - 1].id));
        if (i && d.voix && i <= S.k) s += '<text class="compte" x="' + (H ? X(i) + 180 : X(i)) + '" y="' + (H ? Y(i) + 14 : Y(i) + 92) + '" text-anchor="middle">' + i + '</text>';
      }
      s += '<g id="rameG" style="transform:translate(' + (X(S.k) - 42) + 'px,' + (Y(S.k) - 44) + 'px)">' + D.place(0, 0, 0.84, D.dedans('rame', { coul: d.coul.c })) + '</g>';
      scene.innerHTML = '<div class="plan arrets' + (H ? ' haut' : '') + '">' + D.svg(s, '0 0 ' + W + ' ' + HT, ' class="plansvg"') + '</div>';
      this.X = X; this.Y = Y;
    },
    clic: function (b, d) {
      if (jeu.gagnee || jeu.bloque) return;
      var S = jeu.S, moi = this;
      if (b.id === 'rouler') {
        S.k++; sons.roule(); jeu.bloque = true;
        var g = $('#rameG'); if (g) g.style.transform = 'translate(' + (this.X(S.k) - 42) + 'px,' + (this.Y(S.k) - 44) + 'px)';
        plusTard(function () {
          jeu.bloque = false; moi.rendre(d); sons.ding();
          if (d.voix) dire(NOMBRES[S.k] + '.');
          if (S.k >= d.total && d.n !== d.total) { jeu.bloque = true; faute('Terminus\u00a0! On a dépassé le ' + M.ORD[d.n] + ' arrêt. On recommence.', $('#rouler')); plusTard(function () { S.k = 0; jeu.bloque = false; moi.rendre(d); }, 1800); }
        }, CALME.matches ? 60 : 620);
      } else if (b.id === 'descendre') {
        if (S.k === d.n) { gagne($('#rameG')); return; }
        if (S.k === 0) { faute('On n’est pas encore parti\u00a0! Appuie d’abord sur la flèche pour rouler.', b); return; }
        jeu.bloque = true;
        faute('Tu es descendu au ' + M.ORD[S.k] + ' arrêt. Il fallait descendre au ' + M.ORD[d.n] + '. On recommence\u00a0: compte bien\u00a0!', b);
        plusTard(function () { S.k = 0; jeu.bloque = false; moi.rendre(d); }, 1800);
      }
    },
    solution: function (d) { var S = jeu.S; return { bon: [S.k < d.n ? '#rouler' : '#descendre'], faux: S.k === 0 ? ['#descendre'] : null, attendre: 750 }; }
  };

  /* ───────── wagons : un voyageur par siège, autant que de sièges ───────── */
  T.wagons = {
    debut: function (d) {
      var places = d.deja.map(function (a) { return { fixe: a }; }), i;
      for (i = d.deja.length; i < d.sieges; i++) places.push(null);
      // les sièges déjà pris sont mélangés avec les vides, toujours de la même façon pour un même défi
      var ordre = places.map(function (x, k) { return k; }).sort(function (a, b) { return ((a * 7 + d.sieges * 3) % 5) - ((b * 7 + d.sieges * 3) % 5) || a - b; });
      jeu.S = { places: ordre.map(function (k) { return places[k]; }) };
      this.rendre(d);
    },
    rendre: function (d, garde) {
      var S = jeu.S;
      scene.innerHTML = '<div class="wagon" style="--c:' + d.coul.c + '" data-n="' + d.sieges + '"><div class="toit"></div><div class="sieges">' + S.places.map(function (p, k) {
        if (p && p.fixe) return '<span class="siege pris fixe">' + D.un(p.fixe) + '</span>';
        if (p) return '<button type="button" class="siege pris" data-p="' + k + '" aria-label="Siège ' + (k + 1) + ' : faire redescendre le voyageur">' + D.un(d.quai[p.q]) + '</button>';
        return '<span class="siege vide" aria-label="Siège vide"></span>';
      }).join('') + '</div><div class="roues"><i></i><i></i></div></div>';
      var assis = {}; S.places.forEach(function (p) { if (p && p.q !== undefined) assis[p.q] = 1; });
      bas.innerHTML = '<div class="quaiv">' + d.quai.map(function (a, q) { return '<button type="button" class="voy' + (assis[q] ? ' parti' : '') + '" data-q="' + q + '"' + (assis[q] ? ' disabled aria-hidden="true"' : '') + ' aria-label="Voyageur ' + (q + 1) + '">' + D.un(a) + '</button>'; }).join('') + '</div>' +
        '<button type="button" class="btn gros" id="depart"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 12h14M12 5l7 7-7 7" fill="none"/></svg><span>Départ</span></button>';
      if (garde) { var f = $(garde); if (f && !f.disabled) f.focus({ preventScroll: true }); }
    },
    clic: function (b, d) {
      if (jeu.gagnee) return;
      var S = jeu.S, vide = S.places.indexOf(null), libres = S.places.filter(function (p) { return !p; }).length;
      if (b.classList.contains('voy')) {
        if (vide < 0) { faute('Le wagon est plein\u00a0! Un seul voyageur par siège.', b); return; }
        S.places[vide] = { q: +b.dataset.q }; sons.pose(); this.rendre(d, '.voy:not(.parti)'); pop($$('.siege', scene)[vide]);
      } else if (b.classList.contains('siege')) {
        S.places[+b.dataset.p] = null; sons.retour(); this.rendre(d, '.voy[data-q="' + 0 + '"]');
      } else if (b.id === 'depart') {
        if (libres) { faute(libres === 1 ? 'Il reste un siège vide. Un voyageur par siège\u00a0!' : 'Il reste ' + libres + ' sièges vides. Un voyageur par siège\u00a0!', $('.wagon')); return; }
        sons.ding(); $('.wagon').classList.add('part'); gagne($('.wagon'));
      }
    },
    solution: function () {
      var plein = jeu.S.places.indexOf(null) < 0;
      return plein ? { bon: ['#depart'], faux: ['.voy:not(.parti)'] } : { bon: ['.voy:not(.parti)'], faux: ['#depart'] };
    }
  };

  /* ───────── station : toucher la bonne station du plan ───────── */
  T.station = {
    debut: function (d) { bas.dataset.vide = '1'; this.rendre(d); },
    rendre: function (d) { scene.innerHTML = vuePlan(d, { boutons: true, marque: (d.marque || []).concat(jeu.gagnee ? d.bons : []) }); },
    clic: function (b, d) {
      if (jeu.gagnee || !b.classList.contains('st')) return;
      var s = +b.dataset.s;
      if (d.bons.indexOf(s) >= 0) { sons.ding(); b.classList.add('pris'); gagne(b); }
      else faute('Ça, c’est la station ' + d.R.st[s].nom + '. ' + d.aide, b);
    },
    solution: function (d) { var faux = d.R.st.filter(function (s) { return d.bons.indexOf(s.id) < 0 && (d.marque || []).indexOf(s.id) < 0; })[0]; return { bon: ['.st[data-s="' + d.bons[0] + '"]'], faux: ['.st[data-s="' + faux.id + '"]'] }; }
  };

  /* ───────── trajet : construire son itinéraire de station en station ───────── */
  T.trajet = {
    debut: function (d) {
      jeu.S = { ch: [d.de] };
      this.rendre(d);
    },
    rendre: function (d, garde) {
      var S = jeu.S, m = M.mesure(d.R, S.ch, d.coupe);
      bas.innerHTML = '<div class="etat"><span class="legende"><i class="de">D</i>' + d.R.st[d.de].nom + '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 12h14M12 5l7 7-7 7" fill="none"/></svg><i class="vers">A</i>' + d.R.st[d.vers].nom + '</span>' +
        '<span class="compteurs"><b' + (d.but === 'pas' || d.but === 'via' ? ' class="vise"' : '') + '>' + pl(m.pas, 'arrêt') + '</b><b' + (d.but === 'chg' || d.but === 'tot' ? ' class="vise"' : '') + '>' + pl(m.chg, 'changement') + '</b>' + (d.min ? '<b class="vise"' + (d.pen ? ' title="sans les changements"' : '') + '>' + m.min + '\u00a0min</b>' : '') + '</span>' +
        '<button type="button" class="btn clair petit" id="annuler"' + (S.ch.length < 2 || jeu.gagnee ? ' disabled' : '') + '>Effacer</button></div>';
      scene.innerHTML = vuePlan(d, { boutons: true, chemin: S.ch, de: d.de, vers: d.vers, via: d.via, min: d.min, coupe: d.coupe });
      if (garde !== undefined) { var f = $('.st[data-s="' + garde + '"]', scene); if (f) f.focus({ preventScroll: true }); }
    },
    clic: function (b, d) {
      if (jeu.gagnee || jeu.bloque) return;
      var S = jeu.S, ch = S.ch, bout = ch[ch.length - 1], moi = this;
      if (b.id === 'annuler') { if (ch.length > 1) { ch.pop(); sons.retour(); this.rendre(d); var a = $('#annuler'); if (a && !a.disabled) a.focus({ preventScroll: true }); } return; }
      if (!b.classList.contains('st')) return;
      var s = +b.dataset.s, k = ch.indexOf(s), e = M.entre(d.R, bout, s);
      if (k >= 0) {                                  // une station déjà choisie : on revient jusqu'à elle (ou d'un pas si c'est la dernière)
        if (k === ch.length - 1) { if (ch.length > 1) ch.pop(); } else ch.length = k + 1;
        sons.retour(); this.rendre(d, ch[ch.length - 1]); return;
      }
      if (e >= 0 && e === d.coupe) { conseil('La voie est coupée ici\u00a0: impossible de passer. Cherche un détour\u00a0!', b); return; }
      if (e < 0) { conseil('Avance de station en station\u00a0: touche une station voisine de ' + d.R.st[bout].nom + ', sur une ligne qui y passe.', b); return; }
      ch.push(s); sons.pas(); this.rendre(d, s);
      if (s !== d.vers) return;
      var j = M.jugeTrajet(d, ch);
      if (j.ok) { sons.ding(); gagne($('.st.vers', scene)); this.rendre(d); btnSuite.focus({ preventScroll: true }); return; }
      jeu.bloque = true; faute(j.pourquoi, $('.plan', scene));
      plusTard(function () { jeu.bloque = false; S.ch = [d.de]; moi.rendre(d, d.de); }, 2200);
    },
    solution: function (d) {
      var ch = jeu.S.ch, i, prefixe = true, r = {};
      for (i = 0; i < ch.length; i++) if (ch[i] !== d.sol[i]) prefixe = false;
      r.bon = [prefixe ? '.st[data-s="' + d.sol[ch.length] + '"]' : '#annuler'];
      if (ch.length === 1) {
        var loin = d.R.st.filter(function (s) { return s.id !== d.de && M.entre(d.R, d.de, s.id) < 0; })[0];
        r.faux = ['.st[data-s="' + loin.id + '"]'];
        if (d.mauvais) r.detour = d.mauvais.slice(1).map(function (s) { return '.st[data-s="' + s + '"]'; });
      }
      return r;
    }
  };

  /* ───────── panier : préparer les billets ───────── */
  T.panier = {
    debut: function (d) {
      jeu.S = { n: d.articles.map(function () { return 0; }) };
      bas.innerHTML = '<button type="button" class="btn gros" id="valider">Valider</button>';
      this.rendre(d);
    },
    rendre: function (d, garde) {
      var S = jeu.S, v = M.panierVaut(d, S.n);
      scene.innerHTML = '<div class="panier">' + (d.fam ? famille(d.fam, d.demande.adulte, d.demande.enfant) : '<div class="classe" role="img" aria-label="' + d.classe + ' enfants">' + D.un('ecole') + '<b>' + d.classe + ' enfants</b></div>') +
        '<div class="rayons">' + d.articles.map(function (a, i) {
          return '<div class="rayon">' + img('ticket', { coul: a.id === 'adulte' ? '#ffd0b0' : a.id === 'carnet' ? '#cfeeff' : '#fff3c4' }) + '<span class="nom">' + a.nom + '</span><b class="prix">' + a.prix + '\u00a0€</b>' +
            '<span class="pas"><button type="button" class="moins" data-i="' + i + '" aria-label="Un ' + attr(a.nom.toLowerCase()) + ' de moins"' + (S.n[i] <= 0 ? ' disabled' : '') + '>−</button><output aria-label="' + attr(a.nom) + ' : ' + S.n[i] + '">' + S.n[i] + '</output>' +
            '<button type="button" class="plus" data-i="' + i + '" aria-label="Un ' + attr(a.nom.toLowerCase()) + ' de plus"' + (S.n[i] >= a.max ? ' disabled' : '') + '>+</button></span></div>';
        }).join('') + '</div><p class="total">Total\u00a0: <b>' + v.cout + '\u00a0€</b></p></div>';
      if (garde) { var f = $(garde, scene); if (f && !f.disabled) f.focus({ preventScroll: true }); else { f = $('.plus:not(:disabled), .moins:not(:disabled)', scene); if (f) f.focus({ preventScroll: true }); } }
    },
    clic: function (b, d) {
      if (jeu.gagnee) return;
      var S = jeu.S, i = +b.dataset.i;
      if (b.classList.contains('plus')) { S.n[i]++; sons.plop(); this.rendre(d, '.plus[data-i="' + i + '"]'); return; }
      if (b.classList.contains('moins')) { S.n[i]--; sons.retour(); this.rendre(d, '.moins[data-i="' + i + '"]'); return; }
      if (b.id !== 'valider') return;
      var v = M.panierVaut(d, S.n), m = M.panierMin(d), dm = d.demande;
      if (v.enfant < dm.enfant) faute('Il manque des billets enfant\u00a0: il en faut ' + dm.enfant + ' en tout.', b);
      else if (v.adulte < dm.adulte) faute('Il manque des billets adulte\u00a0: il en faut ' + dm.adulte + '.', b);
      else if (v.enfant > dm.enfant) faute('Il y a trop de billets enfant\u00a0: il en faut ' + dm.enfant + ', pas plus.', b);
      else if (v.adulte > dm.adulte) faute('Il y a trop de billets adulte\u00a0: il en faut ' + dm.adulte + ', pas plus.', b);
      else if (v.cout > m.cout) faute('Le compte est bon, mais on peut payer moins cher\u00a0: ' + m.cout + '\u00a0€ au lieu de ' + v.cout + '\u00a0€. Pense au carnet\u00a0!', b);
      else { sons.bip(); gagne($('.total', scene)); $$('button', scene).forEach(function (x) { x.disabled = true; }); }
    },
    solution: function (d) {
      var m = M.panierMin(d), S = jeu.S, i;
      for (i = 0; i < m.n.length; i++) { if (S.n[i] < m.n[i]) return { bon: ['.plus[data-i="' + i + '"]'] }; if (S.n[i] > m.n[i]) return { bon: ['.moins[data-i="' + i + '"]'] }; }
      return { bon: ['#valider'] };
    },
    solutionDebut: function () { return { faux: ['#valider'] }; }
  };

  /* ───────── batir : poser sa ligne, de case en case, avec un budget de rails ───────── */
  T.batir = {
    debut: function (d) {
      jeu.S = { ch: [d.depot.slice()], prevenu: false };
      this.rendre(d);
    },
    rendre: function (d, garde) {
      var S = jeu.S, H = jeu.haut, W = H ? 420 : 620, HT = H ? 620 : 420, s = '', x, y, ch = S.ch, rails = ch.length - 1, j = M.jugeBatir(d, ch), sur = {}, i;
      function X(x, y) { return H ? 10 + y * 100 : 10 + x * 100; }
      function Y(x, y) { return H ? 10 + x * 100 : 10 + y * 100; }
      ch.forEach(function (c, k) { sur[c[0] + ',' + c[1]] = k + 1; });
      s += '<rect x="2" y="2" width="' + (W - 4) + '" height="' + (HT - 4) + '" rx="22" fill="#cfeab5" stroke="#3b914b" stroke-width="4"/>';
      for (x = 0; x < d.W; x++) for (y = 0; y < d.H; y++) {
        var lac = d.lacs.some(function (c) { return c[0] === x && c[1] === y; }), lieu = d.lieux.filter(function (l) { return l.x === x && l.y === y; })[0], depot = d.depot[0] === x && d.depot[1] === y, k = sur[x + ',' + y], px = X(x, y), py = Y(x, y);
        if (lac) { s += '<g class="lac"><rect x="' + (px + 5) + '" y="' + (py + 5) + '" width="90" height="90" rx="26" fill="#7cc4f2" stroke="#2f86d6" stroke-width="4"/><path d="M' + (px + 22) + ' ' + (py + 44) + ' q9 -8 18 0 t18 0 t18 0 M' + (px + 22) + ' ' + (py + 64) + ' q9 -8 18 0 t18 0 t18 0" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round"/></g>'; continue; }
        s += '<g class="case' + (k ? ' pose' : '') + (k === ch.length ? ' bout' : '') + (lieu ? ' lieu' : '') + (lieu && k ? ' relie' : '') + '" data-x="' + x + '" data-y="' + y + '" role="button" tabindex="0" aria-label="Case ' + (x + 1) + ', ' + (y + 1) + (depot ? ' : le dépôt' : lieu ? ' : ' + attr(lieu.le) : '') + (k ? ' (rails posés)' : '') + '">' +
          '<rect class="zone" x="' + (px + 5) + '" y="' + (py + 5) + '" width="90" height="90" rx="18"/>' + (depot ? D.place(px + 14, py + 14, 0.72, D.dedans('depot')) : lieu ? D.place(px + 16, py + 12, 0.68, D.dedans(lieu.id)) : '') + '</g>';
      }
      if (ch.length > 1) {
        var p = ch.map(function (c, k) { return (k ? 'L' : 'M') + (X(c[0], c[1]) + 50) + ' ' + (Y(c[0], c[1]) + (sur[c[0] + ',' + c[1]] && k === 0 ? 50 : 50)); }).join(' ');
        s += '<path class="ballast" d="' + p + '"/><path class="rails" d="' + p + '"/>';
      }
      var b = ch[ch.length - 1];
      if (ch.length > 1 && !d.lieux.some(function (l) { return l.x === b[0] && l.y === b[1]; })) s += '<g class="tetel">' + D.place(X(b[0], b[1]) + 30, Y(b[0], b[1]) + 52, 0.4, D.dedans('rame', { coul: '#e5484d' })) + '</g>';
      scene.innerHTML = '<div class="plan batir' + (H ? ' haut' : '') + '">' + D.svg(s, '0 0 ' + W + ' ' + HT, ' class="plansvg"') + '</div>';
      var pts = ''; for (i = 0; i < d.budget; i++) pts += '<i class="' + (i < rails ? 'ok' : '') + '"></i>';
      bas.innerHTML = '<div class="etat"><span class="budget"><b>Rails\u00a0: ' + rails + ' / ' + d.budget + '</b><span class="fil">' + pts + '</span></span>' +
        '<span class="lieux">' + d.lieux.map(function (l) { return '<i class="' + (sur[l.x + ',' + l.y] ? 'ok' : '') + '">' + D.un(l.id) + '</i>'; }).join('') + '</span>' +
        '<button type="button" class="btn clair petit" id="annuler"' + (ch.length < 2 || jeu.gagnee ? ' disabled' : '') + '>Effacer</button><button type="button" class="btn clair petit" id="tout"' + (ch.length < 2 || jeu.gagnee ? ' disabled' : '') + '>Tout effacer</button></div>';
      if (garde) { var f = $(garde); if (f && !f.disabled) f.focus({ preventScroll: true }); }
      return j;
    },
    clic: function (b, d) {
      if (jeu.gagnee) return;
      var S = jeu.S, ch = S.ch, bout = ch[ch.length - 1];
      if (b.id === 'annuler') { if (ch.length > 1) { ch.pop(); sons.retour(); this.rendre(d, '#annuler'); } return; }
      if (b.id === 'tout') { S.ch = [d.depot.slice()]; sons.retour(); this.rendre(d); return; }
      if (!b.classList.contains('case')) return;
      var x = +b.dataset.x, y = +b.dataset.y, moi = '.case[data-x="' + x + '"][data-y="' + y + '"]', k = -1;
      ch.forEach(function (c, i) { if (c[0] === x && c[1] === y) k = i; });
      if (k === ch.length - 1) { if (ch.length > 1) { ch.pop(); sons.retour(); this.rendre(d, moi); } return; }
      if (k >= 0) { conseil('La ligne ne repasse pas deux fois au même endroit. Pour revenir en arrière, touche le bout de la ligne.', b); return; }
      if (Math.abs(x - bout[0]) + Math.abs(y - bout[1]) !== 1) { conseil('Pose les rails de case en case, à partir du bout de la ligne.', b); return; }
      if (ch.length - 1 >= d.budget) { conseil('Tu n’as plus de rails\u00a0! Efface des rails et cherche un tracé plus court.', b); return; }
      ch.push([x, y]); sons.pose();
      var j = this.rendre(d, moi);
      if (j.ok) { sons.ding(); gagne($(moi)); this.rendre(d); btnSuite.focus({ preventScroll: true }); return; }
      if (j.rails >= d.budget && j.manque.length) faute('Plus de rails, et il manque encore ' + j.manque.map(function (l) { return l.le; }).join(' et ') + '. Efface des rails et cherche un tracé plus malin\u00a0!', $('.budget'));
    },
    solution: function (d) {
      var ch = jeu.S.ch, i, prefixe = ch.length <= d.sol.length, r = {};
      for (i = 0; i < ch.length && prefixe; i++) if (ch[i][0] !== d.sol[i][0] || ch[i][1] !== d.sol[i][1]) prefixe = false;
      r.bon = [prefixe ? '.case[data-x="' + d.sol[ch.length][0] + '"][data-y="' + d.sol[ch.length][1] + '"]' : '#annuler'];
      if (ch.length === 1) {
        var loin = null, x, y;
        for (x = 0; x < d.W && !loin; x++) for (y = 0; y < d.H && !loin; y++) if (Math.abs(x - d.depot[0]) + Math.abs(y - d.depot[1]) > 1 && !d.lacs.some(function (c) { return c[0] === x && c[1] === y; })) loin = [x, y];
        r.faux = ['.case[data-x="' + loin[0] + '"][data-y="' + loin[1] + '"]'];
      }
      return r;
    }
  };

  /* ───────── regul : espacer les rames de la ligne en boucle ───────── */
  var TOUR_MS = PRESSE ? 380 : 1150;
  T.regul = {
    debut: function (d) {
      jeu.S = { sim: M.regulDebut(d), ret: d.pos.map(function () { return false; }), marche: true };
      bas.innerHTML = '<div class="etat"><span class="jauge"><b>Rames bien espacées</b><span class="fil" id="calme"></span></span><span class="cible">Écart voulu\u00a0: <b>' + (d.N / d.K) + ' stations</b> entre deux rames</span></div>';
      this.rendre(d);
      this.attendre(d);
    },
    attendre: function (d) { var moi = this; setTimeout(function (t) { if (t === tour && jeu.d === d && !jeu.gagnee) moi.tour(d); }, TOUR_MS, tour); },
    rendre: function (d) {
      var s = '', i, N = d.N, R0 = 190;
      s += '<circle cx="250" cy="250" r="' + R0 + '" fill="none" stroke="#fffdf6" stroke-width="30"/><circle cx="250" cy="250" r="' + R0 + '" fill="none" stroke="#b3adc2" stroke-width="12"/>';
      for (i = 0; i < N; i++) { var a = i * 2 * Math.PI / N; s += '<circle class="gare" data-g="' + i + '" cx="' + (250 + R0 * Math.sin(a)).toFixed(1) + '" cy="' + (250 - R0 * Math.cos(a)).toFixed(1) + '" r="9"/>'; }
      s += D.place(196, 176, 1.08, D.tete(jeu.gagnee ? 'joie' : ''));
      s += '<path class="sens" d="M196 318 Q250 344 304 318 M292 312 L305 318 L296 330" fill="none"/>';
      for (i = 0; i < d.K; i++) {
        s += '<g class="tourne" data-r="' + i + '"><g class="droit"><g class="rame" data-r="' + i + '" role="button" tabindex="0" aria-pressed="false">' +
          '<circle class="zone" cx="250" cy="60" r="42"/><circle class="corps" cx="250" cy="60" r="28" fill="' + d.couls[i].c + '"/><rect x="236" y="47" width="28" height="13" rx="4" fill="#cfeeff" stroke="#3b3350" stroke-width="2.4"/><circle cx="240" cy="72" r="3.4" fill="#fff7c2"/><circle cx="260" cy="72" r="3.4" fill="#fff7c2"/>' +
          '<g class="pause"><circle cx="250" cy="60" r="20" fill="#fff" stroke="#e5484d" stroke-width="5"/><path d="M244 51 v18 M256 51 v18" stroke="#e5484d" stroke-width="6" stroke-linecap="round"/></g>' +
          '<g class="longue"><circle cx="278" cy="34" r="14" fill="#ffc93c" stroke="#3b3350" stroke-width="3"/><path d="M278 26 v9 M278 41 v.5" stroke="#3b3350" stroke-width="4.5" stroke-linecap="round"/></g></g></g></g>';
      }
      scene.innerHTML = '<div class="plan regul">' + D.svg(s, '0 0 500 500', ' class="plansvg"') + '</div>';
      this.maj(d, true);
    },
    maj: function (d, net) {
      var S = jeu.S, e = M.regulEcarts(d, S.sim), cible = d.N / d.K, i, k;
      $$('.gare', scene).forEach(function (g) { g.setAttribute('class', 'gare'); });
      for (i = 0; i < d.K; i++) {
        var g = $('.tourne[data-r="' + i + '"]', scene), dr = $('.droit', g), b = $('.rame', g), ang = S.sim.pos[i] * 360 / d.N, arret = M.regulArret(d, i, S.sim.t);
        if (net) { g.style.transition = 'none'; dr.style.transition = 'none'; }
        g.style.transform = 'rotate(' + ang + 'deg)'; dr.style.transform = 'rotate(' + (-ang) + 'deg)';
        if (net) { void g.getBoundingClientRect(); g.style.transition = ''; dr.style.transition = ''; }
        b.setAttribute('aria-pressed', S.ret[i] ? 'true' : 'false');
        b.setAttribute('class', 'rame' + (S.ret[i] ? ' retenue' : '') + (arret ? ' arretee' : ''));
        b.setAttribute('aria-label', 'Rame ' + d.couls[i].id + (S.ret[i] ? ', retenue en station' : ', en route') + (arret ? ', arrêt prolongé' : '') + '. Écart devant : ' + e[i] + ' stations');
        for (k = 1; k < e[i]; k++) { var q = $('.gare[data-g="' + ((S.sim.pos[i] + k) % d.N) + '"]', scene); if (q) q.setAttribute('class', 'gare ' + (e[i] === cible ? 'bon' : e[i] < cible ? 'court' : 'long')); }
      }
      var c = ''; for (i = 0; i < d.tenir; i++) c += '<i class="' + (i < S.sim.calme ? 'ok' : '') + '"></i>';
      if ($('#calme')) $('#calme').innerHTML = c;
    },
    tour: function (d) {
      var S = jeu.S, moi = this;
      var N = M.regulTour(d, S.sim, S.ret);
      S.sim = N; sons.tic(); this.maj(d);
      if (N.faute) {
        faute('Aïe\u00a0! Deux rames se sont rattrapées. On remet les rames au départ\u00a0: retiens plus tôt celle qui suit de trop près.', $('.plan', scene));
        setTimeout(function (t) { if (t !== tour || jeu.d !== d) return; S.sim = M.regulDebut(d); S.ret = d.pos.map(function () { return false; }); moi.maj(d, true); moi.attendre(d); }, PRESSE ? 500 : 2400, tour);
        return;
      }
      if (N.gagne) { gagne($('.plan', scene)); return; }
      this.attendre(d);
    },
    clic: function (b, d) {
      if (jeu.gagnee || !b.classList.contains('rame')) return;
      var i = +b.dataset.r, S = jeu.S;
      S.ret[i] = !S.ret[i]; if (S.ret[i]) sons.retour(); else sons.pas();
      this.maj(d);
    },
    solution: function (d) {
      var S = jeu.S, veut = M.regulConseil(d, S.sim), bon = [];
      veut.forEach(function (v, i) { if (v !== S.ret[i]) bon.push('.rame[data-r="' + i + '"]'); });
      return { bon: bon, attendre: TOUR_MS, regul: true, t: S.sim.t };
    }
  };

  /* ───────── la fête ───────── */
  function feter() {
    toutArreter();
    var m = jeu.m, deja = estFait(m), paquet = '', offert = false, nb, raison, suivant = -1, e = jeu.erreurs === 0 ? 3 : jeu.erreurs <= 3 ? 2 : 1, avant = grade().rang;
    if (!deja) { if (joueur()) JR.resultat(jeu.erreurs <= 2); memo.fait[age].push(m.id); }
    memo.etoiles[age][m.id] = Math.max(e, memo.etoiles[age][m.id] || 0);
    nb = memo.fait[age].length;
    // tous les trois voyages réussis : un paquet de cartes, une seule fois par palier et par âge
    raison = 'metro-' + age + '-' + Math.floor(nb / 3);
    if (!deja && nb % 3 === 0 && !memo.paquets[raison]) {
      var demande = false;
      try { if (window.Paquet && window.Paquet.donner) { paquet = window.Paquet.donner(age === 4 ? '4' : '7', raison) || ''; demande = true; } } catch (err) { paquet = ''; }
      memo.paquets[raison] = demande ? 1 : 0; offert = true;
    }
    noter();
    missions.forEach(function (x, i) { if (suivant < 0 && !estFait(x) && ouvert(i)) suivant = i; });
    var tout = nb === missions.length && !deja, g = grade(), promu = !deja && g.rang > avant;
    var titre = tout ? 'Tout Bellefeuille t’applaudit\u00a0!' : 'Voyage réussi\u00a0!';
    var med = e === 3 ? 'ticketOr' : e === 2 ? 'ticketArgent' : 'ticketBronze', nomMed = e === 3 ? 'd’or' : e === 2 ? 'd’argent' : 'de bronze';
    $('#fete').innerHTML = '<div class="carton' + (offert ? ' garni' : '') + '"><div class="haut"><div class="chef">' + D.svg(D.pistache('joie'), '0 0 100 150') + '</div><div class="recompense" role="img" aria-label="Ticket ' + nomMed + '">' + D.un(med) + '</div></div>' +
      '<h2>' + titre + '</h2>' + (promu ? '<p class="promu">Tu deviens <b>' + g.nom + '</b>\u00a0!</p>' : '') + '<p class="retenir"><b>À retenir\u00a0:</b> ' + m.retenir + '</p>' +
      (offert ? '<div class="cadeau"><span class="cartes" aria-hidden="true"><i></i><i></i><i></i></span><p><b>' + nb + ' voyages réussis\u00a0!</b>' +
        (paquet ? ' Tu gagnes un paquet de cartes.</p><a class="btn or" href="' + paquet + '">Ouvrir mon paquet</a>' : ' Quel beau travail\u00a0!</p>') + '</div>' : '') +
      '<div class="suite">' + (suivant >= 0 ? '<button type="button" class="btn" id="suivant">Voyage suivant</button>' : '') + '<button type="button" class="btn clair" id="encore">Rejouer</button><button type="button" class="btn clair" id="versReseau">Mes voyages</button></div></div>';
    montrer('fete');
    sons.bravo();
    var r = $('#fete .carton').getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + 40, 26);
    direHors('Bravo\u00a0! ' + titre + ' Tu gagnes le ticket ' + nomMed + '.' + (promu ? ' Tu deviens ' + g.nom + '\u00a0!' : '') + ' À retenir\u00a0: ' + m.retenir + (offert && paquet ? ' Et tu gagnes un paquet de cartes\u00a0!' : '') + (age === 4 && suivant >= 0 ? ' Touche le bouton rouge pour continuer.' : ''));
    if ($('#suivant')) $('#suivant').addEventListener('click', function () { audio(); lancer(suivant); });
    $('#encore').addEventListener('click', function () { audio(); lancer(jeu.k); });
    $('#versReseau').addEventListener('click', function () { audio(); reseau(m.id); });
    var b = $('#suivant') || $('#versReseau'); if (b) b.focus({ preventScroll: true });
  }

  /* ───────── les boutons de toujours ───────── */
  $('#age4').addEventListener('click', function () { audio(); choisirAge(serieDe(4)); });
  $('#age7').addEventListener('click', function () { audio(); choisirAge(serieDe(7)); });
  [['#plusFacile', -1], ['#plusDifficile', 1]].forEach(function (z) { $(z[0]).addEventListener('click', function () { var s = SERIES[SERIES.indexOf(age) + z[1]]; if (s) { audio(); sons.pose(); choisirAge(s); } }); });
  bas.addEventListener('mousedown', function (ev) { if (ev.target.closest && ev.target.closest('.touche')) ev.preventDefault(); });   // la souris ne prend pas le curseur : Entrée valide toujours
  $('#voyages').addEventListener('click', function (ev) { var b = ev.target.closest && ev.target.closest('.mission'); if (!b || b.disabled) return; audio(); lancer(+b.getAttribute('data-i')); });
  $('#maison').addEventListener('click', function () { audio(); if (document.body.dataset.ecran === 'reseau') accueil(); else reseau(); });
  function redire() {
    if (document.body.dataset.ecran !== 'jeu') { audio(); dire(hors); return; }
    audio(); if (jeu.d) { dire(jeu.parle || texte.textContent); if (jeu.d.son && !jeu.gagnee) setTimeout(function (t) { if (t === tour) sons[jeu.d.son](); }, 2600, tour); }
  }
  $('#redire').addEventListener('click', redire); $('#tete').addEventListener('click', redire);
  btnSuite.addEventListener('click', function () { audio(); suite(); });
  function clic(ev) {
    if (!jeu.T || !jeu.d || !ev.target.closest) return;
    var b = ev.target.closest('button, [role="button"]'); if (!b || b.disabled) return;
    audio();
    if (jeu.T.clic) jeu.T.clic(b, jeu.d);
  }
  scene.addEventListener('click', clic); bas.addEventListener('click', clic);
  scene.addEventListener('pointermove', function (ev) { if (jeu.T && jeu.T.glisse && jeu.d) jeu.T.glisse(ev, jeu.d); });
  scene.addEventListener('pointerdown', function (ev) { if (jeu.T && jeu.T.glisse && jeu.d) { audio(); jeu.T.glisse(ev, jeu.d); } });
  document.addEventListener('keydown', function (ev) {
    var ecran = document.body.dataset.ecran;
    if (ev.key === 'Escape' && ecran !== 'accueil') { if (ecran === 'reseau') accueil(); else reseau(); return; }
    if (ecran !== 'jeu' || !jeu.T || !jeu.d) return;
    // le pavé de chiffres se tape aussi au clavier (Entrée sur une touche garde son sens de clic)
    if (jeu.T.clavier && !jeu.gagnee && !ev.ctrlKey && !ev.metaKey && !ev.altKey && !(ev.key === 'Enter' && ev.target.closest && ev.target.closest('button')) && jeu.T.clavier(ev.key, jeu.d)) { ev.preventDefault(); return; }
    // dans un dessin, Entrée ou Espace valent un clic
    var g = ev.target.closest && ev.target.closest('svg [role="button"]');
    if (g && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); if (ev.repeat) return; audio(); if (jeu.T.clic) jeu.T.clic(g, jeu.d); }
  });
  var redim = 0;
  window.addEventListener('resize', function () {
    clearTimeout(redim);
    redim = setTimeout(function () {
      if (document.body.dataset.ecran !== 'jeu' || !jeu.T || !jeu.d || !jeu.T.rendre) return;
      var h = estHaut(); if (h === jeu.haut) return;
      jeu.haut = h; jeu.T.rendre(jeu.d);
    }, 120);
  });
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('#son').addEventListener('click', function () { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else { audio(); sons.plop(); } });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { if (window.speechSynthesis) speechSynthesis.cancel(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });

  $('#reseau .chef').innerHTML = D.svg(D.tete('joie'));
  majSon();
  AccueilMetro({ sons: sons, note: note, audio: audio, dire: dire, bonjour: function () { direHors(BONJOUR); } });
  M.jeu = jeu; M.solution = function () { return jeu.T && jeu.T.solution ? jeu.T.solution(jeu.d) : null; };
  accueil();
  void sel;
})();
