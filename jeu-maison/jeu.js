// La maison des grands : le jeu. Les activités sont dans donnees.js, les dessins dans dessins.js.
// Ici : les écrans, le doigt, la souris et le clavier, les sons, la voix, et un petit moteur par sorte de manche
// (T.depose, T.relier, T.dose, T.geste, T.reglage, T.phrase, T.choix). Rien ne sort du navigateur.
(function () {
  'use strict';
  var M = window.Maison, D = window.Dessins, K = D.K;
  var $ = function (s, d) { return (d || document).querySelector(s); };
  var $$ = function (s, d) { return Array.prototype.slice.call((d || document).querySelectorAll(s)); };
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var TOUT = /[?&]tout\b/.test(location.search);            // ?tout : toutes les activités ouvertes (pour les parents pressés)
  var GRAINE = (/[?&]graine=(\d+)/.exec(location.search) || [])[1];   // ?graine=3 : toujours les mêmes tirages (pour les essais)
  var PRESSE = /[?&]presse\b/.test(location.search);       // ?presse : pas d'attente entre deux défis (pour les essais automatiques)
  var CLE = 'maison-v1';

  /* ───────── ce qu'on retient (dans ce navigateur seulement) ───────── */
  var memo = { fait: { 4: [], 7: [], 9: [] }, etoiles: { 4: {}, 7: {}, 9: {} }, defis: { 4: {}, 7: {}, 9: {} }, paquets: {}, muet: false };
  function connus(t, a) { var vus = {}; return (Array.isArray(t) ? t : []).filter(function (id) { var bon = !vus[id] && M.MISSIONS[a].some(function (m) { return m.id === id; }); vus[id] = 1; return bon; }); }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || '{}');
    if (lu && typeof lu === 'object') {
      if (lu.fait && typeof lu.fait === 'object') { memo.fait[4] = connus(lu.fait[4], 4); memo.fait[7] = connus(lu.fait[7], 7); memo.fait[9] = connus(lu.fait[9], 9); }
      [4, 7, 9].forEach(function (a) {
        var e = lu.etoiles && lu.etoiles[a], f = lu.defis && lu.defis[a];
        memo.fait[a].forEach(function (id) { var v = e && +e[id]; memo.etoiles[a][id] = v >= 1 && v <= 3 ? Math.round(v) : 1; if (f && typeof f === 'object' && f[id]) memo.defis[a][id] = 1; });
      });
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
    for (i = 0; i < k; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / k);
    var s = ctx.createBufferSource(), f = ctx.createBiquadFilter(), g = ctx.createGain(), t = ctx.currentTime + (quand || 0);
    s.buffer = b; f.type = 'bandpass'; f.frequency.value = freq; f.Q.value = 1.2; g.gain.value = vol || 0.12;
    s.connect(f); f.connect(g); g.connect(ctx.destination); s.start(t);
  }
  function cloche(f, quand, dur, vol) { note(f, quand, dur, 'sine', vol); note(f * 2.01, quand, dur * 0.7, 'sine', vol * 0.4); note(f * 3.02, quand, dur * 0.4, 'sine', vol * 0.2); }
  var sons = {
    tic: function () { note(1400, 0, 0.03, 'triangle', 0.05); },
    prend: function () { note(520, 0, 0.07, 'triangle', 0.1, 700); },
    pose: function () { note(240, 0, 0.09, 'triangle', 0.16, 150); souffle(0, 0.05, 1800, 0.08); },
    plop: function () { note(300, 0, 0.14, 'sine', 0.16, 620); },
    cran: function () { note(520, 0, 0.06, 'triangle', 0.1); note(780, 0.05, 0.06, 'triangle', 0.08); },
    eau: function () { note(900, 0, 0.16, 'sine', 0.1, 420); souffle(0.02, 0.16, 2400, 0.07); },
    croc: function () { souffle(0, 0.05, 900, 0.16); souffle(0.07, 0.05, 1200, 0.14); },
    tissu: function () { souffle(0, 0.22, 3200, 0.1); },
    oups: function () { note(392, 0, 0.16, 'sine', 0.09); note(330, 0.14, 0.24, 'sine', 0.09); },
    oui: function () { cloche(784, 0, 0.5, 0.1); cloche(1046.5, 0.1, 0.5, 0.1); cloche(1318.5, 0.2, 0.9, 0.1); },
    bravo: function () {
      var air = [[523.3, 1], [659.3, 1], [784, 1], [1046.5, 2], [880, 1], [1046.5, 1], [1174.7, 1], [1318.5, 3]], x = 0.05;
      air.forEach(function (k) { cloche(k[0], x, k[1] * 0.3, 0.1); note(k[0] / 2, x, k[1] * 0.2, 'triangle', 0.05); x += k[1] * 0.15; });
    }
  };
  var voix = null;
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
  }
  function pourVoix(t) { return String(t).replace(/<[^>]+>/g, '').replace(/[«»]/g, '').replace(/(\d+)°/g, '$1 degrés'); }
  function dire(txt) {
    jeu.parle = txt || '';
    if (memo.muet || !window.speechSynthesis || !txt) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(txt, pourVoix(txt)) : pourVoix(txt));
      u.lang = 'fr-FR'; u.rate = 0.92; u.pitch = 1.08; if (voix) u.voice = voix;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : les images suffisent */ }
  }

  /* ───────── petits outils ───────── */
  var minuteries = [], tour = 0;
  function plusTard(f, ms) { var t = tour, id = setTimeout(function () { if (t === tour) f(); }, PRESSE ? Math.min(ms, 120) : ms); minuteries.push(id); return id; }
  function toutArreter() {
    tour++; minuteries.forEach(clearTimeout); minuteries = []; if (window.speechSynthesis) speechSynthesis.cancel();
    finGlisse(); if (jeu.T && jeu.T.fin) jeu.T.fin(); jeu.T = null; jeu.bloque = false;
  }
  function n1(x) { return Math.round(x * 10) / 10; }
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
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function parId(t, id) { for (var i = 0; i < t.length; i++) if (t[i].id === id) return t[i]; return null; }
  // ranger k cases dans une boîte : le nombre de colonnes qui donne les plus grandes cases (r : hauteur / largeur voulue)
  function grille(boite, k, o) {
    o = o || {};
    var b = boite.getBoundingClientRect(), W = b.width, H = b.height, trou = o.trou === undefined ? 8 : o.trou, r = o.r || 1, mieux = null, c, l, w, h;
    for (c = 1; c <= k; c++) {
      if (o.cols && c !== o.cols) continue;
      l = Math.ceil(k / c); w = (W - trou * (c - 1)) / c; h = (H - trou * (l - 1)) / l;
      if (h > w * r * 1.25) h = w * r * 1.25; if (w > h / r * 1.25) w = h / r * 1.25;
      if (o.max && w > o.max) { h = h * o.max / w; w = o.max; }
      var note = Math.min(w, h / r) * (k % c ? 0.86 : 1) * (o.ligne && c === k && w >= 58 ? 1.6 : 1);
      if (!mieux || note > mieux.note + 0.5) mieux = { c: c, l: l, w: w, h: h, note: note };
    }
    if (!mieux || W < 10 || H < 10) return null;
    boite.style.setProperty('--cw', Math.floor(mieux.w) + 'px'); boite.style.setProperty('--ch', Math.floor(mieux.h) + 'px'); boite.style.setProperty('--cols', mieux.c); boite.style.setProperty('--ligs', mieux.l);
    return mieux;
  }
  var VALIDER = '<button type="button" class="btn vert" id="valider"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12.5l4.5 4.5L19 7.5" fill="none"/></svg><span>Valider</span></button>';

  /* ───────── les écrans ───────── */
  var age = 4, missions = M.MISSIONS[4];
  var jeu = { m: null, k: -1, i: 0, d: null, T: null, S: null, erreurs: 0, gagnee: false, bloque: false, rnd: Math.random, parle: '' };
  var scene = $('#scene'), bas = $('#bas'), texte = $('#texte'), btnSuite = $('#suite');
  function montrer(nom) {
    document.body.dataset.ecran = nom;
    ['accueil', 'foyer', 'jeu', 'fete', 'defis'].forEach(function (id) { $('#' + id).hidden = id !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#redire').hidden = nom !== 'jeu' && nom !== 'accueil' && age !== 4;   // l'accueil se réécoute, et à 4 ans la carte et la fête aussi
    $('#ou').hidden = nom !== 'jeu';
  }
  function estFait(m) { return memo.fait[age].indexOf(m.id) >= 0; }
  function ouvert() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer
  function grade() { var nb = memo.fait[age].length, r = Math.floor(nb / missions.length * 4); return { rang: r, nom: M.GRADES[age][r] }; }
  function guide() { return age === 4 ? 'noe' : 'mila'; }

  var BONJOUR = 'Bienvenue à la maison\u00a0! Joue avec Noé, ou avec Mila.';
  function accueil() {
    toutArreter(); jeu.d = null; hors = BONJOUR;
    [4, 7].forEach(function (a) { $('#age' + a + ' .ou').textContent = memo.fait[a].length + ' / ' + M.MISSIONS[a].length; });
    montrer('accueil');
  }
  // La série suit l'enfant : la porte ouvre la 4 ou la 7 ; la 9 s'ouvre quand le niveau est là, ou quand la 7 est finie.
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return memo.fait[a].length >= M.MISSIONS[a].length; }
  function serieDe(p) { return p === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && memo.fait[9].length) ? 9 : p; }
  var hors = '';                                       // ce qui se dit en dehors d'une manche : la carte, la fête
  function direHors(t) { hors = t; dire(t); }
  function choisirAge(a) {
    age = a; missions = M.MISSIONS[a]; document.body.dataset.age = a; document.body.dataset.serie = a;
    $('#plusFacile').hidden = a === 4; $('#plusDifficile').hidden = a === 9 || a === 7 && !(finie(7) || memo.fait[9].length || cran() >= 8.8);
    foyer(null, true);
    direHors(memo.fait[age].length ? (a === 4 ? hors : 'Choisis une activité.') : a === 4 ? 'Bienvenue dans la maison des grands\u00a0! Je suis Noé. Touche la première image.' : 'Bienvenue dans la maison des grands\u00a0! Je suis Mila. Choisis la première activité.');
  }
  function nbDefis() { return Object.keys(memo.defis[age]).length; }
  function foyer(nouveau, muet) {
    toutArreter(); jeu.d = null;
    var prochain = -1, g = grade();
    missions.forEach(function (m, i) { if (prochain < 0 && !estFait(m)) prochain = i; });
    $('#pieces').innerHTML = missions.map(function (m, i) {
      var fait = estFait(m), etat = fait ? 'fait' : i === prochain ? 'prochain' : ouvert(i) ? 'libre' : 'ferme', e = memo.etoiles[age][m.id] || 0, vrai = memo.defis[age][m.id];
      return '<button type="button" class="mission ' + etat + (nouveau === m.id ? ' nouveau' : '') + '" data-i="' + i + '"' + (etat === 'ferme' ? ' disabled' : '') + ' style="--teinte:' + m.teinte + '"' +
        ' aria-label="' + (i + 1) + '. ' + attr(m.nom) + (fait ? ' (réussie, ' + e + ' étoile' + (e > 1 ? 's' : '') + (vrai ? ', défi fait en vrai' : '') + ')' : etat === 'ferme' ? ' (pas encore ouverte)' : '') + '">' +
        '<span class="num">' + (i + 1) + '</span><span class="image">' + D.un(m.ico) + '</span><span class="nom">' + m.nom + '</span>' +
        (fait ? '<span class="etoiles3" aria-hidden="true">' + [1, 2, 3].map(function (x) { return '<i' + (x <= e ? ' class="or"' : '') + '>★</i>'; }).join('') + '</span>' : etat === 'ferme' ? '<span class="cadenas" aria-hidden="true"></span>' : '') +
        (vrai ? '<span class="envrai" aria-hidden="true">' + D.un('maison') + '</span>' : '') + '</button>';
    }).join('');
    $('#pieces').dataset.n = missions.length;
    $('#grade').innerHTML = '<span class="galons" aria-hidden="true">' + [0, 1, 2, 3].map(function (x) { return '<i' + (x < g.rang ? ' class="or"' : '') + '></i>'; }).join('') + '</span><b>' + g.nom + '</b> · ' + memo.fait[age].length + ' / ' + missions.length;
    $('#foyer .chef').innerHTML = D.svg(D.tete(guide(), 'joie'));
    var bd = $('#versDefis'); bd.hidden = !memo.fait[age].length; $('#versDefis b').textContent = nbDefis() + ' / ' + memo.fait[age].length;
    montrer('foyer');
    hors = prochain < 0 ? 'Tout est réussi\u00a0! Choisis une image pour rejouer.' : 'Touche l’image qui bouge.'; if (age === 4 && !muet) dire(hors);
    var b = $('#pieces .prochain') || $('#pieces .mission'); if (b) b.focus({ preventScroll: true });
  }
  // la liste des défis « en vrai » : on coche ceux qu'on a faits à la maison
  function defis() {
    toutArreter(); jeu.d = null;
    var faits = missions.filter(estFait);
    $('#defis').innerHTML = '<div class="carnet"><h2>Mes défis en vrai</h2><p class="sous">Quand tu as fait un défi à la maison, coche-le\u00a0!</p><div class="liste-defis">' + faits.map(function (m) {
      var ok = !!memo.defis[age][m.id];
      return '<button type="button" class="defi' + (ok ? ' coche' : '') + '" data-id="' + m.id + '" aria-pressed="' + ok + '"><span class="image">' + D.un(m.ico) + '</span><span class="quoi"><b>' + m.nom + '</b>' + m.defi + '</span><span class="case" aria-hidden="true"></span></button>';
    }).join('') + '</div><button type="button" class="btn clair" id="finDefis">Retour à la maison</button></div>';
    montrer('defis'); hors = 'Voici tes défis à faire à la maison, en vrai. Touche un défi pour l’écouter et le cocher.'; if (age === 4) dire(hors);
    $('#finDefis').addEventListener('click', function () { audio(); foyer(); });
  }
  // un défi fait en vrai qui est aussi une mission du carnet : on la demande, et c'est un parent qui dira oui (décocher retire la demande)
  var CARNET = { habille: 'habits', table: 'table', chambre: 'ranger', linge: 'trier', soin: 'plantes', cartable: 'cartable', plier: 'plier', courses: 'courses', poubelles: 'poubelle', lessive: 'machine', recettes: 'cuisiner', weekend: 'cuisiner' };
  function carnet(id, oui) {
    try { var J = window.Joueurs, X = window.Missions, j = J && X && CARNET[id] && J.possible ? J.actif() : null, m = j && X.une(j.id, CARNET[id]); if (!m || !m.montree) return 0; return oui ? X.demander(j.id, m.i) ? m.p : 0 : (X.retirer(j.id, m.i), 0); } catch (e) { return 0; }
  }
  function cocher(id, b) {
    if (memo.defis[age][id]) delete memo.defis[age][id]; else { memo.defis[age][id] = 1; sons.oui(); var r = b.getBoundingClientRect(); eclats(r.right - 30, r.top + r.height / 2, 10); }
    noter(); var ok = !!memo.defis[age][id], gain = carnet(id, ok), v = b.querySelector('.montre'); if (v) v.remove(); if (gain) { v = document.createElement('i'); v.className = 'montre'; v.textContent = 'Montre-le à un grand\u00a0: +' + gain + ' points'; b.querySelector('.quoi').appendChild(v); }
    b.classList.toggle('coche', ok); b.setAttribute('aria-pressed', ok);
    if (age === 4) dire(parId(missions, id).defi + (ok ? ' C’est fait, bravo\u00a0!' + (gain ? ' Montre-le à un grand.' : '') : ''));
  }

  function majPts() { $('#pts').innerHTML = jeu.m.manches.map(function (x, i) { return '<i class="' + (i < jeu.i ? 'ok' : i === jeu.i ? 'ici' : '') + '"></i>'; }).join(''); }
  function humeur(h) { $('#tete').innerHTML = D.svg(D.tete(guide(), h)); }
  // ce que dit le guide : classe '' (la consigne), 'aide' (on s'est trompé), 'info' (une remarque), 'su' (la manche est réussie)
  function poser(txt, cls, parle) { texte.textContent = txt; texte.className = cls || ''; if (parle !== false) dire(parle || txt); else jeu.parle = txt; }
  function lancer(k) {
    toutArreter();
    jeu.m = missions[k]; jeu.k = k; jeu.i = 0; jeu.erreurs = 0;
    jeu.rnd = GRAINE ? M.alea(+GRAINE * 1000 + age * 100 + k) : Math.random;
    $('#titre').textContent = jeu.m.nom;
    montrer('jeu'); manche();
  }
  function manche() {
    toutArreter();
    var d = M.concret(jeu.m.manches[jeu.i], jeu.rnd);
    jeu.d = d; jeu.gagnee = false; jeu.S = null; jeu.T = T[d.t];
    btnSuite.hidden = true; scene.innerHTML = ''; bas.innerHTML = '';
    scene.className = 't-' + d.t + (d.forme ? ' f-' + d.forme : '') + (d.panneau || d.regles && d.regles.some(function (r) { return r.dit; }) ? ' avec-panneau' : '');
    bas.className = 't-' + d.t + (d.forme ? ' f-' + d.forme : '');
    majPts(); humeur('');
    var plus = jeu.T.debut(d) || '';
    poser(d.txt, '', d.txt + (plus ? ' ' + plus : ''));
    dessine();
  }
  function dessine() { if (document.body.dataset.ecran === 'jeu' && jeu.T && jeu.T.dessine && jeu.d) { jeu.T.dessine(jeu.d); ajuste(); } }
  // un mot trop long pour sa carte : on réduit un peu ses lettres plutôt que de le couper
  function ajuste() {
    $$('.piece .mot, .zone > .mot, .brin .mot', corps).forEach(function (e) {
      e.style.fontSize = ''; var f = parseFloat(getComputedStyle(e).fontSize), n = 0;
      while (e.scrollWidth > e.clientWidth + 0.5 && f > 10 && n++ < 8) { f -= 1; e.style.fontSize = f + 'px'; }
    });
  }
  function faute(aide, elt) {
    jeu.erreurs++; sons.oups(); secoue(elt); humeur('oups');
    poser(aide || 'Pas tout à fait. Essaie encore\u00a0!', 'aide');
    plusTard(function () { if (!jeu.gagnee) humeur(''); }, 1400);
  }
  function remarque(txt, elt) { sons.tic(); secoue(elt); poser(txt, 'info'); }
  function gagne(elt) {
    if (jeu.gagnee) return;
    jeu.gagnee = true; jeu.bloque = false; sons.oui(); humeur('joie'); finGlisse();
    if (elt && elt.getBoundingClientRect) { var r = elt.getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + r.height / 2, 14); }
    var v = $('#valider'); if (v) v.hidden = true;
    poser(jeu.d.savoir, 'su', jeu.d.savoir + (age === 4 ? ' Touche la flèche pour continuer.' : ''));
    btnSuite.hidden = false; btnSuite.focus({ preventScroll: true });
  }
  function suite() { if (!jeu.gagnee) return; jeu.i++; if (jeu.i >= jeu.m.manches.length) feter(); else manche(); }

  /* ───────── les panneaux : ce qu'il faut lire ou regarder avant d'agir ───────── */
  var PETIT_JOUR = { lundi: 'Lun', mardi: 'Mar', mercredi: 'Mer', jeudi: 'Jeu', vendredi: 'Ven', samedi: 'Sam', dimanche: 'Dim' };
  function plan(zones, vivant) {
    return '<div class="plan' + (vivant ? ' zones' : '') + '"><i class="porte entree">Entrée</i><i class="porte sortie">Caisse</i>' + ['fruits', 'pain', 'frais', 'surgeles', 'epicerie', 'hygiene'].map(function (r, i) {
      var z = M.RAYONS[r], rang = M.PARCOURS.indexOf(r) + 1, sens = i < 2 ? 'd' : i === 2 ? 'b' : i === 3 ? '' : 'g';
      return '<div class="' + (vivant ? 'zone' : 'rayon') + '"' + (vivant ? ' role="button" tabindex="0" data-z="' + z.id + '" aria-label="' + attr(z.mot) + '"' : '') + '><b class="rang">' + rang + '</b><span class="im">' + D.un(z.img) + '</span><span class="mot">' + z.mot + '</span>' +
        (sens ? '<i class="fl ' + sens + '"></i>' : '') + (vivant ? '<span class="dedans"></span>' : '') + '</div>';
    }).join('') + '</div>';
  }
  function panneau(d) {
    var p = d.panneau, s = '';
    if (d.meteo) s += '<div class="pan meteo"><span class="im">' + D.un(d.meteo.img) + '</span><b>' + d.meteo.mot + '</b></div>';
    if (p && p.p === 'image') s += '<div class="pan image"><span class="im">' + D.un(p.img) + '</span><b>' + p.mot + '</b></div>';
    if (p && p.p === 'duo') s += '<div class="pan duo"><span class="im">' + D.svg(D.tete(p.duo[0], '')) + '</span><span class="im objet">' + D.un(p.duo[1]) + '</span><span class="im">' + D.svg(D.tete(p.duo[2], '')) + '</span></div>';
    if (p && p.p === 'emploi') s += '<div class="pan emploi"><b class="titre">L’emploi du temps de Mila</b>' + M.JOURS.map(function (j) {
      return '<div class="jour' + (j === p.auj ? ' auj' : '') + (j === p.montre ? ' dem' : '') + '"><b>' + maj(j) + (j === p.auj ? '<small>aujourd’hui</small>' : j === p.montre ? '<small>demain</small>' : '') + '</b>' +
        M.EMPLOI[j].map(function (m) { return '<span class="cours"><span class="im">' + D.un(M.MATIERES[m].img) + '</span>' + M.MATIERES[m].mot + '</span>'; }).join('') + '</div>';
    }).join('') + (M.JOURS.indexOf(p.auj) < 0 ? '<p class="note-auj">Aujourd’hui, c’est ' + p.auj + '.</p>' : '') + '</div>';
    if (p && p.p === 'etiquette') s += '<div class="pan etiquette"><span class="im vet">' + D.un(p.img) + '</span><b>' + p.mot + '</b><div class="symboles" role="img" aria-label="' + attr(p.symboles.map(function (x) { return M.SYMBOLES[x]; }).join(', ')) + '">' + p.symboles.map(function (x) { return '<span class="im">' + D.un(x) + '</span>'; }).join('') + '</div></div>';
    if (p && p.p === 'table') s += '<div class="pan ptable"><table><thead><tr><th>' + p.titre + '</th>' + p.tetes.map(function (x) { return '<th>' + x + '</th>'; }).join('') + '</tr></thead><tbody>' + p.rangs.map(function (l) {
      return '<tr><th>' + (l[0] ? '<span class="im">' + D.un(l[0]) + '</span>' : '') + '<span>' + l[1] + '</span></th>' + l.slice(2).map(function (c) { return '<td>' + (c.img ? '<span class="im grand" role="img" aria-label="' + attr(M.SYMBOLES[c.img]) + '">' + D.un(c.img) + '</span>' : c) + '</td>'; }).join('') + '</tr>'; }).join('') + '</tbody></table></div>';
    if (p && p.p === 'plan') s += '<div class="pan pplan">' + plan(null, false) + '</div>';
    if (p && p.p === 'listes') s += '<div class="pan listes"><div><b>La liste</b>' + p.liste.map(function (id) { return '<span><span class="im">' + D.un(id) + '</span>' + M.PRODUITS[id][0] + '</span>'; }).join('') + '</div><div class="chariot"><b>Dans le chariot</b>' + p.chariot.map(function (id) { return '<span><span class="im">' + D.un(id) + '</span>' + M.PRODUITS[id][0] + '</span>'; }).join('') + '</div></div>';
    if (p && p.p === 'collecte') s += '<div class="pan collecte"><b class="titre">Le passage des camions (le matin)</b><div class="jours">' + M.SEMAINE.map(function (j) {
      var b = M.COLLECTE[j];
      return '<div class="jour' + (j === p.auj ? ' auj' : '') + '"><b>' + PETIT_JOUR[j] + '</b><span class="im">' + (b ? D.un(b === 'jaune' ? 'bacJaune' : 'bacGris') : '') + '</span>' + (j === p.auj ? '<small>ce soir</small>' : '') + '</div>';
    }).join('') + '</div></div>';
    if (p && p.p === 'note') s += '<div class="pan note"><b class="titre">' + p.titre + '</b>' + p.lignes.map(function (l) { return '<p>' + l + '</p>'; }).join('') + '</div>';
    if (p && p.p === 'tour') s += '<div class="pan tour"><b class="titre">Qui met la table ?</b><div class="jours">' + p.tour.map(function (q, i) { return '<div class="jour"><b>' + PETIT_JOUR[M.JOURS[i]] + '</b><span class="im">' + D.svg(D.tete(q, '')) + '</span></div>'; }).join('') +
      '<div class="jour auj"><b>' + PETIT_JOUR[M.JOURS[p.tour.length]] + '</b><span class="im quoi">?</span></div></div></div>';
    var regles = (d.regles || []).filter(function (r) { return r.dit; });
    if (regles.length) s += '<div class="pan regles"><b class="titre">' + (d.zones && d.zones[0].id === 'plateau' ? 'La recette du bon goûter' : 'Les règles') + '</b>' + (d.regles || []).map(function (r, i) { return r.dit ? '<p data-r="' + i + '">' + r.dit + '</p>' : ''; }).join('') + '</div>';
    return s ? '<div class="panneaux' + (p && p.p === 'plan' ? ' grand' : '') + '">' + s + '</div>' : '';
  }

  var T = {};
  /* ───────── choix : une question, deux à cinq réponses ───────── */
  T.choix = {
    debut: function (d) {
      var tuiles = !!d.tuiles;
      scene.innerHTML = panneau(d);
      bas.innerHTML = '<div class="options ' + (tuiles ? 'tuiles' : age === 9 ? 'lignes courts' : 'lignes') + '" data-n="' + d.options.length + '">' + d.options.map(function (o, k) {
        return '<button type="button" class="option" data-k="' + k + '" aria-label="' + attr(o.mot) + '">' + (o.img ? '<span class="im">' + D.un(o.img) + '</span>' : '') + '<span class="mot">' + o.mot + '</span></button>';
      }).join('') + '</div>';
      return age === 4 ? d.options.map(function (o) { return o.mot; }).join(', ') + '\u00a0?' : '';
    },
    dessine: function (d) { if (d.tuiles) grille($('.options', bas), d.options.length, { r: 1.2, max: 190 }); },
    clic: function (b, d) {
      if (!b.classList.contains('option') || jeu.gagnee) return;
      var o = d.options[+b.dataset.k];
      if (o.ok) { b.classList.add('ok'); $$('.option', bas).forEach(function (x) { if (x !== b) x.disabled = true; }); gagne(b); }
      else { b.classList.add('faux'); b.disabled = true; faute(o.aide, b); }
    },
    solution: function (d) { var r = { sorte: 'choix', bon: [], faux: [] }; d.options.forEach(function (o, k) { (o.ok ? r.bon : r.faux).push(k); }); return r; }
  };

  /* ───────── depose : glisser des pièces dans des zones (ou toucher la pièce, puis la zone) ───────── */
  function pieceHTML(p, d) {
    var ecrit = !p.img;
    return '<button type="button" class="piece tirable' + (ecrit ? ' ecrit' : '') + '" data-p="' + p.id + '" aria-label="' + attr(p.mot) + '">' + (ecrit ? '' : '<span class="im">' + D.un(p.img) + '</span>') +
      (p.badge ? '<span class="badge">' + D.un(p.badge) + '</span>' : '') + (ecrit || age !== 4 ? '<span class="mot">' + p.mot + '</span>' : '') + '</button>';
  }
  T.depose = {
    debut: function (d) {
      var S = jeu.S = { place: {}, compte: {}, choisi: null, porte: Object.assign({}, d.base || {}) }, s = '';
      d.zones.forEach(function (z) { S.compte[z.id] = 0; });
      function zone(z, dedans) { return '<div class="zone" role="button" tabindex="0" data-z="' + z.id + '" aria-label="' + attr(z.mot) + '"' + (z.x !== undefined ? ' style="left:' + z.x + '%;top:' + z.y + '%;width:' + z.w + '%;height:' + z.h + '%"' : '') + '>' + dedans + '<span class="dedans"></span></div>'; }
      function tete(z) { return '<span class="im">' + (z.tete ? D.svg(D.tete(z.tete, '')) : z.img ? D.un(z.img) : '') + '</span><span class="mot">' + z.mot + '</span>'; }
      if (d.forme === 'table') {
        s = '<div class="sets" data-sorte="' + d.sorte + '">' + d.convives.map(function (q, i) {
          return '<div class="set"><span class="convive">' + D.svg(D.tete(q, '')) + '</span><div class="nappe">' + d.zones.filter(function (z) { return z.set === i; }).map(function (z) { return zone(z, '<span class="ombre">' + D.un(z.g) + '</span>'); }).join('') + '</div></div>';
        }).join('') + '</div>';
      } else if (d.forme === 'perso') s = '<div class="zones">' + zone(d.zones[0], '<span class="noe"></span>') + '</div>';
      else if (d.forme === 'plan') s = plan(d.zones, true);
      else if (d.forme === 'cases') s = '<div class="zones">' + d.zones.map(function (z) { return zone(z, '<b class="num">' + z.num + '</b>'); }).join('') + '</div>';
      else s = '<div class="zones" data-n="' + d.zones.length + '">' + d.zones.map(function (z) { return zone(z, (z.id === 'liste' ? '<span class="mot">' + z.mot + '</span>' : tete(z))); }).join('') + '</div>';
      scene.innerHTML = panneau(d) + s;
      bas.innerHTML = '<div class="reserve" data-z="">' + d.pieces.map(function (p) { return pieceHTML(p, d); }).join('') + '</div>' + (d.direct ? '' : VALIDER);
      if (d.forme === 'perso') this.habille();
      return age !== 4 ? '' : d.forme === 'cases' ? 'Touche une image, puis sa case. La case 1, c’est ce qu’on fait en premier.' : 'Touche un objet, puis l’endroit où il va. Ou fais-le glisser.';
    },
    habille: function (h) { var z = $('.noe', scene); if (z) z.innerHTML = D.svg(D.noe(jeu.S.porte, h || ''), '0 0 100 150'); },
    dessine: function (d) {
      var r = $('.reserve', bas), ecrit = d.pieces.some(function (p) { return !p.img; }), u = Math.min(innerWidth, innerHeight) / 100;
      grille(r, d.pieces.length, { r: ecrit ? 0.42 : age !== 4 ? 1.22 : 1, max: ecrit ? 190 : Math.max(104, u * 17) });
      var z = $('.zones', scene), sets = $('.sets', scene), b;
      if (sets) grille(sets, d.convives.length, { r: 0.8, max: 420, trou: 14 });
      if (!z) return;
      if (d.forme === 'plan') grille(z, 6, { cols: 3, r: 0.9, max: 220, trou: 10 });
      else if (d.forme === 'cases') grille(z, d.zones.length, { r: age !== 4 ? 1.22 : 1, max: Math.max(120, u * 19), trou: 10, ligne: true });
      else if (d.forme === 'colonnes') {
        b = z.getBoundingClientRect();
        z.dataset.sens = d.zones.length === 1 ? 'un' : b.width > b.height * 1.25 ? 'cols' : 'rangs';
        var dd = $('.dedans', z); if (dd) { var g = grille(dd, d.zones[0].cap, { r: z.dataset.sens === 'rangs' ? 0.62 : 1.22, max: z.dataset.sens === 'rangs' ? 150 : 130, trou: 6 }); if (g) ['--cw', '--ch', '--cols', '--ligs'].forEach(function (k) { z.style.setProperty(k, dd.style.getPropertyValue(k)); }); }
      } else if (d.forme !== 'perso') grille(z, d.zones.length, { r: d.forme === 'sac' ? 1 : 1.15, max: d.forme === 'sac' ? 300 : 230, trou: 10 });
    },
    choisir: function (id) {
      var S = jeu.S; S.choisi = id;
      $$('.piece', document).forEach(function (x) { x.classList.toggle('choisi', x.dataset.p === id); });
      scene.classList.toggle('attend', !!id);
    },
    // poser la pièce p dans la zone z (élément), ou la rendre à la réserve si z est la réserve
    tente: function (p, zElt, d) {
      var S = jeu.S, moi = this, elt = $('.piece[data-p="' + p.id + '"]'), zid = zElt.dataset.z, z = parId(d.zones, zid), avant = S.place[p.id] || '';
      this.choisir(null);
      if (!zid) {              // retour à la réserve (mode valider)
        if (d.direct || !avant) return;
        S.compte[avant]--; delete S.place[p.id]; $('.reserve', bas).appendChild(elt); sons.tic(); ajuste(); return;
      }
      if (zid === avant) return;
      if (d.direct) {
        if (!M.accepte(p, z)) { faute(p.aide || 'Ce n’est pas sa place. Essaie ailleurs.', elt); secoue(zElt); return; }
        var manque = (p.apres || []).filter(function (a) { return !S.porte[a] && !S.place[a] && parId(d.pieces, a); });
        if (manque.length) { faute(p.avant, elt); return; }
        if (z.cap && S.compte[zid] >= z.cap) { remarque('Il y a déjà quelque chose ici. Cherche une place vide.', zElt); return; }
        S.place[p.id] = zid; S.compte[zid]++; sons.pose();
        if (d.forme === 'perso') { S.porte[p.id] = 1; elt.remove(); this.habille(); pop($('.noe', scene)); }
        else if (d.forme === 'table' || d.forme === 'cases') { elt.classList.add('pose'); elt.classList.remove('tirable'); elt.disabled = true; $('.dedans', zElt).appendChild(elt); zElt.classList.add('pleine'); pop(zElt); }
        else { elt.remove(); var mini = document.createElement('i'); mini.className = p.img ? 'mini' : 'ligne'; mini.innerHTML = p.img ? D.un(p.img) : p.mot; $('.dedans', zElt).appendChild(mini); pop(zElt); }
        if (texte.className) poser(d.txt, '', false);
        var fini = d.fin === 'zones' ? d.zones.every(function (x) { return S.compte[x.id] >= x.cap; }) : d.pieces.every(function (x) { return !(x.z || x.g) || S.place[x.id]; });
        if (fini) { if (d.forme === 'perso') this.habille('joie'); $$('.piece', bas).forEach(function (x) { x.disabled = true; }); gagne(zElt); }
        return;
      }
      if (z.cap && S.compte[zid] >= z.cap) {
        if (z.cap > 1) { remarque('C’est plein ici\u00a0: ' + z.cap + ' places, pas plus.', zElt); return; }
        var autre = $('.piece', zElt), oid = autre.dataset.p;       // une seule place : on échange
        if (avant) { S.place[oid] = avant; $('.dedans', $('.zone[data-z="' + avant + '"]', scene)).appendChild(autre); S.compte[avant]++; }
        else { delete S.place[oid]; $('.reserve', bas).appendChild(autre); }
        S.compte[zid]--;
      }
      if (avant) S.compte[avant]--;
      S.place[p.id] = zid; S.compte[zid]++; $('.dedans', zElt).appendChild(elt); sons.pose(); pop(elt); ajuste();
      $$('.regles p', scene).forEach(function (x) { x.classList.remove('viole'); });
      if (texte.className) poser(d.txt, '', false);
      void moi;
    },
    valider: function (d) {
      var S = jeu.S, v = M.verdict(d, S.place);
      $$('.regles p', scene).forEach(function (x) { x.classList.remove('viole'); });
      if (!v) { $$('.piece', document).forEach(function (x) { x.disabled = true; x.classList.remove('tirable'); }); gagne($('.zones', scene)); return; }
      var r = $('.regles p[data-r="' + v.regle + '"]', scene); if (r) { r.classList.add('viole'); pop(r); }
      v.fautifs.forEach(function (id) { var e = $('.piece[data-p="' + id + '"]'); S.compte[S.place[id]]--; delete S.place[id]; $('.reserve', bas).appendChild(e); secoue(e); }); ajuste();
      faute(v.aide, v.fautifs.length ? null : $('#valider'));
    },
    clic: function (b, d) {
      if (jeu.gagnee) return;
      var S = jeu.S;
      if (b.id === 'valider') { this.valider(d); return; }
      if (b.classList.contains('piece')) {
        if (b.classList.contains('pose')) { b = b.closest('.zone'); if (!b) return; }
        else {
          if (S.choisi === b.dataset.p) { this.choisir(null); return; }
          if (S.choisi && !d.direct && b.closest('.zone')) { this.tente(parId(d.pieces, S.choisi), b.closest('.zone'), d); return; }
          this.choisir(b.dataset.p); sons.prend(); if (age === 4) dire(parId(d.pieces, b.dataset.p).mot); return;
        }
      }
      if (b.classList.contains('zone') || b.classList.contains('reserve')) {
        if (S.choisi) this.tente(parId(d.pieces, S.choisi), b, d);
        else if (b.classList.contains('zone')) remarque(age === 4 ? 'Touche d’abord un objet en bas, puis l’endroit où il va.' : 'Choisis d’abord une carte, puis l’endroit où la poser.', null);
      }
    },
    lache: function (elt, sous, d) {
      var z = sous && sous.closest && sous.closest('.zone, .reserve'), p = parId(d.pieces, elt.dataset.p);
      if (z && p) this.tente(p, z, d); else this.choisir(null);
    },
    saisit: function (elt, d) { this.choisir(elt.dataset.p); if (age === 4) dire(parId(d.pieces, elt.dataset.p).mot); return false; },
    solution: function (d) {
      var S = jeu.S, r = { sorte: 'depose', direct: !!d.direct, poses: [], pieges: [], faux: null, place: null };
      if (!d.direct) { r.place = M.resoudre(d); r.ici = Object.assign({}, S.place); return r; }
      var compte = Object.assign({}, S.compte), faits = Object.assign({}, S.porte, S.place), reste = d.pieces.filter(function (p) { return (p.z || p.g) && !S.place[p.id]; }), bouge = true, i;
      while (bouge) {
        bouge = false;
        for (i = 0; i < reste.length; i++) {
          var p = reste[i];
          if ((p.apres || []).some(function (a) { return !faits[a] && parId(d.pieces, a); })) continue;
          var z = d.zones.filter(function (zz) { return M.accepte(p, zz) && (!zz.cap || compte[zz.id] < zz.cap); })[0];
          if (!z) continue;
          compte[z.id]++; faits[p.id] = 1; r.poses.push([p.id, z.id]); reste.splice(i, 1); bouge = true; break;
        }
      }
      d.pieces.forEach(function (p) {
        if (S.place[p.id]) return;
        if (!(p.z || p.g)) r.pieges.push(p.id);
        var mal = d.zones.filter(function (zz) { return !M.accepte(p, zz); })[0];
        if (mal && !r.faux) r.faux = [p.id, mal.id];
        if (!r.faux && (p.apres || []).some(function (a) { return !faits0(a); })) r.faux = [p.id, d.zones[0].id];
      });
      function faits0(a) { return S.porte[a] || S.place[a] || !parId(d.pieces, a); }
      return r;
    }
  };

  /* ───────── relier : deux pareils (les chaussettes), ou une colonne avec l'autre (symbole et sens) ───────── */
  T.relier = {
    debut: function (d) {
      jeu.S = { choisi: null, faits: {}, nb: 0 };
      function brin(it) { return '<button type="button" class="brin tirable' + (it.img ? '' : ' seul') + '" data-id="' + it.id + '" aria-label="' + attr(it.mot) + '">' + (it.img ? '<span class="im">' + D.un(it.img) + '</span>' : '<span class="mot">' + it.mot + '</span>') + '</button>'; }
      if (d.forme === 'colonnes') scene.innerHTML = '<div class="relie"><svg class="fils" aria-hidden="true"></svg><div class="col g">' + d.items.filter(function (i) { return i.cote === 'g'; }).map(brin).join('') + '</div><div class="col d">' + d.items.filter(function (i) { return i.cote === 'd'; }).map(brin).join('') + '</div></div>';
      else scene.innerHTML = '<div class="tas">' + d.items.map(brin).join('') + '</div>';
      return age === 4 ? 'Touche une chaussette, puis sa jumelle.' : '';
    },
    dessine: function (d) {
      if (d.forme === 'paires') grille($('.tas', scene), d.items.length, { r: 1, max: Math.max(120, Math.min(innerWidth, innerHeight) * 0.2), trou: 10 });
      else this.fils();
    },
    centre: function (b, cote) { var r = b.getBoundingClientRect(), o = $('.relie', scene).getBoundingClientRect(); return [n1((cote === 'g' ? r.right : r.left) - o.left), n1(r.top + r.height / 2 - o.top)]; },
    fils: function (vers) {
      var S = jeu.S, svg = $('.fils', scene), moi = this, s = ''; if (!svg) return;
      var o = $('.relie', scene).getBoundingClientRect(); svg.setAttribute('viewBox', '0 0 ' + n1(o.width) + ' ' + n1(o.height));
      Object.keys(S.faits).forEach(function (k, i) {
        var a = $('.col.g .brin[data-k="' + k + '"]', scene), b = $('.col.d .brin[data-k="' + k + '"]', scene); if (!a || !b) return;
        var p = moi.centre(a, 'g'), q = moi.centre(b, 'd');
        s += '<path d="M' + p[0] + ' ' + p[1] + 'L' + q[0] + ' ' + q[1] + '" stroke="' + D.COULEURS[(+k + 2) % D.COULEURS.length] + '"/>';
      });
      if (vers) s += '<path class="vif" d="M' + vers[0] + ' ' + vers[1] + 'L' + vers[2] + ' ' + vers[3] + '"/>';
      svg.innerHTML = s;
    },
    choisir: function (id) { jeu.S.choisi = id; $$('.brin', scene).forEach(function (x) { x.classList.toggle('choisi', x.dataset.id === id); }); },
    essaie: function (ia, ib, d) {
      var S = jeu.S, a = parId(d.items, ia), b = parId(d.items, ib), ea = $('.brin[data-id="' + ia + '"]', scene), eb = $('.brin[data-id="' + ib + '"]', scene);
      this.choisir(null);
      if (!a || !b || ia === ib) return;
      if (d.forme === 'colonnes' && a.cote === b.cote) { this.choisir(ib); sons.prend(); return; }
      if (a.k !== b.k) { faute(d.aide, eb); secoue(ea); return; }
      S.faits[a.k] = 1; S.nb++; sons.cran();
      [ea, eb].forEach(function (e) { e.classList.add('fait'); e.classList.remove('tirable'); e.disabled = true; e.dataset.k = a.k; e.style.setProperty('--fil', D.COULEURS[(a.k + 2) % D.COULEURS.length]); pop(e); });
      if (d.forme === 'colonnes') this.fils();
      if (texte.className) poser(d.txt, '', false);
      if (S.nb === d.items.length / 2) gagne(eb);
    },
    clic: function (b, d) {
      if (!b.classList.contains('brin') || jeu.gagnee) return;
      var S = jeu.S, id = b.dataset.id;
      if (S.choisi === id) { this.choisir(null); return; }
      if (S.choisi) this.essaie(S.choisi, id, d); else { this.choisir(id); sons.prend(); }
    },
    saisit: function (elt) { this.choisir(elt.dataset.id); return false; },
    suit: function (elt, x, y, d) {
      if (d.forme !== 'colonnes') return;
      var it = parId(d.items, elt.dataset.id), p = this.centre(elt, it.cote), o = $('.relie', scene).getBoundingClientRect();
      this.fils([p[0], p[1], n1(x - o.left), n1(y - o.top)]);
    },
    lache: function (elt, sous, d) {
      var b = sous && sous.closest && sous.closest('.brin');
      if (d.forme === 'colonnes') this.fils();
      if (b && !b.disabled && b !== elt) this.essaie(elt.dataset.id, b.dataset.id, d); else this.choisir(null);
    },
    solution: function (d) {
      var S = jeu.S, r = { sorte: 'relier', paires: [], faux: null }, vus = {};
      d.items.forEach(function (a) {
        if (S.faits[a.k] || vus[a.id]) return;
        var b = d.items.filter(function (x) { return x.k === a.k && x.id !== a.id; })[0]; vus[a.id] = vus[b.id] = 1; r.paires.push([a.id, b.id]);
      });
      if (r.paires.length > 1) r.faux = [r.paires[0][0], d.forme === 'colonnes' ? r.paires[1].filter(function (id) { return parId(d.items, id).cote !== parId(d.items, r.paires[0][0]).cote; })[0] : r.paires[1][0]];
      return r;
    }
  };

  /* ───────── dose : donner juste ce qu'il faut (toucher le pot pour verser une dose) ───────── */
  T.dose = {
    debut: function (d) {
      jeu.S = { n: {} };
      scene.innerHTML = '<div class="pots">' + d.pots.map(function (p) {
        jeu.S.n[p.id] = 0;
        var cases = ''; for (var i = p.max; i >= 1; i--) cases += '<i class="' + (i <= p.besoin ? 'voulu' : '') + '" data-i="' + i + '"></i>';
        return '<button type="button" class="pot" data-id="' + p.id + '" aria-label="' + attr(p.mot) + '"><span class="besoin" aria-hidden="true">' + new Array(p.besoin + 1).join('<span class="im">' + D.un(p.unite) + '</span>') + '</span>' +
          '<span class="im sujet">' + D.un(p.img) + '</span><span class="jauge" aria-hidden="true">' + cases + '</span><span class="mot">' + (age !== 4 ? p.mot : '') + '</span></button>';
      }).join('') + '</div>';
      bas.innerHTML = VALIDER;
      this.maj(d);
    },
    dessine: function (d) { grille($('.pots', scene), d.pots.length, { r: 1.3, max: 300, trou: 12 }); },
    maj: function (d) {
      d.pots.forEach(function (p) {
        var b = $('.pot[data-id="' + p.id + '"]', scene), k = jeu.S.n[p.id];
        $$('.jauge i', b).forEach(function (c) { c.classList.toggle('plein', +c.dataset.i <= k); });
        b.setAttribute('aria-label', p.mot + ' : ' + k + ' sur ' + p.besoin + ' ' + M.UNITES[p.unite][p.besoin > 1 ? 1 : 0]);
      });
    },
    clic: function (b, d) {
      if (jeu.gagnee) return;
      var S = jeu.S, moi = this;
      if (b.id === 'valider') {
        var mal = d.pots.filter(function (p) { return S.n[p.id] !== p.besoin; })[0];
        if (!mal) { $$('.pot', scene).forEach(function (x) { x.classList.add('content'); }); gagne($('.pots', scene)); return; }
        var e = $('.pot[data-id="' + mal.id + '"]', scene);
        if (S.n[mal.id] > mal.besoin) { faute(mal.trop + ' On recommence pour ' + mal.mot.charAt(0).toLowerCase() + mal.mot.slice(1) + '.', e); S.n[mal.id] = 0; moi.maj(d); }
        else faute(mal.peu + ' Compte les dessins au-dessus.', e);
        return;
      }
      if (!b.classList.contains('pot')) return;
      var p = parId(d.pots, b.dataset.id);
      if (S.n[p.id] >= p.max) { faute('Stop, ça déborde\u00a0! On vide et on recommence.', b); S.n[p.id] = 0; this.maj(d); return; }
      S.n[p.id]++; (p.unite === 'goutte' ? sons.eau : sons.croc)(); pop($('.sujet', b)); this.maj(d);
      if (age === 4) dire(String(S.n[p.id]));
      if (texte.className) poser(d.txt, '', false);
    },
    solution: function (d) { return { sorte: 'dose', pots: d.pots.map(function (p) { return { id: p.id, besoin: p.besoin, max: p.max, n: jeu.S.n[p.id] }; }) }; }
  };

  /* ───────── geste : déplacer le bout du lacet (ou le coin du tissu) jusqu'au rond, étape par étape ───────── */
  T.geste = {
    debut: function (d) {
      jeu.S = { k: 0, pos: null };
      scene.innerHTML = '<svg class="geste" viewBox="0 0 120 100" role="group" aria-label="' + attr(d.txt) + '"></svg>';
      this.etat(d, true);
    },
    etat: function (d, premier) {
      var S = jeu.S, e = d.etapes[S.k], svg = $('.geste', scene), s = D.TRAIT + D.GESTES[d.objet][d.depart + S.k] + '</g>';
      if (e) {
        s += '<path class="guide" d=""/>';
        [['vers', e.vers]].concat((e.faux || []).map(function (f, i) { return ['f' + i, f]; })).forEach(function (c) {
          s += '<g class="rond" role="button" tabindex="0" data-k="' + c[0] + '" aria-label="' + (c[0] === 'vers' ? 'Le rond à viser' : 'Un autre rond') + '" transform="translate(' + c[1][0] + ' ' + c[1][1] + ')"><circle class="zone-t" r="11"/><circle class="anneau" r="8"/></g>';
        });
        s += '<g class="poignee tirable" transform="translate(' + e.de[0] + ' ' + e.de[1] + ')"><circle class="zone-t" r="11"/><circle class="halo" r="8"/><circle class="coeur" r="5"/></g>';
        if (!premier || S.k) poser(e.txt, '');
      }
      svg.innerHTML = s;
      if (premier && e) { var t0 = e.txt; plusTard(function () { if (jeu.S && jeu.S.k === 0 && !texte.className) poser(t0, ''); }, 3800); }
    },
    versSvg: function (x, y) { var svg = $('.geste', scene), m = svg.getScreenCTM(); if (!m) return [0, 0]; var p = svg.createSVGPoint(); p.x = x; p.y = y; p = p.matrixTransform(m.inverse()); return [p.x, p.y]; },
    arrive: function (cle, d) {
      var S = jeu.S, e = d.etapes[S.k], moi = this; if (!e || jeu.gagnee || jeu.bloque) return;
      if (cle !== 'vers') { faute(e.aide, $('.rond[data-k="' + cle + '"]', scene)); this.etat(d); poser(e.aide, 'aide', false); return; }
      S.k++; (d.objet === 'lacets' ? sons.cran : sons.tissu)();
      if (S.k >= d.etapes.length) { this.etat(d); pop($('.geste', scene)); gagne($('.geste', scene)); return; }
      this.etat(d); void moi;
    },
    clic: function (b, d) { if (b.classList.contains('rond')) this.arrive(b.dataset.k, d); },
    saisit: function () { return true; },
    suit: function (elt, x, y, d) {
      var e = d.etapes[jeu.S.k], p = this.versSvg(x, y); if (!e) return;
      p = [Math.max(4, Math.min(116, p[0])), Math.max(4, Math.min(96, p[1]))];
      elt.setAttribute('transform', 'translate(' + n1(p[0]) + ' ' + n1(p[1]) + ')');
      $('.guide', scene).setAttribute('d', 'M' + e.de[0] + ' ' + e.de[1] + 'L' + n1(p[0]) + ' ' + n1(p[1]));
    },
    lache: function (elt, sous, d, x, y) {
      var e = d.etapes[jeu.S.k], p = this.versSvg(x, y), mieux = null; if (!e) return;
      [['vers', e.vers]].concat((e.faux || []).map(function (f, i) { return ['f' + i, f]; })).forEach(function (c) { var dist = Math.hypot(c[1][0] - p[0], c[1][1] - p[1]); if (dist < 14 && (!mieux || dist < mieux[1])) mieux = [c[0], dist]; });
      if (mieux) this.arrive(mieux[0], d);
      else { elt.setAttribute('transform', 'translate(' + e.de[0] + ' ' + e.de[1] + ')'); $('.guide', scene).setAttribute('d', ''); }
    },
    solution: function (d) {
      var e = d.etapes[jeu.S.k]; if (!e) return { sorte: 'geste', fini: true };
      function ecran(sel) { var r = $(sel, scene).getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; }
      return { sorte: 'geste', k: jeu.S.k, de: ecran('.poignee .coeur'), vers: ecran('.rond[data-k="vers"] .anneau'), faux: (e.faux || []).map(function (f, i) { return ecran('.rond[data-k="f' + i + '"] .anneau'); }) };
    }
  };

  /* ───────── reglage : les boutons de la machine, d'après l'étiquette ───────── */
  T.reglage = {
    debut: function (d) {
      jeu.S = { v: {} };
      scene.innerHTML = panneau(d);
      bas.innerHTML = '<div class="tableau">' + d.boutons.map(function (b) {
        return '<div class="reglage" data-b="' + b.id + '" role="group" aria-label="' + attr(b.mot) + '"><b>' + b.mot + '</b><div class="crans">' + b.options.map(function (o) { return '<button type="button" class="cran" data-b="' + b.id + '" data-o="' + o.id + '" aria-pressed="false">' + o.mot + '</button>'; }).join('') + '</div></div>';
      }).join('') + '</div>' + VALIDER;
    },
    clic: function (b, d) {
      if (jeu.gagnee) return;
      var S = jeu.S;
      if (b.classList.contains('cran')) {
        S.v[b.dataset.b] = b.dataset.o; sons.cran();
        $$('.cran[data-b="' + b.dataset.b + '"]', bas).forEach(function (x) { x.setAttribute('aria-pressed', x === b); });
        $('.reglage[data-b="' + b.dataset.b + '"]', bas).classList.remove('faux');
        if (texte.className) poser(d.txt, '', false);
        return;
      }
      if (b.id !== 'valider') return;
      var vide = d.boutons.filter(function (x) { return !S.v[x.id]; })[0];
      if (vide) { remarque('Il reste un bouton à régler\u00a0: ' + vide.mot.toLowerCase() + '.', $('.reglage[data-b="' + vide.id + '"]', bas)); return; }
      var mal = d.boutons.filter(function (x) { return !parId(x.options, S.v[x.id]).ok; })[0];
      if (mal) { var e = $('.reglage[data-b="' + mal.id + '"]', bas); e.classList.add('faux'); faute(mal.aide, e); return; }
      $$('.cran', bas).forEach(function (x) { x.disabled = true; }); gagne($('.tableau', bas));
    },
    solution: function (d) { return { sorte: 'reglage', boutons: d.boutons.map(function (b) { return { id: b.id, bons: b.options.filter(function (o) { return o.ok; }).map(function (o) { return o.id; }), faux: b.options.filter(function (o) { return !o.ok; }).map(function (o) { return o.id; }) }; }) }; }
  };

  /* ───────── phrase : toucher les étiquettes dans l'ordre pour écrire le mot ───────── */
  T.phrase = {
    debut: function (d) {
      jeu.S = { ligne: [] };
      scene.innerHTML = panneau(d) + '<div class="papier" aria-label="Le mot que tu écris"><div class="redige" aria-live="polite"></div></div>';
      bas.innerHTML = '<div class="etiquettes">' + d.tuiles.map(function (t) { return '<button type="button" class="tuile" data-id="' + t.id + '">' + t.mot + '</button>'; }).join('') + '</div>' + VALIDER;
    },
    clic: function (b, d) {
      if (jeu.gagnee) return;
      var S = jeu.S, id = b.dataset.id, i;
      if (b.classList.contains('tuile')) {
        i = S.ligne.indexOf(id);
        if (i >= 0) { S.ligne.splice(i, 1); $('.etiquettes', bas).appendChild(b); sons.tic(); }
        else { S.ligne.push(id); $('.redige', scene).appendChild(b); sons.pose(); pop(b); }
        if (texte.className) poser(d.txt, '', false);
        return;
      }
      if (b.id !== 'valider') return;
      if (!S.ligne.length) { remarque('Touche les étiquettes une par une pour écrire la phrase.', $('.papier', scene)); return; }
      if (d.accepte.some(function (a) { return a.join() === S.ligne.join(); })) { $$('.tuile', document).forEach(function (x) { x.disabled = true; }); gagne($('.papier', scene)); return; }
      var bon = 0; d.accepte.forEach(function (a) { var k = 0; while (k < S.ligne.length && a[k] === S.ligne[k]) k++; if (k > bon) bon = k; });
      var entier = bon === S.ligne.length;
      if (!entier) S.ligne.splice(bon).forEach(function (x) { var e = $('.tuile[data-id="' + x + '"]'); $('.etiquettes', bas).appendChild(e); secoue(e); });
      faute(entier ? 'C’est un bon début, mais il manque des mots. Continue la phrase.' : bon ? 'Le début est juste. Lis-le à voix haute\u00a0: quel mot vient ensuite\u00a0?' : 'Par quoi commence une phrase\u00a0? Cherche le mot qui a une majuscule… et qui a du sens au début.', $('.papier', scene));
    },
    solution: function (d) { return { sorte: 'phrase', ordre: d.accepte[0], ligne: jeu.S.ligne.slice(), tuiles: d.tuiles.map(function (t) { return t.id; }) }; }
  };

  /* ───────── glisser : un seul mécanisme pour le doigt et la souris ───────── */
  // Un toucher (appui et relâche au même endroit) est traité ici, au relâcher, sans attendre le « click » du navigateur :
  // après un glisser au doigt, certains navigateurs n'envoient pas le click du toucher suivant.
  var gl = null, appui = null, CIBLES = 'button, [role="button"], .reserve', corps = $('#corps');
  function finGlisse() { if (gl && gl.fantome) gl.fantome.remove(); if (gl && gl.el) gl.el.classList.remove('part'); gl = null; }
  function active(b) { if (!jeu.T || !jeu.d || !b || b.disabled) return; audio(); if (jeu.T.clic) jeu.T.clic(b, jeu.d); }
  document.addEventListener('pointerdown', function (ev) {
    appui = null;
    if (ev.button > 0 || !jeu.T || document.body.dataset.ecran !== 'jeu' || !ev.target.closest) return;
    appui = { cible: ev.target.closest(CIBLES), x: ev.clientX, y: ev.clientY, id: ev.pointerId };
    var el = corps.contains(ev.target) && ev.target.closest('.tirable'); if (!el || el.disabled || jeu.gagnee) return;
    finGlisse(); gl = { el: el, x0: ev.clientX, y0: ev.clientY, id: ev.pointerId, actif: false, fantome: null, perso: false };
  });
  document.addEventListener('pointermove', function (ev) {
    if (!gl || ev.pointerId !== gl.id) return;
    var x = ev.clientX, y = ev.clientY;
    if (!gl.actif) {
      if (Math.hypot(x - gl.x0, y - gl.y0) < 9) return;
      gl.actif = true; appui = null; audio(); sons.prend();
      gl.perso = !!(jeu.T.saisit && jeu.T.saisit(gl.el, jeu.d));
      if (!gl.perso) {
        var r = gl.el.getBoundingClientRect(), f = gl.el.cloneNode(true);
        f.classList.add('vol'); f.classList.remove('choisi'); f.removeAttribute('data-p'); f.removeAttribute('data-id'); f.style.width = r.width + 'px'; f.style.height = r.height + 'px'; f.setAttribute('aria-hidden', 'true'); f.tabIndex = -1;
        document.body.appendChild(f); gl.fantome = f; gl.w = r.width; gl.h = r.height; gl.el.classList.add('part');
      }
    }
    if (gl.fantome) { gl.fantome.style.left = (x - gl.w / 2) + 'px'; gl.fantome.style.top = (y - gl.h * 0.62) + 'px'; }
    if (jeu.T.suit) jeu.T.suit(gl.el, x, y, jeu.d);
    if (ev.cancelable) ev.preventDefault();
  });
  function leve(ev) {
    var g = gl, a = appui, annule = ev.type === 'pointercancel';
    if (g && ev.pointerId === g.id) {
      gl = null;
      if (g.actif) {
        if (g.fantome) g.fantome.remove(); g.el.classList.remove('part'); appui = null;
        if (!jeu.T || !jeu.d) return;
        var sous = annule ? null : document.elementFromPoint(ev.clientX, ev.clientY);
        if (jeu.T.lache) jeu.T.lache(g.el, sous, jeu.d, ev.clientX, ev.clientY);
        return;
      }
    }
    if (!a || ev.pointerId !== a.id) return;
    appui = null;
    if (annule || !a.cible || Math.hypot(ev.clientX - a.x, ev.clientY - a.y) > 14) return;
    if (!a.cible.isConnected || a.cible.disabled) return;          // la carte peut rétrécir sous le doigt : on se fie au point d’appui
    if (corps.contains(a.cible)) active(a.cible);
    else if (a.cible.tagName === 'BUTTON') { deja = a.cible; setTimeout(function () { deja = null; }, 500); a.cible.click(); }      // Continuer, réécouter, le son…
  }
  var deja = null;
  document.addEventListener('click', function (ev) { if (deja && ev.detail > 0 && ev.target.closest && ev.target.closest('button') === deja) { ev.stopPropagation(); ev.preventDefault(); } }, true);
  document.addEventListener('pointerup', leve); document.addEventListener('pointercancel', leve);

  /* ───────── la fête, et le défi à faire en vrai ───────── */
  function feter() {
    toutArreter();
    var m = jeu.m, deja = estFait(m), paquet = '', offert = false, nb, raison, suivant = -1, e = jeu.erreurs === 0 ? 3 : jeu.erreurs <= 3 ? 2 : 1, avant = grade().rang;
    if (!deja) { try { if (joueur()) JR.resultat(jeu.erreurs <= (age === 9 ? 3 : 2)); } catch (err) { /* sans joueur */ } }     // avant noter() : la sauvegarde ferait compter la réussite deux fois
    if (!deja) memo.fait[age].push(m.id);
    memo.etoiles[age][m.id] = Math.max(e, memo.etoiles[age][m.id] || 0);
    nb = memo.fait[age].length;
    // toutes les trois activités réussies : un paquet de cartes, une seule fois par palier et par âge
    raison = 'maison-' + age + '-' + Math.floor(nb / 3);
    if (!deja && nb % 3 === 0 && !memo.paquets[raison]) {
      var demande = false;
      try { if (window.Paquet && window.Paquet.donner) { paquet = window.Paquet.donner(age === 4 ? '4' : '7', raison) || ''; demande = true; } } catch (err) { paquet = ''; }
      memo.paquets[raison] = demande ? 1 : 0; offert = true;
    }
    noter();
    missions.forEach(function (x, i) { if (suivant < 0 && !estFait(x) && ouvert(i)) suivant = i; });
    var tout = nb === missions.length && !deja, g = grade(), promu = !deja && g.rang > avant, vrai = !!memo.defis[age][m.id];
    var titre = tout ? 'Tu es un grand de la maison\u00a0!' : 'Activité réussie\u00a0!';
    $('#fete').innerHTML = '<div class="carton' + (offert ? ' garni' : '') + '"><div class="haut"><div class="chef">' + D.svg(D.tete(guide(), 'joie')) + '</div><div><div class="etoiles" aria-label="' + e + ' étoile' + (e > 1 ? 's' : '') + ' sur 3">' + [1, 2, 3].map(function (x) { return '<i' + (x <= e ? '' : ' class="vide"') + '>★</i>'; }).join('') + '</div>' +
      '<h2>' + titre + '</h2></div></div>' + (promu ? '<p class="promu">Tu deviens <b>' + g.nom + '</b>\u00a0!</p>' : '') + '<p class="retenir"><b>À retenir\u00a0:</b> ' + m.retenir + '</p>' +
      '<button type="button" class="defi' + (vrai ? ' coche' : '') + '" id="defiVrai" data-id="' + m.id + '" aria-pressed="' + vrai + '"><span class="image">' + D.un('maison') + '</span><span class="quoi"><b>Ton défi en vrai</b>' + m.defi + '</span><span class="case" aria-hidden="true"></span></button>' +
      (offert ? '<div class="cadeau"><span class="cartes" aria-hidden="true"><i></i><i></i><i></i></span><p><b>' + nb + ' activités réussies\u00a0!</b>' +
        (paquet ? ' Tu gagnes un paquet de cartes.</p><a class="btn or petit" href="' + paquet + '">Ouvrir mon paquet</a>' : ' Quel beau travail\u00a0!</p>') + '</div>' : '') +
      '<div class="suite">' + (suivant >= 0 ? '<button type="button" class="btn" id="suivant">Activité suivante</button>' : '') + '<button type="button" class="btn clair" id="encore">Rejouer</button><button type="button" class="btn clair" id="versFoyer">La maison</button></div></div>';
    montrer('fete');
    sons.bravo();
    var r = $('#fete .carton').getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + 40, 26);
    direHors('Bravo\u00a0! ' + titre + (promu ? ' Tu deviens ' + g.nom + '\u00a0!' : '') + ' Et maintenant, ton défi en vrai\u00a0: ' + m.defi + (offert && paquet ? ' Et tu gagnes un paquet de cartes\u00a0!' : '') + (age === 4 && suivant >= 0 ? ' Touche le bouton rouge pour continuer.' : ''));
    if ($('#suivant')) $('#suivant').addEventListener('click', function () { audio(); lancer(suivant); });
    $('#encore').addEventListener('click', function () { audio(); lancer(jeu.k); });
    $('#versFoyer').addEventListener('click', function () { audio(); foyer(m.id); });
    $('#defiVrai').addEventListener('click', function () { audio(); cocher(m.id, this); });
    var b = $('#suivant') || $('#versFoyer'); if (b) b.focus({ preventScroll: true });
  }

  /* ───────── les boutons de toujours ───────── */
  $('#age4').addEventListener('click', function () { audio(); choisirAge(4); });
  $('#age7').addEventListener('click', function () { audio(); choisirAge(serieDe(7)); });
  $('#plusFacile').addEventListener('click', function () { audio(); choisirAge(age === 9 ? 7 : 4); }); $('#plusDifficile').addEventListener('click', function () { audio(); choisirAge(age === 4 ? 7 : 9); });
  $('#pieces').addEventListener('click', function (ev) { var b = ev.target.closest && ev.target.closest('.mission'); if (!b || b.disabled) return; audio(); lancer(+b.getAttribute('data-i')); });
  $('#versDefis').addEventListener('click', function () { audio(); defis(); });
  $('#defis').addEventListener('click', function (ev) { var b = ev.target.closest && ev.target.closest('.defi'); if (b) { audio(); cocher(b.dataset.id, b); } });
  $('#maison').addEventListener('click', function () { audio(); if (document.body.dataset.ecran === 'foyer') accueil(); else foyer(); });
  function redire() {
    if (document.body.dataset.ecran !== 'jeu') { audio(); dire(hors); return; }
    audio(); if (jeu.d) dire(jeu.parle || texte.textContent);
  }
  $('#redire').addEventListener('click', redire); $('#tete').addEventListener('click', redire);
  btnSuite.addEventListener('click', function () { audio(); suite(); });
  // le « click » ne sert plus qu'au clavier et aux lecteurs d'écran (detail vaut 0) : la souris et le doigt passent par leve()
  function clic(ev) { if (ev.detail > 0 && window.PointerEvent) return; if (ev.target.closest) active(ev.target.closest(CIBLES)); }
  scene.addEventListener('click', clic); bas.addEventListener('click', clic);
  document.addEventListener('keydown', function (ev) {
    var ecran = document.body.dataset.ecran;
    if (ev.key === 'Escape' && ecran !== 'accueil') { if (ecran === 'foyer') accueil(); else foyer(); return; }
    if (ecran !== 'jeu' || !jeu.T || !jeu.d) return;
    // sur ce qui n'est pas un vrai bouton (zones, ronds du dessin), Entrée ou Espace valent un clic
    var g = ev.target.closest && ev.target.closest('[role="button"]');
    if (g && g.tagName !== 'BUTTON' && ev.target === g && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); audio(); if (jeu.T.clic) jeu.T.clic(g, jeu.d); }
  });
  var refait = 0;
  function redessine() { clearTimeout(refait); refait = setTimeout(dessine, 60); }
  window.addEventListener('resize', redessine);
  if (window.ResizeObserver) { var ro = new ResizeObserver(redessine); ro.observe(scene); ro.observe(bas); }
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('#son').addEventListener('click', function () { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else { audio(); sons.plop(); } });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { if (window.speechSynthesis) speechSynthesis.cancel(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });

  majSon();
  AccueilMaison({ sons: sons, note: note, audio: audio, dire: dire, bonjour: function () { direHors(BONJOUR); } });
  M.jeu = jeu; M.solution = function () { return jeu.T && jeu.T.solution ? jeu.T.solution(jeu.d) : null; };
  accueil();
})();
