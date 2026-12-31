// Mission planètes : le jeu. Une scène SVG (1200 × 620) où l'on pilote une petite fusée ; trois séries de dix missions (la troisième est dans grands.js).
// Aucune donnée ne sort du navigateur : seuls le journal de bord et le réglage du son sont gardés sur l'appareil.
(function () {
  'use strict';
  var D = window.Dessins, P = window.Physique, NS = 'http://www.w3.org/2000/svg';
  var $ = function (s) { return document.querySelector(s); };
  var CALME = window.matchMedia ? window.matchMedia('(prefers-reduced-motion: reduce)') : { matches: false };
  var scene = $('#scene');

  /* ───────────────────────── ce qu'on sait des astres (faits vérifiés) ───────────────────────── */
  // Diamètres : Soleil 1 392 700 km, Mercure 4 879, Vénus 12 104, Terre 12 742, Lune 3 475, Mars 6 779,
  // Jupiter 139 820, Saturne 116 460, Uranus 50 724, Neptune 49 244 (valeurs NASA arrondies).
  var A = {
    soleil: { nom: 'le Soleil', court: 'Soleil', r: 100,
      f4: 'Le Soleil est une étoile. Il nous donne la lumière et la chaleur. Ne le regarde jamais en face : il abîme les yeux.',
      f7: 'Le Soleil est une étoile : une énorme boule de gaz très chaude, environ 109 fois plus large que la Terre. Ne le regarde jamais en face : il abîme les yeux.' },
    mercure: { nom: 'Mercure', court: 'Mercure', r: 40,
      f4: 'Mercure est la plus petite planète. C’est la plus proche du Soleil.',
      f7: 'Mercure est la plus petite planète et la plus proche du Soleil. Elle en fait le tour en 88 jours seulement.' },
    venus: { nom: 'Vénus', court: 'Vénus', r: 58,
      f4: 'Vénus est la planète la plus chaude. Elle brille très fort dans le ciel.',
      f7: 'Vénus est la planète la plus chaude : environ 460 degrés ! Elle est presque aussi grande que la Terre.' },
    terre: { nom: 'la Terre', court: 'Terre', r: 62,
      f4: 'La Terre, c’est notre planète. Elle est bleue à cause de l’eau des océans.',
      f7: 'La Terre tourne sur elle-même en 24 heures : c’est le jour et la nuit. Elle fait le tour du Soleil en un an.' },
    lune: { nom: 'la Lune', court: 'Lune', r: 42,
      f4: 'La Lune tourne autour de la Terre. Elle brille parce que le Soleil l’éclaire.',
      f7: 'La Lune tourne autour de la Terre en 27 jours environ. Elle ne fabrique pas de lumière : elle renvoie celle du Soleil.' },
    mars: { nom: 'Mars', court: 'Mars', r: 52,
      f4: 'Mars est la planète rouge. Son sol est couleur de rouille.',
      f7: 'Mars est rouge à cause de la rouille de son sol. Elle est environ deux fois moins large que la Terre.' },
    jupiter: { nom: 'Jupiter', court: 'Jupiter', r: 96,
      f4: 'Jupiter est la plus grosse planète. Sa tache rouge est une tempête géante.',
      f7: 'Jupiter est la plus grosse planète : environ 11 fois plus large que la Terre. Sa Grande Tache rouge est une tempête plus large que notre planète.' },
    saturne: { nom: 'Saturne', court: 'Saturne', r: 66,
      f4: 'Saturne a de grands anneaux, faits de morceaux de glace et de roche.',
      f7: 'Les anneaux de Saturne sont faits de morceaux de glace et de roche. Saturne est environ 9 fois plus large que la Terre.' },
    uranus: { nom: 'Uranus', court: 'Uranus', r: 56,
      f4: 'Uranus est une planète glacée, très loin du Soleil.',
      f7: 'Uranus est une géante de glace, environ 4 fois plus large que la Terre. Elle tourne couchée sur le côté, comme une boule qui roule.' },
    neptune: { nom: 'Neptune', court: 'Neptune', r: 56,
      f4: 'Neptune est la planète la plus éloignée du Soleil. Il y fait très froid.',
      f7: 'Neptune est la planète la plus éloignée du Soleil : il lui faut 165 ans pour en faire le tour. Ses vents sont les plus rapides du Système solaire.' }
  };
  var ORDRE = ['mercure', 'venus', 'terre', 'mars', 'jupiter', 'saturne', 'uranus', 'neptune'];
  var CARNET = ['soleil', 'mercure', 'venus', 'terre', 'lune', 'mars', 'jupiter', 'saturne', 'uranus', 'neptune'];
  var ECH = {
    choix: 'Trois ou quatre photos à choisir : ce n’est pas une carte du ciel.',
    vraies: 'Ici, les tailles sont vraies, comparées entre elles. Les distances, non : il faudrait un écran de plusieurs kilomètres.',
    base: 'Dessin pas à l’échelle : en vrai, les astres sont bien plus éloignés les uns des autres.',
    taille: 'Tailles rapprochées pour tenir à l’écran : en vrai, le Soleil est 109 fois plus large que la Terre.',
    taille2: 'Tailles rapprochées pour tenir à l’écran : en vrai, Jupiter est 11 fois plus large que la Terre.',
    ordre: 'Tailles et distances pas à l’échelle : en vrai, Neptune est 30 fois plus loin du Soleil que la Terre.',
    lancer: 'Jouet de gravité : tailles, distances et forces ne sont pas à l’échelle.',
    jour: 'Vue du dessus du pôle Nord. Pas à l’échelle : en vrai, le Soleil est à 150 millions de kilomètres.',
    saisons: 'Pas à l’échelle. L’axe garde toujours la même inclinaison pendant que la Terre tourne autour du Soleil.',
    phases: 'Vue du dessus. Pas à l’échelle : en vrai, la Lune est à 384 000 km, 30 fois la largeur de la Terre.'
  };

  /* ───────────────────────── les missions ───────────────────────── */
  var M4 = [
    { type: 'trouve', cible: 'soleil', choix: ['terre', 'soleil', 'lune'], img: ['fusee', 'soleil', 'doigt'],
      t: 'Où est le Soleil ?', d: 'Touche le Soleil : ta fusée y va !',
      bravo: 'Oui, c’est le Soleil ! C’est une étoile : elle nous donne la lumière et la chaleur. En vrai, ne le regarde jamais en face : il abîme les yeux.', visite: ['soleil'] },
    { type: 'trouve', cible: 'terre', choix: ['mars', 'lune', 'terre'], img: ['fusee', 'terre', 'doigt'],
      t: 'Où est la Terre ?', d: 'Touche la Terre, notre planète.',
      bravo: 'Oui, c’est la Terre, notre planète ! Elle est bleue à cause de l’eau des océans.', visite: ['terre'] },
    { type: 'trouve', cible: 'lune', choix: ['lune', 'soleil', 'saturne'], img: ['fusee', 'lune', 'doigt'],
      t: 'Où est la Lune ?', d: 'Touche la Lune.',
      bravo: 'Oui, c’est la Lune ! Elle tourne autour de la Terre.', visite: ['lune'] },
    { type: 'range', critere: 'taille', items: ['lune', 'terre', 'soleil'], r: { lune: 36, terre: 62, soleil: 92 }, img: ['petitGrand', 'glisse'], ech: 'taille',
      t: 'Du plus petit au plus grand', d: 'Glisse chaque astre dans le rond à sa taille.',
      bravo: 'Bravo ! La Lune est plus petite que la Terre. Et le Soleil est beaucoup, beaucoup plus gros !', visite: [] },
    { type: 'trouve', cible: 'saturne', choix: ['jupiter', 'saturne', 'terre', 'mars'], img: ['fusee', 'saturne', 'doigt'],
      t: 'Où est Saturne ?', d: 'Touche la planète qui a de grands anneaux.',
      bravo: 'Oui, c’est Saturne ! Ses anneaux sont faits de morceaux de glace et de roche.', visite: ['saturne'] },
    { type: 'trouve', cible: 'mars', choix: ['terre', 'jupiter', 'mars', 'lune'], img: ['fusee', 'mars', 'doigt'],
      t: 'Où est Mars ?', d: 'Touche la planète rouge.',
      bravo: 'Oui, c’est Mars, la planète rouge ! Son sol est couleur de rouille.', visite: ['mars'] },
    { type: 'jour', depart: 250, img: ['tourne', 'jour', 'nuit'], visite: [],
      etapes: [
        { h: 12, tol: 45, t: 'Fais le jour !', d: 'Tourne la Terre : mets la maison en face du Soleil.', ok: 'Il fait jour ! La maison est en face du Soleil.' },
        { h: 0, tol: 45, t: 'Fais la nuit !', d: 'Tourne encore la Terre : mets la maison dans l’ombre, dos au Soleil.', ok: 'Il fait nuit.' }],
      bravo: 'Bravo ! La Terre tourne comme une toupie. Face au Soleil, il fait jour. Dos au Soleil, il fait nuit.' },
    { type: 'trouve', cible: 'jupiter', choix: ['mars', 'jupiter', 'terre'], img: ['fusee', 'jupiter', 'doigt'],
      t: 'Où est Jupiter ?', d: 'Touche la planète rayée, avec une tache rouge.',
      bravo: 'Oui, c’est Jupiter, la plus grosse des planètes ! Sa tache rouge est une tempête géante.', visite: ['jupiter'] },
    { type: 'range', critere: 'taille', items: ['lune', 'mars', 'terre', 'jupiter'], r: { lune: 32, mars: 46, terre: 62, jupiter: 96 }, img: ['petitGrand', 'glisse'], ech: 'taille2',
      t: 'Du plus petit au plus grand', d: 'Glisse chaque astre dans le rond à sa taille.',
      bravo: 'Bravo ! Jupiter est énorme : il faudrait plus de mille Terres pour faire une boule aussi grosse.', visite: [] },
    { type: 'poussee', img: ['fusee', 'lune'], ech: 'lancer',
      t: 'Envoie la fusée sur la Lune !', d: 'Choisis la poussée : petite, moyenne ou grande.',
      bravo: 'Bravo, la fusée est sur la Lune ! La Terre attire tout vers elle : c’est la gravité. Il faut pousser fort pour partir… mais pas trop !', visite: [] }
  ];
  var M7 = [
    { type: 'range', critere: 'soleil', items: ['mercure', 'venus', 'terre', 'mars'], img: ['soleil', 'glisse'], ech: 'ordre',
      t: 'Les quatre planètes de roche', d: 'Range-les de la plus proche du Soleil à la plus lointaine : glisse chaque planète sur son orbite, son chemin autour du Soleil.',
      bravo: 'Mercure, Vénus, la Terre et Mars : ce sont les quatre planètes rocheuses, les plus proches du Soleil.', visite: ['mercure', 'venus', 'terre', 'mars'] },
    { type: 'lancer', niveau: 'lune', img: ['fusee', 'lune'], ech: 'lancer',
      t: 'Cap sur la Lune !', d: 'Tire la flèche pour viser et régler la force, puis décolle. Attention : la Terre attire ta fusée et courbe sa route.',
      bravo: 'Alunissage réussi ! La gravité de la Terre a courbé ta route. En vrai, les astronautes d’Apollo ont mis environ trois jours pour atteindre la Lune.', visite: ['lune'] },
    { type: 'range', critere: 'soleil', items: ['jupiter', 'saturne', 'uranus', 'neptune'], deja: ['mercure', 'venus', 'terre', 'mars'], img: ['soleil', 'glisse'], ech: 'ordre',
      t: 'Les quatre planètes géantes', d: 'Continue après Mars : place les géantes, de la plus proche du Soleil à la plus lointaine.',
      bravo: 'Jupiter et Saturne sont des géantes de gaz. Uranus et Neptune sont des géantes de glace.', visite: ['jupiter', 'saturne', 'uranus', 'neptune'] },
    { type: 'jour', depart: 250, img: ['tourne', 'jour', 'nuit'], visite: ['soleil'],
      etapes: [
        { h: 12, tol: 20, t: 'Mets la maison à midi', d: 'Fais tourner la Terre : à midi, la maison est juste en face du Soleil.', ok: 'Il est midi au soleil : c’est le moment où il est le plus haut dans le ciel.' },
        { h: 0, tol: 20, t: 'Et maintenant, minuit', d: 'À minuit, la maison tourne le dos au Soleil.', ok: 'Il est minuit.' }],
      bravo: 'Ce n’est pas le Soleil qui tourne autour de nous : c’est la Terre qui tourne sur elle-même, un tour en 24 heures.' },
    { type: 'lancer', niveau: 'saturne', img: ['fusee', 'jupiter', 'saturne'], ech: 'lancer',
      t: 'Comme les sondes Voyager', d: 'Jupiter est sur ta route. Sers-toi de sa gravité : passe à côté d’elle, elle courbera ta trajectoire vers Saturne.',
      bravo: 'Bien joué ! Les sondes Voyager ont vraiment utilisé la gravité de Jupiter pour filer vers Saturne.', visite: [] },
    { type: 'jour', depart: 20, img: ['tourne', 'jour', 'nuit'], visite: [],
      etapes: [
        { h: 6, tol: 20, t: 'Fais lever le Soleil', d: 'La Terre tourne dans le sens de la flèche. Place la maison là où elle sort de la nuit.', ok: 'C’est le matin : la maison entre dans la lumière.' },
        { h: 18, tol: 20, t: 'Fais coucher le Soleil', d: 'Place maintenant la maison là où elle entre dans la nuit.', ok: 'C’est le soir.' }],
      bravo: 'Le Soleil ne se lève pas vraiment : c’est la Terre qui, en tournant, nous emmène vers la lumière le matin et vers l’ombre le soir.' },
    { type: 'phases', depart: 300, img: ['lune', 'glisse'], visite: [],
      etapes: [
        { phi: 180, t: 'Fais une pleine Lune', d: 'Déplace la Lune autour de la Terre. Le Soleil éclaire toujours une moitié de la Lune : où la placer pour voir toute sa face éclairée ?', ok: 'Pleine Lune ! Depuis la Terre, on voit toute la face éclairée.' },
        { phi: 0, t: 'Fais une nouvelle Lune', d: 'Où placer la Lune pour ne voir que sa moitié dans l’ombre ?', ok: 'Nouvelle Lune : la moitié éclairée est de l’autre côté, on ne la voit pas.' }],
      bravo: 'La Lune ne change pas de forme : selon sa place, on voit plus ou moins sa moitié éclairée. En vrai, elle passe un peu au-dessus ou en dessous de la ligne Terre-Soleil : c’est pour cela qu’il n’y a pas d’éclipse chaque mois.' },
    { type: 'phases', depart: 200, img: ['lune', 'glisse'], visite: [],
      etapes: [
        { phi: 90, t: 'Fais un premier quartier', d: 'Vue de France, on doit voir la moitié droite de la Lune éclairée.', ok: 'Premier quartier !' },
        { phi: 270, t: 'Fais un dernier quartier', d: 'Cette fois, c’est la moitié gauche qui doit être éclairée.', ok: 'Dernier quartier !' }],
      bravo: 'Nouvelle Lune, premier quartier, pleine Lune, dernier quartier : le cycle recommence tous les 29 jours et demi.' },
    { type: 'range', critere: 'soleil', items: ORDRE.slice(), img: ['soleil', 'glisse'], ech: 'ordre',
      t: 'Les huit planètes dans l’ordre', d: 'Du Soleil jusqu’au bout du Système solaire : replace les huit planètes sur leurs orbites.',
      bravo: 'Mercure, Vénus, Terre, Mars, Jupiter, Saturne, Uranus, Neptune ! Pour t’en souvenir : « Me Voici Tout Mouillé, J’ai Suivi Un Nuage ».', visite: [] },
    { type: 'lancer', niveau: 'uranus', img: ['fusee', 'uranus'], ech: 'lancer',
      t: 'Le grand voyage', d: 'Jupiter et Saturne attirent toutes les deux ta fusée. Trouve la route jusqu’à Uranus !',
      bravo: 'Mission réussie ! La sonde Voyager 2 a été la première à survoler Uranus, en 1986, puis Neptune, en 1989.', visite: [] }
  ];

  /* ───────────────────────── sons (Web Audio) et voix ───────────────────────── */
  var ctx = null, muet = false, voix = null;
  try { muet = localStorage.getItem('planetes-muet') === '1'; } catch (e) { /* pas de stockage : son allumé */ }
  function audio() {
    if (muet) return null;
    if (!ctx) { var C = window.AudioContext || window.webkitAudioContext; if (C) { try { ctx = new C(); } catch (e) { ctx = null; } } }
    if (ctx && ctx.state === 'suspended') ctx.resume();
    return ctx;
  }
  function note(f, quand, duree, vol, forme, f2) {
    var c = audio(); if (!c) return;
    var o = c.createOscillator(), g = c.createGain(), t = c.currentTime + quand;
    o.type = forme || 'sine'; o.frequency.setValueAtTime(f, t);
    if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + duree);
    g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(vol, t + .015); g.gain.exponentialRampToValueAtTime(.0008, t + duree);
    o.connect(g); g.connect(c.destination); o.start(t); o.stop(t + duree + .05);
  }
  var bruit = null;
  function souffle(duree, vol) {
    var c = audio(); if (!c) return;
    var n = Math.floor(c.sampleRate * duree), b = bruit;
    if (!b || b.length !== n) {   // le bruit du décollage est fabriqué une seule fois (40 000 tirages au sort à chaque toucher faisaient attendre la tablette)
      b = bruit = c.createBuffer(1, n, c.sampleRate); var d = b.getChannelData(0);
      for (var i = 0; i < n; i++) d[i] = Math.random() * 2 - 1;
    }
    var s = c.createBufferSource(), f = c.createBiquadFilter(), g = c.createGain(), t = c.currentTime;
    s.buffer = b; f.type = 'bandpass'; f.Q.value = .8; f.frequency.setValueAtTime(300, t); f.frequency.exponentialRampToValueAtTime(2400, t + duree);
    g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(vol, t + duree * .25); g.gain.exponentialRampToValueAtTime(.0008, t + duree);
    s.connect(f); f.connect(g); g.connect(c.destination); s.start(t);
  }
  var SON = {
    tap: function () { note(660, 0, .09, .08, 'triangle'); },
    pose: function (k) { note(392 * Math.pow(1.122, k || 0), 0, .22, .12, 'triangle'); note(784 * Math.pow(1.122, k || 0), .05, .25, .05); },
    non: function () { note(240, 0, .22, .09, 'sine', 180); },
    vol: function () { souffle(.9, .12); note(180, 0, .7, .05, 'sawtooth', 520); },
    tampon: function () { note(140, 0, .12, .16, 'square', 70); note(1175, .06, .3, .05); },
    etape: function () { note(659, 0, .18, .1, 'triangle'); note(880, .12, .3, .1, 'triangle'); },
    bravo: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * .11, .4, .1, 'triangle'); note(f * 2, i * .11, .3, .03); }); },
    fete: function () {
      var air = [[523, 1], [523, .5], [659, .5], [784, 1], [659, .5], [784, .5], [1047, 2], [880, .5], [1047, .5], [1175, 1], [1047, .5], [1175, .5], [1319, 3]], x = 0;
      air.forEach(function (n) { note(n[0], x, n[1] * .34, .1, 'triangle'); note(n[0] / 2, x, n[1] * .3, .05); x += n[1] * .19; });
    }
  };
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
  }
  var dernierDit = '';
  function dire(txt) {
    dernierDit = txt;
    if (muet || !window.speechSynthesis) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(String(txt).replace(/[«»]/g, ''));
      u.lang = 'fr-FR'; u.rate = .92; u.pitch = 1.08; if (voix) u.voice = voix;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : les images et le texte suffisent */ }
  }

  /* ───────────────────────── petits outils ───────────────────────── */
  var age = 4, missions = M4, idx = 0, occupe = false, jeton = 0, minuteries = [], nettoyages = [], journal = {}, F = null;
  try { journal = JSON.parse(localStorage.getItem('planetes-journal') || '{}'); } catch (e) { journal = {}; }
  if (!journal || typeof journal !== 'object' || Array.isArray(journal)) journal = {};   // mémoire abîmée : on repart d'un journal vide
  // où l'enfant en est, par âge : quitter ou recharger la page en pleine partie ne fait pas tout recommencer
  var progres = {}, sonde = null;   // sonde : ce que la mission en cours attend (pour verifier.js)
  try { progres = JSON.parse(localStorage.getItem('planetes-progres') || '{}'); } catch (e) { progres = {}; }
  if (!progres || typeof progres !== 'object') progres = {};
  function retenir(a, i) {
    progres[a] = i;
    try { localStorage.setItem('planetes-progres', JSON.stringify(progres)); } catch (e) { /* gardé le temps de la partie */ }
  }
  /* le niveau suit l'enfant (joueurs/joueurs.js) : un niveau par mission ; sans joueur choisi, chaque porte garde sa série */
  var SERIES = [4, 7, 9], M9 = window.MissionsGrandes || [], JR = window.Joueurs, ouvertes = {};
  var NIVEAUX = { 4: [3, 3.3, 3.6, 3.9, 4.2, 4.5, 4.8, 5.1, 5.4, 5.7], 7: [6, 6.3, 6.6, 6.9, 7.2, 7.5, 7.8, 8.1, 8.4, 8.7], 9: [8.8, 9.3, 9.8, 10.3, 10.8, 11.2, 11.7, 12.2, 12.7, 13.3] };
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return !!progres['fini' + a]; }
  function choisirPorte(p) { return p === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && (progres[9] > 0 || finie(9))) ? 9 : p; }
  function dAvance(a) {
    if (!joueur()) return 0;
    var porte = a === 4 ? 4 : 7;
    if (document.documentElement.getAttribute('data-palier') === String(porte)) ouvertes[porte] = JR.avance(porte === 4 ? NIVEAUX[4] : NIVEAUX[7].concat(NIVEAUX[9]));
    return Math.max(0, Math.min(9, (ouvertes[porte] || 0) - (a === 9 ? 10 : 0)));
  }
  var fautes = 0, jugee = {};      // chaque mission ne compte qu'une fois par visite
  function avis(bien) { var k = age + '-' + idx; if (joueur() && !jugee[k]) { jugee[k] = 1; JR.resultat(bien); } }
  function majSeries() {
    var i = SERIES.indexOf(age);
    $('#plusFacile').hidden = i < 1;
    $('#plusDifficile').hidden = i > 1 || i === 1 && !(finie(7) || progres[9] > 0 || cran() >= 8.8);
  }
  function reprise(a) { var i = progres[a]; return typeof i === 'number' && i > 0 && i < 10 && i % 1 === 0 ? i : 0; }

  function el(tag, attrs, parent) {
    var e = document.createElementNS(NS, tag);
    for (var k in attrs) e.setAttribute(k, attrs[k]);
    (parent || scene).appendChild(e); return e;
  }
  function gr(html, parent, attrs) { var e = el('g', attrs || {}, parent); if (html) e.innerHTML = html; return e; }
  function tr(e, x, y, extra) { e.setAttribute('transform', 'translate(' + x.toFixed(1) + ',' + y.toFixed(1) + ')' + (extra || '')); }
  function plusTard(f, ms) { var j = jeton; minuteries.push(setTimeout(function () { if (j === jeton) f(); }, ms)); }
  function toutArreter() {
    jeton++; minuteries.forEach(clearTimeout); minuteries = [];
    nettoyages.forEach(function (f) { f(); }); nettoyages = [];
    occupe = false; sonde = null; if (window.speechSynthesis) speechSynthesis.cancel();
  }
  // animation de 0 à 1 ; avec « moins d'animations », on arrive tout de suite
  function anime(ms, pas, fin) {
    var j = jeton, t0 = null;
    if (CALME.matches) { pas(1); if (fin) plusTard(fin, 30); return; }
    requestAnimationFrame(function f(t) {
      if (j !== jeton) return;
      if (t0 === null) t0 = t;
      var k = Math.min(1, (t - t0) / ms); pas(k);
      if (k < 1) requestAnimationFrame(f); else if (fin) fin();
    });
  }
  function doux(k) { return k < .5 ? 2 * k * k : 1 - Math.pow(-2 * k + 2, 2) / 2; }
  function pt(e) {
    var p = scene.createSVGPoint(); p.x = e.clientX; p.y = e.clientY;
    var m = scene.getScreenCTM(); if (!m) return { x: 0, y: 0 };
    p = p.matrixTransform(m.inverse()); return { x: p.x, y: p.y };
  }
  function versEcran(x, y) {
    var p = scene.createSVGPoint(); p.x = x; p.y = y; p = p.matrixTransform(scene.getScreenCTM()); return { x: p.x, y: p.y };
  }
  function ecoute(cible, type, f, opt) { cible.addEventListener(type, f, opt); nettoyages.push(function () { cible.removeEventListener(type, f, opt); }); }
  function bouton(e, nom, f) {
    e.setAttribute('role', 'button'); e.setAttribute('tabindex', '0'); e.setAttribute('aria-label', nom); e.classList.add('btn');
    e.addEventListener('click', f);
    e.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); f(ev); } });
  }
  function melange(t) {
    var a = t.slice(), i, j, x, pareil = true;
    for (var essai = 0; essai < 20 && pareil; essai++) {
      for (i = a.length - 1; i > 0; i--) { j = Math.floor(Math.random() * (i + 1)); x = a[i]; a[i] = a[j]; a[j] = x; }
      pareil = a.every(function (v, k) { return v === t[k]; });
    }
    return a;
  }
  function ecart(a, b) { return Math.abs(((a - b) % 360 + 540) % 360 - 180); }
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }

  function eclats(x, y, n) {
    if (CALME.matches) return;
    var boite = $('#eclats'), coul = ['#ffd84d', '#ff6b57', '#6fe3c1', '#fff6e0', '#6fd6ff'];
    for (var i = 0; i < (n || 14); i++) {
      var b = document.createElement('b'), a = Math.random() * 6.283, d = 50 + Math.random() * 110;
      b.textContent = i % 3 ? '★' : '✦'; b.style.left = x + 'px'; b.style.top = y + 'px'; b.style.color = coul[i % coul.length];
      b.style.setProperty('--dx', (Math.cos(a) * d).toFixed(0) + 'px'); b.style.setProperty('--dy', (Math.sin(a) * d).toFixed(0) + 'px');
      b.style.fontSize = (16 + Math.random() * 20).toFixed(0) + 'px';
      boite.appendChild(b); setTimeout(function (q) { q.remove(); }, 1100, b);
    }
  }

  /* ───────────────────────── la scène et la fusée ───────────────────────── */
  var couches = {};
  // écran debout : chaque mission se range autrement, plus haute que large, et montre seulement la partie utile de la scène
  function debout() { return window.innerHeight > window.innerWidth * 1.05; }
  function cadre(x, y, l, h) { scene.setAttribute('viewBox', [x, y, l, h].join(' ')); }
  function vider() {
    scene.innerHTML = ''; cadre(0, 0, 1200, 620);
    ['fond', 'corps', 'traces', 'dessus', 'haut'].forEach(function (n) { couches[n] = gr('', scene, { 'class': 'c-' + n }); });
    F = null;
  }
  // rayon d'une zone à toucher : au moins 44 px à l'écran, même quand la scène est toute petite (téléphone debout)
  function aire(r) { var m = scene.getScreenCTM(); return Math.max(r, m && m.a ? Math.min(74, 23 / m.a) : 0); }
  function corps(id, x, y, r, parent, opt) {
    var e = gr(D.astre(id, r, opt), parent || couches.corps, { 'class': 'corps' }); tr(e, x, y);
    el('circle', { r: aire(Math.max(r + 12, 50)), 'class': 'touche' }, e);
    e._ = { id: id, x: x, y: y, r: r }; return e;
  }
  function nommer(e, txt, dy, cote) {
    if (e.querySelector('.nom')) return;
    if (cote) { el('text', { 'class': 'nom', x: e._.r + (e._.id === 'saturne' ? 30 : 14), y: 9, 'text-anchor': 'start' }, e).textContent = txt; return; }
    var t = el('text', { 'class': 'nom', y: (dy !== undefined ? dy : e._.r + 34), 'text-anchor': 'middle' }, e); t.textContent = txt;
  }
  function fusee(x, y, cap, k) {
    F = { g: gr(D.fusee(), couches.dessus, { 'class': 'vaisseau' }), x: x, y: y, cap: cap || 0, k: k || 1 };
    poser(x, y, F.cap); return F;
  }
  function poser(x, y, cap) { F.x = x; F.y = y; F.cap = cap; tr(F.g, x, y, ' rotate(' + cap.toFixed(1) + ') scale(' + F.k + ')'); }
  function fumee(x, y) {
    if (CALME.matches) return;
    var c = el('circle', { cx: x.toFixed(1), cy: y.toFixed(1), r: 5, 'class': 'fumee' }, couches.traces);
    setTimeout(function () { c.remove(); }, 900);
  }
  // la fusée vole en courbe jusqu'à (x, y), puis se pose le nez à « capFin »
  function voler(x, y, fin, capFin) {
    var x0 = F.x, y0 = F.y, dx = x - x0, dy = y - y0, d = Math.sqrt(dx * dx + dy * dy) || 1;
    var cx = (x0 + x) / 2 + dy / d * d * .22, cy = (y0 + y) / 2 - Math.abs(dx) / d * d * .22, dernier = 0;
    F.g.classList.add('vole');
    anime(Math.max(550, Math.min(1500, d * 1.7)), function (k) {
      var u = doux(k), a = 1 - u;
      var px = a * a * x0 + 2 * a * u * cx + u * u * x, py = a * a * y0 + 2 * a * u * cy + u * u * y;
      var vx = 2 * a * (cx - x0) + 2 * u * (x - cx), vy = 2 * a * (cy - y0) + 2 * u * (y - cy);
      poser(px, py, k < 1 ? Math.atan2(vy, vx) * 180 / Math.PI : (capFin === undefined ? -35 : capFin));
      if (k - dernier > .04 && k < .95) { dernier = k; fumee(px, py); }
    }, function () { F.g.classList.remove('vole'); if (fin) fin(); });
  }

  /* ───────────────────────── consigne, avancement, écrans ───────────────────────── */
  function consigne(t, d, imgs, cls) {
    $('#titre').textContent = t; $('#detail').textContent = d || '';
    if (imgs) $('#images').innerHTML = imgs.map(function (i) { return D.ICONES[i] || D.vignette(i); }).join('');
    $('#consigne').className = cls || '';
  }
  function aide(txt) { fautes++; $('#detail').textContent = txt; $('#consigne').classList.add('aide'); dire(txt); }
  function route() {
    var o = $('#route'), s = '';
    for (var i = 0; i < missions.length; i++) s += '<li class="' + (i < idx ? 'fait' : i === idx ? 'ici' : '') + '"><span>' + (i + 1) + '</span></li>';
    o.innerHTML = s; o.setAttribute('aria-label', 'Mission ' + Math.min(idx + 1, missions.length) + ' sur ' + missions.length);
  }
  function ecran(nom) {
    document.body.dataset.ecran = nom;
    $('#accueil').hidden = nom !== 'titre'; $('#final').hidden = nom !== 'fin';
    $('#suivant').hidden = true; $('#decollage').hidden = true; $('#choix').hidden = true;
  }
  function compte() { var n = CARNET.filter(function (k) { return journal[k]; }).length; $('#compte').textContent = n; return n; }

  function mission() {
    toutArreter(); vider(); fautes = 0; $('#choix').hidden = true; majSeries();
    var m = missions[idx];
    document.body.dataset.type = m.type;
    $('#suivant').hidden = true; $('#decollage').hidden = true;
    $('#echelle').classList.remove('haut'); $('#echelle').textContent = ECH[m.ech || (m.type === 'jour' ? 'jour' : m.type === 'phases' ? 'phases' : m.type === 'trouve' ? 'choix' : 'base')];
    route();
    var e0 = m.etapes ? m.etapes[0] : m.questions ? { t: m.t, d: m.questions[0].q } : m;
    consigne(e0.t, e0.d, m.img);
    TYPES[m.type](m);
    dire(e0.t + ' ' + e0.d);
  }
  function reussi(m, x, y) {
    occupe = true; SON.bravo(); if (!m.questions) avis(fautes < 2);
    $('#choix').hidden = true;
    var p = versEcran(x === undefined ? 600 : x, y === undefined ? 300 : y);
    eclats(p.x, p.y, 18);
    $('#decollage').hidden = true;
    consigne(idx === missions.length - 1 ? 'Dernière mission réussie !' : 'Bravo, capitaine !', m.bravo, null, 'bravo');
    dire(m.bravo + (age === 4 ? ' Touche le bouton vert pour continuer.' : ''));
    tamponner(m.visite || [], p);
    if (PLAN) PLAN.noter('jeu-planetes', age, idx, ancien(age));
    idx++; route(); if (idx >= missions.length && !reste(age)) progres['fini' + age] = 1; retenir(age, idx >= missions.length ? 0 : idx);
    var b = $('#suivant');
    b.querySelector('span').textContent = idx < missions.length ? 'Mission suivante' : reste(age) ? 'Voir le plan' : 'Voir la fête';
    plusTard(function () { b.hidden = false; b.focus({ preventScroll: true }); }, 700);
  }

  /* ───────────────────────── journal de bord ───────────────────────── */
  function tamponner(ids, p) {
    var neufs = ids.filter(function (k) { return !journal[k]; });
    if (!neufs.length) return;
    neufs.forEach(function (k) { journal[k] = 1; });
    try { localStorage.setItem('planetes-journal', JSON.stringify(journal)); } catch (e) { /* le journal vivra le temps de la partie */ }
    var but = $('#carnet').getBoundingClientRect();
    neufs.forEach(function (k, i) {
      var d = document.createElement('div'); d.className = 'colle'; d.innerHTML = D.vignette(k);
      d.style.left = p.x + 'px'; d.style.top = p.y + 'px'; document.body.appendChild(d);
      var fin = function () { d.remove(); compte(); SON.tampon(); $('#carnet').classList.remove('boum'); void $('#carnet').offsetWidth; $('#carnet').classList.add('boum'); };
      if (CALME.matches || !d.animate) { setTimeout(fin, 200 + i * 150); return; }
      d.animate([
        { transform: 'translate(-50%,-50%) scale(.2) rotate(-20deg)', opacity: 0 },
        { transform: 'translate(-50%,-50%) translate(' + (i - (neufs.length - 1) / 2) * 70 + 'px,-70px) scale(1.25) rotate(8deg)', opacity: 1, offset: .35 },
        { transform: 'translate(-50%,-50%) translate(' + (but.left + but.width / 2 - p.x) + 'px,' + (but.top + but.height / 2 - p.y) + 'px) scale(.25) rotate(0deg)', opacity: 1 }
      ], { duration: 1300, delay: 250 + i * 220, easing: 'cubic-bezier(.4,0,.3,1)', fill: 'both' }).onfinish = fin;
    });
  }
  var avantJournal = null, avantDit = '';
  function ouvrirJournal() {
    avantJournal = document.activeElement; avantDit = dernierDit;
    var n = compte();
    $('#journalTitre').textContent = 'Journal de bord : ' + n + ' sur ' + CARNET.length;
    $('#pages').innerHTML = CARNET.map(function (k) {
      return journal[k]
        ? '<li><button type="button" data-k="' + k + '">' + D.vignette(k) + '<span>' + A[k].court + '</span></button></li>'
        : '<li><button type="button" class="vide" disabled aria-label="Astre pas encore visité"><i>?</i><span>à visiter</span></button></li>';
    }).join('');
    $('#fiche').innerHTML = n ? '<p class="invite">Touche un autocollant pour écouter ce que tu as découvert.</p>' : '<p class="invite">Ton journal est vide. Pars en mission pour gagner des autocollants !</p>';
    $('#journal').hidden = false; $('#fermer').focus();
    dire($('#fiche').textContent);
  }
  function fermerJournal() {
    $('#journal').hidden = true; dernierDit = avantDit; if (window.speechSynthesis) speechSynthesis.cancel();   // « Réécouter » redit la consigne, pas la fiche
    if (avantJournal && avantJournal.focus) avantJournal.focus();
  }
  $('#pages').addEventListener('click', function (e) {
    var b = e.target.closest('button[data-k]'); if (!b) return;
    var k = b.dataset.k, txt = age === 4 && document.body.dataset.ecran !== 'titre' ? A[k].f4 : A[k].f7;
    [].forEach.call(document.querySelectorAll('#pages button'), function (x) { x.classList.toggle('lu', x === b); });
    $('#fiche').innerHTML = D.vignette(k) + '<div><b>' + maj(A[k].nom) + '</b><p>' + txt + '</p></div>';
    $('#fiche').scrollIntoView({ block: 'nearest' });   // écran bas : la fiche s'ouvrait plus bas que la page visible
    SON.tap(); dire(txt);
  });

  /* ───────────────────────── mission « trouve » : piloter la fusée vers le bon astre ───────────────────────── */
  var TYPES = {};
  // un rond à toucher plus grand, là où les astres ont de la place : sur un téléphone tenu debout, tout est trois fois plus petit
  function large(e, r) { var t = e.querySelector('.touche'); if (+t.getAttribute('r') < r) t.setAttribute('r', r); }
  /* ───────────────────────── les vraies tailles, une fois l'astre trouvé ───────────────────────── */
  var KM = { soleil: 1392700, mercure: 4879, venus: 12104, terre: 12742, lune: 3475, mars: 6779, jupiter: 139820, saturne: 116460, uranus: 50724, neptune: 49244 };
  // mean diameters, NASA fact sheets ; the largest takes the room there is, the others follow: a dot stays a dot
  function vraiesTailles(ids) {
    var l = ids.slice().sort(function (a, b) { return KM[b] - KM[a]; }), grand = KM[l[0]], d = debout(), R = l[0] === 'saturne' ? 105 : 190, bas = d ? 560 : 500, x;
    [].slice.call(couches.corps.querySelectorAll('.corps')).forEach(function (e) { e.remove(); }); if (F) F.g.style.display = 'none';
    $('#echelle').textContent = ECH.vraies; $('#echelle').classList.add('haut'); var g = gr('', couches.corps, { 'class': 'vraies' }), larg = 0, rs = l.map(function (id) { return Math.max(1.3, R * KM[id] / grand); });
    rs.forEach(function (r, i) { larg += Math.max(2 * r * (l[i] === 'saturne' ? 2.2 : 1), 124) + 14; }); var cx = d ? 315 : 700, k = Math.min(1, (d ? 610 : 900) / larg); x = cx - larg * k / 2;
    l.forEach(function (id, i) {
      var r = rs[i] * k, w = Math.max(2 * r * (id === 'saturne' ? 2.2 : 1), 124 * k), e = corps(id, x + w / 2, bas - r - 60, r, g); x += w + 14 * k; e.querySelector('.touche').remove();
      if (r < 5) el('path', { d: 'M0,-34V' + (-r - 5) + 'M-6,-14L0,' + (-r - 5) + 'L6,-14', 'class': 'fleche' }, e);
      var t = el('text', { 'class': 'nom petit', y: r + 34, 'text-anchor': 'middle' }, e); t.textContent = A[id].court;
    });
    el('text', { 'class': 'nom petit', x: cx, y: bas - 60 - 2 * rs[0] * k - 26, 'text-anchor': 'middle' }, g).textContent = 'Leurs vraies tailles';
  }
  TYPES.trouve = function (m) {
    var c = 230, pos = m.choix.length === 3 ? [[460, 300], [715, 300], [970, 300]] : [[560, 185], [830, 185], [560, 440], [830, 440]];
    var base = { x: 190, y: 480 }, erreurs = 0, bon = null;
    if (debout()) { c = 250; pos = m.choix.length === 3 ? [[180, 160], [450, 160], [315, 430]] : [[180, 160], [450, 160], [180, 430], [450, 430]]; base = { x: 315, y: 690 }; cadre(0, 0, 630, 800); }
    fusee(base.x, base.y, -35, 1.6);
    sonde = function () { return { cible: m.cible, astres: [].map.call(couches.corps.querySelectorAll('.corps'), function (e) { return e._; }) }; };
    melange(m.choix).forEach(function (id, i) {   // jamais deux fois à la même place : il faut reconnaître l'astre, pas retenir l'endroit
      var r = id === 'saturne' ? 44 : id === 'soleil' ? 66 : 80, x = pos[i][0], y = pos[i][1], e = corps(id, x, y, r);      // the same size for all: these are pictures to choose from
      var k0 = document.createElementNS('http://www.w3.org/2000/svg', 'rect'); [['x', -c / 2], ['y', -c / 2], ['width', c], ['height', c], ['rx', 26], ['class', 'case']].forEach(function (a) { k0.setAttribute(a[0], a[1]); }); e.insertBefore(k0, e.firstChild); large(e, 104);
      if (id === m.cible) bon = e;
      bouton(e, 'Un astre', function () {
        if (occupe) return;
        occupe = true; SON.vol();
        var k = (r + 44) * .72;
        voler(x - k, y - k, function () {
          nommer(e, A[id].court, c / 2 - 12); e.setAttribute('aria-label', maj(A[id].nom));
          if (id === m.cible) { e.classList.add('gagne'); reussi(m, x, y); plusTard(function () { vraiesTailles(m.choix); }, 1100); return; }
          erreurs++; SON.non(); e.classList.remove('non'); void e.getBoundingClientRect(); e.classList.add('non');
          aide('Ça, c’est ' + A[id].nom + '. ' + m.d);
          if (erreurs >= 2) bon.classList.add('indice');
          plusTard(function () { voler(base.x, base.y, function () { occupe = false; }); }, 1000);
        }, 40);
      });
    });
  };

  /* ───────────────────────── mission « range » : par taille, ou depuis le Soleil ───────────────────────── */
  TYPES.range = function (m) {
    var taille = m.critere === 'taille', items = m.items, n = items.length, slots = [], objs = [], erreurs = 0, choisi = null, reste = n;
    var RO = { mercure: 22, venus: 30, terre: 31, mars: 25, jupiter: 52, saturne: 40, uranus: 36, neptune: 35 };
    function rayon(id) { return taille ? m.r[id] : RO[id]; }
    var haute = debout() && !taille;      // les orbites descendent, au lieu d'aller vers la droite
    if (debout()) { if (taille) cadre(270, 20, 660, 620); else cadre(0, 0, 600, 1010); }

    if (taille) {
      var esp = n === 3 ? 70 : 46, larg = -esp, x;
      items.forEach(function (id) { larg += 2 * rayon(id) + esp; });
      x = 600 - larg / 2;
      el('path', { d: 'M' + x + ',320L' + (x + larg) + ',308V332z', 'class': 'coin' }, couches.fond);
      items.forEach(function (id) { var r = rayon(id); slots.push({ id: id, x: x + r, y: 290 - r, r: r }); x += 2 * r + esp; });
      var vis = function (id) { return rayon(id) * (id === 'soleil' ? 1.4 : 1.08); }, ordre = melange(items), lt = -30;
      ordre.forEach(function (id) { lt += 2 * vis(id) + 30; });
      x = 600 - lt / 2;
      ordre.forEach(function (id) { var r = rayon(id), v = vis(id); objs.push({ id: id, r: r, x0: x + v, y0: 600 - v }); x += 2 * v + 30; });
    } else {
      var sx = haute ? 210 : -78, sy = haute ? -95 : 225;
      ORDRE.forEach(function (id, i) {
        var px = haute ? 210 : 172 + i * 129, py = haute ? 118 + i * 116 : sy;
        el('circle', { cx: sx, cy: sy, r: haute ? py - sy : px - sx, 'class': 'orbite' }, couches.fond);
        var s = { id: id, x: px, y: py, r: 34, rang: i + 1, actif: items.indexOf(id) >= 0 };
        if (m.deja && m.deja.indexOf(id) >= 0) { s.plein = true; s.deja = true; var d = corps(id, px, py, RO[id]); nommer(d, A[id].court, 70, haute); d.classList.add('pose'); }
        slots.push(s);
      });
      var so = corps('soleil', sx, sy, 150, couches.fond); so.classList.add('fixe');
      var pas = n === 8 ? 129 : 190;
      melange(items).forEach(function (id, i) { objs.push({ id: id, r: RO[id], x0: haute ? 480 : 600 + (i - (n - 1) / 2) * pas, y0: haute ? 524 + (i - (n - 1) / 2) * (n === 8 ? 116 : 200) : 480 }); });
    }
    slots.forEach(function (s) {
      s.g = gr('', couches.fond, { 'class': 'slot' + (s.plein ? ' plein' : '') + (s.actif === false ? ' loin' : '') }); tr(s.g, s.x, s.y);
      el('circle', { r: s.r + 5, 'class': 'rond' }, s.g);
      el('circle', { r: aire(Math.max(s.r + 14, taille ? 52 : haute ? 56 : 64)), 'class': 'touche' }, s.g);
      if (s.rang) { var t = el('text', { 'class': 'rang', x: haute ? -66 : 0, y: taille ? 0 : haute ? 12 : -52, 'text-anchor': 'middle' }, s.g); t.textContent = s.rang; }
      if (s.plein || s.actif === false) return;
      bouton(s.g, 'Une place libre', function () { if (choisi && !occupe && !s.plein) essayer(choisi, s); });
    });
    if (haute) fusee(500, 50, 160, 1.4); else fusee(taille ? debout() ? 340 : 90 : 1100, taille ? debout() ? 80 : 120 : 100, taille ? -20 : 160, 1.4);

    sonde = function () {
      return { objets: objs.map(function (o) { return { id: o.id, x: o.x, y: o.y, place: !!o.place }; }),
        places: slots.filter(function (s) { return s.actif !== false && !s.deja; }).map(function (s) { return { id: s.id, x: s.x, y: s.y, plein: !!s.plein }; }) };
    };
    function retour(o, secoue) {
      var x1 = o.x, y1 = o.y;
      if (secoue) { o.g.classList.remove('non'); void o.g.getBoundingClientRect(); o.g.classList.add('non'); }
      anime(380, function (k) { var u = doux(k); o.x = x1 + (o.x0 - x1) * u; o.y = y1 + (o.y0 - y1) * u; tr(o.g, o.x, o.y); });
    }
    function choisir(o) {
      if (choisi) choisi.g.classList.remove('choisi');
      choisi = o === choisi ? null : o;
      if (choisi) { choisi.g.classList.add('choisi'); SON.tap(); }
      couches.fond.classList.toggle('attend', !!choisi);
    }
    function essayer(o, s) {
      if (choisi) { choisi.g.classList.remove('choisi'); choisi = null; couches.fond.classList.remove('attend'); }
      if (s.id === o.id) {
        o.place = true; s.plein = true; s.g.classList.add('plein'); s.g.classList.remove('indice'); s.g.removeAttribute('tabindex');
        if (s.fant) { s.fant.remove(); s.fant = null; }
        o.g.classList.add('pose'); o.g.removeAttribute('tabindex'); o.g.setAttribute('aria-label', maj(A[o.id].nom) + ', à sa place');
        var x1 = o.x, y1 = o.y;
        anime(260, function (k) { var u = doux(k); o.x = x1 + (s.x - x1) * u; o.y = y1 + (s.y - y1) * u; tr(o.g, o.x, o.y); }, function () {
          nommer(o.g, A[o.id].court, taille ? o.r + 60 : 70, haute);
          var p = versEcran(s.x, s.y); eclats(p.x, p.y, 6);
          if (--reste === 0) plusTard(function () { reussi(m, haute ? 300 : 600, haute ? 450 : 260); }, 450);
        });
        SON.pose(n - reste);
        return;
      }
      erreurs++; SON.non(); retour(o, true);
      s.g.classList.remove('non'); void s.g.getBoundingClientRect(); s.g.classList.add('non');
      var i = ORDRE.indexOf(o.id);
      aide(taille ? 'Presque ! Regarde bien les ronds : ' + A[o.id].nom + ' va dans le rond qui a juste sa taille.'
        : 'Presque ! ' + (i === 0 ? 'Mercure est la planète la plus proche du Soleil.' : maj(A[o.id].nom) + ' vient juste après ' + A[ORDRE[i - 1]].nom + '.'));
      if (erreurs >= 2) {
        var c = slots.filter(function (q) { return q.id === o.id; })[0];
        if (!c.fant) { c.fant = gr(D.astre(o.id, o.r, { nu: true }), c.g, { 'class': 'fantome' }); c.g.classList.add('indice'); }
      }
    }
    objs.forEach(function (o) {
      o.x = o.x0; o.y = o.y0;
      o.g = corps(o.id, o.x, o.y, o.r, couches.dessus); o.g.classList.add('prenable'); if (!taille) large(o.g, haute ? 56 : 64);
      o.g.setAttribute('role', 'button'); o.g.setAttribute('tabindex', '0'); o.g.setAttribute('aria-label', 'Un astre à ranger');
      var d = null;
      o.g.addEventListener('pointerdown', function (e) {
        if (o.place || occupe) return;
        e.preventDefault(); var p = pt(e); d = { dx: o.x - p.x, dy: o.y - p.y, x: p.x, y: p.y, loin: false };
        if (o.g.nextSibling) couches.dessus.appendChild(o.g);   // passe devant les autres (avant la capture, qu'un déplacement dans la page ferait perdre)
        try { o.g.setPointerCapture(e.pointerId); } catch (er) { /* vieux navigateur : le glisser marche quand même */ }
        o.g.classList.add('tenu');
      });
      o.g.addEventListener('pointermove', function (e) {
        if (!d) return;
        var p = pt(e);
        if (Math.abs(p.x - d.x) + Math.abs(p.y - d.y) > 12) d.loin = true;
        o.x = p.x + d.dx; o.y = p.y + d.dy; tr(o.g, o.x, o.y);
      });
      function lache() {
        if (!d) return;
        var loin = d.loin; d = null; o.g.classList.remove('tenu');
        if (!loin) { tr(o.g, o.x = o.x0, o.y = o.y0); choisir(o); return; }
        var best = null, bd = 1e9;
        slots.forEach(function (s) {
          if (s.plein || s.actif === false) return;
          var q = Math.sqrt(Math.pow(s.x - o.x, 2) + Math.pow(s.y - o.y, 2));
          if (q < bd && q < Math.max(95, s.r + 45)) { bd = q; best = s; }
        });
        if (best) essayer(o, best); else retour(o);
      }
      o.g.addEventListener('pointerup', lache); o.g.addEventListener('pointercancel', lache);
      o.g.addEventListener('keydown', function (e) { if ((e.key === 'Enter' || e.key === ' ') && !o.place) { e.preventDefault(); choisir(o); } });
    });
  };

  /* ───────────────────────── les lancers : décor et vol communs ───────────────────────── */
  // le niveau, dressé si l'écran est debout, et la partie de la scène où tout se passe
  function niveau(nom) {
    var n = P.NIVEAUX[nom]; if (!debout()) return n;
    n = P.dresser(n); var g = 0, d = 620, h = n.depart.y - 70, b = n.depart.y + 70;
    n.astres.forEach(function (a) { var r = a.cible ? a.r + 34 : (a.rd || a.r) + 50; h = Math.min(h, a.y - r); b = Math.max(b, a.y + r); });
    if (nom === 'poussee') b += 130;
    cadre(g, h, d - g, b - h); n.bas = b; return n;
  }
  function decor(niv) {
    niv.astres.forEach(function (a) {
      if (a.cible) {
        el('circle', { cx: a.x, cy: a.y, r: a.r, 'class': 'zone' }, couches.fond);
        var t = el('text', { x: a.x, y: a.y - a.r - 10, 'class': 'petit', 'text-anchor': 'middle' }, couches.fond); t.textContent = 'zone d’arrivée';
      } else el('circle', { cx: a.x, cy: a.y, r: a.r * 2.1, 'class': 'attire' }, couches.fond);
      if (niv.survol && a.id === niv.survol.id) el('circle', { cx: a.x, cy: a.y, r: niv.survol.r, 'class': 'survol' }, couches.fond);
      var e = corps(a.id, a.x, a.y, a.rd || a.r); nommer(e, A[a.id].court, (a.rd || a.r) + 30); e.classList.add('fixe');
    });
  }
  function vol(niv, angle, force, vit, fin) {
    var res = P.lancer(niv, angle, force), pts = res.points, j = jeton, t0 = null, fait = 0, s = '';
    var trace = el('polyline', { 'class': 'trace', points: '' }, couches.traces);
    F.g.classList.add('vole');
    function jusque(i) { for (; fait <= i; fait++) s += pts[fait][0].toFixed(1) + ',' + pts[fait][1].toFixed(1) + ' '; trace.setAttribute('points', s); }
    function finir() {
      jusque(pts.length - 1); var q = pts[pts.length - 1], av = pts[Math.max(0, pts.length - 3)];
      poser(q[0], q[1], Math.atan2(q[1] - av[1], q[0] - av[0]) * 180 / Math.PI);
      F.g.classList.remove('vole'); fin(res, trace);
    }
    if (CALME.matches) { plusTard(finir, 250); return; }
    requestAnimationFrame(function f(t) {
      if (j !== jeton) return;
      if (t0 === null) t0 = t;
      var k = (t - t0) / 1000 * vit * 60, i = Math.floor(k);
      if (i >= pts.length - 1) { finir(); return; }
      jusque(i);
      var a = pts[i], b = pts[i + 1], u = k - i;
      poser(a[0] + (b[0] - a[0]) * u, a[1] + (b[1] - a[1]) * u, Math.atan2(b[1] - a[1], b[0] - a[0]) * 180 / Math.PI);
      requestAnimationFrame(f);
    });
  }
  function nomAstre(niv, id) { return A[id].nom; }

  /* ───────────────────────── mission « poussée » (4 ans) : trois boutons ───────────────────────── */
  TYPES.poussee = function (m) {
    var niv = niveau('poussee'), erreurs = 0, bts = {}, D0 = !!niv.debout, bx = D0 ? 140 : 520, by = D0 ? niv.bas - 66 : 545;
    decor(niv);
    sonde = function () { return { boutons: { petit: [bx, by], moyen: [bx + 170, by], grand: [bx + 340, by] } }; };
    fusee(niv.depart.x, niv.depart.y, -niv.angle);
    [['petit', 'Petite poussée', 1], ['moyen', 'Poussée moyenne', 2], ['grand', 'Grande poussée', 3]].forEach(function (c, i) {
      var b = gr('', couches.haut, { 'class': 'pousse' }); tr(b, bx + i * 170, by);
      el('rect', { x: -72, y: -52, width: 144, height: 104, rx: 30, 'class': 'fond' }, b);
      el('rect', { x: -80, y: -aire(52), width: 160, height: 2 * aire(52), 'class': 'touche' }, b);
      gr(D.fusee(), b, { transform: 'translate(0,-20) scale(.95)' });
      for (var q = 0; q <= i; q++) gr('<path d="M0,-17Q12,-3 10,7A10,10 0 1 1 -10,7Q-12,-3 0,-17z" fill="#ff8a2e"/><path d="M0,-5Q6,3 5,8A5,5 0 1 1 -5,8Q-6,3 0,-5z" fill="#ffe27a"/>', b, { transform: 'translate(' + (q - i / 2) * 30 + ',26)' });
      bts[c[0]] = b;
      bouton(b, c[1], function () {
        if (occupe) return;
        occupe = true; SON.vol(); if (c[2] > 1) SON.vol();
        vol(niv, niv.angle, niv.choix[c[0]], 1.3, function (res, trace) {
          if (res.fin === 'cible') { reussi(m, niv.astres[1].x, niv.astres[1].y); return; }
          erreurs++; SON.non(); trace.classList.add('vieille');
          aide(res.fin === 'astre' ? 'Oh ! La Terre attire la fusée : elle est retombée. Pousse plus fort !' : 'Trop fort ! La fusée est partie plus loin que la Lune. Pousse un peu moins fort.');
          if (erreurs >= 2) bts.moyen.classList.add('indice');
          plusTard(function () { poser(niv.depart.x, niv.depart.y, -niv.angle); occupe = false; }, 900);
        });
      });
    });
  };

  /* ───────────────────────── mission « lancer » (7 ans) : viser, régler la force, décoller ───────────────────────── */
  TYPES.lancer = function (m) {
    var niv = niveau(m.niveau), dep = niv.depart, c = niv.astres.filter(function (a) { return a.cible; })[0];
    var vise = { a: Math.round(Math.atan2(dep.y - c.y, c.x - dep.x) * 180 / Math.PI), f: .5 }, erreurs = 0, vieilles = [], apercu = .45, tient = false;
    decor(niv);
    sonde = function () { return { depart: dep, cible: c, aide: niv.aide, angle: vise.a, force: vise.f }; };
    var gf = gr('', couches.dessus, { 'class': 'visee neuf' });
    var prev = el('polyline', { 'class': 'apercu', points: '' }, gf);
    var trait = el('line', { 'class': 'fleche' }, gf), pointe = el('path', { 'class': 'pointe', d: 'M-4,-17L24,0L-4,17z' }, gf);
    var poignee = el('circle', { r: aire(42), 'class': 'poignee', tabindex: 0, role: 'slider', 'aria-label': 'Flèche de visée : flèches gauche et droite pour tourner, haut et bas pour la force' }, gf);
    fusee(dep.x, dep.y, -vise.a);
    function dessine() {
      var r = vise.a * Math.PI / 180, L = 62 + vise.f * 150, x = dep.x + L * Math.cos(r), y = dep.y - L * Math.sin(r);
      trait.setAttribute('x1', dep.x + 34 * Math.cos(r)); trait.setAttribute('y1', dep.y - 34 * Math.sin(r));
      trait.setAttribute('x2', x); trait.setAttribute('y2', y);
      trait.style.strokeWidth = (7 + vise.f * 7).toFixed(1);
      tr(pointe, x, y, ' rotate(' + (-vise.a) + ') scale(' + (.9 + vise.f * .5).toFixed(2) + ')');
      poignee.setAttribute('cx', x); poignee.setAttribute('cy', y);
      poignee.setAttribute('aria-valuetext', Math.round(vise.a) + ' degrés, force ' + Math.round(vise.f * 100) + ' pour cent');
      var pts = P.lancer(niv, vise.a, vise.f).points, k = Math.min(pts.length, Math.round(apercu * 60)), s = '';
      for (var i = Math.min(8, k - 1); i < k; i++) s += pts[i][0].toFixed(1) + ',' + pts[i][1].toFixed(1) + ' ';
      prev.setAttribute('points', s);
      poser(dep.x, dep.y, -vise.a);
    }
    function depuis(p) {
      var dx = p.x - dep.x, dy = p.y - dep.y, d = Math.sqrt(dx * dx + dy * dy);
      if (d < 20) return;
      vise.a = Math.atan2(-dy, dx) * 180 / Math.PI; vise.f = Math.max(0, Math.min(1, (d - 62) / 150)); dessine();
    }
    ecoute(scene, 'pointerdown', function (e) {
      if (occupe) return;
      var p = pt(e); if (Math.sqrt(Math.pow(p.x - dep.x, 2) + Math.pow(p.y - dep.y, 2)) > 330) return;
      e.preventDefault(); tient = true; gf.classList.remove('neuf'); gf.classList.add('tenu');
      try { scene.setPointerCapture(e.pointerId); } catch (er) { /* sans capture, on suit quand même le doigt */ }
      depuis(p);
    });
    ecoute(scene, 'pointermove', function (e) { if (tient && !occupe) depuis(pt(e)); });
    var fini = function () { if (tient) { tient = false; gf.classList.remove('tenu'); SON.tap(); } };
    ecoute(scene, 'pointerup', fini); ecoute(scene, 'pointercancel', fini);
    poignee.addEventListener('keydown', function (e) {
      var k = { ArrowLeft: [1, 0], ArrowRight: [-1, 0], ArrowUp: [0, .02], ArrowDown: [0, -.02] }[e.key];
      if (!k || occupe) return;
      e.preventDefault(); gf.classList.remove('neuf'); vise.a += k[0]; vise.f = Math.max(0, Math.min(1, vise.f + k[1])); dessine();
    });
    var bd = $('#decollage'); bd.hidden = false;
    ecoute(bd, 'click', function () {
      if (occupe) return;
      occupe = true; gf.classList.add('parti'); gf.classList.remove('neuf'); SON.vol(); SON.vol();
      vol(niv, vise.a, vise.f, .62, function (res, trace) {
        if (res.fin === 'cible') { gf.remove(); reussi(m, c.x, c.y); return; }
        erreurs++; SON.non(); trace.classList.add('vieille');
        var q = res.points[res.points.length - 1];
        if (res.fin === 'astre') { var b = gr('<path d="M-9,-9L9,9M9,-9L-9,9"/>', couches.traces, { 'class': 'croix' }); tr(b, q[0], q[1]); trace._croix = b; }
        vieilles.push(trace); if (vieilles.length > 3) { var v = vieilles.shift(); if (v._croix) v._croix.remove(); v.remove(); }
        var txt = res.tot ? 'Tu es revenu sur Terre sans faire le tour de la Lune. Passe d’abord dans son cercle !' : res.fin === 'astre'
          ? 'Oups ! ' + maj(nomAstre(niv, res.astre)) + ' a attiré la fusée jusqu’à elle. Passe un peu plus loin, ou lance plus fort.'
          : 'La fusée a filé dans l’espace. Regarde sa trace, puis change un peu la flèche.';
        if (erreurs === 2) { apercu = 1.15; txt += ' Je te montre un plus long bout du chemin.'; }
        if (erreurs === 4) {
          var r = niv.aide.angle * Math.PI / 180, L = 62 + niv.aide.force * 150;
          el('line', { x1: dep.x, y1: dep.y, x2: dep.x + L * Math.cos(r), y2: dep.y - L * Math.sin(r), 'class': 'modele' }, couches.fond);
          el('circle', { cx: dep.x + L * Math.cos(r), cy: dep.y - L * Math.sin(r), r: 20, 'class': 'modele' }, couches.fond);
          txt = 'Voici un coup de pouce : pose ta flèche sur le modèle en pointillés, puis décolle.';
        }
        aide(txt);
        plusTard(function () { gf.classList.remove('parti'); dessine(); occupe = false; }, 800);
      });
    });
    dessine();
  };

  /* ───────────────────────── mission « jour » : faire tourner la Terre devant le Soleil ───────────────────────── */
  var TERRE_POLE =
    '<circle r="107" fill="#fff6e0"/><circle r="100" fill="#3b8fe4"/>' +
    '<path d="M-20,-88q40,-14 70,14q22,26 8,52q-18,10 -34,-6q-10,-22 -32,-24q-26,-10 -12,-36z" fill="#62c67c"/>' +
    '<path d="M-90,-22q10,-30 38,-34q16,8 6,28q-4,24 -22,36q-22,4 -22,-30z" fill="#62c67c"/>' +
    '<path d="M-30,50q26,-10 44,8q8,22 -14,32q-28,2 -30,-40z" fill="#62c67c"/>' +
    '<path d="M54,28q20,-6 28,12q-2,20 -20,22q-16,-10 -8,-34z" fill="#62c67c"/>' +
    '<path d="M-18,-12q16,-14 34,-2q10,14 -6,24q-24,6 -28,-22z" fill="#f4f8ff"/>';
  var HALO = '<circle r="27" cy="-14" fill="#ffd84d" fill-opacity=".35"/>';
  var MAISON = '<g class="maison">' + HALO + '<rect x="-13" y="-22" width="26" height="22" rx="3" fill="#fff" stroke="#2a2060" stroke-width="2.5"/><path d="M-19,-20L0,-38L19,-20z" fill="#ff6b57" stroke="#2a2060" stroke-width="2.5" stroke-linejoin="round"/><rect x="-4" y="-12" width="8" height="12" rx="2" fill="#2a2060"/></g>';
  function moment(h) {
    var p = function (x) { return Math.abs(((h - x) % 24 + 36) % 24 - 12) <= 1; };
    return p(12) ? 'midi' : p(0) ? 'minuit' : p(6) ? 'le lever du Soleil' : p(18) ? 'le coucher du Soleil' : h > 6 && h < 12 ? 'le matin' : h > 12 && h < 18 ? 'l’après-midi' : 'la nuit';
  }
  function melCouleur(a, b, k) {
    k = Math.max(0, Math.min(1, k));
    return 'rgb(' + [0, 1, 2].map(function (i) { return Math.round(a[i] + (b[i] - a[i]) * k); }).join(',') + ')';
  }
  TYPES.jour = function (m) {
    if (debout()) cadre(180, 36, 670, 860);
    var C = { x: 610, y: 320 }, R = 165, rot = m.depart, etape = 0, essais = 0, d = null, cible = null;
    el('path', { d: 'M150,' + (C.y - 120) + 'L' + C.x + ',' + (C.y - R) + 'V' + (C.y + R) + 'L150,' + (C.y + 120) + 'z', fill: 'url(#d-rayons)' }, couches.fond);
    var so = corps('soleil', 30, C.y, 150, couches.fond); so.classList.add('fixe');
    var gT = gr('', couches.corps, { 'class': 'terre-tourne' }); tr(gT, C.x, C.y);
    var gR = gr('<g transform="scale(' + R / 100 + ')">' + TERRE_POLE + '</g><g transform="translate(' + -(R + 8) + ',0) rotate(-90) scale(1.7)">' + MAISON + '</g>', gT);
    el('path', { d: 'M0,' + -R + 'A' + R + ',' + R + ' 0 0 1 0,' + R + 'z', 'class': 'ombre' }, gT);
    el('circle', { r: R, fill: 'url(#d-ombre)', 'pointer-events': 'none' }, gT);
    // flèche du sens de rotation (sens inverse des aiguilles d'une montre, vu du dessus du pôle Nord)
    var ra = R + 94, a1 = -64 * Math.PI / 180, a2 = -116 * Math.PI / 180;
    gr('<path d="M' + ra * Math.cos(a1) + ',' + ra * Math.sin(a1) + 'A' + ra + ',' + ra + ' 0 0 0 ' + ra * Math.cos(a2) + ',' + ra * Math.sin(a2) + '" class="sens"/>' +
      '<path d="M-2,-13L20,0L-2,13z" class="sensp" transform="translate(' + ra * Math.cos(a2) + ',' + ra * Math.sin(a2) + ') rotate(152)"/>', gT);
    el('circle', { r: R + 62, 'class': 'touche', tabindex: 0, role: 'slider', 'aria-label': 'La Terre : flèches gauche et droite pour la faire tourner' }, gT);
    // le ciel de la maison
    var cx = debout() ? 390 : 1010, cy = debout() ? 742 : 215, gC = gr('<clipPath id="clipCiel"><rect x="-125" y="-95" width="250" height="190" rx="28"/></clipPath>' +
      '<rect x="-131" y="-101" width="262" height="202" rx="34" fill="#fff6e0"/>' +
      '<g clip-path="url(#clipCiel)"><rect class="fondciel" x="-125" y="-95" width="250" height="190"/>' +
      '<g class="etoiles" fill="#fff6e0"><circle cx="-90" cy="-60" r="3"/><circle cx="-40" cy="-30" r="2.4"/><circle cx="10" cy="-66" r="3"/><circle cx="60" cy="-40" r="2.4"/><circle cx="96" cy="-70" r="3"/><circle cx="-70" cy="-8" r="2.2"/><circle cx="84" cy="0" r="2.2"/><path d="M34,-18a13,13 0 1 0 12,20a11,11 0 0 1 -12,-20z"/></g>' +
      '<g class="soleilciel"><circle r="30" fill="#ffd84d" fill-opacity=".4"/><circle r="20" fill="#ffd84d"/></g>' +
      '<path d="M-125,62q60,-22 125,0t125,-4v40h-250z" fill="#3fa866"/><g transform="translate(0,66) scale(1.25)">' + MAISON.replace(HALO, '') + '</g></g>' +
      '<text class="petit" y="-112" text-anchor="middle">Le ciel de la maison</text><text class="heure" y="136" text-anchor="middle"></text>', couches.haut);
    tr(gC, cx, cy);
    var fondCiel = gC.querySelector('.fondciel'), etoiles = gC.querySelector('.etoiles'), solC = gC.querySelector('.soleilciel'), txtH = gC.querySelector('.heure');
    fusee(debout() ? 700 : 1010, debout() ? 760 : 490, -30, 1.6); F.g.classList.add('flotte');
    function heure() { return ((12 + rot / 15) % 24 + 24) % 24; }
    function dessine() {
      gR.setAttribute('transform', 'rotate(' + (-rot).toFixed(1) + ')');
      var h = heure(), alt = Math.cos((h - 12) * Math.PI / 12);
      fondCiel.setAttribute('fill', alt > .25 ? melCouleur([255, 170, 110], [124, 203, 255], (alt - .25) / .3) : alt > -.2 ? melCouleur([40, 30, 100], [255, 170, 110], (alt + .2) / .45) : melCouleur([18, 14, 64], [40, 30, 100], (alt + 1) / .8));
      etoiles.setAttribute('opacity', Math.max(0, Math.min(1, -alt * 2.2)).toFixed(2));
      tr(solC, (h - 12) / 6 * 110, 62 - alt * 125);
      var hh = Math.round(h) % 24;
      txtH.textContent = maj(moment(h)) + (age !== 4 ? ' (' + hh + ' h)' : '');
    }
    function viser() {
      var e = m.etapes[etape];
      if (ecart(rot, (e.h - 12) * 15) <= e.tol) {
        if (cible) { cible.remove(); cible = null; }
        etape++; essais = 0;
        var p = versEcran(C.x, C.y);
        if (etape >= m.etapes.length) { occupe = true; plusTard(function () { reussi(m, C.x, C.y); }, 250); return; }
        SON.etape(); eclats(p.x, p.y, 8);
        var s = m.etapes[etape]; consigne(s.t, s.d, null, 'etape'); dire(e.ok + ' ' + s.t + ' ' + s.d);
        return;
      }
      essais++;
      if (essais === 3) {
        var a = (e.h - 12) * 15 * Math.PI / 180;
        cible = el('circle', { cx: -(R + 36) * Math.cos(a), cy: (R + 36) * Math.sin(a), r: 44, 'class': 'vise-ici' }, gT);
        aide('Un coup de pouce : amène la maison dans le rond jaune.');
      }
    }
    var zone = gT.querySelector('.touche');
    zone.addEventListener('pointerdown', function (e) {
      if (occupe) return;
      e.preventDefault(); var p = pt(e); d = { a: Math.atan2(p.y - C.y, p.x - C.x), bouge: 0 };
      try { zone.setPointerCapture(e.pointerId); } catch (er) { /* sans capture */ }
      gT.classList.add('tenu');
    });
    zone.addEventListener('pointermove', function (e) {
      if (!d) return;
      var p = pt(e), a = Math.atan2(p.y - C.y, p.x - C.x), da = (a - d.a) * 180 / Math.PI;
      da = ((da + 540) % 360) - 180; rot -= da; d.a = a; d.bouge += Math.abs(da); dessine();
    });
    function lache() { if (!d) return; var b = d.bouge; d = null; gT.classList.remove('tenu'); pause++; if (b > 2 && !occupe) viser(); }
    zone.addEventListener('pointerup', lache); zone.addEventListener('pointercancel', lache);
    // boutons et clavier : on regarde où la maison s'est arrêtée seulement après une petite pause,
    // sinon marteler le bouton ferait gagner en passant devant le Soleil sans s'y arrêter
    var pause = 0;
    function cran(s) { if (occupe) return; rot += s * 15; SON.tap(); dessine(); var n = ++pause; plusTard(function () { if (n === pause && !occupe && !d) viser(); }, 700); }
    sonde = function () { var e = m.etapes[Math.min(etape, m.etapes.length - 1)]; return { centre: C, rayon: R, rot: rot, etape: etape, total: m.etapes.length, but: (e.h - 12) * 15, tol: e.tol }; };
    zone.addEventListener('keydown', function (e) { if (e.key === 'ArrowLeft') { e.preventDefault(); cran(1); } if (e.key === 'ArrowRight') { e.preventDefault(); cran(-1); } });
    // à gauche : dans le sens de la Terre ; à droite : dans l'autre sens
    [[1, -1, 'Faire tourner la Terre dans son sens'], [-1, 1, 'Faire tourner la Terre dans l’autre sens']].forEach(function (b) {
      var g = gr('<circle r="46" class="fond"/><g transform="scale(' + (.82 * b[1]) + ',.82) translate(-32,-32)"><path d="M50,32a18,18 0 1 1 -8,-15" class="trait"/><path d="M44,6v13h-13" class="trait"/></g>', couches.haut, { 'class': 'tourne' });
      el('circle', { r: aire(46), 'class': 'touche' }, g);
      tr(g, C.x + b[1] * 92, 560); bouton(g, b[2], function () { cran(b[0]); });
    });
    dessine();
  };

  /* ───────────────────────── mission « phases » : déplacer la Lune autour de la Terre ───────────────────────── */
  function nomPhase(p) {
    p = ((p % 360) + 360) % 360;
    return p < 15 || p > 345 ? 'Nouvelle Lune' : p < 75 ? 'Premier croissant' : p <= 105 ? 'Premier quartier' : p < 165 ? 'Lune gibbeuse croissante'
      : p <= 195 ? 'Pleine Lune' : p < 255 ? 'Lune gibbeuse décroissante' : p <= 285 ? 'Dernier quartier' : 'Dernier croissant';
  }
  TYPES.phases = function (m) {
    var D0 = debout(), VX = D0 ? 430 : 985, VY = D0 ? 782 : 318; if (D0) cadre(126, 90, 628, 870);
    var C = { x: 480, y: 322 }, RO = 195, phi = m.depart, etape = 0, essais = 0, d = false, cible = null, bouge = 0;
    el('path', { d: 'M110,' + (C.y - 150) + 'L760,' + (C.y - 250) + 'V' + (C.y + 250) + 'L110,' + (C.y + 150) + 'z', fill: 'url(#d-rayons)' }, couches.fond);
    var so = corps('soleil', -20, C.y, 150, couches.fond); so.classList.add('fixe');
    el('circle', { cx: C.x, cy: C.y, r: RO, 'class': 'orbite forte' }, couches.fond);
    var vue = el('line', { x1: C.x, y1: C.y, 'class': 'regard' }, couches.fond);
    var te = corps('terre', C.x, C.y, 52); te.classList.add('fixe');
    el('path', { d: 'M0,-52A52,52 0 0 1 0,52z', 'class': 'ombre' }, te); nommer(te, 'Terre', 86);
    var lu = corps('lune', 0, 0, 30, couches.dessus); lu.classList.add('prenable', 'neuf');
    el('path', { d: 'M0,-30A30,30 0 0 1 0,30z', 'class': 'ombre' }, lu);
    lu.setAttribute('tabindex', '0'); lu.setAttribute('role', 'slider'); lu.setAttribute('aria-label', 'La Lune : flèches gauche et droite pour la déplacer sur son orbite');
    var gV = gr('<rect x="-158" y="-196" width="316" height="392" rx="36" fill="#fff6e0"/><rect x="-146" y="-150" width="292" height="264" rx="26" fill="#120b3a"/>' +
      '<text class="titrevue" y="-164" text-anchor="middle">Vue depuis la Terre</text>' +
      '<circle cy="-18" r="88" fill="#2b2760"/><g class="ph" transform="translate(0,-18)"></g>' +
      '<g transform="translate(0,-18)" fill="#000" fill-opacity=".07"><circle cx="-30" cy="-30" r="20"/><circle cx="30" cy="-6" r="15"/><circle cx="-8" cy="38" r="22"/><circle cx="44" cy="42" r="10"/></g>' +
      '<text class="nomphase" y="160" text-anchor="middle"></text>', couches.haut);
    tr(gV, VX, VY, D0 ? ' scale(.86)' : '');
    var ph = gV.querySelector('.ph'), np = gV.querySelector('.nomphase');
    fusee(D0 ? 645 : 730, D0 ? 700 : 548, -25, 1.4); F.g.classList.add('flotte');
    function place(p) { var a = p * Math.PI / 180; return { x: C.x - RO * Math.cos(a), y: C.y + RO * Math.sin(a) }; }
    function dessine() {
      var q = place(phi); tr(lu, q.x, q.y); lu._.x = q.x; lu._.y = q.y;
      vue.setAttribute('x2', q.x); vue.setAttribute('y2', q.y);
      ph.innerHTML = D.phase(88, phi); np.textContent = nomPhase(phi); np.style.fontSize = nomPhase(phi).length > 18 ? '20px' : '';   // « Lune gibbeuse décroissante » doit tenir dans le cadre
      lu.setAttribute('aria-valuetext', nomPhase(phi));
    }
    function viser() {
      var e = m.etapes[etape];
      if (ecart(phi, e.phi) <= (e.tol || 20)) {
        if (cible) { cible.remove(); cible = null; }
        etape++; essais = 0;
        if (etape >= m.etapes.length) { occupe = true; plusTard(function () { reussi(m, VX, VY - 18); }, 250); return; }
        var p = versEcran(VX, VY - 18); SON.etape(); eclats(p.x, p.y, 8);
        var s = m.etapes[etape]; consigne(s.t, s.d, null, 'etape'); dire(e.ok + ' ' + s.t + ' ' + s.d);
        return;
      }
      essais++;
      if (essais === 3) {
        var q = place(e.phi);
        cible = el('circle', { cx: q.x, cy: q.y, r: 40, 'class': 'vise-ici' }, couches.fond);
        aide('Un coup de pouce : amène la Lune dans le rond jaune, et regarde comment le Soleil l’éclaire.');
      }
    }
    lu.addEventListener('pointerdown', function (e) {
      if (occupe) return;
      e.preventDefault(); d = true; bouge = 0; lu.classList.remove('neuf'); lu.classList.add('tenu');
      try { lu.setPointerCapture(e.pointerId); } catch (er) { /* sans capture */ }
    });
    lu.addEventListener('pointermove', function (e) {
      if (!d) return;
      var p = pt(e), n = Math.atan2(p.y - C.y, -(p.x - C.x)) * 180 / Math.PI;
      bouge += ecart(n, phi); phi = (n + 360) % 360; dessine();
    });
    function lache() { if (!d) return; d = false; lu.classList.remove('tenu'); if (bouge > 2 && !occupe) viser(); }
    lu.addEventListener('pointerup', lache); lu.addEventListener('pointercancel', lache);
    lu.addEventListener('keydown', function (e) {
      var s = e.key === 'ArrowLeft' ? -15 : e.key === 'ArrowRight' ? 15 : 0;
      if (!s || occupe) return;
      e.preventDefault(); lu.classList.remove('neuf'); phi = (phi + s + 360) % 360; SON.tap(); dessine();
      var n = ++pause; plusTard(function () { if (n === pause && !occupe && !d) viser(); }, 700);
    });
    var pause = 0;
    sonde = function () { var e = m.etapes[Math.min(etape, m.etapes.length - 1)], q = place(phi), b = place(e.phi); return { centre: C, rayon: RO, phi: phi, etape: etape, total: m.etapes.length, but: e.phi, lune: q, ou: b }; };
    dessine();
  };

  /* ───────────────────────── mission « relevé » : un dessin, des nombres, des questions ───────────────────────── */
  function dessinReleve(o) {
    couches.fond.innerHTML = ''; couches.corps.innerHTML = '';
    var D0 = debout(), mi = D0 ? 330 : 600, demi = D0 ? 200 : 410; if (D0) cadre(0, 10, 660, 440);
    var i, x, n, xs, t, ecrit = function (x, y, txt, cls) { t = el('text', { x: x, y: y, 'class': cls || 'donnee', 'text-anchor': 'middle' }, couches.fond); t.textContent = txt; };
    if (o.genre === 'saisons') {
      el('ellipse', { cx: mi, cy: 205, rx: demi, ry: 95, 'class': 'orbite forte' }, couches.fond);
      corps('soleil', mi, 205, 74).classList.add('fixe');
      [[mi - demi, 'juin', 1], [mi + demi, 'décembre', -1]].forEach(function (c) {
        var g = gr('', couches.corps), inc = o.droit ? 0 : 23;
        tr(g, c[0], 205);
        // l'axe penche du même côté des deux côtés de l'orbite ; la moitié tournée vers le Soleil est éclairée
        gr('<path d="M0,-120V120" class="axe"/>' + D.astre('terre', 72) + '<path d="M-72,0H72" class="equateur"/><text class="petit" y="-128" text-anchor="middle">Nord</text>', g, { transform: 'rotate(' + inc + ')' });
        el('path', { d: 'M0,-72A72,72 0 0 ' + (c[2] > 0 ? 0 : 1) + ' 0,72z', 'class': 'ombre' }, g);
        ecrit(c[0], 372, maj(c[1]), 'donnee' + (o.fort === c[1] ? ' fort' : ''));
      });
      return;
    }
    n = o.astres.length; xs = n === 1 ? [mi] : n === 2 ? D0 ? [160, 500] : [330, 870] : D0 ? [115, 330, 545] : [230, 600, 970];
    if (o.lien) {
      x = [xs[0] + o.astres[0][1] * 1.4 + 24, xs[1] - o.astres[1][1] * 1.4 - 24];
      el('path', { d: 'M' + x[0] + ',185H' + x[1] + 'M' + (x[0] + 16) + ',171l-16,14l16,14M' + (x[1] - 16) + ',171l16,14l-16,14', 'class': 'mesure' }, couches.fond);
      ecrit((x[0] + x[1]) / 2, 160, o.lien, 'donnee lien');
    }
    for (i = 0; i < n; i++) {
      var a = o.astres[i], e = corps(a[0], xs[i], 185, a[1]); e.classList.add('fixe');
      ecrit(xs[i], 356, A[a[0]].court, 'petit');
      if (a[2]) ecrit(xs[i], 406, a[2]);
    }
  }
  M9.forEach(function (m) { (m.questions || []).forEach(function (q) { q.q = q.q.replace(/ ([?!:])/g, '\u00a0$1').replace(/(\d) (?=\d|[a-z%])/g, '$1\u00a0'); }); });   // un nombre reste avec son unité, un point d'interrogation avec son mot
  TYPES.releve = function (m) {
    var etape = 0, z = $('#choix');
    fusee(60, debout() ? 50 : 70, -30, 1.1);
    function pose() {
      var q = m.questions[etape], ordre = melange(q.choix.map(function (c) { return c[0]; })), rate = 0;
      dessinReleve(q.dessin); z.innerHTML = ''; z.hidden = false; z.classList.toggle('longs', ordre.some(function (t) { return t.length > 24; }));
      ordre.forEach(function (t) {
        var b = document.createElement('button'); b.type = 'button'; b.textContent = t; b.dataset.v = t;
        b.addEventListener('click', function () {
          if (occupe || b.disabled) return;
          if (t !== q.bonne) { rate++; b.disabled = true; b.classList.add('faux'); SON.non(); aide(q.astuce); return; }
          occupe = true; b.classList.add('juste');
          var k = age + '-' + idx + '-' + etape; if (joueur() && !jugee[k]) { jugee[k] = 1; JR.resultat(!rate); }
          etape++;
          if (etape >= m.questions.length) { plusTard(function () { m = Object.assign({}, m, { bravo: q.ok + ' ' + m.bravo }); reussi(m, debout() ? 330 : 600, 260); }, 900); return; }
          SON.etape(); var p = versEcran(debout() ? 330 : 600, 200); eclats(p.x, p.y, 8);
          consigne('Oui !', q.ok, null, 'etape'); dire(q.ok);
          plusTard(function () { occupe = false; pose(); var s = m.questions[etape]; consigne(m.t + ' (' + (etape + 1) + '/' + m.questions.length + ')', s.q, null, 'etape'); dire(s.q); }, CALME.matches ? 1500 : 2600);
        });
        z.appendChild(b);
      });
    }
    sonde = function () { var q = m.questions[Math.min(etape, m.questions.length - 1)]; return { etape: etape, total: m.questions.length, bonne: q.bonne, faux: q.choix.map(function (c) { return c[0]; }).filter(function (t) { return t !== q.bonne; }) }; };
    pose();
  };

  /* ───────────────────────── le Système solaire qui tourne (accueil et fête) ───────────────────────── */
  function systeme(fete) {
    toutArreter(); vider();
    var C = { x: 600, y: 320 }, planetes = [], j = jeton, t0 = null;
    ORDRE.forEach(function (id, i) {
      var rx = 120 + i * 66, ry = rx * .47;
      el('ellipse', { cx: C.x, cy: C.y, rx: rx, ry: ry, 'class': 'orbite' }, couches.fond);
      var r = [11, 15, 16, 13, 30, 25, 20, 19][i], g = gr(D.astre(id, r), couches.corps);
      // en vrai aussi, les planètes proches du Soleil tournent plus vite que les lointaines
      planetes.push({ g: g, rx: rx, ry: ry, v: .5 / Math.pow(1 + i * .55, 1.2), a: i * 2.4 + 1 });
    });
    var s = gr(D.astre('soleil', 46), couches.corps); tr(s, C.x, C.y);
    fusee(C.x, C.y, 0, 1.3); F.g.classList.add('vole');
    function place(t) {
      planetes.forEach(function (p) {
        var a = p.a + t * p.v, y = C.y + p.ry * Math.sin(a);
        tr(p.g, C.x + p.rx * Math.cos(a), y);
      });
      var b = t * (fete ? .9 : .5) + 2, rx = fete ? 520 : 470, ry = fete ? 255 : 240;
      var x = C.x + rx * Math.cos(b), y = C.y + ry * Math.sin(b) * (1 + .12 * Math.sin(b * 3));
      var x2 = C.x + rx * Math.cos(b + .02), y2 = C.y + ry * Math.sin(b + .02) * (1 + .12 * Math.sin((b + .02) * 3));
      poser(x, y, Math.atan2(y2 - y, x2 - x) * 180 / Math.PI);
    }
    place(0);
    if (CALME.matches) return;
    var dernier = 0, vu = -1;
    requestAnimationFrame(function f(t) {
      if (j !== jeton) return;
      if (t0 === null) t0 = t;
      var k = (t - t0) / 1000;
      // décor derrière un carton : trente images par seconde suffisent, et la tablette garde son souffle pour les boutons
      if (k - vu >= .03) { vu = k; place(k); if (fete && k - dernier > .07) { dernier = k; fumee(F.x, F.y); } }
      requestAnimationFrame(f);
    });
  }

  /* ───────────────────────── la fête de fin ───────────────────────── */
  var feteId = 0;
  function feuArtifice() {
    var cv = $('#fete'), c = cv.getContext('2d'), id = ++feteId, vide = true, parts = [], t0 = performance.now(), prochain = 0;
    if (CALME.matches) return;
    var dpr = Math.min(2, window.devicePixelRatio || 1);
    function taille() { cv.width = innerWidth * dpr; cv.height = innerHeight * dpr; }
    taille();
    var coul = ['#ffd84d', '#ff6b57', '#6fe3c1', '#6fd6ff', '#fff6e0', '#c9a0ff'];
    function boum() {
      var x = (.12 + Math.random() * .76) * cv.width, y = (.12 + Math.random() * .5) * cv.height, col = coul[Math.floor(Math.random() * coul.length)], n = 26 + Math.floor(Math.random() * 14);
      for (var i = 0; i < n; i++) { var a = i / n * 6.283, v = (2.2 + Math.random() * 2.6) * dpr; parts.push({ x: x, y: y, vx: Math.cos(a) * v, vy: Math.sin(a) * v, vie: 1, c: i % 4 ? col : '#fff6e0', r: (2 + Math.random() * 2.5) * dpr }); }
      note(90 + Math.random() * 40, 0, .35, .07, 'sine', 40);
    }
    requestAnimationFrame(function f(t) {
      if (id !== feteId) { c.clearRect(0, 0, cv.width, cv.height); return; }
      if (cv.width !== Math.round(innerWidth * dpr)) taille();
      var depuis = (t - t0) / 1000;
      if (t > prochain) { boum(); prochain = t + (depuis < 7 ? 420 + Math.random() * 380 : 1500 + Math.random() * 1500); }
      if (!parts.length) { if (!vide) { c.clearRect(0, 0, cv.width, cv.height); vide = true; } requestAnimationFrame(f); return; }   // rien ne bouge : on ne redessine pas
      vide = false; c.clearRect(0, 0, cv.width, cv.height);
      parts = parts.filter(function (p) { return p.vie > 0; });
      parts.forEach(function (p) {
        p.x += p.vx; p.y += p.vy; p.vy += .035 * dpr; p.vx *= .985; p.vy *= .985; p.vie -= .012;
        c.globalAlpha = Math.max(0, p.vie); c.fillStyle = p.c;
        c.beginPath(); c.arc(p.x, p.y, p.r * (.5 + p.vie * .5), 0, 6.283); c.fill();
      });
      c.globalAlpha = 1;
      requestAnimationFrame(f);
    });
  }
  function dateDuJour() { var d = new Date(), z = function (x) { return (x < 10 ? '0' : '') + x; }; return d.getFullYear() + '-' + z(d.getMonth() + 1) + '-' + z(d.getDate()); }
  function finale() {
    ecran('fin'); document.body.dataset.type = '';
    systeme(true); SON.fete(); feuArtifice();
    var n = compte();
    var txt = age === 4 ? 'Tu as piloté ta fusée jusqu’au Soleil, à la Lune et aux planètes. Quel voyage !'
      : age === 9 ? 'Années, échelles, lumière, saisons, éclipses et gravité : tu calcules l’espace comme une vraie astronome, comme un vrai astronome !'
      : 'Tu as rangé les huit planètes, dompté la gravité et compris le jour, la nuit et les phases de la Lune. Quel voyage !';
    $('#finTexte').textContent = txt;
    $('#finAstres').innerHTML = CARNET.filter(function (k) { return journal[k]; }).map(function (k) { return D.vignette(k); }).join('');
    // un paquet de Cartes des sciences : un seul par âge et par jour, et seulement si le fichier des cartes est là
    var adresse = '', lien = $('#paquet'), noteP = $('#paquetNote');
    lien.hidden = true; noteP.hidden = true;
    if (window.Paquet) {
      try { adresse = window.Paquet.donner(age === 4 ? '4' : '7', 'planetes-' + age + '-' + dateDuJour()); } catch (e) { adresse = ''; }
      if (adresse) { lien.href = adresse; lien.hidden = false; }
      else { noteP.textContent = 'Ton paquet de cartes d’aujourd’hui est déjà dans ton album. Reviens demain pour en gagner un autre !'; noteP.hidden = false; }
    }
    dire('Mission accomplie, capitaine ! ' + txt + (adresse ? ' Tu as gagné un paquet de cartes des sciences.' : noteP.hidden ? '' : ' ' + noteP.textContent) + ' Ton journal de bord compte ' + n + ' autocollants.');
    setTimeout(function () { var p = versEcran(600, 120); eclats(p.x, p.y, 20); }, 300);
  }

  /* ───────────────────────── démarrage et boutons ───────────────────────── */
  function accueil() { feteId++; ecran('titre'); document.body.dataset.type = ''; systeme(false); compte(); }
  function partir(a, debut, rang) { age = a; missions = a === 4 ? M4 : a === 9 ? M9 : M7; idx = rang >= 0 ? rang : debut ? 0 : finie(a) ? reprise(a) : Math.max(reprise(a), dAvance(a)); if (debut) jugee = {}; if (debut) retenir(a, 0); feteId++; ecran('jeu'); document.body.dataset.age = a === 4 ? 4 : 7; document.body.dataset.serie = a; mission(); }

  /* Le plan des missions (../joueurs/plan.js) : on voit tout le voyage avant de partir. La fête vient quand il ne manque plus rien à partir de l'endroit où l'enfant commence. */
  var PLAN = window.PlanDuJeu;
  function ancien(a) { return finie(a) ? 10 : reprise(a); }
  function reussies(a) { return PLAN ? PLAN.faits('jeu-planetes', a, ancien(a)) : []; }
  function reste(a) { return !!PLAN && !PLAN.direct() && PLAN.manque(reussies(a), 10, dAvance(a)) >= 0; }
  function voirPlan(a) {
    var l = reussies(a), mis = a === 4 ? M4 : a === 9 ? M9 : M7, mot = 'Voici ton voyage. Touche une mission : celle qui brille est la prochaine.'; toutArreter(); feteId++;
    PLAN.ouvrir({ titre: 'Le plan du voyage', phrase: mot, fond: 'linear-gradient(#151a4d,#4a1f7a)', defs: D.DEFS, faits: l, suite: PLAN.manque(l, 10, dAvance(a)),
      series: [[4, 'Reconnaître les astres'], [7, 'Planètes et gravité'], [9, 'Grands calculs']].map(function (s) { return { nom: s[1], ici: s[0] === a, ouvrir: function () { SON.tap(); voirPlan(s[0]); } }; }),
      missions: mis.map(function (m) { return { nom: m.t || m.etapes[0].t, image: '<span class="d">' + (m.img || []).slice(0, 2).map(function (i) { return D.ICONES[i] || D.vignette(i); }).join('') + '</span>' }; }),
      choisir: function (i) { audio(); SON.tap(); partir(a, false, i); }, retour: function () { SON.tap(); accueil(); } });
    if (a === 4) dire(mot);
  }
  window.planetesAller = function (a, i) { partir(a, true); idx = i; mission(); };      // pour regarder une mission (outils)
  $('#defs').firstElementChild.innerHTML = D.DEFS;
  $('#dessin4').innerHTML = D.vignette('lune') + D.ICONES.fusee;
  $('#dessin7').innerHTML = D.vignette('saturne') + D.ICONES.fusee;
  (function () {   // les étoiles du fond : trois couches de points qui scintillent
    var coul = ['#fff', '#ffe9b0', '#bfe6ff'];
    [].forEach.call(document.querySelectorAll('#ciel i'), function (c, k) {
      var s = [];
      for (var i = 0; i < 46; i++) s.push((Math.random() * 100).toFixed(1) + 'vw ' + (Math.random() * 100).toFixed(1) + 'vh 0 ' + (k === 2 ? .6 : 0) + 'px ' + coul[(i + k) % 3]);
      c.style.boxShadow = s.join(',');
    });
  })();

  [].forEach.call(document.querySelectorAll('.age'), function (b) {
    b.addEventListener('click', function () { audio(); SON.tap(); var s = choisirPorte(+b.dataset.age); if (PLAN && !PLAN.direct()) voirPlan(s); else partir(s); });
  });
  [['#plusFacile', -1], ['#plusDifficile', 1]].forEach(function (x) { $(x[0]).addEventListener('click', function () { var s = SERIES[SERIES.indexOf(age) + x[1]]; if (s) { SON.tap(); partir(s); } }); });
  $('#suivant').addEventListener('click', function () { SON.tap(); if (idx < missions.length) mission(); else if (reste(age)) voirPlan(age); else finale(); });
  $('#rejouer').addEventListener('click', function () { SON.tap(); partir(age, true); });
  $('#changer').addEventListener('click', function () { SON.tap(); accueil(); });
  $('#maison').addEventListener('click', function () { SON.tap(); if (PLAN && !PLAN.direct() && document.body.dataset.ecran === 'jeu') voirPlan(age); else accueil(); });
  $('#redire').addEventListener('click', function () { audio(); dire(dernierDit || ($('#titre').textContent + ' ' + $('#detail').textContent)); });
  $('#carnet').addEventListener('click', function () { SON.tap(); ouvrirJournal(); });
  $('#journalRedire').addEventListener('click', function () { audio(); dire(dernierDit); });
  $('#fermer').addEventListener('click', fermerJournal);
  $('#journal').addEventListener('click', function (e) { if (e.target === this) fermerJournal(); });
  document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && !$('#journal').hidden) fermerJournal(); });
  function peindreSon() {
    var b = $('#son'); b.setAttribute('aria-pressed', muet ? 'true' : 'false'); b.setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son');
  }
  $('#son').addEventListener('click', function () {
    muet = !muet; peindreSon();
    try { localStorage.setItem('planetes-muet', muet ? '1' : '0'); } catch (e) { /* réglage gardé le temps de la partie */ }
    if (muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else { audio(); SON.tap(); }
  });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { if (window.speechSynthesis) speechSynthesis.cancel(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });
  scene.addEventListener('contextmenu', function (e) { e.preventDefault(); });

  // le flottement des astres et de la fusée au repos (voir style.css) ; rien ne tourne si l'onglet est caché ou hors du jeu
  setInterval(function () {
    if (document.hidden || CALME.matches || document.body.dataset.ecran !== 'jeu') return;
    var t = performance.now() / 5000, l = scene.querySelectorAll('.flotte'), i;
    for (i = 0; i < l.length; i++) l[i].style.translate = '0 ' + (-4.5 + 4.5 * Math.cos(6.2832 * (t + i * .26))).toFixed(1) + 'px';
  }, 85);
  window.MissionPlanetes = {   // pour verifier.js : où en est le jeu, et ce que la mission attend
    etat: function () { return { ecran: document.body.dataset.ecran, age: age, mission: idx, type: document.body.dataset.type, occupe: occupe, suivant: !$('#suivant').hidden, dit: dernierDit, journal: compte() }; },
    sonde: function () { return sonde ? sonde() : null; },
    ecran: function (x, y) { return versEcran(x, y); }
  };
  peindreSon(); accueil();
})();
