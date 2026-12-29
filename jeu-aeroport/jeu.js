// L'aéroport des petits pilotes : le jeu. Les défis et les règles sont dans donnees.js, les dessins dans dessins.js,
// les scènes (une par sorte de défi) dans scenes.js. Ici : les écrans, le doigt, la souris et le clavier, les sons,
// la voix de Pilou et ce qu'on retient. Rien ne sort du navigateur.
(function () {
  'use strict';
  var A = window.Aero, D = window.Dessins;
  var $ = function (s, d) { return (d || document).querySelector(s); };
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var TOUT = /[?&]tout\b/.test(location.search);            // ?tout : toutes les portes ouvertes (pour les parents pressés)
  var GRAINE = (/[?&]graine=(\d+)/.exec(location.search) || [])[1];   // ?graine=3 : toujours les mêmes défis (pour les essais)
  var PRESSE = /[?&]presse\b/.test(location.search);       // ?presse : pas d'attente entre deux défis (pour les essais automatiques)
  var CLE = 'aeroport-v1';

  /* ───────── ce qu'on retient (dans ce navigateur seulement) ───────── */
  var memo = { fait: { 4: [], 7: [], 9: [] }, paquets: {}, muet: false };
  function connus(t, age) {                // seulement de vraies activités, une fois chacune : une mémoire abîmée ne casse rien
    var vus = {};
    return (Array.isArray(t) ? t : []).filter(function (id) { var bon = !vus[id] && A.ACT[age].some(function (a) { return a.id === id; }); vus[id] = 1; return bon; });
  }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || '{}');
    if (lu && typeof lu === 'object') {
      if (lu.fait && typeof lu.fait === 'object') { memo.fait[4] = connus(lu.fait[4], 4); memo.fait[7] = connus(lu.fait[7], 7); memo.fait[9] = connus(lu.fait[9], 9); }
      if (lu.paquets && typeof lu.paquets === 'object' && !Array.isArray(lu.paquets)) memo.paquets = lu.paquets;
      memo.muet = !!lu.muet;
    }
  } catch (e) { /* mode privé : le jeu marche sans mémoire */ }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* tant pis */ } }

  /* ───────── sons (Web Audio, rien à télécharger) et voix ───────── */
  var ctx = null;
  function audio() {
    if (!ctx) { var AC = window.AudioContext || window.webkitAudioContext; if (AC) { try { ctx = new AC(); } catch (e) { ctx = null; } } }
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
  function souffle(quand, dur, freq, vol) {            // un bruit filtré : le vent, la flamme, l'air qui s'échappe
    if (memo.muet || !ctx) return;
    var k = Math.floor(ctx.sampleRate * dur), b = ctx.createBuffer(1, k, ctx.sampleRate), d = b.getChannelData(0), i;
    for (i = 0; i < k; i++) d[i] = (Math.random() * 2 - 1) * Math.sin(Math.PI * i / k);
    var s = ctx.createBufferSource(), f = ctx.createBiquadFilter(), g = ctx.createGain(), t = ctx.currentTime + (quand || 0);
    s.buffer = b; f.type = 'bandpass'; f.frequency.value = freq; f.Q.value = 0.9; g.gain.value = vol || 0.12;
    s.connect(f); f.connect(g); g.connect(ctx.destination); s.start(t);
  }
  function cloche(f, quand, dur, vol) { note(f, quand, dur, 'sine', vol); note(f * 2.01, quand, dur * 0.7, 'sine', vol * 0.4); note(f * 3.02, quand, dur * 0.4, 'sine', vol * 0.2); }
  var sons = {
    tic: function () { note(1400, 0, 0.03, 'triangle', 0.05); },
    pose: function () { note(240, 0, 0.09, 'triangle', 0.16, 150); souffle(0, 0.05, 1800, 0.08); },
    reprend: function () { note(520, 0, 0.09, 'sine', 0.08, 360); },
    plop: function () { note(300, 0, 0.14, 'sine', 0.16, 620); },
    bulle: function () { note(500 + Math.random() * 300, 0, 0.08, 'sine', 0.05, 900); },
    vent: function () { souffle(0, 0.45, 700 + Math.random() * 300, 0.16); },
    feu: function () { souffle(0, 0.32, 320 + Math.random() * 120, 0.3); },
    lache: function () { note(700, 0, 0.3, 'sine', 0.07, 260); },
    file: function () { souffle(0, 0.7, 1500, 0.14); note(500, 0, 0.5, 'sine', 0.05, 1100); },
    toc: function () { note(150, 0, 0.12, 'triangle', 0.22, 90); souffle(0, 0.06, 1400, 0.12); },
    roule: function () { note(180, 0, 0.08, 'triangle', 0.1, 140); souffle(0, 0.1, 900, 0.06); },
    oups: function () { note(392, 0, 0.16, 'sine', 0.09); note(330, 0.14, 0.24, 'sine', 0.09); },
    oui: function () { cloche(784, 0, 0.5, 0.1); cloche(1046.5, 0.1, 0.5, 0.1); cloche(1318.5, 0.2, 0.9, 0.1); },
    ding: function () { cloche(1568, 0, 1.2, 0.12); cloche(2093, 0.02, 0.9, 0.06); },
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
  // ce que la voix doit lire : les unités en toutes lettres, pas de symboles
  function pourVoix(t) {
    return String(t).replace(/<[^>]+>/g, '').replace(/[\u00a0 ]?km\/h/g, ' kilomètres à l\u2019heure').replace(/(\d)[\u00a0 ]kg(?![a-z])/g, '$1 kilos').replace(/(\d)[\u00a0 ]g(?![a-zà-ÿ])/g, '$1 grammes').replace(/\u2212[\u00a0 ]?/g, ' moins ').replace(/\+/g, ' plus ').replace(/÷/g, ' divisé par ').replace(/=/g, ' égale ').replace(/%/g, ' pour cent').replace(/(\d)[\u202f\u00a0 ](\d{3})(?!\d)/g, '$1$2').replace(/m\/s/g, 'mètres par seconde').replace(/(\d)[\u00a0 ]?°C/g, '$1 degrés').replace(/(\d)[\u00a0 ]?°/g, '$1 degrés')
      .replace(/(\d)[\u00a0 ]h[\u00a0 ]00/g, '$1 heures').replace(/(\d)[\u00a0 ]h[\u00a0 ]0?(\d)/g, '$1 heures $2').replace(/(\d)[\u00a0 ]km(?![a-zà-ÿ])/gi, '$1 kilomètres').replace(/(\d)[\u00a0 ]min(?![a-zà-ÿ])/gi, '$1 minutes')
      .replace(/(\d)[\u00a0 ]m(?![a-zà-ÿ])/gi, '$1 mètres').replace(/(\d)[\u00a0 ]s(?![a-zà-ÿ])/gi, '$1 secondes').replace(/×/g, ' fois ').replace(/[«»]/g, '');
  }
  function dire(txt) {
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
  function plusTard(f, ms) { var t = tour, id = setTimeout(function () { if (t === tour) f(); }, PRESSE ? Math.min(ms, 250) : ms); minuteries.push(id); return id; }
  function toutArreter() { tour++; minuteries.forEach(clearTimeout); minuteries = []; if (window.speechSynthesis) speechSynthesis.cancel(); prise = null; suite = null; }
  function secoue(elt) { if (!elt) return; elt.classList.remove('non'); void elt.getBoundingClientRect(); elt.classList.add('non'); }
  function pop(elt) { if (!elt) return; elt.classList.remove('pop'); void elt.getBoundingClientRect(); elt.classList.add('pop'); }
  function eclats(x, y, k) {
    if (CALME.matches) return;
    for (var i = 0; i < k; i++) {
      var e = document.createElement('i'), a = Math.random() * 6.283, r = 50 + Math.random() * 110;
      e.className = 'eclat'; e.style.left = x + 'px'; e.style.top = y + 'px'; e.style.background = D.COULEURS[i % D.COULEURS.length];
      e.style.setProperty('--dx', Math.round(Math.cos(a) * r) + 'px'); e.style.setProperty('--dy', Math.round(Math.sin(a) * r - 40) + 'px');
      document.body.appendChild(e); setTimeout(function (z) { z.remove(); }, 800, e);
    }
  }

  /* ───────── écrans ───────── */
  var age = 4, acts = A.ACT[4];
  var sv = $('#sv'), toile = $('#toile'), page = $('#page'), bas = $('#bas'), texte = $('#texte');
  function montrer(nom) {
    document.body.dataset.ecran = nom;
    ['accueil', 'hall', 'jeu', 'fete'].forEach(function (k) { $('#' + k).hidden = k !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#redire').hidden = nom !== 'jeu' && nom !== 'accueil' && age !== 4;   // l'accueil se réécoute, et à 4 ans la carte et la fête aussi
    $('#ou').hidden = nom !== 'jeu';
  }
  /* ───────── trois séries, et le niveau qui suit l'enfant (joueurs.js) ───────── */
  var SERIES = [4, 7, 9], JR = window.Joueurs, avances = {}, loin = 0, fautes = 0;
  var NIVEAUX = { 4: [3, 3.5, 4, 4.4, 4.8, 5.2, 5.7], 7: [6, 6.4, 6.8, 7.2, 7.6, 8, 8.4, 8.7], 9: [8.8, 9.3, 9.8, 10.3, 10.8, 11.3, 11.8, 12.4] };
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return memo.fait[a].length >= A.ACT[a].length; }
  function serieDe(porte) { return porte === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && memo.fait[9].length > 0) ? 9 : porte; }
  function dAvance(a) {                                // les portes ouvertes d'avance à un enfant qui les sait sans doute
    if (!joueur()) return 0;
    var porte = a === 4 ? 4 : 7;
    if (document.documentElement.getAttribute('data-palier') === String(porte)) avances[porte] = JR.avance(porte === 4 ? NIVEAUX[4] : NIVEAUX[7].concat(NIVEAUX[9]));
    return Math.max(0, Math.min(A.ACT[a].length - 1, (avances[porte] || 0) - (a === 9 ? A.ACT[7].length : 0)));
  }
  function estFait(a) { return memo.fait[age].indexOf(a.id) >= 0; }
  function ouvert() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer

  var BONJOUR = 'Bonjour\u00a0! Je suis Pilou, le pilote. Mes ailes sont trop petites pour voler, alors je conduis des avions. Va à la montgolfière, ou à la tour de contrôle.';
  function accueil() {
    toutArreter(); jeu.d = null; hors = BONJOUR;
    [4, 7].forEach(function (p) { var a = serieDe(p); $('#age' + p + ' .ou').textContent = memo.fait[a].length + ' / ' + A.ACT[a].length; });
    montrer('accueil');
  }
  var hors = '';                                       // ce qui se dit en dehors d'une manche : la carte, la fête
  function direHors(t) { hors = t; dire(t); }
  function choisirAge(a) {
    age = a; acts = A.ACT[a]; document.body.dataset.age = a;
    hall(null, true);
    direHors(memo.fait[age].length ? (a === 4 ? hors : 'Choisis une porte.') : 'Bienvenue dans mon aéroport\u00a0! Je suis Pilou. Touche la première porte.');
  }
  function hall(nouveau, muet) {
    toutArreter(); jeu.d = null; loin = dAvance(age); document.body.dataset.serie = age;
    $('#plusFacile').hidden = age === 4; $('#plusDifficile').hidden = age === 9 || age === 7 && !(finie(7) || memo.fait[9].length > 0 || cran() >= 8.8);
    var prochain = -1;
    acts.forEach(function (a, i) { if (prochain < 0 && !estFait(a)) prochain = i; });
    $('#portes').innerHTML = acts.map(function (a, i) {
      var fait = estFait(a), etat = fait ? 'fait' : i === prochain ? 'prochain' : ouvert(i) ? 'libre' : 'ferme';
      return '<button type="button" class="embarq ' + etat + (nouveau === a.id ? ' nouveau' : '') + '" data-i="' + i + '"' + (etat === 'ferme' ? ' disabled' : '') +
        ' aria-label="Porte ' + (i + 1) + '. ' + a.nom + (fait ? ' (réussi)' : etat === 'ferme' ? ' (pas encore ouverte)' : '') + '">' +
        '<span class="num">' + (i + 1) + '</span>' + D.svg(D.act[a.id], '0 0 100 100', 'image') + '<span class="nom">' + a.nom + '</span>' +
        (fait ? '<span class="etoile" aria-hidden="true">★</span>' : etat === 'ferme' ? '<span class="cadenas" aria-hidden="true"></span>' : '') + '</button>';
    }).join('');
    $('#portes').dataset.n = acts.length;
    $('#compte').textContent = memo.fait[age].length + ' / ' + acts.length;
    $('#hall .chef').innerHTML = D.pilou(memo.fait[age].length === acts.length ? 'joie' : '');
    montrer('hall');
    hors = prochain < 0 ? 'Tout est réussi\u00a0! Choisis une porte pour rejouer.' : 'Touche la porte qui bouge.'; if (age === 4 && !muet) dire(hors);
  }

  /* ───────── une activité : cinq défis ───────── */
  var jeu = { i: 0, act: null, defis: [], k: 0, d: null, S: null, T: null, essais: 0, bloque: false };
  var sale = false, prise = null, dernier = 0, tourne = false, suite = null;
  function lancer(i) {
    toutArreter();
    jeu.i = i; jeu.act = acts[i]; jeu.k = 0; fautes = 0;
    jeu.defis = A.defis(age, jeu.act.id, GRAINE != null ? +GRAINE : Math.floor(Math.random() * 1e6));
    $('#titre').textContent = jeu.act.nom;
    montrer('jeu');
    monter();
    if (!tourne) { tourne = true; dernier = 0; requestAnimationFrame(boucle); }
  }
  function points() {
    $('#pts').innerHTML = jeu.defis.map(function (x, k) { return '<i class="' + (k < jeu.k ? 'ok' : k === jeu.k ? 'ici' : '') + '"></i>'; }).join('');
  }
  function ecrire(t, cls) { texte.className = cls || ''; texte.textContent = t; }
  function monter() {
    var d = jeu.d = jeu.defis[jeu.k];
    jeu.T = T[d.type]; jeu.essais = 0; jeu.bloque = false; prise = null; suite = null;
    jeu.S = jeu.T.init(d); basQuand = 0;
    points();
    $('#tete').innerHTML = D.pilou('');
    var html = !!jeu.T.html; sv.style.display = html ? 'none' : ''; page.hidden = !html; if (!html) page.innerHTML = ''; else sv.innerHTML = '';
    toile.dataset.type = d.type;
    ecrire(d.dit); majBas(); sale = true; dessiner();
    jeu.voix = d.dit; dire(d.dit);
  }
  var basQuand = 0;                                    // les boutons viennent de changer : on ignore le toucher qui était en route
  function majBas() {
    if (jeu.S) jeu.S.tenu = null;
    basQuand = performance.now();
    bas.innerHTML = jeu.T.bas ? jeu.T.bas(jeu.S, jeu.d) : ''; bas.dataset.vide = bas.innerHTML ? '' : '1'; sale = true;
  }
  function avancer() { suite = null; jeu.k++; if (jeu.k < jeu.defis.length) monter(); else feter(); }
  // réussi : un mot de Pilou, des éclats, puis le défi suivant (ou la fête). Toucher la bulle fait passer tout de suite.
  function gagne(mot) {
    if (jeu.bloque === 'fin') return;
    jeu.bloque = 'fin'; prise = null; if (jeu.S) jeu.S.tenu = null;
    sons.oui();
    $('#tete').innerHTML = D.pilou('joie'); pop($('#tete'));
    var r = toile.getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + r.height / 2, 14);
    var p = $('#pts i.ici'); if (p) { p.className = 'ok'; pop(p); }
    mot = mot || '';
    ecrire('Bravo\u00a0! ' + mot, 'oui');
    dire(mot ? 'Bravo\u00a0! ' + mot : pris(['Bravo\u00a0!', 'Très bien\u00a0!', 'Oui, c\u2019est ça\u00a0!', 'Parfait\u00a0!']));
    sale = true;
    var t = tour, id = plusTard(function () { if (suite) avancer(); }, Math.min(9000, 1500 + mot.length * 55));
    suite = function () { if (t !== tour) return; clearTimeout(id); avancer(); };
  }
  function pris(t) { return t[Math.floor(Math.random() * t.length)]; }
  function oups(aide) {
    if (!jeu.essais) fautes++; jeu.essais++; sons.oups(); secoue(toile);
    $('#tete').innerHTML = D.pilou('oups');
    plusTard(function () { if (!jeu.bloque) $('#tete').innerHTML = D.pilou(''); }, 1400);
    if (aide) { ecrire(aide, 'aide'); dire(aide); }
    sale = true;
  }

  function dessiner() {
    if (!jeu.d || !sale) return;
    sale = false;
    var S = jeu.S, d = jeu.d;
    if (jeu.T.html) { page.innerHTML = jeu.T.html(S, d); return; }
    var w = toile.clientWidth, h = toile.clientHeight;
    if (w < 20 || h < 20) { sale = true; return; }
    var f = document.activeElement, fid = f && sv.contains(f) ? f.getAttribute('data-id') : null;
    sv.setAttribute('viewBox', '0 0 ' + w + ' ' + h);
    sv.innerHTML = jeu.T.vue(S, w, h, d);
    if (fid) { var e = sv.querySelector('[data-id="' + fid + '"]'); if (e) e.focus({ preventScroll: true }); }
  }
  function boucle(t) {
    if (document.body.dataset.ecran !== 'jeu') { tourne = false; return; }
    var dt = dernier ? Math.min(0.04, (t - dernier) / 1000) : 0.016; dernier = t;
    if (jeu.d && jeu.T.tic && jeu.T.tic(jeu.S, dt, jeu.d)) sale = true;
    dessiner();
    requestAnimationFrame(boucle);
  }

  var T = A.SCENES({
    gagne: gagne, oups: oups, ecrire: ecrire, dire: dire, sons: sons, majBas: majBas,
    age: function () { return age; }, bloque: function () { return !!jeu.bloque; }
  });

  /* ───────── le doigt, la souris, le clavier sur la scène ───────── */
  function pt(ev) { var r = sv.getBoundingClientRect(); return { x: ev.clientX - r.left, y: ev.clientY - r.top }; }
  toile.addEventListener('pointerdown', function (ev) {
    if (jeu.bloque || !jeu.d || jeu.T.html || prise) return;
    var c = ev.target.closest && ev.target.closest('[data-id]'); if (!c || !sv.contains(c)) return;
    audio();
    var id = c.getAttribute('data-id'), p = pt(ev);
    prise = { id: id, p0: p, bouge: false, pid: ev.pointerId, glisse: !!(jeu.T.prise && jeu.T.prise(jeu.S, id, p, jeu.d)) };
    try { toile.setPointerCapture(ev.pointerId); } catch (e) { /* tant pis */ }
    ev.preventDefault(); sale = true;
  });
  toile.addEventListener('pointermove', function (ev) {
    if (!prise || ev.pointerId !== prise.pid) return;
    var p = pt(ev);
    if (!prise.bouge && Math.hypot(p.x - prise.p0.x, p.y - prise.p0.y) > 7) prise.bouge = true;
    if (prise.glisse && prise.bouge) { jeu.T.glisse(jeu.S, p, prise.id, jeu.d); sale = true; }
  });
  function lacher(ev, annule) {
    if (!prise || ev.pointerId !== prise.pid) return;
    var x = prise, p = pt(ev); prise = null;
    if (!jeu.d) return;
    if (jeu.bloque) { if (x.glisse && jeu.T.annule) jeu.T.annule(jeu.S, x.id, jeu.d); return; }
    if (x.glisse && x.bouge && !annule) jeu.T.lache(jeu.S, p, x.id, jeu.d);
    else { if (x.glisse && jeu.T.annule) jeu.T.annule(jeu.S, x.id, jeu.d); if (!annule && !x.bouge && jeu.T.tape) jeu.T.tape(jeu.S, x.id, jeu.d); }
    sale = true;
  }
  toile.addEventListener('pointerup', function (ev) { lacher(ev, false); });
  toile.addEventListener('pointercancel', function (ev) { lacher(ev, true); });
  var FLECHES = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] };
  toile.addEventListener('keydown', function (ev) {
    if (jeu.bloque || !jeu.d || jeu.T.html) return;
    var c = ev.target.closest && ev.target.closest('[data-id]'); if (!c) return;
    var id = c.getAttribute('data-id');
    audio();
    if ((ev.key === 'Enter' || ev.key === ' ') && jeu.T.tape) { ev.preventDefault(); ev.stopPropagation(); jeu.T.tape(jeu.S, id, jeu.d); sale = true; }
  });
  document.addEventListener('keydown', function (ev) {      // les flèches font rouler l'avion, où que soit le curseur
    var f = FLECHES[ev.key];
    if (!f || document.body.dataset.ecran !== 'jeu' || !jeu.d || jeu.bloque || !jeu.T.fleche || ev.ctrlKey || ev.metaKey || ev.altKey) return;
    ev.preventDefault(); audio(); jeu.T.fleche(jeu.S, null, f[0], f[1], jeu.d); sale = true;
  });
  document.addEventListener('keydown', function (ev) {      // le pavé de chiffres se tape aussi au clavier
    if (document.body.dataset.ecran !== 'jeu' || !jeu.d || jeu.bloque || !jeu.T.touche || ev.ctrlKey || ev.metaKey || ev.altKey) return;
    if (ev.key === 'Enter' && ev.target.closest && ev.target.closest('button')) return;
    audio(); if (jeu.T.touche(jeu.S, ev.key, jeu.d)) { ev.preventDefault(); sale = true; }
  });
  // les boutons de la page et du bas : data-a (une action), data-tenir (on garde le doigt appuyé)
  // Le doigt agit dès qu'il se lève du bouton : certains navigateurs n'envoient pas de « click » quand le toucher
  // suit de très près un autre geste. Le « click » du navigateur qui suit est alors ignoré ; celui du clavier passe.
  var appuye = null, faitA = 0;
  document.addEventListener('pointerdown', function (ev) { var b = ev.target.closest && ev.target.closest('button,[data-a]'); appuye = b && !b.hasAttribute('data-tenir') ? b : null; }, true);
  document.addEventListener('pointerup', function (ev) {
    var b = appuye, e = document.elementFromPoint(ev.clientX, ev.clientY); appuye = null;
    if (!b || !e || !b.contains(e) || !b.isConnected || b.disabled) return;
    faitA = performance.now(); b.click();
  }, true);
  document.addEventListener('pointercancel', function () { appuye = null; }, true);
  document.addEventListener('click', function (ev) {
    if (ev.isTrusted && ev.detail !== 0 && performance.now() - faitA < 600 && ev.target.closest && ev.target.closest('button,[data-a]')) { ev.stopImmediatePropagation(); ev.preventDefault(); }
  }, true);
  $('#jeu').addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('[data-a]'); if (!b || jeu.bloque || !jeu.d) return;
    if (b.getAttribute('data-a') === 'choix' && performance.now() - basQuand < 450) return;
    audio();
    if (jeu.T.action) jeu.T.action(jeu.S, b.getAttribute('data-a'), b.getAttribute('data-v'), jeu.d, b);
    sale = true;
  });
  // garder le doigt appuyé (ou la touche Entrée / Espace) : la flamme, le souffle, le piston
  function tenirDebut(b) { if (jeu.bloque || !jeu.d) return; audio(); jeu.S.tenu = b.getAttribute('data-tenir'); b.classList.add('tenu'); sale = true; }
  function tenirFin() { if (jeu.S) jeu.S.tenu = null; var b = $('.tenu', bas); if (b) b.classList.remove('tenu'); sale = true; }
  bas.addEventListener('pointerdown', function (ev) {
    var b = ev.target.closest && ev.target.closest('[data-tenir]'); if (!b) return;
    ev.preventDefault(); tenirDebut(b);
    try { b.setPointerCapture(ev.pointerId); } catch (e) { /* tant pis */ }
  });
  ['pointerup', 'pointercancel'].forEach(function (k) { document.addEventListener(k, function () { if (jeu.S && jeu.S.tenu) tenirFin(); }, true); });
  bas.addEventListener('lostpointercapture', function () { if (jeu.S && jeu.S.tenu) tenirFin(); });
  bas.addEventListener('keydown', function (ev) {
    var b = ev.target.closest && ev.target.closest('[data-tenir]'); if (!b || (ev.key !== 'Enter' && ev.key !== ' ')) return;
    ev.preventDefault(); if (!ev.repeat) tenirDebut(b);
  });
  bas.addEventListener('keyup', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); tenirFin(); } });
  bas.addEventListener('focusout', function (ev) { if (ev.target.closest && ev.target.closest('[data-tenir]') && jeu.S && jeu.S.tenu) tenirFin(); });
  bas.addEventListener('mousedown', function (ev) { if (ev.target.closest && ev.target.closest('.touche')) ev.preventDefault(); });   // la souris ne prend pas le curseur : Entrée valide toujours
  bas.addEventListener('contextmenu', function (ev) { ev.preventDefault(); });
  window.addEventListener('blur', function () { if (jeu.S && jeu.S.tenu) tenirFin(); });
  if (window.ResizeObserver) new ResizeObserver(function () { sale = true; }).observe(toile);
  window.addEventListener('resize', function () { sale = true; });

  /* ───────── la fête ───────── */
  function feter() {
    toutArreter();
    var a = jeu.act, deja = estFait(a), paquet = '', offert = false, nb, total = acts.length, raison, suivant = -1;
    if (!deja) { if (joueur()) JR.resultat(fautes <= 2); memo.fait[age].push(a.id); }
    nb = memo.fait[age].length;
    // toutes les trois activités terminées (et à la toute dernière) : un paquet de cartes, une seule fois par palier et par âge
    raison = 'aeroport-' + age + '-' + (nb === total ? 'tout' : Math.floor(nb / 3));
    if (!deja && (nb % 3 === 0 || nb === total) && !(raison in memo.paquets)) {
      var demande = false;
      try { if (window.Paquet && window.Paquet.donner) { paquet = window.Paquet.donner(age === 4 ? '4' : '7', raison) || ''; demande = true; } } catch (e) { paquet = ''; }
      memo.paquets[raison] = demande ? 1 : 0; offert = true;
    }
    noter();
    acts.forEach(function (x, i) { if (suivant < 0 && !estFait(x)) suivant = i; });
    var tout = nb === total;
    $('#fete').innerHTML = '<div class="carton"><div class="chef">' + D.pilou('joie') + '</div><div class="etoiles" aria-hidden="true"><i>★</i><i>★</i><i>★</i></div>' +
      '<h2>' + (tout && !deja ? 'Tu es un vrai pilote\u00a0!' : 'Bravo\u00a0!') + '</h2><p>' + (tout && !deja ? 'Toutes les portes de l\u2019aéroport sont réussies.' : 'Porte ' + (jeu.i + 1) + ' réussie\u00a0: ' + a.nom.replace(/\u00a0[?!]$/, '') + '.') + '</p>' +
      (offert ? '<div class="cadeau"><span class="cartes" aria-hidden="true"><i></i><i></i><i></i></span><p><b>' + nb + ' portes réussies\u00a0!</b>' +
        (paquet ? ' Tu gagnes un paquet de cartes.</p><a class="btn or" href="' + paquet + '">Ouvrir mon paquet</a>' : ' Quel beau voyage\u00a0!</p>') + '</div>' : '') +
      '<div class="suite">' + (suivant >= 0 ? '<button type="button" class="btn" id="suivant">Porte suivante</button>' : '') + '<button type="button" class="btn clair" id="encore">Rejouer</button><button type="button" class="btn clair" id="versHall">L\u2019aéroport</button></div></div>';
    montrer('fete');
    sons.bravo();
    var r = $('#fete .carton').getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + 40, 26);
    direHors('Bravo\u00a0! ' + (tout && !deja ? 'Tu es un vrai pilote\u00a0!' : 'Porte réussie\u00a0!') + (offert && paquet ? ' Et tu gagnes un paquet de cartes\u00a0!' : '') + (age === 4 && suivant >= 0 ? ' Touche le bouton rouge pour continuer.' : ''));
    if ($('#suivant')) $('#suivant').addEventListener('click', function () { audio(); lancer(suivant); });
    $('#encore').addEventListener('click', function () { audio(); lancer(jeu.i); });
    $('#versHall').addEventListener('click', function () { audio(); hall(a.id); });
    var b = $('#suivant') || $('#versHall'); if (b) b.focus({ preventScroll: true });
  }

  /* ───────── les boutons de toujours ───────── */
  $('#age4').addEventListener('click', function () { audio(); choisirAge(serieDe(4)); });
  $('#age7').addEventListener('click', function () { audio(); choisirAge(serieDe(7)); });
  [['#plusFacile', -1], ['#plusDifficile', 1]].forEach(function (z) { $(z[0]).addEventListener('click', function () { var s = SERIES[SERIES.indexOf(age) + z[1]]; if (s) { audio(); sons.pose(); choisirAge(s); } }); });
  $('#portes').addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('.embarq'); if (!b || b.disabled) return;
    audio(); lancer(+b.getAttribute('data-i'));
  });
  $('#maison').addEventListener('click', function () { audio(); if (document.body.dataset.ecran === 'hall') accueil(); else hall(); });
  function redire() {
    if (document.body.dataset.ecran !== 'jeu') { audio(); dire(hors); return; }
    audio(); if (suite) { suite(); return; } if (jeu.d) dire(texte.textContent);
  }
  $('#redire').addEventListener('click', redire); $('#tete').addEventListener('click', redire);
  texte.addEventListener('click', function () { if (suite) suite(); });
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('#son').addEventListener('click', function () { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else { audio(); sons.plop(); } });
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && document.body.dataset.ecran !== 'accueil') { if (document.body.dataset.ecran === 'hall') accueil(); else hall(); } });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { if (window.speechSynthesis) speechSynthesis.cancel(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });

  majSon();
  AccueilAeroport({ sons: sons, note: note, audio: audio, dire: dire, bonjour: function () { direHors(BONJOUR); } });
  A.jeu = jeu; A.memo = memo;
  accueil();
})();
