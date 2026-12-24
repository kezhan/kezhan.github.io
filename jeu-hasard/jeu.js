// La fête foraine du hasard : le jeu. Les défis et les règles sont dans donnees.js, les dessins dans dessins.js.
// Ici : les écrans, le doigt, la souris et le clavier, les sons, la voix, et un petit contrôleur par sorte de défi
// (T.tri, T.peche, T.qcm…). Chaque contrôleur écrit sa scène en HTML ; la mise en page est faite par style.css.
// Tout ce qui se glisse peut aussi se toucher (on touche l'objet, puis sa place), ou se jouer au clavier.
(function () {
  'use strict';
  var F = window.Hasard, D = window.Dessins;
  var $ = function (s, d) { return (d || document).querySelector(s); };
  var $$ = function (s, d) { return Array.prototype.slice.call((d || document).querySelectorAll(s)); };
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var TOUT = /[?&]tout\b/.test(location.search);                      // ?tout : toutes les activités ouvertes
  var GRAINE = (/[?&]graine=(\d+)/.exec(location.search) || [])[1];   // ?graine=3 : toujours les mêmes défis (pour les essais)
  var PRESSE = /[?&]presse\b/.test(location.search);                  // ?presse : pas d'attente entre deux défis (pour les essais)
  var CLE = 'hasard-v1';
  // l'âge exact du joueur, quand il y en a un : son cran choisit les petits défis de trois ans, les stands déjà ouverts et les grands stands
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }

  /* ───────── ce qu'on retient (dans ce navigateur seulement) ───────── */
  var memo = { fait: { 4: [], 7: [], 9: [] }, paquets: {}, muet: false };
  function connus(t, age) {
    var vus = {};
    return (Array.isArray(t) ? t : []).filter(function (id) { var bon = !vus[id] && F.ACT[age].some(function (a) { return a.id === id; }); vus[id] = 1; return bon; });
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
  function cloche(f, quand, dur, vol) { note(f, quand, dur, 'sine', vol); note(f * 2.01, quand, dur * 0.7, 'sine', vol * 0.4); note(f * 3.02, quand, dur * 0.4, 'sine', vol * 0.2); }
  var sons = {
    tic: function () { note(1300, 0, 0.03, 'triangle', 0.05); },
    pose: function () { note(240, 0, 0.09, 'triangle', 0.16, 150); note(900, 0, 0.03, 'triangle', 0.04); },
    prend: function () { note(520, 0, 0.09, 'sine', 0.08, 700); },
    plop: function () { note(300, 0, 0.14, 'sine', 0.16, 620); },
    roule: function () { for (var i = 0; i < 9; i++) note(700 + i * 30, i * i * 0.012, 0.03, 'triangle', 0.05); },
    oups: function () { note(392, 0, 0.16, 'sine', 0.09); note(330, 0.14, 0.24, 'sine', 0.09); },
    oui: function () { cloche(784, 0, 0.5, 0.1); cloche(1046.5, 0.1, 0.5, 0.1); cloche(1318.5, 0.2, 0.9, 0.1); },
    ding: function () { cloche(1568, 0, 0.9, 0.1); },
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
  function dire(txt) {
    if (memo.muet || !window.speechSynthesis || !txt) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(F.voix(txt));
      u.lang = 'fr-FR'; u.rate = 0.92; u.pitch = 1.08; if (voix) u.voice = voix;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : les images suffisent */ }
  }

  /* ───────── petits outils ───────── */
  var minuteries = [], tour = 0;                       // tour : change dès qu'on quitte l'écran en cours
  function plusTard(f, ms) { var t = tour, id = setTimeout(function () { if (t === tour) f(); }, PRESSE ? Math.min(ms, 60) : CALME.matches ? Math.min(ms, 900) : ms); minuteries.push(id); return id; }
  function toutArreter() { tour++; minuteries.forEach(clearTimeout); minuteries = []; if (window.speechSynthesis) speechSynthesis.cancel(); lacherTout(); }
  document.addEventListener('animationend', function (ev) { if (ev.target.classList && (ev.animationName === 'non' || ev.animationName === 'pop')) ev.target.classList.remove('non', 'pop'); });
  function secoue(elt) { if (!elt) return; elt.classList.remove('non'); void elt.getBoundingClientRect(); elt.classList.add('non'); }
  function pop(elt) { if (!elt) return; elt.classList.remove('pop'); void elt.getBoundingClientRect(); elt.classList.add('pop'); }
  function pris(t) { return t[Math.floor(Math.random() * t.length)]; }
  function esc(t) { return String(t).replace(/&/g, '&amp;').replace(/"/g, '&quot;').replace(/</g, '&lt;'); }
  function eclats(x, y, k) {
    if (CALME.matches) return;
    for (var i = 0; i < k; i++) {
      var e = document.createElement('i'), a = Math.random() * 6.283, r = 50 + Math.random() * 110;
      e.className = 'eclat'; e.style.left = x + 'px'; e.style.top = y + 'px'; e.style.background = D.COULEURS[i % D.COULEURS.length];
      e.style.setProperty('--dx', Math.round(Math.cos(a) * r) + 'px'); e.style.setProperty('--dy', Math.round(Math.sin(a) * r - 40) + 'px');
      document.body.appendChild(e); setTimeout(function (z) { z.remove(); }, 800, e);
    }
  }
  function ic(dedans, vb, cls) { return D.svg(dedans, vb, cls); }
  function bouton(a, i, dedans, cls, nom, plus) { return '<button type="button" class="' + (cls || '') + '" data-a="' + a + '" data-i="' + i + '"' + (nom ? ' aria-label="' + esc(nom) + '"' : '') + (plus || '') + '>' + dedans + '</button>'; }
  function verifier(txt) { return '<button type="button" class="btn or" data-a="ok" data-i="">' + ic(D.SIGNE.coche) + '<span>' + (txt || 'Vérifier') + '</span></button>'; }
  function nomLot(o) { var L = F.LOTS[o.f], fem = o.f === 'balle' || o.f === 'etoile'; return F.cap(L.un) + ' ' + (fem ? F.COUL[o.c].f : F.COUL[o.c].m) + (o.t === 'grand' ? (fem ? ', grande' : ', grand') : o.t === 'petit' ? (fem ? ', petite' : ', petit') : ''); }

  /* ───────── écrans ───────── */
  var age = 4, acts = F.ACT[4];
  var scene = $('#scene'), bas = $('#bas'), texte = $('#texte'), zoneJeu = $('#jeu');
  function montrer(nom) {
    document.body.dataset.ecran = nom;
    ['accueil', 'carte', 'jeu', 'fete'].forEach(function (k) { $('#' + k).hidden = k !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#redire').hidden = nom !== 'jeu' && (age !== 4 || nom === 'accueil');   // à 4 ans, la carte et la fête se réécoutent aussi
    $('#ou').hidden = nom !== 'jeu';
  }
  function estFait(a) { return memo.fait[age].indexOf(a.id) >= 0; }
  // les stands trop faciles pour ce joueur sont ouverts d'avance ; le premier à faire vient juste après
  function avanceStands() { return joueur() ? JR.avance(F.AGES[age]) : 0; }
  function aFaire() { var i, d = avanceStands(); for (i = d; i < acts.length; i++) if (!estFait(acts[i])) return i; for (i = 0; i < acts.length; i++) if (!estFait(acts[i])) return i; return -1; }
  // les grands stands : le second tableau de la porte des grands ; une fois commencés, ils restent
  function grands() { return !!joueur() && (cran() >= 8.8 || memo.fait[9].length > 0 || memo.fait[7].length === F.ACT[7].length); }
  function ouvert(i) { return TOUT || i <= avanceStands() || estFait(acts[i]) || estFait(acts[i - 1]); }

  function accueil() {
    toutArreter(); jeu.d = null;
    [4, 7].forEach(function (a) { var t = a === 7 && grands() ? 9 : a; $('#age' + a + ' .ou').textContent = memo.fait[t].length + ' / ' + F.ACT[t].length; });
    if (cran() >= 8.8) $('#age7 .quoi').textContent = 'Probabilités, fréquences, pourcentages, moyennes';
    montrer('accueil');
  }
  var hors = '';                                       // ce qui se dit en dehors d'une manche : la carte, la fête
  function direHors(t) { hors = t; dire(t); }
  function choisirAge(a) {
    age = a; acts = F.ACT[a]; document.body.dataset.age = a === 9 ? 7 : a;
    carte(null, true);
    direHors(memo.fait[age].length ? (a === 4 ? hors : 'Choisis un stand.') : 'Bienvenue à la fête foraine ! Touche le premier stand.');
  }
  function carte(nouveau, muet) {
    toutArreter(); jeu.d = null;
    var prochain = aFaire(), autre = $('#autrePage');
    autre.hidden = !(age === 9 || age === 7 && (TOUT || grands())); autre.textContent = age === 9 ? 'Premiers stands' : 'Grands stands';
    $('#stands').innerHTML = acts.map(function (a, i) {
      var fait = estFait(a), etat = fait ? 'fait' : i === prochain ? 'prochain' : ouvert(i) ? 'libre' : 'ferme';
      return '<button type="button" class="stand ' + etat + (nouveau === a.id ? ' nouveau' : '') + '" data-i="' + i + '"' + (etat === 'ferme' ? ' disabled' : '') +
        ' aria-label="' + (i + 1) + '. ' + esc(a.nom) + (fait ? ' (réussi)' : etat === 'ferme' ? ' (pas encore ouvert)' : '') + '">' +
        '<span class="toit" aria-hidden="true"></span><span class="num">' + (i + 1) + '</span>' + ic(D.icone[a.id], '0 0 100 100', 'image') + '<span class="nom">' + F.html(a.nom) + '</span>' +
        (fait ? '<span class="etoile" aria-hidden="true">' + ic(D.lot('etoile', 'jaune')) + '</span>' : etat === 'ferme' ? '<span class="cadenas" aria-hidden="true"></span>' : '') + '</button>';
    }).join('');
    $('#stands').dataset.n = acts.length;
    $('#compte').textContent = memo.fait[age].length + ' / ' + acts.length;
    $('#carte .chef').innerHTML = ic(D.pompon(memo.fait[age].length === acts.length ? 'joie' : ''), '0 -8 100 110');
    montrer('carte');
    hors = prochain < 0 ? 'Tout est gagné\u00a0! Choisis un stand pour rejouer.' : 'Touche le stand qui bouge.'; if (age === 4 && !muet) dire(hors);
  }

  /* ───────── une activité : cinq défis ───────── */
  var jeu = { i: 0, act: null, defis: [], k: 0, d: null, S: null, T: null, essais: 0, bloque: false, voix: '' };
  function lancer(i) {
    toutArreter();
    jeu.i = i; jeu.act = acts[i]; jeu.k = 0;
    jeu.petit = age === 4 && !!joueur() && cran() < 4; jeu.neuf = !estFait(jeu.act);
    jeu.defis = F.defis(age, jeu.act.id, GRAINE != null ? +GRAINE : Math.floor(Math.random() * 1e6), jeu.petit);
    $('#titre').textContent = jeu.act.nom;
    montrer('jeu');
    monter();
  }
  function points() { $('#pts').innerHTML = jeu.defis.map(function (x, k) { return '<i class="' + (k < jeu.k ? 'ok' : k === jeu.k ? 'ici' : '') + '"></i>'; }).join(''); }
  function ecrire(t, cls) { texte.className = cls || ''; texte.innerHTML = F.html(t); jeu.voix = t; if (!cls) jeu.consigne = t; }
  function humeur(h) { $('#tete').innerHTML = ic(D.pompon(h), '0 -8 100 110'); }
  function monter() {
    var d = jeu.d = jeu.defis[jeu.k];
    jeu.T = T[d.type]; jeu.essais = 0; jeu.bloque = false; lacherTout();
    jeu.S = F.init(d); if (jeu.T.init) jeu.T.init(jeu.S, d);
    F.encours = { d: d, S: jeu.S, age: age, k: jeu.k, petit: jeu.petit };   // pour les essais (outils/jouer.js)
    points(); humeur('');
    scene.dataset.type = d.type; scene.classList.remove('non');
    ecrire(d.dit); rendu();
    dire(d.dit);
  }
  function cleDe(e) { return e && e.getAttribute ? (e.getAttribute('data-a') || '') + '|' + (e.getAttribute('data-i') || '') + '|' + (e.getAttribute('data-g') || '') : ''; }
  function rendu() {
    if (!jeu.d) return;
    var a = document.activeElement, cle = a && zoneJeu.contains(a) && a !== document.body ? cleDe(a) : null, h;
    h = jeu.T.scene(jeu.S, jeu.d);
    if (h !== scene.h_) { scene.innerHTML = h; scene.h_ = h; }
    h = jeu.T.bas ? jeu.T.bas(jeu.S, jeu.d) : '';
    if (h !== bas.h_) { bas.innerHTML = h; bas.h_ = h; }
    bas.dataset.vide = h ? '' : '1';
    if (jeu.T.apres) jeu.T.apres(jeu.S, jeu.d);
    montrerIndice(jeu.S, jeu.d);
    if (cle && cle !== '||' && !zoneJeu.contains(document.activeElement)) {
      var e = $$('[data-a],[data-g]', zoneJeu).filter(function (x) { return cleDe(x) === cle && !x.disabled; })[0];
      if (e) e.focus({ preventScroll: true });
    }
  }
  // après deux erreurs sur une question à choix, la bonne réponse s'éclaire : l'enfant n'est jamais coincé
  function montrerIndice(S, d) {
    var q = '';
    if (jeu.essais > (jeu.petit ? 0 : 1) && jeu.bloque !== 'fin') {
      if ((d.type === 'qcm' || d.type === 'tours') && S.phase === 'q') q = '[data-a="o"][data-i="' + d.bon + '"]';
      else if (d.type === 'peche' && S.phase === 'compte') q = '[data-a="n"][data-i="' + F.aPecher(d).length + '"]';
      else if (d.type === 'suite') { var libre = d.trous.filter(function (t) { return !S.mis[t]; })[0]; if (libre != null) q = '[data-a="opt"][data-i="' + d.options.indexOf(d.motif[libre]) + '"]'; }
    }
    $$('.indice', zoneJeu).forEach(function (e) { e.classList.remove('indice'); });
    var b = q && $(q, zoneJeu); if (b) b.classList.add('indice');
  }
  function avance(ms) { plusTard(function () { jeu.k++; if (jeu.k < jeu.defis.length) monter(); else feter(); }, ms); }
  // réussi : un mot de Pompon, des étoiles ; puis (sauf s'il reste une expérience à faire) le défi suivant
  function bravo(mot, plus) {
    if (joueur() && jeu.neuf) JR.resultat(jeu.essais <= (jeu.d.type === 'qcm' ? 0 : 1));
    sons.oui(); humeur('joie'); pop($('#tete'));
    var r = scene.getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + r.height / 2, 14);
    var b = pris(['Bravo !', 'Très bien !', 'Oui, c’est ça !', 'Parfait !']) + ' ' + (mot || '');
    ecrire(b, 'oui'); dire(b + (plus || ''));
    return b;
  }
  function gagne(mot) {
    if (jeu.bloque === 'fin') return;
    jeu.bloque = 'fin'; lacherTout();
    var b = bravo(mot);
    var p = $('#pts i.ici'); if (p) { p.className = 'ok'; pop(p); }
    avance(1500 + (mot ? F.voix(b).length * 52 : 0));
  }
  function oups(aide, doux) {
    if (!doux) { jeu.essais++; sons.oups(); secoue(scene); humeur('triste'); plusTard(function () { if (jeu.bloque !== 'fin') humeur(''); }, 1400); }
    if (aide) { ecrire(aide, 'aide'); dire(aide); }
  }
  function juger() { var r = F.juge(jeu.d, jeu.S); if (r.ok) gagne(r.mot); else oups(r.aide); return r; }

  /* ───────── le doigt, la souris, le clavier ───────── */
  // On agit quand le doigt se lève. Un objet « data-g » se glisse vers une place « data-z » ; sans bouger, c'est un toucher.
  var prise = null, dernier = 0;
  function lacherTout() { if (prise) { if (prise.clone) prise.clone.remove(); if (prise.g) prise.g.classList.remove('parti'); $$('.vise', scene).forEach(function (z) { z.classList.remove('vise'); }); } prise = null; }
  function agir(el) {
    if (!el || el.disabled || jeu.bloque || !jeu.d || !zoneJeu.contains(el)) return;
    audio();
    var a = el.getAttribute('data-a') || 'prend', i = el.hasAttribute('data-a') ? el.getAttribute('data-i') : el.getAttribute('data-g'), d = jeu.d;
    var r = jeu.T.clic(a, i, jeu.S, d, el);
    if (r !== false && jeu.d === d) rendu();
  }
  function zoneSous(x, y) {
    var t = document.elementsFromPoint(x, y), i, z;
    for (i = 0; i < t.length; i++) { if (prise && prise.clone && prise.clone.contains(t[i])) continue; z = t[i].closest && t[i].closest('[data-z]'); if (z && scene.contains(z)) return z; }
    return null;
  }
  zoneJeu.addEventListener('pointerdown', function (ev) {
    if (prise || (ev.button != null && ev.button > 0) || !jeu.d) return;
    var el = ev.target.closest && ev.target.closest('[data-a],[data-g]'); if (!el || !zoneJeu.contains(el) || el.disabled) return;
    prise = { el: el, g: jeu.bloque ? null : ev.target.closest('[data-g]'), x0: ev.clientX, y0: ev.clientY, ptr: ev.pointerId, bouge: false, clone: null };
  });
  document.addEventListener('pointermove', function (ev) {
    if (!prise || ev.pointerId !== prise.ptr || !prise.g) return;
    var dx = ev.clientX - prise.x0, dy = ev.clientY - prise.y0;
    if (!prise.bouge) {
      if (dx * dx + dy * dy < 64 || jeu.bloque) return;
      var r = prise.g.getBoundingClientRect(), c = prise.g.cloneNode(true);
      prise.bouge = true; audio(); sons.prend();
      c.classList.add('vole'); c.removeAttribute('data-g'); c.removeAttribute('data-a'); c.setAttribute('aria-hidden', 'true');
      c.style.width = r.width + 'px'; c.style.height = r.height + 'px'; c.style.left = r.left + 'px'; c.style.top = r.top + 'px';
      document.body.appendChild(c); prise.clone = c; prise.g.classList.add('parti');
    }
    prise.clone.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(1.12)';
    var z = zoneSous(ev.clientX, ev.clientY);
    $$('.vise', scene).forEach(function (q) { if (q !== z) q.classList.remove('vise'); });
    if (z) z.classList.add('vise');
  });
  function finGeste(ev, annule) {
    if (!prise || ev.pointerId !== prise.ptr) return;
    var p = prise, z, ici;
    if (p.bouge) {
      z = annule ? null : zoneSous(ev.clientX, ev.clientY);
      lacherTout(); dernier = Date.now();
      if (!annule && !jeu.bloque && jeu.d && jeu.T.pose) { var d = jeu.d; jeu.T.pose(p.g.getAttribute('data-g'), z ? z.getAttribute('data-z') : null, jeu.S, d); if (jeu.d === d) rendu(); }
      return;
    }
    lacherTout();
    if (annule) return;
    ici = document.elementFromPoint(ev.clientX, ev.clientY);
    dernier = Date.now();
    if (ici && p.el.contains(ici) && document.contains(p.el)) agir(p.el);
  }
  document.addEventListener('pointerup', function (ev) { finGeste(ev, false); });
  document.addEventListener('pointercancel', function (ev) { finGeste(ev, true); });
  // le clavier (et les aides techniques) : un « clic » qui ne suit pas un geste
  zoneJeu.addEventListener('click', function (ev) { if (ev.detail !== 0 && Date.now() - dernier < 600) return; agir(ev.target.closest && ev.target.closest('[data-a],[data-g]')); });
  zoneJeu.addEventListener('keydown', function (ev) {
    if (ev.key !== 'Enter' && ev.key !== ' ') return;
    var el = ev.target.closest && ev.target.closest('[data-a]'); if (!el || el.tagName === 'BUTTON') return;
    ev.preventDefault(); agir(el);
  });
  zoneJeu.addEventListener('contextmenu', function (ev) { if (ev.target.closest('#scene')) ev.preventDefault(); });

  /* ───────── les scènes que l'on regarde (et où l'on touche parfois la réponse) ───────── */
  function lotHtml(o, cls) { return '<span class="lot t-' + o.t + ' ' + (cls || '') + '">' + ic(D.lot(o.f, o.c)) + '</span>'; }
  function facesDe(sc) { return sc.sorte === 'de' || (sc.sorte === 'juste' && sc.quoi === 'de') ? 1 : 2; }
  function appareil(sorte, data, lettre, S, touche) {
    var dedans, att = touche ? ' data-a="lot" data-i="0" role="button" tabindex="0" aria-label="Essayer"' : '';
    if (sorte === 'sac') dedans = ic(D.sac(data, { lettre: lettre }), D.VB_SAC);
    else if (sorte === 'roue') dedans = ic(D.roue(data, { lettre: lettre }), D.VB_ROUE);
    else dedans = (data === 1 ? [''] : ['rouge', 'bleu']).map(function (c, k) { return '<span class="face" data-c="' + c + '">' + ic(D.de(S && S.faces ? S.faces[k] : [5, 3][k], c)) + '</span>'; }).join('');
    return '<div class="appareil ap-' + sorte + '" data-ap="' + sorte + '"' + att + '>' + dedans + '</div>';
  }
  function pastille(c) { return '<i class="pastille" style="background:' + D.HEX[c] + ';border-color:' + D.FONCE[c] + '"></i>'; }
  function pileTickets(k) { var s = ''; for (var i = 0; i < k; i++) s += '<span class="ticket' + (i === k - 1 ? ' haut' : '') + '">' + ic(D.ticket(), '0 16 100 68') + '</span>'; return s; }
  var SC = {
    groupes: function (sc, d, S, actif) {
      var O = D.OBJ[sc.objet];
      function tas(k, serre) { var s = ''; for (var i = 0; i < k; i++) s += '<span class="un">' + ic(O) + '</span>'; return '<span class="tasobj' + (serre ? ' serre' : '') + '">' + s + '</span>'; }
      return '<div class="groupes">' + (sc.modele ? '<div class="modele"><span class="pp">' + ic(D.pompon(''), '0 -8 100 110') + '</span><div class="plateau fixe">' + tas(sc.modele, false) + '</div></div>' : '') +
        '<div class="rang">' + sc.groupes.map(function (k, i) { return bouton('o', i, tas(k, sc.serre[i]), 'plateau', 'Plateau ' + (i + 1), actif ? '' : ' disabled'); }).join('') + '</div></div>';
    },
    sac: function (sc, d, S, actif, exp) { return appareil('sac', sc.boules, '', S, exp); },
    roue: function (sc, d, S, actif, exp) { return appareil('roue', sc.parts, '', S, exp); },
    de: function (sc, d, S, actif, exp) { return appareil('de', 1, '', S, exp); },
    des: function (sc, d, S, actif, exp) { return appareil('des', 2, '', S, exp); },
    duel: function (sc, d, S, actif) {
      return '<div class="duel">' + ['A', 'B'].map(function (L, i) {
        var ap = appareil(sc.quoi, sc[L], L, S);
        return actif ? bouton('o', i, ap, 'choixap', d.options[i].t) : '<div class="choixap">' + ap + '</div>';
      }).join('') + '</div>';
    },
    juste: function (sc, d, S, actif, exp) {
      function gains(J) {
        if (J.coul) return pastille(J.coul);
        if (J.faces) return J.faces.map(function (v) { return '<span class="pf">' + ic(D.de(v)) + '</span>'; }).join('');
        return '<b class="som">' + J.somme + '</b>';
      }
      function joueur(k, J) { return '<div class="joueur"><span class="tete">' + ic(D.visage(k)) + '</span><b>' + F.ENFANTS[k].nom + '</b><span class="gains">' + gains(J) + '</span></div>'; }
      return '<div class="juste">' + joueur('lila', sc.A) + appareil(sc.quoi, sc.quoi === 'roue' ? sc.parts : facesDe(sc), '', S, exp) + joueur('tom', sc.B) + '</div>';
    },
    barres: function (sc) { return '<div class="graphe"><p class="titre">' + F.html(sc.titre) + '</p>' + ic(D.barres(sc.cats, sc.nb, Math.max(6, Math.max.apply(null, sc.nb) + 1)), '0 0 300 210') + '</div>'; },
    picto: function (sc) {
      return '<div class="pictovue"><p class="titre">' + F.html(sc.titre) + '</p>' + legende(sc.unite) + sc.cats.map(function (c, i) {
        var s = '', k; for (k = 0; k < Math.floor(sc.nb[i] / sc.unite); k++) s += '<span class="bh">' + ic(D.bonhomme()) + '</span>';
        if (sc.unite === 2 && sc.nb[i] % 2) s += '<span class="bh">' + ic(D.bonhomme(true)) + '</span>';
        return '<div class="ligne"><span class="cat">' + ic(D.OBJ[c]) + '</span><span class="des">' + s + '</span></div>';
      }).join('') + '</div>';
    },
    table: function (sc, d, S, actif) {
      var z = d.options[0].z, s = '<div class="double" style="--c:' + sc.cols.length + '"><span class="coin"></span>';
      sc.cols.forEach(function (c) { s += '<span class="th col">' + ic(D.OBJ[c]) + '<em>' + F.CATS[c].court + '</em></span>'; });
      sc.lignes.forEach(function (k, l) {
        s += '<span class="th lig">' + ic(D.visage(k)) + '<em>' + F.ENFANTS[k].nom + '</em></span>';
        sc.val[l].forEach(function (v, c) { s += z ? bouton('o', l * sc.cols.length + c, v, 'td', d.options[l * sc.cols.length + c].t.replace(/ : \d+$/, ''), actif ? '' : ' disabled') : '<span class="td">' + v + '</span>'; });
      });
      return s + '</div>';
    },
    arbre: function (sc) { var a = D.arbre(sc.theme, sc.A, sc.B, 'points'); return '<div class="arbrevue seul">' + ic(a.svg, '0 0 ' + a.w + ' ' + a.h) + '</div>'; },
    // une ardoise : ce qu'on sait, et parfois la machine dont on parle
    affiche: function (sc, d, S) {
      var m = sc.quoi === 'sac' ? appareil('sac', sc.boules, '', S) : sc.quoi === 'roue' ? appareil('roue', sc.parts, '', S) :
        sc.quoi === 'mystere' ? '<div class="appareil ap-sac">' + ic(D.sac([]) + '<text x="100" y="160" font-size="96" font-weight="800" text-anchor="middle" fill="' + D.C.encre + '">?</text>', D.VB_SAC) + '</div>' :
        sc.quoi === 'piece' ? '<div class="appareil ap-piece" data-ap="piece">' + ic(D.piece(sc.cote || 'pile')) + '</div>' : '';
      return '<div class="affiche' + (m ? ' avec' : '') + '">' + m + '<div class="ardoise">' + (sc.lignes || []).map(function (l, i) { return '<p>' + (sc.couls && sc.couls[i] ? pastille(sc.couls[i]) : '') + '<span>' + F.html(l) + '</span></p>'; }).join('') +
        (sc.cartes ? '<div class="scores">' + sc.cartes.map(function (v, i) { return (i && sc.fleche ? '<i class="vers">' + ic(D.SIGNE.fleche) + '</i>' : '') + '<b' + (v === '?' ? ' class="cache"' : '') + '>' + v + '</b>'; }).join('') + '</div>' : '') + '</div></div>';
    },
    // toutes les issues de deux tirages à la suite, dans un tableau
    issues: function (sc) {
      function un(x) { return x === 'pile' || x === 'face' ? '<span class="pc">' + ic(D.piece(x)) + '</span>' : pastille(x); }
      return '<div class="issues" style="--c:' + sc.B.length + '"><span class="coin"></span>' + sc.B.map(function (b) { return '<span class="th">' + un(b) + '</span>'; }).join('') +
        sc.A.map(function (a) { return '<span class="th">' + un(a) + '</span>' + sc.B.map(function (b) { return '<span class="ci">' + un(a) + un(b) + '</span>'; }).join(''); }).join('') + '</div>';
    },
    disque: function (sc) { return '<div class="appareil ap-roue">' + ic(D.disque(sc.parts, sc.den, sc.traits), D.VB_ROUE) + '</div>'; },
    tickets: function (sc) {
      return '<div class="niveler fixe">' + sc.tours.map(function (k, j) { return '<div class="tourk"><div class="pile">' + pileTickets(k) + '</div><b class="nb">' + k + '</b><span class="qui">' + ic(D.visage(sc.enfants[j])) + '<em>' + F.ENFANTS[sc.enfants[j]].nom + '</em></span></div>'; }).join('') + '</div>';
    }
  };
  function legende(u) { return '<p class="legende"><span class="bh">' + ic(D.bonhomme()) + '</span> = ' + (u === 2 ? '2 enfants' : '1 enfant') + '</p>'; }

  /* ───────── les expériences : on essaie pour de vrai, après avoir raisonné ───────── */
  function prochainAngle(avant, i, k) {                    // la roue tourne toujours vers l'avant et s'arrête dans la part i
    var cible = 360 - (i + 0.5 + (Math.random() - 0.5) * 0.6) * 360 / k, base = Math.floor((avant || 0) / 360) * 360 + 720;
    return base + cible;
  }
  function poser(S, anime) {
    $$('.ci', scene).forEach(function (c, k) { c.classList.toggle('vu', !!S.vu && S.vu[0] === k); });
    $$('.appareil', scene).forEach(function (el, k) {
      var ap = el.getAttribute('data-ap'), v = S.vu ? S.vu[k] : null, e;
      if (ap === 'roue') { e = $('.rot', el); if (anime) void e.getBoundingClientRect(); e.style.transition = anime && !CALME.matches && !PRESSE ? 'transform 1.15s cubic-bezier(.17,.8,.25,1)' : 'none'; e.style.transform = 'rotate(' + ((S.ang && S.ang[k]) || 0) + 'deg)'; }
      else if (ap === 'sac') {                          // la boule tirée sort du sac et se pose à côté du col
        $$('.tiree', el).forEach(function (b) { b.classList.remove('tiree'); b.style.transform = ''; });
        e = v == null ? null : $('.b' + v, el);
        if (e) { var pl = D.placesSac($$('g[class^="b"]', el).length)[v]; e.classList.add('tiree'); e.style.transform = 'translate(' + (172 - pl.x) + 'px,' + (22 - pl.y) + 'px)'; }
      }
      else if (ap === 'piece') { if (v != null) { el.innerHTML = ic(D.piece(v ? 'face' : 'pile')); if (anime) pop(el); } }
      else if (S.faces) $$('.face', el).forEach(function (f, q) { f.innerHTML = ic(D.de(S.faces[q], f.getAttribute('data-c'))); if (anime) pop(f); });
    });
  }
  function resultats(S, d) {
    var e = d.exp, m = 1, s = '';
    e.cats.forEach(function (c) { m = Math.max(m, S.C.par[c.cle] || 0); });
    e.cats.forEach(function (c) {
      var k = S.C.par[c.cle] || 0, pied = c.enfant ? '<span class="pv">' + ic(D.visage(c.enfant)) + '</span>' : c.coul && e.mode !== 'duel' ? pastille(c.coul) : '<em>' + c.nom + '</em>';
      s += '<div class="col"><b>' + k + '</b><span class="tige"><i style="height:' + Math.round(k / m * 100) + '%;background:' + (c.coul ? D.HEX[c.coul] : c.cle === 'A' ? D.HEX.rouge : c.cle === 'B' ? D.HEX.bleu : D.HEX.violet) + '"></i></span>' + pied + '</div>';
    });
    return '<p class="total">' + F.mille(S.C.n) + (e.mode === 'des' || d.scene.sorte === 'de' || d.scene.quoi === 'piece' ? ' lancer' : ' essai') + (S.C.n > 1 ? 's' : '') + '</p><div class="cols" data-n="' + e.cats.length + '">' + s + '</div>';
  }
  function nomDuLot(d, k) {
    var s = d.scene.sorte === 'duel' || d.scene.sorte === 'juste' ? d.scene.quoi : d.scene.sorte;
    if (d.scene.sorte === 'juste') return k + ' parties';
    if (d.scene.sorte === 'issues') return F.mille(k) + ' essais';
    return s === 'sac' ? (k === 1 ? 'Tirer 1 boule' : 'Tirer ' + F.mille(k) + ' boules') : s === 'roue' ? 'Lancer ' + F.mille(k) + ' fois' : F.mille(k) + ' lancers';
  }
  function experience(nb, S, d) {
    if (S.occupe) return;
    var e = d.exp, pas = Math.min(nb, 16), parPas = nb / pas, fait = 0, seul = nb === 1, sc = d.scene, quoi = sc.sorte === 'duel' || sc.sorte === 'juste' ? sc.quoi : sc.sorte;
    S.occupe = true; rendu();
    if (quoi === 'roue') sons.roule(); else sons.plop();
    function un() {
      var res, q, i;
      for (q = Math.floor(fait * parPas + 1e-9); q < Math.floor((fait + 1) * parPas + 1e-9); q++) { res = F.tirer(e, Math.random); S.C.n++; for (i = 0; i < res.cles.length; i++) S.C.par[res.cles[i]] = (S.C.par[res.cles[i]] || 0) + 1; }
      S.vu = res.vu; fait++;
      if (quoi === 'roue') { S.ang = S.ang || []; res.vu.forEach(function (v, k) { S.ang[k] = prochainAngle(S.ang[k], v, $$('.appareil', scene)[k] ? (sc.sorte === 'duel' ? sc[k ? 'B' : 'A'].length : sc.parts.length) : 1); }); }
      else if (quoi === 'de' || quoi === 'des') S.faces = e.mode === 'des' ? res.vu : quoi === 'de' ? [res.vu[0] + 1] : [Math.floor(res.vu[0] / 6) + 1, res.vu[0] % 6 + 1];
      poser(S, seul);
      if (seul && quoi === 'roue') { plusTard(fin, 1250); return; }
      montrerResultats();
      if (fait < pas) plusTard(un, 75); else plusTard(fin, seul ? 350 : 150);
    }
    function montrerResultats() { var r = $('.resultats', scene); if (r) r.innerHTML = resultats(S, d); }
    function fin() {
      S.occupe = false; sons.ding();
      var t = F.bilan(d, S.C); ecrire(t, 'oui'); dire(t);
      rendu(); montrerResultats();
    }
    un();
  }

  /* ───────── les contrôleurs : un par sorte de défi ───────── */
  var T = {};

  // ── une question, des réponses (dans la scène ou en bas), puis parfois une expérience ──
  T.qcm = {
    scene: function (S, d) {
      var q = S.phase === 'q', sc = d.scene;
      return '<div class="qcm s-' + sc.sorte + (q ? '' : ' exp') + (sc.quoi ? ' q-' + sc.quoi : '') + '"><div class="montre">' + SC[sc.sorte](sc, d, S, q && jeu.bloque !== 'fin', !q && !S.occupe && d.exp.lots[0] === 1) + '</div>' +
        (q ? '' : '<div class="resultats">' + resultats(S, d) + '</div>') + '</div>';
    },
    apres: function (S) { poser(S, false); },
    bas: function (S, d) {
      if (S.phase === 'q') return d.options.map(function (o, i) {
        if (o.z) return '';
        var img = o.ic ? ic(D.SIGNE[o.ic]) : o.coul ? pastille(o.coul) : o.cat ? ic(D.OBJ[o.cat]) : o.enfant ? ic(D.visage(o.enfant)) : '';
        return bouton('o', i, img + '<span>' + F.html(o.t) + '</span>', 'rep' + (img ? ' image' : d.options.some(function (x) { return x.t.length > 14 && !x.ic; }) ? ' phrase' : ' nombre') + (o.coul ? ' coul' : ''), o.t);
      }).join('');
      return d.exp.lots.map(function (k) { return bouton('lot', k, '<span>' + nomDuLot(d, k) + '</span>', 'btn clair', '', S.occupe ? ' disabled' : ''); }).join('') +
        '<button type="button" class="btn or" data-a="suite" data-i=""' + (S.occupe || !S.C.n ? ' disabled' : '') + '><span>Suite</span>' + ic(D.SIGNE.fleche) + '</button>';
    },
    clic: function (a, i, S, d) {
      if (a === 'o' && S.phase === 'q') {
        S.rep = +i;
        var r = F.juge(d, S);
        if (!r.ok) { oups(r.aide); return; }
        if (!d.exp) { gagne(r.mot); return; }
        S.phase = 'exp'; S.C = { n: 0, par: {} }; S.vu = null;
        bravo(r.mot + ' ' + d.invite, age === 4 ? ' Quand tu as fini, touche la flèche.' : '');
        var p = $('#pts i.ici'); if (p) pop(p);
      } else if (a === 'lot' && S.phase === 'exp') { experience(+i || d.exp.lots[0], S, d); return false; }
      else if (a === 'suite' && S.phase === 'exp' && !S.occupe) { jeu.bloque = 'fin'; var q = $('#pts i.ici'); if (q) { q.className = 'ok'; pop(q); } sons.tic(); avance(150); }
    }
  };

  // ── 4 ans : trier les lots ──
  function etiquette(d, j) {
    var b = d.boites[j];
    if (d.critere === 'couleur') return '<i class="tache" style="background:' + D.HEX[b] + ';border-color:' + D.FONCE[b] + '"></i>';
    if (d.critere === 'forme') return '<span class="ombre">' + ic(D.lot(b, 'gris')) + '</span>';
    return '<span class="ombre ' + b + '">' + ic(D.lot(d.objets[0].f, 'gris')) + '</span>';
  }
  function nomBoite(d, j) { var b = d.boites[j]; return d.critere === 'couleur' ? 'La boîte ' + F.COUL[b].f : d.critere === 'forme' ? 'La boîte des ' + F.LOTS[b].des : 'La boîte des ' + b + 's'; }
  T.tri = {
    scene: function (S, d) {
      var tas = '', boites;
      d.objets.forEach(function (o, i) { if (S.lieu[i] < 0) tas += '<button type="button" class="prend' + (S.choisi === i ? ' choisi' : '') + '" data-g="' + i + '" aria-label="' + esc(nomLot(o)) + '">' + lotHtml(o) + '</button>'; });
      boites = d.boites.map(function (b, j) {
        var dedans = ''; d.objets.forEach(function (o, i) { if (S.lieu[i] === j) dedans += lotHtml(o, 'range'); });
        return '<div class="boite' + (S.choisi != null ? ' appel' : '') + '" role="button" tabindex="0" data-a="zone" data-i="' + j + '" data-z="' + j + '" aria-label="' + esc(nomBoite(d, j)) + '"><span class="etiq">' + etiquette(d, j) + '</span><div class="dedans">' + dedans + '</div></div>';
      }).join('');
      return '<div class="tri c-' + d.critere + '"><div class="tas">' + tas + '</div><div class="boites">' + boites + '</div></div>';
    },
    clic: function (a, i, S, d) {
      if (a === 'prend') { S.choisi = S.choisi === +i ? null : +i; sons.prend(); }
      else if (a === 'zone') { if (S.choisi == null) { oups('Touche d’abord un lot, puis sa boîte. Ou fais-le glisser.', true); return; } T.tri.pose(S.choisi, i, S, d); }
    },
    pose: function (g, z, S, d) {
      S.choisi = null;
      if (z == null) return;
      if (F.boiteDe(d, +g) !== +z) { oups(F.aideTri(d, +g)); return; }
      S.lieu[+g] = +z; sons.pose();
      if (S.lieu.every(function (l) { return l >= 0; })) { rendu(); juger(); }
    }
  };

  // ── 4 ans : la pêche aux canards ──
  var MARE = [[16, 24], [50, 20], [84, 24], [33, 53], [67, 51], [16, 80], [84, 80], [50, 82]];
  T.peche = {
    init: function (S) { S.t0 = Date.now(); S.dit = -1; },
    scene: function (S, d) {
      var mare = '', panier = '', t = (Date.now() - S.t0) / 1000;
      d.canards.forEach(function (c, i) {
        if (S.pris.indexOf(i) >= 0) return;
        mare += '<button type="button" class="canard" data-a="canard" data-i="' + i + '" style="left:' + MARE[i][0] + '%;top:' + MARE[i][1] + '%;animation-delay:' + (-((t + i * 0.7) % 3.2)).toFixed(2) + 's" aria-label="Un canard ' + F.COUL[c].m + '"' + (S.phase === 'peche' ? '' : ' disabled') + '>' + ic(D.canard(c)) + '</button>';
      });
      S.pris.forEach(function (i, k) { panier += bouton('dit', k, ic(D.canard(d.canards[i])) + (S.dit >= k ? '<b>' + (k + 1) + '</b>' : ''), 'pris' + (S.dit === k ? ' pop' : ''), 'Canard pêché'); });
      return '<div class="peche"><div class="bassin"><i class="vague v1"></i><i class="vague v2"></i>' + mare + '</div><div class="panier"><span class="canne">' + ic(D.SIGNE.canne) + '</span><div class="prises">' + panier + '</div></div></div>';
    },
    bas: function (S, d) {
      if (S.phase !== 'compte') return '';
      return (d.nombres || [1, 2, 3, 4, 5, 6]).map(function (v) { return bouton('n', v, v, 'rep nombre', String(v)); }).join('');
    },
    clic: function (a, i, S, d) {
      if (a === 'canard' && S.phase === 'peche') {
        var c = d.canards[+i];
        if (d.cible && c !== d.cible) { oups('Celui-ci est ' + F.COUL[c].m + '. On pêche seulement les canards ' + F.COUL[d.cible].m + 's.'); return; }
        S.pris.push(+i); sons.plop();
        if (S.pris.length === F.aPecher(d).length) { S.phase = 'compte'; ecrire(d.dit2); dire(d.dit2); }
      } else if (a === 'dit') { S.dit = Math.max(S.dit, +i); sons.tic(); dire(F.NOMBRES[+i + 1]); }
      else if (a === 'n' && S.phase === 'compte') { S.rep = +i; var r = juger(); if (r.ok) S.dit = 99; }
    }
  };

  // ── 4 ans : une tour par sorte ──
  T.tours = {
    scene: function (S, d) {
      var tas = '', q = S.phase === 'q';
      d.objets.forEach(function (st, i) { if (S.lieu[i] < 0) tas += '<button type="button" class="prend' + (S.choisi === i ? ' choisi' : '') + '" data-g="' + i + '" aria-label="' + esc(nomLot({ f: d.sortes[st].f, c: d.sortes[st].c })) + '">' + lotHtml({ f: d.sortes[st].f, c: d.sortes[st].c, t: 'moyen' }) + '</button>'; });
      return '<div class="tours' + (q ? ' question' : '') + '"><div class="tas">' + tas + '</div><div class="colonnes">' + d.sortes.map(function (st, j) {
        var pile = ''; d.objets.forEach(function (o, i) { if (S.lieu[i] === j) pile += lotHtml({ f: st.f, c: st.c, t: 'moyen' }, 'etage'); });
        return '<div class="col' + (S.choisi != null || q ? ' appel' : '') + '" role="button" tabindex="0" data-a="' + (q ? 'o' : 'zone') + '" data-i="' + j + '" data-z="' + j + '" aria-label="La tour des ' + F.LOTS[st.f].des + '"><div class="pile">' + pile + '</div><span class="pied">' + ic(D.lot(st.f, 'gris')) + '</span></div>';
      }).join('') + '</div></div>';
    },
    clic: function (a, i, S, d) {
      if (a === 'prend') { S.choisi = S.choisi === +i ? null : +i; sons.prend(); }
      else if (a === 'zone') { if (S.choisi == null) { oups('Touche d’abord un lot, puis sa tour. Ou fais-le glisser.', true); return; } T.tours.pose(S.choisi, i, S, d); }
      else if (a === 'o') { S.rep = +i; juger(); }
    },
    pose: function (g, z, S, d) {
      S.choisi = null;
      if (z == null || S.phase !== 'pose') return;
      if (d.objets[+g] !== +z) { oups(F.aideTours(d, +g)); return; }
      S.lieu[+g] = +z; sons.pose();
      if (S.lieu.every(function (l) { return l >= 0; })) { S.phase = 'q'; sons.ding(); ecrire(d.dit2); dire(d.dit2); }
    }
  };

  // ── 4 ans : la guirlande ──
  T.suite = {
    scene: function (S, d) {
      var libre = d.trous.filter(function (t) { return !S.mis[t]; })[0];
      return '<div class="guirlande" style="--n:' + d.motif.length + '"><div class="fil">' + d.motif.map(function (m, i) {
        var trou = d.trous.indexOf(i) >= 0, mis = S.mis[i];
        return '<span class="pend' + (trou && !mis ? ' trou' + (i === libre ? ' ici' : '') : '') + (trou && mis ? ' mis' : '') + '">' + ic(trou ? (mis ? D.pendu(mis) : D.TROU) : D.pendu(m)) + '</span>';
      }).join('') + '</div></div>';
    },
    bas: function (S, d) { return d.options.map(function (o, k) { return bouton('opt', k, ic(D.pendu(o)), 'rep dessin', 'Un ' + F.nomItem(o)); }).join(''); },
    clic: function (a, i, S, d) {
      if (a !== 'opt') return;
      var libre = d.trous.filter(function (t) { return !S.mis[t]; })[0];
      if (libre == null) return;
      if (d.options[+i] !== d.motif[libre]) { oups(F.aideSuite(d)); return; }
      S.mis[libre] = d.options[+i]; sons.pose();
      if (d.trous.every(function (t) { return S.mis[t]; })) { rendu(); juger(); }
    }
  };

  // ── 7 ans : le sondage ──
  T.batons = {
    scene: function (S, d) {
      var foule = d.reponses.map(function (c, i) {
        var v = S.vu[i];
        return bouton('gamin', i, v ? ic(D.OBJ[d.cats[c]]) + (v === 2 ? '<i class="fait">' + ic(D.SIGNE.coche) + '</i>' : '') : ic(D.visage(i)), 'gamin v' + v, v ? 'Enfant ' + (i + 1) + ' : ' + F.CATS[d.cats[c]].nom + (v === 2 ? ' (compté)' : '') : 'Enfant ' + (i + 1));
      }).join('');
      var rangs = d.cats.map(function (c, i) {
        return '<div class="rang' + (S.faux === i ? ' faux' : '') + '"><span class="cat">' + ic(D.OBJ[c]) + '<em>' + F.CATS[c].court + '</em></span><span class="marques">' + D.batons(S.nb[i]) + '</span>' +
          bouton('moins', i, ic(D.SIGNE.moins), 'pm', 'Enlever un bâton : ' + F.CATS[c].court, S.nb[i] ? '' : ' disabled') + bouton('plus', i, ic(D.SIGNE.plus), 'pm plus', 'Ajouter un bâton : ' + F.CATS[c].court) + '</div>';
      }).join('');
      return '<div class="sondage"><div class="foule" data-n="' + d.reponses.length + '">' + foule + '</div><div class="feuille">' + rangs + '</div></div>';
    },
    bas: function () { return verifier('C’est compté !'); },
    clic: function (a, i, S, d) {
      i = +i;
      if (a === 'gamin') { if (!S.vu[i]) { S.vu[i] = 1; sons.plop(); dire(F.CATS[d.cats[d.reponses[i]]].nom); } else { S.vu[i] = S.vu[i] === 1 ? 2 : 1; sons.tic(); } }
      else if (a === 'plus') { if (S.nb[i] < 12) { S.nb[i]++; sons.tic(); } S.faux = -1; }
      else if (a === 'moins') { if (S.nb[i] > 0) { S.nb[i]--; sons.tic(); } S.faux = -1; }
      else if (a === 'ok') {
        if (S.vu.some(function (v) { return !v; })) { oups('Il reste des enfants à interroger : touche-les tous.', true); sons.oups(); return; }
        var r = juger(); S.faux = r.ok ? -1 : r.rang;
      }
    }
  };

  // ── 7 ans : construire un diagramme en barres ou un pictogramme ──
  T.graphe = {
    scene: function (S, d) {
      var src, g, l;
      if (d.style === 'barres') {
        src = d.cats.map(function (c, i) { return '<div class="rang"><span class="cat">' + ic(D.OBJ[c]) + '<em>' + F.CATS[c].court + '</em></span><span class="marques">' + D.batons(d.nb[i]) + '</span></div>'; }).join('');
        g = '<div class="axe">'; for (l = d.max; l >= 0; l--) g += '<span>' + l + '</span>'; g += '</div>';
        g += d.cats.map(function (c, i) {
          var s = ''; for (l = d.max; l >= 1; l--) s += bouton('case', i + '-' + l, '', 'case' + (l <= S.h[i] ? ' plein' : '') + (l === S.h[i] ? ' haut' : ''), F.CATS[c].court + ' : ' + l);
          return '<div class="colonne c' + (i % 4) + '">' + s + '<span class="pied">' + ic(D.OBJ[c]) + '</span></div>';
        }).join('');
        return '<div class="construire barres"><div class="source feuille">' + src + '</div><div class="chart" style="--max:' + d.max + '">' + g + '</div></div>';
      }
      src = d.cats.map(function (c, i) { return '<div class="rang"><span class="cat">' + ic(D.OBJ[c]) + '<em>' + F.CATS[c].court + '</em></span><b class="val">' + d.nb[i] + '</b></div>'; }).join('');
      g = d.cats.map(function (c, i) {
        var s = ''; for (l = 0; l < S.h[i]; l++) s += '<span class="bh">' + ic(D.bonhomme()) + '</span>';
        return '<div class="ligne"><span class="cat">' + ic(D.OBJ[c]) + '</span><span class="des">' + s + '</span>' + bouton('moins', i, ic(D.SIGNE.moins), 'pm', 'Enlever un dessin : ' + F.CATS[c].court, S.h[i] ? '' : ' disabled') + bouton('plus', i, ic(D.SIGNE.plus), 'pm plus', 'Ajouter un dessin : ' + F.CATS[c].court, S.h[i] < 7 ? '' : ' disabled') + '</div>';
      }).join('');
      return '<div class="construire picto"><div class="source feuille nombres">' + src + '</div><div class="pictovue">' + legende(d.unite) + g + '</div></div>';
    },
    bas: function () { return verifier(); },
    clic: function (a, i, S) {
      if (a === 'case') { var p = i.split('-'), c = +p[0], l = +p[1]; S.h[c] = S.h[c] === l ? l - 1 : l; sons.tic(); }
      else if (a === 'plus') { if (S.h[+i] < 7) { S.h[+i]++; sons.tic(); } }
      else if (a === 'moins') { if (S.h[+i] > 0) { S.h[+i]--; sons.tic(); } }
      else if (a === 'ok') juger();
    }
  };

  // ── 7 ans : préparer un sac ──
  T.fabrique = {
    scene: function (S, d) {
      var s = '';
      for (var k = 0; k < d.taille; k++) s += k < S.b.length ? bouton('ote', k, '', 'boule', 'Enlever cette boule ' + F.COUL[S.b[k]].f, ' style="background:' + D.HEX[S.b[k]] + ';border-color:' + D.FONCE[S.b[k]] + '"') : '<span class="vide"></span>';
      return '<div class="fabrique"><div class="sacdom" data-n="' + d.taille + '"><i class="col"></i><div class="boules">' + s + '</div></div><p class="note">' + S.b.length + ' / ' + d.taille + '</p></div>';
    },
    bas: function (S, d) {
      return d.couleurs.map(function (c) { return bouton('met', c, pastille(c) + ic(D.SIGNE.plus), 'rep image coul ajoute', 'Ajouter une boule ' + F.COUL[c].f); }).join('') + verifier();
    },
    clic: function (a, i, S, d) {
      if (a === 'met') { if (S.b.length >= d.taille) { oups('Le sac est plein. Touche une boule du sac pour l’enlever.', true); return; } S.b.push(i); sons.plop(); }
      else if (a === 'ote') { S.b.splice(+i, 1); sons.tic(); }
      else if (a === 'ok') juger();
    }
  };

  // ── 7 ans : toutes les façons de faire une somme avec deux dés ──
  T.grille = {
    scene: function (S, d) {
      var s = '<span class="coin">+</span>', a, b;
      for (b = 1; b <= 6; b++) s += '<span class="th">' + ic(D.de(b, 'bleu')) + '</span>';
      for (a = 1; a <= 6; a++) {
        s += '<span class="th">' + ic(D.de(a, 'rouge')) + '</span>';
        for (b = 1; b <= 6; b++) { var k = a + '-' + b; s += bouton('c', k, S.sel[k] ? a + b : '', 'c' + (S.sel[k] ? ' sel' : '') + (S.sel[k] && a + b !== d.somme && S.montre ? ' faux' : ''), 'Dé rouge ' + a + ', dé bleu ' + b + (S.sel[k] ? ' : ' + (a + b) : '')); }
      }
      return '<div class="grille">' + s + '</div>';
    },
    bas: function () { return verifier(); },
    clic: function (a, i, S) {
      if (a === 'c') { if (S.sel[i]) delete S.sel[i]; else S.sel[i] = 1; sons.tic(); S.montre = false; }
      else if (a === 'ok') { S.montre = true; juger(); }
    }
  };

  // ── 7 ans : toutes les combinaisons, rangées dans un arbre ──
  T.arbre = {
    scene: function (S, d) {
      var a = D.arbre(d.theme, d.A, d.B, S.fait), nomA = d.theme === 'tenue' ? 'Chapeau' : d.theme === 'boules' ? 'En bas' : 'Contenant', nomB = d.theme === 'tenue' ? 'Nœud' : d.theme === 'boules' ? 'En haut' : 'Parfum';
      function choix(t, q, sel, nom) { return '<div class="choix"><em>' + nom + '</em>' + t.map(function (k, i) { return bouton(q, i, ic(D.item(k)), 'opt' + (sel === i ? ' sel' : ''), F.ITEMS[k], ' aria-pressed="' + (sel === i) + '"'); }).join('') + '</div>'; }
      return '<div class="arbrejeu"><div class="arbrevue">' + ic(a.svg, '0 0 ' + a.w + ' ' + a.h) + '</div><div class="atelier">' + choix(d.A, 'a', S.a, nomA) + choix(d.B, 'b', S.b, nomB) +
        '<div class="apercu">' + (S.a >= 0 && S.b >= 0 ? ic(D.combo(d.theme, d.A[S.a], d.B[S.b])) : ic(D.TROU)) + '</div></div></div>';
    },
    bas: function (S, d) { return '<button type="button" class="btn or" data-a="ajoute" data-i=""' + (S.a >= 0 && S.b >= 0 ? '' : ' disabled') + '>' + ic(D.SIGNE.plus) + '<span>Ajouter à l’arbre</span></button><span class="reste">' + S.fait.length + ' / ' + d.A.length * d.B.length + '</span>'; },
    clic: function (a, i, S, d) {
      if (a === 'a') { S.a = +i; sons.tic(); } else if (a === 'b') { S.b = +i; sons.tic(); }
      else if (a === 'ajoute' && S.a >= 0 && S.b >= 0) {
        var k = S.a + '-' + S.b;
        if (S.fait.indexOf(k) >= 0) { oups('Celle-ci est déjà dans l’arbre. Cherche une branche encore vide !'); return; }
        S.fait.push(k); S.a = -1; S.b = -1; sons.pose();
        if (F.juge(d, S).ok) { rendu(); juger(); }
        else { var reste = d.A.length * d.B.length - S.fait.length; ecrire('Trouvée ! Il en reste ' + reste + '.', 'oui'); }
      }
    }
  };

  // ── 7 ans : rendre une roue équitable ──
  T.repare = {
    scene: function (S, d) {
      function joueur(k, c) { var q = F.compte(S.parts, c), s = ''; for (var i = 0; i < q; i++) s += pastille(c); return '<div class="joueur"><span class="tete">' + ic(D.visage(k)) + '</span><b>' + F.ENFANTS[k].nom + ' : ' + q + '</b><span class="gains">' + s + '</span></div>'; }
      return '<div class="juste reparer">' + joueur('lila', d.ca) + '<div class="appareil ap-roue" data-ap="roue">' + ic(D.roue(S.parts, { touche: true }), D.VB_ROUE) + '</div>' + joueur('tom', d.cb) + '</div>';
    },
    bas: function () { return verifier(); },
    clic: function (a, i, S, d) {
      if (a === 'part') { S.parts[+i] = S.parts[+i] === d.ca ? d.cb : d.ca; sons.tic(); }
      else if (a === 'ok') juger();
    }
  };

  // ── 7 ans : le partage égal ──
  T.niveler = {
    scene: function (S, d) {
      return '<div class="niveler">' + S.t.map(function (k, j) {
        var s = ''; for (var i = 0; i < k; i++) s += '<span class="ticket' + (i === k - 1 ? ' haut' : '') + '"' + (i === k - 1 ? ' data-g="' + j + '"' : '') + '>' + ic(D.ticket(), '0 16 100 68') + '</span>';
        return '<div class="tourk' + (S.choisi === j ? ' choisi' : S.choisi >= 0 ? ' appel' : '') + '" role="button" tabindex="0" data-a="tour" data-i="' + j + '" data-z="' + j + '" aria-label="' + F.ENFANTS[d.enfants[j]].nom + ' : ' + k + ' ticket' + (k > 1 ? 's' : '') + '"><div class="pile">' + s + '</div><b class="nb">' + k + '</b><span class="qui">' + ic(D.visage(d.enfants[j])) + '<em>' + F.ENFANTS[d.enfants[j]].nom + '</em></span></div>';
      }).join('') + '</div>';
    },
    bouge: function (de, vers, S) {
      if (de === vers || S.t[de] < 1) return;
      if (S.t[vers] >= 9) { oups('Cette pile est déjà bien haute !', true); return; }
      S.t[de]--; S.t[vers]++; sons.pose();
      if (S.t.every(function (x) { return x === S.t[0]; })) { rendu(); juger(); }
    },
    clic: function (a, i, S) {
      i = +i;
      if (S.choisi < 0) { if (S.t[i] > 0) { S.choisi = i; sons.prend(); } }
      else if (S.choisi === i) S.choisi = -1;
      else { var de = S.choisi; S.choisi = -1; T.niveler.bouge(de, i, S); }
    },
    pose: function (g, z, S) { S.choisi = -1; if (z != null) T.niveler.bouge(+g, +z, S); }
  };

  /* ───────── la fête à la fin d'une activité ───────── */
  function feter() {
    toutArreter();
    var a = jeu.act, deja = estFait(a), paquet = '', offert = false, nb, total = acts.length, raison, suivant = -1;
    if (!deja) memo.fait[age].push(a.id);
    nb = memo.fait[age].length;
    // toutes les trois activités terminées : un paquet de cartes, une seule fois par palier et par âge
    raison = 'hasard-' + age + '-' + Math.floor(nb / 3);
    if (!deja && nb % 3 === 0 && !memo.paquets[raison]) {
      var demande = false;
      try { if (window.Paquet && window.Paquet.donner) { paquet = window.Paquet.donner(age === 9 ? '7' : String(age), raison) || ''; demande = true; } } catch (e) { paquet = ''; }
      memo.paquets[raison] = demande ? 1 : 0; offert = true;
    }
    noter();
    suivant = aFaire();
    var tout = nb === total;
    $('#fete').innerHTML = '<div class="carton"><div class="chef">' + ic(D.pomponGrand('joie'), '0 0 120 130') + '</div><div class="etoiles" aria-hidden="true">' + [1, 2, 3].map(function () { return '<i>' + ic(D.lot('etoile', 'jaune')) + '</i>'; }).join('') + '</div>' +
      '<h2>' + (tout && !deja ? 'Toute la fête est gagnée !'.replace(' !', '\u00a0!') : 'Bravo\u00a0!') + '</h2><p>' + (tout && !deja ? (age === 9 ? 'Fractions, fréquences, pourcentages : tu sais calculer une chance.' : 'Tu sais trier, compter et apprivoiser le hasard.') : 'Stand réussi\u00a0: ' + F.html(a.nom.replace(/ \?$/, '')) + '.') + '</p>' +
      (offert ? '<div class="cadeau"><span class="cartes" aria-hidden="true"><i></i><i></i><i></i></span><p><b>' + nb + ' stands réussis\u00a0!</b>' +
        (paquet ? ' Tu gagnes un paquet de cartes.</p><a class="btn or" href="' + paquet + '">Ouvrir mon paquet</a>' : ' Quel beau travail\u00a0!</p>') + '</div>' : '') +
      '<div class="suite">' + (suivant >= 0 ? '<button type="button" class="btn" id="suivant">Stand suivant</button>' : '') + '<button type="button" class="btn clair" id="encore">Rejouer</button><button type="button" class="btn clair" id="versCarte">La fête</button></div></div>';
    montrer('fete');
    sons.bravo();
    var r = $('#fete .carton').getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + 40, 26);
    direHors('Bravo ! ' + (tout && !deja ? 'Toute la fête est gagnée !' : 'Stand réussi !') + (offert && paquet ? ' Et tu gagnes un paquet de cartes !' : '') + (age === 4 && suivant >= 0 ? ' Touche le bouton rouge pour continuer.' : ''));
    if ($('#suivant')) $('#suivant').addEventListener('click', function () { audio(); lancer(suivant); });
    $('#encore').addEventListener('click', function () { audio(); lancer(jeu.i); });
    $('#versCarte').addEventListener('click', function () { audio(); carte(a.id); });
    var b = $('#suivant') || $('#versCarte'); if (b) b.focus({ preventScroll: true });
  }

  /* ───────── les boutons de toujours ───────── */
  $('#age4').addEventListener('click', function () { audio(); choisirAge(4); });
  $('#age7').addEventListener('click', function () { audio(); choisirAge(grands() ? 9 : 7); });
  $('#autrePage').addEventListener('click', function () { audio(); sons.tic(); choisirAge(age === 9 ? 7 : 9); });
  $('#stands').addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('.stand'); if (!b || b.disabled) return;
    audio(); lancer(+b.getAttribute('data-i'));
  });
  $('#maison').addEventListener('click', function () { audio(); if (document.body.dataset.ecran === 'carte') accueil(); else carte(); });
  // après une aide, réécouter redonne aussi la question, à l'écran et à voix haute
  function redire() {
    if (document.body.dataset.ecran !== 'jeu') { audio(); dire(hors); return; }
    audio(); if (!jeu.d) return;
    var t = jeu.voix;
    if (texte.className === 'aide') { t = jeu.consigne + ' ' + t; ecrire(jeu.consigne); }
    dire(t);
  }
  $('#redire').addEventListener('click', redire); $('#tete').addEventListener('click', redire);
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('#son').addEventListener('click', function () { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else { audio(); sons.plop(); } });
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && document.body.dataset.ecran !== 'accueil') { if (document.body.dataset.ecran === 'carte') accueil(); else carte(); } });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { if (window.speechSynthesis) speechSynthesis.cancel(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });

  // l'accueil : un dessin par âge, et Pompon entre les deux
  $('#age4 .dessin').innerHTML = ic(D.porte[4]);
  $('#age7 .dessin').innerHTML = ic(D.porte[7]);
  $('#accueil .chef').innerHTML = ic(D.pomponGrand('joie'), '0 0 120 130');
  majSon();
  accueil();
})();
