// La petite pâtisserie : le jeu. Les recettes et les règles sont dans recettes.js, les dessins dans dessins.js.
(function () {
  'use strict';
  var P = window.Patisserie, D = window.Dessins;
  var $ = function (s, d) { return (d || document).querySelector(s); };
  var $$ = function (s, d) { return Array.prototype.slice.call((d || document).querySelectorAll(s)); };
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var TOUT = /[?&]tout\b/.test(location.search);        // ?tout : toutes les recettes ouvertes (pour les parents pressés)
  var CLE = 'patisserie-v1';

  /* ───────── ce qu'on retient (dans ce navigateur seulement) ───────── */
  var memo = { fait: { 4: [], 7: [] }, paquets: {}, muet: false };
  function connues(t, liste) {             // seulement de vraies recettes, une fois chacune : une mémoire abîmée ne casse rien
    var vues = {};
    return (Array.isArray(t) ? t : []).filter(function (id) { var bon = !vues[id] && liste.some(function (r) { return r.id === id; }); vues[id] = 1; return bon; });
  }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || '{}');
    if (lu && typeof lu === 'object') {
      if (lu.fait && typeof lu.fait === 'object') { memo.fait[4] = connues(lu.fait[4], P.R4); memo.fait[7] = connues(lu.fait[7], P.R7.concat(P.GRANDES)); }
      if (lu.paquets && typeof lu.paquets === 'object' && !Array.isArray(lu.paquets)) memo.paquets = lu.paquets;
      memo.muet = !!lu.muet;
    }
  } catch (e) { /* mode privé : le jeu marche sans mémoire */ }
  // l'âge exact du joueur, quand il y en a un : son cran choisit le départ, l'aide des tout-petits et l'ouverture des grandes recettes
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* tant pis */ } }

  /* ───────── sons (Web Audio) et voix ───────── */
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
  function souffle(quand, dur, freq, vol) {            // un bruit filtré : farine, liquide qui coule
    if (memo.muet || !ctx) return;
    var n = Math.floor(ctx.sampleRate * dur), b = ctx.createBuffer(1, n, ctx.sampleRate), d = b.getChannelData(0), i;
    for (i = 0; i < n; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / n);
    var s = ctx.createBufferSource(), f = ctx.createBiquadFilter(), g = ctx.createGain(), t = ctx.currentTime + (quand || 0);
    s.buffer = b; f.type = 'bandpass'; f.frequency.value = freq; f.Q.value = 1.2; g.gain.value = vol || 0.12;
    s.connect(f); f.connect(g); g.connect(ctx.destination); s.start(t);
  }
  function cloche(f, quand, dur, vol) { note(f, quand, dur, 'sine', vol); note(f * 2.01, quand, dur * 0.7, 'sine', vol * 0.4); note(f * 3.02, quand, dur * 0.4, 'sine', vol * 0.2); }
  var sons = {
    tic: function () { note(1400, 0, 0.03, 'triangle', 0.05); },
    plop: function () { note(300, 0, 0.14, 'sine', 0.16, 620); },
    pose: function () { note(620, 0, 0.08, 'sine', 0.1); note(410, 0.02, 0.06, 'triangle', 0.05); },
    reprend: function () { note(520, 0, 0.09, 'sine', 0.08, 360); },
    verse: function () { souffle(0, 0.22, 900, 0.1); note(420 + Math.random() * 160, 0, 0.1, 'sine', 0.05, 700); },
    poudre: function () { souffle(0, 0.18, 2600, 0.12); },
    coupe: function () { souffle(0, 0.08, 3800, 0.14); note(880, 0.02, 0.06, 'triangle', 0.05); },
    oups: function () { note(392, 0, 0.16, 'sine', 0.09); note(330, 0.14, 0.24, 'sine', 0.09); },
    oui: function () { cloche(784, 0, 0.5, 0.1); cloche(1046.5, 0.1, 0.5, 0.1); cloche(1318.5, 0.2, 0.9, 0.1); },
    ding: function () { cloche(1568, 0, 1.6, 0.16); cloche(2093, 0.02, 1.2, 0.08); },
    bravo: function () {
      var air = [[523.3, 1], [659.3, 1], [784, 1], [1046.5, 2], [880, 1], [1046.5, 1], [1174.7, 1], [1318.5, 3]], x = 0.05;
      air.forEach(function (n) { cloche(n[0], x, n[1] * 0.3, 0.1); note(n[0] / 2, x, n[1] * 0.2, 'triangle', 0.05); x += n[1] * 0.15; });
    }
  };
  var voix = null;
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
  }
  var jeton = 0, direT = 0, enAttente = null;
  function taire() { jeton++; clearTimeout(direT); enAttente = null; try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  // retard : le temps qu'un bruitage finisse ; puis : ce qui suit la phrase (au plus tard après « garde », même si la voix est coupée ou en panne)
  function dire(txt, retard, puis) {
    taire(); enAttente = puis || null;
    var j = jeton;
    function fini() { if (j !== jeton) return; jeton++; clearTimeout(direT); enAttente = null; if (puis) puis(); }
    function garde(ms) { clearTimeout(direT); if (puis) direT = setTimeout(fini, ms); }
    if (memo.muet || document.hidden || !window.speechSynthesis) { garde(CALME.matches ? 1200 : 2600); return; }
    if (retard) { direT = setTimeout(function () { if (j === jeton) parler(txt, j, fini, garde); }, retard); return; }
    parler(txt, j, fini, garde);
  }
  function parler(txt, j, fini, garde) {
    garde(2600);
    try {
      var partie = false, debut = Date.now();
      var u = new SpeechSynthesisUtterance(String(txt).replace(/<[^>]+>/g, '').replace(/mL/g, 'millilitres').replace(/dL/g, 'décilitres').replace(/cL/g, 'centilitres').replace(/(\d)[ \u00a0]kg\b/g, '$1 kilogrammes').replace(/(\d)[ \u00a0]g\b/g, '$1 grammes').replace(/%/g, 'pour cent').replace(/\u202f/g, ''));
      u.lang = 'fr-FR'; u.rate = 0.92; u.pitch = 1.1; if (voix) u.voice = voix;
      u.onstart = function () { partie = true; if (j === jeton) garde(3000 + 120 * u.text.length); }; u.onend = function () { if (Date.now() - debut > 400) fini(); }; u.onerror = function () { if (partie) fini(); };
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : les images suffisent */ }
  }

  /* ───────── petits outils ───────── */
  var minuteries = [], tour = 0;                       // tour : change dès qu'on quitte l'écran en cours
  function plusTard(f, ms) { var id = setTimeout(f, CALME.matches ? Math.min(ms, 400) : ms); minuteries.push(id); return id; }
  function toutArreter() { tour++; clearTimeout(rappel); minuteries.forEach(clearTimeout); minuteries = []; taire(); arreterConfettis(); }
  function ic(nom, cls) { return D.svg(D.ing[nom] || D.petit[nom] || '', '0 0 100 100', cls); }
  function fois(n, f) { var s = ''; for (var i = 0; i < n; i++) s += f(i); return s; }
  function r1(x) { return Math.round(x * 10) / 10; }
  function secoue(elt) { elt.classList.remove('non'); void elt.getBoundingClientRect(); elt.classList.add('non'); }
  function pop(elt) { if (!elt) return; elt.classList.remove('pop'); void elt.getBoundingClientRect(); elt.classList.add('pop'); }

  // fait voler une image d'un élément à un autre, puis appelle fin() — sauf si l'enfant est parti entre-temps
  function voler(de, vers, html, fin) {
    var t = tour;
    if (CALME.matches || !de || !vers) { if (fin) fin(); return; }
    var a = de.getBoundingClientRect(), b = vers.getBoundingClientRect(), v = document.createElement('div');
    v.className = 'vol'; v.innerHTML = html;
    v.style.cssText = 'left:' + a.left + 'px;top:' + a.top + 'px;width:' + a.width + 'px;height:' + a.height + 'px';
    document.body.appendChild(v);
    var dx = b.left + b.width / 2 - (a.left + a.width / 2), dy = b.top + b.height / 2 - (a.top + a.height / 2);
    requestAnimationFrame(function () { requestAnimationFrame(function () { v.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(.55) rotate(25deg)'; }); });
    setTimeout(function () { v.remove(); if (fin && t === tour) fin(); }, 430);
  }

  /* ───────── écrans ───────── */
  var age = 4, recettes = P.R4, ditVitrine = '', ditFete = '';
  var avance = 0, auFond = false;       // avance : recettes ouvertes d'avance ; auFond : on regarde la vitrine des grandes recettes
  function grandes(a) {
    return a === 7 && !!joueur() && (cran() >= 8.8 || P.R7.every(function (r) { return memo.fait[7].indexOf(r.id) >= 0; }) || P.GRANDES.some(function (r) { return memo.fait[7].indexOf(r.id) >= 0; }));
  }
  function carnet(a) { return a === 4 ? P.R4 : grandes(a) ? P.R7.concat(P.GRANDES) : P.R7; }
  function reprendre() { recettes = carnet(age); avance = joueur() ? JR.avance(P.AGES[age].slice(0, recettes.length)) : 0; }
  function montrer(nom) {
    document.body.dataset.ecran = nom;
    ['accueil', 'vitrine', 'jeu', 'fete'].forEach(function (n) { $('#' + n).hidden = n !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#redire').hidden = nom === 'accueil';
    $('#ou').hidden = nom !== 'jeu';
  }
  function estFait(r) { return memo.fait[age].indexOf(r.id) >= 0; }
  function ouvert() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer

  function accueil() {
    toutArreter();
    [4, 7].forEach(function (a) { $('#age' + a + ' .ou').textContent = memo.fait[a].length + ' / ' + carnet(a).length; });
    montrer('accueil');
  }
  function choisirAge(a) {
    age = a; document.body.dataset.age = a;
    vitrine();
  }

  function vitrine(nouveau, page) {
    toutArreter(); reprendre();
    var prochain = -1;
    recettes.forEach(function (r, i) { if (!estFait(r) && (prochain < 0 || prochain < avance && i >= avance)) prochain = i; });
    auFond = recettes.length > 10 && (page != null ? page : nouveau ? jeu.i >= 10 : prochain >= 10);
    var saut = auFond ? 10 : 0;
    $('#versVrai .dessin').innerHTML = D.svg(D.gateaux.quatrequarts, '0 0 200 170');
    $('#autrePage').hidden = recettes.length <= 10; $('#autrePage').textContent = auFond ? 'Premières recettes' : 'Grandes recettes';
    $('#etageres').innerHTML = [0, 1].map(function (t) {
      return '<div class="etagere">' + recettes.slice(saut + t * 5, saut + t * 5 + 5).map(function (r, j) {
        var i = saut + t * 5 + j, fait = estFait(r), etat = fait ? 'fait' : i === prochain ? 'prochain' : ouvert(i) ? 'libre' : 'ferme';
        return '<button type="button" class="case ' + etat + (nouveau === r.id ? ' nouveau' : '') + '" data-i="' + i + '"' + (etat === 'ferme' ? ' disabled' : '') +
          ' aria-label="' + (i + 1) + '. ' + r.nom + (fait ? ' (réussi)' : etat === 'ferme' ? ' (pas encore ouvert)' : '') + '">' +
          '<span class="napperon"></span>' + D.svg(D.gateaux[r.dessin], '0 0 200 170', 'gateau') +
          '<span class="num">' + (i + 1) + '</span>' + (fait ? '<span class="etoile"></span>' : '') + '</button>';
      }).join('') + '<i class="planche"></i></div>';
    }).join('');
    $('#compte').textContent = memo.fait[age].length + ' / ' + recettes.length;
    $('#vitrine .chef').innerHTML = D.souris(memo.fait[age].length === recettes.length ? 'joie' : '');
    montrer('vitrine');
    var n = memo.fait[age].length;
    ditVitrine = n === recettes.length ? 'Toute la vitrine est pleine\u00a0! Touche un gâteau pour le refaire.' : n ? 'Touche le gâteau entouré de rose pour faire la recette suivante.' : 'Bienvenue dans ma pâtisserie\u00a0! Touche ' + (avance ? 'le gâteau entouré de rose.' : 'le premier gâteau, celui qui est entouré de rose.');
    dire(ditVitrine, 150);
  }

  /* ───────── une recette ───────── */
  var jeu = { i: 0, k: 0, r: null, e: null, s: null, essais: 0, vue: null, bloque: false, encore: false, cloche: false, dit: '' };
  var serie = 0, rappel = 0;
  var fiche = $('#fiche'), at = $('#atelier');

  function lancer(i) {
    toutArreter(); audio();
    jeu.i = i; jeu.r = P.recette(recettes[i], cran()); jeu.k = 0; jeu.cloche = false;
    montrer('jeu'); etape();
  }
  function humeur(h) { var c = $('.chef', fiche); if (c) c.innerHTML = D.souris(h); }

  // etape() : l'étape jeu.k, avec des nombres tirés au sort parmi ses variantes (on ne rejoue pas deux fois la même partie).
  // etape(e2) : la même étape une seconde fois, avec d'autres nombres (après une réponse trouvée avec l'aide).
  function etape(e2) {
    var r = jeu.r, e = e2 || P.varier(r.etapes[jeu.k]);
    jeu.e = e; jeu.s = P.depart(e); jeu.essais = 0; jeu.bloque = false; jeu.encore = !!e2;
    P.encours = { e: e, s: jeu.s };                    // pour outils/jouer.js : l'étape telle qu'elle est posée
    $('#ou').innerHTML = '<b>' + r.nom + '</b><span class="pts">' + r.etapes.map(function (x, j) { return '<i class="' + (j < jeu.k ? 'ok' : j === jeu.k ? 'ici' : '') + '"></i>'; }).join('') + '</span>';
    at.className = 'at-' + e.type; at.innerHTML = ''; at.dataset.serie = ++serie; document.body.dataset.type = e.type;
    fiche.innerHTML = '<div class="chef">' + D.souris('') + '</div><div class="carton"><p class="consigne">' + P.consigne(e) + '</p><div class="picto"></div><p class="aide" role="status" hidden></p></div>';
    jeu.vue = Vues[e.type](e, jeu.s, at, $('.picto', fiche));
    $('#pret').hidden = !jeu.vue.cloche;
    pop(at);
    // la cloche : on la présente une fois par recette aux petits, et aux grands tant qu'ils n'ont rien réussi
    var sonne = jeu.vue.cloche && !jeu.cloche && (age === 4 || !memo.fait[7].length);
    if (sonne) jeu.cloche = true;
    jeu.dit = (e2 ? 'Encore une fois, sans aide\u00a0! ' : '') +
      (jeu.k === 0 && !e2 && age === 4 ? r.nom + '. ' : '') +
      (e.base != null && !e.k && jeu.k === 0 ? 'La recette est pour ' + r.pour + ' personnes. Aujourd’hui, on la fait pour ' + r.pour * r.fois + '. ' : '') +
      P.consigne(e) + (sonne ? ' Quand tu as fini, sonne la cloche\u00a0!' : '');
    dire((jeu.k > 0 && !e2 && age === 4 ? 'Bravo\u00a0! ' : '') + jeu.dit);
  }
  // si l'enfant a commencé puis ne fait plus rien, la cloche se rappelle à lui (un sursaut, sans dire si c'est juste)
  function rappeler() {
    clearTimeout(rappel);
    if (document.body.dataset.ecran !== 'jeu' || !jeu.vue || !jeu.vue.cloche) return;
    rappel = setTimeout(function () {
      if (!jeu.bloque && document.body.dataset.ecran === 'jeu' && JSON.stringify(jeu.s) !== JSON.stringify(P.depart(jeu.e))) pop($('#pret'));
    }, 6000);
  }

  var sourde = 0;                       // après une erreur, la cloche n'entend plus rien un court instant : la marteler ne sert à rien
  function valider() {
    if (jeu.bloque || Date.now() < sourde) return;
    audio();
    var j = P.juge(jeu.e, jeu.s);
    if (j.ok) reussi(); else rate(j.indice);
  }
  function rate(indice) {
    jeu.essais++;
    var niveau = Math.min(jeu.essais, 2), txt = P.aide(jeu.e, indice, niveau, jeu.s), a = $('.aide', fiche);
    sons.oups(); humeur('pense');
    a.innerHTML = txt; a.hidden = false; pop(a);
    dire(txt, 420);
    if (jeu.vue.aide) jeu.vue.aide(indice, niveau);
    // là où l'on répond d'un seul doigt, une courte pause : taper partout très vite ne mène à rien
    if (!jeu.vue.cloche) { jeu.bloque = true; plusTard(function () { jeu.bloque = false; }, 700); } else sourde = Date.now() + (CALME.matches ? 400 : 700);
  }
  function reussi() {
    if (jeu.bloque) return;
    if (joueur()) JR.resultat(!jeu.essais);
    jeu.bloque = true; if (jeu.e.type !== 'suite') taire();
    sons.oui(); humeur('joie'); at.classList.add('gagne');
    var a = $('.aide', fiche); if (a) a.hidden = true;
    eclats($('#pret').hidden ? at : $('#pret'));
    plusTard(function () {
      if (++jeu.k < jeu.r.etapes.length) etape(); else fete();
    }, 1500);
  }
  // quelques étoiles qui jaillissent d'un élément
  function eclats(elt) {
    if (CALME.matches) return;
    var b = elt.getBoundingClientRect(), x = b.left + b.width / 2, y = b.top + b.height / 2;
    for (var i = 0; i < 12; i++) {
      var s = document.createElement('i'), a = i / 12 * 6.283, d = 60 + Math.random() * 70;
      s.className = 'eclat'; s.style.cssText = 'left:' + x + 'px;top:' + y + 'px;--dx:' + r1(Math.cos(a) * d) + 'px;--dy:' + r1(Math.sin(a) * d) + 'px;background:' + ['#f5c542', '#ef6f8a', '#8fd0c0', '#fff'][i % 4];
      document.body.appendChild(s);
      setTimeout(function (n) { n.remove(); }, 800, s);
    }
  }

  /* ───────── glisser ou toucher ───────── */
  var finGlisse = 0;
  at.addEventListener('pointerdown', function (ev) {
    var p = ev.target.closest('[data-prise]');
    if (!p || jeu.bloque || (ev.pointerType === 'mouse' && ev.button)) return;
    audio();
    var x0 = ev.clientX, y0 = ev.clientY, f = null, id = ev.pointerId, vue = jeu.vue, cote = 0;
    function bouge(m) {
      if (m.pointerId !== id) return;
      if (!f && Math.hypot(m.clientX - x0, m.clientY - y0) > 10) {
        f = document.createElement('div'); f.className = 'fantome'; f.innerHTML = vue.fantome(p);
        var b = p.getBoundingClientRect(); cote = Math.max(48, Math.min(b.width, b.height, 130));
        f.style.width = f.style.height = cote + 'px';
        document.body.appendChild(f); p.classList.add('pris');
      }
      if (f) f.style.transform = 'translate(' + r1(m.clientX - cote / 2) + 'px,' + r1(m.clientY - cote * 0.6) + 'px)';
    }
    function fin(u) {
      if (u.pointerId !== id) return;
      window.removeEventListener('pointermove', bouge); window.removeEventListener('pointerup', fin); window.removeEventListener('pointercancel', fin);
      if (!f) return;
      f.remove(); p.classList.remove('pris'); finGlisse = Date.now();
      if (u.type === 'pointercancel' || vue !== jeu.vue || jeu.bloque) return;      // l'étape a changé pendant le geste : on ne lâche rien
      var t = document.elementFromPoint(u.clientX, u.clientY), c = t && t.closest('[data-cible]');
      vue.lacher(p, c ? c.dataset.cible : null);
    }
    window.addEventListener('pointermove', bouge, { passive: true }); window.addEventListener('pointerup', fin); window.addEventListener('pointercancel', fin);
  });
  at.addEventListener('pointerup', rappeler, { passive: true });
  at.addEventListener('click', function (ev) {
    if (jeu.bloque || Date.now() - finGlisse < 120) return;
    audio();
    var p = ev.target.closest('[data-prise]'), c = ev.target.closest('[data-cible]'), b = ev.target.closest('[data-geste]');
    if (p && jeu.vue.touche) jeu.vue.touche(p);
    else if (b && jeu.vue.geste) jeu.vue.geste(b.dataset.geste, b);
    else if (c && jeu.vue.toucheCible) jeu.vue.toucheCible(c.dataset.cible, c);
  });
  // un bouton qu'on peut tenir appuyé : il répète son geste
  function tenir(b, f) {
    var t = null;
    function stop() { clearInterval(t); t = null; b.classList.remove('tenu'); }
    b.addEventListener('pointerdown', function (ev) {
      if (jeu.bloque || (ev.pointerType === 'mouse' && ev.button)) return;
      // le bouton garde le doigt pour lui : s'il bouge un peu sous le doigt (il s'enfonce, l'atelier sursaute), le geste continue
      try { b.setPointerCapture(ev.pointerId); } catch (e) { /* tant pis */ }
      audio(); f(); b.classList.add('tenu'); clearInterval(t); t = setInterval(function () { if (jeu.bloque || !b.isConnected) stop(); else f(); }, 300);
    });
    b.addEventListener('pointermove', function (ev) {        // … mais le doigt qui s'en va vraiment arrête tout
      if (t === null) return;
      var r = b.getBoundingClientRect(), m = 14;
      if (ev.clientX < r.left - m || ev.clientX > r.right + m || ev.clientY < r.top - m || ev.clientY > r.bottom + m) stop();
    }, { passive: true });
    ['pointerup', 'pointercancel', 'lostpointercapture'].forEach(function (n) { b.addEventListener(n, stop); });
    b.addEventListener('click', function (ev) { if (!ev.detail && !jeu.bloque) { audio(); f(); } });   // clavier
    b.addEventListener('contextmenu', function (ev) { ev.preventDefault(); });
  }

  /* ───────── les ateliers : un par type d'étape ───────── */
  var Vues = {};

  /* suivre la recette en images */
  function bol(f, fini) {
    var rx = 30 + 78 * f, ry = 6 + 15 * f;
    return '<svg viewBox="0 0 300 210" class="bol' + (fini ? ' tourne' : '') + '" aria-hidden="true"><ellipse cx="150" cy="196" rx="104" ry="11" fill="#5a3327" opacity=".14"/>' +
      '<path d="M22 70c0 76 50 126 128 126s128-50 128-126z" fill="#8fd0c0"/><path d="M278 70c0 76-50 126-128 126 60-18 92-62 92-126z" fill="#74bdab"/>' +
      '<g fill="#fff" opacity=".85"><circle cx="70" cy="110" r="8"/><circle cx="112" cy="150" r="8"/><circle cx="150" cy="108" r="8"/><circle cx="196" cy="150" r="8"/><circle cx="232" cy="108" r="8"/></g>' +
      '<ellipse cx="150" cy="70" rx="128" ry="28" fill="#e7f6f1"/><ellipse cx="150" cy="72" rx="116" ry="23" fill="#bfe6da"/>' +
      '<ellipse class="pate" cx="150" cy="76" rx="' + r1(rx) + '" ry="' + r1(ry) + '" fill="' + (f > 0.99 ? '#f7d98f' : '#fff3d6') + '"/>' +
      (f > 0 ? '<path d="M' + r1(150 - rx * 0.5) + ' 74q' + r1(rx * 0.5) + ' -8 ' + r1(rx) + ' 0" stroke="#fff" stroke-width="4" stroke-linecap="round" fill="none" opacity=".7"/>' : '') +
      '<g class="fouet"><path d="M214 8l-34 58" stroke="#b58a5a" stroke-width="10" stroke-linecap="round"/><path d="M182 62c-16 4-30 12-28 22 12 2 26-6 32-18m-2-2c-6 10-8 20-2 24 8-4 10-16 6-24" stroke="#c9ccd6" stroke-width="4" fill="none" stroke-linecap="round"/></g></svg>';
  }
  Vues.suite = function (e, s, at, picto) {
    at.innerHTML = '<div class="etal n' + e.etal.length + '">' + e.etal.map(function (g) { return '<button type="button" class="ing" data-geste="' + g + '" aria-label="' + P.LE[g] + '">' + ic(g) + '</button>'; }).join('') + '</div>' +
      '<div class="bolzone">' + bol(0) + '</div>';
    function maj(fini) {
      picto.innerHTML = '<ol class="suite">' + e.ordre.map(function (g, i) { return '<li class="' + (i < s.fait ? 'ok' : i === s.fait ? 'ici' : '') + '">' + ic(g) + '</li>'; }).join('') + '</ol>';
      $('.bolzone', at).innerHTML = bol(s.fait / e.ordre.length, fini);
    }
    maj();
    return {
      geste: function (g, b) {
        if (g !== e.ordre[s.fait]) { secoue(b); rate('suite'); return; }
        s.fait++; jeu.essais = 0; sons.pose(); $$('.ing', at).forEach(function (x) { x.classList.remove('indice'); });
        var fini = P.juge(e, s).ok; if (fini) jeu.bloque = true;
        dire(P.LE[g], fini ? 0 : 600);              // après le petit bruit de la chute
        voler(b, $('.bolzone', at), ic(g), function () {
          sons.plop(); maj(fini); pop($('.bol', at));
          if (fini) { jeu.bloque = false; reussi(); }
        });
      },
      aide: function (indice, niveau) {
        pop($('.suite .ici', picto));
        if (niveau > 1) $$('.ing', at).forEach(function (x) { x.classList.toggle('indice', x.dataset.geste === e.ordre[s.fait]); });
      }
    };
  };

  /* empiler : pareil, plus haut, plus petit */
  function signe(rel) {
    var h = rel === 'egal' ? 44 : rel === 'plus' ? 66 : 22;
    return '<svg viewBox="0 0 120 90" class="signe" aria-hidden="true"><rect x="14" y="36" width="30" height="44" rx="6" fill="#cfc8d8"/><rect x="76" y="' + (80 - h) + '" width="30" height="' + h + '" rx="6" fill="#ef6f8a"/>' +
      '<path d="M8 82h104" stroke="#5a3327" stroke-width="4" stroke-linecap="round"/><path d="M8 36h' + (rel === 'egal' ? 104 : 44) + '" stroke="#5a3327" stroke-width="3" stroke-dasharray="2 7" stroke-linecap="round"/>' +
      (rel === 'egal' ? '<path d="M52 54h16m-16 9h16" stroke="#5a3327" stroke-width="5" stroke-linecap="round"/>'
        : rel === 'plus' ? '<path d="M91 64V30m-9 10l9-10 9 10" stroke="#fff" stroke-width="5" stroke-linecap="round" stroke-linejoin="round" fill="none"/>'
          : '<path d="M91 24v24m-9-10l9 10 9-10" stroke="#5a3327" stroke-width="5" stroke-linecap="round" stroke-linejoin="round" fill="none"/>') + '</svg>';
  }
  Vues.pile = function (e, s, at, picto) {
    var c = D.svg(D.couche(e.quoi), '0 0 120 34', 'couche');
    picto.innerHTML = signe(e.rel);
    at.innerHTML = '<div class="piles" style="--max:' + e.max + ';--m:' + e.modele + '">' +
      '<div class="colonne modele"><div class="tas">' + fois(e.modele, function () { return c; }) + '</div><i class="socle"></i><div class="qui">' + D.souris('') + '</div></div>' +
      '<div class="colonne moi" data-geste="plus"><div class="tas"></div><i class="socle"></i><div class="qui main"></div></div><i class="trait"></i></div>' +
      '<div class="cmd"><button type="button" class="rond moins" data-geste="moins" aria-label="Enlever">−</button><button type="button" class="rond plus" data-geste="plus" aria-label="Ajouter">+</button></div>';
    function maj() { $('.moi .tas', at).innerHTML = fois(s.v, function () { return c; }); $('.piles', at).classList.toggle('depasse', s.v > e.modele); $('.piles', at).classList.toggle('pareil', s.v === e.modele); }
    maj();
    return {
      cloche: true,
      geste: function (g) {
        if (g === 'plus' && s.v < e.max) { s.v++; sons.pose(); maj(); pop($('.moi .tas .couche:last-child', at)); }
        else if (g === 'moins' && s.v > 0) { s.v--; sons.reprend(); maj(); }
        else secoue($('.moi', at));
      },
      aide: function () { $('.piles', at).classList.add('montre'); pop($('.trait', at)); }
    };
  };

  /* comparer deux bocaux */
  function bocal(quoi, n) {
    var inner = D.petit[quoi];
    return '<svg viewBox="0 0 160 200" aria-hidden="true"><ellipse cx="80" cy="190" rx="60" ry="8" fill="#5a3327" opacity=".13"/>' +
      '<path d="M26 44c-8 8-10 16-10 28v96a20 20 0 0 0 20 20h88a20 20 0 0 0 20-20V72c0-12-2-20-10-28z" fill="#e6f5f8" opacity=".9"/>' +
      fois(n, function (i) { var col = i % 3, rang = Math.floor(i / 3); return '<svg x="' + (22 + col * 39 + (rang % 2) * 2) + '" y="' + (142 - rang * 36) + '" width="40" height="40" viewBox="0 0 100 100" class="grain">' + inner + '</svg>'; }) +
      '<path d="M26 44c-8 8-10 16-10 28v96a20 20 0 0 0 20 20h88a20 20 0 0 0 20-20V72c0-12-2-20-10-28z" fill="none" stroke="#a9d6e0" stroke-width="5"/>' +
      '<path d="M30 72v86" stroke="#fff" stroke-width="7" stroke-linecap="round" opacity=".8"/><rect x="22" y="14" width="116" height="32" rx="10" fill="#ef6f8a"/><rect x="22" y="14" width="116" height="12" rx="6" fill="#f79bb0"/></svg>';
  }
  function tas(quoi, n, cls) {
    return '<span class="tasp ' + cls + '">' + fois(n, function () { return ic(quoi); }) + '</span>';
  }
  Vues.bocal = function (e, s, at, picto) {
    var bon = (e.a > e.b) === (e.veut === 'plus') ? 'a' : 'b';
    picto.innerHTML = '<div class="veut ' + e.veut + '">' + tas(e.quoi, 2, 'peu') + tas(e.quoi, 6, 'beaucoup') + '</div>';
    at.innerHTML = '<div class="bocaux">' + ['a', 'b'].map(function (c) {
      return '<button type="button" class="bocal" data-geste="' + c + '" aria-label="Le bocal de ' + (c === 'a' ? 'gauche' : 'droite') + '">' + bocal(e.quoi, e[c]) + '</button>';
    }).join('') + '</div><div class="rangs" hidden></div>';
    var aide = false;
    return {
      geste: function (c, b) {
        s.choix = c;
        if (c !== bon) { secoue(b); s.choix = null; aide = true; rate('compare'); return; }
        jeu.bloque = true; sons.pose();
        b.classList.add('choisi');
        voler(b, $('.chef', fiche), bocal(e.quoi, e[c]), function () {
          jeu.bloque = false;
          if (!aide || jeu.encore) { reussi(); return; }
          // trouvé, mais après s'être trompé (une chance sur deux en tapant au hasard) : on recommence une fois, avec d'autres bocaux
          jeu.bloque = true; sons.ding(); humeur('joie');
          plusTard(function () { etape(P.varier(jeu.r.etapes[jeu.k], Math.random, e)); }, 1100);
        });
      },
      aide: function () {
        var m = Math.min(e.a, e.b), r = $('.rangs', at);
        r.innerHTML = ['a', 'b'].map(function (c) {
          return '<div class="rang">' + fois(e[c], function (i) { return '<span class="' + (i >= m ? 'enplus' : '') + '" style="--i:' + i + '">' + ic(e.quoi) + '</span>'; }) + '</div>';
        }).join('');
        r.hidden = false; at.classList.add('compare');
      }
    };
  };

  /* partager entre amis */
  function ami(a, i, dedans) {
    return '<div class="ami" data-cible="' + i + '"><div class="tete">' + D.svg(D.amis[a]) + '</div><div class="assiette">' + (dedans || '') + '</div><b class="nb" hidden></b></div>';
  }
  Vues.partage = function (e, s, at, picto) {
    picto.innerHTML = pictoPareil(e.quoi);
    at.innerHTML = '<div class="amis n' + e.amis.length + '">' + e.amis.map(function (a, i) { return ami(a, i, '<div class="parts"></div>'); }).join('') + '</div>' +
      '<div class="plateau" data-cible="plateau"><div class="parts"></div></div>';
    var montreNb = false;
    function piece(de) { return '<button type="button" class="piece" data-prise="' + de + '" aria-label="' + P.DES[e.quoi] + '">' + ic(e.quoi) + '</button>'; }
    function maj() {
      $('.plateau .parts', at).innerHTML = fois(s.reste, function () { return piece('plateau'); });
      var m = Math.min.apply(null, s.a);
      $$('.ami', at).forEach(function (el, i) {
        $('.parts', el).innerHTML = fois(s.a[i], function () { return piece(i); });
        var nb = $('.nb', el); nb.hidden = !montreNb; nb.textContent = s.a[i];
        el.classList.toggle('trop', montreNb && s.a[i] > m);
      });
      $('.plateau', at).classList.toggle('vide', s.reste === 0);
    }
    function deplacer(de, vers) {
      if (de === vers || vers == null) return false;
      if (de === 'plateau') { if (s.reste < 1) return false; s.reste--; } else { if (s.a[de] < 1) return false; s.a[de]--; }
      if (vers === 'plateau') s.reste++; else s.a[vers]++;
      (vers === 'plateau' ? sons.reprend : sons.pose)(); maj();
      pop(vers === 'plateau' ? null : $$('.ami', at)[vers].querySelector('.piece:last-child'));
      return true;
    }
    maj();
    return {
      cloche: true,
      fantome: function () { return ic(e.quoi); },
      lacher: function (p, cible) { if (cible != null) deplacer(p.dataset.prise, cible === 'plateau' ? 'plateau' : +cible); },
      touche: function (p) {
        if (p.dataset.prise === 'plateau') { $$('.ami', at).forEach(pop); dire('Touche un ami pour lui en donner.'); } else deplacer(+p.dataset.prise, 'plateau');
      },
      toucheCible: function (c) { if (c !== 'plateau' && !deplacer('plateau', +c)) secoue($('.plateau', at)); },
      aide: function (indice, niveau) {
        if (indice === 'reste') { pop($('.plateau', at)); return; }
        montreNb = true; maj();
      }
    };
  };
  function pictoPareil(quoi, couteau) {
    var a = '<span class="pa">' + D.svg(D.amis.lapin) + '<i>' + ic(quoi) + ic(quoi) + '</i></span>', b = '<span class="pa">' + D.svg(D.amis.ours) + '<i>' + ic(quoi) + ic(quoi) + '</i></span>';
    return '<div class="pareil">' + a + '<b>=</b>' + b + '</div>';
  }

  /* couper en parts égales, puis donner */
  function chemin(forme, n, i, R) {
    if (D.formes[forme].barre) { var w = (R ? 192 : 200) / n, h = R || 70; return 'M' + r1((R ? -96 : -100) + i * w) + ' ' + (-h) + 'h' + r1(w) + 'v' + 2 * h + 'h' + r1(-w) + 'z'; }
    R = R || 120;
    if (n === 1) return 'M-110 -110h220v220h-220z';
    var a0 = (i / n) * 6.28319 - 1.5708, a1 = ((i + 1) / n) * 6.28319 - 1.5708;
    return 'M0 0L' + r1(Math.cos(a0) * R) + ' ' + r1(Math.sin(a0) * R) + 'A' + R + ' ' + R + ' 0 0 1 ' + r1(Math.cos(a1) * R) + ' ' + r1(Math.sin(a1) * R) + 'Z';
  }
  function ecart(forme, n, i, d) {
    if (n === 1) return [0, 0];
    if (D.formes[forme].barre) return [r1((i - (n - 1) / 2) * d * 0.9), 0];
    var a = ((i + 0.5) / n) * 6.28319 - 1.5708; return [r1(Math.cos(a) * d), r1(Math.sin(a) * d)];
  }
  var nGateau = 0;
  // dessine le gâteau : montre(i) → 'oui' (la part est là), 'ombre' (elle est partie), '' (rien)
  function gateau(forme, n, montre, d, attr, doigt) {
    var F = D.formes[forme], id = 'g' + (++nGateau) + '_', vb = F.barre ? '-112 -74 224 148' : '-112 -112 224 224', s = '';
    s += '<defs><g id="' + id + 'e">' + F.entier + '</g>' + fois(n, function (i) { return '<clipPath id="' + id + i + '"><path d="' + chemin(forme, n, i) + '"/></clipPath>'; }) + '</defs>';
    s += fois(n, function (i) {
      var m = montre(i), t = ecart(forme, n, i, d);
      if (!m) return '';
      var c = doigt ? ecart(forme, n, i, F.barre ? 200 / 0.9 / n : 58) : null;      // le milieu de la part
      return '<g class="part ' + m + '" style="transform:translate(' + t[0] + 'px,' + t[1] + 'px)"' + (m === 'oui' && attr ? attr(i) : '') + '><g clip-path="url(#' + id + i + ')"><use href="#' + id + 'e"/></g>' +
        (c ? '<circle cx="' + c[0] + '" cy="' + c[1] + '" r="' + r1(doigt) + '" fill="transparent"/>' : '') + '</g>';
    });
    return '<svg viewBox="' + vb + '" class="gateau ' + (F.barre ? 'g-barre' : 'g-rond') + '" aria-hidden="true">' + s + '<g class="guide"></g></svg>';
  }
  function traitsGuide(forme, n) {
    if (D.formes[forme].barre) return fois(n - 1, function (i) { var x = r1(-100 + (i + 1) * 200 / n); return '<path d="M' + x + ' -66v132"/>'; });
    return fois(n, function (i) { var a = (i / n) * 6.28319 - 1.5708; return '<path d="M0 0L' + r1(Math.cos(a) * 104) + ' ' + r1(Math.sin(a) * 104) + '"/>'; });
  }
  Vues.couper = function (e, s, at, picto) {
    var tous = !!e.pourTous, noms = tous ? e.amis : ['souris'], ou = [], guide = 0, teinte = false;
    if (!tous) at.classList.add('seul');
    function refaire(n) { s.parts = n; ou = []; for (var i = 0; i < n; i++) ou.push(-1); s.a = s.a.map(function () { return 0; }); }
    refaire(s.parts);
    picto.innerHTML = tous ? pictoPareil('biscuit') : e.somme || e.reste ? '<div class="fraction somme">' + (e.reste ? [[1, 1], e.reste] : e.somme).map(function (f) { return f[1] === 1 ? '<span class="signes">1</span>' : '<span class="frac"><b>' + f[0] + '</b><i>' + f[1] + '</i></span>'; }).join('<span class="signes">' + (e.reste ? '−' : '+') + '</span>') + '</div>'
      : '<div class="fraction"><span class="frac"><b>' + e.num + '</b><i>' + e.den + '</i></span><span class="mots">' + P.nomFraction(e) + '</span></div>';
    at.innerHTML = '<div class="coupe"><div class="surplanche" data-cible="gateau"></div>' +
      (e.fixe ? '' : '<div class="outils"><button type="button" class="rond couteau" data-geste="plus" aria-label="Couper en plus de parts"><svg viewBox="0 0 100 100" aria-hidden="true"><path d="M14 80L70 24c8-8 18-8 20 0L40 74z" fill="#e6eaf0"/><path d="M70 24c8-8 18-8 20 0L62 52z" fill="#c9ccd6"/><path d="M14 80l14-14 12 12-12 10c-6 4-14 0-14-8z" fill="#b5435a"/></svg><b>+</b></button>' +
        '<button type="button" class="rond colle" data-geste="moins" aria-label="Moins de parts">−</button><span class="nparts"></span></div>') + '</div>' +
      '<div class="amis n' + noms.length + '">' + noms.map(function (a, i) {
        return tous ? ami(a, i) : '<div class="ami moi" data-cible="0"><div class="tete">' + D.souris('') + '</div><div class="assiette"></div></div>';
      }).join('') + '</div>';
    function maj() {
      var F = e.forme;
      $('.surplanche', at).innerHTML = gateau(F, s.parts, function (i) { return ou[i] < 0 ? 'oui' : 'ombre'; }, s.parts > 1 ? 5 : 0, function (i) { return ' data-prise="' + i + '"'; });
      $$('.ami', at).forEach(function (el, j) {
        var as = $('.assiette', el);       // dans l'assiette, chaque part a autour d'elle de quoi poser le doigt (48 px)
        as.innerHTML = gateau(F, s.parts, function (i) { return ou[i] === j ? 'oui' : ''; }, 0, function (i) { return ' data-prise="' + i + '"'; }, 24 * 224 / Math.max(40, as.clientWidth * 0.86));
        el.classList.toggle('servi', s.a[j] > 0);
      });
      var n = $('.nparts', at); if (n) n.innerHTML = '<b>' + s.parts + '</b> part' + (s.parts > 1 ? 's' : '');
      if (guide) $('.surplanche .guide', at).innerHTML = traitsGuide(F, guide);
      if (teinte) $('.surplanche .guide', at).innerHTML = fois(e.den, function (g) { return '<path class="zone z' + g % 4 + '" d="' + chemin(F, e.den, g, D.formes[F].barre ? 58 : 97) + '"/>'; });
    }
    function donner(i, j) {
      if (ou[i] === j) return;
      if (ou[i] >= 0) s.a[ou[i]]--;
      ou[i] = j; if (j >= 0) s.a[j]++;
      (j < 0 ? sons.reprend : sons.pose)(); maj();
      if (j >= 0) pop($$('.ami', at)[j].querySelector('.assiette'));
    }
    maj();
    return {
      cloche: true,
      fantome: function (p) { var i = +p.dataset.prise; return gateau(e.forme, s.parts, function (k) { return k === i ? 'oui' : ''; }, 0); },
      lacher: function (p, cible) { if (cible != null) donner(+p.dataset.prise, cible === 'gateau' ? -1 : +cible); },
      touche: function (p) {
        var i = +p.dataset.prise;
        if (ou[i] >= 0) donner(i, -1); else if (!tous) donner(i, 0); else { $$('.ami', at).forEach(pop); dire('Touche un ami pour lui donner une part.'); }
      },
      toucheCible: function (c) {
        if (c === 'gateau') return;
        var i = ou.indexOf(-1); if (i < 0) secoue($('.surplanche', at)); else donner(i, +c);
      },
      geste: function (g) {
        var n = s.parts + (g === 'plus' ? 1 : -1);
        if (n < 1 || n > e.partsMax) { secoue($('.surplanche', at)); return; }
        teinte = false; refaire(n); sons.coupe(); maj(); pop($('.surplanche .gateau', at));
      },
      aide: function (indice, niveau) {
        if (indice === 'parts' && niveau > 1) { guide = tous ? noms.length : e.den; maj(); }
        else if (!tous && niveau > 1 && indice !== 'parts') { teinte = true; maj(); }
        else if (indice === 'peu-de-parts' || indice === 'parts') pop($('.couteau', at));
        else if (indice === 'reste') pop($('.surplanche', at));
        else $$('.ami', at).forEach(pop);
      }
    };
  };

  /* la fiche des quantités (7 ans) */
  function pictoQuantite(e) {
    var u = e.type === 'verser' ? ' mL' : e.type === 'peser' ? ' g' : '', r = jeu.r;
    if (e.base == null) return '<div class="quantite">' + ic(e.quoi) + '<b>' + e.cible + u + '</b></div>';
    if (e.k) return '<div class="calcul"><div class="ligne">' + (e.k === 'pers' ? '<span class="pour">pour ' + e.pour + '</span>' : '') + ic(e.quoi) + '<b>' + P.fiche(e).replace(/[ \u00a0](d[eu’].*|œufs?)$/, '') + '</b></div>' +
      '<div class="op">' + (e.k === 'pers' ? '↓' : e.k === 'frac' ? '× ' + e.num + '/' + e.den : e.k === 'unite' ? '=' : (e.p < 0 ? '− ' : '+ ') + Math.abs(e.p) + '\u00a0%') + '</div>' +
      '<div class="ligne but">' + (e.k === 'pers' ? '<span class="pour">pour ' + e.nous + '</span>' : '') + ic(e.quoi) + '<b class="trou">?' + u + '</b></div><div class="schema" hidden></div></div>';
    return '<div class="calcul"><div class="ligne"><span class="pour">pour ' + r.pour + '</span>' + ic(e.quoi) + '<b>' + e.base + u + '</b></div>' +
      '<div class="op">' + (e.fois === 2 ? '× 2' : '÷ 2') + '</div>' +
      '<div class="ligne but"><span class="pour">pour ' + r.pour * e.fois + '</span>' + ic(e.quoi) + '<b class="trou">?</b></div><div class="schema" hidden></div></div>';
  }
  function schema(e, niveau, picto) {       // l'aide du double et de la moitié : des barres qu'on voit
    var z = $('.schema', picto); if (!z) return;
    var c = P.cible(e), u = e.type === 'verser' ? ' mL' : e.type === 'peser' ? ' g' : '';
    if (e.k) { if (niveau > 1) { var g = $('.trou', picto); g.textContent = c + u; g.classList.add('dit'); } return; }
    z.innerHTML = e.fois === 2
      ? '<span class="bande">' + e.base + '</span><span class="et">+</span><span class="bande">' + e.base + '</span>'
      : '<span class="bande large">' + e.base + '<i></i></span>';
    z.hidden = false;
    if (niveau > 1) { var t = $('.trou', picto); t.textContent = c + u; t.classList.add('dit'); }
  }

  /* verser dans le verre doseur */
  var LIQ = { lait: ['#ffffff', '#e3edf5'], huile: ['#ecdc5a', '#d6c33a'], creme: ['#fff6df', '#f0e2c0'], eau: ['#9fd8f0', '#74c0e4'], miel: ['#f7b53c', '#e39a1c'] };
  Vues.verser = function (e, s, at, picto) {
    var H = 200, Y0 = 250, c = P.cible(e), col = LIQ[e.quoi], grad = '';
    function y(v) { return r1(Y0 - v / e.max * H); }
    for (var v = e.pas; v <= e.max; v += e.pas) {
      var gros = v % e.repere === 0;
      grad += '<path d="M' + (gros ? 96 : 118) + ' ' + y(v) + 'H148" stroke="#5a3327" stroke-width="' + (gros ? 3 : 2) + '" stroke-linecap="round" opacity="' + (gros ? 0.85 : 0.5) + '"/>' +
        (gros ? '<text x="90" y="' + (y(v) + 6) + '" text-anchor="end">' + v + '</text>' : '');
    }
    picto.innerHTML = pictoQuantite(e);
    at.innerHTML = '<div class="verse"><div class="source"><button type="button" class="rond grand verser" aria-label="Verser">' + ic(e.quoi, 'flacon') + '<b>+</b></button>' +
      '<button type="button" class="rond retirer" aria-label="Enlever un peu">−</button></div>' +
      '<div class="verre"><svg viewBox="0 0 240 280" aria-hidden="true"><defs><clipPath id="int"><path d="M36 38h124l-6 208a10 10 0 0 1-10 10H52a10 10 0 0 1-10-10z"/></clipPath></defs>' +
      '<ellipse cx="100" cy="266" rx="74" ry="8" fill="#5a3327" opacity=".13"/><path d="M160 70h30a22 22 0 0 1 22 22v64a22 22 0 0 1-22 22h-32" fill="none" stroke="#bfe0ea" stroke-width="14" stroke-linecap="round"/>' +
      '<path d="M30 30h136l-6 216a14 14 0 0 1-14 14H50a14 14 0 0 1-14-14z" fill="#eef9fc" opacity=".92"/>' +
      '<g clip-path="url(#int)"><g class="liquide"><rect x="30" y="' + (Y0 - H) + '" width="140" height="' + (H + 12) + '" fill="' + col[0] + '"/><rect x="118" y="' + (Y0 - H) + '" width="52" height="' + (H + 12) + '" fill="' + col[1] + '" opacity=".7"/>' +
      '<rect x="30" y="' + (Y0 - H) + '" width="140" height="5" fill="#fff" opacity=".7"/></g></g>' +
      '<rect class="filet" x="92" y="0" width="12" height="250" rx="6" fill="' + col[1] + '"/>' +
      '<g class="grad">' + grad + '<text x="150" y="26" text-anchor="end" class="unite">mL</text></g>' +
      '<g class="repere" hidden><path d="M100 ' + y(c) + 'H160" stroke="#ef6f8a" stroke-width="5" stroke-linecap="round" stroke-dasharray="1 9"/><path d="M22 ' + y(c) + 'l-16-10v20z" fill="#ef6f8a"/></g>' +
      '<path d="M30 30h136l-6 216a14 14 0 0 1-14 14H50a14 14 0 0 1-14-14z" fill="none" stroke="#a9d6e0" stroke-width="6" stroke-linejoin="round"/><path d="M30 30l-14-8" stroke="#a9d6e0" stroke-width="6" stroke-linecap="round"/>' +
      '<g class="lu"' + (e.affiche ? '' : ' hidden') + '><rect x="168" y="-16" width="70" height="32" rx="16" fill="#5a3327"/><path d="M170 0l-12 0" stroke="#5a3327" stroke-width="4"/><text x="203" y="7" text-anchor="middle"></text></g></svg></div></div>';
    var liq = $('.liquide', at), lu = $('.lu', at);
    function maj() {
      liq.style.transform = 'translateY(' + r1((1 - s.v / e.max) * H + (s.v ? 0 : 14)) + 'px)';
      lu.style.transform = 'translateY(' + y(s.v) + 'px)'; $('text', lu).textContent = s.v;
    }
    function coule(d) {
      if (s.v + d < 0 || s.v + d > e.max) { secoue($('.verre', at)); return; }
      s.v += d; maj();
      if (d > 0) { sons.verse(); var v = $('.verre', at); v.classList.add('coule'); clearTimeout(coule.t); coule.t = setTimeout(function () { v.classList.remove('coule'); }, 320); } else sons.reprend();
    }
    maj();
    tenir($('.verser', at), function () { coule(e.pas); });
    tenir($('.retirer', at), function () { coule(-e.pas); });
    return {
      cloche: true,
      aide: function (indice, niveau) {
        if (e.base != null) schema(e, niveau, picto);
        if (niveau > 1) { $('.repere', at).removeAttribute('hidden'); lu.removeAttribute('hidden'); }
        pop($(indice === 'trop' ? '.retirer' : '.verser', at));
      }
    };
  };

  /* peser sur la balance */
  var TAS = { farine: ['#ffffff', '#efe6d6'], sucre: ['#ffffff', '#f3e3ea'], chocolat: ['#7a452c', '#5c301d'], beurre: ['#ffe680', '#f4c93f'] };
  function cuillere(c) {
    var k = c >= 100 ? 1 : c >= 50 ? 0.78 : 0.56;
    return '<svg viewBox="0 0 100 100" aria-hidden="true"><g transform="translate(50 54) scale(' + k + ') translate(-50 -54)"><path d="M60 58l34 26" stroke="#b58a5a" stroke-width="10" stroke-linecap="round"/><ellipse cx="38" cy="50" rx="34" ry="24" fill="#c9ccd6"/><ellipse cx="38" cy="47" rx="29" ry="19" fill="#eef0f5"/><path class="charge" d="M12 46c4-18 14-28 26-28s22 10 26 28c-8 8-44 8-52 0z"/></g></svg>';
  }
  Vues.peser = function (e, s, at, picto) {
    var c = P.cible(e), col = TAS[e.quoi] || TAS.farine, cx = 150, cy = 214, R = 74, cad = '';
    function angle(v) { return -135 + v / e.max * 270; }
    function pt(v, r) { var a = (angle(v) - 90) * Math.PI / 180; return [r1(cx + Math.cos(a) * r), r1(cy + Math.sin(a) * r)]; }
    for (var v = 0; v <= e.max; v += 10) {
      var gros = v % 100 === 0, moyen = v % 50 === 0, a = pt(v, R - 4), b = pt(v, R - (gros ? 15 : moyen ? 12 : 8)), t = pt(v, R - 31);
      cad += '<path d="M' + a[0] + ' ' + a[1] + 'L' + b[0] + ' ' + b[1] + '" stroke="#5a3327" stroke-width="' + (gros ? 3 : moyen ? 2.2 : 1.2) + '" stroke-linecap="round" opacity="' + (gros || moyen ? 0.9 : 0.5) + '"/>' +
        (gros ? '<text x="' + t[0] + '" y="' + (t[1] + 5) + '" text-anchor="middle">' + v + '</text>' : '');
    }
    var m = pt(c, R + 6);
    picto.innerHTML = pictoQuantite(e);
    at.innerHTML = '<div class="pese"><div class="cuilleres">' + e.cuilleres.map(function (q) {
      return '<div class="cu"><button type="button" class="rond plus" data-q="' + q + '" aria-label="Ajouter ' + q + ' grammes" style="--c:' + col[0] + ';--c2:' + col[1] + '">' + cuillere(q) + '<b>+ ' + q + ' g</b></button>' +
        '<button type="button" class="rond mini moins" data-q="' + q + '" aria-label="Enlever ' + q + ' grammes">− ' + q + '</button></div>';
    }).join('') + '</div>' +
      '<div class="balance"><svg viewBox="0 0 300 320" aria-hidden="true"><ellipse cx="150" cy="308" rx="112" ry="9" fill="#5a3327" opacity=".13"/>' +
      '<g class="plateau-b"><path class="mont" d="M88 78c10-34 34-52 62-52s52 18 62 52z" fill="' + col[0] + '"/><path class="mont" d="M150 26c28 0 52 18 62 52h-30c-4-24-14-42-32-52z" fill="' + col[1] + '"/>' +
      '<path d="M52 70h196c0 34-30 52-98 52S52 104 52 70z" fill="#f7b6c6"/><path d="M248 70c0 34-30 52-98 52 46-6 70-22 72-52z" fill="#ef9bb4"/><rect x="46" y="62" width="208" height="14" rx="7" fill="#fbd0db"/><rect x="134" y="118" width="32" height="16" fill="#c9ccd6"/></g>' +
      '<path d="M54 150a22 22 0 0 1 22-22h148a22 22 0 0 1 22 22l14 134a18 18 0 0 1-18 20H58a18 18 0 0 1-18-20z" fill="#8fd0c0"/><path d="M246 150l14 134a18 18 0 0 1-18 20h-22c14-50 14-110 4-176h0a22 22 0 0 1 22 22z" fill="#74bdab"/>' +
      '<circle cx="' + cx + '" cy="' + cy + '" r="' + (R + 8) + '" fill="#5a3327" opacity=".18"/><circle cx="' + cx + '" cy="' + cy + '" r="' + (R + 4) + '" fill="#fff"/><circle cx="' + cx + '" cy="' + cy + '" r="' + R + '" fill="#fffaf0"/>' +
      '<g class="cadran">' + cad + '<text x="' + cx + '" y="' + (cy + 50) + '" text-anchor="middle" class="unite">g</text></g>' +
      '<path class="repere" hidden d="M' + m[0] + ' ' + m[1] + 'l-9 -15h18z" fill="#ef6f8a" transform="rotate(' + r1(angle(c)) + ' ' + m[0] + ' ' + m[1] + ') translate(0 4)"/>' +
      '<g class="aiguille"><path d="M' + cx + ' ' + (cy + 14) + 'L' + (cx - 4) + ' ' + cy + 'L' + cx + ' ' + (cy - R + 12) + 'L' + (cx + 4) + ' ' + cy + 'z" fill="#ef4b5d"/></g><circle cx="' + cx + '" cy="' + cy + '" r="8" fill="#5a3327"/>' +
      '<g class="lu"' + (e.affiche ? '' : ' hidden') + '><rect x="108" y="' + (cy + 54) + '" width="84" height="30" rx="8" fill="#3b2219"/><text x="150" y="' + (cy + 76) + '" text-anchor="middle"></text></g></svg></div></div>';
    var aig = $('.aiguille', at), lu = $('.lu', at);
    aig.style.transformOrigin = cx + 'px ' + cy + 'px';
    function maj() {
      aig.style.transform = 'rotate(' + r1(angle(s.v)) + 'deg)'; $('text', lu).textContent = s.v + ' g';
      var k = Math.min(1, s.v / e.max * 1.1);
      $$('.mont', at).forEach(function (p) { p.style.transform = 'scale(' + r1(0.45 + k * 0.6) + ',' + (s.v ? r1(0.25 + k * 0.85) : 0) + ')'; });
      $('.plateau-b', at).style.transform = 'translateY(' + r1(s.v / e.max * 6) + 'px)';
    }
    function poser(q) {
      if (s.v + q < 0 || s.v + q > e.max) { secoue($('.balance', at)); return; }
      s.v += q; (q > 0 ? sons.poudre : sons.reprend)(); maj();
    }
    maj();
    $$('.cu button', at).forEach(function (b) { var q = +b.dataset.q * (b.classList.contains('moins') ? -1 : 1); tenir(b, function () { poser(q); }); });
    return {
      cloche: true,
      aide: function (indice, niveau) {
        if (e.base != null) schema(e, niveau, picto);
        if (niveau > 1) { $('.repere', at).removeAttribute('hidden'); lu.removeAttribute('hidden'); }
        $$(indice === 'trop' ? '.cu .moins' : '.cu .plus', at).forEach(pop);
      }
    };
  };

  /* compter des œufs, des pommes */
  Vues.unites = function (e, s, at, picto) {
    picto.innerHTML = pictoQuantite(e);
    at.innerHTML = '<div class="unites u' + e.max + '"><div class="boite n' + e.max + '"></div><div class="saladier" data-geste="rien"><div class="dedans"></div><b class="nb" hidden></b></div></div>';
    var montre = false, nom = P.DES[e.quoi];
    function maj() {
      $('.boite', at).innerHTML = fois(e.max, function (i) {
        return i < e.max - s.v ? '<button type="button" class="un" data-geste="plus" aria-label="Prendre\u00a0: ' + nom + '">' + ic(e.quoi) + '</button>' : '<span class="un vide"></span>';
      });
      $('.dedans', at).innerHTML = fois(s.v, function () { return '<button type="button" class="un" data-geste="moins" aria-label="Remettre\u00a0: ' + nom + '">' + ic(e.quoi) + '</button>'; });
      var nb = $('.nb', at); nb.hidden = !montre; nb.textContent = s.v;
    }
    maj();
    return {
      cloche: true,
      geste: function (g, b) {
        if (g === 'plus') {
          s.v++; sons.pose();
          voler(b, $('.saladier', at), ic(e.quoi), function () { sons.plop(); }); maj(); pop($('.dedans .un:last-child', at));
        } else if (g === 'moins') { s.v--; sons.reprend(); maj(); }
      },
      aide: function (indice, niveau) {
        if (e.base != null) schema(e, niveau, picto);
        if (niveau > 1) { montre = true; maj(); }
        pop($(indice === 'trop' ? '.saladier' : '.boite', at));
      }
    };
  };

  /* ───────── la fête : le four, puis le gâteau ───────── */
  var confettis = null;
  function arreterConfettis() { if (confettis) { cancelAnimationFrame(confettis); confettis = null; } var c = $('#pluie'); if (c) c.getContext('2d').clearRect(0, 0, c.width, c.height); }
  function lancerConfettis() {
    var c = $('#pluie'), g = c.getContext('2d'), L = c.width = innerWidth, Hh = c.height = innerHeight, t0 = performance.now();
    var cols = ['#ef6f8a', '#f5c542', '#8fd0c0', '#6fbfe0', '#ffffff', '#f79bb0', '#b9dcae'];
    var p = []; for (var i = 0; i < 110; i++) p.push({ x: Math.random() * L, y: -Math.random() * Hh, v: 2 + Math.random() * 3.5, a: Math.random() * 6.3, w: Math.random() * 0.2 - 0.1, l: 10 + Math.random() * 12, c: cols[i % cols.length], d: Math.random() * 6.3 });
    function dessin(fixe) {
      g.clearRect(0, 0, L, Hh); g.lineCap = 'round'; g.lineWidth = 6;
      p.forEach(function (q) {
        if (!fixe) { q.y += q.v; q.a += q.w; q.x += Math.sin(q.d += 0.03) * 1.2; }
        g.strokeStyle = q.c; g.beginPath(); g.moveTo(q.x - Math.cos(q.a) * q.l / 2, q.y - Math.sin(q.a) * q.l / 2); g.lineTo(q.x + Math.cos(q.a) * q.l / 2, q.y + Math.sin(q.a) * q.l / 2); g.stroke();
      });
    }
    if (CALME.matches) { p.forEach(function (q) { q.y = Math.random() * Hh * 0.35; }); dessin(true); return; }
    (function tour(t) {
      dessin();
      var fin = t - t0 > 5200;
      if (fin) g.globalAlpha = Math.max(0, 1 - (t - t0 - 5200) / 800);
      if (t - t0 < 6000) confettis = requestAnimationFrame(tour); else { g.globalAlpha = 1; g.clearRect(0, 0, L, Hh); confettis = null; }
    })(t0);
  }
  function four(gat) {
    return '<svg viewBox="0 0 320 300" class="four" aria-hidden="true"><ellipse cx="160" cy="288" rx="130" ry="9" fill="#5a3327" opacity=".15"/>' +
      '<rect x="24" y="14" width="272" height="270" rx="28" fill="#8fd0c0"/><path d="M268 14a28 28 0 0 1 28 28v214a28 28 0 0 1-28 28h-20c10-90 10-180 0-270z" fill="#74bdab"/>' +
      '<rect x="24" y="14" width="272" height="56" rx="28" fill="#a9dccf"/><g fill="#fff"><circle cx="70" cy="42" r="13"/><circle cx="112" cy="42" r="13"/><circle cx="250" cy="42" r="13"/></g>' +
      '<g stroke="#ef6f8a" stroke-width="5" stroke-linecap="round"><path d="M70 42v-8"/><path d="M112 42l6-6"/><path class="minuteur" d="M250 42v-9"/></g>' +
      '<rect x="48" y="86" width="224" height="176" rx="20" fill="#5a3327"/><rect class="lueur" x="58" y="96" width="204" height="156" rx="14" fill="#f9a03f"/>' +
      '<path d="M58 222h204v16a14 14 0 0 1-14 14H72a14 14 0 0 1-14-14z" fill="#3b2219" opacity=".5"/><path d="M62 220h196" stroke="#5a3327" stroke-width="5"/>' +
      '<svg x="74" y="92" width="172" height="146" viewBox="0 0 200 170" class="cuit">' + gat + '</svg>' +
      '<path d="M70 104l40 0-30 60z" fill="#fff" opacity=".18"/><rect x="92" y="268" width="136" height="8" rx="4" fill="#fff" opacity=".8"/></svg>';
  }
  // les crêpes et les pancakes ne vont pas au four : une poêle sur la plaque, et le minuteur
  function poele() {
    return '<svg viewBox="0 0 320 300" class="four" aria-hidden="true"><ellipse cx="160" cy="288" rx="130" ry="9" fill="#5a3327" opacity=".15"/>' +
      '<rect x="24" y="186" width="272" height="98" rx="24" fill="#8fd0c0"/><path d="M272 186a24 24 0 0 1 24 24v50a24 24 0 0 1-24 24h-20c6-32 6-66 0-98z" fill="#74bdab"/><g fill="#fff"><circle cx="112" cy="240" r="15"/><circle cx="208" cy="240" r="15"/></g>' +
      '<path d="M112 240v-10" stroke="#ef6f8a" stroke-width="5" stroke-linecap="round"/><path class="minuteur" style="transform-origin:208px 240px" d="M208 240v-10" stroke="#ef6f8a" stroke-width="5" stroke-linecap="round"/>' +
      '<rect class="lueur" x="70" y="174" width="150" height="14" rx="7" fill="#f9a03f"/><path d="M226 142h82" stroke="#5a3327" stroke-width="15" stroke-linecap="round"/>' +
      '<path d="M50 126h192l-14 38a18 18 0 0 1-17 12H81a18 18 0 0 1-17-12z" fill="#4a4354"/><ellipse cx="146" cy="126" rx="98" ry="25" fill="#6b6378"/><ellipse cx="146" cy="127" rx="86" ry="19" fill="#3b3546"/>' +
      '<g class="cuit"><ellipse cx="146" cy="128" rx="74" ry="15" fill="#dba24f"/><ellipse cx="146" cy="124" rx="73" ry="14" fill="#f4cf86"/><path d="M106 122c14-6 30-6 40-2m14 6c12 2 22 0 30-4" stroke="#dba24f" stroke-width="4" stroke-linecap="round" fill="none"/></g></svg>';
  }
  function paquetSvg() {
    return '<svg viewBox="0 0 100 120" aria-hidden="true"><rect x="22" y="14" width="60" height="84" rx="8" fill="#6fbfe0" transform="rotate(10 52 56)"/><rect x="18" y="14" width="60" height="84" rx="8" fill="#f5c542" transform="rotate(-6 48 56)"/>' +
      '<rect x="16" y="20" width="64" height="88" rx="9" fill="#ef6f8a"/><rect x="16" y="20" width="64" height="88" rx="9" fill="none" stroke="#fff" stroke-width="3" opacity=".6"/><path d="M48 44l6 13 14 2-10 10 2 14-12-7-12 7 2-14-10-10 14-2z" fill="#fff"/></svg>';
  }

  function fete() {
    var r = jeu.r, deja = estFait(r), paquet = '', etagere = Math.floor(jeu.i / 5), complet;
    if (!deja) { memo.fait[age].push(r.id); reprendre(); }
    // une étagère de 5 gâteaux terminée : un paquet de Cartes des sciences, une seule fois par étagère et par âge
    complet = recettes.slice(etagere * 5, etagere * 5 + 5).every(estFait);
    var raison = 'patisserie-' + age + '-etagere-' + (etagere + 1), offert = false;
    if (complet && !memo.paquets[raison]) {
      // 1 : le paquet a été demandé à l'album. 0 : l'album manquait (jeu ouvert seul) ; on fête l'étagère une fois, et le paquet sera redemandé.
      var fetee = raison in memo.paquets, demande = false;
      try { if (window.Paquet && window.Paquet.donner) { paquet = window.Paquet.donner(String(age), raison) || ''; demande = true; } } catch (e) { paquet = ''; }
      memo.paquets[raison] = demande ? 1 : 0; offert = !fetee || !!paquet;
    }
    noter();
    var suivant = jeu.i + 1 < recettes.length ? jeu.i + 1 : -1, tout = memo.fait[age].length === recettes.length;
    var f = $('#fete'), conseil = P.conseil(r, jeu.i), sorti = false;
    f.className = '';
    f.innerHTML = '<canvas id="pluie" aria-hidden="true"></canvas><div class="aufour">' + (P.cuisson(r) === 'poele' ? poele() : four(D.gateaux[r.dessin])) + '<p class="conseil">' + conseil + '</p></div>' +
      '<div class="gloire"><div class="halo"><i class="rayons"></i><span class="vapeur"><i></i><i></i><i></i></span><div class="flotte">' + D.svg(D.gateaux[r.dessin], '0 0 200 170', 'gateau') + '</div></div>' +
      '<p class="sur">C’est prêt\u00a0!</p><h2>' + r.nom + '</h2>' +
      (offert ? '<div class="cadeau">' + paquetSvg() + '<p><b>' + (tout ? 'Toute la vitrine est pleine\u00a0!' : 'Une étagère toute pleine\u00a0!') + '</b>' +
        (paquet ? ' Tu gagnes un paquet de Cartes des sciences.</p><a class="btn or" href="' + paquet + '">Ouvrir mon paquet</a>' : ' Bravo, quel beau travail\u00a0!</p>') + '</div>' : '') +
      '<div class="choix">' + (suivant >= 0 ? '<button type="button" class="btn" id="suivante">Recette suivante<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12h13M12.500 5.500 19 12l-6.500 6.500"/></svg></button>' : '') +
      '<button type="button" class="btn clair" id="versvitrine"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M3.500 11.500 12 4l8.500 7.500M6 10v9.500h12V10"/></svg>Ma vitrine</button></div></div>';
    montrer('fete');
    function gloire() {
      if (sorti) return; sorti = true;
      f.classList.add('sorti'); sons.bravo(); lancerConfettis();
      ditFete = 'Bravo\u00a0! ' + r.nom + '\u00a0: c’est prêt\u00a0!' + (offert ? (tout ? ' Toute la vitrine est pleine\u00a0!' : ' Une étagère toute pleine\u00a0!') : '') + (offert && paquet ? ' Tu gagnes un paquet de cartes\u00a0: touche le bouton jaune pour l’ouvrir.' : '') +
        (suivant >= 0 ? ' Touche le bouton rose pour la recette suivante.' : ' Touche le bouton blanc pour voir ta vitrine.');
      dire(ditFete, 2300);                       // après la musique
      var b = $('#suivante') || $('#versvitrine'); if (b) plusTard(function () { b.focus({ preventScroll: true }); }, 900);
    }
    // le conseil de prudence se dit pendant la cuisson ; le minuteur sonne quand la phrase est finie
    ditFete = conseil;
    var n = tour;
    dire(conseil, 0, function () {
      if (n !== tour) return;
      f.classList.add('cuit'); sons.ding(); plusTard(gloire, 700);
    });
  }

  if (TOUT) window.__passer = function () { if (jeu.k + 1 < jeu.r.etapes.length) { jeu.k++; etape(); } };   // avec ?tout : sauter une étape (essais)

  /* ───────── branchements ───────── */
  document.addEventListener('click', function (ev) {
    var b = ev.target.closest('button, a'); if (!b) return;
    if (b.id === 'age4' || b.id === 'age7') { audio(); choisirAge(b.id === 'age4' ? 4 : 7); }
    else if (b.classList.contains('case')) { audio(); lancer(+b.dataset.i); }
    else if (b.id === 'pret') valider();
    else if (b.id === 'suivante') { if (document.body.dataset.ecran === 'fete') lancer(jeu.i + 1); }
    else if (b.id === 'autrePage') { audio(); vitrine(null, !auFond); }
    else if (b.id === 'versvitrine') vitrine(jeu.r.id);
    else if (b.id === 'maison') { if (document.body.dataset.ecran === 'vitrine') accueil(); else vitrine(); }
    else if (b.id === 'redire') {      // la consigne, et l'aide si elle est affichée : tout ce qui est écrit peut se réécouter
      var a = $('.aide', fiche);
      var ecran = document.body.dataset.ecran;
      audio();
      if (ecran === 'vitrine' || ecran === 'fete') { if (ecran === 'vitrine' || $('#fete').classList.contains('sorti')) dire(ecran === 'vitrine' ? ditVitrine : ditFete); return; }
      dire(jeu.dit + (a && !a.hidden ? ' ' + a.textContent : '')); pop($('.carton', fiche));
    }
    else if (b.id === 'son') {
      memo.muet = !memo.muet; noter(); majSon();
      var suite = enAttente;
      if (memo.muet) { taire(); if (suite) suite(); } else { audio(); sons.ding(); }
    }
  });
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  majSon();
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', taire);
  document.addEventListener('visibilitychange', function () { if (document.hidden) { var suite = enAttente; taire(); if (suite) suite(); } });

  // la souris cligne des yeux : une classe posée un instant, plutôt qu'une animation qui tourne sans arrêt
  setInterval(function () {
    if (document.hidden || CALME.matches) return;
    var y = $$('.souris .yeux'); y.forEach(function (x) { x.classList.add('cligne'); });
    setTimeout(function () { y.forEach(function (x) { x.classList.remove('cligne'); }); }, 140);
  }, 4600);

  // l'accueil : les dessins des deux portes
  $('#age4 .dessin').innerHTML = D.svg(D.gateaux.cupcakes, '0 0 200 170');
  $('#age7 .dessin').innerHTML = D.svg(D.gateaux.anniversaire, '0 0 200 170');
  $('#accueil .chef').innerHTML = D.souris('joie');
  if (cran() >= 8.8) $('#age7 .quoi').textContent = 'Proportions, pour cent, unités, fractions';
  P.essai = { lancer: lancer, liste: function () { return recettes; } };      // pour les essais automatiques
  accueil();
})();
