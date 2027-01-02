// L'école des petits sorciers : le jeu. Les exercices viennent de exercices.js, les dessins de dessin.js.
// Une étape se gagne avec des exercices réussis du premier coup ; une erreur ouvre une aide qui montre le calcul,
// on termine l'exercice avec elle, puis un autre exercice est tiré. Rien n'est jamais retiré.
(function () {
  'use strict';
  var T = window.Tables, D = window.Dessin;
  function $(id) { return document.getElementById(id); }
  function cree(tag, cls, html) { var e = document.createElement(tag); if (cls) e.className = cls; if (html != null) e.innerHTML = html; if (tag === 'button') e.type = 'button'; return e; }
  function fois(s, n) { var r = ''; while (n-- > 0) r += s; return r; }
  var CALME = window.matchMedia ? window.matchMedia('(prefers-reduced-motion: reduce)') : { matches: false };
  var corps = document.body, vue, aideEl, zone;

  // ---------- la mémoire (localStorage) ----------
  var CLE = 'tables-progres';
  var mem = { son: true, fait: { '4': [], '7': [] }, srs: {}, tour: 0 };
  // On ne reprend de la sauvegarde que ce qui a la bonne forme : une mémoire abîmée (ou écrite par une autre version) ne doit jamais bloquer le jeu.
  function borne(x, min, max) { x = Math.floor(Number(x)); return x >= min ? Math.min(x, max) : min; }   // NaN, texte, négatif : min
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
    if (lu && typeof lu === 'object') {
      mem.son = lu.son !== false;
      mem.tour = borne(lu.tour, 0, 1e9);
      ['4', '7'].forEach(function (a) {
        var l = lu.fait && lu.fait[a];
        if (Array.isArray(l)) T.ETAPES[a].forEach(function (e, i) { if (l[i] === true) mem.fait[a][i] = true; });
      });
      if (lu.srs && typeof lu.srs === 'object') T.faits([2, 3, 4, 5, 6, 7, 8, 9, 10]).forEach(function (n) {
        var f = lu.srs[n];
        if (f && typeof f === 'object') mem.srs[n] = { b: borne(f.b, 0, T.BOITE_MAX), r: borne(f.r, 0, 3), v: borne(f.v, 0, mem.tour) };
      });
    }
  } catch (e) { /* pas de mémoire : on joue quand même */ }
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(mem)); } catch (e) { /* tant pis */ } }
  var hasard = T.alea((Date.now() ^ Math.floor(Math.random() * 1e9)) >>> 0);

  // ---------- les sons (Web Audio) et la voix ----------
  var ac = null, voix = null;
  function audio() {
    if (!mem.son) return null;
    try { if (!ac) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; ac = new A(); } if (ac.state === 'suspended') ac.resume(); } catch (e) { ac = null; }
    return ac;
  }
  function note(f, quand, duree, type, vol, vers) {
    var a = audio(); if (!a) return;
    var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + (quand || 0);
    o.type = type || 'sine'; o.frequency.setValueAtTime(f, t);
    if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + duree);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.15, t + 0.015); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
  }
  var GAMME = [262, 294, 330, 392, 440, 523, 587, 659, 784, 880, 1047, 1175, 1319];
  var son = {
    clic: function () { note(520, 0, 0.07, 'triangle', 0.1); },
    pose: function (n) { note(GAMME[Math.max(0, Math.min(12, (n || 1) - 1))], 0, 0.22, 'sine', 0.2); note(1600, 0.02, 0.06, 'sine', 0.04, 900); },
    bulle: function () { note(300 + Math.random() * 300, 0, 0.12, 'sine', 0.1, 700); },
    saut: function (n) { note(300, 0, 0.2, 'triangle', 0.14, 620); note(GAMME[Math.min(12, n)], 0.2, 0.2, 'sine', 0.16); },
    doute: function () { note(392, 0, 0.18, 'triangle', 0.11); note(330, 0.17, 0.28, 'triangle', 0.11); },
    ok: function () { note(523, 0, 0.16, 'triangle', 0.13); note(659, 0.12, 0.26, 'triangle', 0.13); },
    juste: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.09, 0.3, 'triangle', 0.15); }); note(2093, 0.4, 0.4, 'sine', 0.05); },
    fanfare: function () { [392, 523, 659, 784, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.15, 0.3, 'triangle', 0.15); note(f / 2, i * 0.15, 0.3, 'sine', 0.07); }); }
  };
  function choisirVoix() {
    try {
      var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
      voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
    } catch (e) { voix = null; }
  }
  // Mirette est-elle en train de parler ? (pour ne pas lui couper la parole en passant à l'exercice suivant)
  function enTrainDeParler() { try { return !!mem.son && !!window.speechSynthesis && (speechSynthesis.speaking || speechSynthesis.pending); } catch (e) { return false; } }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  function dire(txt) {
    if (!mem.son || !window.speechSynthesis || !txt) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(String(txt).replace(/<[^>]+>/g, ' ').replace(/\s+/g, ' ').replace(/ ([,.])/g, '$1').replace(/’ /g, '’').replace(/×/g, ' fois ').replace(/÷/g, ' divisé par ').replace(/=/g, ' égale '));
      u.lang = 'fr-FR'; u.rate = 0.9; u.pitch = 1.1; if (voix) u.voice = voix;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : la consigne reste écrite */ }
  }

  // ---------- l'état ----------
  var J = { age: '4', m: 0, voulue: -1, mode: 'etape', etape: 0, ex: null, i: 0, etoiles: 0, but: 0, erreur: false, dette: 0, promesse: false, fini: false, phase: 0, saisie: '', bloque: false, gen: 0,
    surValider: null, surTaille: null, voix: '', rythme: 1, frais: 0, session: null };
  function apres(ms, f) { var g = J.gen; setTimeout(function () { if (g === J.gen) f(); }, ms * J.rythme); }
  function humeur(h) { $('mascotte').dataset.humeur = h || ''; }
  function pause(ms) { J.bloque = true; zone.classList.add('attend'); apres(ms, function () { J.bloque = false; zone.classList.remove('attend'); }); }
  // le joueur choisi (joueurs.js) : son cran de difficulté, et la marche où il commence.
  var JR = window.Joueurs || {}, joueur = JR.actif ? JR.actif() : null;
  function cran() { return joueur && JR.difficulte ? JR.difficulte() : null; }
  // les six marches (T.MARCHES) : ★ sans lecture, puis une par année d'école. Toutes sont ouvertes : on commence où le joueur en est, et il va plus haut ou plus bas quand il veut.
  function etapes() { return T.MARCHES[J.m]; }      // les étapes de la marche, dans l'ordre de la carte
  function rang() { return etapes().indexOf(J.etape); }
  function dite() { return J.m < 3 || J.porte === '4' || !!joueur && +joueur.age < 7; }      // jusqu'à la marche 2, tout est dit à voix haute ; et partout pour qui ne lit pas encore (entré par la porte des petits, ou moins de 7 ans)
  function faite(m, k) { return !!mem.fait[T.ageDe(m)][T.memo(T.ageDe(m), k)]; }
  function finie(m) { return T.MARCHES[m].every(function (k) { return faite(m, k); }); }
  function depart() { var l = T.ETAPES['4']; return !J.m && joueur && JR.avance ? JR.avance(l.map(function (e) { return e.des; }), l.map(function (e) { return e.savoir; })) : 0; }
  function nomMarche(m) { return m ? 'Étape ' + m : 'Première marche'; }
  // en entrant par une porte : la marche choisie tout à l'heure, sinon celle du joueur
  function versMarche(age) { var v = J.voulue; J.porte = age; J.m = v >= 0 && T.ageDe(v) === age && !finie(v) ? v : T.marche0(age, cran(), finie); J.age = T.ageDe(J.m); ouvrirCarte(); }
  function secouer(e) { e.classList.remove('secoue'); void e.offsetWidth; e.classList.add('secoue'); }

  var NOMS = { champignon: ['champignon', 'champignons', 'un'], etoile: ['étoile', 'étoiles', 'une'], cristal: ['cristal', 'cristaux', 'un'], baie: ['baie', 'baies', 'une'], plume: ['plume', 'plumes', 'une'],
    luciole: ['luciole', 'lucioles', 'une'], feuille: ['feuille', 'feuilles', 'une'], biscuit: ['biscuit', 'biscuits', 'un'] };
  function nom(ing, n) { return NOMS[ing][n > 1 ? 1 : 0]; }
  function de(ing, n) { var x = nom(ing, n); return (/^[aeiouyéèêh]/i.test(x) ? 'd’' : 'de ') + x; }   // « d’étoiles », « de plumes »
  function un(ing) { return NOMS[ing][2]; }                                                           // « un » champignon, « une » étoile
  function nb(n, ing) { return n === 1 ? un(ing) : n; }                                               // à voix haute : « une étoile », pas « un étoile »
  function maj(x) { x = String(x); return x.charAt(0).toUpperCase() + x.slice(1); }
  // La typographie française : une espace insécable avant ? ! : ; et dans les guillemets, pour qu'aucun signe ne reste seul au début d'une ligne.
  function typo(html) { return String(html).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  var POTIONS = ['#7af0c8', '#ff7fa8', '#6fd6ff', '#ffd34d', '#b98aff', '#ff9d6b', '#5fd17a', '#4fe0e0', '#ffb3d1', '#ffe14d', '#9ad0ff', '#ffc94d'];

  // ---------- les briques communes ----------
  function consigne(html, parle) {
    $('consigne').innerHTML = typo(html);
    J.voix = parle || html;
    if (dite()) dire(J.voix);
  }
  function aide(html, parle) {
    aideEl.innerHTML = typo(html); aideEl.hidden = false;
    aideEl.classList.remove('entre'); void aideEl.offsetWidth; aideEl.classList.add('entre');
    if (dite()) dire(parle || html);
  }
  function rate() { J.erreur = true; son.doute(); humeur('pense'); }
  // Déplacer un élément dans un autre parent en le faisant glisser depuis sa place (transform seulement).
  function voler(el, parent) {
    var a = el.getBoundingClientRect();
    parent.appendChild(el);
    if (CALME.matches || !el.animate) return;
    var b = el.getBoundingClientRect();
    el.animate([{ transform: 'translate(' + (a.left - b.left) + 'px,' + (a.top - b.top) + 'px) scale(1.15)' }, { transform: 'none' }], { duration: 340, easing: 'cubic-bezier(.3,1.3,.5,1)' });
  }
  // Compter à voix haute, en posant un numéro sur chaque élément, l'un après l'autre. Rend la durée.
  function numeroter(els, pas) {
    pas = pas || 1;
    var l = [].slice.call(els), ecart = J.age === '4' ? 420 : 260;
    document.querySelectorAll('#vue .badge').forEach(function (b) { b.remove(); });
    l.forEach(function (e, i) {
      var b = cree('span', 'badge', String((i + 1) * pas));
      b.style.animationDelay = (CALME.matches ? 0 : i * ecart * J.rythme) + 'ms';
      e.appendChild(b);
      apres(i * ecart, function () { son.pose(i + 1); });
    });
    return l.length * ecart + 300;
  }
  function sansBadges() { document.querySelectorAll('#vue .badge').forEach(function (b) { b.remove(); }); }

  function forme(c) { zone.className = c; zone.innerHTML = ''; $('jeu').dataset.rep = c; }
  // Les réponses : des nombres à choisir (4 ans), un clavier (7 ans), ou un gros bouton pour dire « j'ai fini ».
  function choixNombres(liste, rep, surErreur) {
    forme('nombres');
    liste.forEach(function (v) {
      var b = cree('button', 'nombre', '<b>' + v + '</b>');
      b.dataset.v = v;
      b.addEventListener('click', function () {
        if (J.bloque || J.fini || Date.now() - J.frais < 450 * J.rythme) return;
        if (v === rep) { b.classList.add('oui'); reussi(); return; }
        b.disabled = true; b.classList.add('non'); rate();
        pause(Math.max(J.age === '4' ? 2400 : 1500, surErreur(v) || 0));      // à 4 ans, le temps d’écouter l’aide : avec trois réponses, taper au hasard ne doit pas suffire
      });
      zone.appendChild(b);
    });
    J.frais = Date.now();
  }
  function majTrou() {
    var t = document.querySelector('#vue .trou');
    if (t) { t.textContent = J.saisie || '?'; t.classList.toggle('vide', !J.saisie); }
  }
  function touche(k) {
    if (J.bloque || J.fini || !J.surValider) return;
    if (k === 'eff') J.saisie = J.saisie.slice(0, -1);
    else if (k === 'ok') { if (/\d/.test(J.saisie)) J.surValider(parseFloat(J.saisie.replace(',', '.'))); return; }
    else if (k === ',') { if (!J.ex.virg || J.saisie.indexOf(',') >= 0) return; J.saisie = (J.saisie || '0') + ','; }
    else if (J.saisie.length < 5) J.saisie = (J.saisie === '0' ? '' : J.saisie) + k;
    son.clic(); majTrou();
  }
  function clavier(surValider) {
    forme('clavier'); zone.classList.toggle('virg', !!J.ex.virg);
    (J.ex.virg ? ['1', '2', '3', 'eff', '4', '5', '6', '0', '7', '8', '9', ',', 'ok'] : ['1', '2', '3', '4', '5', '6', '7', '8', '9', 'eff', '0', 'ok']).forEach(function (k) {
      var b = cree('button', 'touche' + (k.length > 1 ? ' ' + k : ''), k === 'eff' ? '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 5h11v14H9l-6-7zM12 9l5 6M17 9l-5 6" fill="none"/></svg>' : k === 'ok' ? 'OK' : k);
      b.dataset.k = k;
      if (k === 'eff') b.setAttribute('aria-label', 'Effacer');
      if (k === 'ok') b.setAttribute('aria-label', 'Valider'); if (k === ',') b.setAttribute('aria-label', 'virgule');
      b.addEventListener('click', function () { touche(k); });
      zone.appendChild(b);
    });
    J.saisie = ''; J.surValider = surValider; majTrou();
  }
  // Attendre un nombre au clavier ; en cas d'erreur, montrer(v) ouvre l'aide.
  function attendre(rep, montrer) {
    var ratees = 0;
    clavier(function (v) {
      if (v === rep) { reussi(); return; }
      ratees++;
      rate(); J.saisie = ''; majTrou();
      var t = document.querySelector('#vue .trou'); if (t) secouer(t);
      var d = montrer(v) || 0;
      if (ratees > 1) aideEl.insertAdjacentHTML('beforeend', typo(' <span>La réponse est <b>' + fmt(rep) + '</b> : écris-la.</span>'));   // après deux erreurs, on ne laisse plus chercher seul
      pause(Math.max(1100, d));
    });
  }
  function bouton(texte, f) {
    forme('valide');
    var b = cree('button', 'gros', '<svg viewBox="0 0 40 40" aria-hidden="true"><path d="M8 34L24 16" fill="none"/><path d="M28 3l2.500 6 6.500.700-5 4.300 1.600 6.300-5.600-3.400-5.600 3.400 1.600-6.300-5-4.300 6.500-.700z"/></svg><span>' + typo(texte) + '</span>');
    b.addEventListener('click', function () { if (!J.bloque && !J.fini) f(); });
    zone.appendChild(b);
  }
  function sansReponse() { forme(''); J.surValider = null; }

  function equation(html) { return '<div class="equation">' + html + '</div>'; }
  var TROU = '<span class="trou vide">?</span>';
  // Un rectangle de a rangées de b cases. cumul : le total s'écrit au bout de chaque rangée ; coupe : 5 rangées d'une couleur, le reste d'une autre.
  function rectangle(a, b, o) {
    o = o || {};
    var s = '<div class="rectangle' + (o.cumul ? ' compte' : '') + '" style="--k:' + b + ';--r:' + a + '">';
    for (var r = 0; r < a; r++) {
      var c = '';
      if (o.cumul && (!o.coupe || r === 4 || r === a - 1)) c = '<b class="cumul" style="animation-delay:' + (CALME.matches ? 0 : r * 180) + 'ms">' + (r === a - 1 ? '?' : (r + 1) * b) + '</b>';
      s += '<div class="rangee' + (o.coupe && r >= 5 ? ' reste' : '') + '">' + fois('<i></i>', b) + c + '</div>';
    }
    return s + '</div>';
  }
  // Des colonnes de a cases qui arrivent une à une, avec le total dessous : on compte les colonnes.
  function colonnes(a, b) {
    var s = '<div class="colonnes">';
    for (var c = 0; c < b; c++) s += '<div class="colonne" style="animation-delay:' + (CALME.matches ? 0 : c * 220) + 'ms">' + fois('<i></i>', a) + '<b>' + (c + 1) * a + '</b></div>';
    return s + '</div>';
  }
  function grille3(n, quoi) {
    var s = '<span class="grille3">';
    for (var i = 0; i < 9; i++) s += '<i>' + (D.DE[n].indexOf(i) >= 0 ? quoi : '') + '</i>';
    return s + '</span>';
  }

  // ---------- les scènes : une par type d'exercice ----------
  var SCENES = {};

  // 4 ans — mettre n ingrédients dans le chaudron, ou autant que le modèle
  SCENES.mettre = SCENES.autant = function (ex) {
    var autant = ex.t === 'autant';
    vue.className = 's-mettre';
    var recette = cree('div', 'recette' + (autant ? ' modele' : ''), autant ? fois(D.ic(ex.modele), ex.n) : '<b class="chiffre">' + ex.n + '</b>' + D.ic(ex.ing));
    var etagere = cree('div', 'etagere'), marmite = cree('div', 'marmite', D.chaudron() + '<div class="dedans"></div>'), dedans = marmite.querySelector('.dedans');
    for (var i = 0; i < ex.stock; i++) (function () {
      var b = cree('button', 'ing', D.ic(ex.ing));
      b.setAttribute('aria-label', nom(ex.ing, 1));
      b.addEventListener('click', function () {
        if (J.bloque || J.fini) return;
        sansBadges();
        voler(b, b.parentNode === dedans ? etagere : dedans);
        son.pose(dedans.children.length || 1);
      });
      etagere.appendChild(b);
    })();
    var gauche = cree('div', 'gauche'); gauche.appendChild(recette); gauche.appendChild(etagere);
    vue.appendChild(gauche); vue.appendChild(marmite);
    if (autant) consigne('Mets <b>autant</b> ' + de(ex.ing, 2) + ' que ' + de(ex.modele, 2) + '.', 'Mets autant ' + de(ex.ing, 2) + ' que ' + de(ex.modele, 2) + '. Quand tu as fini, touche le bouton.');
    else consigne('Mets <b>' + ex.n + '</b> ' + nom(ex.ing, ex.n) + ' dans le chaudron.', 'Mets ' + nb(ex.n, ex.ing) + ' ' + nom(ex.ing, ex.n) + ' dans le chaudron. Quand tu as fini, touche le bouton.');
    bouton('Ça y est !', function () {
      var k = dedans.children.length, n = ex.n;
      if (!k) { secouer(etagere); return; }
      if (k === n) { reussi(); return; }
      rate();
      var d = numeroter(dedans.children);
      if (autant) {
        var s = '<span class="deuxrangs">';
        for (var c = 0; c < Math.max(k, n); c++) s += '<span class="duo">' + (c < n ? D.ic(ex.modele) : '<i class="vide"></i>') + (c < k ? D.ic(ex.ing) : '<i class="vide"></i>') + '</span>';
        aide(s + '</span><span>' + (k > n ? 'Il y a <b>' + (k - n) + '</b> ' + nom(ex.ing, k - n) + ' en trop.' : 'Il manque <b>' + (n - k) + '</b> ' + nom(ex.ing, n - k) + '.') + '</span>',
          maj(un(ex.ing)) + ' ' + nom(ex.ing, 1) + ' pour chaque ' + nom(ex.modele, 1) + '. ' + (k > n ? 'Il y en a ' + nb(k - n, ex.ing) + ' en trop.' : 'Il en manque ' + nb(n - k, ex.ing) + '.'));
      } else if (k > n) aide('Il y en a <b>' + k + '</b>. C’est trop : enlève-en <b>' + (k - n) + '</b>.', 'Il y en a ' + nb(k, ex.ing) + '. C’est trop : enlève-en ' + nb(k - n, ex.ing) + '.');
      else aide('Il y en a <b>' + k + '</b>. Il en faut <b>' + n + '</b> : encore <b>' + (n - k) + '</b> !', 'Il y en a ' + nb(k, ex.ing) + '. Il en faut ' + nb(n, ex.ing) + ' : encore ' + nb(n - k, ex.ing) + ' !');
      pause(d);
    });
  };

  // 4 ans — combien dans le bocal ?
  SCENES.combien = function (ex) {
    vue.className = 's-combien';
    var bocal = cree('div', 'bocal'), vus = 0;
    for (var i = 0; i < ex.n; i++) (function () {
      var b = cree('button', 'ing', D.ic(ex.ing));
      b.style.setProperty('--dx', Math.round(hasard() * 16 - 8) + 'px'); b.style.setProperty('--dy', Math.round(hasard() * 20 - 10) + 'px'); b.style.setProperty('--tr', Math.round(hasard() * 30 - 15) + 'deg');
      b.setAttribute('aria-label', nom(ex.ing, 1));
      b.addEventListener('click', function () {      // toucher pour compter : chaque ingrédient reçoit son numéro
        if (J.bloque || J.fini || b.querySelector('.badge')) return;
        vus++; b.appendChild(cree('span', 'badge', String(vus))); son.pose(vus);
      });
      bocal.appendChild(b);
    })();
    vue.appendChild(bocal);
    consigne('Combien ' + de(ex.ing, 2) + ' dans le bocal ?');
    choixNombres(ex.choix, ex.rep, function () {
      vus = ex.n;
      var d = numeroter(bocal.children);
      var suite = []; for (var v = 1; v <= ex.n; v++) suite.push(v);
      aide('Compte en touchant : <b>1, 2, 3…</b>', 'Compte avec moi, en touchant : ' + suite.join(', ') + '.');
      return d;
    });
  };

  // 4 ans — encore un
  SCENES.plusun = function (ex) {
    vue.className = 's-plusun';
    var boite = cree('div', 'boite10');
    for (var i = 0; i < 10; i++) boite.appendChild(cree('span', 'case', i < ex.n ? D.ic(ex.ing) : ''));
    vue.appendChild(boite);
    vue.appendChild(cree('div', 'equation petit', '<b>' + ex.n + '</b> et encore <b class="plus">1</b>'));
    apres(900, function () { var c = boite.children[ex.n]; c.innerHTML = D.ic(ex.ing); c.classList.add('nouveau'); son.pose(ex.n + 1); });
    consigne('<b>' + ex.n + '</b> ' + nom(ex.ing, ex.n) + ', et encore <b>1</b> ! Ça fait combien ?', maj(nb(ex.n, ex.ing)) + ' ' + nom(ex.ing, ex.n) + ', et encore ' + un(ex.ing) + '. Ça fait combien ?');
    choixNombres(ex.choix, ex.rep, function () {
      var s = '<span class="frise">';
      for (var v = 1; v <= 10; v++) s += '<i class="' + (v === ex.n ? 'la' : v === ex.n + 1 ? 'apres' : '') + '">' + (v === ex.n + 1 ? '?' : v) + '</i>';
      aide(s + '</span><span>Quel nombre vient juste <b>après ' + ex.n + '</b> ?</span>', 'Quel nombre vient juste après ' + ex.n + ' ?');
      return 1600;
    });
  };

  // 4 ans — les chaussettes, deux par deux
  SCENES.paires = function (ex) {
    vue.className = 's-paires';
    var corde = cree('div', 'corde'), tas = cree('div', 'tas'), pris = null, faites = 0, l = [];
    for (var p = 0; p < ex.p; p++) { corde.appendChild(cree('span', 'pince')); l.push(p, p); }
    T.melange(hasard, l).forEach(function (m) {
      var b = cree('button', 'chauss', D.chaussette(m));
      b.setAttribute('aria-label', 'chaussette');
      b.addEventListener('click', function () {
        if (J.bloque || J.fini || b.parentNode !== tas) return;
        if (!pris) { pris = b; b.classList.add('pris'); son.clic(); return; }
        if (pris === b) { pris = null; b.classList.remove('pris'); return; }
        var autre = pris; pris = null; autre.classList.remove('pris');
        if (autre.dataset.m !== b.dataset.m) { secouer(autre); secouer(b); son.clic(); return; }   // pas la même : on cherche encore, sans rien perdre
        var pince = corde.children[faites]; faites++;
        voler(autre, pince); voler(b, pince); son.pose(faites * 2);
        if (faites === ex.p) apres(600, compter);
      });
      b.dataset.m = m;
      tas.appendChild(b);
    });
    vue.appendChild(corde); vue.appendChild(tas);
    consigne('Range les chaussettes <b>deux par deux</b>.', 'Range les chaussettes deux par deux : touche les deux pareilles.');
    sansReponse();
    function compter() {
      J.phase = 1; tas.hidden = true;
      consigne('<b>' + ex.p + '</b> paires. Combien de chaussettes <b>en tout</b> ?', ex.p + ' paires. Combien de chaussettes en tout ?');
      choixNombres(ex.choix, ex.rep, function () {
        var d = numeroter(corde.querySelectorAll('.chauss'));
        aide('Compte toutes les chaussettes : <b>2</b> à chaque pince.', 'Compte toutes les chaussettes. Il y en a deux à chaque pince.');
        return d;
      });
    }
  };

  // 4 ans — les doubles, sur un domino de lucioles
  SCENES.double = function (ex) {
    vue.className = 's-double';
    vue.innerHTML = '<div class="domino"><span class="moitie">' + grille3(ex.n, '<span class="pip">' + D.ic('luciole') + '</span>') + '</span><span class="moitie">' + grille3(ex.n, '<span class="pip">' + D.ic('luciole') + '</span>') + '</span></div>' +
      '<div class="equation petit"><b>' + ex.n + '</b> + <b>' + ex.n + '</b></div>';
    consigne('<b>' + ex.n + '</b> et encore <b>' + ex.n + '</b> : ça fait combien ?', ex.n + ' et encore ' + ex.n + '. Ça fait combien ?');
    choixNombres(ex.choix, ex.rep, function () {
      var d = numeroter(vue.querySelectorAll('.pip'));
      aide('Compte <b>toutes</b> les lucioles, des deux côtés.', 'Compte toutes les lucioles, des deux côtés.');
      return d;
    });
  };

  // 4 ans — les nénuphars, de 2 en 2
  SCENES.sauts = function (ex) {
    vue.className = 's-sauts';
    var mare = cree('div', 'mare'), rive = cree('span', 'rive', '<b>0</b>'), g = cree('div', 'sauteuse', D.mirette()), pads = [], ici = 0;
    mare.appendChild(rive);
    for (var i = 1; i <= ex.max; i++) (function (n) {
      var b = cree('button', 'nenu', D.nenuphar() + '<b>' + n + '</b>');
      b.setAttribute('aria-label', 'nénuphar ' + n);
      b.addEventListener('click', function () {
        if (J.bloque || J.fini || n <= ici) return;
        if (n === ici + 2) {
          pads[ici].classList.add('saute'); pads[ici].classList.remove('cible');
          ici = n; b.classList.remove('cible'); b.classList.add('ok'); placer(true); son.saut(n);
          if (ici === ex.max) apres(500, reussi);
          return;
        }
        rate(); secouer(b);
        pads[ici].classList.add('saute'); pads[ici + 1].classList.add('cible');
        aide('Saute <b>par-dessus</b> le ' + (ici + 1) + ' : après <b>' + ici + '</b>, c’est <b>' + (ici + 2) + '</b>.', 'Saute par-dessus le ' + (ici + 1) + '. Va sur le ' + (ici + 2) + '.');
        pause(900);
      });
      pads.push(b); mare.appendChild(b);
    })(i);
    mare.appendChild(g); vue.appendChild(mare);
    function placer(saute) {
      var c = ici ? pads[ici - 1] : rive;
      g.style.transform = 'translate(' + (c.offsetLeft + c.offsetWidth / 2 - g.offsetWidth / 2) + 'px,' + (c.offsetTop + c.offsetHeight * 0.45 - g.offsetHeight) + 'px)';
      if (saute && !CALME.matches) { g.classList.remove('hop'); void g.offsetWidth; g.classList.add('hop'); }
    }
    J.surTaille = function () { placer(false); };
    placer(false); requestAnimationFrame(function () { placer(false); g.classList.add('pret'); });
    consigne('Saute de <b>2 en 2</b> jusqu’au <b>' + ex.max + '</b>.', 'Fais sauter Mirette de deux en deux, jusqu’au ' + ex.max + '. Touche le nénuphar où elle arrive.');
    sansReponse();
  };

  // 4 ans — partager pareil entre les hiboux
  SCENES.partage = function (ex) {
    vue.className = 's-partage';
    var tas = cree('div', 'tas', fois('<span class="part">' + D.ic('biscuit') + '</span>', ex.total)), convives = cree('div', 'convives'), assiettes = [];
    for (var i = 0; i < ex.parts; i++) (function (k) {
      var c = cree('div', 'convive'), donner = cree('button', 'donner', D.hibou(k) + '<span class="assiette"></span>'), reprendre = cree('button', 'reprendre', '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12h14" fill="none"/></svg>');
      var a = donner.querySelector('.assiette');
      donner.setAttribute('aria-label', 'Donner un biscuit au hibou ' + (k + 1));
      reprendre.setAttribute('aria-label', 'Reprendre un biscuit au hibou ' + (k + 1));
      donner.addEventListener('click', function () {
        if (J.bloque || J.fini || J.phase) return;
        var p = tas.lastElementChild;
        if (!p) { secouer(reprendre); return; }
        voler(p, a); son.pose(a.children.length); maj();
      });
      reprendre.addEventListener('click', function () {
        if (J.bloque || J.fini || J.phase || !a.lastElementChild) return;
        voler(a.lastElementChild, tas); son.clic(); maj();
      });
      c.appendChild(donner); c.appendChild(reprendre); convives.appendChild(c); assiettes.push(a);
    })(i);
    vue.appendChild(tas); vue.appendChild(convives);
    function maj() {
      sansBadges();
      convives.querySelectorAll('.convive').forEach(function (c, k) { c.classList.remove('trop'); c.querySelector('.reprendre').classList.toggle('la', assiettes[k].children.length > 0); });
      if (tas.children.length) sansReponse(); else if (zone.className !== 'valide') { bouton('C’est pareil ?', verifier); dire('Est-ce que c’est pareil pour chaque hibou ? Si oui, touche le bouton.'); }
    }
    function verifier() {
      var n = assiettes.map(function (a) { return a.children.length; }), max = Math.max.apply(null, n), min = Math.min.apply(null, n);
      if (max === min) {
        J.phase = 1; convives.classList.add('fige');
        consigne('Bien partagé ! Combien de biscuits pour <b>chacun</b> ?', 'Bien partagé ! Combien de biscuits pour chacun ?');
        choixNombres(ex.choix, ex.rep, function () {
          var d = numeroter(assiettes[0].children);
          aide('Compte les biscuits d’<b>un seul</b> hibou.', 'Compte les biscuits d’un seul hibou.');
          return d;
        });
        return;
      }
      rate();
      convives.children[n.indexOf(max)].classList.add('trop');
      aide('Ce n’est pas pareil : <b>' + n.slice(0, -1).join('</b>, <b>') + '</b> et <b>' + n[n.length - 1] + '</b>. Reprends un biscuit à celui qui en a le plus.', 'Ce n’est pas pareil. Reprends un biscuit à celui qui en a le plus, et donne-le à un autre.');
      pause(900);
    }
    consigne('Partage les <b>' + ex.total + '</b> biscuits : <b>pareil</b> pour chaque hibou.', 'Partage les biscuits. Pareil pour chaque hibou. Touche un hibou pour lui donner un biscuit.');
    sansReponse();
  };

  // 7 ans — des paquets égaux : l'addition répétée
  SCENES.groupes = function (ex) {
    vue.className = 's-groupes';
    var s = '<div class="pots" style="--n:' + ex.a + '">', somme = [];
    for (var i = 0; i < ex.a; i++) { s += '<span class="pot" style="--b:' + POTIONS[(i + J.etape) % 12] + '">' + D.fiole() + grille3(ex.b, D.ic('bulle')) + '<b class="cumul" style="animation-delay:' + (CALME.matches ? 0 : i * 260) + 'ms">' + (i === ex.a - 1 ? '?' : (i + 1) * ex.b) + '</b></span>'; somme.push('<b>' + ex.b + '</b>'); }
    vue.innerHTML = s + '</div>' + equation(somme.join(' + ') + ' = ' + TROU) + '<p class="sous">C’est <b>' + ex.a + ' fois ' + ex.b + '</b></p>';
    consigne('<b>' + ex.a + '</b> fioles de <b>' + ex.b + '</b> bulles. Combien de bulles en tout ?');
    attendre(ex.rep, function () {
      vue.classList.add('compte');
      aide('Compte de <b>' + ex.b + '</b> en <b>' + ex.b + '</b>, une fiole après l’autre.');
      return ex.a * 260 + 400;
    });
  };

  // 7 ans — fabriquer le rectangle : a rangées de b cases
  SCENES.rect = function (ex) {
    vue.className = 's-rect';
    var N = 6, g = cree('div', 'quadrillage'), cases = [], sel = null, r, c;
    g.appendChild(cree('span', 'coin'));
    for (c = 1; c <= N; c++) g.appendChild(cree('span', 'rep-c', String(c)));
    g.appendChild(cree('span', 'coin'));
    for (r = 1; r <= N; r++) {
      g.appendChild(cree('span', 'rep-r', String(r)));
      for (c = 1; c <= N; c++) (function (r, c) {
        var b = cree('button', 'case');
        b.setAttribute('aria-label', 'rangée ' + r + ', case ' + c);
        b.addEventListener('click', function () {
          if (J.bloque || J.fini || J.phase) return;
          sel = { r: r, c: c }; peindre(); son.pose(Math.min(12, r + c));
        });
        cases.push({ r: r, c: c, b: b }); g.appendChild(b);
      })(r, c);
      g.appendChild(cree('b', 'cumul', ''));
    }
    vue.appendChild(g);
    function peindre() {
      cases.forEach(function (k) { k.b.classList.toggle('on', !!sel && k.r <= sel.r && k.c <= sel.c); k.b.classList.remove('fantome'); });
      g.querySelectorAll('.rep-r').forEach(function (e, i) { e.classList.toggle('on', !!sel && i < sel.r); });
      g.querySelectorAll('.rep-c').forEach(function (e, i) { e.classList.toggle('on', !!sel && i < sel.c); });
    }
    consigne('Fabrique un rectangle de <b>' + ex.a + ' rangées</b> de <b>' + ex.b + ' cases</b> : touche sa dernière case.');
    bouton('Ça y est !', function () {
      if (!sel) { secouer(g); return; }
      if (sel.r === ex.a && sel.c === ex.b) { compter(); return; }
      rate();
      cases.forEach(function (k) { k.b.classList.toggle('fantome', k.r <= ex.a && k.c <= ex.b); });
      if (sel.r === ex.b && sel.c === ex.a) aide('Tu as fait <b>' + ex.b + ' rangées</b> de ' + ex.a + '. Il y a autant de cases, mais une rangée va de gauche à droite : il en faut <b>' + ex.a + '</b>.');
      else aide('Une rangée va de gauche à droite. Il en faut <b>' + ex.a + '</b>, avec <b>' + ex.b + ' cases</b> dans chacune : suis les pointillés.');
      pause(700);
    });
    function compter() {
      J.phase = 1; g.classList.add('fige'); aideEl.hidden = true; son.ok();
      vue.appendChild(cree('div', 'equation', '<b>' + ex.a + '</b> fois <b>' + ex.b + '</b> = ' + TROU));
      consigne('<b>' + ex.a + '</b> rangées de <b>' + ex.b + '</b> : combien de cases en tout ?');
      attendre(ex.rep, function () {
        g.querySelectorAll('.cumul').forEach(function (e, i) { if (i < ex.a) { e.textContent = i === ex.a - 1 ? '?' : (i + 1) * ex.b; e.style.animationDelay = (CALME.matches ? 0 : i * 200) + 'ms'; e.classList.add('vu'); } });
        aide('Compte rangée par rangée, de <b>' + ex.b + '</b> en <b>' + ex.b + '</b>.');
        return ex.a * 200 + 300;
      });
    }
  };

  // 7 ans — a × b, avec le rectangle pour appui (visible, ou caché derrière « Voir le rectangle »)
  SCENES.fois = function (ex) {
    vue.className = 's-fois';
    vue.innerHTML = equation('<b>' + ex.a + '</b> × <b>' + ex.b + '</b> = ' + TROU) + '<div class="appui"></div>';
    var appui = vue.querySelector('.appui');
    if (ex.vue) appui.innerHTML = rectangle(ex.a, ex.b);
    else {
      var ind = cree('button', 'indice', 'Voir le rectangle');
      ind.addEventListener('click', function () { if (J.fini) return; J.indice = true; appui.innerHTML = rectangle(ex.a, ex.b); son.clic(); });
      appui.appendChild(ind);
    }
    consigne(ex.vue ? '<b>' + ex.a + ' fois ' + ex.b + '</b> : ' + ex.a + ' rangées de ' + ex.b + ' cases. Combien de cases ?' : 'Combien font <b>' + ex.a + ' × ' + ex.b + '</b> ?');
    attendre(ex.rep, function () {
      J.indice = true;
      var coupe = ex.a > 5;
      appui.innerHTML = rectangle(ex.a, ex.b, { cumul: true, coupe: coupe });
      if (coupe) aide('Coupe le rectangle : <b>5 × ' + ex.b + ' = ' + 5 * ex.b + '</b>, et encore <b>' + (ex.a - 5) + ' × ' + ex.b + ' = ' + (ex.a - 5) * ex.b + '</b>. Ajoute les deux.');
      else aide('Compte de <b>' + ex.b + '</b> en <b>' + ex.b + '</b>, une rangée après l’autre.');
      return ex.a * 180 + 300;
    });
  };

  // 7 ans — la table de 5 sur l'horloge
  SCENES.horloge = function (ex) {
    vue.className = 's-horloge';
    vue.innerHTML = D.horloge(ex.k) + equation('<b>' + ex.k + '</b> × <b>5</b> = ' + TROU);
    consigne('La grande aiguille montre le <b>' + ex.k + '</b>. D’un nombre au suivant, il y a <b>5 minutes</b> : combien de minutes ?');
    attendre(ex.rep, function () {
      vue.querySelectorAll('.minute').forEach(function (m) {
        var i = +m.dataset.i;
        if (i > ex.k) return;
        if (i === ex.k) m.querySelector('text').textContent = '?';
        m.style.animationDelay = (CALME.matches ? 0 : (i - 1) * 200) + 'ms'; m.classList.add('vu');
      });
      aide('Suis les nombres de l’horloge en comptant de <b>5 en 5</b> : 5, 10, 15…');
      return ex.k * 200 + 300;
    });
  };

  // 7 ans — on tourne le rectangle : a × b = b × a
  SCENES.tourne = function (ex) {
    vue.className = 's-tourne';
    vue.innerHTML = '<p class="su">Tu sais que <b>' + ex.a + ' × ' + ex.b + ' = ' + ex.p + '</b></p><div class="pivot" style="--m:' + Math.max(ex.a, ex.b) + '">' + rectangle(ex.a, ex.b) + '</div>' + equation('<b>' + ex.b + '</b> × <b>' + ex.a + '</b> = ' + TROU);
    var pivot = vue.querySelector('.pivot'), ind = cree('button', 'indice', 'Tourner le rectangle');
    ind.addEventListener('click', function () { pivot.classList.toggle('tourne'); son.clic(); });
    vue.insertBefore(ind, vue.querySelector('.equation'));
    apres(900, function () { pivot.classList.add('tourne'); });
    consigne('Le rectangle tourne : ses <b>' + ex.a + ' rangées de ' + ex.b + '</b> deviennent <b>' + ex.b + ' rangées de ' + ex.a + '</b>. Combien de cases maintenant ?');
    attendre(ex.rep, function () {
      aide('C’est le <b>même</b> rectangle : en tournant, il ne gagne ni ne perd aucune case. Regarde ce que tu sais déjà.');
      return 0;
    });
  };
  SCENES.egal = function (ex) {
    vue.className = 's-egal';
    vue.innerHTML = equation('<b>' + ex.a + '</b> × <b>' + ex.b + '</b> = <b>' + ex.b + '</b> × ' + TROU) + '<div class="deux"><span>' + rectangle(ex.a, ex.b) + '<em>' + ex.a + ' rangées de ' + ex.b + '</em></span><b>=</b><span>' + rectangle(ex.b, ex.a) + '<em>' + ex.b + ' rangées de …</em></span></div>';
    consigne('Le même rectangle, tourné. Quel nombre manque ?');
    attendre(ex.rep, function () {
      aide('À droite, compte les cases d’<b>une rangée</b> : on a seulement échangé les deux nombres.');
      vue.querySelector('.deux span:last-child .rangee').classList.add('montre');
      return 0;
    });
  };

  // 7 ans — multiplication à trous
  SCENES.trou = function (ex) {
    vue.className = 's-trou';
    var b = ex.rep;
    vue.innerHTML = equation(ex.pos === 2 ? '<b>' + ex.a + '</b> × ' + TROU + ' = <b>' + ex.p + '</b>' : TROU + ' × <b>' + ex.a + '</b> = <b>' + ex.p + '</b>') +
      '<div class="appui"><div class="mystere"><span class="colonne">' + fois('<i></i>', ex.a) + '</span><span class="pts">+ … +</span><span class="colonne">' + fois('<i></i>', ex.a) + '</span><em>= ' + ex.p + ' cases</em></div></div>';
    consigne('Des paquets de <b>' + ex.a + '</b> : combien en faut-il pour arriver à <b>' + ex.p + '</b> ?');
    attendre(ex.rep, function () {
      vue.querySelector('.appui').innerHTML = colonnes(ex.a, b);
      aide('Compte de <b>' + ex.a + '</b> en <b>' + ex.a + '</b> jusqu’à <b>' + ex.p + '</b> : combien de paquets ?');
      return b * 220 + 300;
    });
  };

  // 7 ans — la table de 9 avec les dix doigts
  SCENES.doigts = function (ex) {
    vue.className = 's-doigts';
    var mains = cree('div', 'mains'), doigts = [];
    for (var m = 0; m < 2; m++) {
      var main = cree('div', 'main');
      for (var d = 1; d <= 5; d++) (function (n, d) {
        var b = cree('button', 'doigt d' + d, '<span></span><b>' + n + '</b>');
        b.setAttribute('aria-label', 'doigt ' + n);
        b.addEventListener('click', function () {
          if (J.bloque || J.fini || J.phase) return;
          if (n !== ex.k) {
            rate(); secouer(b); mains.classList.add('numeros');
            aide('Compte les doigts <b>depuis la gauche</b> : 1, 2, 3… et baisse le numéro <b>' + ex.k + '</b>.');
            pause(700); return;
          }
          J.phase = 1; b.classList.add('baisse'); son.pose(n); mains.classList.add('numeros');
          doigts.forEach(function (x, i) { if (i + 1 < n) x.classList.add('diz'); if (i + 1 > n) x.classList.add('uni'); });
          aideEl.hidden = true;
          vue.querySelector('.equation').hidden = false;
          consigne('Avant le doigt baissé : les <b class="diz">dizaines</b>. Après : les <b class="uni">unités</b>. Combien font <b>9 × ' + ex.k + '</b> ?');
          attendre(ex.rep, function () {
            aide('<b class="diz">' + ex.dizaines + '</b> doigt' + (ex.dizaines > 1 ? 's' : '') + ' avant : <b class="diz">' + ex.dizaines + ' dizaine' + (ex.dizaines > 1 ? 's' : '') + '</b>. <b class="uni">' + ex.unites + '</b> après : <b class="uni">' + ex.unites + ' unité' + (ex.unites > 1 ? 's' : '') + '</b>. Écris les deux chiffres.');
            return 0;
          });
        });
        doigts.push(b); main.appendChild(b);
      })(m * 5 + d, m ? d : 6 - d);
      main.appendChild(cree('span', 'paume'));
      mains.appendChild(main);
    }
    vue.appendChild(mains);
    var e = cree('div', 'equation', '<b>9</b> × <b>' + ex.k + '</b> = ' + TROU); e.hidden = true; vue.appendChild(e);
    consigne('L’astuce du <b>9 × ' + ex.k + '</b> : baisse le doigt numéro <b>' + ex.k + '</b>, en comptant depuis la gauche.');
    sansReponse();
  };

  // 7 ans — premières divisions : partager
  SCENES.division = function (ex) {
    vue.className = 's-division';
    var petit = ex.total <= 30;
    vue.innerHTML = equation('<b>' + ex.total + '</b> ÷ <b>' + ex.parts + '</b> = ' + TROU) + '<div class="appui">' +
      (petit ? '<div class="tas">' + fois(D.ic('cristal'), ex.total) + '</div>' : '') + '<div class="pots" style="--n:' + ex.parts + '">' + fois('<span class="pot">' + D.fiole() + '</span>', ex.parts) + '</div></div>' +
      '<p class="sous">C’est chercher <b>' + ex.parts + ' × ? = ' + ex.total + '</b></p>';
    consigne('<b>' + ex.total + '</b> cristaux à partager entre <b>' + ex.parts + '</b> fioles, pareil dans chacune. Combien par fiole ?');
    attendre(ex.rep, function () {
      vue.querySelector('.appui').innerHTML = colonnes(ex.parts, ex.rep);
      aide('À chaque tour, on donne <b>1</b> cristal à chacune des ' + ex.parts + ' fioles. Combien de tours pour donner les <b>' + ex.total + '</b> ?');
      return ex.rep * 220 + 300;
    });
  };

  // 9 ans et plus — les grandes potions : le calcul écrit, un dessin des morceaux (tout de suite dans les premiers exercices, sinon après une erreur)
  // morceaux : [[écrit, résultat, part de la largeur]…] ; les résultats ne se montrent qu'avec l'aide.
  function morceaux(l, montre) { return '<div class="aire">' + l.map(function (m) { return '<span style="flex:' + m[2] + '"><b>' + m[0] + '</b>' + (montre ? '<i>' + m[1] + '</i>' : '') + '</span>'; }).join('') + '</div>'; }
  // le rectangle à l'échelle, carreau par carreau, coupé en deux : haut rangées de (d + u) carreaux. Il reste là tout le temps : il montre où couper, pas le résultat.
  function rectangle(haut, d, u) {
    function part(n, c) { return '<span class="' + c + '" style="flex:' + n + ';--c:' + n + '"><b>' + n + '</b></span>'; }
    var nom = 'Un rectangle de ' + haut + ' sur ' + (d + u) + ', coupé en deux : ' + d + ' et ' + u;
    return '<div class="plan" role="img" aria-label="' + nom + '" style="--l:' + haut + ';--t:' + (d + u) + '"><em>' + haut + '</em><div>' + part(d, 'un') + part(u, 'deux') + '</div></div>';
  }
  function dec(d) { return Math.floor(d / 10) + ',' + d % 10; }      // des dixièmes : 25 → 2,5
  function grande(ex, calcul, question, l, texte, plan) {
    vue.className = 's-grande';
    vue.innerHTML = equation(calcul + ' = ' + TROU) + '<div class="appui">' + (plan || '') + (l && J.etoiles < 2 && !J.erreur ? morceaux(l) : '') + '</div>';
    consigne(question);
    attendre(ex.rep, function () { if (l) vue.querySelector('.appui').innerHTML = (plan || '') + morceaux(l, true); aide(texte); return 900; });
  }
  SCENES.dizaines = function (ex) {
    var d = ex.b / 10;
    grande(ex, '<b>' + ex.a + '</b> × <b>' + ex.b + '</b>', 'Combien font <b>' + ex.a + ' × ' + ex.b + '</b> ? ' + ex.b + ', c’est ' + d + ' dizaines.', [[ex.a + ' × ' + d + ' dizaines', ex.a * d + ' dizaines', 1]],
      '<b>' + ex.a + ' × ' + d + ' = ' + ex.a * d + '</b>, et ce sont des dizaines : écris un zéro à droite.');
  };
  SCENES.coupe = function (ex) {
    var d = Math.floor(ex.a / 10) * 10, u = ex.a - d;
    grande(ex, '<b>' + ex.a + '</b> × <b>' + ex.b + '</b>', 'Combien font <b>' + ex.a + ' × ' + ex.b + '</b> ? Coupe le ' + ex.a + ' : <b>' + d + '</b> et <b>' + u + '</b>.', [[d + ' × ' + ex.b, d * ex.b, 5], [u + ' × ' + ex.b, u * ex.b, 3]],
      '<b>' + d + ' × ' + ex.b + ' = ' + d * ex.b + '</b> et <b>' + u + ' × ' + ex.b + ' = ' + u * ex.b + '</b>. Ajoute les deux morceaux.', rectangle(ex.b, d, u));
  };
  SCENES.deux = function (ex) {
    var d = Math.floor(ex.b / 10) * 10, u = ex.b - d;
    grande(ex, '<b>' + ex.a + '</b> × <b>' + ex.b + '</b>', 'Combien font <b>' + ex.a + ' × ' + ex.b + '</b> ? Coupe le ' + ex.b + ' : <b>' + d + '</b> et <b>' + u + '</b>.', [[ex.a + ' × ' + d, ex.a * d, 5], [ex.a + ' × ' + u, ex.a * u, 3]],
      '<b>' + ex.a + ' × ' + d + ' = ' + ex.a * d + '</b> et <b>' + ex.a + ' × ' + u + ' = ' + ex.a * u + '</b>. Ajoute les deux morceaux.', rectangle(ex.a, d, u));
  };
  SCENES.virgule = function (ex) {
    grande(ex, '<b>' + dec(ex.d) + '</b> × <b>' + ex.b + '</b>', 'Combien font <b>' + dec(ex.d) + ' × ' + ex.b + '</b> ?', null,
      '<b>' + dec(ex.d) + '</b>, c’est <b>' + ex.d + ' dixièmes</b>. ' + (ex.b === 10 ? 'Dix fois un dixième, ça fait 1 : combien font ' + ex.d + ' fois 1 ?' : 'Cent fois un dixième, ça fait 10 : combien font ' + ex.d + ' fois 10 ?'));
  };
  SCENES.priorite = function (ex) {
    var x = ex.par ? ex.a + ex.b : ex.b * ex.c, fait = ex.par ? ex.a + ' + ' + ex.b : ex.b + ' × ' + ex.c;
    grande(ex, ex.par ? '(<b>' + ex.a + '</b> + <b>' + ex.b + '</b>) × <b>' + ex.c + '</b>' : '<b>' + ex.a + '</b> + <b>' + ex.b + '</b> × <b>' + ex.c + '</b>', ex.par ? 'On calcule d’abord ce qui est <b>entre parenthèses</b>.' : 'On calcule d’abord <b>la multiplication</b>.', null,
      'D’abord <b>' + fait + ' = ' + x + '</b>. Ensuite <b>' + (ex.par ? x + ' × ' + ex.c : ex.a + ' + ' + x) + '</b>.');
  };
  SCENES.reste = function (ex) {
    vue.className = 's-division s-reste';
    var le = ex.quoi === 'reste';
    vue.innerHTML = equation('<b>' + ex.total + '</b> = <b>' + ex.parts + '</b> × ' + (le ? '<b>' + ex.q + '</b> + ' + TROU : TROU + ' + <b>…</b>')) + '<div class="appui"></div>';
    consigne('<b>' + ex.total + '</b> cristaux, <b>' + ex.parts + '</b> par fiole. ' + (le ? 'On remplit <b>' + ex.q + '</b> fioles. Combien de cristaux <b>restent</b> ?' : 'Combien de fioles <b>pleines</b> ?'));
    attendre(ex.rep, function () {
      if (le) aide('Dans les fioles : <b>' + ex.parts + ' × ' + ex.q + ' = ' + ex.parts * ex.q + '</b>. Combien de cristaux de ' + ex.parts * ex.q + ' à ' + ex.total + ' ?');
      else { vue.querySelector('.appui').innerHTML = colonnes(ex.parts, ex.q); aide('Compte de <b>' + ex.parts + '</b> en <b>' + ex.parts + '</b> sans dépasser <b>' + ex.total + '</b> : combien de fioles pleines ?'); }
      return le ? 600 : ex.q * 220 + 300;
    });
  };

  // ---------- une marche par année d'école (K52) : du CP au CM2 ----------
  // Un nombre comme on l'écrit : 4 700 (espace insécable), 2,5
  function fmt(n) { var p = String(n).split('.'); return p[0].replace(/\B(?=(\d{3})+$)/g, '\u00a0') + (p[1] ? ',' + p[1] : ''); }
  // CP : le double, dans des boîtes de dix
  SCENES.dbl = function (ex) {
    vue.className = 's-dbl';
    var cadre = '';
    for (var k = 0; k < ex.n; k += 10) { cadre += '<span class="cadre10">'; for (var i = 0; i < 10; i++) cadre += '<i' + (k + i < ex.n ? ' class="plein"' : '') + '></i>'; cadre += '</span>'; }
    vue.innerHTML = '<div class="jumeaux"><span class="jumeau">' + cadre + '</span><span class="jumeau">' + cadre + '</span></div>' + equation('<b>' + ex.n + '</b> + <b>' + ex.n + '</b> = ' + TROU);
    consigne('<b>' + ex.n + '</b> et encore <b>' + ex.n + '</b> : ça fait combien ?', ex.n + ' et encore ' + ex.n + '. Ça fait combien ?');
    attendre(ex.rep, function () {
      var n = ex.n, d = n >= 10 ? 10 : 5, u = n % d;
      if (n < 5) aide('Compte <b>toutes</b> les cases pleines, des deux côtés.');
      else if (!u || n === 20) aide(n === 5 ? 'Cinq et cinq : une main, et encore une main. Compte tes doigts.' : 'Une boîte pleine, c’est <b>10</b>. Compte les boîtes pleines, de 10 en 10.');
      else aide('<b>' + d + '</b> et <b>' + d + '</b>, ça fait <b>' + 2 * d + '</b>. Il reste <b>' + u + '</b> et <b>' + u + '</b> : ajoute-les.');
      vue.querySelectorAll('.jumeau').forEach(function (j) { [].forEach.call(j.querySelectorAll('.plein'), function (c, i) { c.classList.toggle('reste', n > 5 && n < 20 && i >= d); }); });
      return 1400;
    });
  };
  // CP : donner un à chacun, et recommencer ; la moitié, c'est partager entre deux
  SCENES.part = function (ex) {
    vue.className = 's-donne';
    var tas = cree('div', 'tas', fois('<span class="part">' + D.ic(ex.ing) + '</span>', ex.total)), gens = cree('div', 'gens'), plats = [], b = cree('button', 'indice tour', 'Un pour chacun');
    for (var i = 0; i < ex.parts; i++) { var g = cree('div', 'gen', D.hibou(i) + '<span class="assiette"></span>'); gens.appendChild(g); plats.push(g.querySelector('.assiette')); }
    function tour() { if (!tas.children.length) return false; plats.forEach(function (a) { voler(tas.lastElementChild, a); }); if (!tas.children.length) b.disabled = true; return true; }
    b.addEventListener('click', function () { if (J.bloque || J.fini) return; if (tour()) son.pose(plats[0].children.length); });
    vue.appendChild(tas); vue.appendChild(b); vue.appendChild(gens); vue.appendChild(cree('div', 'equation petit', TROU));
    var x = '<b>' + ex.total + '</b> ' + nom(ex.ing, ex.total);
    if (ex.moitie) consigne('La <b>moitié</b> de ' + ex.total + ' : deux hiboux partagent ' + x + '. Combien pour chacun ?');
    else consigne('<b>' + ex.parts + '</b> hiboux partagent ' + x + '. Combien pour chacun ?');
    attendre(ex.rep, function () { while (tour()); aide('Tout est partagé. Compte ce qu’a <b>un seul</b> hibou.'); plats[0].parentNode.classList.add('montre'); return 900; });
  };
  // CP : remplir des bocaux pareils, et compter les bocaux
  SCENES.paquets = function (ex) {
    vue.className = 's-bocaux';
    var tas = cree('div', 'tas', fois('<span class="part">' + D.ic(ex.ing) + '</span>', ex.total)), rang = cree('div', 'rayon'), b = cree('button', 'indice tour', 'Remplir un bocal');
    function remplir() { if (!tas.children.length) return false; var p = cree('div', 'paquet'); rang.appendChild(p); for (var i = 0; i < ex.parts; i++) voler(tas.lastElementChild, p); if (!tas.children.length) b.disabled = true; return true; }
    b.addEventListener('click', function () { if (J.bloque || J.fini) return; if (remplir()) son.pose(rang.children.length); });
    vue.appendChild(tas); vue.appendChild(b); vue.appendChild(rang); vue.appendChild(cree('div', 'equation petit', TROU));
    consigne('<b>' + ex.total + '</b> ' + nom(ex.ing, ex.total) + '. Mets-en <b>' + ex.parts + '</b> dans chaque bocal. Combien de bocaux ?');
    attendre(ex.rep, function () { while (remplir()); aide('Tout est rangé. Compte les <b>bocaux</b>.'); return numeroter(rang.children); });
  };
  // CP : continuer la suite
  SCENES.suite = function (ex) {
    vue.className = 's-suite';
    var s = ''; for (var k = 2; k >= 0; k--) s += '<b class="dalle">' + ex.pas * (ex.n - k) + '</b>';
    vue.innerHTML = '<div class="dalles">' + s + TROU + '</div>';
    consigne('On compte de <b>' + ex.pas + ' en ' + ex.pas + '</b>. Quel nombre vient après <b>' + ex.pas * ex.n + '</b> ?');
    attendre(ex.rep, function () { aide('De <b>' + ex.pas * (ex.n - 1) + '</b> à <b>' + ex.pas * ex.n + '</b>, on a ajouté <b>' + ex.pas + '</b>. Ajoute encore <b>' + ex.pas + '</b>.'); return 900; });
  };
  // CE1 : quelle écriture dit le dessin ?
  SCENES.signe = function (ex) {
    vue.className = 's-groupes s-signe';
    var s = '<div class="pots" style="--n:' + ex.a + '">';
    for (var i = 0; i < ex.a; i++) s += '<span class="pot" style="--b:' + POTIONS[i % 12] + '">' + D.fiole() + grille3(ex.b, D.ic('bulle')) + '</span>';
    vue.innerHTML = s + '</div>' + equation('<b>' + ex.a + '</b> × <b>' + ex.b + '</b> = ' + TROU);
    var ligne = vue.querySelector('.equation'); ligne.hidden = true;
    consigne('Quelle écriture dit combien il y a de bulles <b>en tout</b> ?');
    forme('ecritures');
    ex.ecrits.forEach(function (e) {
      var b = cree('button', 'ecriture', e.join(' ')), bon = e[1] === '×' && e[0] === ex.a; b.dataset.bon = bon ? 1 : 0;
      b.addEventListener('click', function () {
        if (J.bloque || J.fini || Date.now() - J.frais < 450 * J.rythme) return;
        if (bon) {      // la bonne écriture, puis le compte : choisir au hasard ne suffit pas
          aideEl.hidden = true; ligne.hidden = false; son.pose(2);
          consigne('Oui, <b>' + ex.a + ' × ' + ex.b + '</b> : ' + ex.a + ' fioles de ' + ex.b + '. Combien de bulles en tout ?');
          attendre(ex.rep, function () { aide('Compte de <b>' + ex.b + '</b> en <b>' + ex.b + '</b>, une fiole après l’autre.'); return 0; });
          return;
        }
        b.disabled = true; b.classList.add('non'); rate();
        if (e[1] === '+') aide('<b>' + ex.a + ' + ' + ex.b + '</b>, c’est seulement ' + ex.a + ' bulles et ' + ex.b + ' bulles. Ici, chaque fiole en a <b>' + ex.b + '</b>.');
        else aide('<b>' + e.join(' ') + '</b>, c’est ' + e[0] + ' fioles de ' + ex.b + '. Compte les fioles.');
        pause(1700);
      });
      zone.appendChild(b);
    });
    J.frais = Date.now();
  };
  // CE1 : les doubles et les moitiés qui servent souvent, et 25
  SCENES.usuel = function (ex) {
    var d = Math.floor(ex.b / 10) * 10, u = ex.b - d, dix = ex.b / 10;
    grande(ex, '<b>' + ex.a + '</b> × <b>' + ex.b + '</b>', 'Combien font <b>' + ex.a + ' × ' + ex.b + '</b> ?', null,
      ex.a === 3 ? '<b>2 × 25 = 50</b>. Ajoute encore <b>25</b>.' : ex.a === 4 ? '<b>2 × 25 = 50</b>. Quatre fois 25, c’est le double de <b>50</b>.'
      : u ? '<b>2 × ' + d + ' = ' + 2 * d + '</b> et <b>2 × ' + u + ' = ' + 2 * u + '</b>. Ajoute les deux morceaux.' : '<b>2 × ' + dix + ' = ' + 2 * dix + '</b>, et ce sont des dizaines : écris un zéro à droite.');
  };
  SCENES.demi = function (ex) {
    var d = ex.n / 10;
    grande(ex, 'La moitié de <b>' + ex.n + '</b>', 'Quelle est la moitié de <b>' + ex.n + '</b> ?', null,
      d % 2 ? 'Coupe <b>' + ex.n + '</b> en deux morceaux : la moitié de <b>' + (ex.n - 10) + '</b> est <b>' + (ex.n - 10) / 2 + '</b>, la moitié de <b>10</b> est <b>5</b>. Ajoute.' : '<b>' + ex.n + '</b>, c’est <b>' + d + '</b> dizaines. Combien de dizaines dans la moitié ?');
  };
  // fois ou divisé par 10, 100, 1 000 : chaque chiffre change de colonne. glisse : le nombre, puis le même décalé ; une case vide attend son zéro.
  var COLONNES = ['dizaines de mille', 'milliers', 'centaines', 'dizaines', 'unités'];
  function glisse(haut, bas, pas) {
    var n = Math.max(String(haut).length, String(bas).length), a = String(haut), s = '<div class="glisse" style="--n:' + n + '">', c, x, garde = String(Math.min(haut, bas)).length;
    for (c = 5 - n; c < 5; c++) s += '<em>' + COLONNES[c] + '</em>';
    for (c = 0; c < n; c++) { x = a.charAt(c - n + a.length); s += '<b>' + x + '</b>'; }
    for (c = 0; c < n; c++) { x = bas > haut ? (c < garde ? a.charAt(c) : '?') : c >= n - garde ? a.charAt(c - pas) : ''; s += '<b class="arrive' + (x === '?' ? ' zero' : '') + '">' + x + '</b>'; }
    return s + '</div>';
  }
  SCENES.f10 = SCENES.d10 = function (ex) {
    var f = ex.t === 'f10', z = String(ex.b).length - 1;
    vue.className = 's-grande';
    vue.innerHTML = equation('<b>' + fmt(ex.a) + '</b> ' + (f ? '×' : '÷') + ' <b>' + fmt(ex.b) + '</b> = ' + TROU) + '<div class="appui"></div>';
    consigne('Combien font <b>' + fmt(ex.a) + (f ? ' × ' : ' ÷ ') + fmt(ex.b) + '</b> ?');
    attendre(ex.rep, function () {
      vue.querySelector('.appui').innerHTML = glisse(ex.a, ex.rep, z);
      var n = fmt(ex.b), G = ' vers la gauche. On met un zéro dans chaque case vide.', D = ' vers la droite. Les zéros de la fin s’en vont.';
      aide(f ? z === 1 ? 'Fois ' + n + ' : chaque chiffre avance d’<b>une colonne</b>' + G : z === 2 ? 'Fois ' + n + ' : chaque chiffre avance de <b>deux colonnes</b>' + G : 'Fois ' + n + ' : chaque chiffre avance de <b>trois colonnes</b>' + G
        : z === 1 ? 'Divisé par ' + n + ' : chaque chiffre avance d’<b>une colonne</b>' + D : z === 2 ? 'Divisé par ' + n + ' : chaque chiffre avance de <b>deux colonnes</b>' + D : 'Divisé par ' + n + ' : chaque chiffre avance de <b>trois colonnes</b>' + D);
      return 1400;
    });
  };
  // CE2 : fois 4, fois 8, en doublant
  SCENES.x48 = function (ex) {
    var tours = ex.b === 4 ? 2 : 3, v = ex.a, l = [v];
    for (var i = 0; i < tours; i++) l.push(v *= 2);
    function chaine(montre) { return '<div class="chaine">' + l.map(function (n, i) { return (i ? '<i>× 2</i>' : '') + '<b>' + (!i || montre && i < tours ? n : '?') + '</b>'; }).join('') + '</div>'; }
    vue.className = 's-grande';
    vue.innerHTML = equation('<b>' + ex.a + '</b> × <b>' + ex.b + '</b> = ' + TROU) + '<div class="appui">' + chaine(false) + '</div>';
    consigne('Combien font <b>' + ex.a + ' × ' + ex.b + '</b> ? ' + (tours === 2 ? 'Fois 4, c’est doubler <b>deux fois</b>.' : 'Fois 8, c’est doubler <b>trois fois</b>.'));
    attendre(ex.rep, function () { vue.querySelector('.appui').innerHTML = chaine(true); aide('Le double de <b>' + l[tours - 1] + '</b>, c’est la réponse : double les dizaines, puis les unités.'); return 1200; });
  };
  // CM1, CM2 : toucher tous les multiples
  SCENES.multi = function (ex) {
    vue.className = 's-multi';
    var g = cree('div', 'jetons'), chiffres = ex.d === 3 && J.m === 5 || ex.d === 9 && J.m === 5;
    ex.l.forEach(function (n) { var b = cree('button', 'jeton', String(n)); b.dataset.v = n; b.setAttribute('aria-pressed', 'false'); b.addEventListener('click', function () { if (J.bloque || J.fini) return; var on = b.classList.toggle('pris'); b.setAttribute('aria-pressed', String(on)); son.clic(); }); g.appendChild(b); });
    vue.appendChild(g);
    if (chiffres) consigne('Touche tous les nombres <b>divisibles par ' + ex.d + '</b>. Une aide : ajoute les chiffres de chacun.');
    else consigne('Touche tous les <b>multiples de ' + ex.d + '</b>.');
    bouton('Ça y est !', function () {
      var pris = [].filter.call(g.children, function (b) { return b.classList.contains('pris'); }), faux = pris.filter(function (b) { return +b.dataset.v % ex.d; }), manque = ex.rep.length - (pris.length - faux.length), n, q, l;
      if (!pris.length) { secouer(g); return; }
      if (!faux.length && !manque) { reussi(); return; }
      rate();
      if (faux.length) {
        n = +faux[0].dataset.v; q = Math.floor(n / ex.d); l = String(n).split(''); faux.forEach(function (b) { secouer(b); b.classList.remove('pris'); b.setAttribute('aria-pressed', 'false'); });
        if (chiffres) aide('<b>' + l.join(' + ') + ' = ' + l.reduce(function (a, c) { return a + +c; }, 0) + '</b>, et ce n’est pas dans la table de <b>' + ex.d + '</b> : ' + n + ' n’est pas divisible par ' + ex.d + '.');
        else if (/^(2|5|10)$/.test(ex.d)) aide('<b>' + n + '</b> n’est pas un multiple de <b>' + ex.d + '</b> : ' + (ex.d === 2 ? 'il faut finir par 0, 2, 4, 6 ou 8.' : ex.d === 5 ? 'il faut finir par 0 ou 5.' : 'il faut finir par 0.'));
        else aide('<b>' + ex.d + ' × ' + q + ' = ' + ex.d * q + '</b>, et il reste <b>' + (n - ex.d * q) + '</b> pour aller à ' + n + ' : ce n’est pas un multiple de ' + ex.d + '.');
      } else aide(manque > 1 ? 'Ceux-là sont justes. Il en manque <b>' + manque + '</b> : cherche encore.' : 'Ceux-là sont justes. Il en manque <b>un</b> : cherche encore.');
      pause(1500);
    });
  };
  // CM1 : un grand nombre coupé en deux morceaux qui se partagent bien
  SCENES.grandiv = function (ex) {
    var d = Math.floor(ex.rep / 10) * 10, a = d * ex.parts, b = ex.total - a;
    grande(ex, '<b>' + ex.total + '</b> ÷ <b>' + ex.parts + '</b>', 'Combien font <b>' + ex.total + ' ÷ ' + ex.parts + '</b> ? Coupe le ' + ex.total + ' : <b>' + a + '</b> et <b>' + b + '</b>.', [[a + ' ÷ ' + ex.parts, d, 5], [b + ' ÷ ' + ex.parts, ex.rep - d, 3]],
      '<b>' + a + ' ÷ ' + ex.parts + ' = ' + d + '</b> et <b>' + b + ' ÷ ' + ex.parts + ' = ' + (ex.rep - d) + '</b>. Ajoute les deux morceaux.');
  };
  // CM1, CM2 : une multiplication qu'une ruse rend facile
  SCENES.ruse = function (ex) {
    var a = ex.a, d = Math.floor(a / 10), u = a % 10, c = '<b>' + a + '</b> × <b>' + fmt(ex.b) + '</b>', q = 'Combien font <b>' + a + ' × ' + fmt(ex.b) + '</b> ? ', dix = '<b>' + a + ' × 10 = ' + a * 10 + '</b>. ', t;
    if (ex.b === 5) { q += 'Fois 5, c’est <b>la moitié</b> de fois 10.'; t = dix + 'Prends la moitié.'; }
    else if (ex.b === 9) { q += 'Fois 9, c’est fois 10, <b>moins une fois</b>.'; t = dix + 'Enlève une fois <b>' + a + '</b>.'; }
    else if (ex.b === 11) { q += 'Fois 11, c’est fois 10, <b>et encore une fois</b>.'; t = dix + 'Ajoute encore une fois <b>' + a + '</b>.'; }
    else if (ex.b === 25) { q += 'Fois 25, c’est fois 100, <b>divisé par 4</b>.'; t = '<b>' + a + ' ÷ 4 = ' + a / 4 + '</b>. Et maintenant, fois <b>100</b>.'; }
    else if (ex.b === 50) { q += 'Fois 50, c’est <b>la moitié</b> de fois 100.'; t = '<b>' + a + ' ÷ 2 = ' + a / 2 + '</b>. Et maintenant, fois <b>100</b>.'; }
    else if (ex.b === 0.5) { q += 'Fois 0,5, c’est prendre <b>la moitié</b>.'; t = 'Coupe le ' + a + ' : la moitié de <b>' + d * 10 + '</b> est <b>' + d * 5 + '</b>, la moitié de <b>' + u + '</b> est <b>' + u / 2 + '</b>. Ajoute.'; }
    else { q += 'Fois 0,1, c’est prendre <b>un dixième</b>.'; t = 'Partage ' + a + ' en dix : les <b>' + d + '</b> dizaines deviennent des unités, les <b>' + u + '</b> unités deviennent des <b>dixièmes</b>.'; }
    grande(ex, c, q, null, t);
  };
  // CM2 : un nombre à virgule fois un entier, et la division qui continue après la virgule
  SCENES.dfois = function (ex) {
    var e = Math.floor(ex.d / 10), x = ex.d % 10, b = ex.b;
    grande(ex, '<b>' + dec(ex.d) + '</b> × <b>' + b + '</b>', 'Combien font <b>' + dec(ex.d) + ' × ' + b + '</b> ?', [[e + ' × ' + b, e * b, 5], ['0,' + x + ' × ' + b, fmt(x * b / 10), 4]],
      '<b>' + e + ' × ' + b + ' = ' + e * b + '</b> et <b>0,' + x + ' × ' + b + ' = ' + fmt(x * b / 10) + '</b>. Ajoute les deux morceaux.');
  };
  SCENES.ddiv = function (ex) {
    var q = Math.floor(ex.total / ex.parts), s = ex.total - q * ex.parts, cent = s * 10 % ex.parts;
    grande(ex, '<b>' + ex.total + '</b> ÷ <b>' + ex.parts + '</b>', 'Combien font <b>' + ex.total + ' ÷ ' + ex.parts + '</b> ? La réponse a une <b>virgule</b>.', null,
      '<b>' + ex.parts + ' × ' + q + ' = ' + q * ex.parts + '</b>. Il reste <b>' + s + '</b>, c’est ' + (cent ? '<b>' + s * 100 + ' centièmes</b>' : '<b>' + s * 10 + ' dixièmes</b>') + '. Partage-les aussi en <b>' + ex.parts + '</b>.');
  };
  // les petites histoires. barre : des cases pareilles, avec le total au bout ; c'est le dessin qui aide à choisir l'opération
  function barre(nomB, cases, total, plus) {
    return '<div class="barre">' + (nomB ? '<em>' + nomB + '</em>' : '') + '<span class="cases">' + cases.map(function (c) { return '<i>' + c + '</i>'; }).join('') + (plus ? '<i class="plus">' + plus + '</i>' : '') + '</span>' + (total ? '<b>' + total + '</b>' : '') + '</div>';
  }
  function repete(x, n) { var l = []; while (n-- > 0) l.push(x); return l; }
  function dessinPb(x) {
    switch (x.g) {
      case 'fois': return barre('', repete(x.b, x.a), '= ?');
      case 'parts': return barre('', repete('?', x.parts), '= ' + x.total);
      case 'groupe': return barre('', repete(x.parts, x.rep), '= ' + x.total);
      case 'plus': return barre('Mirette', [x.a], '') + barre('Le hibou', repete(x.a, x.b), '= ?');
      case 'moins': return barre('Mirette', repete('?', x.parts), '= ' + x.total) + barre('Le hibou', ['?'], '');
      case 'deux': return barre('', repete(x.b, x.a), x.h ? '= ' + x.a * x.b : '= ?', x.h ? '' : x.c);
      case 'prop': return barre('', repete('?', x.n), '= ' + x.total) + barre('', repete('?', x.a), '= ?');
    }
    return barre('', repete(x.parts, x.q), '', x.s);
  }
  var HISTOIRES = {
    fois: [function (x) { return 'Il y a <b>' + x.a + '</b> étagères, et <b>' + x.b + '</b> fioles sur chacune. Combien de fioles en tout ?'; },
      function (x) { return 'Mirette fait <b>' + x.a + '</b> sauts. À chaque saut, elle avance de <b>' + x.b + '</b> cases. De combien de cases avance-t-elle en tout ?'; },
      function (x) { return '<b>' + x.a + '</b> hiboux mangent chacun <b>' + x.b + '</b> biscuits. Combien de biscuits sont mangés ?'; }],
    parts: [function (x) { return '<b>' + x.parts + '</b> hiboux partagent <b>' + x.total + '</b> baies, pareil pour chacun. Combien de baies pour un hibou ?'; },
      function (x) { return 'On range <b>' + x.total + '</b> fioles sur <b>' + x.parts + '</b> étagères, autant sur chacune. Combien de fioles sur une étagère ?'; }],
    groupe: [function (x) { return 'On met <b>' + x.total + '</b> baies en bocaux, <b>' + x.parts + '</b> dans chaque bocal. Combien de bocaux ?'; },
      function (x) { return 'Il faut <b>' + x.parts + '</b> plumes pour une potion. Mirette a <b>' + x.total + '</b> plumes. Combien de potions peut-elle faire ?'; }],
    plus: [function (x) { return 'Mirette a <b>' + x.a + '</b> cristaux. Le hibou en a <b>' + x.b + ' fois plus</b>. Combien de cristaux a le hibou ?'; }],
    moins: [function (x) { return 'Mirette a <b>' + x.total + '</b> cristaux. Le hibou en a <b>' + x.parts + ' fois moins</b>. Combien de cristaux a le hibou ?'; }],
    deux: [function (x) { return 'Mirette a <b>' + x.a + '</b> bocaux de <b>' + x.b + '</b> baies, et encore <b>' + x.c + '</b> baies dans sa main. Combien de baies en tout ?'; },
      function (x) { return 'Mirette a <b>' + x.a + '</b> bocaux de <b>' + x.b + '</b> baies. Elle en utilise <b>' + x.c + '</b>. Combien de baies lui reste-t-il ?'; }],
    tous: [function (x) { return '<b>' + x.total + '</b> enfants traversent la mare. Une barque porte <b>' + x.parts + '</b> enfants. Combien de barques faut-il pour que tout le monde traverse en même temps ?'; }],
    pleins: [function (x) { return 'Il faut <b>' + x.parts + '</b> baies pour une potion. Mirette a <b>' + x.total + '</b> baies. Combien de potions peut-elle finir ?'; }],
    dehors: [function (x) { return 'On range <b>' + x.total + '</b> fioles dans des boîtes de <b>' + x.parts + '</b>. On remplit le plus de boîtes possible. Combien de fioles ne sont pas dans une boîte pleine ?'; }],
    prop: [function (x) { return 'Pour <b>' + x.n + '</b> potions pareilles, il faut <b>' + x.total + '</b> baies. Combien de baies pour <b>' + x.a + '</b> potions ?'; }]
  };
  function aidePb(x) {
    var t = x.parts * x.q;
    switch (x.g) {
      case 'fois': return 'C’est <b>' + x.a + ' fois ' + x.b + '</b> : calcule <b>' + x.a + ' × ' + x.b + '</b>.';
      case 'parts': return 'On coupe <b>' + x.total + '</b> en <b>' + x.parts + '</b> parts pareilles. Cherche <b>' + x.parts + ' × ? = ' + x.total + '</b>.';
      case 'groupe': return 'Compte de <b>' + x.parts + '</b> en <b>' + x.parts + '</b> jusqu’à <b>' + x.total + '</b> : combien de paquets ?';
      case 'plus': return 'Le hibou a <b>' + x.b + '</b> fois les cristaux de Mirette : calcule <b>' + x.b + ' × ' + x.a + '</b>.';
      case 'moins': return 'Coupe les cristaux de Mirette en <b>' + x.parts + '</b> parts pareilles. Le hibou en a une seule : calcule <b>' + x.total + ' ÷ ' + x.parts + '</b>.';
      case 'deux': return 'D’abord <b>' + x.a + ' × ' + x.b + ' = ' + x.a * x.b + '</b>. Ensuite <b>' + x.a * x.b + (x.h ? ' − ' : ' + ') + x.c + '</b>.';
      case 'tous': return 'Les barques pleines portent <b>' + t + '</b> enfants. Ceux qui restent doivent traverser aussi.';
      case 'pleins': return 'Compte les groupes de <b>' + x.parts + '</b>. Ce qui reste ne suffit pas pour faire une potion de plus.';
      case 'dehors': return 'Dans les boîtes pleines, il y a <b>' + t + '</b> fioles. Combien de <b>' + t + '</b> à <b>' + x.total + '</b> ?';
    }
    return 'Pour une seule potion : <b>' + x.total + ' ÷ ' + x.n + ' = ' + x.u + '</b>. Et pour <b>' + x.a + '</b> potions : <b>' + x.a + ' × ' + x.u + '</b>.';
  }
  SCENES.pb = function (ex) {
    vue.className = 's-pb';
    var tot = /^(fois|parts|plus|moins|deux|prop)$/.test(ex.g) && J.etoiles < 2;      // le dessin est là au début, puis seulement après une erreur
    var nommees = /^(plus|moins|prop)$/.test(ex.g) ? ' nommees' : '';
    vue.innerHTML = '<div class="appui barres' + nommees + '">' + (tot ? dessinPb(ex) : '<span class="acteurs">' + D.mirette() + D.hibou(1) + '</span>') + '</div>' + equation(TROU);
    consigne(HISTOIRES[ex.g][ex.h](ex));
    attendre(ex.rep, function () { vue.querySelector('.appui').innerHTML = dessinPb(ex); aide(aidePb(ex)); return 1600; });
  };

  // ---------- le déroulement ----------
  // Ce qu'on retient de l'exercice réussi : Mirette le dit à la place de la consigne (à voix haute à 4 ans). [écrit, dit]
  function bilan(ex) {
    var a = ex.a, b = ex.b, r = ex.rep, pl = function (n, mot) { return n + ' ' + mot + (n > 1 ? 's' : ''); };
    switch (ex.t) {
      case 'mettre': return ['Oui ! <b>' + ex.n + '</b> ' + nom(ex.ing, ex.n) + '.', 'Oui ! ' + maj(nb(ex.n, ex.ing)) + ' ' + nom(ex.ing, ex.n) + '.'];
      case 'autant': return ['Oui ! <b>' + ex.n + '</b> et <b>' + ex.n + '</b> : il y en a <b>autant</b>.'];
      case 'combien': return ['Oui ! Il y a <b>' + ex.n + '</b> ' + nom(ex.ing, ex.n) + '.'];
      case 'plusun': return ['Oui ! <b>' + ex.n + '</b> et encore <b>1</b>, ça fait <b>' + r + '</b>.', 'Oui ! ' + maj(nb(ex.n, ex.ing)) + ' et encore ' + un(ex.ing) + ', ça fait ' + r + '.'];
      case 'paires': return ['Oui ! <b>' + ex.p + '</b> paires, ça fait <b>' + r + '</b> chaussettes.'];
      case 'double': return ['Oui ! <b>' + ex.n + '</b> et <b>' + ex.n + '</b>, ça fait <b>' + r + '</b>.'];
      case 'sauts': return ['Oui ! De 2 en 2 : <b>' + r.join(', ') + '</b>.'];
      case 'partage': return ['Oui ! <b>' + ex.total + '</b> biscuits pour <b>' + ex.parts + '</b> hiboux : <b>' + r + '</b> chacun.'];
      case 'groupes': return [a + ' fois ' + b + ', ça fait <b>' + r + '</b>.'];
      case 'rect': return [a + ' rangées de ' + b + ', ça fait <b>' + r + '</b> cases.'];
      case 'fois': return ['À retenir : <b>' + a + ' × ' + b + ' = ' + r + '</b>.'];
      case 'horloge': return ['La grande aiguille sur le ' + ex.k + ' : <b>' + ex.k + ' × 5 = ' + r + '</b> minutes.'];
      case 'tourne': return ['<b>' + b + ' × ' + a + ' = ' + a + ' × ' + b + ' = ' + r + '</b> : on peut échanger les deux nombres.'];
      case 'egal': return ['<b>' + a + ' × ' + b + ' = ' + b + ' × ' + a + '</b> : on peut échanger les deux nombres.'];
      case 'trou': return [(ex.pos === 2 ? '<b>' + a + ' × ' + r + ' = ' + ex.p + '</b>, comme <b>' + r + ' × ' + a + '</b>' : '<b>' + r + ' × ' + a + ' = ' + ex.p + '</b>') + ' : ' + r + ' paquets de ' + a + '.'];
      case 'doigts': return ['<b>9 × ' + ex.k + ' = ' + r + '</b> : ' + pl(ex.dizaines, 'dizaine') + ' et ' + pl(ex.unites, 'unité') + '.'];
      case 'division': return ['<b>' + ex.total + ' ÷ ' + ex.parts + ' = ' + r + '</b>, car <b>' + ex.parts + ' × ' + r + ' = ' + ex.total + '</b>.'];
      case 'dbl': return ['Le double de ' + ex.n + ', c’est <b>' + r + '</b>.'];
      case 'demi': return ['La moitié de ' + ex.n + ', c’est <b>' + r + '</b>.'];
      case 'part': return ex.moitie ? ['La moitié de ' + ex.total + ', c’est <b>' + r + '</b>.'] : [ex.total + ' partagé en ' + ex.parts + ' : <b>' + r + '</b> pour chacun.'];
      case 'paquets': return [ex.total + ', c’est <b>' + r + ' fois ' + ex.parts + '</b>.'];
      case 'suite': return ['De ' + ex.pas + ' en ' + ex.pas + ' : ' + ex.pas * (ex.n - 1) + ', ' + ex.pas * ex.n + ', <b>' + r + '</b>.'];
      case 'signe': return [a + ' fioles de ' + b + ', c’est <b>' + a + ' × ' + b + '</b>.'];
      case 'd10': return ['<b>' + fmt(a) + ' ÷ ' + fmt(b) + ' = ' + fmt(r) + '</b>.'];
      case 'dfois': return ['<b>' + dec(ex.d) + ' × ' + b + ' = ' + fmt(r) + '</b>.'];
      case 'multi': return ['Les multiples de ' + ex.d + ' : <b>' + r.join(', ') + '</b>.'];
      case 'grandiv': case 'ddiv': return ['<b>' + ex.total + ' ÷ ' + ex.parts + ' = ' + fmt(r) + '</b>.'];
      case 'pb': return ['Oui ! <b>' + calculPb(ex) + '</b>.'];
      case 'usuel': case 'f10': case 'x48': case 'ruse': return ['<b>' + fmt(a) + ' × ' + fmt(b) + ' = ' + fmt(r) + '</b>.'];
      case 'dizaines': case 'coupe': case 'deux': return ['<b>' + a + ' × ' + b + ' = ' + r + '</b>.'];
      case 'virgule': return ['<b>' + dec(ex.d) + ' × ' + b + ' = ' + r + '</b>.'];
      case 'priorite': return ['<b>' + (ex.par ? '(' + a + ' + ' + b + ') × ' + ex.c : a + ' + ' + b + ' × ' + ex.c) + ' = ' + r + '</b>.'];
      case 'reste': return ['<b>' + ex.total + ' = ' + ex.parts + ' × ' + ex.q + ' + ' + ex.s + '</b> : ' + pl(ex.q, 'fiole') + ' et ' + pl(ex.s, 'cristal').replace('cristals', 'cristaux') + ' de reste.'];
    }
    return ['Oui !'];
  }
  function calculPb(x) {
    switch (x.g) {
      case 'fois': return x.a + ' × ' + x.b + ' = ' + x.rep;
      case 'plus': return x.b + ' × ' + x.a + ' = ' + x.rep;
      case 'parts': case 'groupe': case 'moins': return x.total + ' ÷ ' + x.parts + ' = ' + x.rep;
      case 'deux': return x.a + ' × ' + x.b + (x.h ? ' − ' : ' + ') + x.c + ' = ' + x.rep;
      case 'prop': return x.a + ' × ' + x.u + ' = ' + x.rep;
    }
    return x.total + ' = ' + x.parts + ' × ' + x.q + ' + ' + x.s;
  }
  var ETOILE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 2l2.900 6.300 6.900.800-5.100 4.700 1.400 6.800-6.100-3.400-6.100 3.400 1.400-6.800L2.200 9.100l6.900-.800z"/></svg>';
  var COEUR = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 21C5 15.500 2 12 2 8.200 2 5.300 4.300 3 7.100 3c1.900 0 3.700 1 4.900 2.700C13.200 4 15 3 16.900 3 19.700 3 22 5.300 22 8.200c0 3.800-3 7.300-10 12.800z"/></svg>';
  // La rangée d'étoiles. À 4 ans, après une erreur, la place de la prochaine étoile montre où l'on en est :
  // un cœur pendant l'exercice refait ensemble (pas d'étoile en jeu), puis une étoile dorée qui attend (la suivante est pour l'enfant).
  function majEtoiles() {
    var o = $('etoiles'), s = '', i, c;
    if (J.mode === 'tableau') for (i = 0; i < J.session.total; i++) s += '<li class="point' + (J.session.vus[i] === 1 ? ' gagne' : J.session.vus[i] === 0 ? ' aide' : '') + '"></li>';
    else for (i = 0; i < J.but; i++) {
      c = i < J.etoiles ? 'gagne' : i > J.etoiles ? '' : J.dette ? 'ensemble' : J.promesse ? 'promise' : '';
      s += '<li class="' + c + '">' + (c === 'ensemble' ? COEUR : ETOILE) + '</li>';
    }
    o.innerHTML = s;
    o.setAttribute('aria-label', J.mode === 'tableau' ? 'Questions de l’entraînement' : J.etoiles + ' étoiles sur ' + J.but + (J.dette ? ' ; on refait un exercice ensemble' : J.promesse ? ' ; la prochaine étoile t’attend' : ''));
  }
  // Passer à la suite après ms millisecondes, mais sans couper la parole à Mirette (au plus max millisecondes).
  function quandElleSeTait(ms, max, f) {
    var g = J.gen, debut = Date.now();
    (function tour(d) {
      setTimeout(function () {
        if (g !== J.gen) return;
        if (enTrainDeParler() && Date.now() - debut < max * J.rythme) tour(200); else f();
      }, d);
    })(ms * J.rythme);
  }
  function poser() {
    J.gen++; J.erreur = false; J.fini = false; J.phase = 0; J.bloque = false; J.saisie = ''; J.surValider = null; J.surTaille = null; J.indice = false;
    humeur(''); vue.className = ''; vue.innerHTML = ''; aideEl.hidden = true; aideEl.innerHTML = ''; sansReponse(); zone.classList.remove('attend');
    $('scene').classList.remove('gagne');
    var e = T.ETAPES[J.age][J.etape];
    $('etiquette').textContent = J.mode === 'tableau' ? (J.ex.revient ? 'On y revient' : 'Le tableau magique') : J.age === '7' ? typo('Potion ' + (rang() + 1) + ' · ' + e.titre) : J.dette ? 'On refait ensemble' : J.promesse ? 'La prochaine étoile est pour toi' : '';
    $('etiquette').classList.toggle('revient', !!J.ex.revient);
    $('etiquette').dataset.mot = J.mode === 'tableau' || J.age === '7' ? '' : J.dette ? 'ensemble' : J.promesse ? 'promesse' : '';
    $('scene').style.setProperty('--potion', POTIONS[J.etape % 12]);
    SCENES[J.ex.t](J.ex);
    vue.classList.add('entre');
    if (J.mode === 'tableau') marquerTableau();
  }
  function suivant() {
    J.ex = T.tirer(J.age, J.etape, hasard, J.dette && J.etoiles ? J.etoiles - 1 : J.etoiles, J.dernier, cran());   // plus dur seulement quand les étoiles arrivent ; un cran plus facile quand on refait ensemble
    J.i++; J.dernier = J.ex;
    poser();
  }
  function reussi() {
    if (J.fini) return;
    J.fini = true; J.bloque = true; J.surValider = null;
    var premier = !J.erreur, t = document.querySelector('#vue .trou');
    if (t) { t.textContent = typeof J.ex.rep === 'number' ? fmt(J.ex.rep) : t.textContent; t.classList.remove('vide'); t.classList.add('bon'); }
    var x = J.ex, su = x.t === 'double' || x.t === 'dbl' ? [x.n, '+', x.n] : x.t === 'division' || x.t === 'grandiv' ? [x.total, '÷', x.parts] : x.b && /^(groupes|rect|fois|tourne|trou|dizaines|coupe|deux|usuel|f10|x48)$/.test(x.t) ? [x.a, '×', x.b] : null;
    if (x.t === 'virgule') su = [x.d / 10, '×', x.b]; if (x.t === 'trou') su = [x.a, '×', x.rep]; if (su && window.Calcul) Calcul.dit(su[0], su[1], su[2], premier && !J.indice);      // les points du joueur dépendent de ce qu'il sait déjà
    if (su && !premier && window.Ruses) J.ruse = Ruses.lien(su[0], su[1], su[2], 'jeu-tables', cran() || +J.age) || J.ruse;      // un calcul raté : à la fin, la ruse qui va bien pour lui (« Calculer malin »)
    if (JR.resultat) JR.resultat(premier && !J.indice);
    humeur('joie'); $('scene').classList.add('gagne'); taire();
    if (J.mode === 'tableau') { suiteTableau(premier); return; }
    // À 4 ans, où l'on choisit parmi quelques nombres : après une erreur, la réussite suivante sert à se rattraper (pas d'étoile,
    // rien de perdu non plus), et les étoiles reviennent à la suivante. Taper au hasard remplit donc rarement la rangée d'étoiles.
    // L'enfant ne doit pas rester sans comprendre : Mirette le lui dit gentiment, et la rangée d'étoiles le montre (cœur, puis étoile qui attend).
    var etoile = premier && !J.dette, rattrape = premier && J.dette === 1, b = bilan(J.ex), ecrit = b[0], dit = b[1] || b[0], mot = '', sorte = '';
    if (J.age === '4') {
      J.dette = premier ? Math.max(0, J.dette - 1) : Math.min(2, J.dette + 1); J.promesse = rattrape;      // deux erreurs de suite : deux exercices ensemble
      if (J.dette) { mot = 'On en refait une ensemble.'; sorte = 'ensemble'; }
      else if (rattrape) { ecrit = dit = 'Bravo, tu as compris !'; mot = 'La prochaine étoile est pour toi.'; sorte = 'promesse'; }
    } else if (!premier) { mot = 'Trouvé avec l’aide : l’étoile, ce sera la prochaine fois.'; sorte = 'ensemble'; }
    if (etoile) { J.etoiles++; son.juste(); } else son.ok();
    majEtoiles();
    var li = $('etoiles').children[etoile ? J.etoiles - 1 : J.etoiles];
    if (li && (etoile || sorte)) li.classList.add('pop');
    if (J.age === '4') { $('etiquette').textContent = ''; $('etiquette').dataset.mot = ''; }      // le mot doux est dans la bulle de Mirette
    consigne(ecrit + (mot ? ' <span class="mot ' + sorte + '">' + mot + '</span>' : ''), dit + (mot ? ' ' + mot : ''));
    var gagne = etoile && J.etoiles >= J.but, lire = J.age === '7' && !premier ? 2600 : gagne ? 1500 : premier ? 1400 : 1700;
    quandElleSeTait(lire, 6000, gagne ? finEtape : suivant);
  }
  function lancerEtape(i) {
    if (T.ageDe(J.m) !== J.age || etapes().indexOf(i) < 0) J.m = T.marcheDe(J.age, i);
    J.mode = 'etape'; J.ruse = null; J.etape = i; J.etoiles = 0; J.dette = 0; J.promesse = false; J.i = 0; J.dernier = null; J.but = T.but(J.age, i, cran());
    ecran('jeu'); delete $('jeu').dataset.mode; $('cote').hidden = true;
    majEtoiles(); suivant();
  }
  function poserRuse() { var a = $('ruse'); a.hidden = !J.ruse; if (J.ruse) { a.href = J.ruse.href; a.querySelector('span').textContent = J.ruse.texte; } }
  function finEtape() {
    var ici = T.memo(J.age, J.etape), l = etapes(), rg = rang(), avant = finie(J.m), adresse = '';
    mem.fait[J.age][ici] = true; garder();
    // un paquet de cartes par étape réussie, une seule fois (la raison le garantit)
    try { if (window.Paquet && typeof window.Paquet.donner === 'function') adresse = window.Paquet.donner(J.age, 'tables-' + J.age + '-etape-' + (ici + 1)) || ''; } catch (e) { adresse = ''; }
    // la suite : la potion d'après ; au bout de la marche, celle qui manque ; tout est fait : un cran plus loin
    var fini = finie(J.m), reste = l.filter(function (k) { return !faite(J.m, k); }), suite = rg < l.length - 1 ? l[rg + 1] : reste.length ? reste[0] : -1, monte = suite < 0 && J.m < 5, tout = fini && !avant;
    $('bravoDessin').innerHTML = '<span class="pot" style="--b:' + POTIONS[J.etape % 12] + '">' + D.fiole() + '</span>' + D.mirette();
    $('bravoDessin').dataset.humeur = 'joie';
    $('bravoSur').textContent = typo('Potion ' + (rg + 1) + ' réussie !');
    $('bravoTitre').textContent = typo(tout ? 'Te voilà un vrai petit sorcier !' : T.ETAPES[J.age][J.etape].titre);
    $('bravoTexte').textContent = adresse ? 'Tu gagnes un paquet de cartes.' : tout ? 'Toutes les potions sont prêtes.' : '';
    $('paquet').hidden = !adresse; if (adresse) $('paquet').href = adresse;
    $('suite').hidden = suite < 0 && !monte; $('suiteTexte').textContent = monte ? 'Un cran plus loin' : 'Potion suivante';
    $('suite').onclick = function () { fermerBravo(); if (monte) choisirMarche(J.m + 1); else lancerEtape(suite); };
    poserRuse(); $('bravo').hidden = false; son.fanfare(); fete();
    if (dite()) dire('Bravo ! La potion est réussie.' + (adresse ? ' Tu gagnes un paquet de cartes.' : '') + ($('suite').hidden ? '' : ' Touche la flèche pour continuer.') + (J.ruse ? ' ' + J.ruse.dit : ''));
  }

  // ---------- le tableau magique : l'entraînement des 7 ans ----------
  function tablesOuvertes() { return T.tablesOuvertes(mem.fait['7'], J.m); }
  function dessinerTableau(ou, mini) {
    var ouvertes = tablesOuvertes(), s = '<div class="pythagore' + (mini ? ' mini' : '') + '"><span class="coin">×</span>', a, b;
    for (b = 2; b <= 10; b++) s += '<span class="tete">' + (mini ? '' : b) + '</span>';
    for (a = 2; a <= 10; a++) {
      s += '<span class="tete">' + (mini ? '' : a) + '</span>';
      for (b = 2; b <= 10; b++) {
        var f = mem.srs[T.nomFait(a, b)], boite = f ? f.b : 0, ferme = ouvertes.indexOf(a) < 0 && ouvertes.indexOf(b) < 0;
        s += '<span class="p b' + boite + (ferme ? ' ferme' : '') + (f && f.r && boite < 3 ? ' revoir' : '') + '" data-f="' + a + 'x' + b + '">' + (!mini && boite >= 2 ? a * b : '') + '</span>';
      }
    }
    ou.innerHTML = s + '</div>' + (mini ? '' : '<p class="legende"><span><i class="p b0"></i>à découvrir</span><span><i class="p b1"></i>à revoir</span><span><i class="p b2"></i><i class="p b3"></i><i class="p b4"></i>ça vient</span><span><i class="p b5"></i>su par cœur</span></p>');
  }
  function marquerTableau() {
    dessinerTableau($('cote'));
    var ex = J.ex;
    // tant qu'on cherche, la case du produit ne montre pas la réponse
    [ex.a + 'x' + ex.b, ex.b + 'x' + ex.a].forEach(function (k) { var c = $('cote').querySelector('[data-f="' + k + '"]'); if (c) { c.classList.add('ici'); if (!J.fini) c.textContent = '?'; } });
  }
  function ouvrirTableau() {
    J.mode = 'tableau'; J.ruse = null; J.session = { n: 0, justes: 0, file: [], total: 10, vus: [] };
    ecran('jeu'); $('jeu').dataset.mode = 'tableau'; $('cote').hidden = false;
    questionTableau();
  }
  function questionTableau() {
    var s = J.session, nomF = null, revient = false, i;
    for (i = 0; i < s.file.length; i++) if (s.file[i].quand <= s.n) { nomF = s.file.splice(i, 1)[0].nom; revient = true; break; }   // un produit raté revient trois questions plus tard
    if (!nomF) nomF = T.choisirFait(mem.srs, tablesOuvertes(), hasard, mem.tour);
    mem.tour++;
    J.ex = T.questionFait(nomF, hasard); J.ex.revient = revient;
    majEtoiles(); poser();
  }
  function suiteTableau(premier) {
    var s = J.session, su = premier && !J.indice;
    T.noterFait(mem.srs, J.ex.fait, su, mem.tour); garder();
    if (!premier) s.file.push({ nom: J.ex.fait, quand: s.n + 3 });
    s.vus[s.n] = premier ? 1 : 0; s.n++; if (premier) { s.justes++; son.juste(); } else son.ok();
    majEtoiles(); marquerTableau();
    $('cote').querySelectorAll('.ici').forEach(function (c) { c.classList.add('pop'); });
    var fini = s.n >= 14 || (s.n >= s.total && !s.file.length);   // dix questions, un peu plus si un produit raté doit encore revenir
    if (!fini && s.n >= s.total) s.total = s.n + 1;
    apres(premier ? 1300 : 1700, fini ? finTableau : questionTableau);
  }
  function finTableau() {
    var s = J.session, sus = 0, k;
    for (k in mem.srs) if (mem.srs[k].b >= 4) sus++;
    $('bravoDessin').innerHTML = D.mirette(); $('bravoDessin').dataset.humeur = 'joie';
    $('bravoSur').textContent = 'Entraînement terminé';
    $('bravoTitre').textContent = s.justes + ' sur ' + s.n + ' du premier coup';
    $('bravoTexte').textContent = sus ? sus + (sus > 1 ? ' produits sont presque sus par cœur.' : ' produit est presque su par cœur.') + ' Ceux qui résistent reviendront plus souvent.' : 'Les produits qui résistent reviendront plus souvent.';
    $('paquet').hidden = true; $('suite').hidden = false; $('suiteTexte').textContent = 'Encore dix';
    $('suite').onclick = function () { fermerBravo(); ouvrirTableau(); };
    poserRuse(); $('bravo').hidden = false; son.fanfare(); if (s.justes >= s.n - 1) fete();
  }

  // ---------- les écrans ----------
  function finFete() { clearTimeout(finFete.t); $('fete').innerHTML = ''; }
  function fermerBravo() { $('bravo').hidden = true; finFete(); }
  function arreter() { J.gen++; taire(); J.surValider = null; J.surTaille = null; fermerBravo(); }
  // deux touchers rapides au même endroit : le second appartient encore au premier, il ne choisit rien sur l'écran qui vient d'arriver (sans cela, toucher deux fois son âge lançait une potion au hasard)
  var dernierClic = null, bascule = null;
  document.addEventListener('click', function (e) {
    if (!e.isTrusted || !(e.clientX || e.clientY)) return;
    if (bascule && Date.now() - bascule.t < 500 && Math.abs(e.clientX - bascule.x) < 16 && Math.abs(e.clientY - bascule.y) < 16) { e.stopPropagation(); e.preventDefault(); return; }
    dernierClic = { x: e.clientX, y: e.clientY, t: Date.now() };
  }, true);
  function ecran(nom) {
    if (corps.dataset.ecran !== nom) bascule = dernierClic && Date.now() - dernierClic.t < 100 ? dernierClic : null;
    corps.dataset.ecran = nom;
    ['accueil', 'carte', 'jeu'].forEach(function (s) { $(s).hidden = s !== nom; });
    $('maison').hidden = nom !== 'jeu'; $('etoiles').hidden = nom !== 'jeu';
    $('redire').hidden = nom !== 'jeu' && !(nom === 'carte' && dite()) || !window.speechSynthesis;
  }
  function choisirMarche(m) { J.voulue = J.m = m; J.age = T.ageDe(m); ouvrirCarte(); }
  function ouvrirCarte() {
    arreter(); J.age = T.ageDe(J.m); ecran('carte'); corps.dataset.age = J.age;
    var l = etapes(), avant = depart(), o = $('potions'), prochaine = -1; o.innerHTML = ''; o.dataset.n = l.length;
    $('carteTitre').textContent = joueur ? 'Tes potions' : 'Les potions';
    $('marches').innerHTML = T.MARCHES.map(function (_, m) {
      var f = finie(m); return '<button type="button" class="marche' + (f ? ' faite' : '') + (m === J.m ? ' ici' : '') + '" data-m="' + m + '" aria-pressed="' + (m === J.m) + '" aria-label="' + nomMarche(m) + (f ? ', réussie' : '') + '">' + (m || '★') + '</button>';
    }).join('');
    // tout est ouvert ; celle qui brille : la première à faire, à partir de celle qui convient au joueur
    l.forEach(function (k, i) { if (!faite(J.m, k) && (prochaine < 0 || prochaine < avant && i >= avant)) prochaine = i; });
    l.forEach(function (k, i) {
      var e = T.ETAPES[J.age][k], reussie = faite(J.m, k), li = cree('li'), b = cree('button', 'potion' + (reussie ? ' fait' : i === prochaine ? ' ouvert' : ' libre'),
        '<span class="pot" style="--b:' + POTIONS[k % 12] + '">' + D.fiole() + '<b>' + (i + 1) + '</b></span><span class="nom">' + typo(e.court) + '</span>');
      b.dataset.i = k;
      b.setAttribute('aria-label', 'Potion ' + (i + 1) + ' : ' + e.titre + (reussie ? ' (réussie)' : ''));
      b.addEventListener('click', function () { son.clic(); lancerEtape(k); });
      li.appendChild(b); o.appendChild(li);
    });
    $('versTableau').hidden = J.m < 2;      // le tableau des tables : à partir du CE1
    $('carte').scrollTop = 0; var la = o.querySelector('.ouvert'); if (la) requestAnimationFrame(function () { la.scrollIntoView({ block: 'nearest' }); });
    if (J.m > 1) dessinerTableau($('miniTableau'), true);
    if (dite()) dire(J.voix = 'Choisis une potion.');
  }
  function fete() {
    if (CALME.matches) return;
    var f = $('fete'), cs = ['#ffd34d', '#7af0c8', '#ff7fa8', '#6fd6ff', '#b98aff'];
    finFete();
    for (var i = 0; i < 26; i++) {
      var e = cree('i');
      e.style.left = (5 + Math.random() * 90) + '%'; e.style.background = cs[i % 5];
      e.style.animationDelay = (Math.random() * 0.5) + 's'; e.style.setProperty('--dx', Math.round(Math.random() * 160 - 80) + 'px');
      f.appendChild(e);
    }
    finFete.t = setTimeout(finFete, 2700);
  }

  // Deux doigts posés en même temps (un pouce qui tient la tablette, la main d'un petit frère) : le navigateur ne fabrique alors aucun « click »,
  // et le jeu semblerait sourd. Chaque doigt qui se lève sans avoir bougé, sur un bouton, vaut donc un toucher.
  function deuxDoigts() {
    var poses = {}, geste = [], fait = { b: null, t: 0 };
    function chaque(e, f) { for (var i = 0; i < e.changedTouches.length; i++) f(e.changedTouches[i]); }
    function bouton(t) { var el = document.elementFromPoint(t.clientX, t.clientY); return el && el.closest ? el.closest('button') : null; }
    document.addEventListener('touchstart', function (e) {
      if (e.touches.length === e.changedTouches.length) { poses = {}; geste = []; }      // premier doigt : un nouveau geste
      chaque(e, function (t) { geste.push(poses[t.identifier] = { x: t.clientX, y: t.clientY, t: Date.now(), b: bouton(t), seul: true }); });
      if (e.touches.length > 1) geste.forEach(function (d) { d.seul = false; });
    }, { passive: true });
    document.addEventListener('touchend', function (e) {
      chaque(e, function (t) {
        var d = poses[t.identifier]; delete poses[t.identifier];
        if (!d || d.seul || !d.b || d.b.disabled || Date.now() - d.t > 700 || Math.abs(t.clientX - d.x) > 14 || Math.abs(t.clientY - d.y) > 14 || bouton(t) !== d.b) return;
        // deux doigts sur deux boutons différents : ce n'est pas une réponse (sinon il suffirait de poser la main sur tous les nombres)
        if (geste.some(function (x) { return x.b && x.b !== d.b; })) return;
        fait = { b: d.b, t: Date.now() }; d.b.click();
      });
    }, { passive: true });
    document.addEventListener('touchcancel', function () { poses = {}; geste = []; }, { passive: true });
    // si le navigateur fabrique quand même son « click » pour ce doigt, il ne doit pas compter deux fois
    document.addEventListener('click', function (e) {
      if (e.isTrusted && fait.b && Date.now() - fait.t < 600 && fait.b.contains(e.target)) { e.stopPropagation(); e.preventDefault(); }
    }, true);
  }

  // ---------- au démarrage ----------
  function majSon() { $('son').setAttribute('aria-pressed', mem.son ? 'false' : 'true'); $('son').setAttribute('aria-label', mem.son ? 'Couper le son' : 'Remettre le son'); }
  function demarrer() {
    vue = cree('div'); vue.id = 'vue'; aideEl = cree('p'); aideEl.id = 'aide'; aideEl.hidden = true; aideEl.setAttribute('role', 'status');
    $('scene').appendChild(vue); $('jeu').insertBefore(aideEl, $('cote')); zone = $('reponse');
    document.body.insertAdjacentHTML('afterbegin', D.symboles());
    $('decor').innerHTML = D.atelier();
    $('mascotte').innerHTML = D.mirette();
    var ciel = '';
    for (var i = 0; i < 28; i++) ciel += '<i style="left:' + (Math.random() * 100).toFixed(1) + '%;top:' + (Math.random() * 100).toFixed(1) + '%;animation-delay:' + (-Math.random() * 6).toFixed(1) + 's;--t:' + (2 + Math.random() * 3).toFixed(1) + 'px"></i>';
    $('ciel').innerHTML = ciel;
    [].forEach.call(document.querySelectorAll('.age'), function (b) {
      b.addEventListener('click', function () { audio(); son.clic(); versMarche(b.dataset.age); });
    });
    $('changer').addEventListener('click', function () { arreter(); ecran('accueil'); });
    $('marches').addEventListener('click', function (e) { var b = e.target.closest('.marche'); if (b) { son.clic(); choisirMarche(+b.dataset.m); } });
    $('maison').addEventListener('click', function () { son.clic(); ouvrirCarte(); });
    $('versCarte').addEventListener('click', function () { ouvrirCarte(); });
    $('versTableau').addEventListener('click', function () { son.clic(); ouvrirTableau(); });
    $('redire').addEventListener('click', function () { dire(J.voix); });
    $('son').addEventListener('click', function () { mem.son = !mem.son; garder(); majSon(); if (!mem.son) taire(); else son.clic(); });
    document.addEventListener('keydown', function (e) {
      if (corps.dataset.ecran !== 'jeu' || !$('bravo').hidden || e.ctrlKey || e.metaKey || e.altKey) return;
      if (/^[0-9]$/.test(e.key)) touche(e.key); else if (e.key === ',' || e.key === '.') touche(','); else if (e.key === 'Backspace') { touche('eff'); e.preventDefault(); } else if (e.key === 'Enter' && J.surValider) { touche('ok'); e.preventDefault(); }
    });
    window.addEventListener('resize', function () { if (J.surTaille) J.surTaille(); });
    window.addEventListener('pagehide', taire);
    // onglet caché ou tablette en veille : Mirette se tait et toutes les animations s'arrêtent (style.css, html.cache)
    document.addEventListener('visibilitychange', function () { document.documentElement.classList.toggle('cache', document.hidden); if (document.hidden) taire(); });
    document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
    deuxDoigts();
    if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
    majSon(); ecran('accueil');
  }
  demarrer();

  // pour les essais automatiques (verifier-jeu) : l'état, la mémoire et le rythme des attentes
  window.__tables = { etat: J, memoire: function () { return mem; }, rythme: function (x) { J.rythme = x; }, etape: lancerEtape, marche: choisirMarche, tableau: ouvrirTableau, carte: ouvrirCarte };
})();
