// Le cirque des mots : le jeu. Les exercices viennent de donnees.js, les dessins de dessins.js.
// Rien ne tourne en boucle : les animations sont en CSS, toutes finies (l'accueil se pose après quelques secondes), et les confettis s'arrêtent seuls.
(function () {
  'use strict';
  var D = window.Cirque, G = window.Dessins;
  var $ = function (s) { return document.querySelector(s); };
  var CALME = window.matchMedia ? window.matchMedia('(prefers-reduced-motion: reduce)') : { matches: false };
  var CLE = 'cirque-mots';

  /* ───────────── mémoire ───────────── */
  // On ne reprend de la sauvegarde que ce qui a la bonne forme (son coupé, 1 à 3 étoiles par numéro connu) : une sauvegarde abîmée
  // ou d'une autre version ne peut ni bloquer le jeu ni ouvrir des numéros par erreur.
  var SERIES = { 4: D.MISSIONS[4], 7: D.MISSIONS[7], 9: D.MISSIONS[9], m: [].concat.apply([], D.MARCHES).filter(function (m) { return m.serie === 'm'; }), e: D.EN ? [].concat.apply([], D.EN.MARCHES) : null };
  var mem = { son: true, faits: { 4: {}, 7: {}, 9: {}, m: {}, e: {} } };
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
    if (lu && typeof lu === 'object') {
      if (lu.son === false) mem.son = false;
      if (lu.cours === 'fr') mem.cours = 'fr';
      Object.keys(SERIES).forEach(function (a) {
        var f = lu.faits && lu.faits[a];
        if (f && typeof f === 'object') if (!SERIES[a]) mem.faits[a] = f;      // la page est en français : les étoiles de la grammaire anglaise sont gardées telles quelles
        else SERIES[a].forEach(function (m) { if (f[m.id] === 1 || f[m.id] === 2 || f[m.id] === 3) mem.faits[a][m.id] = f[m.id]; });
      });
    }
  } catch (e) { /* pas de mémoire : on joue quand même */ }
  // la page en anglais enseigne la grammaire anglaise (english.js) ; celle du français reste à un bouton de là
  var PAGE_EN = !!D.EN, ANG = PAGE_EN && mem.cours !== 'fr', LG = ANG ? 'en' : 'fr', MARCHES = ANG ? D.EN.MARCHES : D.MARCHES, NOMS = ANG ? D.EN.NOMS_MARCHES : D.NOMS_MARCHES;
  function T(fr, en) { return ANG ? en : fr; }
  if (ANG) D.T = D.EN.T;
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(mem)); } catch (e) { /* tant pis */ } }

  /* ───────────── sons (Web Audio) et voix ───────────── */
  var ac = null, voix = null;
  function audio() {
    if (!mem.son) return null;
    try { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; if (!ac) ac = new A(); if (ac.state === 'suspended') ac.resume(); } catch (e) { ac = null; }
    return ac;
  }
  function note(f, quand, duree, type, vol, glisse) {
    var a = audio(); if (!a) return;
    var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + (quand || 0);
    o.type = type || 'sine'; o.frequency.setValueAtTime(f, t);
    if (glisse) o.frequency.exponentialRampToValueAtTime(glisse, t + duree);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.2, t + 0.015); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
  }
  var son = {
    clic: function () { note(520, 0, 0.07, 'triangle', 0.12); },
    juste: function (n) { var b = 523 * Math.pow(1.122, Math.min(n || 0, 7)); note(b, 0, 0.16, 'triangle', 0.2); note(b * 1.5, 0.1, 0.3, 'triangle', 0.2); note(b * 3, 0.12, 0.25, 'sine', 0.05); },
    ok: function () { note(440, 0, 0.14, 'triangle', 0.15); note(554, 0.1, 0.22, 'triangle', 0.15); },
    oups: function () { note(330, 0, 0.16, 'sine', 0.14, 300); note(262, 0.15, 0.26, 'sine', 0.14, 240); },
    bravo: function () { [523, 659, 784, 1047, 1319].forEach(function (f, i) { note(f, i * 0.09, 0.32, 'triangle', 0.18); }); note(2093, 0.5, 0.5, 'sine', 0.07); },
    fanfare: function () { [392, 523, 659, 784, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.15, 0.3, 'square', 0.07); note(f / 2, i * 0.15, 0.3, 'triangle', 0.14); }); },
    presque: function () { note(392, 0, 0.2, 'triangle', 0.15); note(440, 0.18, 0.2, 'triangle', 0.15); note(392, 0.36, 0.4, 'triangle', 0.15); }
  };
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    try {
      var v = speechSynthesis.getVoices().filter(function (x) { return (ANG ? /^en/i : /^fr/i).test(x.lang); });
      voix = v.filter(function (x) { return (ANG ? /en[-_]GB/i : /fr[-_]FR/i).test(x.lang); })[0] || v[0] || null;
    } catch (e) { voix = null; }
  }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  var dernierDit = '';
  function dire(txt, garder) {
    if (!garder) dernierDit = txt;
    if (!mem.son || !window.speechSynthesis || !txt) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(String(txt).replace(/[«»“”*]/g, '').replace(/…/g, ', '));
      u.lang = T('fr-FR', 'en-GB'); u.rate = 0.9; u.pitch = 1.1; try { if (voix) u.voice = voix; } catch (e) { /* voix refusée : celle du système */ }
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : le texte et les images suffisent */ }
  }

  /* ───────────── petits outils ───────────── */
  // espaces insécables de la typographie française
  function typo(s) { return String(s).replace(/« /g, '«\u00a0').replace(/ »/g, '\u00a0»').replace(/ ([?!:;])/g, '\u00a0$1').replace(/(^|[ (+])-([a-zéè])/g, '$1-\u2060$2'); }
  function h(s) { return typo(s).replace(/&/g, '&amp;').replace(/</g, '&lt;'); }
  var minuteries = [];
  function plusTard(f, ms) { var id = setTimeout(function () { minuteries.splice(minuteries.indexOf(id), 1); f(); }, ms); minuteries.push(id); return id; }
  function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; taire(); }
  // Quand l'écran vient de changer, on ignore les touchers pendant un instant : le deuxième toucher d'un double toucher (ou un doigt
  // qui tapote au même endroit) ne doit pas répondre à la question suivante ni lancer un numéro que l'enfant n'a pas encore vu.
  var pretA = 0;
  function patience(ms) { pretA = performance.now() + ms; }
  function tropTot() { return performance.now() < pretA; }
  function icone(id) { return id === 'malle' ? G.malle('animaux') : G.a(id) ? G.img(id) : '<span class="glyphe' + (id.length > 4 ? ' long' : '') + '">' + h(id) + '</span>'; }

  /* ───────────── confettis ───────────── */
  // Le canevas n'existe à l'écran que pendant une gerbe (caché sinon : pas de calque plein écran à composer), il est limité
  // à 1,5 point par pixel (des confettis en mouvement n'ont pas besoin de plus) et la boucle s'arrête avec le dernier grain.
  var fete = (function () {
    var c = $('#fete'), x = c.getContext('2d'), grains = [], cadre = 0, avant = 0, r = 1, L = 0, H = 0;
    var COULEURS = ['#e23d4f', '#ffc93c', '#3aa7e8', '#3dbb7d', '#ff8fb0', '#fff6e3'];
    function taille() { r = Math.min(window.devicePixelRatio || 1, 1.5); L = innerWidth; H = innerHeight; c.width = Math.round(L * r); c.height = Math.round(H * r); }
    function fin() { if (cadre) cancelAnimationFrame(cadre); cadre = 0; grains = []; c.classList.remove('vole'); }
    function pas(t) {
      var dt = Math.min((t - avant) / 1000, 0.05), i, g, cs, sn, vivants = [];
      avant = t;
      x.setTransform(1, 0, 0, 1, 0, 0); x.clearRect(0, 0, c.width, c.height);
      for (i = 0; i < grains.length; i++) {
        g = grains[i];
        g.vy += 900 * dt; g.x += g.vx * dt; g.y += g.vy * dt; g.a += g.va * dt; g.vie -= dt;
        if (g.vie <= 0 || g.y > H + 30) continue;
        vivants.push(g);
        x.globalAlpha = g.vie < 0.5 ? g.vie * 2 : 1; x.fillStyle = g.c;
        if (g.rond) { x.setTransform(r, 0, 0, r, g.x * r, g.y * r); x.beginPath(); x.arc(0, 0, g.t / 2, 0, 7); x.fill(); }
        else { cs = Math.cos(g.a) * r; sn = Math.sin(g.a) * r; x.setTransform(cs, sn, -sn, cs, g.x * r, g.y * r); x.fillRect(-g.t / 2, -g.t / 4, g.t, g.t / 2); }
      }
      grains = vivants;
      if (grains.length && !document.hidden) cadre = requestAnimationFrame(pas); else fin();
    }
    return {
      gerbe: function (px, py, n) {
        if (CALME.matches || document.hidden) return;
        if (!cadre) { taille(); c.classList.add('vole'); }
        for (var i = 0; i < n; i++) {
          var a = -Math.PI / 2 + (Math.random() - 0.5) * 2.2, v = 260 + Math.random() * 480;
          grains.push({ x: px, y: py, vx: Math.cos(a) * v, vy: Math.sin(a) * v, a: Math.random() * 6, va: (Math.random() - 0.5) * 14, t: 8 + Math.random() * 9, c: COULEURS[i % COULEURS.length], vie: 1.4 + Math.random() * 0.9, rond: i % 3 === 0 });
        }
        if (!cadre) { avant = performance.now(); cadre = requestAnimationFrame(pas); }
      },
      stop: fin
    };
  })();
  function gerbeSur(el, n) { if (!el) return; var r = el.getBoundingClientRect(); fete.gerbe(r.left + r.width / 2, r.top + r.height / 2, n || 26); }

  /* ───────────── le niveau du joueur (voir « le niveau » dans joueurs/joueurs.js) ─────────────
   * Six étapes : ★ avant de lire, puis une par année d'école (annees.js). On entre par une porte, à l'étape qui convient au joueur ; toutes les autres sont à un doigt de là. */
  var JR = window.Joueurs, voulue = -1;      // voulue : l'étape que l'enfant a choisie
  window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || 8, 'F', 'francais');      // the common style: letters, sizes and inks follow the age
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function jeune() { var j = joueur(); return !!j && +j.age < 6; }       // un bon niveau, mais pas encore l'âge de lire : tout est dit
  function parle() { return etat.marche < 3 || jeune(); }      // jusqu'à la deuxième année d'école, la consigne et l'explication sont dites aussi
  function petit() { return etat.marche === 0; }
  function liste() { return MARCHES[etat.marche]; }
  function etoilesDe(m) { return mem.faits[m.serie][m.id] || 0; }
  function finie(m) { return MARCHES[m].every(etoilesDe); }
  function marche0(porte) {
    var c = cran(), m; if (porte === 4 && (!c && !finie(0) || c > 0 && (c < 5 || c < 6 && !finie(0)))) return 0;
    m = c >= 10.5 ? 5 : c >= 9 ? 4 : c >= 8 ? 3 : c >= 7 ? 2 : 1; while (m < 5 && finie(m)) m++; return m;
  }
  // le numéro proposé : le premier qui reste à faire, à partir de ceux qui conviennent au joueur ; -1 quand tout est réussi
  var FACILES = [3.8, 4.4, 4.5, 4.6, 4.7, 4.9, 5.2, 5.4, 5.6, 5.8], depart = 0;
  function propose() { var l = liste(), k, i; for (k = 0; k < l.length; k++) { i = (depart + k) % l.length; if (!etoilesDe(l[i])) return i; } return -1; }
  function choisirMarche(m) {
    etat.marche = m; etat.age = m ? 7 : 4;
    depart = !m && joueur() && document.documentElement.getAttribute('data-palier') === '4' ? Math.min(liste().length - 1, JR.avance(FACILES.slice(0, liste().length)) || 0) : 0;
  }
  function nomMarche(m) { return m ? T('Étape ', 'Step ') + m : T('Première étape', 'First step'); }

  /* ───────────── état ───────────── */
  var etat = { ecran: 'accueil', age: 0, marche: 0, im: 0, mission: null, file: [], k: 0, q: null, rate: false, verrou: false, premiers: 0, erreurs: 0, resultats: [] };

  function montrer(ecran) {
    toutArreter(); fete.stop(); patience(350);
    etat.ecran = ecran; document.body.dataset.ecran = ecran;
    if (etat.age) { document.body.dataset.age = etat.age; document.body.dataset.marche = etat.marche; }
    window.Gestes.lacher();
    ['accueil', 'programme', 'piste'].forEach(function (e) { $('#' + e).hidden = e !== ecran; });
    $('#bravo').hidden = true;
    $('#maison').hidden = ecran !== 'piste';
    $('#progres').hidden = ecran !== 'piste';
    $('#redire').hidden = ecran === 'accueil' || !window.speechSynthesis;
  }
  if (PAGE_EN) $('title').lang = 'en';
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', String(!mem.son)); b.setAttribute('aria-label', mem.son ? 'Couper le son' : 'Remettre le son'); }

  /* ───────────── l'accueil ───────────── */
  function accueil() {
    montrer('accueil');
    document.title = PAGE_EN ? 'The circus of words' : 'Le cirque des mots';
    animerAccueil();
  }
  // le chapiteau s'anime quelques secondes puis se pose : au repos, l'accueil ne coûte rien
  function animerAccueil() {
    var a = $('#accueil');
    a.classList.remove('vif'); void a.offsetWidth; a.classList.add('vif');
    clearTimeout(animerAccueil.t); animerAccueil.t = setTimeout(function () { a.classList.remove('vif'); }, 9500);
  }
  function dresserAccueil() {
    var fin = PAGE_EN ? 'of words' : 'des mots';
    if (PAGE_EN) { $('h1').lang = 'en'; $('h1').firstChild.textContent = 'The circus '; $('#heros').lang = 'en'; }
    var lettres = (PAGE_EN ? 'WORD' : 'MOTS').split('').map(function (l, i) { return '<b class="balle b' + i + '">' + l + '</b>'; }).join('');
    $('#heros').innerHTML = G.chapiteau() + '<div class="jongle">' + lettres + '</div><div class="capucine devant">' + G.renarde() + '</div>';
    var cs = ['#ffc93c', '#ff8fb0', '#6cc4ff', '#7fe0a8', '#ffc93c', '#ff8fb0', '#6cc4ff', '#7fe0a8'];
    $('#mot').innerHTML = fin.split('').map(function (l, i) { return l === ' ' ? ' ' : '<i style="--c:' + cs[i] + ';--d:' + (i * 0.12) + 's">' + l + '</i>'; }).join('');
  }

  /* ───────────── le programme ───────────── */
  // tout est ouvert d’emblée ; le numéro conseillé brille, rien n’est à débloquer
  function etoiles(n) { var s = ''; for (var i = 0; i < 3; i++) s += G.etoile(i < n ? 'et pleine' : 'et'); return s; }
  function regleDe(m) { return m.regle || D.REGLES[m.serie]; }
  function programme(dit) {
    var l = liste(), prochain = propose();
    montrer('programme');
    document.title = PAGE_EN ? 'The circus of words, the programme' : 'Le cirque des mots, le programme';
    $('#titreProgramme').textContent = typo(NOMS[etat.marche]);
    $('#marches').innerHTML = MARCHES.map(function (_, m) {
      var f = finie(m), i = m === etat.marche; return '<button type="button" class="marche' + (f ? ' faite' : '') + (i ? ' ici' : '') + '" data-m="' + m + '" aria-pressed="' + i + '" aria-label="' + nomMarche(m) + (f ? T(', réussie', ', done') : '') + '">' + (m || '★') + '</button>';
    }).join('');
    $('#capucineProgramme').innerHTML = G.renarde();
    $('#affiches').className = (petit() ? 'a4' : 'a7') + ' n' + l.length;
    $('#affiches').innerHTML = l.map(function (m, i) {
      var n = etoilesDe(m);
      return '<li><button type="button" class="affiche' + (n ? ' faite' : '') + (i === prochain ? ' prochaine' : '') + (m.id === 'spectacle' ? ' finale' : '') + '" data-i="' + i + '"' +
        ' aria-label="' + T('Numéro ', 'Act ') + (i + 1) + T(' : ', ': ') + h(m.titre) + (n ? T(', réussi', ', done') : '') + '">' +
        '<span class="num">' + (i + 1) + '</span><span class="vignette">' + icone(m.icone) + '</span><span class="nom">' + h(m.titre) + '</span>' +
        (m.sous && !petit() ? '<span class="sous">' + h(m.sous) + '</span>' : '') + '<span class="etoiles">' + etoiles(n) + '</span></button></li>';
    }).join('');
    $('#affichage').scrollTop = 0; var p = $('.affiche.prochaine'); if (p && p.scrollIntoView) p.scrollIntoView({ block: 'nearest' });
    var texte = l.every(etoilesDe) ? T('Tu as réussi tous les numéros ! Rejoue celui que tu veux.', 'You have done every act! Play any one again.') : petit() ? T('Choisis un numéro !', 'Choose an act!') : T('Choisis un numéro. Celui qui brille est fait pour toi, mais tous sont ouverts.', 'Choose an act. The shining one is right for you, but they are all open.');
    $('#bulleProgramme').textContent = typo(texte);
    dernierDit = texte;
    if (dit && parle()) dire(texte);
  }

  /* ───────────── une mission ───────────── */
  var rates = {};
  function lancer(i) {
    var m = liste()[i], r = regleDe(m);
    // un numéro raté se rejoue avec une réussite de moins à obtenir : on ne reste pas bloqué
    if (rates[m.serie + m.id]) r = { objectif: r.objectif - 1, total: r.total, lot: r.lot, court: r.court };
    etat.im = i; etat.mission = m; etat.regle = r;
    etat.file = m.tirage(Math.random, r.lot); etat.k = 0;
    etat.premiers = 0; etat.erreurs = 0; etat.resultats = [];
    montrer('piste');
    document.title = m.titre + (PAGE_EN ? ' · The circus of words' : ' · Le cirque des mots');
    $('#capucine').innerHTML = G.renarde();
    poser();
  }
  function prochain() {
    if (etat.k >= etat.file.length) etat.file = etat.file.concat(etat.mission.tirage(Math.random, etat.regle.lot));     // par précaution : un tirage suffit pour une partie
    return etat.file[etat.k++];
  }
  function majProgres() {
    var r = etat.regle, s = '', i, ol = $('#progres');
    for (i = 0; i < r.total; i++) s += '<li class="' + (i < etat.resultats.length ? (etat.resultats[i] ? 'or' : 'aidee') : i === etat.resultats.length ? 'ici' : '') + '">' + G.etoile('et') + '</li>';
    ol.setAttribute('aria-label', T(etat.premiers + ' réussies du premier coup, il en faut ' + r.objectif + ' sur ' + r.total, etat.premiers + ' right first time: you need ' + r.objectif + ' out of ' + r.total));
    ol.innerHTML = s;
  }

  function htmlSupport(q) {
    var s = q.support, med = s && s.img && (q.style !== 'images' && q.style !== 'malles' && !s.mot) ? '<span class="medaillon">' + G.img(s.img) + '</span>' : '';
    if (!s) return '';
    if (s.phrase) {
      return med + '<p class="phrase">' + s.phrase.map(function (m, i) { return (i && !m.p ? ' ' : '') + (m.vif ? '<mark>' + h(m.t) + '</mark>' : h(m.t)); }).join('') + '</p>';
    }
    if (s.paire) return med + '<p class="phrase paire"><span>' + h(s.paire[0]) + '</span><svg viewBox="0 0 48 24" aria-hidden="true"><path d="M2 12h38M30 3l11 9-11 9" fill="none"/></svg><span>' + h(s.paire[1]) + ' <span class="trou" id="trou"></span></span></p>';
    if (s.avant !== undefined) {
      var colle = /’$/.test(s.avant) || s.serre || !s.avant, ponct = !s.apres || /^[.,!?]/.test(s.apres);
      return med + '<p class="phrase' + (s.serre ? ' serre' : '') + '">' + (s.note ? '<small>' + h(s.note) + '</small>' : '') + h(s.avant) + (colle ? '' : ' ') + (ponct ? '<span class="ensemble"><span class="trou" id="trou"></span>' + h(s.apres.charAt(0)) + '</span>' + h(s.apres.slice(1)) : '<span class="trou" id="trou"></span> ' + h(s.apres)) + '</p>';
    }
    return (s.img ? '<span class="image">' + G.img(s.img, s.n) + '</span>' : '') + (s.mot ? '<p class="mot' + (s.grand ? ' grand' : '') + '">' + h(s.mot) + '</p>' : '');
  }
  function htmlOption(q, o, i) {
    var dedans, label = '';
    if (q.forme === 'tuiles') { var ponct = o.apres || (i === q.options.length - 1 ? '.' : ''); return '<span class="case"><button type="button" class="tuile" data-i="' + i + '">' + h(o.t) + '</button>' + (ponct ? '<span class="ponct">' + ponct + '</span>' : '') + '</span>'; }
    if (q.style === 'images') { dedans = G.img(o.img, o.n) + (o.t ? '<span>' + h(o.t) + '</span>' : ''); label = o.t ? '' : ' aria-label="' + o.nom + '"'; }
    else if (q.style === 'malles') dedans = G.malle(o.malle) + '<span>' + h(o.t) + '</span>';
    else if (q.style === 'signes') { dedans = '<b>' + o.t + '</b>'; label = ' aria-label="' + o.nom + '"'; }
    else dedans = '<span>' + h(o.t) + '</span>';
    return '<button type="button" class="option o' + i + '" data-i="' + i + '"' + label + '>' + dedans + '</button>';
  }

  var GESTES = { ranger: 1, etiq: 1, roues: 1, ordre: 1 };
  function consigne(t) { $('#consigne').textContent = typo(t); }
  function poser() {
    var q = D.question(prochain(), Math.random), sup = $('#support'), rep = $('#reponses');
    etat.q = q; etat.fautes = 0; etat.debut = Date.now(); etat.rate = false; etat.verrou = false; patience(350);
    majProgres();
    $('#numero').className = q.forme + ' ' + (q.style || '') + (q.support ? '' : ' seul') + ' n' + q.options.length;
    consigne(q.consigne);
    $('#aide').hidden = true; $('#aide').className = ''; $('#continuer').hidden = true;
    $('#bulle').classList.remove('longue');
    $('#capucine').className = 'capucine';
    rep.onclick = rep.onpointerdown = null;
    if (GESTES[q.forme]) {
      $('#numero').className = 'gestes ' + q.forme; sup.hidden = true; sup.innerHTML = ''; rep.classList.remove('entre');
      if (parle()) plusTard(function () { dire((q.dire || q.consigne) + (q.forme === 'ranger' && (petit() || q.scene) ? ' … ' + q.cartes[0].dire : '')); }, 250); else dernierDit = q.consigne;
      window.Gestes(rep, q, { h: h, G: G, T: T, son: son, fiche: D.FICHES[q.item.f], anglais: ANG, consigne: function (t) { consigne(t); dernierDit = t; },
        pret: function () { return !etat.verrou && !tropTot() && etat.ecran === 'piste'; },
        dire: function (t) { if (parle()) dire(t, true); },
        faute: function (aide) { etat.fautes++; if (etat.fautes > q.permis && !etat.rate) { etat.rate = true; etat.erreurs++; declarer(q, false); } expliquer(aide); },
        bien: function (n) { son.juste(n); if (!etat.rate && !etat.fautes) return; $('#aide').hidden = true; $('#bulle').classList.remove('longue'); $('#capucine').className = 'capucine'; },
        fini: function (el) { reussir(el); } });
      return;
    }
    sup.innerHTML = htmlSupport(q); sup.hidden = !q.support || (q.forme === 'tuiles');
    var opts = q.options.map(function (o, i) { return htmlOption(q, o, i); }).join('');
    rep.innerHTML = q.forme === 'tuiles' ? (q.support.img ? '<span class="medaillon">' + G.img(q.support.img) + '</span>' : '') + '<p class="bande">' + opts + '</p>' : opts;
    rep.classList.remove('entre'); void rep.offsetWidth; rep.classList.add('entre');
    if (parle()) plusTard(function () { dire(q.dire || q.consigne); }, 250); else dernierDit = q.consigne;
  }

  function fini() { var r = etat.regle; return etat.resultats.length >= r.total || (r.court && etat.premiers >= r.objectif); }

  // ce que la question fait travailler (joueurs/francais.js) : une seule déclaration par question, juste seulement si elle est réussie du premier coup
  var SAVOIRS = { unune: 'genre', quelun: 'genre', lela: 'genre', quelle: 'genre', lelales: 'genre', plusieurs: 'nombre', familles: 'familles', intrus: 'familles', contraires: 'contraires', rimes: 'rimes', signe: 'ponctuation', virgule: 'ponctuation', majuscule: 'ponctuation', nature: 'nature', verbe: 'verbe', sujet: 'sujet', feminin: 'feminin', pluriel: 'pluriel', determinant: 'accordsv', accord: 'accord', present: 'present', etreavoir: 'etreavoir', temps: 'temps' , participe: 'ppetre', fonction: 'complement', psimple: 'psimple', si: 'condit', passif: 'passif', relatif: 'relatifs', subjonctif: 'subj', codavant: 'ppavoir' };
  var HOMO = { a: 'homo1', est: 'homo1', son: 'homo1', mes: 'homo2' };
  function declarer(q, juste) {
    var fiche = D.FICHES[q.item.f];
    if (ANG) { if (joueur()) JR.resultat(juste); return; }      // la grammaire anglaise n'est pas un savoir de français : seul le niveau suit
    if (fiche) { if (fiche.savoir && window.Francais) Francais.dit(fiche.savoir, juste, Date.now() - etat.debut, 'cirque ' + JSON.stringify(q.item), Math.min(6, q.options.length)); return; }
    var it = q.item, s = SAVOIRS[it.k] === 'genre' && it.n === 3 ? 'nombre' : it.k === 'homophone' ? HOMO[it.c] || 'homo3' : it.k === 'futimp' ? it.t : it.k === 'participe' && it.aux === 'avoir' ? 'pcompose' : it.k === 'fonction' && it.c === 'S' ? 'sujet' : it.k === 'si' && it.c === 'f' ? 'futur' : SAVOIRS[it.k]; if (s && window.Francais) Francais.dit(s, juste, Date.now() - etat.debut, 'cirque ' + JSON.stringify(it), q.options.length);
  }
  function repondre(b) {
    var q = etat.q, i = +b.dataset.i;
    if (etat.verrou || tropTot() || etat.ecran !== 'piste' || b.disabled || b.classList.contains('faux')) return;
    if (i !== q.bonne) {
      b.classList.add('faux'); b.setAttribute('aria-disabled', 'true');
      son.oups();
      if (!etat.rate) { etat.rate = true; etat.erreurs++; declarer(q, false); }
      expliquer(q.options[i].aide || q.aide);
      return;
    }
    b.classList.add('juste');
    var trou = $('#trou'); if (trou && q.forme !== 'tuiles') { trou.textContent = q.options[i].t; trou.classList.add('plein'); }
    reussir(b);
  }
  function expliquer(aide) {
    var a = $('#aide'); a.className = 'truc'; a.innerHTML = '<b>' + T('Le truc de Capucine', 'Capucine’s tip') + '</b>' + h(aide); a.hidden = false;
    $('#bulle').classList.add('longue');
    $('#capucine').className = 'capucine explique';
    if (parle()) dire(aide, true);
  }
  // la question est réussie : du premier coup, elle donne une étoile ; sinon l'explication reste, et l'enfant continue quand il veut
  function reussir(b) {
    var q = etat.q; etat.verrou = true;
    var premier = !etat.rate; if (premier) declarer(q, true);
    etat.resultats.push(premier ? 1 : 0);
    if (premier) { etat.premiers++; son.juste(etat.premiers); gerbeSur(b, 22); } else son.ok();
    majProgres();
    var li = $('#progres').children[etat.resultats.length - 1]; if (li && premier) li.classList.add('pop');
    $('#capucine').className = 'capucine joie';
    var a2 = $('#aide');
    if (premier) { a2.className = 'bien'; a2.innerHTML = '<b>' + (petit() ? T('Bravo !', 'Well done!') : T('Exact !', 'Correct!')) + '</b>' + h(q.bilan); a2.hidden = false; }
    else { a2.className = 'truc vu'; if (a2.hidden) { a2.className = 'bien'; a2.innerHTML = '<b>' + T('Oui !', 'Yes!') + '</b>' + h(q.bilan); a2.hidden = false; } }
    if (parle()) dire((premier ? T('Bravo ! ', 'Well done! ') : T('Oui ! ', 'Yes! ')) + q.bilan + (premier ? '' : T(' Touche le bouton pour continuer.', ' Touch the button to go on.')), true);
    var suite = function () { if (fini()) finMission(); else poser(); };
    if (premier) plusTard(suite, petit() ? 2100 : GESTES[q.forme] ? 2000 : 1500);
    else { var c = $('#continuer'); c.hidden = false; c.onclick = function () { if (c.hidden) return; c.hidden = true; son.clic(); taire(); suite(); }; plusTard(function () { c.focus({ preventScroll: true }); }, 50); }
  }

  /* ───────────── fin d'une mission ───────────── */
  function finMission() {
    var m = etat.mission, r = etat.regle, l = liste(), gagne = etat.premiers >= r.objectif, n = 0, adresse = '', texte;
    toutArreter();
    if (gagne) {
      n = etat.erreurs === 0 ? 3 : etat.erreurs === 1 ? 2 : 1;
      var deja = etoilesDe(m), toutAvant = l.every(etoilesDe);
      mem.faits[m.serie][m.id] = Math.max(deja, n); noter();
      // un paquet de cartes par étape réussie, une seule fois (la raison fait foi)
      try { if (window.Paquet && Paquet.donner) adresse = Paquet.donner(petit() ? '4' : '7', 'cirque-mots-' + m.serie + '-' + m.id) || ''; } catch (e) { adresse = ''; }
      var tout = l.every(etoilesDe), dernier = tout && !toutAvant;
      $('#bravoTitre').textContent = dernier ? T('Quel spectacle !', 'What a show!') : n === 3 ? T('Parfait !', 'Perfect!') : T('Bravo !', 'Well done!');
      texte = dernier ? T('Tu as réussi tous les numéros de cette étape. Capucine te tire son chapeau !', 'You have done every act of this step. Capucine takes her hat off to you!')
        : petit() ? T('Tu as gagné ' + etat.premiers + ' étoiles : le numéro « ' + m.titre + ' » est réussi !', 'You have won ' + etat.premiers + ' stars: the act “' + m.titre + '” is done!')
        : T(etat.premiers + ' bonnes réponses du premier coup sur ' + r.total + ' : le numéro « ' + m.titre + ' » est réussi !', etat.premiers + ' right first time out of ' + r.total + ': the act “' + m.titre + '” is done!');
      if (dernier) son.fanfare(); else son.bravo();
      plusTard(function () { fete.gerbe(innerWidth * 0.3, innerHeight * 0.62, dernier ? 70 : 40); fete.gerbe(innerWidth * 0.7, innerHeight * 0.62, dernier ? 70 : 40); }, 200);
    } else {
      $('#bravoTitre').textContent = T('Presque !', 'Nearly!');
      rates[m.serie + m.id] = true;
      var cible = regleDe(m).objectif - 1, pl = etat.premiers > 1 ? 's' : '';
      texte = T((etat.premiers ? 'Tu as déjà ' + etat.premiers + ' étoile' + pl + ' !' : 'Les étoiles arrivent !') + ' Cette fois, il en faudra ' + cible + '. On rejoue ?', (etat.premiers ? 'You already have ' + etat.premiers + ' star' + pl + '!' : 'The stars are coming!') + ' This time you will need ' + cible + '. Shall we play again?');
      son.presque();
    }
    $('#bravoEtoiles').innerHTML = etoiles(n);
    $('#bravoEtoiles').className = 'n' + n;
    $('#bravoTexte').textContent = typo(texte);
    $('#retenir').innerHTML = '<b>' + T('À retenir', 'Remember') + '</b>' + h(m.retenir);
    var p = $('#paquet'); p.hidden = !adresse; if (adresse) p.href = adresse;
    var suivant = gagne && etat.im + 1 < l.length;
    $('#suivant').hidden = !suivant;
    $('#rejouer').textContent = gagne ? T('Rejouer', 'Play again') : T('Je recommence', 'Try again');
    $('#rejouer').className = gagne ? '' : 'gros';
    document.body.dataset.ecran = 'bravo'; patience(600);
    $('#bravo').hidden = false;
    $('#bravo').className = gagne ? 'gagne' : 'presque';
    (suivant ? $('#suivant') : $('#rejouer')).focus({ preventScroll: true });
    var bilan = texte + T(' À retenir : ', ' Remember: ') + m.retenir + (adresse ? T(' Tu gagnes un paquet de cartes !', ' You win a pack of cards!') : '');
    if (parle()) dire(bilan + (suivant ? T(' Touche le gros bouton pour continuer.', ' Touch the big button to go on.') : gagne ? '' : T(' Touche le gros bouton pour recommencer.', ' Touch the big button to try again.'))); else dernierDit = bilan;
  }

  /* ───────────── branchements ───────────── */
  function brancher() {
    document.querySelectorAll('.age').forEach(function (b) {
      b.addEventListener('click', function () { if (tropTot() || etat.ecran !== 'accueil') return; var p = +b.dataset.age; choisirMarche(voulue >= 0 && (voulue ? 7 : 4) === p && !finie(voulue) ? voulue : marche0(p)); son.clic(); programme(true); });
    });
    $('#affiches').addEventListener('click', function (e) { var b = e.target.closest('.affiche'); if (b && !b.disabled && !tropTot() && etat.ecran === 'programme') { son.clic(); lancer(+b.dataset.i); } });
    $('#reponses').addEventListener('click', function (e) { var b = e.target.closest('button[data-i]'); if (b) repondre(b); });
    $('#heros').addEventListener('click', function () { if (etat.ecran !== 'accueil') return; son.clic(); animerAccueil(); });
    $('#changer').addEventListener('click', function () { if (tropTot() || etat.ecran !== 'programme') return; son.clic(); accueil(); });
$('#marches').addEventListener('click', function (e) { var b = e.target.closest('.marche'); if (!b || tropTot() || etat.ecran !== 'programme') return; voulue = +b.dataset.m; choisirMarche(voulue); son.clic(); programme(true); $('.marche.ici').focus({ preventScroll: true }); });
    if (PAGE_EN) {      // on peut apprendre la grammaire de l'anglais, ou celle du français
      var cours = $('#cours'); cours.hidden = false; cours.lang = ANG ? 'fr' : 'en'; cours.textContent = ANG ? 'La grammaire du français' : 'English grammar';
      cours.addEventListener('click', function () { if (tropTot()) return; mem.cours = ANG ? 'fr' : ''; noter(); location.reload(); });
    }
    $('#maison').addEventListener('click', function () { if (etat.ecran !== 'piste') return; son.clic(); programme(false); });
    // les boutons du carton de fin : un seul toucher compte (le carton se ferme aussitôt)
    function fin(f) { return function () { if (tropTot() || $('#bravo').hidden) return; son.clic(); f(); }; }
    $('#suivant').addEventListener('click', fin(function () { lancer(etat.im + 1); }));
    $('#rejouer').addEventListener('click', fin(function () { lancer(etat.im); }));
    $('#versProgramme').addEventListener('click', fin(function () { programme(false); }));
    $('#redire').addEventListener('click', function () { if (!mem.son) { mem.son = true; noter(); majSon(); } dire(dernierDit, true); });
    $('#son').addEventListener('click', function () { mem.son = !mem.son; noter(); majSon(); if (!mem.son) taire(); else son.clic(); });
    document.addEventListener('visibilitychange', function () { document.body.classList.toggle('cache', document.hidden); if (document.hidden) { taire(); fete.stop(); } });
    document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
    window.addEventListener('pagehide', taire);
    document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && etat.ecran === 'piste') programme(false); });
    if (window.speechSynthesis) { choisirVoix(); try { if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); } catch (e) { /* tant pis */ } }
  }

  // ces endroits sont déjà dans la langue de la grammaire choisie : joueurs/langues.js n'y touche pas
  ['titreProgramme', 'affiches', 'bulleProgramme', 'marches', 'bulle', 'numero', 'bravoTitre', 'bravoTexte', 'retenir', 'rejouer', 'progres'].forEach(function (id) { $('#' + id).lang = LG; });
  if (ANG) { $('#continuer span').textContent = 'Go on'; $('#suivant').textContent = 'Next act'; $('#suivant').lang = 'en'; }
  dresserAccueil(); brancher(); majSon(); accueil();
  // pour les essais automatiques : l'exercice en cours, sans rien changer au jeu
  // (voir : afficher un exercice donné, pour contrôler la mise en page de chacun)
  window.__cirque = { etat: etat, marches: MARCHES, voir: function (marche, im, it) {
    choisirMarche(marche); var m = liste()[im];
    etat.im = im; etat.mission = m; etat.regle = regleDe(m); etat.file = [it]; etat.k = 0; etat.premiers = 0; etat.erreurs = 0; etat.resultats = [];
    montrer('piste'); $('#capucine').innerHTML = G.renarde(); poser();
  } };
})();
