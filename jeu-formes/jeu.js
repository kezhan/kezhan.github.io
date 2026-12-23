// L'atelier des formes : l'enveloppe du jeu (écrans, sons, voix, mémoire, enchaînement des défis).
// Les défis sont dans donnees.js, la géométrie dans geo.js, la manipulation dans etabli.js, les autres activités dans activites.js.
// Rien ne sort du navigateur : seuls l'avancement et le réglage du son sont gardés, sur l'appareil.
(function () {
  'use strict';
  var D = window.FORMES_DONNEES, G = window.FORMES_GEO, DS = window.FORMES_DESSIN, ET = window.FORMES_ETABLI, A = window.FORMES_ACTIVITES;
  var corps = document.body, calme = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
  function $(id) { return document.getElementById(id); }
  function el(tag, cls, html) { var e = document.createElement(tag); if (cls) e.className = cls; if (html != null) e.innerHTML = html; if (tag === 'button') e.type = 'button'; return e; }

  // ---------- mémoire locale ----------
  var CLE = 'jeu-formes', memo = { muet: false, fait: { '4': {}, '7': {} }, ou: { '4': {}, '7': {} }, fete: {} };
  try { var lu = JSON.parse(localStorage.getItem(CLE) || 'null'); if (lu && lu.fait && lu.ou) { memo = lu; memo.fete = memo.fete || {}; } } catch (e) { /* pas de mémoire : on joue quand même */ }
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* rien */ } }

  var etat = { age: null, atelier: null, i: 0, fini: false, scene: null, consigne: '', libre: false };
  var minuteries = [];
  function apres(ms, f) { var id = setTimeout(f, calme ? Math.min(ms, 250) : ms); minuteries.push(id); return id; }

  // ---------- sons (Web Audio) ----------
  var ctx = null;
  function audio() {
    if (!ctx) { var C = window.AudioContext || window.webkitAudioContext; if (C) { try { ctx = new C(); } catch (e) { ctx = null; } } }
    if (ctx && ctx.state === 'suspended') ctx.resume();
    return ctx;
  }
  function ton(f, quand, duree, type, vol, vers) {
    if (memo.muet) return; var c = audio(); if (!c) return;
    var t = c.currentTime + (quand || 0), o = c.createOscillator(), g = c.createGain();
    o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + duree);
    g.gain.setValueAtTime(0.0001, t); g.gain.linearRampToValueAtTime(vol || 0.14, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    o.connect(g); g.connect(c.destination); o.start(t); o.stop(t + duree + 0.05);
  }
  function souffle(quand, duree, vol, coupe) {
    if (memo.muet) return; var c = audio(); if (!c) return;
    var n = Math.floor(c.sampleRate * duree), b = c.createBuffer(1, n, c.sampleRate), d = b.getChannelData(0), i;
    for (i = 0; i < n; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / n);
    var s = c.createBufferSource(), f = c.createBiquadFilter(), g = c.createGain(), t = c.currentTime + (quand || 0);
    s.buffer = b; f.type = 'lowpass'; f.frequency.value = coupe || 600; g.gain.value = vol || 0.3;
    s.connect(f); f.connect(g); g.connect(c.destination); s.start(t);
  }
  var GAMME = [262, 294, 330, 392, 440, 523, 587, 659, 784, 880, 1047, 1175, 1319];
  var son = {
    tap: function () { ton(520, 0, 0.07, 'triangle', 0.1); },
    note: function (i, quand) { ton(GAMME[(i || 0) % GAMME.length], quand || 0, 0.26, 'triangle', 0.13); },
    bon: function () { ton(660, 0, 0.12, 'triangle', 0.13); ton(880, 0.09, 0.14, 'triangle', 0.13); ton(1320, 0.2, 0.3, 'triangle', 0.12); },
    faux: function () { ton(220, 0, 0.22, 'sine', 0.13, 165); },
    prend: function () { souffle(0, 0.05, 0.22, 1800); },
    bois: function () { souffle(0, 0.07, 0.5, 900); ton(180, 0, 0.09, 'sine', 0.2, 110); },
    cran: function () { ton(1300, 0, 0.03, 'square', 0.04); souffle(0, 0.03, 0.15, 3000); },
    clou: function (i) { ton(GAMME[(i || 0) % GAMME.length] * 2, 0, 0.3, 'sine', 0.1, GAMME[(i || 0) % GAMME.length] * 1.96); },
    trait: function () { souffle(0, 0.12, 0.25, 2600); },
    fanfare: function () { [523, 523, 659, 784, 659, 784, 1047].forEach(function (f, i) { ton(f, i * 0.15, i === 6 ? 0.8 : 0.2, 'triangle', 0.14); ton(f / 2, i * 0.15, 0.2, 'sine', 0.08); }); }
  };
  var sonEtabli = { prend: son.prend, tourne: son.cran, pose: function (n) { if (n) { son.bois(); son.note(n + 3, 0.04); } else son.bois(); } };

  // ---------- voix (celle de l'appareil, si elle existe) ----------
  var voix = null;
  function choisirVoix() { var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); voix = v.filter(function (x) { return x.localService; })[0] || v[0] || null; }
  if (window.speechSynthesis) { try { choisirVoix(); speechSynthesis.addEventListener('voiceschanged', choisirVoix); } catch (e) { /* pas de voix */ } }
  function parler(t) {
    if (memo.muet || !window.speechSynthesis || !t) return;
    try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(t.replace(/’/g, "'")); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.92; speechSynthesis.speak(u); } catch (e) { /* pas de voix */ }
  }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }

  // ---------- confettis en formes ----------
  function confettis(n) {
    if (calme) return;
    var c = el('div', 'confettis'), i, k, coul = ['rouge', 'bleu', 'jaune', 'vert', 'violet', 'orange', 'rose'];
    for (i = 0; i < n; i++) { k = el('i', ['rond', 'carre', 'tri'][i % 3]); k.style.cssText = 'left:' + (Math.random() * 100) + '%;--c:' + D.couleurs[coul[i % 7]] + ';--d:' + (Math.random() * 0.6) + 's;--x:' + (Math.random() * 30 - 15) + 'rem;--r:' + (Math.random() * 720 - 360) + 'deg'; c.appendChild(k); }
    corps.appendChild(c); setTimeout(function () { if (c.parentNode) c.parentNode.removeChild(c); }, 3200);
  }

  // ---------- écrans ----------
  function ecran(nom) {
    corps.dataset.ecran = nom;
    ['accueil', 'plan', 'jeu', 'final'].forEach(function (s) { $(s).hidden = s !== nom; });
    $('maison').hidden = nom === 'accueil' || nom === 'plan';
    $('fil').hidden = nom !== 'jeu';
  }
  function nettoyer() {
    minuteries.forEach(clearTimeout); minuteries = []; taire();
    if (etat.scene && etat.scene.detruire) etat.scene.detruire();
    etat.scene = null; ET.courant = null; etat.fini = false;
    $('etabli').innerHTML = ''; $('etabli').className = '';
    [].forEach.call($('actions').children, function (b) { b.hidden = true; b.onclick = null; b.classList.remove('appel'); });
    $('actions').querySelector('[data-action="effacer"] span').textContent = 'Effacer';
    $('consigne').className = ''; $('modele').hidden = true; $('bravo').hidden = true; $('guide').className = 'renarde';
  }
  function guide(humeur) { var g = $('guide'); g.className = 'renarde'; void g.offsetWidth; g.className = 'renarde ' + humeur; }

  // ---------- l'accueil et le plan des ateliers ----------
  function liste() { return D.ateliers[etat.age]; }
  function choisirAge(a) { etat.age = a; corps.dataset.age = a; plan(); }
  function plan() {
    nettoyer(); etat.atelier = null; etat.libre = false; ecran('plan');
    var ol = $('ateliers'), prochain = null; ol.innerHTML = ''; ol.className = 'n' + liste().length;
    liste().forEach(function (at, k) {
      var fait = !!memo.fait[etat.age][at.id], ou = memo.ou[etat.age][at.id] || 0, li = el('li'), b = el('button', 'atelier' + (fait ? ' ok' : ''));
      if (!fait && !prochain) { prochain = at; b.classList.add('prochain'); }
      b.innerHTML = '<span class="num">' + (k + 1) + '</span><span class="ico">' + DS.icone(at.id) + '</span><b>' + at.titre + '</b>' +
        '<span class="etat">' + (fait ? 'Terminé' : ou ? ou + ' sur ' + at.defis.length : at.defis.length + ' défis') + '</span>';
      b.style.setProperty('--i', k);
      b.addEventListener('click', function () { son.tap(); ouvrir(at); });
      li.appendChild(b); ol.appendChild(li);
    });
  }
  function ouvrir(at) {
    etat.atelier = at; etat.libre = false;
    etat.i = memo.ou[etat.age][at.id] || 0; if (etat.i >= at.defis.length) etat.i = 0;
    ecran('jeu'); defi();
  }

  // ---------- un défi ----------
  function consigneDe(d) {
    if (d.dire) return d.dire;
    var tourne;
    switch (d.t) {
      case 'trouver': return 'Touche ' + D.formes[d.forme].tout + '.';
      case 'poser':
        tourne = d.cases.some(function (c) { return c.t; });
        if (d.style === 'trous') return tourne ? 'Certaines formes sont tournées. Touche-les pour les tourner, puis glisse-les dans leur trou.' : 'Glisse chaque forme dans son trou.';
        return 'Glisse les formes à leur place pour faire ' + d.nom + '.' + (tourne ? ' Touche une forme pour la tourner.' : '');
      case 'comparer': case 'ranger': return A.consigneMesure(d);
      case 'suite': return d.ligne[d.ligne.length - 1] === null ? 'Quelle perle continue le collier ?' : 'Il manque une perle au milieu du collier. Laquelle ?';
      case 'couvrir': return 'Recouvre ' + d.nom + ' avec les 7 pièces du tangram.';
      case 'tracer': return d.miroir ? 'Voici la moitié d’un dessin : ' + d.nom + '. Trace l’autre moitié, comme dans un miroir.' : 'Reproduis ' + d.nom + ' sur le quadrillage de ' + (window.innerWidth >= window.innerHeight ? 'droite' : 'dessous') + ', de point en point.';
      default: return '';
    }
  }
  function dire(t, cls) { $('consigne').textContent = t; $('consigne').className = cls || ''; }
  function fil() {
    var ol = $('fil'), n = etat.libre ? 0 : etat.atelier.defis.length, i, li; ol.innerHTML = '';
    for (i = 0; i < n; i++) { li = el('li', i < etat.i ? 'ok' : i === etat.i ? 'ici' : ''); ol.appendChild(li); }
    ol.classList.toggle('long', n > 10);
  }
  function scene(d) {
    return {
      racine: $('etabli'), age: etat.age, son: son, calme: calme, fini: function () { return etat.fini; },
      bouton: function (nom, action) { var b = $('actions').querySelector('[data-action="' + nom + '"]'); b.hidden = false; b.onclick = function () { if (nom !== 'suivant' && etat.fini) return; son.tap(); action(); }; return b; },
      reussi: reussi, rate: rate
    };
  }
  function defi() {
    nettoyer(); fil();
    var d = etat.atelier.defis[etat.i], S = scene(d), E, r;
    etat.consigne = consigneDe(d); dire(etat.consigne);
    if (d.t === 'trouver' && d.forme) { $('modele').innerHTML = DS.modele(d.forme); $('modele').hidden = false; }
    $('etabli').className = 'type-' + d.t;
    if (d.t === 'poser' || d.t === 'couvrir') {
      var conf = { mode: d.t, son: sonEtabli, calme: calme, retourne: d.t === 'couvrir' }, k;
      for (k in d) conf[k] = d[k];
      conf.surReussite = function () {
        reussi(d.chute || (d.jeu === 'tangram' ? 'Bravo ! Voilà ' + d.nom + ', avec les 7 pièces.' : d.jeu === 'pavage' ? 'Bravo ! Pas un trou, pas un chevauchement.' : null),
          d.style === 'dessin' ? 'Bravo ! Voilà ' + d.nom + ' !' : 'Bravo ! Toutes les formes sont rangées.');
      };
      conf.surGeste = function (quoi) {
        if (quoi === 'tourne') rate('Presque ! Touche la forme pour la tourner.', true);
        else rate('Ce n’est pas la même forme. Cherche encore !');
      };
      E = ET.creer($('etabli'), conf); ET.courant = E; etat.scene = E;
      S.bouton('indice', function () { var x = E.indice(); if (x && x.gene) dire('Une pièce déjà posée gêne. Regarde où va celle qui clignote, et déplace les autres.', 'aie'); });
      if (d.t === 'couvrir') {
        S.bouton('tourner', function () { if (!E.tourner()) dire('Touche d’abord une pièce pour la choisir.', 'aie'); });
        S.bouton('retourner', function () { if (!E.retourner()) dire('Touche d’abord une pièce pour la choisir.', 'aie'); });
      }
    } else {
      r = A[d.t](d, S) || {}; etat.scene = r;
    }
    apres(450, function () { if (etat.age === '4') parler(etat.consigne); });
  }
  function reussi(chute, voixSeule) {
    if (etat.fini) return; etat.fini = true;
    var at = etat.atelier, texte = chute || voixSeule || 'Bravo !';
    $('etabli').classList.add('fini');
    [].forEach.call($('actions').children, function (b) { b.hidden = true; });
    son.bon(); guide('content'); confettis(26);
    dire(texte, 'chute'); if (etat.age === '4') apres(350, function () { parler(voixSeule || chute || 'Bravo !'); });
    if ($('fil').children[etat.i]) $('fil').children[etat.i].className = 'ok pop';
    memo.ou[etat.age][at.id] = etat.i + 1 < at.defis.length ? etat.i + 1 : 0;
    if (etat.i + 1 >= at.defis.length) memo.fait[etat.age][at.id] = true;
    garder();
    apres(650, function () {
      var b = $('actions').querySelector('[data-action="suivant"]'); b.hidden = false; b.classList.add('appel');
      b.onclick = function () { son.tap(); suivant(); };
      try { b.focus({ preventScroll: true }); } catch (e) { /* rien */ }
    });
  }
  var retourConsigne = 0;
  function rate(message, doux) {
    if (etat.fini) return;
    if (!doux) son.faux(); guide('doute'); dire(message, 'aie');
    if (etat.age === '4') parler(message);
    clearTimeout(retourConsigne); retourConsigne = apres(5200, function () { if (!etat.fini) dire(etat.consigne); });
  }
  function suivant() {
    var at = etat.atelier;
    if (etat.i + 1 < at.defis.length) { etat.i++; defi(); return; }
    // fin de l'atelier : une médaille, puis la fête si tout est fini
    var reste = liste().filter(function (x) { return !memo.fait[etat.age][x.id]; });
    if (!reste.length && !memo.fete[etat.age]) { finale(); return; }
    nettoyer(); dire(at.fin, 'chute');
    $('bravoIcone').innerHTML = DS.icone(at.id); $('bravoTexte').textContent = at.fin; $('bravo').hidden = false;
    $('bravoSuite').hidden = !reste.length; $('bravoSuite').onclick = function () { son.tap(); ouvrir(reste[0]); };
    son.fanfare(); confettis(70); guide('content');
    if (etat.age === '4') apres(900, function () { parler('Atelier terminé ! ' + at.fin); });
    try { (reste.length ? $('bravoSuite') : $('bravoPlan')).focus({ preventScroll: true }); } catch (e) { /* rien */ }
  }
  function finale() {
    nettoyer(); ecran('final'); memo.fete[etat.age] = true; garder();
    var a = etat.age, jour = new Date().toISOString().slice(0, 10), adresse = '', m = $('medailles');
    $('finalTitre').textContent = a === '4' ? 'Bravo, petit artisan !' : 'Te voilà maître des formes !';
    $('finalTexte').textContent = a === '4' ? 'Tu as fini tous les ateliers de Tangra. Tu connais les ronds, les carrés, les triangles et les rectangles !' :
      'Tangram, polygones, aires, géoplan, pavages : tu as réussi tous les ateliers de Tangra.';
    m.innerHTML = ''; liste().forEach(function (at, i) { var li = el('li', '', DS.icone(at.id)); li.style.setProperty('--i', i); m.appendChild(li); });
    // un paquet de cartes par âge et par jour : rejouer le même jour n'en redonne pas
    try { if (window.Paquet && typeof window.Paquet.donner === 'function') adresse = window.Paquet.donner(a, 'jeu-formes-' + a + '-' + jour) || ''; } catch (e) { adresse = ''; }
    $('paquet').hidden = !adresse; if (adresse) $('paquet').href = adresse;
    son.fanfare(); confettis(120); apres(900, function () { confettis(90); });
    apres(1200, function () { parler(a === '4' ? 'Bravo ! Tu as fini tous les ateliers !' : 'Bravo ! Te voilà maître des formes.'); });
  }

  // ---------- l'atelier libre ----------
  var FORMES_LIBRES = [{ f: 'rond', d: 2.4, k: 'rouge' }, { f: 'carre', c: 2.2, k: 'bleu' }, { f: 'tri', w: 2.6, h: 2.2, k: 'jaune' }, { f: 'rect', w: 3.4, h: 1.2, k: 'orange' }, { f: 'demi', d: 2.6, k: 'violet' },
    { f: 'rond', d: 1.4, k: 'jaune' }, { f: 'carre', c: 1.4, k: 'vert' }, { f: 'tri', w: 2.6, h: 2.2, k: 'vert' }, { f: 'rect', w: 2.6, h: 1, k: 'brun' }, { f: 'equerre', w: 2, h: 2, k: 'rose' },
    { f: 'ovale', w: 2.8, h: 1.6, k: 'turquoise' }, { f: 'tri', w: 1.6, h: 1.4, k: 'rouge' }, { f: 'rond', d: 1.4, k: 'ciel' }];
  function libre() {
    nettoyer(); etat.libre = true; etat.atelier = null; ecran('jeu'); fil();
    etat.consigne = etat.age === '4' ? 'Ici, tu fais ce que tu veux ! Glisse les formes pour inventer un dessin. Touche une forme pour la tourner.' : 'Atelier libre : invente tes propres figures avec les 7 pièces du tangram.';
    dire(etat.consigne); $('etabli').className = 'type-libre';
    var conf = etat.age === '4' ? { mode: 'libre', style: 'dessin', feuille: [9, 7], formes: FORMES_LIBRES, pas: 90 } : { mode: 'libre', style: 'dessin', feuille: [8, 7], pieces: D.tangram, pas: 45, retourne: true };
    conf.son = sonEtabli; conf.calme = calme;
    var E = ET.creer($('etabli'), conf), S = scene(); ET.courant = E; etat.scene = E;
    S.bouton('effacer', function () { E.melanger(); }).querySelector('span').textContent = 'Ranger';
    if (etat.age === '7') { S.bouton('tourner', function () { E.tourner(); }); S.bouton('retourner', function () { E.retourner(); }); }
    apres(450, function () { if (etat.age === '4') parler(etat.consigne); });
  }

  // ---------- branchements ----------
  $('guideAccueil').innerHTML = $('guide').innerHTML = $('guideFinal').innerHTML = DS.renard();
  [].forEach.call(document.querySelectorAll('[data-icone]'), function (e) { e.innerHTML = DS.icone(e.dataset.icone); });
  [].forEach.call(document.querySelectorAll('.tablier'), function (b) { b.addEventListener('click', function () { audio(); son.tap(); choisirAge(b.dataset.age); }); });
  $('maison').addEventListener('click', function () { son.tap(); if (etat.age) plan(); else ecran('accueil'); });
  $('changer').addEventListener('click', function () { son.tap(); nettoyer(); ecran('accueil'); });
  $('libre').addEventListener('click', function () { son.tap(); libre(); });
  $('bravoPlan').addEventListener('click', function () { son.tap(); plan(); });
  $('finPlan').addEventListener('click', function () { son.tap(); plan(); });
  $('redire').addEventListener('click', function () { parler($('consigne').textContent); guide('content'); });
  $('redire').hidden = !window.speechSynthesis;
  function majSon() { $('son').setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); $('son').setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('son').addEventListener('click', function () { memo.muet = !memo.muet; if (memo.muet) taire(); else son.tap(); majSon(); garder(); });
  majSon();
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && corps.dataset.ecran === 'jeu') plan(); });
  var attente = 0;
  window.addEventListener('resize', function () { clearTimeout(attente); attente = setTimeout(function () { if (etat.scene && etat.scene.redimension) etat.scene.redimension(); }, 120); });
  ecran('accueil');
  window.FORMES_JEU = { etat: etat, memo: memo };
})();
