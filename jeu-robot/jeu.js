/* Le robot explorateur : le jeu. L'enfant pose des blocs (en les touchant ou en les glissant), appuie sur « Partir »,
 * et Boulon exécute le programme pas à pas ; le bloc en cours s'allume. Une erreur n'est jamais punie : Boulon
 * s'arrête, montre où ça coince, et on corrige. La règle est dans niveaux.js, le dessin dans dessin.js ;
 * la progression est gardée dans localStorage, c'est tout. */
(function () {
  'use strict';
  var R = window.Robot, $ = function (i) { return document.getElementById(i); };
  var corps = document.body, calme = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
  var ETOILE = 'M24 5l5.6 12 13 1.6-9.6 9 2.5 13L24 34.2l-11.5 6.4 2.5-13-9.6-9 13-1.6z';
  var ICONES = {
    A: '<path d="M24 40V11M11 23 24 10l13 13"/>',
    G: '<path d="M34 41V27a8 8 0 0 0-8-8H12M21 9 11 19l10 10"/>',
    D: '<path d="M14 41V27a8 8 0 0 1 8-8h14M27 9l10 10-10 10"/>',
    P: '<path class="plein" d="M24 7l12 11-12 24-12-24z"/><path class="trait" d="M12 18h24M24 7l-4.500 11L24 42l4.500-24z"/>',
    R: '<path d="M37 28a13 13 0 1 1-4-13"/><path d="M36 5v11H25"/>',
    T: '<path d="M37 28a13 13 0 1 1-4-13"/><path d="M36 5v11H25"/><path d="M24 34V22M19 26l5-5 5 5"/>',
    S: '<path class="plein" d="M5 41c-1-9 4-17 12-17 9 0 14 8 13 17z"/><path d="M30 14a6 6 0 1 1 8.500 5.500c-2 1-2.500 2-2.500 4.500M36 31v.5"/>',
    F: '<path class="plein" d="' + ETOILE + '"/>'
  };
  var NOMS = { A: 'avance', G: 'à gauche', D: 'à droite', P: 'ramasse', R: 'répète', S: 'si obstacle', T: 'tant que libre', F: 'fonction' };
  var ARIA = { A: 'Avancer', G: 'Tourner à gauche', D: 'Tourner à droite', P: 'Ramasser', R: 'Répéter', S: 'Si obstacle', T: 'Tant que la voie est libre', F: 'Appeler ma fonction' };
  function icone(t) { return '<svg viewBox="0 0 48 48" aria-hidden="true">' + ICONES[t] + '</svg>'; }

  // ---------- l'âge exact du joueur, quand il y en a un ----------
  // Son cran ouvre la carte plus ou moins loin ; à trois ans l'île ne tourne pas et le chemin est montré ; les grandes missions suivent les premières.
  var JR = window.Joueurs, PREMIERES = R.NIVEAUX[7].length, toutes = R.NIVEAUX[7].concat(R.GRANDES);
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function grandes(age) { return age === '7' && !!joueur() && (cran() >= 8.8 || memo[7].slice(PREMIERES).some(Boolean) || memo[7].filter(Boolean).length >= PREMIERES); }
  function niveaux(age) { return grandes(age) ? toutes : R.NIVEAUX[age]; }
  function avance(age) { return joueur() ? JR.avance(R.AGES[age].slice(0, niveaux(age).length)) : 0; }
  // une page de la carte est finie quand tout y est réussi, à partir de la mission où ce joueur a commencé
  function pageFinie(i) { var n = niveaux(etat.age).length, a = i < PREMIERES ? 0 : PREMIERES, b = Math.min(n, a ? n : PREMIERES), d = avance(etat.age); if (d > a && d < b) a = d; for (; a < b; a++) if (!et3(etat.age, a)) return false; return true; }

  // ---------- la mémoire ----------
  // Une sauvegarde abîmée (autre chose qu'une liste d'étoiles de 0 à 3 par mission) est remise d'aplomb, jamais crue sur parole.
  var memo = { 4: [], 7: [], muet: false };
  try {
    var lu = JSON.parse(localStorage.getItem('robot-progres') || 'null');
    if (lu && typeof lu === 'object') {
      ['4', '7'].forEach(function (age) {
        var t = Array.isArray(lu[age]) ? lu[age] : [];
        for (var i = 0; i < (R.NIVEAUX[age].length + (age === '7' ? R.GRANDES.length : 0)) && i < t.length; i++) memo[age][i] = t[i] === 1 || t[i] === 2 || t[i] === 3 ? t[i] : 0;
      });
      memo.muet = lu.muet === true;
    }
  } catch (e) { /* pas de mémoire, ou mémoire illisible : on joue quand même */ }
  function garder() { try { localStorage.setItem('robot-progres', JSON.stringify(memo)); } catch (e) { /* rien */ } }

  // ---------- les sons et la voix ----------
  var ac = null, voix = null;
  function audio() {
    if (memo.muet) return null;
    if (!ac) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; try { ac = new A(); } catch (e) { return null; } }
    if (ac.state === 'suspended') { try { ac.resume(); } catch (e) { /* rien */ } }
    return ac;
  }
  function note(f, debut, duree, type, vol, f2) {
    var a = audio(); if (!a) return;
    try {
      var o = a.createOscillator(), g = a.createGain(), t = a.currentTime + (debut || 0);
      o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + duree);
      g.gain.setValueAtTime(0.0001, t); g.gain.linearRampToValueAtTime(vol || 0.12, t + 0.015); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
      o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.05);
    } catch (e) { /* pas de son */ }
  }
  var son = {
    pose: function () { note(560, 0, 0.09, 'triangle', 0.14); note(840, 0.05, 0.08, 'triangle', 0.08); },
    ote: function () { note(420, 0, 0.1, 'triangle', 0.1, 240); },
    pas: function () { note(300, 0, 0.07, 'square', 0.04); note(380, 0.09, 0.07, 'square', 0.04); },
    tourne: function () { note(500, 0, 0.16, 'sine', 0.09, 760); },
    prend: function () { [880, 1175, 1568, 2093].forEach(function (f, i) { note(f, i * 0.07, 0.22, 'sine', 0.1); }); },
    rien: function () { note(230, 0, 0.14, 'triangle', 0.1); },
    regarde: function () { note(900, 0, 0.06, 'sine', 0.05); note(1200, 0.07, 0.06, 'sine', 0.05); },
    oups: function () { note(392, 0, 0.2, 'triangle', 0.12); note(294, 0.18, 0.32, 'triangle', 0.12); },
    bravo: function () { [523, 659, 784, 1047, 1319].forEach(function (f, i) { note(f, i * 0.11, 0.34, 'triangle', 0.12); }); note(1047, 0.6, 0.5, 'sine', 0.08); }
  };
  // Sans voix française (le navigateur n'en a aucune, ou pas de synthèse du tout), on ne lit pas : une voix anglaise
  // qui lit du français ne se comprend pas. Le bouton « écouter » disparaît alors, et le jeu se joue aux images.
  var sansVoix = !window.speechSynthesis;
  function choisirVoix() {
    try {
      var toutes = speechSynthesis.getVoices(), v = toutes.filter(function (x) { return /^fr/i.test(x.lang); });
      voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
      sansVoix = toutes.length > 0 && !voix;
    } catch (e) { voix = null; sansVoix = true; }
    var b = $('redire'); if (b) b.hidden = sansVoix;
  }
  function dire(texte) {
    if (memo.muet || sansVoix || !texte) return;
    try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(texte); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* pas de voix */ }
  }
  // à 4 ans on ne lit pas : chaque écran se dit, et le bouton « écouter » le redit
  function annoncer(texte, tousAges) { etat.dit = R.typo(texte); if (tousAges || etat.age === '4') dire(etat.dit); }
  var ACCUEIL = 'Boulon le robot explore une planète pleine de cristaux. Tu as quatre ans ? Touche le premier robot. Tu as sept ans ? Touche le deuxième.';
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }

  // ---------- l'état ----------
  var scene = window.Dessin.creer($('scene'), calme);
  var decor = R.lire({ g: ['*.#..B', '......', '.#....', '....o.', '......', '>..#.*'] });   // derrière les panneaux : Boulon à gauche, la fusée à droite
  var etat = { age: '4', i: 0, niv: null, monde: null, max: 0, enCours: false, gagne: false, jeton: 0, rates: 0, indices: 0,
    apresEchec: false, fautif: 0, souleve: 0, consigne: null, verrou: 0, depart: 0 };
  // La variété : chaque mission a plusieurs vues (île tournée, île voisine). Le miroir est tiré une fois par partie.
  var miroir = Math.random() < 0.5, vues = {};
  function pret() { return performance.now() >= etat.verrou; }      // juste après un changement d'écran, un second toucher ne compte pas
  var prog = { main: [], fn: [] }, curseur = { seq: prog.main, i: 0 }, glisse = null;

  function total() { return R.compter(prog.main) + R.compter(prog.fn); }
  function trouver(id, seq) {
    var s = seq || null, listes = s ? [s] : [prog.main, prog.fn];
    for (var k = 0; k < listes.length; k++) {
      for (var i = 0; i < listes[k].length; i++) {
        var n = listes[k][i];
        if (n.id === id) return { seq: listes[k], i: i, n: n };
        if (n.c) { var r = trouver(id, n.c); if (r) return r; }
      }
    }
    return null;
  }
  function contient(seq, cible) { return seq === cible || seq.some(function (n) { return n.c && contient(n.c, cible); }); }
  function niveauDe(cible, seq, p) {      // combien de boîtes autour de cette suite
    if (seq === cible) return p;
    for (var i = 0; i < seq.length; i++) if (seq[i].c) { var r = niveauDe(cible, seq[i].c, p + 1); if (r >= 0) return r; }
    return -1;
  }
  function hauteur(n) { return n.c ? 1 + n.c.reduce(function (h, e) { return Math.max(h, hauteur(e)); }, 0) : 0; }
  function aF(n) { return n.t === 'F' || (n.c && n.c.some(aF)); }

  // ---------- les écrans ----------
  function mesurer() {
    document.documentElement.style.setProperty('--barre', $('barre').offsetHeight + 'px');
    var z = corps.dataset.ecran === 'jeu' ? $('zone').getBoundingClientRect() : { left: 0, top: 0, width: window.innerWidth, height: window.innerHeight };
    scene.zone({ x: z.left, y: z.top, w: Math.max(40, z.width), h: Math.max(40, z.height) });
  }
  function ecran(nom) {
    corps.dataset.ecran = nom;
    ['accueil', 'carte', 'jeu', 'final'].forEach(function (s) { $(s).hidden = s !== nom; });
    $('bravo').hidden = true; delete corps.dataset.gagne;
    var jeu = nom === 'jeu';
    $('maison').hidden = nom === 'accueil' || nom === 'carte';
    $('consigne').hidden = $('num').hidden = !jeu;
    $('redire').hidden = sansVoix; taire();
    etat.verrou = performance.now() + 350;
    if (!jeu) { etat.jeton++; etat.enCours = false; delete corps.dataset.marche; taire(); scene.charger(decor); scene.tamiser(0.3); }
    else scene.tamiser(0);
    mesurer();
  }
  function accueil() { delete corps.dataset.age; ecran('accueil'); noter('accueil'); annoncer(ACCUEIL, true); }

  // ---------- le bouton « retour » du navigateur et le rechargement ----------
  // Chaque écran a sa place dans l'historique : accueil, puis carte, puis mission. « Retour » remonte d'un cran au lieu de
  // quitter le jeu, et recharger la page rouvre la mission en cours. Si l'historique est interdit, le jeu marche sans.
  var sauts = 0, RANG = { accueil: 0, carte: 1, jeu: 2, final: 2 };
  function rang() { try { var h = history.state; return h && h.robot ? RANG[h.e] || 0 : 0; } catch (e) { return 0; } }
  function noter(e, i) {
    try {
      var ici = rang(), but = RANG[e], st = { robot: 1, e: e, age: etat.age, i: i || 0 };
      if (but < ici) { sauts++; history.go(but - ici); return; }
      if (but === 0) return;
      if (but === ici) { history.replaceState(st, ''); return; }
      if (but - ici === 2) history.pushState({ robot: 1, e: 'carte', age: etat.age, i: 0 }, '');
      history.pushState(st, '');
    } catch (err) { /* pas d'historique : tant pis */ }
  }
  function revenir(st) {      // afficher l'écran que l'historique demande
    if (!st || !st.robot || (st.age !== '4' && st.age !== '7') || st.e === 'accueil') { delete corps.dataset.age; ecran('accueil'); etat.dit = ACCUEIL; return; }
    etat.age = st.age; corps.dataset.age = st.age;
    var i = st.i | 0;
    if (st.e === 'jeu' && i >= 0 && i < niveaux(st.age).length && (i <= faits(st.age) || et3(st.age, i))) ouvrir(i, false, true);
    else carte(st.e === 'carte');      // l'écran final ne se rouvre pas : on montre la carte, et l'historique revient d'un cran avec elle
  }
  window.addEventListener('popstate', function (e) { if (sauts > 0) { sauts--; return; } revenir(e.state); });
  function et3(age, i) { var v = niveaux(age)[i]; return (v && memo[age][v.memo]) || 0; }      // les étoiles de la mission i (la sauvegarde garde la place d'origine)
  function prochaine(age) { var n = 0; while (et3(age, n)) n++; return n; }      // la première mission pas encore réussie
  // jusqu'où c'est ouvert : autant de missions que de réussites, pour qu'une ancienne partie ne perde rien
  function faits(age) { return Math.max(prochaine(age), memo[age].filter(Boolean).length, avance(age), proposee(age)); }
  // la mission proposée : la première pas encore réussie, à partir de là où la carte s'ouvre pour ce joueur
  function proposee(age) { var i, a = avance(age), n = niveaux(age).length; for (i = a; i < n; i++) if (!et3(age, i)) return i; return prochaine(age); }
  // l'île de la mission vue de haut, en tout petit : rochers, trous, cristaux, fusée, et le robot
  function ile(g) {
    var s = '', w = 0; g.forEach(function (l, y) { w = Math.max(w, l.length); l.split('').forEach(function (c, x) {
      var X = x * 10, Y = y * 10; if (c === 'o') return;
      s += '<rect x="' + (X + .5) + '" y="' + (Y + .5) + '" width="9" height="9" rx="2" fill="#f0a26b"/>' + (c === '#' ? '<circle cx="' + (X + 5) + '" cy="' + (Y + 5) + '" r="3.6" fill="#6b5b7d"/>' : c === '*' ? '<path d="M' + (X + 5) + ' ' + (Y + 1) + 'l3 4-3 4-3-4z" fill="#17b3a3"/>' : c === 'B' ? '<path d="M' + (X + 5) + ' ' + (Y + 1) + 'q3 3 2 7h-4q-1-4 2-7z" fill="#e2473b"/>' : '<>v^'.indexOf(c) >= 0 ? '<circle cx="' + (X + 5) + '" cy="' + (Y + 5) + '" r="3.8" fill="#35245c"/><circle cx="' + (X + 5) + '" cy="' + (Y + 5) + '" r="1.6" fill="#fff"/>' : '');
    }); });
    return '<svg class="ile" viewBox="0 0 ' + w * 10 + ' ' + g.length * 10 + '" aria-hidden="true">' + s + '</svg>';
  }
  function carte(sansNoter, page) {
    var liste = $('balises'), niv = niveaux(etat.age), ouvert = faits(etat.age), suite = proposee(etat.age), deux = niv.length > PREMIERES, loin = deux && (typeof page === 'boolean' ? page : suite >= PREMIERES && suite < niv.length);
    $('autrePage').hidden = !deux; $('autrePage').textContent = loin ? 'Premières missions' : 'Grandes missions'; etat.loin = loin;
    liste.textContent = '';
    niv.forEach(function (v, i) {
      if (deux && loin !== i >= PREMIERES) return;
      var li = document.createElement('li'), b = document.createElement('button'), et = et3(etat.age, i);
      b.type = 'button'; b.className = et ? 'fait' : 'ouvert' + (i !== suite ? ' calme' : ''); b.disabled = false;
      b.setAttribute('aria-label', 'Mission ' + (i + 1) + ' : ' + v.titre + (et ? ', réussie' : ''));
      b.innerHTML = '<b>' + (i + 1) + '</b>' + ile(v.g) + '<span class="nom">' + R.typo(v.titre) + '</span><span class="et">' + [1, 2, 3].map(function (k) { return '<i' + (k <= et ? ' class="on"' : '') + '></i>'; }).join('') + '</span>' + (v.bogue ? '<em>bogue</em>' : '');
      b.addEventListener('click', function () { if (!pret()) return; audio(); son.pose(); ouvrir(i); });
      li.appendChild(b); liste.appendChild(li);
    });
    ecran('carte');
    annoncer(ouvert < niv.length ? 'Voici les missions. Touche le rond qui bouge : c’est la mission ' + (suite + 1) + ' !' : 'Toutes les missions sont réussies ! Touche celle que tu veux refaire.');
    if (sansNoter !== true) noter('carte');
  }

  // ---------- la consigne ----------
  function montrer(titre, texte, alerte) {
    texte = R.typo(texte); titre = R.typo(titre);
    $('titre').textContent = titre; $('texte').textContent = texte;
    var c = $('consigne'); c.classList.remove('alerte'); void c.offsetWidth; c.classList.toggle('alerte', !!alerte);
    etat.dit = texte;
    mesurer();
  }
  function consigne() {
    var n = etat.niv;
    montrer(n.titre, etat.age === '4' ? n.dit : n.mot, false);
  }

  // ---------- ouvrir une mission ----------
  // meme : rejouer exactement la même île (« Refaire ») ; sinon une autre vue de la mission est tirée au hasard.
  function ouvrir(i, meme, sansNoter) {
    var cle = etat.age + '-' + i, liste = etat.age === '4' && joueur() && cran() < 4 ? R.variantes(niveaux('4')[i], false).slice(0, 1) : R.variantes(niveaux(etat.age)[i], miroir), niv = meme === true && etat.niv && etat.i === i ? etat.niv : null;
    if (!niv) {
      var choix = liste.filter(function (v) { return v.vue !== vues[cle]; });
      niv = (choix.length ? choix : liste)[Math.floor(Math.random() * (choix.length || liste.length))];
    }
    vues[cle] = niv.vue; R.courant = niv;
    etat.i = i; etat.niv = niv; etat.monde = R.lire(niv); etat.max = niv.max; etat.rates = 0; etat.indices = 0;
    etat.enCours = false; etat.gagne = false; etat.apresEchec = false; etat.fautif = 0; etat.jeton++; etat.parti = false;
    prog.main = R.analyser(niv.bogue || ''); prog.fn = R.analyser(niv.bogueFn || '');
    curseur = { seq: prog.main, i: prog.main.length };
    ecran('jeu');
    $('num').textContent = (i + 1) + ' / ' + niveaux(etat.age).length;
    $('blocFn').hidden = niv.cmd.indexOf('F') < 0;
    $('indice').classList.remove('appel');
    scene.charger(etat.monde); scene.piste(null);
    if (etat.age === '4' && joueur() && cran() < 4) scene.piste(chemin());      // à trois ans, les petits points montrent le chemin dès le début
    palette(); rendre(); consigne(); actions(); mesurer();
    if (sansNoter !== true) noter('jeu', i);
    if (etat.age === '4') dire(niv.dit);
  }
  function palette() {
    var p = $('palette'); p.textContent = '';
    etat.niv.cmd.split('').forEach(function (t) {
      var b = document.createElement('button');
      b.type = 'button'; b.className = 'bloc b-' + t; b.dataset.t = t; b.dataset.nom = NOMS[t]; b.setAttribute('aria-label', ARIA[t]); b.innerHTML = icone(t);
      b.addEventListener('click', function (e) { if (e.detail === 0) ajouter(t); });     // au clavier seulement : le doigt et la souris passent par pointerup
      p.appendChild(b);
    });
  }
  function actions() {
    var b = $('partir');
    b.classList.toggle('marche', etat.enCours);
    b.setAttribute('aria-label', etat.enCours ? 'Arrêter' : 'Partir');
    b.querySelector('.mot').textContent = etat.enCours ? 'Stop' : 'Partir';
    $('effacer').disabled = $('indice').disabled = etat.enCours || etat.gagne;
    b.disabled = etat.gagne;
  }

  // ---------- dessiner le programme ----------
  function curseurEl() { var e = document.createElement('span'); e.className = 'curseur'; e.setAttribute('aria-hidden', 'true'); return e; }
  function blocEl(n) {
    var el = document.createElement('div');
    el.className = 'bloc b-' + n.t + (n.c ? ' boite' : '') + (etat.souleve === n.id ? ' souleve' : '') + (etat.fautif === n.id ? ' fautif' : '');
    el.dataset.id = n.id; el.dataset.t = n.t; el.tabIndex = 0; el.setAttribute('role', 'button'); el.setAttribute('aria-label', ARIA[n.t] + (n.c ? ' : une boîte, toucher pour poser des blocs dedans' : ' : toucher pour enlever'));
    if (n.c) {
      var tete = document.createElement('div'); tete.className = 'tete';
      tete.innerHTML = icone(n.t) + (n.t === 'R'
        ? '<button type="button" class="pm" data-d="-1" aria-label="Une fois de moins">−</button><b class="fois">' + n.n + '</b><button type="button" class="pm" data-d="1" aria-label="Une fois de plus">+</button><span class="mot">fois</span>'
        : '<span class="mot">' + NOMS[n.t] + '</span>') + '<button type="button" class="ote" aria-label="Enlever cette boîte">×</button>';
      var s = document.createElement('div'); s.className = 'suite';
      remplir(s, n.c); el.appendChild(tete); el.appendChild(s);
    } else el.innerHTML = icone(n.t);
    return el;
  }
  function remplir(el, seq) {
    var plein = total() >= etat.max, ici = curseur.seq === seq && !plein && !etat.gagne;
    el.textContent = ''; el._seq = seq;
    seq.forEach(function (n, i) { if (ici && curseur.i === i) el.appendChild(curseurEl()); el.appendChild(blocEl(n)); });
    if (ici && curseur.i >= seq.length) el.appendChild(curseurEl());
    else if (etat.age !== '4' && !plein && !etat.gagne) { var f = document.createElement('span'); f.className = 'fin'; f.setAttribute('aria-hidden', 'true'); el.appendChild(f); }   // toucher ici : la suite continue là
    if (etat.age === '4' && seq === prog.main) {
      for (var k = total() + (ici ? 1 : 0); k < etat.max; k++) { var t = document.createElement('span'); t.className = 'trou'; t.setAttribute('aria-hidden', 'true'); el.appendChild(t); }
    }
  }
  function rendre() {
    if (!contient(prog.main, curseur.seq) && !contient(prog.fn, curseur.seq)) curseur = { seq: prog.main, i: prog.main.length };
    curseur.i = Math.min(curseur.i, curseur.seq.length);
    remplir($('prog'), prog.main); remplir($('fn'), prog.fn);
    var n = total(), c = $('compte');
    c.textContent = n + ' / ' + etat.max + ' blocs'; c.classList.toggle('plein', n >= etat.max);
    // la case où le prochain bloc se posera reste toujours visible, même quand le programme défile (petits écrans)
    var cur = $('feuille').querySelector('.curseur'), f = cur && cur.closest('.racine');
    if (cur && !glisse && f.scrollHeight > f.clientHeight + 1) {
      var rc = cur.getBoundingClientRect(), rf = f.getBoundingClientRect();
      if (rc.bottom > rf.bottom - 4) f.scrollTop += rc.bottom - rf.bottom + 8; else if (rc.top < rf.top + 4) f.scrollTop -= rf.top - rc.top + 8;
    }
    inviter();
  }
  // Pour qui ne lit pas encore (et n'entend peut-être pas la consigne) : à 4 ans, le bloc à toucher bat doucement tant que
  // le programme est vide, puis c'est le bouton vert, jusqu'au premier départ.
  function inviter() {
    var petit = etat.age === '4' && !etat.enCours && !etat.gagne && !etat.rates && !etat.parti, vide = !prog.main.length;
    Array.prototype.forEach.call($('palette').children, function (b, k) { b.classList.toggle('invite', petit && vide && k === 0 && etat.i < 3); });
    $('partir').classList.toggle('invite', petit && !vide);
  }
  function refus(texte) {
    son.rien();
    var c = $('compte'); c.classList.remove('secoue'); void c.offsetWidth; c.classList.add('secoue');
    montrer('Attends…', texte, true); if (etat.age === '4') dire(texte);
  }

  // ---------- modifier le programme ----------
  function apresModif() {
    if (etat.apresEchec) { etat.apresEchec = false; scene.remettre(); consigne(); }
    else if ($('consigne').classList.contains('alerte')) consigne();
    etat.fautif = 0;
    rendre();
  }
  function ajouter(t, cible) {
    if (etat.enCours || etat.gagne) return false;
    var c = cible || curseur;
    if (total() >= etat.max) { refus(etat.age === '4' ? 'Il n’y a plus de place. Touche une flèche du haut pour l’enlever.' : 'Tu n’as que ' + etat.max + ' blocs. Touche un bloc posé pour l’enlever… ou trouve plus court !'); return false; }
    if (t === 'F' && contient(prog.fn, c.seq)) { refus('La fonction ne peut pas s’appeler elle-même.'); return false; }
    var niveau = Math.max(niveauDe(c.seq, prog.main, 0), niveauDe(c.seq, prog.fn, 0));
    if ((t === 'R' || t === 'S' || t === 'T') && niveau >= 2) { refus('Pas plus de deux boîtes l’une dans l’autre.'); return false; }
    var n = { id: R.id(), t: t };
    if (t === 'R') { n.n = 2; n.c = []; } else if (t === 'S' || t === 'T') n.c = [];
    c.seq.splice(Math.min(c.i, c.seq.length), 0, n);
    curseur = n.c ? { seq: n.c, i: 0 } : { seq: c.seq, i: Math.min(c.i, c.seq.length) + 1 };
    son.pose(); apresModif();
    return true;
  }
  function enlever(id) {
    if (etat.enCours || etat.gagne) return;
    var r = trouver(id); if (!r) return;
    r.seq.splice(r.i, 1); curseur = { seq: r.seq, i: r.i };
    son.ote(); apresModif();
  }
  function deplacer(id, cible) {
    var r = trouver(id); if (!r) return;
    if (r.n.c && contient(r.n.c, cible.seq)) return;
    var niveau = Math.max(niveauDe(cible.seq, prog.main, 0), niveauDe(cible.seq, prog.fn, 0));
    if (niveau + hauteur(r.n) > 2) { refus('Pas plus de deux boîtes l’une dans l’autre.'); return; }
    if (contient(prog.fn, cible.seq) && aF(r.n)) { refus('La fonction ne peut pas s’appeler elle-même.'); return; }
    var i = cible.i; r.seq.splice(r.i, 1); if (r.seq === cible.seq && r.i < i) i--;
    cible.seq.splice(i, 0, r.n); curseur = { seq: cible.seq, i: i + 1 };
    son.pose(); apresModif();
  }
  function effacer() {
    if (etat.enCours || etat.gagne) return;
    prog.main = R.analyser(etat.niv.bogue || ''); prog.fn = R.analyser(etat.niv.bogueFn || '');
    curseur = { seq: prog.main, i: prog.main.length };
    son.ote(); etat.apresEchec = true; apresModif();
  }

  // ---------- toucher ou glisser les blocs ----------
  function cibleSous(x, y) {
    var el = document.elementFromPoint(x, y), s = el && el.closest ? el.closest('.suite') : null;
    if (!s || !s._seq) return null;
    if (glisse && glisse.id && s.closest('[data-id="' + glisse.id + '"]')) return null;
    var blocs = Array.prototype.filter.call(s.children, function (e) { return e.classList.contains('bloc'); }), i = blocs.length;
    for (var k = 0; k < blocs.length; k++) {
      var r = blocs[k].getBoundingClientRect();
      if (y < r.top - 3 || (y <= r.bottom + 3 && x < r.left + r.width / 2)) { i = k; break; }
    }
    return { seq: s._seq, i: i };
  }
  var atelier = $('atelier');
  atelier.addEventListener('pointerdown', function (e) {
    if (etat.enCours || etat.gagne || e.button || glisse || !pret()) return;
    if (e.target.closest('.pm, .ote, #actions')) return;
    var el = e.target.closest('.bloc, .suite');
    if (!el) return;
    audio();
    if (el.classList.contains('suite')) { if (el._seq) { curseur = { seq: el._seq, i: el._seq.length }; rendre(); } return; }
    glisse = { p: e.pointerId, x: e.clientX, y: e.clientY, t: el.dataset.t, id: el.dataset.id ? +el.dataset.id : 0, el: el, actif: false, fantome: null };
    try { atelier.setPointerCapture(e.pointerId); } catch (err) { /* rien */ }
    e.preventDefault();
  });
  atelier.addEventListener('pointermove', function (e) {
    if (!glisse || e.pointerId !== glisse.p) return;
    if (!glisse.actif) {
      if (Math.abs(e.clientX - glisse.x) + Math.abs(e.clientY - glisse.y) < 12) return;
      glisse.actif = true;
      var r = glisse.el.getBoundingClientRect(), f = glisse.el.cloneNode(true);
      f.classList.add('fantome'); f.removeAttribute('data-id'); f.style.width = r.width + 'px'; f.style.height = r.height + 'px';
      glisse.dx = e.clientX - r.left; glisse.dy = e.clientY - r.top; glisse.fantome = f; document.body.appendChild(f);
      if (glisse.id) { etat.souleve = glisse.id; rendre(); }
    }
    glisse.fantome.style.transform = 'translate(' + (e.clientX - glisse.dx) + 'px,' + (e.clientY - glisse.dy) + 'px) rotate(-4deg)';
    var c = cibleSous(e.clientX, e.clientY);
    if (c && (c.seq !== curseur.seq || c.i !== curseur.i)) { curseur = c; rendre(); }
  });
  function lacher(e, annule) {
    if (!glisse || e.pointerId !== glisse.p) return;
    var g = glisse; glisse = null; etat.souleve = 0;
    try { atelier.releasePointerCapture(e.pointerId); } catch (err) { /* rien */ }
    if (g.fantome) g.fantome.remove();
    if (annule || etat.enCours || etat.gagne) { rendre(); return; }      // Boulon est parti entre-temps (un autre doigt sur « Partir ») : on ne touche plus au programme
    if (!g.actif) {      // un simple toucher : un bloc de la palette se pose, un bloc posé s'enlève, une boîte s'ouvre pour recevoir la suite
      var r = g.id ? trouver(g.id) : null;
      if (r && r.n.c) { curseur = { seq: r.n.c, i: r.n.c.length }; rendre(); }
      else if (r) enlever(g.id); else if (!g.id) ajouter(g.t);
      return;
    }
    glisse = g; var c = cibleSous(e.clientX, e.clientY); glisse = null;
    if (g.id) {
      if (c) deplacer(g.id, c);
      else { var f = $('feuille').getBoundingClientRect(); if (e.clientX < f.left || e.clientX > f.right || e.clientY < f.top || e.clientY > f.bottom) enlever(g.id); else rendre(); }
    } else if (c) ajouter(g.t, c);
    rendre();
  }
  atelier.addEventListener('pointerup', function (e) { lacher(e, false); });
  atelier.addEventListener('pointercancel', function (e) { lacher(e, true); });
  $('feuille').addEventListener('click', function (e) {
    var o = e.target.closest('.ote'); if (o && !etat.enCours && !etat.gagne) { audio(); enlever(+o.closest('.bloc').dataset.id); return; }
    var b = e.target.closest('.pm'); if (!b || etat.enCours || etat.gagne) return;
    var r = trouver(+b.closest('.bloc').dataset.id); if (!r) return;
    var n = Math.max(2, Math.min(12, r.n.n + (+b.dataset.d)));
    if (n === r.n.n) { son.rien(); return; }
    r.n.n = n; audio(); son.pose(); apresModif();
  });
  $('feuille').addEventListener('keydown', function (e) {
    if ((e.key === 'Enter' || e.key === ' ' || e.key === 'Delete' || e.key === 'Backspace') && e.target.classList.contains('bloc')) { e.preventDefault(); enlever(+e.target.dataset.id); }
  });

  // ---------- partir ----------
  function elBloc(id) { return id ? $('feuille').querySelector('[data-id="' + id + '"]') : null; }
  function eteindre() { Array.prototype.forEach.call($('feuille').querySelectorAll('.actif, .appel, .vrai, .faux'), function (e) { e.classList.remove('actif', 'appel', 'vrai', 'faux'); }); }
  function allumer(p) {
    var el = elBloc(p.n), via = elBloc(p.via);
    if (via) via.classList.add('appel');
    if (!el) return;
    el.classList.add('actif');
    if (p.type === 'S' || p.type === 'T') el.classList.add(p.vrai ? 'vrai' : 'faux');
    if (p.type === 'R') { var f = el.querySelector('.fois'); if (f) f.textContent = p.tour + '/' + trouver(p.n).n.n; }
    if (el.scrollIntoView) { try { el.scrollIntoView({ block: 'nearest', inline: 'nearest' }); } catch (e) { /* rien */ } }
  }
  function jouer(p) {
    var T = etat.age === '4' ? 600 : 430;
    switch (p.type) {
      case 'A': son.pas(); return scene.aller(p.x, p.y, T);
      case 'G': case 'D': son.tourne(); return scene.tourner(p.d, T * 0.8);
      case 'P': if (p.k >= 0) { son.prend(); return scene.prendre(p.k, T * 1.2); } son.rien(); return scene.hausser(T);
      case 'R': return scene.pause(T * 0.35);
      case 'S': case 'T': son.regarde(); scene.eclair(p.cx, p.cy, p.vrai === (p.type === 'S') ? '#ff9f43' : '#7df6ff', T); return scene.pause(T * 0.75);
      case 'F': return scene.pause(T * 0.4);
      case 'bute': son.oups(); return scene.cogner(p.cx, p.cy, T * 1.1, true);
      case 'vide': son.oups(); return scene.cogner(p.cx, p.cy, T * 1.1, false);
    }
    return scene.pause(50);
  }
  function arreter() {
    etat.jeton++; etat.enCours = false; delete corps.dataset.marche;
    scene.remettre(); rendre(); actions();
  }
  function partir() {
    if (etat.gagne || !pret()) return;
    if (etat.enCours) { if (performance.now() - etat.depart > 450) arreter(); return; }      // un double toucher sur « Partir » ne l'arrête pas aussitôt
    audio(); taire();
    var res = R.executer(etat.monde, prog.main, prog.fn);
    if (res.fin === 'rien') { refus(etat.age === '4' ? 'Pose d’abord des flèches. Touche une flèche de couleur.' : 'Pose d’abord des blocs dans le programme.'); return; }
    var jeton = ++etat.jeton, i = 0;
    etat.depart = performance.now(); etat.parti = true;
    etat.enCours = true; etat.apresEchec = false; etat.fautif = 0; corps.dataset.marche = '1';
    scene.remettre(); consigne(); rendre(); actions();
    // un programme sans fin (400 pas et toujours pas arrivé) : inutile de tout regarder, Boulon s'arrête au bout de 40 pas
    var pas = res.fin === 'long' ? res.pas.slice(0, 40) : res.pas;
    function suite() {
      if (jeton !== etat.jeton) return;
      eteindre();
      if (i >= pas.length) {
        etat.enCours = false; delete corps.dataset.marche; rendre();
        if (res.fin === 'gagne') reussi(jeton); else expliquer(res);
        actions(); return;
      }
      var p = pas[i++]; allumer(p);
      jouer(p).then(suite);
    }
    scene.pause(260).then(suite);
  }

  // ---------- quand ça ne marche pas : Boulon montre où ----------
  function expliquer(res) {
    var d = res.pas[res.pas.length - 1], m = etat.monde, petit = etat.age === '4', texte, k;
    var ramasse = petit ? 'le bloc cristal' : 'le bloc « ramasse »';
    etat.rates++; etat.apresEchec = true;
    if (res.fin === 'bute' || res.fin === 'vide') {
      etat.fautif = d.n; scene.anneau(d.cx, d.cy, '#ff6b5a'); scene.bulle('!'); scene.humeur('oups');
      var trou = res.fin === 'vide' && d.cx >= 0 && d.cy >= 0 && d.cx < m.l && d.cy < m.h;
      // a-t-il tourné juste avant, et l'autre côté était-il libre ? Alors c'est le virage qui est faux, pas le pas.
      var virage = null;
      for (k = res.pas.length - 2; k >= 0 && !virage; k--) { var t = res.pas[k].type; if (t === 'G' || t === 'D') virage = res.pas[k]; else if (t === 'A' || t === 'P') break; }
      if (virage) { var autre = (virage.d + 2) % 4; if (!R.libre(m, d.x + R.DIRS[autre][0], d.y + R.DIRS[autre][1])) virage = null; }
      texte = (res.fin === 'bute' ? 'Aïe, un rocher devant Boulon ! ' : trou ? 'Stop ! Un trou devant Boulon ! ' : 'Stop ! C’est le bord de l’île ! ') +
        (petit ? 'La flèche entourée de rouge' : 'Le bloc entouré de rouge') + ' le fait avancer quand même. ' +
        (virage ? 'Juste avant, il a tourné du mauvais côté.' : 'Il y a un pas de trop, ou il fallait tourner avant.');
    } else if (res.fin === 'cristaux') {
      var dessus = false, survole = false, vain = null;
      m.cristaux.forEach(function (q, j) {
        if (res.pris[j]) return;
        scene.anneau(q.x, q.y, '#ffd84a');
        if (q.x === res.etat.x && q.y === res.etat.y) dessus = true;
        if (res.pas.some(function (p) { return p.type === 'A' && p.x === q.x && p.y === q.y; })) survole = true;
      });
      for (k = 0; k < res.pas.length && !vain; k++) if (res.pas[k].type === 'P' && res.pas[k].k < 0) vain = res.pas[k];
      scene.bulle('?'); son.rien();
      if (vain) { etat.fautif = vain.n; texte = 'Boulon a voulu ramasser sur une case vide : regarde le bloc entouré de rouge. Il doit d’abord arriver sur le cristal, au rond jaune.'; }
      else if (dessus) texte = 'Boulon est sur le cristal, mais il ne l’a pas ramassé. Il manque ' + ramasse + ' !';
      else if (survole) texte = 'Boulon est passé sur le cristal sans le ramasser. Pose ' + ramasse + ' au moment où il est dessus.';
      else texte = res.reste > 1 ? 'Il reste ' + res.reste + ' cristaux : regarde les ronds jaunes. Boulon s’arrête trop tôt.' : 'Il reste un cristal : regarde le rond jaune. Boulon n’est pas allé jusque-là.';
    } else if (res.fin === 'base') {
      scene.anneau(m.base.x, m.base.y, '#ffd84a'); scene.bulle('?'); son.rien();
      texte = petit ? 'Boulon s’est arrêté avant la fusée. Il manque des flèches : compte les cases jusqu’à la fusée.'
        : 'Tous les blocs sont faits, mais Boulon n’est pas à la fusée. Il manque des pas : compte les cases jusqu’au rond jaune.';
    } else { scene.bulle('?'); son.rien(); texte = 'Ce programme tourne trop longtemps : Boulon s’arrête, fatigué. ' + (/T\(/.test(R.ecrire(prog.main) + R.ecrire(prog.fn)) ? 'Dans « tant que libre », il faut un bloc « avance » : sinon rien ne change, et la boucle ne finit jamais.' : 'Baisse le nombre de fois d’une boucle.'); }
    montrer('Regarde bien', texte, true);
    if (petit) dire(texte);
    if (etat.rates >= 2) $('indice').classList.add('appel');
    rendre();
  }
  function chemin() {
    var res = R.executer(etat.monde, R.analyser(etat.niv.sol), R.analyser(etat.niv.fn || '')), pts = [[etat.monde.depart.x, etat.monde.depart.y]];
    res.pas.forEach(function (p) { if (p.type === 'A') pts.push([p.x, p.y]); });
    return pts;
  }
  function indice() {
    if (etat.enCours || etat.gagne) return;
    audio(); son.pose(); etat.indices++;
    $('indice').classList.remove('appel');
    var petit = etat.age === '4', texte;
    var piste = etat.niv.piste, rang = etat.indices + (piste ? 0 : 1);      // à 7 ans : où regarder, puis presque la solution, puis le chemin
    if (petit) {
      scene.piste(chemin());
      texte = 'Suis les petits points blancs avec ton doigt : à chaque case, touche la flèche.' + (/[GD]/.test(etat.niv.sol) ? ' Quand ça tourne, touche une flèche courbée.' : '') + (/P/.test(etat.niv.sol) ? ' Sur le cristal, touche le bloc cristal.' : '');
    } else if (rang >= 3) { scene.piste(chemin()); texte = etat.niv.aide + ' Les points blancs montrent le chemin.'; }
    else texte = rang === 2 ? etat.niv.aide : piste;
    if (etat.apresEchec) { etat.apresEchec = false; etat.fautif = 0; scene.remettre(); rendre(); }
    montrer('Indice', texte, false);
    if (petit) dire(texte);
  }

  // ---------- gagné ----------
  function reussi(jeton) {
    var age = etat.age, niv = etat.niv, n = total(), par = R.compter(R.analyser(niv.sol)) + R.compter(R.analyser(niv.fn || ''));
    var et = n <= par ? 3 : 2, dernier, texte;
    etat.gagne = true;
    var place = niveaux(age)[etat.i].memo;
    memo[age][place] = Math.max(memo[age][place] || 0, et);
    for (var k = 0; k < place; k++) if (!memo[age][k]) memo[age][k] = 0;      // pas de trou dans la liste gardée
    garder();
    if (joueur()) JR.resultat(etat.rates < 2 && !etat.indices);      // essayer une fois pour voir, c'est programmer : ce n'est pas une erreur
    dernier = etat.i === PREMIERES - 1 && pageFinie(etat.i) || etat.i === niveaux(age).length - 1;
    son.bravo(); rendre(); actions();
    if (age === '4') texte = n <= par ? 'Boulon te dit merci !' : 'Boulon est arrivé ! On peut aussi réussir avec ' + par + ' blocs seulement. Tu essaies ?';
    else texte = (niv.bogue ? 'Bogue réparé ! ' : '') + 'Ton programme fait ' + n + ' bloc' + (n > 1 ? 's' : '') + '. ' +
      (n < par ? 'Encore plus court que prévu, chapeau !'
        : n > par ? 'On peut y arriver en ' + par + ' : tu essaies ?'
        : !niv.astuce ? 'Impossible de faire plus court !'
        : niv.bogue ? '' : 'C’est la solution attendue. Il en existe une encore plus courte, très bien cachée…');
    scene.feter().then(function () {
      if (jeton !== etat.jeton) return;
      var titres = ['Bravo !', 'Mission réussie !', 'Super programme !', 'Bien joué !'];
      $('bravoTitre').textContent = R.typo(titres[etat.i % titres.length]);
      $('bravoTexte').textContent = R.typo(texte.trim());
      $('retenirTexte').textContent = niv.retenir || ''; $('retenir').hidden = !niv.retenir;
      Array.prototype.forEach.call($('bravo').querySelectorAll('.etoiles i'), function (e, k) { e.className = k < et ? 'on' : ''; });
      $('suivant').querySelector('.mot').textContent = dernier ? 'Terminer' : 'Suivant';
      $('bravo').hidden = false; corps.dataset.gagne = '1'; etat.verrou = performance.now() + 400;
      annoncer((n <= par && age === '4' ? 'Bravo ! ' + (niv.retenir || 'Boulon te dit merci.') : 'Bravo ! ' + texte.trim() + (age === '4' ? '' : ' ' + (niv.retenir || ''))) + (age === '4' ? ' Touche la grande flèche pour continuer.' : ''));
      try { $('suivant').focus({ preventScroll: true }); } catch (e) { /* rien */ }
    });
  }
  function final() {
    var age = etat.age, adresse = '';
    ecran('final'); noter('final');
    window.Dessin.portrait($('finalRobot'), 1, 'joie', 1);
    $('finalTexte').textContent = R.typo(age === '4' ? 'Boulon a ramassé tous les cristaux grâce à tes programmes.' : etat.i >= PREMIERES ? 'Boucles « tant que », fonctions réparées, labyrinthe résolu : tes programmes s’adaptent tout seuls, comme ceux des vrais robots !' : 'Séquences, boucles, conditions, fonctions, bogues réparés : tu sais programmer un robot !');
    // un paquet de cartes par âge et par jour, une seule fois, quand toutes les missions sont réussies
    try { if (window.Paquet && typeof window.Paquet.donner === 'function') adresse = window.Paquet.donner(age, 'robot-' + age + (etat.i >= PREMIERES ? '-grandes' : '') + '-' + new Date().toISOString().slice(0, 10)) || ''; } catch (e) { adresse = ''; }
    var a = $('paquet'); a.hidden = !adresse; if (adresse) a.href = adresse;
    son.bravo(); annoncer('Toute la planète est explorée ! Bravo ! ' + (adresse ? 'Touche les cartes pour ouvrir ton paquet.' : 'Pour rejouer, touche le premier bouton.'));
  }

  // ---------- les boutons ----------
  Array.prototype.forEach.call(document.querySelectorAll('.age'), function (b) {
    b.addEventListener('click', function () { if (!pret()) return; audio(); son.pose(); etat.age = b.dataset.age; corps.dataset.age = etat.age; carte(); });
  });
  $('autrePage').addEventListener('click', function () { if (pret()) { son.pose(); carte(true, !etat.loin); } });
  $('changer').addEventListener('click', function () { if (pret()) accueil(); });
  $('finAge').addEventListener('click', function () { if (pret()) accueil(); });
  $('finCarte').addEventListener('click', function () { if (pret()) carte(); });
  $('maison').addEventListener('click', function () { taire(); carte(); });
  $('partir').addEventListener('click', partir);
  $('effacer').addEventListener('click', effacer);
  $('indice').addEventListener('click', indice);
  $('redire').addEventListener('click', function () { audio(); dire(etat.dit); });
  $('refaire').addEventListener('click', function () { if (pret()) ouvrir(etat.i, true); });
  $('suivant').addEventListener('click', function () {
    var niv = niveaux(etat.age);
    if (!pret()) return;
    if ((etat.i === PREMIERES - 1 || etat.i === niv.length - 1) && pageFinie(etat.i)) final();
    else if (etat.i < niv.length - 1) ouvrir(etat.i + 1);
    else carte();
  });
  function majSon() { var b = $('son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('son').addEventListener('click', function () { memo.muet = !memo.muet; garder(); majSon(); if (memo.muet) taire(); else { audio(); son.pose(); } });
  majSon();
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', taire);
  document.addEventListener('visibilitychange', function () { if (document.hidden) { taire(); if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : ni voix ni son ; au retour, le son se rouvre
  window.addEventListener('resize', function () { mesurer(); });
  if (window.ResizeObserver) new ResizeObserver(mesurer).observe($('zone'));

  if (cran() >= 8.8) document.querySelector('.age[data-age="7"] > span').textContent = 'Fonctions, « tant que » et labyrinthes';
  window.Dessin.portrait(document.querySelector('[data-portrait="4"]'), 1, 'joie', 0);
  window.Dessin.portrait(document.querySelector('[data-portrait="7"]'), 2, '', 0.8);
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(mesurer);
  // rechargement en cours de partie : on rouvre l'écran que l'historique a gardé (la mission repart du début)
  var garde = null; try { garde = history.state; } catch (e) { /* rien */ }
  if (garde && garde.robot && garde.e !== 'accueil') revenir(garde); else { delete corps.dataset.age; ecran('accueil'); etat.dit = ACCUEIL; }   // le navigateur ne laisse pas parler avant le premier toucher : « écouter » le dit
  etat.verrou = 0;      // à l'ouverture, rien à protéger : le premier toucher compte tout de suite
})();
