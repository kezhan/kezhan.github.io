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
    S: '<path class="plein" d="M5 41c-1-9 4-17 12-17 9 0 14 8 13 17z"/><path d="M30 14a6 6 0 1 1 8.500 5.500c-2 1-2.500 2-2.500 4.500M36 31v.5"/>',
    F: '<path class="plein" d="' + ETOILE + '"/>'
  };
  var NOMS = { A: 'avance', G: 'à gauche', D: 'à droite', P: 'ramasse', R: 'répète', S: 'si obstacle', F: 'ma fonction' };
  var ARIA = { A: 'Avancer', G: 'Tourner à gauche', D: 'Tourner à droite', P: 'Ramasser', R: 'Répéter', S: 'Si obstacle', F: 'Appeler ma fonction' };
  function icone(t) { return '<svg viewBox="0 0 48 48" aria-hidden="true">' + ICONES[t] + '</svg>'; }

  // ---------- la mémoire ----------
  var memo = { 4: [], 7: [], muet: false };
  try { var lu = JSON.parse(localStorage.getItem('robot-progres') || 'null'); if (lu && lu[4] && lu[7]) memo = lu; } catch (e) { /* pas de mémoire : on joue quand même */ }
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
  function choisirVoix() { try { var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null; } catch (e) { voix = null; } }
  function dire(texte) {
    if (memo.muet || !window.speechSynthesis || !texte) return;
    try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(texte); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* pas de voix */ }
  }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { /* rien */ } }

  // ---------- l'état ----------
  var scene = window.Dessin.creer($('scene'), calme);
  var decor = R.lire({ g: ['*.#..B', '......', '.#....', '....o.', '......', '>..#.*'] });   // derrière les panneaux : Boulon à gauche, la fusée à droite
  var etat = { age: '4', i: 0, niv: null, monde: null, max: 0, enCours: false, gagne: false, jeton: 0, rates: 0, indices: 0,
    apresEchec: false, fautif: 0, souleve: 0, consigne: null };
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
    $('bravo').hidden = true;
    var jeu = nom === 'jeu';
    $('maison').hidden = nom === 'accueil' || nom === 'carte';
    $('consigne').hidden = $('num').hidden = !jeu;
    $('redire').hidden = !jeu || !window.speechSynthesis;
    if (!jeu) { etat.jeton++; etat.enCours = false; delete corps.dataset.marche; taire(); scene.charger(decor); scene.tamiser(0.3); }
    else scene.tamiser(0);
    mesurer();
  }
  function accueil() { delete corps.dataset.age; ecran('accueil'); }
  function faits(age) { var n = 0; while (memo[age][n]) n++; return n; }
  function carte() {
    var liste = $('balises'), niv = R.NIVEAUX[etat.age], ouvert = faits(etat.age);
    liste.textContent = '';
    niv.forEach(function (v, i) {
      var li = document.createElement('li'), b = document.createElement('button'), et = memo[etat.age][i] || 0;
      b.type = 'button'; b.className = et ? 'fait' : i <= ouvert ? 'ouvert' : 'ferme'; b.disabled = i > ouvert && !et;
      b.setAttribute('aria-label', 'Mission ' + (i + 1) + (et ? ', réussie' : b.disabled ? ', pas encore ouverte' : ''));
      b.innerHTML = '<b>' + (i + 1) + '</b><span class="et">' + [1, 2, 3].map(function (k) { return '<i' + (k <= et ? ' class="on"' : '') + '></i>'; }).join('') + '</span>' + (v.bogue ? '<em>bogue</em>' : '');
      b.addEventListener('click', function () { audio(); son.pose(); ouvrir(i); });
      li.appendChild(b); liste.appendChild(li);
    });
    ecran('carte');
  }

  // ---------- la consigne ----------
  function montrer(titre, texte, alerte) {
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
  function ouvrir(i) {
    var niv = R.NIVEAUX[etat.age][i];
    etat.i = i; etat.niv = niv; etat.monde = R.lire(niv); etat.max = niv.max; etat.rates = 0; etat.indices = 0;
    etat.enCours = false; etat.gagne = false; etat.apresEchec = false; etat.fautif = 0; etat.jeton++;
    prog.main = R.analyser(niv.bogue || ''); prog.fn = R.analyser(niv.bogueFn || '');
    curseur = { seq: prog.main, i: prog.main.length };
    ecran('jeu');
    $('num').textContent = (i + 1) + ' / ' + R.NIVEAUX[etat.age].length;
    $('blocFn').hidden = niv.cmd.indexOf('F') < 0;
    $('indice').classList.remove('appel');
    scene.charger(etat.monde); scene.piste(null);
    palette(); rendre(); consigne(); actions(); mesurer();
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
        : '<span class="mot">si obstacle</span>') + '<button type="button" class="ote" aria-label="Enlever cette boîte">×</button>';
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
    if (total() >= etat.max) { refus(etat.age === '4' ? 'Il n’y a plus de place. Touche un bloc pour l’enlever.' : 'Tu n’as que ' + etat.max + ' blocs. Touche un bloc pour l’enlever… ou trouve plus court !'); return false; }
    if (t === 'F' && contient(prog.fn, c.seq)) { refus('La fonction ne peut pas s’appeler elle-même.'); return false; }
    var niveau = Math.max(niveauDe(c.seq, prog.main, 0), niveauDe(c.seq, prog.fn, 0));
    if ((t === 'R' || t === 'S') && niveau >= 2) { refus('Pas plus de deux boîtes l’une dans l’autre.'); return false; }
    var n = { id: R.id(), t: t };
    if (t === 'R') { n.n = 2; n.c = []; } else if (t === 'S') n.c = [];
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
    if (etat.enCours || etat.gagne || e.button || glisse) return;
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
    if (annule) { rendre(); return; }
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
    if (p.type === 'S') el.classList.add(p.vrai ? 'vrai' : 'faux');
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
      case 'S': son.regarde(); scene.eclair(p.cx, p.cy, p.vrai ? '#ff9f43' : '#7df6ff', T); return scene.pause(T * 0.75);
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
    if (etat.gagne) return;
    if (etat.enCours) { arreter(); return; }
    audio(); taire();
    var res = R.executer(etat.monde, prog.main, prog.fn);
    if (res.fin === 'rien') { refus(etat.age === '4' ? 'Pose d’abord des flèches. Touche une flèche de couleur.' : 'Pose d’abord des blocs dans le programme.'); return; }
    var jeton = ++etat.jeton, i = 0;
    etat.enCours = true; etat.apresEchec = false; etat.fautif = 0; corps.dataset.marche = '1';
    scene.remettre(); consigne(); rendre(); actions();
    function suite() {
      if (jeton !== etat.jeton) return;
      eteindre();
      if (i >= res.pas.length) {
        etat.enCours = false; delete corps.dataset.marche; rendre();
        if (res.fin === 'gagne') reussi(jeton); else expliquer(res);
        actions(); return;
      }
      var p = res.pas[i++]; allumer(p);
      jouer(p).then(suite);
    }
    scene.pause(260).then(suite);
  }

  // ---------- quand ça ne marche pas : Boulon montre où ----------
  function expliquer(res) {
    var d = res.pas[res.pas.length - 1], m = etat.monde, petit = etat.age === '4', texte;
    etat.rates++; etat.apresEchec = true;
    if (res.fin === 'bute' || res.fin === 'vide') {
      etat.fautif = d.n; scene.anneau(d.cx, d.cy, '#ff6b5a'); scene.bulle('!'); scene.humeur('oups');
      if (res.fin === 'bute') texte = petit ? 'Aïe, un rocher ! Boulon ne peut pas passer par là.' : 'Boulon s’est cogné au rocher. Le bloc entouré de rouge est celui qui coince.';
      else texte = petit ? 'Stop ! Par là, c’est le vide. Boulon s’arrête.' : 'Stop ! Devant, c’est le vide. Le bloc entouré de rouge est celui qui coince.';
    } else if (res.fin === 'cristaux') {
      var dessus = false;
      m.cristaux.forEach(function (q, k) { if (!res.pris[k]) { scene.anneau(q.x, q.y, '#ffd84a'); if (q.x === res.etat.x && q.y === res.etat.y) dessus = true; } });
      scene.bulle('?'); son.rien();
      texte = dessus ? 'Boulon est sur le cristal, mais il ne l’a pas ramassé. Il manque la pince !'
        : res.reste > 1 ? 'Il reste ' + res.reste + ' cristaux à ramasser. Regarde les ronds jaunes.' : 'Il reste un cristal à ramasser. Regarde le rond jaune.';
    } else if (res.fin === 'base') {
      scene.anneau(m.base.x, m.base.y, '#ffd84a'); scene.bulle('?'); son.rien();
      texte = 'Boulon n’est pas encore arrivé à la fusée. Il manque des blocs ?';
    } else { scene.bulle('?'); son.rien(); texte = 'Ce programme est trop long, Boulon est fatigué. Essaie plus court.'; }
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
    if (petit || etat.indices >= 2) { scene.piste(chemin()); texte = petit ? 'Suis les petits points blancs.' : etat.niv.aide + ' Les points blancs montrent le chemin.'; }
    else texte = etat.niv.aide;
    if (etat.apresEchec) { etat.apresEchec = false; etat.fautif = 0; scene.remettre(); rendre(); }
    montrer('Indice', texte, false);
    if (petit) dire(texte);
  }

  // ---------- gagné ----------
  function reussi(jeton) {
    var age = etat.age, n = total(), par = R.compter(R.analyser(etat.niv.sol)) + R.compter(R.analyser(etat.niv.fn || ''));
    var et = age === '4' || n <= par ? 3 : 2, dernier = etat.i === R.NIVEAUX[age].length - 1;
    etat.gagne = true;
    memo[age][etat.i] = Math.max(memo[age][etat.i] || 0, et); garder();
    son.bravo(); rendre(); actions();
    scene.feter().then(function () {
      if (jeton !== etat.jeton) return;
      var titres = ['Bravo !', 'Mission réussie !', 'Super programme !', 'Bien joué !'];
      $('bravoTitre').textContent = titres[etat.i % titres.length];
      $('bravoTexte').textContent = age === '4' ? 'Boulon te dit merci !'
        : 'Ton programme fait ' + n + ' bloc' + (n > 1 ? 's' : '') + '. ' + (n < par ? 'Encore plus court que prévu, chapeau !' : n === par ? 'Impossible de faire plus court !' : 'On peut y arriver en ' + par + ' : tu essaies ?');
      Array.prototype.forEach.call($('bravo').querySelectorAll('.etoiles i'), function (e, k) { e.className = k < et ? 'on' : ''; });
      $('suivant').querySelector('.mot').textContent = dernier ? 'Terminer' : 'Suivant';
      $('bravo').hidden = false;
      if (age === '4') dire('Bravo ! Boulon te dit merci.');
      try { $('suivant').focus({ preventScroll: true }); } catch (e) { /* rien */ }
    });
  }
  function final() {
    var age = etat.age, adresse = '';
    ecran('final');
    window.Dessin.portrait($('finalRobot'), 1, 'joie', 1);
    $('finalTexte').textContent = age === '4' ? 'Boulon a ramassé tous les cristaux grâce à tes programmes.' : 'Boucles, conditions, fonctions, bogues réparés : tu sais programmer un robot !';
    // un paquet de cartes par âge et par jour, une seule fois, quand toutes les missions sont réussies
    try { if (window.Paquet && typeof window.Paquet.donner === 'function') adresse = window.Paquet.donner(age, 'robot-' + age + '-' + new Date().toISOString().slice(0, 10)) || ''; } catch (e) { adresse = ''; }
    var a = $('paquet'); a.hidden = !adresse; if (adresse) a.href = adresse;
    son.bravo(); if (age === '4') dire('Toute la planète est explorée ! Bravo !');
  }

  // ---------- les boutons ----------
  Array.prototype.forEach.call(document.querySelectorAll('.age'), function (b) {
    b.addEventListener('click', function () { audio(); son.pose(); etat.age = b.dataset.age; corps.dataset.age = etat.age; carte(); });
  });
  $('changer').addEventListener('click', accueil);
  $('finAge').addEventListener('click', accueil);
  $('finCarte').addEventListener('click', carte);
  $('maison').addEventListener('click', function () { taire(); carte(); });
  $('partir').addEventListener('click', partir);
  $('effacer').addEventListener('click', effacer);
  $('indice').addEventListener('click', indice);
  $('redire').addEventListener('click', function () { audio(); dire(etat.dit); });
  $('refaire').addEventListener('click', function () { ouvrir(etat.i); });
  $('suivant').addEventListener('click', function () {
    var niv = R.NIVEAUX[etat.age];
    if (etat.i < niv.length - 1) ouvrir(etat.i + 1);
    else if (faits(etat.age) >= niv.length) final();
    else carte();
  });
  function majSon() { var b = $('son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('son').addEventListener('click', function () { memo.muet = !memo.muet; garder(); majSon(); if (memo.muet) taire(); else { audio(); son.pose(); } });
  majSon();
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', taire);
  window.addEventListener('resize', function () { mesurer(); });
  if (window.ResizeObserver) new ResizeObserver(mesurer).observe($('zone'));

  window.Dessin.portrait(document.querySelector('[data-portrait="4"]'), 1, 'joie', 0);
  window.Dessin.portrait(document.querySelector('[data-portrait="7"]'), 2, '', 0.8);
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(mesurer);
  accueil();
})();
