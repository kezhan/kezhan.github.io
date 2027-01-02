// L'atelier des formes : des pièces de bois que l'on glisse, tourne et retourne pour remplir une figure,
// puis, pour les 7 ans, des questions de géométrie sur le quadrillage.
// Les figures sont dans figures.js et solutions.js, les défis dans defis.js, les calculs dans geo.js et mesures.js.
// Une erreur n'est jamais punie : elle déclenche une explication, puis une pièce se place toute seule.
(function () {
  'use strict';
  var G = window.Geo, F = window.Figures, S = window.Solutions, D = window.Defis, M = window.Mesures;
  var NS = 'http://www.w3.org/2000/svg';
  function $(id) { return document.getElementById(id); }
  function svg(nom, attrs, parent) {
    var e = document.createElementNS(NS, nom);
    for (var k in attrs) e.setAttribute(k, attrs[k]);
    if (parent) parent.appendChild(e);
    return e;
  }
  function div(classe, parent) { var e = document.createElement('div'); e.className = classe; if (parent) parent.appendChild(e); return e; }
  function vider(e) { while (e.firstChild) e.removeChild(e.firstChild); }
  // la typographie française : une espace insécable avant ? ! : ; » et après «
  function typo(t) { return String(t === undefined || t === null ? '' : t).replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/n° /g, 'n°\u00a0'); }
  function ecrire(e, t) { e.textContent = typo(t); }
  var calme = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;

  /* ───────────── ce que le navigateur garde ───────────── */
  var CLE = 'atelier-formes', memo = { son: true, 4: { etoiles: [] }, 7: { etoiles: [] }, 9: { etoiles: [] } }, SERIES = [4, 7, 9];
  // une sauvegarde abîmée ne casse rien : on n'en garde que ce qui a la bonne forme
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || 'null');
    if (lu && typeof lu === 'object') {
      memo.son = lu.son !== false;
      ['4', '7', '9'].forEach(function (a) {
        var e = lu[a] && lu[a].etoiles;
        if (Array.isArray(e)) memo[a].etoiles = D[a].map(function (d, i) { return e[i] === 1 || e[i] === 2 || e[i] === 3 ? e[i] : 0; });
      });
    }
  } catch (e) {}
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) {} }
  function note3(age, n) { return memo[age].etoiles[D[age][n].memo] || 0; }     // les étoiles du défi n (la sauvegarde garde la place d'origine)
  // le niveau du joueur (voir « le niveau » dans joueurs/joueurs.js) : trois établis, 4, 7 et 9. Le dernier s'ouvre derrière la porte des plus grands,
  // dès qu'il est à la portée du joueur ou que l'établi 7 est fini ; les défis faciles pour lui sont ouverts d'avance.
  var JR = window.Joueurs, ouvertes = {};
  window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || 8, 'F', 'maths');      // the common style: letters, sizes and inks follow the age
  var NIVEAUX = { 4: [3, 3.2, 3.4, 3.6, 3.9, 4.1, 4.3, 4.6, 4.9, 5.1, 5.4, 5.7], 7: [6, 6.1, 6.2, 6.4, 6.5, 6.6, 6.7, 6.8, 6.9, 7.1, 7.2, 7.3, 7.4, 7.5, 7.6, 7.7, 7.8, 7.9, 8, 8.1, 8.2, 8.3, 8.4, 8.5, 8.6, 8.7, 8.7], 9: [8.8, 9.1, 9.3, 9.6, 9.9, 10.2, 10.5, 10.8, 11.1, 11.4, 11.7, 12, 12.4, 12.8, 13.3] };
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return D[a].every(function (_, n) { return note3(a, n); }); }
  function commencee(a) { return memo[a].etoiles.some(Boolean); }
  function choisirPorte(p) { return p === '7' && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && commencee(9)) ? '9' : p; }
  // l'accueil annonce l'établi qui va s'ouvrir : le dernier pose des questions de géométrie, sans pièces à glisser
  function annoncer() {
    var grand = choisirPorte('7') === '9';
    document.querySelector('.age[data-age="7"] span:last-child').textContent = grand ? 'Périmètres, angles, aires et volumes' : 'Tangrams, pavages et mesures';
    document.querySelector('.histoire').textContent = grand ? 'Mesure, calcule, déplie\u00a0: la géométrie des bâtisseurs\u00a0!' : 'Glisse les pièces, tourne-les, retourne-les\u00a0: tout s’emboîte\u00a0!';
  }
  function dAvance(age) {
    if (!joueur()) return 0;
    var a = +age, porte = a === 4 ? 4 : 7;
    if (document.documentElement.getAttribute('data-palier') === String(porte)) ouvertes[porte] = JR.avance(porte === 4 ? NIVEAUX[4] : NIVEAUX[7].concat(NIVEAUX[9]));
    return Math.max(0, Math.min(NIVEAUX[a].length - 1, (ouvertes[porte] || 0) - (a === 9 ? NIVEAUX[7].length : 0)));
  }
  function propose(age) { var a = dAvance(age), N = D[age].length, k, n; for (k = 0; k < N; k++) { n = (a + k) % N; if (!note3(age, n)) return n; } return -1; }
  function avis(bien) { if (joueur() && !E.deja) JR.resultat(bien); }      // jamais dans un défi déjà réussi
  function majSeries() {
    var i = SERIES.indexOf(+E.age); $('plusFacile').hidden = i < 1;
    $('plusDifficile').hidden = i > 1 || i === 1 && !(finie(7) || commencee(9) || cran() >= 8.8);
  }
  function prochain(age) { var n = 0; while (n < D[age].length && note3(age, n)) n++; return Math.min(n, D[age].length - 1); }   // le premier défi pas encore réussi
  // tout est ouvert d'emblée ; le défi conseillé brille
  function ouvert(age) { return D[age].length - 1; }

  /* ───────────── les sons (WebAudio) et la voix ───────────── */
  var ac = null;
  function audio() {
    if (!memo.son) return null;
    if (!ac) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; try { ac = new A(); } catch (e) { return null; } }
    if (ac.state === 'suspended') { try { ac.resume(); } catch (e) {} }
    return ac;
  }
  function note(f, duree, quand, forme, volume, glisse) {
    var a = audio(); if (!a) return;
    var t = a.currentTime + (quand || 0), o = a.createOscillator(), g = a.createGain();
    o.type = forme || 'sine'; o.frequency.setValueAtTime(f, t);
    if (glisse) o.frequency.exponentialRampToValueAtTime(glisse, t + duree);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(volume || 0.16, t + 0.012); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
    o.connect(g); g.connect(a.destination); o.start(t); o.stop(t + duree + 0.03);
  }
  var son = {
    clic: function () { note(520, 0.07, 0, 'triangle', 0.1); },
    prise: function () { note(330, 0.08, 0, 'triangle', 0.09, 440); },
    tourne: function () { note(700, 0.05, 0, 'square', 0.04); },
    toc: function () { note(190, 0.13, 0, 'sine', 0.3, 90); note(1250, 0.035, 0, 'square', 0.05); },      // le bois qui s'emboîte
    doux: function () { note(250, 0.2, 0, 'sine', 0.13, 180); },                                           // « pas tout à fait »
    aide: function () { note(660, 0.14, 0, 'sine', 0.12); note(880, 0.2, 0.12, 'sine', 0.12); },
    compte: function (i) { note(392 * Math.pow(1.0595, [0, 2, 4, 5, 7, 9, 11, 12, 14, 16, 17, 19, 21, 23, 24][i % 15]), 0.12, 0, 'triangle', 0.13); },
    bon: function () { note(659, 0.12, 0, 'triangle', 0.14); note(988, 0.2, 0.1, 'triangle', 0.14); },
    bravo: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, 0.22, i * 0.11, 'triangle', 0.15); }); },
    fanfare: function () { [523, 659, 784, 1047, 784, 1047, 1319].forEach(function (f, i) { note(f, 0.26, i * 0.13, 'triangle', 0.15); }); }
  };
  // « suite » : la phrase attend la fin de celle qui est en train d'être dite, au lieu de la couper
  function dire(texte, suite) {
    if (!memo.son || !window.speechSynthesis || !texte) return;
    try { if (!suite) speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(texte); u.lang = 'fr-FR'; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) {}
  }
  // Les 4 ans écoutent la consigne ; si rien ne peut la dire (pas de voix dans sa langue, son coupé), elle s'affiche.
  var voixFr = false;
  function majVoix() {
    var avant = document.body.classList.contains('sans-voix'), sans = !window.speechSynthesis || !voixFr || !memo.son;
    document.body.classList.toggle('sans-voix', sans);
    if (avant !== sans && E && E.pret) disposer();
  }
  // la voix de la langue choisie : en anglais, c'est une voix anglaise qui parle (joueurs/langues.js)
  function chercherVoix() { try { var l = window.Langues && Langues.active ? Langues.langue : 'fr'; voixFr = speechSynthesis.getVoices().some(function (v) { return v.lang.toLowerCase().indexOf(l) === 0; }); } catch (e) { voixFr = false; } majVoix(); }
  function taire() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) {} }

  /* ───────────── les teintes du bois ───────────── */
  var COUL = { rouge: '#e8604c', bleu: '#3d9bd1', jaune: '#f3b23a', vert: '#69b860', violet: '#9c74cc', orange: '#f0883e', turquoise: '#2fb3a6', rose: '#ea7fa5', ciel: '#7cc4ea', citron: '#f7d26a' };
  function melange(hex, vers, k) {
    var a = parseInt(hex.slice(1), 16), b = parseInt(vers.slice(1), 16), out = 0;
    [16, 8, 0].forEach(function (d) { out |= Math.round(((a >> d) & 255) * (1 - k) + ((b >> d) & 255) * k) << d; });
    return '#' + ('000000' + out.toString(16)).slice(-6);
  }
  Object.keys(COUL).forEach(function (n) {
    var g = svg('linearGradient', { id: 'bois-' + n, x1: 0, y1: 0, x2: 0.35, y2: 1 }, $('teintes'));
    svg('stop', { offset: 0, 'stop-color': melange(COUL[n], '#ffffff', 0.2) }, g);
    svg('stop', { offset: 1, 'stop-color': melange(COUL[n], '#5a2b00', 0.1) }, g);
  });
  var TEINTES_TANGRAM = { G: ['rouge', 'bleu'], M: ['jaune'], C: ['vert'], L: ['violet'], P: ['orange', 'turquoise'], coude: ['rouge', 'jaune', 'bleu', 'vert'], el: ['violet', 'orange', 'turquoise', 'rose'] };
  var TEINTES_PETITS = { rond: ['rouge', 'rose'], carre: ['bleu', 'ciel'], triangle: ['jaune', 'citron'], rectangle: ['vert', 'turquoise'] };

  /* ───────────── l'état du jeu ───────────── */
  var E = { age: null, n: 0, defi: null, pieces: [], slots: [], u: 60, O: { x: 0, y: 0 }, erreurs: 0, aides: 0, suite: 0, bloque: false, choisie: null, z: 10, minuteries: [], q: 0, fini: false };
  window.Atelier = { etat: E, memo: memo, zones: function () { return Z; } };     // pour les essais automatiques
  function plusTard(f, ms) { var t = setTimeout(function () { var i = E.minuteries.indexOf(t); if (i >= 0) E.minuteries.splice(i, 1); f(); }, ms); E.minuteries.push(t); return t; }
  function toutArreter() { E.minuteries.forEach(clearTimeout); E.minuteries = []; taire(); }

  /* ───────────── les écrans ───────────── */
  function montrer(ecran) {
    document.body.setAttribute('data-ecran', ecran);
    ['accueil', 'carte', 'jeu', 'fin'].forEach(function (id) { $(id).hidden = id !== ecran; });
    $('bravo').hidden = true; document.body.classList.remove('reussi');
    $('plan').hidden = ecran === 'accueil' || ecran === 'carte';
    $('consigne').hidden = $('num').hidden = ecran !== 'jeu';
    $('redire').hidden = !window.speechSynthesis;
    if (ecran === 'accueil') annoncer();
    E.dit = ecran === 'accueil' ? 'L’atelier des formes. Touche une image pour entrer : le bonhomme pour commencer, le renard pour les plus grands.' : '';     // ce que redit le bouton pour réécouter, hors des défis
    $('pieces').className = '';
    heros.marche(ecran === 'accueil');
  }
  function majSon() { $('son').setAttribute('aria-pressed', String(!memo.son)); $('son').setAttribute('aria-label', memo.son ? 'Couper le son' : 'Remettre le son'); }

  function consigne(titre, texte, alerte) {
    ecrire($('titre'), titre || ''); ecrire($('texte'), texte || '');
    var c = $('consigne'); c.classList.remove('alerte'); if (alerte) { void c.offsetWidth; c.classList.add('alerte'); }
    // la bulle a grandi (une explication plus longue) : les plateaux descendent pour ne pas passer dessous
    if (E.pret && document.body.getAttribute('data-ecran') === 'jeu' && Math.round($('barre').getBoundingClientRect().bottom + 8) > Z.haut && !E.pieces.some(function (p) { return p.doigt !== null; })) disposer(true);
  }
  // une explication : écrite pour les 7 ans, dite à voix haute pour les 4 ans
  function expliquer(texte) {
    consigne(E.defi.titre, texte, true);
    if (E.age === '4') dire(texte);
  }

  /* ───────────── une figure prête à jouer : ses logements et ses pièces ───────────── */
  function signature(pts, rond) {
    if (rond) return 'rond' + rond.toFixed(3);
    var c = pts.map(function (p, i) { var q = pts[(i + 1) % pts.length]; return Math.sqrt(Math.pow(q[0] - p[0], 2) + Math.pow(q[1] - p[1], 2)).toFixed(2); }).sort().join('/');
    return c + '|' + Math.abs(G.aire(pts)).toFixed(2);
  }
  function rayon(pts) { return Math.sqrt(Math.max.apply(0, pts.map(function (p) { return p[0] * p[0] + p[1] * p[1]; }))); }
  function charger(nom, petits, miroir) {
    var f = petits ? F.PETITS[nom] : F.DESSINS[nom], slots, compte = {};
    // la même figure vue dans un miroir : d'une partie à l'autre, le bateau ne vogue pas toujours du même côté
    if (miroir && petits) f = { nom: f.nom, anim: f.anim, yeux: (f.yeux || []).map(function (y) { return [-y[0], y[1]]; }), pieces: f.pieces.map(function (q) {
      return { n: q.n, petit: q.petit, r: q.r, c: q.c && [-q.c[0], q.c[1]], p: q.p && q.p.map(function (v) { return [-v[0], v[1]]; }) }; }) };
    if (petits) {
      slots = f.pieces.map(function (p) {
        var pts = p.c ? G.rond(p.c[0], p.c[1], p.r) : p.p, k = compte[p.n] = (compte[p.n] || 0) + 1;
        return { t: p.n, nom: (p.petit ? { rond: 'le petit rond', carre: 'le petit carré', triangle: 'le petit triangle', rectangle: 'le petit rectangle' } : F.NOMS)[p.n],
          teinte: TEINTES_PETITS[p.n][p.petit ? 1 : 0], pts: pts, rond: p.c ? p.r : 0, modele: null, k: k };
      });
    } else {
      slots = S[nom].map(function (s) {
        var k = compte[s[0]] = (compte[s[0]] || 0) + 1, t = TEINTES_TANGRAM[s[0]];
        return { t: s[0], nom: F.FORMES[s[0]].nom, teinte: t[(k - 1) % t.length], pts: s[1], rond: 0, modele: G.recentrer(F.FORMES[s[0]].pts) };
      });
    }
    // on tourne la figure si elle le demande (le grand carré est dessiné sur la pointe), puis on la centre
    var tours = f.tourne || 0, tous = [], yeux = (f.yeux || []).map(function (y) { return G.poser([y], tours, false)[0]; });
    slots.forEach(function (s) { s.pts = G.poser(s.pts, tours, false); tous = tous.concat(s.pts); });
    var xs = tous.map(function (p) { return p[0]; }), ys = tous.map(function (p) { return p[1]; });
    var bx = [Math.min.apply(0, xs), Math.max.apply(0, xs)], by = [Math.min.apply(0, ys), Math.max.apply(0, ys)], cx = (bx[0] + bx[1]) / 2, cy = (by[0] + by[1]) / 2;
    slots.forEach(function (s) {
      s.pts = s.pts.map(function (p) { return [p[0] - cx, p[1] - cy]; });
      s.c = G.centre(s.pts);
      if (!s.modele) s.modele = G.recentrer(s.pts, s.c);
      s.cle = signature(s.modele, s.rond);
      s.rayon = rayon(s.modele);
      s.parts = F.morceaux(s.modele);
      var o = G.retrouver(s.modele, s.pts, 1) || { tours: 0, envers: false };
      s.partsMonde = s.parts.map(function (m) { return G.poser(m, o.tours, o.envers, s.c[0], s.c[1]); });
      s.occupe = null;
    });
    var cases = petits ? [] : M.cases(f.dessin).map(function (c) { return G.poser([[c[0], c[1]], [c[0] + 1, c[1]], [c[0] + 1, c[1] + 1], [c[0], c[1] + 1]], tours, false).map(function (p) { return [p[0] - cx, p[1] - cy]; }); });
    return { nom: f.nom, anim: f.anim || 'saute', miroir: !!(miroir && petits), slots: slots, l: bx[1] - bx[0], h: by[1] - by[0], cases: cases,
      yeux: yeux.map(function (p) { return [p[0] - cx, p[1] - cy]; }) };
  }
  // la pièce change-t-elle quand on la tourne d'un cran ? quand on la retourne ?
  function memeApres(pts, tours, envers) { return G.memesSommets(G.poser(pts, tours, envers), pts, 0.02); }
  function chirale(pts) { for (var t = 0; t < 8; t++) if (G.memesSommets(G.poser(pts, t, true), pts, 0.02)) return false; return true; }

  /* ───────────── le dessin d'une pièce de bois : une ombre, une tranche, un dessus ───────────── */
  function forme(p, u, attrs, parent) {
    var a = {}, k; for (k in attrs) a[k] = attrs[k];
    if (p.rond) { a.r = (p.rond * u).toFixed(2); return svg('circle', a, parent); }
    a.points = p.pts.map(function (q) { return (q[0] * u).toFixed(2) + ',' + (q[1] * u).toFixed(2); }).join(' ');
    return svg('polygon', a, parent);
  }
  function habiller(p, u, sansPrise) {
    var R = Math.ceil(p.rayon * u) + 14, t;
    vider(p.el); t = div('tient', p.el);
    p.epais = Math.max(3, Math.min(7, u * 0.07));
    p.couches = ['ombre', 'tranche', 'dessus'].map(function (c) {
      var s = svg('svg', { 'class': c, width: 2 * R, height: 2 * R, viewBox: [-R, -R, 2 * R, 2 * R].join(' ') }, t);
      s.style.left = s.style.top = -R + 'px';
      if (c === 'ombre') forme(p, u, { fill: '#3c1e05' }, s);
      else if (c === 'tranche') forme(p, u, { fill: p.fonce, stroke: p.fonce, 'stroke-width': 2, 'stroke-linejoin': 'round' }, s);
      else {
        forme(p, u, { fill: 'url(#bois-' + p.teinte + ')', stroke: p.fonce, 'stroke-width': 1.5, 'stroke-linejoin': 'round' }, s);
        forme(p, u, { fill: 'url(#veines)' }, s);
        if (p.parts.length === 1) forme(p, u * 0.86, { fill: 'none', stroke: '#fff', 'stroke-opacity': 0.22, 'stroke-width': Math.max(1.5, u * 0.035), 'stroke-linejoin': 'round' }, s);
        if (!sansPrise) attraper(p, forme(p, u, { 'class': 'prise', fill: 'transparent', stroke: 'transparent', 'stroke-width': Math.max(10, Math.min(22, 30 - u * 0.2)), 'stroke-linejoin': 'round' }, s));
      }
      return s;
    });
  }
  function poserEl(p, O, u) {
    O = O || E.O; u = u || E.u;
    var r = 'rotate(' + (p.tours * 45) + 'deg) scaleX(' + (p.envers ? -1 : 1) + ')', h = p.leve ? 9 : (p.fige ? 0 : 3);
    p.el.style.transform = 'translate3d(' + (O.x + p.x * u).toFixed(1) + 'px,' + (O.y + p.y * u).toFixed(1) + 'px,0)';
    p.couches[0].style.transform = 'translate(0,' + (p.fige ? 1 : p.epais + h).toFixed(1) + 'px) ' + r;
    p.couches[1].style.transform = 'translate(0,' + (p.fige ? 1.5 : p.epais).toFixed(1) + 'px) ' + r;
    p.couches[2].style.transform = r;
    p.el.classList.toggle('leve', !!p.leve); p.el.classList.toggle('fige', !!p.fige);
  }
  function nouvellePiece(s, i) {
    return { i: i, t: s.t, cle: s.cle, nom: s.nom, teinte: s.teinte, fonce: melange(COUL[s.teinte], '#4a2200', 0.42), pts: s.modele, parts: s.parts, rond: s.rond, rayon: s.rayon,
      x: 0, y: 0, tours: 0, envers: false, fige: false, leve: false, reserve: true, ok: false, doigt: null, el: null, couches: null };
  }

  /* ───────────── la mise en place : la planche, l'étagère, l'échelle ───────────── */
  var Z = { planche: null, etagere: null, haut: 70, bas: 80 };
  function zones() {
    var W = window.innerWidth, H = window.innerHeight, petit = H < 560 || W < 620;
    Z.haut = Math.max(petit ? 58 : 72, Math.round($('barre').getBoundingClientRect().bottom + 8)); Z.bas = petit ? 60 : 82;
    var paysage = W > H * 1.08, m = petit ? 8 : 14;
    if (paysage) {
      var l = Math.round(W * 0.56);
      Z.planche = { x: m, y: Z.haut, l: l - m * 1.5, h: H - Z.haut - Z.bas };
      Z.etagere = { x: l + m * 0.5, y: Z.haut, l: W - l - m * 1.5, h: H - Z.haut - m };
      Z.actions = { x: m, l: l - m * 1.5 };
    } else {
      var h = Math.round((H - Z.haut - Z.bas) * 0.53);
      Z.planche = { x: m, y: Z.haut, l: W - 2 * m, h: h - m / 2 };
      Z.etagere = { x: m, y: Z.haut + h + m / 2, l: W - 2 * m, h: H - Z.haut - Z.bas - h - m / 2 };
      Z.actions = { x: m, l: W - 2 * m };
    }
    Z.paysage = paysage;
    return Z;
  }
  function boite(el, z) { el.style.left = z.x + 'px'; el.style.top = z.y + 'px'; el.style.width = z.l + 'px'; el.style.height = z.h + 'px'; }
  // la place que prend une pièce telle qu'elle est tournée, autour de son point d'attache
  function emprise(p) {
    if (p.rond) return { x0: -p.rond, x1: p.rond, y0: -p.rond, y1: p.rond };
    var q = G.poser(p.pts, p.tours, p.envers), xs = q.map(function (v) { return v[0]; }), ys = q.map(function (v) { return v[1]; });
    return { x0: Math.min.apply(0, xs), x1: Math.max.apply(0, xs), y0: Math.min.apply(0, ys), y1: Math.max.apply(0, ys) };
  }
  // les places de repos des pièces sur l'étagère, rangées en lignes d'après leur vraie emprise ; rend null si elles ne tiennent pas à cette échelle
  function ranger(pieces, u, z, serre) {
    var marge = serre ? 10 : Math.max(12, Math.min(26, z.l * 0.05)), jeu = serre ? 8 : Math.max(12, Math.min(24, u * 0.22)), bas = serre ? 4 : 8, larg = z.l - 2 * marge, haut = z.h - 2 * marge;
    var cs = pieces.map(function (p) {
      var e = emprise(p);
      return { l: Math.max(30, (e.x1 - e.x0) * u) + jeu, h: Math.max(30, (e.y1 - e.y0) * u) + jeu + bas, dx: (e.x0 + e.x1) / 2 * u, dy: (e.y0 + e.y1) / 2 * u + bas / 2 };
    });
    if (cs.some(function (c) { return c.l > larg || c.h > haut; })) return null;
    // les plus hautes d'abord, chacune dans la première ligne où elle tient
    var ordre = cs.map(function (c, i) { return i; }).sort(function (a, b) { return cs[b].h - cs[a].h || a - b; }), lignes = [];
    ordre.forEach(function (i) {
      var l = null;
      lignes.forEach(function (k) { if (!l && k.l + cs[i].l <= larg) l = k; });
      if (!l) lignes.push(l = { l: 0, h: cs[i].h, qui: [] });
      l.qui.push(i); l.l += cs[i].l;
    });
    var total = lignes.reduce(function (a, k) { return a + k.h; }, 0);
    if (total > haut) return null;
    var out = [], vide = (haut - total) / (lignes.length + 1), y = z.y + marge + vide;
    lignes.forEach(function (k) {
      var trou = (larg - k.l) / (k.qui.length + 1), x = z.x + marge + trou;
      k.qui.sort(function (a, b) { return a - b; }).forEach(function (i) {
        out[i] = { x: x + cs[i].l / 2 - cs[i].dx, y: y + k.h / 2 - cs[i].dy };
        x += cs[i].l + trou;
      });
      y += k.h + vide;
    });
    return out;
  }
  // Une pièce tournée ou retournée ne prend plus la même place sur l'étagère : si elle déborde ou touche sa voisine,
  // on refait le rangement et les pièces au repos glissent à leur nouvelle place.
  function retasser(p) {
    if (!E.pret || !E.defi || E.defi.quiz || !p.maison) return;
    var u = E.u, et = Z.etagere, m = 5;
    var boiteDe = function (q) { var e = emprise(q); return { x0: E.O.x + (q.maison.x + e.x0) * u, x1: E.O.x + (q.maison.x + e.x1) * u, y0: E.O.y + (q.maison.y + e.y0) * u, y1: E.O.y + (q.maison.y + e.y1) * u }; };
    var b = boiteDe(p), libres = E.pieces.filter(function (q) { return !q.fige; });
    var gene = b.x0 < et.x + m || b.x1 > et.x + et.l - m || b.y0 < et.y + m || b.y1 > et.y + et.h - m ||
      libres.some(function (q) { if (q === p) return false; var c = boiteDe(q); return b.x0 < c.x1 + m && c.x0 < b.x1 + m && b.y0 < c.y1 + m && c.y0 < b.y1 + m; });
    if (!gene) return;
    var places = ranger(libres, u, et) || ranger(libres, u, et, true);
    if (!places) { disposer(true); return; }     // plus assez de place à cette échelle : on refait toute la mise en place, un peu plus petit
    libres.forEach(function (q, i) {
      var x = (places[i].x - E.O.x) / u, y = (places[i].y - E.O.y) / u, bouge = Math.abs(x - q.maison.x) + Math.abs(y - q.maison.y) > 0.01;
      q.maison = { x: x, y: y };
      if (!bouge || !q.reserve || q.doigt !== null) return;
      q.el.classList.add('glisse'); q.x = x; q.y = y; poserEl(q);
      plusTard(function () { if (q.doigt === null) q.el.classList.remove('glisse'); }, calme ? 30 : 460);
    });
  }
  // « garde » : les pièces déjà sorties de l'étagère restent où l'enfant les a posées (leur place est comptée en carreaux de la figure)
  function disposer(garde) {
    if (!E.defi || document.body.getAttribute('data-ecran') !== 'jeu') return;
    zones();
    var a = $('actions'); a.style.left = Z.actions.x + 'px'; a.style.width = Z.actions.l + 'px';
    if (E.defi.quiz) { quiz.redessiner(); return; }
    boite($('planche'), Z.planche); boite($('etagere'), Z.etagere);
    var fig = E.fig, pad = Math.min(46, Z.planche.l * 0.07), u = Math.min((Z.planche.l - 2 * pad) / fig.l, (Z.planche.h - 2 * pad) / fig.h, 128), places = null;
    var libres = E.pieces.filter(function (p) { return !p.fige; });
    for (var essai = 0; essai < 60 && !(places = ranger(libres, u, Z.etagere)); essai++) u *= 0.96;
    E.u = u; E.O = { x: Z.planche.x + Z.planche.l / 2, y: Z.planche.y + Z.planche.h / 2 };
    E.pieces.forEach(function (p, i) {
      var pl = (places || [])[libres.indexOf(p)] || { x: Z.etagere.x + Z.etagere.l / 2, y: Z.etagere.y + Z.etagere.h / 2 };
      p.maison = { x: (pl.x - E.O.x) / u, y: (pl.y - E.O.y) / u };
      if (p.doigt !== null) { p.doigt = null; p.leve = false; }
      if (garde === true ? p.reserve : !p.fige && !p.ok) { p.x = p.maison.x; p.y = p.maison.y; p.reserve = true; }
      habiller(p, u); poserEl(p);
    });
    dessinerCreux();
    document.querySelectorAll('#pieces .oeil').forEach(function (o) { o.parentNode.removeChild(o); });
    if (E.fini) yeux();
  }
  function chemin(s, u, O) {
    if (s.rond) return null;
    return s.pts.map(function (p) { return (O.x + p[0] * u).toFixed(1) + ',' + (O.y + p[1] * u).toFixed(1); }).join(' ');
  }
  function dessinerCreux() {
    var c = $('creux'), u = E.u, O = E.O, guide = E.defi.guide;
    vider(c);
    c.setAttribute('viewBox', '0 0 ' + window.innerWidth + ' ' + window.innerHeight);
    function trace(parent, attrs, dy) {
      E.slots.forEach(function (s) {
        var a = {}, k; for (k in attrs) a[k] = attrs[k];
        if (s.rond) { a.cx = (O.x + s.c[0] * u).toFixed(1); a.cy = (O.y + s.c[1] * u + dy).toFixed(1); a.r = (s.rond * u).toFixed(1); svg('circle', a, parent); }
        else { a.points = chemin(s, u, O); if (dy) a.transform = 'translate(0,' + dy + ')'; svg('polygon', a, parent); }
      });
    }
    trace(svg('g', {}, c), { fill: '#fff6e0', stroke: '#fff6e0', 'stroke-width': 3, 'stroke-linejoin': 'round' }, 3);     // le rebord clair du creux
    trace(svg('g', {}, c), { fill: '#5b3a1e', stroke: '#5b3a1e', 'stroke-width': 3, 'stroke-linejoin': 'round' }, 0);     // le creux
    if (guide) trace(svg('g', {}, c), { fill: 'none', stroke: '#f6e3c0', 'stroke-opacity': 0.75, 'stroke-width': 2.5, 'stroke-dasharray': '2 7', 'stroke-linecap': 'round', 'stroke-linejoin': 'round' }, 2);
    if (E.defi.type === 'pavage') {
      var g = svg('g', { fill: 'none', stroke: '#f6e3c0', 'stroke-opacity': 0.35, 'stroke-width': 1.5 }, c);
      E.fig.cases.forEach(function (k) { svg('polygon', { points: k.map(function (p) { return (O.x + p[0] * u).toFixed(1) + ',' + (O.y + p[1] * u + 2).toFixed(1); }).join(' ') }, g); });
    }
  }

  /* ───────────── bouger une pièce ───────────── */
  function glisser(p, x, y, tours, envers, apres, duree) {
    p.el.classList.add('glisse'); p.el.style.zIndex = ++E.z;
    p.x = x; p.y = y; if (tours !== undefined) p.tours = tours; if (envers !== undefined) p.envers = envers;
    p.leve = false; poserEl(p);
    plusTard(function () { p.el.classList.remove('glisse'); if (apres) apres(); }, calme ? 30 : (duree || 460));
  }
  function rentrer(p) { p.reserve = true; p.ok = false; retasser(p); glisser(p, p.maison.x, p.maison.y); }
  function secouer(p) { var t = p.el.firstChild; t.classList.remove('non'); void t.offsetWidth; t.classList.add('non'); }
  function choisir(p) {
    if (E.choisie && E.choisie.el) E.choisie.el.classList.remove('choisie');
    E.choisie = p; if (p) p.el.classList.add('choisie');
  }
  // le plus court chemin pour tourner jusqu'à « tours » (à 8 près)
  function versTours(p, tours) { var d = (((tours - p.tours) % 8) + 12) % 8 - 4; return p.tours + (d === -4 ? 4 : d); }
  function attraper(p, prise) {
    var d = null;
    prise.addEventListener('pointerdown', function (e) {
      if (p.fige || E.bloque || E.fini || p.doigt !== null || (e.button && e.button !== 0)) return;
      e.preventDefault();
      try { prise.setPointerCapture(e.pointerId); } catch (x) {}
      p.doigt = e.pointerId; p.el.style.zIndex = ++E.z; p.el.classList.remove('glisse');
      d = { x: e.clientX, y: e.clientY, px: p.x, py: p.y, bouge: false, e: emprise(p) };
      choisir(p); son.prise();
    });
    prise.addEventListener('pointermove', function (e) {
      if (!d || e.pointerId !== p.doigt) return;
      var dx = e.clientX - d.x, dy = e.clientY - d.y;
      if (!d.bouge && dx * dx + dy * dy > 64) { d.bouge = true; p.leve = true; p.ok = false; p.reserve = false; }
      if (!d.bouge) return;
      var W = window.innerWidth, H = window.innerHeight, u = E.u;
      // la pièce reste tout entière à l'écran, sous la barre du haut : on peut toujours la reprendre
      var x0 = (6 - E.O.x) / u - d.e.x0, x1 = (W - 6 - E.O.x) / u - d.e.x1, y0 = (Z.haut - E.O.y) / u - d.e.y0, y1 = (H - 6 - E.O.y) / u - d.e.y1;
      p.x = x0 <= x1 ? Math.max(x0, Math.min(x1, d.px + dx / u)) : d.px + dx / u;
      p.y = y0 <= y1 ? Math.max(y0, Math.min(y1, d.py + dy / u)) : d.py + dy / u;
      poserEl(p);
    });
    function fin(e) {
      if (!d || e.pointerId !== p.doigt) return;
      var bouge = d.bouge; d = null; p.doigt = null; p.leve = false;
      try { prise.releasePointerCapture(e.pointerId); } catch (x) {}
      if (e.type === 'pointercancel') { poserEl(p); return; }
      if (bouge) lacher(p); else tourner(p);
    }
    prise.addEventListener('pointerup', fin); prise.addEventListener('pointercancel', fin);
  }
  function tourner(p) {
    p.tours += E.defi.pas; son.tourne(); poserEl(p);
    if (!p.reserve) evaluer(p, true); else retasser(p);
  }
  function retourner() {
    var p = E.choisie && !E.choisie.fige ? E.choisie : null;
    if (!p || !chirale(p.pts)) p = E.pieces.filter(function (q) { return !q.fige && chirale(q.pts); })[0];
    if (!p) return;
    choisir(p); p.envers = !p.envers; p.ok = false; son.tourne(); p.el.style.zIndex = ++E.z; poserEl(p);
    if (!p.reserve) evaluer(p, true); else retasser(p);
  }
  function lacher(p) {
    // lâchée sur l'étagère : elle retourne à sa place de repos
    var px = E.O.x + p.x * E.u, py = E.O.y + p.y * E.u, e = Z.etagere;
    if (px > e.x && px < e.x + e.l && py > e.y && py < e.y + e.h) { rentrer(p); return; }
    // lâchée tout en bas, là où sont les boutons : elle pourrait se cacher dessous, elle rentre aussi
    var em = emprise(p);
    if (E.O.y + (p.y + em.y1) * E.u > window.innerHeight - Z.bas + 6 && E.O.x + (p.x + em.x0) * E.u < Z.actions.x + Z.actions.l) { rentrer(p); return; }
    evaluer(p, false);
  }

  /* ───────────── la pièce est-elle bien placée ? ───────────── */
  function sommets(p, dx, dy) { return G.poser(p.pts, p.tours, p.envers, p.x + (dx || 0), p.y + (dy || 0)); }
  function monde(p, dx, dy) { return p.parts.map(function (m) { return G.poser(m, p.tours, p.envers, p.x + (dx || 0), p.y + (dy || 0)); }); }
  function dansLeLogement(p, s) { return G.memesSommets(G.poser(p.pts, p.tours, p.envers), G.recentrer(s.pts, s.c), 0.02); }
  // en mode « plan », sans bouton pour retourner : le nombre de crans pour que p remplisse s, ou -1
  function crans(p, s) {
    var c = G.recentrer(s.pts, s.c);
    if (p.cle !== s.cle) return -1;
    for (var t = 0; t < 8; t += E.defi.pas) if (G.memesSommets(G.poser(p.pts, p.tours + t, p.envers), c, 0.02)) return t;
    return -1;
  }
  function evaluer(p, discret) { if (E.defi.guide) evaluerGuide(p, discret); else evaluerLibre(p, discret); }

  // Avec le plan (4 ans, premier tangram) : chaque pièce a son logement, dessiné en pointillés.
  function evaluerGuide(p, discret) {
    var d2 = function (s) { return Math.pow(s.c[0] - p.x, 2) + Math.pow(s.c[1] - p.y, 2); };
    var libres = E.slots.filter(function (s) { return !s.occupe; }).sort(function (a, b) { return d2(a) - d2(b); });
    var tol = function (s) { return Math.max(0.6, 0.6 * s.rayon, 30 / E.u); };
    var bon = libres.filter(function (s) { return crans(p, s) >= 0 && Math.sqrt(d2(s)) < tol(s); })[0];
    if (bon) {
      if (dansLeLogement(p, bon)) { emboiter(p, bon, false); return; }
      if (discret) { poserEl(p); return; }
      erreur(p, 'tourne', bon); return;
    }
    if (discret) { poserEl(p); return; }
    var autre = libres.filter(function (s) { return Math.sqrt(d2(s)) < Math.max(0.5, 0.75 * s.rayon); })[0];
    if (autre) { erreur(p, 'forme', autre); return; }
    poserEl(p);
  }
  function emboiter(p, s, parAide) {
    s.occupe = p; p.fige = true; p.ok = true; p.reserve = false;
    var k = E.defi.guide ? crans(p, s) : -1, o = k >= 0 ? { tours: p.tours + (k > 4 ? k - 8 : k), envers: p.envers } : (G.retrouver(p.pts, s.pts, 1) || { tours: p.tours, envers: p.envers });
    if (k < 0) o.tours = versTours(p, o.tours);
    glisser(p, s.c[0], s.c[1], dansLeLogement(p, s) ? p.tours : o.tours, dansLeLogement(p, s) ? p.envers : o.envers, function () {
      son.toc(); etincelle(E.O.x + s.c[0] * E.u, E.O.y + s.c[1] * E.u, p.teinte);
      if (E.age === '4' && /^trous/.test(E.defi.figure) && !parAide) dire(p.nom.replace(/^le /, 'Le ') + ' !', true);
      E.bloque = false; gagne();
    }, parAide ? 700 : 170);
    if (E.choisie === p) choisir(null);
  }

  // Sans le plan (tangrams, pavages) : la pièce s'aimante aux coins voisins ; tout ce qui remplit la silhouette sans chevauchement est accepté.
  function chevauchement(p, pm) {
    var s = 0;
    E.pieces.forEach(function (q) { if (q !== p && !q.reserve && q.doigt === null) s += G.aireCommune(pm, monde(q)); });
    return s;
  }
  function evaluerLibre(p, discret) {
    var a = G.aireMorceaux(p.parts), R = Math.max(0.42, 24 / E.u), cibles = E.points.slice(), mes = sommets(p);
    E.pieces.forEach(function (q) { if (q !== p && !q.reserve) cibles = cibles.concat(sommets(q)); });
    var creux = E.creux, note0 = function (dx, dy) { var pm = monde(p, dx, dy), i = G.aireCommune(pm, creux), c = chevauchement(p, pm); return { dx: dx, dy: dy, dedans: i, sur: c, note: i - c, d: Math.sqrt(dx * dx + dy * dy) }; };
    var mieux = note0(0, 0), vus = {};
    mes.forEach(function (v) { cibles.forEach(function (c) {
      var dx = c[0] - v[0], dy = c[1] - v[1];
      if (dx * dx + dy * dy > R * R) return;
      var k = Math.round(dx * 200) + ',' + Math.round(dy * 200); if (vus[k]) return; vus[k] = 1;
      var n = note0(dx, dy);
      // à note égale, on préfère une place aimantée (la plus proche) à la place exacte du doigt : les pièces restent alignées
      if (n.note > mieux.note + 1e-4 || (Math.abs(n.note - mieux.note) <= 1e-4 && (mieux.d === 0 || n.d < mieux.d))) mieux = n;
    }); });
    // l'aimant n'attire la pièce que vers une place où elle rentre tout entière, sans rien chevaucher
    var pile = mieux.dedans > a * 0.985 && mieux.sur < a * 0.015, ici = pile ? mieux : note0(0, 0);
    p.ok = pile;
    if (pile) {
      p.el.classList.add('glisse'); p.x += mieux.dx; p.y += mieux.dy; poserEl(p);
      plusTard(function () { p.el.classList.remove('glisse'); }, 150);
      son.toc(); gagne(); return;
    }
    poserEl(p);
    if (discret || ici.dedans < 0.3 * a) return;                                   // posée à côté de la planche : rien à dire
    erreur(p, ici.sur > a * 0.05 ? 'chevauche' : 'depasse');
  }

  /* ───────────── l'erreur déclenche une aide, jamais une punition ───────────── */
  function erreur(p, genre, slot) {
    E.erreurs++; E.suite++; son.doux(); secouer(p);
    var petit = E.age === '4', seuil = petit ? 2 : 3;
    if (E.suite >= seuil) { E.suite = 0; if (genre === 'forme') rentrer(p); plusTard(function () { aider(genre === 'tourne' || genre === 'forme' ? p : null); }, 500); return; }
    if (genre === 'tourne') { expliquer(petit ? 'Presque ! Touche ' + p.nom + ' pour le tourner.' : 'C’est la bonne place ! Touche la pièce pour la tourner.'); poserEl(p); }
    else if (genre === 'forme') { expliquer(p.nom === slot.nom ? (aireDe(p) > aireDe(slot) + 0.05 ? 'Cette pièce est trop grande pour cette place. Cherche une place plus grande.' : aireDe(p) < aireDe(slot) - 0.05 ? 'Cette pièce est trop petite pour cette place. Cherche une place plus petite.' : 'Cette pièce ne va pas ici. Cherche sa place.') : (petit ? 'Ça, c’est ' + p.nom + '. Ici, il faut ' + slot.nom + '.' : 'Cette place est pour ' + slot.nom + '. Regarde bien les pointillés.')); rentrer(p); clignoter(p); }
    else if (genre === 'chevauche') expliquer('Deux pièces se chevauchent. Glisse-la juste à côté de l’autre.');
    else expliquer('La pièce dépasse de la silhouette. Essaie de la tourner ou de la glisser.');
  }
  function aireDe(x) { return x.rond ? Math.PI * x.rond * x.rond : Math.abs(G.aire(x.pts)); }
  // le bon logement de la pièce clignote un instant
  function clignoter(p, place) {
    var s = place || E.slots.filter(function (x) { return !x.occupe && crans(p, x) >= 0; })[0], a = { 'class': 'ici', fill: 'none' };
    if (!s) return;
    if (s.rond) { a.cx = E.O.x + s.c[0] * E.u; a.cy = E.O.y + s.c[1] * E.u; a.r = s.rond * E.u; } else a.points = chemin(s, E.u, E.O);
    var e = svg(s.rond ? 'circle' : 'polygon', a, $('creux'));
    plusTard(function () { if (e.parentNode) e.parentNode.removeChild(e); }, 2200);
  }
  // Une pièce se place toute seule, et on dit laquelle.
  // « seulement » (premier appui sur Indice) : on dit quoi chercher ; la pièce ne se place toute seule qu'au second appui.
  function aider(voulue, seulement) {
    if (E.bloque || E.fini) return;
    var tenus = E.slots.filter(function (s) { return E.pieces.some(function (q) { return !q.reserve && q.cle === s.cle && G.memesSommets(sommets(q), s.pts, 0.03); }); });
    var libres = E.slots.filter(function (s) { return tenus.indexOf(s) < 0; }).sort(function (a, b) { return b.rayon - a.rayon; });
    var enPlace = function (q) { return q.fige || E.slots.some(function (s) { return q.cle === s.cle && !q.reserve && G.memesSommets(sommets(q), s.pts, 0.03); }); };
    var dispo = E.pieces.filter(function (q) { return !enPlace(q); });
    var p = null, s = null, va = function (q, x) { return E.defi.guide ? crans(q, x) >= 0 : q.cle === x.cle; };
    if (voulue && dispo.indexOf(voulue) >= 0) { s = libres.filter(function (x) { return va(voulue, x); })[0]; if (s) p = voulue; }
    for (var j = 0; j < libres.length && !p; j++) {      // sinon : le plus grand logement vide d'abord
      var q = dispo.filter(function (x) { return va(x, libres[j]); })[0];
      if (q) { p = q; s = libres[j]; }
    }
    if (!p) return;
    if (seulement && E.montree !== p) {
      E.montree = p; choisir(p); son.aide();
      if (E.defi.guide) { clignoter(p, s); expliquer('Regarde ' + p.nom + ' : sa place clignote.' + (crans(p, s) > 0 ? ' Touche-le pour le tourner, puis glisse-le.' : ' Glisse-le dedans.')); }
      else expliquer('Cherche la place de cette pièce : ' + p.nom + '. Tourne-la jusqu’à ce que ses bords suivent ceux de la silhouette. Sinon, redemande un indice.');
      return;
    }
    E.montree = null; E.aides++; E.bloque = true; son.aide();
    // on libère la place : les pièces qui gênent retournent sur l'étagère
    E.pieces.forEach(function (q) { if (q !== p && !q.reserve && !enPlace(q) && G.aireCommune(monde(q), s.partsMonde) > 0.01) rentrer(q); });
    expliquer((E.age === '4' ? 'Regarde : ' : 'Un coup de main : ') + p.nom + ' va ici.');
    p.el.classList.add('aidee');
    emboiter(p, s, true);
  }

  /* ───────────── la figure est finie ───────────── */
  function gagne() {
    if (E.fini || E.defi.quiz) return;
    var tout = E.defi.guide ? E.slots.every(function (s) { return s.occupe; })
      : E.pieces.every(function (p) { return p.ok && !p.reserve; }) && Math.abs(E.pieces.reduce(function (a, p) { return a + G.aireCommune(monde(p), E.creux); }, 0) - G.aireMorceaux(E.creux)) < 0.12;
    if (!tout) return;
    E.fini = true; E.bloque = true; choisir(null);
    E.pieces.forEach(function (p) { p.fige = true; p.leve = false; poserEl(p); });
    plusTard(function () {
      $('pieces').style.transformOrigin = E.O.x + 'px ' + (E.O.y + (/tangue|hoche|danse/.test(E.fig.anim) ? E.fig.h * E.u / 2 : 0)) + 'px';
      $('pieces').className = 'vivant anim-' + E.fig.anim; $('creux').setAttribute('class', 'efface');
      yeux();
      fete(E.O.x, E.O.y);
      reussi(/^trous/.test(E.defi.figure) ? 'Toutes les formes sont rangées !' : 'C’est ' + E.fig.nom + ' !');
    }, 380);
  }
  function yeux() {
    E.fig.yeux.forEach(function (y) {
      var o = div('oeil' + (E.fig.miroir ? ' gauche' : ''), $('pieces')), t = Math.max(9, E.u * 0.2);
      o.style.width = o.style.height = t + 'px'; o.style.left = (E.O.x + y[0] * E.u - t / 2) + 'px'; o.style.top = (E.O.y + y[1] * E.u - t / 2) + 'px';
    });
  }
  function reussi(phrase) {
    var age = E.age, n = E.n, d = E.defi, etoiles = E.erreurs + E.aides === 0 ? 3 : (E.erreurs + E.aides <= 3 ? 2 : 1);
    var avant = note3(age, n);
    if (!d.quiz) avis(E.erreurs + E.aides === 0);
    memo[age].etoiles[d.memo] = Math.max(avant, etoiles); garder();
    son.bravo();
    // une étape entière réussie : un paquet de cartes, une seule fois par étape
    var par = D.PAR_ETAPE[age], etape = Math.floor(n / par), finie = true, adresse = '';
    for (var i = etape * par; i < (etape + 1) * par; i++) if (!note3(age, i)) finie = false;
    if (finie && n === (etape + 1) * par - 1) {
      try { if (window.Paquet && window.Paquet.donner) adresse = window.Paquet.donner(age === '4' ? '4' : '7', 'atelier-formes-' + age + '-etape-' + (etape + 1)) || ''; } catch (e) { adresse = ''; }
    }
    plusTard(function () {
      var b = $('bravo'), dernier = n === D[age].length - 1;
      b.hidden = false; b.setAttribute('data-etoiles', etoiles); document.body.classList.add('reussi');     // les boutons du bas s'effacent sous le carton
      ecrire($('bravoTitre'), finie && n === (etape + 1) * par - 1 ? 'Étape réussie !' : 'Bravo !');
      ecrire($('bravoTexte'), phrase + (etoiles < 3 && age !== '4' ? ' Avec un peu d’aide : rejoue pour gagner 3 étoiles.' : ''));
      ecrire($('retiens'), d.retiens || ''); $('retiens').hidden = !d.retiens;
      bravoNe = performance.now();
      $('paquet').hidden = !adresse; if (adresse) $('paquet').href = adresse;
      $('suivant').setAttribute('aria-label', dernier ? 'Terminer' : 'Défi suivant');
      $('suivant').querySelector('.mot').textContent = dernier ? 'Terminer' : 'Suivant';
      if (finie && n === (etape + 1) * par - 1) son.fanfare();
      E.dit = age === '4' ? 'Bravo ! ' + phrase + ' ' + (d.retiens || '') + (adresse ? ' Tu gagnes un paquet de cartes ! Touche les cartes pour l’ouvrir, ou la flèche pour continuer.' : ' Touche la flèche pour continuer.')
        : $('bravoTitre').textContent + ' ' + $('bravoTexte').textContent + ' ' + (d.retiens || '');
      dire(age === '4' ? E.dit : (adresse ? 'Étape réussie ! Tu gagnes un paquet de cartes.' : ''), true);
      $('suivant').focus({ preventScroll: true });
    }, calme ? 300 : 1300);
  }

  /* ───────────── la fête : des copeaux de bois de toutes les formes ───────────── */
  function etincelle(x, y, teinte) {
    if (calme) return;
    for (var i = 0; i < 6; i++) {
      var e = div('eclat', $('fete')), a = i * Math.PI / 3 + 0.3;
      e.style.left = x + 'px'; e.style.top = y + 'px'; e.style.background = COUL[teinte] || '#fff';
      e.style.setProperty('--dx', Math.cos(a) * 46 + 'px'); e.style.setProperty('--dy', Math.sin(a) * 46 + 'px');
      (function (el) { setTimeout(function () { if (el.parentNode) el.parentNode.removeChild(el); }, 600); })(e);
    }
  }
  function fete(x, y) {
    if (calme) return;
    var noms = Object.keys(COUL), formes = ['50%', '4px', 'tri'];
    for (var i = 0; i < 30; i++) {
      var e = div('copeau', $('fete')), a = Math.random() * Math.PI * 2, d = 120 + Math.random() * 260, f = formes[i % 3];
      e.style.left = x + 'px'; e.style.top = y + 'px'; e.style.background = COUL[noms[i % noms.length]];
      if (f === 'tri') e.style.clipPath = 'polygon(50% 0, 100% 100%, 0 100%)'; else e.style.borderRadius = f;
      e.style.setProperty('--dx', Math.cos(a) * d + 'px'); e.style.setProperty('--dy', (Math.sin(a) * d - 80) + 'px'); e.style.setProperty('--r', (Math.random() * 720 - 360) + 'deg');
      e.style.animationDelay = (Math.random() * 0.15) + 's';
      (function (el) { setTimeout(function () { if (el.parentNode) el.parentNode.removeChild(el); }, 1900); })(e);
    }
  }

  /* ───────────── lancer un défi ───────────── */
  function melanger(t) { for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  function lancer(n) {
    toutArreter();
    var age = E.age, d = D[age][n];
    E.n = n; E.defi = d; E.deja = !!note3(age, n); E.erreurs = E.aides = E.suite = 0; E.bloque = false; E.fini = false; E.choisie = null; E.montree = null; E.q = 0; E.pieces = []; E.slots = []; E.pret = false;
    d.quiz = !/^(puzzle|tangram|pavage)$/.test(d.type);
    d.guide = d.type === 'puzzle';
    d.pas = age === '4' || d.type === 'pavage' ? 2 : 1;
    montrer('jeu');
    document.body.setAttribute('data-genre', d.quiz ? 'quiz' : 'pieces');
    $('num').textContent = (n + 1) + ' / ' + D[age].length;
    vider($('pieces')); vider($('creux')); vider($('fete')); $('creux').setAttribute('class', '');
    $('quiz').hidden = !d.quiz; $('planche').hidden = $('etagere').hidden = d.quiz;
    $('recommencer').hidden = false; $('indice').hidden = false; $('retourner').hidden = true;
    if (age === '4') { consigne('', d.dire); plusTard(function () { dire(d.dire); }, 350); } else consigne(d.titre, d.texte);
    if (d.quiz) { vider($('figure')); zones(); disposer(); quiz.lancer(); E.pret = true; disposer(); return; }

    var fig = E.fig = charger(d.figure, age === '4', age === '4' && Math.random() < 0.5);
    E.slots = fig.slots;
    E.creux = []; E.points = [];
    // les points qui aimantent : les coins des logements et, pour accepter d'autres solutions, les nœuds du quadrillage de la silhouette
    var aimant = function (p) { if (!E.points.some(function (q) { return Math.abs(q[0] - p[0]) < 1e-3 && Math.abs(q[1] - p[1]) < 1e-3; })) E.points.push(p); };
    fig.slots.forEach(function (s) { E.creux = E.creux.concat(s.partsMonde); s.pts.forEach(aimant); });
    fig.cases.forEach(function (c) { c.forEach(aimant); });
    var pieces = fig.slots.map(nouvellePiece);
    // les pièces données d'avance (les plus grandes), puis les autres, mélangées, tournées, parfois retournées
    var donnees = fig.slots.slice().sort(function (a, b) { return b.rayon - a.rayon; }).slice(0, d.donnes || 0);
    // chez les 4 ans, quelques pièces attendent tournées : pas toujours les mêmes, ni du même nombre de crans
    var aTourner = melanger(pieces.filter(function (p) { return !p.rond && !memeApres(p.pts, 2, false); })).slice(0, age === '4' ? d.tournees || 0 : 0);
    pieces.forEach(function (p, i) {
      var s = fig.slots[i], o = G.retrouver(p.pts, s.pts, 1) || { tours: 0, envers: false };
      p.el = div('piece', null);
      p.tours = o.tours; p.envers = o.envers;
      if (donnees.indexOf(s) >= 0) { p.donnee = true; p.fige = true; p.ok = true; p.reserve = false; p.x = s.c[0]; p.y = s.c[1]; s.occupe = p; return; }
      if (p.rond) return;
      if (age === '4') { if (aTourner.indexOf(p) >= 0) { var choixCrans = n < 3 ? [-2] : [-2, 2, 4].filter(function (t) { return !memeApres(p.pts, t, false); }); p.tours += choixCrans[Math.floor(Math.random() * choixCrans.length)]; } }
      else {
        p.tours += d.pas * (1 + Math.floor(Math.random() * (8 / d.pas - 1)));
        if (!d.guide && chirale(p.pts) && Math.random() < 0.6) p.envers = !p.envers;
      }
    });
    E.pieces = melanger(pieces.filter(function (p) { return !p.fige; })).concat(pieces.filter(function (p) { return p.fige; }));
    E.pieces.forEach(function (p) { $('pieces').appendChild(p.el); });
    $('retourner').hidden = d.guide || !E.pieces.some(function (p) { return chirale(p.pts); });
    E.pret = true;
    disposer();
  }

  /* ───────────── les questions des 7 ans ───────────── */
  var quiz = (function () {
    var K = 100, fig = $('figure'), etat = {};
    function message(t) { ecrire($('message'), t || ''); }
    function boiteVue(x0, y0, x1, y1, m) { fig.setAttribute('viewBox', [(x0 - m) * K, (y0 - m) * K, (x1 - x0 + 2 * m) * K, (y1 - y0 + 2 * m) * K].join(' ')); }
    function texte(x, y, t, parent, classe) { var e = svg('text', { x: x * K, y: y * K, 'class': classe || 'nombre', 'text-anchor': 'middle', 'dominant-baseline': 'central' }, parent || fig); e.textContent = t; return e; }
    function pips() {
      var o = $('pas'), n = (E.defi.etapes || E.defi.figures).length; vider(o);
      for (var i = 0; i < n; i++) { var li = document.createElement('li'); li.className = i < E.q ? 'fait' : (i === E.q ? 'ici' : ''); o.appendChild(li); }
    }
    // montre les éléments un par un en comptant ; « seul » : un seul visible à la fois
    function compter(els, lent, seul, apres, dit) {
      var pas = lent ? 620 : 210;
      els.forEach(function (e) { e.forEach(function (x) { x.classList.remove('vu'); }); });
      els.forEach(function (e, i) {
        plusTard(function () {
          if (seul && i) els[i - 1].forEach(function (x) { x.classList.remove('vu'); });
          e.forEach(function (x) { x.classList.add('vu'); });
          son.compte(i); if (lent) message(dit ? dit(i) : String(i + 1));
        }, 250 + i * pas);
      });
      plusTard(function () { if (apres) apres(); }, 250 + els.length * pas + (lent ? 500 : 250));
    }
    // le premier indice dit comment compter, le second compte avec l'enfant
    var ASTUCES = { cotes: 'Suis le bord avec ton doigt : chaque trait droit est un côté. Arrête-toi quand tu retrouves ton point de départ.',
      sommets: 'Pose ton doigt sur un coin et fais le tour : compte chaque coin une seule fois.',
      aire: 'Compte les carreaux ligne par ligne, puis assemble les demi-carreaux deux par deux s’il y en a.',
      perimetre: 'Pars d’un coin et fais le tour : compte 1 pour chaque côté de carreau, seulement sur le bord.',
      triangles: 'Compte d’abord les plus petits triangles, puis cherche ceux qui sont faits de plusieurs morceaux.' };
    function astuce(t) { if (etat.astuce) return false; etat.astuce = true; son.aide(); message(t); return true; }
    function reponses(choix, bonne, expliquerLent, phraseFin) {
      var r = $('reponses'); vider(r);
      choix.forEach(function (v) {
        var b = document.createElement('button'); b.type = 'button'; b.textContent = v; b.setAttribute('data-v', v); r.appendChild(b);
        b.addEventListener('click', function () {
          if (E.bloque || b.disabled) return;
          if (v === bonne) {
            E.bloque = true; b.classList.add('bon'); son.bon(); message(phraseFin);
            expliquerLent(false, function () { plusTard(suivante, 700); });
          } else {
            E.erreurs++; E.bloque = true; b.disabled = true; b.classList.add('essaye'); son.doux();
            message(E.defi.type === 'question' ? 'Pas tout à fait. Cherchons ensemble !' : 'Pas tout à fait. Comptons ensemble !');
            plusTard(function () { expliquerLent(true, function () { message(phraseFin); E.bloque = false; var bb = r.querySelector('[data-v="' + bonne + '"]'); if (bb) bb.classList.add('appel'); }); }, 600);
          }
        });
      });
      etat.indice = function () {
        if (E.bloque || astuce((E.etape.astuce || ASTUCES[E.etape.quoi || E.defi.type]) + (E.defi.type === 'question' ? ' Redemande un indice pour chercher ensemble.' : ' Redemande un indice pour compter ensemble.'))) return;
        E.aides++; E.bloque = true; son.aide(); message(E.defi.type === 'question' ? 'Cherchons ensemble !' : 'Comptons ensemble !');
        expliquerLent(true, function () { message(phraseFin); E.bloque = false; var bb = r.querySelector('[data-v="' + bonne + '"]'); if (bb) bb.classList.add('appel'); });
      };
    }
    function suivante() {
      avis(E.erreurs + E.aides === etat.avant);
      E.q++; E.bloque = false;
      if (E.q >= (E.defi.etapes || E.defi.figures).length) {
        E.fini = true; pips(); fete(window.innerWidth / 2, window.innerHeight / 2);
        reussi({ compte: 'Tu sais compter les côtés et les sommets.', angles: 'Tu reconnais l’angle droit, même penché.', mesure: 'Tu sais mesurer sur le quadrillage.',
          triangles: 'Aucun triangle ne t’échappe.', reproduire: E.defi.miroir ? 'Ton reflet est parfait.' : 'Ta figure est la copie exacte du modèle.', question: 'Quatre questions, quatre réponses. Quel bel ouvrage !' }[E.defi.type]);
        return;
      }
      etape();
    }
    var poly = function (pts) { return pts.map(function (p) { return p[0] * K + ',' + p[1] * K; }).join(' '); };

    function compte(e) {
      var n = e.pts.length, c = G.centre(e.pts), cotes = e.quoi === 'cotes', els = [];
      boiteVue(0, 0, 6, 5, 0.5);
      svg('polygon', { points: poly(e.pts), 'class': 'bois' }, fig); svg('polygon', { points: poly(e.pts), fill: 'url(#veines)' }, fig);
      e.pts.forEach(function (p, i) {
        var q = e.pts[(i + 1) % n], mx = cotes ? (p[0] + q[0]) / 2 : p[0], my = cotes ? (p[1] + q[1]) / 2 : p[1];
        var dx = mx - c[0], dy = my - c[1], L = Math.sqrt(dx * dx + dy * dy) || 1;
        if (cotes) { var nx = q[1] - p[1], ny = p[0] - q[0], N = Math.sqrt(nx * nx + ny * ny); if (nx * dx + ny * dy < 0) { nx = -nx; ny = -ny; } dx = nx / N * L; dy = ny / N * L; }
        var marque = cotes ? svg('line', { x1: p[0] * K, y1: p[1] * K, x2: q[0] * K, y2: q[1] * K, 'class': 'trait compteur' }, fig) : svg('circle', { cx: p[0] * K, cy: p[1] * K, r: 15, 'class': 'point compteur' }, fig);
        els.push([marque, texte(mx + dx / L * 0.36, my + dy / L * 0.36, i + 1, fig, 'nombre compteur')]);
      });
      $('question').textContent = typo(cotes ? 'Combien de côtés a cette figure ?' : 'Combien de sommets (de coins) a cette figure ?');
      reponses(M.choix(n, 3), n, function (lent, apres) { compter(els, lent, false, apres); }, cotes ? 'Cette figure a ' + n + ' côtés.' : 'Cette figure a ' + n + ' sommets.');
    }

    // les questions de grands.js : un dessin fait de quelques genres de traits, et l'explication montrée pas à pas
    function dessiner(l, parent, cache) {
      return l.map(function (x) {
        var g = x[0], c = function (k) { return (k || '') + (cache ? ' compteur' : ''); }, a = function (r, t) { return [r * Math.cos(t * Math.PI / 180), -r * Math.sin(t * Math.PI / 180)]; };
        if (g === 'poly') return svg('polygon', { points: poly(x[1]), 'class': c(x[2]) }, parent);
        if (g === 'trait') return svg('line', { x1: x[1] * K, y1: x[2] * K, x2: x[3] * K, y2: x[4] * K, 'class': c('t9 ' + x[5]) }, parent);
        if (g === 'point') return svg('circle', { cx: x[1] * K, cy: x[2] * K, r: 11, 'class': c('point') }, parent);
        if (g === 'rond') return svg('circle', { cx: x[1] * K, cy: x[2] * K, r: x[3] * K, 'class': c(x[4] === 'vif' ? 't9 vif' : x[4]) }, parent);
        if (g === 'arc') { var p = a(x[3], x[4]), q = a(x[3], x[5]); return svg('path', { d: 'M' + (x[1] + p[0]) * K + ' ' + (x[2] + p[1]) * K + 'A' + x[3] * K + ' ' + x[3] * K + ' 0 ' + (Math.abs(x[5] - x[4]) > 180 ? 1 : 0) + ' ' + (x[5] > x[4] ? 0 : 1) + ' ' + (x[1] + q[0]) * K + ' ' + (x[2] + q[1]) * K, 'class': c('t9 vif') }, parent); }
        return texte(x[1], x[2], x[3], parent, c('nombre ' + (x[4] || '')));
      });
    }
    function question(e) {
      boiteVue(0, 0, 6, 5, 0.35);
      dessiner(e.dessin, fig, false);
      var pas = e.etapes.map(function (s) { return dessiner(s.d || [], fig, true); });
      ecrire($('question'), e.question);
      reponses(e.choix, e.bonne, function (lent, apres) {
        if (!lent) { pas.forEach(function (l) { l.forEach(function (x) { x.classList.add('vu'); }); }); plusTard(apres, 1500); return; }
        pas.forEach(function (l, i) { plusTard(function () { l.forEach(function (x) { x.classList.add('vu'); }); son.compte(i); ecrire($('message'), e.etapes[i].t); }, 250 + i * 1900); });
        plusTard(apres, 250 + pas.length * 1900);
      }, e.fin);
    }

    function mesure(e) {
      var d = e.dessin, W = Math.max.apply(0, d.map(function (l) { return l.length; })), H = d.length, els = [], rep, fin, g;
      boiteVue(0, 0, W, H, 0.8);
      g = svg('g', { 'class': 'quadrillage' }, fig);
      for (var x = -1; x <= W + 1; x++) svg('line', { x1: x * K, y1: -K, x2: x * K, y2: (H + 1) * K }, g);
      for (var y = -1; y <= H + 1; y++) svg('line', { x1: -K, y1: y * K, x2: (W + 1) * K, y2: y * K }, g);
      var cases = M.cases(d), morceaux = G.morceauxDessin(d);
      morceaux.forEach(function (m) { svg('polygon', { points: poly(m), 'class': 'carreau' }, fig); });
      if (e.quoi === 'aire') {
        var entiers = cases.filter(function (c) { return c[2] === '#'; }), demis = cases.filter(function (c) { return c[2] !== '#'; });
        rep = M.aire(d);
        entiers.concat(demis).forEach(function (c, i) {
          var m = G.morceauxDessin(d.map(function (l, yy) { return l.split('').map(function (ch, xx) { return xx === c[0] && yy === c[1] ? ch : '.'; }).join(''); }))[0], o = G.centre(m);
          els.push([svg('polygon', { points: poly(m), 'class': 'plein compteur' }, fig), texte(o[0], o[1], c[2] === '#' ? i + 1 : '½', fig, 'nombre compteur' + (c[2] === '#' ? '' : ' demi'))]);
        });
        fin = demis.length ? entiers.length + ' carreaux entiers et ' + demis.length + ' demi-carreaux : cela fait ' + rep + ' carreaux.' : 'L’aire est de ' + rep + ' carreaux.';
        $('question').textContent = typo('Quelle est l’aire de cette figure, en carreaux ?');
        reponses(M.choix(rep, 1), rep, function (lent, apres) { compter(els, lent, false, apres, function (i) { return i < entiers.length ? String(i + 1) : entiers.length + ' et ' + (i - entiers.length + 1) + ' demi' + (i > entiers.length ? 's' : ''); }); }, fin);
      } else {
        var bord = M.bord(d); rep = bord.length;
        bord.forEach(function (b, i) {
          var nx = -(b[3] - b[1]), ny = b[2] - b[0];
          els.push([svg('line', { x1: b[0] * K, y1: b[1] * K, x2: b[2] * K, y2: b[3] * K, 'class': 'trait compteur' }, fig), texte((b[0] + b[2]) / 2 - nx * 0.3, (b[1] + b[3]) / 2 - ny * 0.3, i + 1, fig, 'nombre petit compteur')]);
        });
        $('question').textContent = typo('Quel est le périmètre de cette figure, en côtés de carreau ?');
        reponses(M.choix(rep, 1), rep, function (lent, apres) { compter(els, lent, false, apres); }, 'Le tour de la figure mesure ' + rep + ' côtés de carreau.');
      }
    }

    function triangles(e) {
      var xs = [], ys = [], els = [];
      e.segs.forEach(function (s) { xs.push(s[0], s[2]); ys.push(s[1], s[3]); });
      boiteVue(Math.min.apply(0, xs), Math.min.apply(0, ys), Math.max.apply(0, xs), Math.max.apply(0, ys), 0.6);
      var liste = G.triangles(e.segs), g = svg('g', {}, fig);
      liste.forEach(function (t) { els.push([svg('polygon', { points: poly(t), 'class': 'plein compteur' }, g)]); });
      e.segs.forEach(function (s) { svg('line', { x1: s[0] * K, y1: s[1] * K, x2: s[2] * K, y2: s[3] * K, 'class': 'baguette' }, fig); });
      $('question').textContent = typo('Combien de triangles vois-tu dans cette figure ?');
      reponses(M.choix(liste.length, 1), liste.length, function (lent, apres) {
        compter(els, lent, true, function () { els[els.length - 1][0].classList.remove('vu'); if (apres) apres(); }, function (i) { return 'Triangle n° ' + (i + 1); });
      }, 'Il y a ' + liste.length + ' triangles, en comptant les petits et les grands.');
    }

    function angles(pts) {
      var droits = M.droits(pts), trouves = [], c = G.centre(pts), n = pts.length, aide = svg('g', {}, null);
      boiteVue(0, 0, 6, 5, 0.5);
      svg('polygon', { points: poly(pts), 'class': 'bois' }, fig); svg('polygon', { points: poly(pts), fill: 'url(#veines)' }, fig);
      fig.appendChild(aide);
      function coin(i, taille) {
        var p = pts[i], a = pts[(i + n - 1) % n], b = pts[(i + 1) % n], u = [a[0] - p[0], a[1] - p[1]], v = [b[0] - p[0], b[1] - p[1]], lu = Math.sqrt(u[0] * u[0] + u[1] * u[1]), lv = Math.sqrt(v[0] * v[0] + v[1] * v[1]);
        u = [u[0] / lu * taille, u[1] / lu * taille]; v = [v[0] / lv * taille, v[1] / lv * taille];
        return { p: p, u: u, v: v };
      }
      function marquer(i, parAide) {
        if (trouves.indexOf(i) >= 0) return;
        trouves.push(i);
        var k = coin(i, 0.42);
        svg('polygon', { points: poly([k.p, [k.p[0] + k.u[0], k.p[1] + k.u[1]], [k.p[0] + k.u[0] + k.v[0], k.p[1] + k.u[1] + k.v[1]], [k.p[0] + k.v[0], k.p[1] + k.v[1]]]), 'class': 'equerre' + (parAide ? ' aide' : '') }, fig);
        son.toc();
        message(trouves.length === droits.length ? 'Tous les angles droits sont trouvés !' : 'Oui, un angle droit ! Il en reste ' + (droits.length - trouves.length) + '.');
        if (trouves.length === droits.length) { E.bloque = true; plusTard(suivante, 1300); }
      }
      pts.forEach(function (p, i) {
        var h = svg('circle', { cx: p[0] * K, cy: p[1] * K, r: 60, 'class': 'cible', 'data-sommet': i, tabindex: 0, role: 'button', 'aria-label': 'Sommet ' + (i + 1) }, fig);
        svg('circle', { cx: p[0] * K, cy: p[1] * K, r: 11, 'class': 'point' }, fig);
        function touche() {
          if (E.bloque || trouves.indexOf(i) >= 0) return;
          if (droits.indexOf(i) >= 0) { marquer(i, false); return; }
          // l'équerre ne rentre pas : on la montre posée sur un côté, et l'écart avec l'autre côté
          E.erreurs++; E.suite++; son.doux(); vider(aide);
          var k = coin(i, 0.7), w = [-k.u[1], k.u[0]]; if (w[0] * k.v[0] + w[1] * k.v[1] < 0) w = [-w[0], -w[1]];
          svg('polygon', { points: poly([k.p, [k.p[0] + k.u[0], k.p[1] + k.u[1]], [k.p[0] + k.u[0] + w[0], k.p[1] + k.u[1] + w[1]], [k.p[0] + w[0], k.p[1] + w[1]]]), 'class': 'equerre fausse' }, aide);
          var a = M.angle(pts, i);
          message(a < 90 ? 'L’équerre ne rentre pas : cet angle est plus petit qu’un angle droit.' : 'L’équerre laisse un vide : cet angle est plus grand qu’un angle droit.');
          plusTard(function () { vider(aide); }, 2400);
          if (E.suite >= 2) { E.suite = 0; plusTard(function () { etat.indice(true); }, 900); }
        }
        h.addEventListener('click', touche);
        h.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); touche(); } });
      });
      $('question').textContent = typo('Touche tous les angles droits de cette figure.');
      vider($('reponses'));
      message(droits.length > 1 ? 'Il y en a ' + droits.length + ' à trouver.' : 'Il y en a un seul à trouver.');
      etat.indice = function (auto) {
        var reste = droits.filter(function (i) { return trouves.indexOf(i) < 0; });
        if (!reste.length || (E.bloque && !auto)) return;
        if (!auto && astuce('Imagine le coin d’une feuille posé sur chaque sommet : si l’angle est plus pointu ou plus ouvert, il n’est pas droit.')) return;
        if (!auto) E.aides++;
        son.aide(); marquer(reste[0], true);
        if (trouves.length < droits.length) message('Regarde : ici, l’équerre rentre pile. C’est un angle droit.');
      };
    }

    function reproduire(e) {
      var W = e.taille[0] - 1, H = e.taille[1] - 1, cote = window.innerWidth - 2 * Z.planche.x > (window.innerHeight - Z.haut - Z.bas) * 0.95,       /* côte à côte si le cadre est plus large que haut, l'un sous l'autre sinon */ ox = cote ? W + 1.6 : 0, oy = cote ? 0 : H + 1.5;
      // le miroir : la moitié à tracer est le reflet du modèle, à côté ou en dessous selon la place
      var but = !E.defi.miroir ? e.segs : e.segs.map(function (s) { return cote ? [W - s[0], s[1], W - s[2], s[3]] : [s[0], H - s[1], s[2], H - s[3]]; });
      if (E.defi.miroir && etat.sens !== cote) { etat.sens = cote; etat.faits = null; }
      E.but = { taille: e.taille, segs: but };
      var modele = M.pas(but), faits = etat.faits || {}, choisi = null, depart = null, traits = svg('g', {}, null), fantome = svg('g', {}, null);
      etat.faits = faits;
      boiteVue(0, 0, W + ox, H + oy, 0.72);
      [[0, 0, 'Le modèle'], [ox, oy, E.defi.miroir ? 'Le reflet' : 'Ta figure']].forEach(function (o, k) {
        svg('rect', { x: (o[0] - 0.5) * K, y: (o[1] - 0.5) * K, width: (W + 1) * K, height: (H + 1) * K, rx: 26, 'class': k ? 'ardoise a-toi' : 'ardoise' }, fig);
        texte(o[0] + W / 2, o[1] - 0.62, o[2], fig, 'legende');
        for (var y = 0; y <= H; y++) for (var x = 0; x <= W; x++) svg('circle', { cx: (o[0] + x) * K, cy: (o[1] + y) * K, r: 7, 'class': 'clou' }, fig);
      });
      if (E.defi.miroir) svg('line', cote ? { x1: (W + 0.8) * K, x2: (W + 0.8) * K, y1: -0.4 * K, y2: (H + 0.4) * K, 'class': 't9 miroir' } : { y1: (H + 0.62) * K, y2: (H + 0.62) * K, x1: -0.4 * K, x2: (W + 0.4) * K, 'class': 't9 miroir' }, fig);
      var montre = M.pas(e.segs);
      Object.keys(montre).forEach(function (k) { var s = montre[k]; svg('line', { x1: s[0] * K, y1: s[1] * K, x2: s[2] * K, y2: s[3] * K, 'class': 'baguette' }, fig); });
      fig.appendChild(fantome); fig.appendChild(traits);
      function redessine() {
        vider(traits);
        Object.keys(faits).forEach(function (k) { var s = modele[k]; svg('line', { x1: (ox + s[0]) * K, y1: (oy + s[1]) * K, x2: (ox + s[2]) * K, y2: (oy + s[3]) * K, 'class': 'baguette a-moi' }, traits); });
        fig.querySelectorAll('.cible').forEach(function (c) { c.classList.toggle('choisi', choisi !== null && c.getAttribute('data-p') === choisi.join(',')); });
      }
      function fini() { return Object.keys(modele).every(function (k) { return faits[k]; }); }
      function tracer(a, b) {
        var pas = M.pas([[a[0], a[1], b[0], b[1]]]), cles = Object.keys(pas);
        if (cles.every(function (k) { return modele[k]; })) {
          cles.forEach(function (k) { faits[k] = 1; }); son.toc(); E.suite = 0;
          var reste = Object.keys(modele).length - Object.keys(faits).length;
          message(reste ? 'Bien ! Encore ' + reste + ' petit' + (reste > 1 ? 's' : '') + ' trait' + (reste > 1 ? 's' : '') + '.' : 'C’est exactement le modèle !');
          redessine();
          if (fini()) { E.bloque = true; choisi = null; redessine(); etat.faits = null; plusTard(suivante, 1200); }
          return true;
        }
        // le trait n'est pas sur le modèle : il s'efface doucement, et on dit pourquoi
        E.erreurs++; E.suite++; son.doux();
        var f = svg('line', { x1: (ox + a[0]) * K, y1: (oy + a[1]) * K, x2: (ox + b[0]) * K, y2: (oy + b[1]) * K, 'class': 'baguette faux' }, fantome);
        plusTard(function () { if (f.parentNode) f.parentNode.removeChild(f); }, 900);
        message(E.defi.miroir ? 'Ce trait n’est pas dans le reflet. Compte les points jusqu’au miroir : il en faut autant de l’autre côté.' : 'Ce trait n’est pas sur le modèle. Compte les points : pars du même point et arrive au même point.');
        if (E.suite >= 2) { E.suite = 0; plusTard(function () { etat.indice(true); }, 950); }
        return false;
      }
      for (var y = 0; y <= H; y++) for (var x = 0; x <= W; x++) (function (x, y) {
        var c = svg('circle', { cx: (ox + x) * K, cy: (oy + y) * K, r: 50, 'class': 'cible', 'data-p': x + ',' + y, tabindex: 0, role: 'button', 'aria-label': 'Point colonne ' + (x + 1) + ', ligne ' + (y + 1) }, fig);
        function touche() {
          if (E.bloque) return;
          if (choisi && (choisi[0] !== x || choisi[1] !== y)) { tracer(choisi, [x, y]); choisi = [x, y]; }
          else if (choisi) choisi = null;
          else { choisi = [x, y]; son.clic(); }
          redessine();
        }
        c.addEventListener('pointerdown', function (ev) { depart = [x, y]; ev.preventDefault(); touche(); });
        c.addEventListener('pointerup', function () { if (depart && (depart[0] !== x || depart[1] !== y) && !E.bloque && choisi && choisi[0] === depart[0] && choisi[1] === depart[1]) { tracer(depart, [x, y]); choisi = [x, y]; redessine(); } depart = null; });
        c.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); touche(); } });
      })(x, y);
      $('question').textContent = typo(E.defi.miroir ? 'Trace le reflet : touche un point, puis un autre, pour tracer un trait.' : 'Reproduis le modèle : touche un point, puis un autre, pour tracer un trait.');
      vider($('reponses')); redessine();
      etat.indice = function (auto) {
        var reste = Object.keys(modele).filter(function (k) { return !faits[k]; });
        if (!reste.length || (E.bloque && !auto)) return;
        if (!auto && astuce(E.defi.miroir ? 'Prends un sommet du modèle, compte les points jusqu’au miroir, puis compte-en autant de l’autre côté.' : 'Choisis un trait du modèle. Compte les points depuis le bord pour trouver où il commence, puis où il finit.')) return;
        if (!auto) E.aides++;
        var s = modele[reste[0]]; son.aide(); faits[reste[0]] = 1; choisi = [s[2], s[3]];
        message(E.defi.miroir ? 'Un coup de main : ce trait est le reflet d’un trait du modèle. Il est à la même distance du miroir.' : 'Un coup de main : regarde le trait qui vient d’apparaître. Sur le modèle, compte les points pour trouver où il commence et où il finit.');
        redessine(); traits.lastChild && traits.querySelectorAll('line').forEach(function (l, i, tous) { if (i === tous.length - 1) l.classList.add('aide'); });
        if (fini()) { E.bloque = true; choisi = null; redessine(); etat.faits = null; plusTard(suivante, 1400); }
      };
    }

    // D'une partie à l'autre, les questions changent : une variante tirée au sort, puis la figure vue dans un miroir.
    function tirer(d) {
      var dejaVues = [];
      var hasard = function () { return Math.random() < 0.5; };
      return (d.etapes || d.figures).map(function (e) {
        if (d.type === 'question') { var x, n = 0; do { x = D.QUESTIONS[e.id](Math.random); } while (dejaVues.indexOf(JSON.stringify(x.donnee)) >= 0 && n++ < 30); dejaVues.push(JSON.stringify(x.donnee)); return x; }
        if (e.parmi) e = e.parmi[Math.floor(Math.random() * e.parmi.length)];
        var h = hasard(), v = hasard(), o = {}, k;
        var pts = function (p) { return p.map(function (q) { return [h ? 6 - q[0] : q[0], v ? 5 - q[1] : q[1]]; }); };
        if (d.type === 'angles') return pts(e);
        for (k in e) o[k] = e[k];
        if (d.type === 'compte') o.pts = pts(e.pts);
        else if (d.type === 'mesure') {
          var L = Math.max.apply(0, e.dessin.map(function (l) { return l.length; })), lignes = e.dessin.map(function (l) { while (l.length < L) l += '.'; return l; });
          if (h) lignes = lignes.map(function (l) { return l.split('').reverse().map(function (c) { return { a: 'b', b: 'a', c: 'd', d: 'c' }[c] || c; }).join(''); });
          if (v) lignes = lignes.reverse().map(function (l) { return l.split('').map(function (c) { return { a: 'd', d: 'a', b: 'c', c: 'b' }[c] || c; }).join(''); });
          o.dessin = lignes;
        } else {
          var xs = [], ys = [], W = e.taille ? e.taille[0] - 1 : 0, H = e.taille ? e.taille[1] - 1 : 0;
          e.segs.forEach(function (t) { xs.push(t[0], t[2]); ys.push(t[1], t[3]); });
          if (!e.taille) { W = Math.min.apply(0, xs) + Math.max.apply(0, xs); H = Math.min.apply(0, ys) + Math.max.apply(0, ys); }
          o.segs = e.segs.map(function (t) { return [h ? W - t[0] : t[0], v ? H - t[1] : t[1], h ? W - t[2] : t[2], v ? H - t[3] : t[3]]; });
        }
        return o;
      });
    }
    function etape() {
      var d = E.defi, e = E.etape = etat.liste[E.q]; vider(fig); message(''); E.suite = 0; etat.astuce = false; etat.avant = E.erreurs + E.aides; pips();
      $('quiz').setAttribute('data-type', d.type);
      if (d.type === 'question') question(e);
      else if (d.type === 'compte') compte(e);
      else if (d.type === 'mesure') mesure(e);
      else if (d.type === 'triangles') triangles(e);
      else if (d.type === 'angles') angles(e);
      else reproduire(e);
    }
    return {
      lancer: function () { etat.faits = null; etat.liste = tirer(E.defi); etape(); },
      redessiner: function () { boite($('quiz'), { x: Z.planche.x, y: Z.haut, l: window.innerWidth - 2 * Z.planche.x, h: window.innerHeight - Z.haut - Z.bas }); if (E.defi.type === 'reproduire' && fig.firstChild && !E.bloque) etape(); },
      indice: function () { if (etat.indice && !E.fini) etat.indice(); }
    };
  })();

  /* ───────────── la carte des défis ───────────── */
  var carteNee = 0, vignettes = {};
  function vignette(d, age) {      // dessinée une seule fois, puis recopiée
    var k = age + '/' + D[age].indexOf(d);
    if (!vignettes[k]) vignettes[k] = dessinerVignette(d, age);
    return vignettes[k].cloneNode(true);
  }
  function dessinerVignette(d, age) {
    var s = svg('svg', { viewBox: '0 0 48 48', 'aria-hidden': 'true' }, null);
    if (/^(puzzle|tangram|pavage)$/.test(d.type)) {
      var f = charger(d.figure, age === '4'), k = 40 / Math.max(f.l, f.h), g = svg('g', { transform: 'translate(24 24) scale(' + k + ')' }, s);
      f.slots.forEach(function (sl) {
        var a = d.type === 'tangram' ? { fill: '#5b3a1e', stroke: '#5b3a1e', 'stroke-width': 0.06 } : { fill: COUL[sl.teinte], stroke: '#4a2c10', 'stroke-width': 0.07, 'stroke-linejoin': 'round' };
        if (sl.rond) { a.cx = sl.c[0]; a.cy = sl.c[1]; a.r = sl.rond; svg('circle', a, g); } else { a.points = sl.pts.map(function (p) { return p.join(','); }).join(' '); svg('polygon', a, g); }
      });
    } else {
      var dessins = { miroir: 'M24 4v40M18 12 6 20v14l12 4zM30 12l12 8v14l-12 4z', compte: 'M24 6 42 20 35 41H13L6 20z', angles: 'M9 8v31h31M9 27h12v12', mesure: 'M8 8h32v32H8zM8 24h32M24 8v32', triangles: 'M24 7 43 40H5zM24 7v33', reproduire: 'M10 38 24 10l14 28',
        tour: 'M7 11h34v26H7zM7 5h34M46 11v26', aire: 'M7 9h34v30H7zM7 19h34M7 29h34M18 9v30M30 9v30', rapporteur: 'M5 36a19 19 0 0 1 38 0zM24 36 36 15', triangle: 'M5 39h38L17 8zM12 39a8 8 0 0 0-3-8', solide: 'M7 17h24v24H7zM7 17l10-9h24L31 17M41 8v24l-10 9', cubes: 'M24 5l11 6v13l-11 6-11-6V11zM13 11l11 6 11-6M24 17v13M13 24L5 29v9l10 6 9-5M35 24l8 5v9l-10 6-9-5', airetriangle: 'M5 40h38L18 8zM18 8v32', airecoude: 'M7 7h15v15h19v19H7zM22 22v19', patron: 'M4 18h40v11H4zM14 7h10v33H14zM34 18v11', volume: 'M5 19h26v22H5zM5 19l12-11h26L31 19M43 8v21L31 41M18 19v22M5 30h26', quadrilatere: 'M10 10l28 4 5 24-37 3zM10 10l33 28', agrandir: 'M5 29h13v11H5zM22 8h21v32H22z', cercle: 'M24 5a19 19 0 1 0 .1 0zM24 24h19', pythagore: 'M9 6v34h33zM9 32h8v8' };
      svg('path', { d: dessins[d.miroir ? 'miroir' : d.id || d.type], fill: d.type === 'compte' ? COUL.jaune : 'none', stroke: '#4a2c10', 'stroke-width': 3.2, 'stroke-linejoin': 'round', 'stroke-linecap': 'round' }, s);
      if (d.type === 'reproduire') [[10, 38], [24, 10], [38, 38], [10, 10], [38, 10], [24, 38]].forEach(function (p) { svg('circle', { cx: p[0], cy: p[1], r: 3.2, fill: '#4a2c10' }, s); });
    }
    return s;
  }
  function carte() {
    toutArreter(); E.defi = null;
    var age = E.age, zone = $('etapes'), par = D.PAR_ETAPE[age], ou = memo[age].etoiles.filter(Boolean).length >= D[age].length ? D[age].length : ouvert(age), ici0 = ou >= D[age].length ? ou : propose(age);
    majSeries();
    document.body.setAttribute('data-serie', age); vider(zone);
    D.ETAPES[age].forEach(function (nom, e) {
      var bloc = div('etape', zone), h = document.createElement('h3'), ol = document.createElement('ol');
      h.textContent = 'Étape ' + (e + 1) + ' · ' + nom; bloc.appendChild(h); bloc.appendChild(ol);
      D[age].slice(e * par, (e + 1) * par).forEach(function (d, k) {
        var n = e * par + k, li = document.createElement('li'), b = document.createElement('button'), et = note3(age, n);
        b.type = 'button'; b.setAttribute('data-n', n);
        b.className = n === ici0 && !et ? 'ici' : et ? 'fait' : '';
        b.disabled = n > ou && !et;
        b.setAttribute('aria-label', 'Défi ' + (n + 1) + (d.titre ? ', ' + d.titre : '') + (et ? ', ' + et + ' étoile' + (et > 1 ? 's' : '') : (b.disabled ? ', pas encore ouvert' : '')));
        b.appendChild(vignette(d, age));
        var num = document.createElement('b'); num.textContent = n + 1; b.appendChild(num);
        var st = document.createElement('span'); st.className = 'et'; st.textContent = '★★★'.slice(0, et) + '☆☆☆'.slice(0, et ? 3 - et : 0); b.appendChild(st);
        b.addEventListener('click', function () { if (performance.now() - carteNee < 450) return; son.clic(); lancer(n); });
        li.appendChild(b); ol.appendChild(li);
      });
    });
    document.body.setAttribute('data-age', age);
    montrer('carte'); carteNee = performance.now();
    E.dit = ou >= D[age].length ? 'Tous les défis sont réussis ! Touche un défi pour le refaire.' : age === '4' ? 'Touche le défi numéro ' + (ici0 + 1) + (calme ? ' !' : ', celui qui bouge !') : 'Touche le défi numéro ' + (ici0 + 1) + ' : ' + D[age][ici0].titre + '.';
    if (age === '4') dire(E.dit);
    var ici = zone.querySelector('.ici') || zone.querySelector('button');
    if (ici) { ici.focus({ preventScroll: true }); if (ici.scrollIntoView) ici.scrollIntoView({ block: 'center' }); }
  }

  /* ───────────── l'accueil : sept pièces qui se rangent en figures ───────────── */
  var heros = (function () {
    var noms = ['carre', 'maison', 'voilier', 'poisson', 'renard', 'fusee', 'baleine'], k = 0, pieces = null, t = null, u = 40;
    function va() {
      var f = charger(noms[k % noms.length], false), pris = [];
      pieces.forEach(function (p) {
        var s = f.slots.filter(function (x) { return x.cle === p.cle && pris.indexOf(x) < 0; })[0]; pris.push(s);
        var o = G.retrouver(p.pts, s.pts, 1);
        p.x = s.c[0]; p.y = s.c[1]; p.tours = versTours(p, o.tours); p.envers = o.envers;
        poserEl(p, { x: 0, y: 0 }, u);
      });
      k++;
    }
    return {
      marche: function (oui) {
        clearInterval(t); t = null;
        if (!oui) return;
        var h = $('heros');
        if (!pieces) {
          pieces = charger('carre', false).slots.map(nouvellePiece);
          pieces.forEach(function (p) { p.el = div('piece glisse lent', h); habiller(p, u, true); });
          va();
        }
        if (!calme) t = setInterval(va, 2600);
      }
    };
  })();
  function vignettesAges() {
    document.querySelectorAll('[data-vignette]').forEach(function (v) {
      var a = v.getAttribute('data-vignette'), f = charger(a === '4' ? 'bonhomme' : 'renard', a === '4'), s = svg('svg', { viewBox: '-3.4 -3.5 6.8 7', 'aria-hidden': 'true' }, v);
      f.slots.forEach(function (sl) {
        var at = { fill: 'url(#bois-' + sl.teinte + ')', stroke: melange(COUL[sl.teinte], '#4a2200', 0.42), 'stroke-width': 0.07, 'stroke-linejoin': 'round' };
        if (sl.rond) { at.cx = sl.c[0]; at.cy = sl.c[1]; at.r = sl.rond; svg('circle', at, s); } else { at.points = sl.pts.map(function (p) { return p.join(','); }).join(' '); svg('polygon', at, s); }
      });
    });
  }

  /* ───────────── les boutons ───────────── */
  document.querySelectorAll('.age').forEach(function (b) { b.addEventListener('click', function () { E.age = choisirPorte(b.getAttribute('data-age')); memo.age = E.age; garder(); son.clic(); carte(); }); });
  [['plusFacile', -1], ['plusDifficile', 1]].forEach(function (x) { $(x[0]).addEventListener('click', function () { var s = SERIES[SERIES.indexOf(+E.age) + x[1]]; if (!s || performance.now() - carteNee < 450) return; son.clic(); E.age = String(s); carte(); }); });
  $('changer').addEventListener('click', function () { son.clic(); toutArreter(); document.body.removeAttribute('data-age'); montrer('accueil'); });
  $('plan').addEventListener('click', function () { son.clic(); carte(); });
  $('finCarte').addEventListener('click', function () { son.clic(); carte(); });
  $('son').addEventListener('click', function () { memo.son = !memo.son; garder(); majSon(); majVoix(); if (!memo.son) taire(); else son.clic(); });
  $('redire').addEventListener('click', function () { 
    if (E.dit) { dire(E.dit); return; }
    if (!E.defi) return;
    // pendant un défi : la consigne, puis l'explication ou la question du moment
    var aide = $('consigne').classList.contains('alerte') ? ' ' + $('texte').textContent : '';
    dire(E.age === '4' ? E.defi.dire + aide : E.defi.titre + '. ' + E.defi.texte + aide + (E.defi.quiz ? ' ' + $('question').textContent + ' ' + $('message').textContent : ''));
  });
  $('indice').addEventListener('click', function () { if (!E.defi || E.fini) return; if (E.defi.quiz) quiz.indice(); else { E.suite = 0; aider(null, true); } });
  $('retourner').addEventListener('click', retourner);
  $('recommencer').addEventListener('click', function () { if (E.defi) { son.clic(); lancer(E.n); } });
  $('refaire').addEventListener('click', function () { if (performance.now() - bravoNe < 450) return; son.clic(); lancer(E.n); });
  $('suivant').addEventListener('click', function () {
    if (performance.now() - bravoNe < 450) return;       // un double toucher sur une pièce ne doit pas passer le carton
    son.clic();
    if (E.n >= D[E.age].length - 1) {
      toutArreter(); montrer('fin');
      var finTexte = E.age === '4' ? 'Tu connais le rond, le carré, le triangle et le rectangle, et tu sais construire avec !' : E.age === '9' ? 'Angles, aires, volumes, patrons et cercles : te voilà maître artisan de la géométrie.' : 'Tangrams, pavages, angles droits, aires et périmètres : les formes n’ont plus de secret pour toi.';
      var gagnees = memo[E.age].etoiles.reduce(function (x, y) { return x + (y || 0); }, 0);
      ecrire($('finTexte'), finTexte + ' Tu as gagné ' + gagnees + ' étoiles sur ' + 3 * D[E.age].length + '.');
      son.fanfare(); fete(window.innerWidth / 2, window.innerHeight / 2);
      E.dit = 'Bravo ! Tu as fini tous les défis de l’atelier ! ' + $('finTexte').textContent + (E.age === '4' ? ' Touche le grand bouton pour rejouer.' : '');
      if (E.age === '4') dire(E.dit);
    } else lancer(E.n + 1);
  });
  var attente = null, bravoNe = 0;
  window.addEventListener('resize', function () { clearTimeout(attente); attente = setTimeout(disposer, 120); });
  window.addEventListener('pagehide', taire);
  // sur tablette, un doigt posé sur une pièce ne doit jamais faire défiler ni zoomer la page
  $('pieces').addEventListener('touchstart', function (e) { if (e.cancelable) e.preventDefault(); }, { passive: false });
  document.addEventListener('contextmenu', function (e) { if (e.target.closest && e.target.closest('#pieces')) e.preventDefault(); });

  // l'accueil ne s'anime pas pour rien quand l'onglet est caché
  document.addEventListener('visibilitychange', function () { heros.marche(!document.hidden && document.body.getAttribute('data-ecran') === 'accueil'); if (document.hidden) taire(); });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ac && ac.state === 'running') ac.suspend(); } else if (ac && ac.state === 'suspended') ac.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
  if (window.speechSynthesis) { chercherVoix(); try { speechSynthesis.addEventListener('voiceschanged', chercherVoix); } catch (e) {} setTimeout(chercherVoix, 1200); } else majVoix();
  // la typographie des textes écrits dans la page
  (function typoPage(n) { for (var c = n.firstChild; c; c = c.nextSibling) { if (c.nodeType === 3) { var t = typo(c.nodeValue); if (t !== c.nodeValue) c.nodeValue = t; } else if (c.nodeType === 1 && !/^(script|style|svg)$/i.test(c.tagName)) typoPage(c); } })(document.body);
  majSon(); vignettesAges(); montrer('accueil');
})();
