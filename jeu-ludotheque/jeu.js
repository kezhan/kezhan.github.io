// La ludothèque : l'accueil, l'étagère des boîtes, la préparation d'une partie (à deux ou contre l'ordinateur, coup de
// pouce), la démonstration de la règle, puis la partie elle-même : le tour de chacun bien visible, les coups possibles
// éclairés, l'explication quand un coup n'est pas permis, « montre-moi un bon coup », la voix, les sons, la fin de partie.
// Les règles viennent de regles.js, les adversaires de ia.js, les fiches et les démonstrations de demos.js, les
// plateaux de vues.js, les dessins de dessins.js. Les victoires sont gardées dans localStorage.
(function () {
  'use strict';
  var R = window.Regles, IA = window.IA, D = window.Demos, V = window.Vues, P = window.Dessins, PB = window.Problemes;
  function $(id) { return document.getElementById(id); }
  var CLE = 'ludotheque', N = ['Soleil', 'Lune'];
  // la sauvegarde est relue champ par champ : un fichier abîmé ou d'une autre version ne casse rien, on garde ce qui est lisible
  function relire(lu) {
    var m = { son: true, battu: { 4: {}, 7: {}, 9: {} }, pb: {}, vu: {}, mode: {}, niveau: { 4: 1, 7: 2, 9: 1 }, parties: 0 };
    if (!lu || typeof lu !== 'object' || Array.isArray(lu)) return m;
    m.son = lu.son !== false && lu.son !== 0;
    [4, 7, 9].forEach(function (a) {
      R.LISTE.forEach(function (id) {
        var b = lu.battu && lu.battu[a] && lu.battu[a][id];
        if (Array.isArray(b)) m.battu[a][id] = [b[0] ? 1 : 0, b[1] ? 1 : 0, b[2] ? 1 : 0];
      });
      var n = lu.niveau && lu.niveau[a]; if (n === 1 || n === 2 || n === 3) m.niveau[a] = n;
      var mo = lu.mode && lu.mode[a]; if (mo === 'deux' || mo === 'ordi') m.mode[a] = mo;
    });
    R.LISTE.forEach(function (id) { if (lu.vu && typeof lu.vu === 'object' && lu.vu[id]) m.vu[id] = 1; });
    Object.keys(PB.LISTE).forEach(function (id) { var l = lu.pb && lu.pb[id]; if (Array.isArray(l)) m.pb[id] = PB.LISTE[id].map(function (_, k) { return l[k] ? 1 : 0; }); });
    if (typeof lu.parties === 'number' && lu.parties > 0 && isFinite(lu.parties)) m.parties = Math.floor(lu.parties);
    return m;
  }
  var memo = relire(null);
  try { memo = relire(JSON.parse(localStorage.getItem(CLE) || 'null')); } catch (e) { /* pas de mémoire, ou illisible : on joue quand même */ }
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* rien */ } }
  var calme = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  var age = null, C = null, J = null, minuteries = [];

  // ---------- la série suit l'enfant ----------
  // La porte ouvre l'étagère 4 ou 7 ; la 9, plus difficile, s'ouvre quand le niveau est là, ou après dix-huit étoiles sur l'étagère 7.
  // Sur l'étagère 9, les trois adversaires sont Filou, Hibou et Reine : chacun est un cran plus fort.
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function resolus(id) { return (memo.pb[id] || []).reduce(function (t, x) { return t + x; }, 0); }
  function gagnees(a) { return R.LISTE.reduce(function (t, id) { return t + (memo.battu[a][id] || []).reduce(function (u, x) { return u + x; }, 0) + (a === '9' ? resolus(id) : 0); }, 0); }
  function serieDe(p) { return p === '7' && joueur() && (cran() >= 8.8 || gagnees('7') >= 18 || cran() >= 8.2 && gagnees('9')) ? '9' : p; }
  function force(n) { return n + (age === '9' ? 1 : 0); }
  function adv(n) { return P.ADVERSAIRES[force(n) - 1]; }
  function tete(n) { return P.adversaire(force(n)); }
  function avis(juste) { try { if (joueur()) JR.resultat(juste); } catch (e) { /* sans joueur */ } }   // toujours avant d'écrire la sauvegarde
  // (moins de mouvement ne veut pas dire moins de temps pour lire : les délais restent les mêmes)
  function plusTard(f, ms) { var t = setTimeout(f, ms); minuteries.push(t); return t; }
  function oublier() { minuteries.forEach(clearTimeout); minuteries = []; }

  // ---------- sons ----------
  var ctx = null;
  function audio() {
    if (!memo.son || document.hidden) return null;
    if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; try { ctx = new A(); } catch (e) { return null; } }
    if (ctx.state === 'suspended') { try { var p = ctx.resume(); if (p && p.catch) p.catch(function () { /* pas encore de geste */ }); } catch (e) { /* rien */ } }
    return ctx;
  }
  var finSon = 0;   // l'heure où le dernier bruitage se taira : la voix attend ce moment pour parler
  function note(f, quand, duree, type, vol, f2) {
    var c = audio(); if (!c) return;
    finSon = Math.max(finSon, Date.now() + ((quand || 0) + duree) * 1000);
    try {
      var o = c.createOscillator(), g = c.createGain(), t = c.currentTime + (quand || 0);
      o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (f2) o.frequency.exponentialRampToValueAtTime(f2, t + duree);
      g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || 0.16, t + 0.015); g.gain.exponentialRampToValueAtTime(0.0001, t + duree);
      o.connect(g); g.connect(c.destination); o.start(t); o.stop(t + duree + 0.03);
    } catch (e) { /* pas de son */ }
  }
  var son = {
    pose: function () { note(260, 0, 0.09, 'triangle', 0.2, 170); },
    prise: function () { note(200, 0, 0.1, 'square', 0.1, 120); note(150, 0.07, 0.14, 'triangle', 0.2, 90); },
    bon: function () { [523, 659, 784].forEach(function (f, i) { note(f, i * 0.09, 0.2, 'triangle', 0.17); }); },
    doute: function () { note(330, 0, 0.16, 'sine', 0.13, 270); note(262, 0.14, 0.22, 'sine', 0.12); },
    de: function () { [0, 0.07, 0.15, 0.25].forEach(function (t, i) { note(300 + i * 70, t, 0.05, 'square', 0.07); }); },
    retourne: function () { note(620, 0, 0.07, 'sine', 0.12, 820); },
    fete: function () { [523, 659, 784, 1047, 784, 1047, 1319].forEach(function (f, i) { note(f, i * 0.11, 0.26, 'triangle', 0.16); }); },
    touche: function () { note(520, 0, 0.05, 'sine', 0.08); }
  };

  // ---------- voix ----------
  // La voix lit les consignes aux 4 ans, et les règles à tous. S'il n'y a aucune voix française sur l'appareil, on se
  // tait : une voix étrangère qui lit du français ne s'y comprend pas. (Liste vide = pas encore connue : on essaie.)
  var parole = !!(window.speechSynthesis && window.SpeechSynthesisUtterance), voix = null, voixFr = true;
  function choisirVoix() {
    try {
      var toutes = speechSynthesis.getVoices() || [], v = toutes.filter(function (x) { return /^fr/i.test(x.lang); });
      voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
      voixFr = !toutes.length || !!voix;
    } catch (e) { voix = null; }
    majRedire();
  }
  var tVoix = 0, ditEcran = '';   // ditEcran : ce que « écouter encore » redit hors d'une partie
  function taire() { clearTimeout(tVoix); try { if (parole) speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  function voixPrete() { return memo.son && parole && voixFr; }
  function dire(t) {
    taire();
    if (!voixPrete() || !t) return;
    tVoix = setTimeout(function attend() {
      var reste = finSon - Date.now();
      if (reste > 0) tVoix = setTimeout(attend, reste + 60); else if (!document.hidden) prononcer(t);
    }, 20);
  }
  function prononcer(t) {
    try { var u = new SpeechSynthesisUtterance(t.replace(/[«»★]/g, '').replace(/\u00a0/g, ' ')); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* pas de voix */ }
  }
  function majRedire() {
    var e = document.body.dataset.ecran;
    $('redire').hidden = !(e === 'jeu' || (age === '4' && (e === 'etagere' || e === 'prepa'))) || !voixPrete();
    $('reecouter').hidden = age !== '4' || !voixPrete();
  }
  window.addEventListener('pagehide', taire);
  document.addEventListener('visibilitychange', function () {      // onglet caché : la voix et le son se ferment ; au retour, le son se rouvre
    if (document.hidden) { taire(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });
  if (parole) { choisirVoix(); try { if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); } catch (e) { /* rien */ } }

  // ---------- écrans ----------
  var plateau = $('plateau'), tEcran = 0;
  // juste après un changement d'écran, un second toucher (double toucher) ne doit rien déclencher sur le nouvel écran
  function tropTot() { return Date.now() - tEcran < 320; }
  function montrer(ecran) {
    document.body.dataset.ecran = ecran; tEcran = Date.now();
    ['accueil', 'etagere', 'prepa', 'jeu'].forEach(function (id) { $(id).hidden = id !== ecran; });
    $('maison').hidden = ecran !== 'jeu' && ecran !== 'prepa';
    $('num').hidden = ecran !== 'jeu';
    $('voile').hidden = true;
    majRedire();
    if (ecran !== 'jeu') { oublier(); taire(); J = null; $('fete').innerHTML = ''; delete document.body.dataset.tour; delete document.body.dataset.jeu; }
  }
  function etoiles(id) { var b = memo.battu[age][id] || [0, 0, 0]; return b[0] + b[1] + b[2]; }
  function dessinerEtagere() {
    $('plusFacile').hidden = age === '4'; $('plusDifficile').hidden = age === '9' || age === '7' && !(gagnees('7') >= 18 || gagnees('9') || cran() >= 8.8);
    var jeux = R.LISTE.filter(function (id) { return D.AGES[id].indexOf(age) >= 0; }), total = 0;
    $('boites').innerHTML = jeux.map(function (id) {
      var n = etoiles(id), et = ''; total += n;
      for (var k = 0; k < 3; k++) et += '<i class="' + (k < n ? 'gagnee' : '') + '">' + P.ETOILE + '</i>';
      return '<li><button type="button" class="boite" data-jeu="' + id + '" style="--fond:' + P.BOITES[id].fond + '" aria-label="' + D.NOMS[id] + '. ' + D.PHRASES[id] + '. ' +
        (n ? n + ' adversaire' + (n > 1 ? 's' : '') + ' sur 3 déjà battu' + (n > 1 ? 's' : '') : 'Aucun adversaire battu pour l’instant') + '.">' +
        P.boite(id) + '<b>' + D.NOMS[id] + '</b><small>' + D.PHRASES[id] + '</small><span class="etoiles" aria-hidden="true">' + et + '</span>' +
        (age === '9' && PB.LISTE[id] ? '<em>Problèmes : ' + resolus(id) + ' sur ' + PB.LISTE[id].length + '</em>' : '') + '</button></li>';
    }).join('');
    $('boites').dataset.n = jeux.length;
    $('bilan').textContent = total ? insecable(total + ' étoile' + (total > 1 ? 's' : '') + ' sur ' + jeux.length * 3 + ' : une par adversaire battu.') : 'Une étoile par adversaire battu : trois par boîte.';
  }

  // Le bouton « retour » du navigateur (ou le geste de la tablette) remonte d'un écran : partie → préparation → étagère →
  // entrée → page d'avant. Chaque écran est une entrée de l'historique ; recharger la page rouvre le même
  // (une partie en cours n'est pas gardée : on revient à sa préparation).
  var histo = !!(window.history && history.pushState && history.replaceState);
  function etatHisto() { try { return histo ? history.state : null; } catch (e) { return null; } }
  function noter(e) { if (!histo) return; try { history.pushState(e, ''); } catch (x) { histo = false; } }
  function reculer(depuis, pas, sinon) {
    var e = etatHisto();
    if (e && e.ecran === depuis) { try { history.go(-pas); return; } catch (x) { /* on continue sans */ } }
    sinon();
  }
  function afficher(e) {   // montre l'écran d'une entrée de l'historique, sans y toucher
    if (e && (e.age === '4' || e.age === '7' || e.age === '9') && (e.ecran === 'etagere' || e.ecran === 'prepa' || e.ecran === 'jeu')) {
      age = e.age; document.body.dataset.serie = age;
      if (e.ecran !== 'etagere' && R[e.jeu] && D.AGES[e.jeu].indexOf(age) >= 0) { preparer(e.jeu); return; }
      ouvrirEtagere(); return;
    }
    montrer('accueil');
  }
  window.addEventListener('popstate', function (ev) { afficher(ev.state); });
  function allerEtagere() { reculer(document.body.dataset.ecran, document.body.dataset.ecran === 'jeu' ? 2 : 1, ouvrirEtagere); }
  function ouvrirEtagere() {
    dessinerEtagere(); montrer('etagere');
    ditEcran = 'Quelle boîte ouvres-tu ? Touche celle qui te plaît.'; if (age === '4') dire(ditEcran);
  }
  function choisirAge(a) { age = String(a); document.body.dataset.serie = age; ouvrirEtagere(); noter({ ecran: 'etagere', age: age }); }

  // ---------- préparer une partie ----------
  function apprend(id) { return age === '9' && id === 'nim' ? 'Le nombre de cailloux permis change d’une partie à l’autre : le secret change avec lui.' : D.APPREND[id]; }
  function preparer(id) {
    C = { id: id, mode: memo.mode[age] || 'ordi', niveau: memo.niveau[age], pouce: -1 };
    $('ficheBoite').innerHTML = P.boite(id); $('ficheBoite').style.setProperty('--fond', P.BOITES[id].fond);
    $('ficheNom').textContent = D.NOMS[id]; $('ficheApprend').textContent = insecable(apprend(id));
    majPrepa(); montrer('prepa');
    ditEcran = D.NOMS[id] + '. ' + D.PHRASES[id] + '. Touche un animal pour jouer contre lui, ou les deux ronds pour jouer à deux. Puis touche la flèche, tout en bas.';
    if (age === '4') dire(ditEcran);
    try { $('jouer').focus({ preventScroll: true }); } catch (e) { /* rien */ }
  }
  function majPrepa() {
    var battu = memo.battu[age][C.id] || [0, 0, 0], pbs = age === '9' && PB.LISTE[C.id];
    $('versPb').hidden = !pbs; if (pbs) $('versPb').querySelector('small').textContent = resolus(C.id) + ' sur ' + pbs.length;
    $('modes').dataset.n = pbs ? 5 : 4; $('prepa').classList.toggle('sansPouce', C.mode === 'pb');
    Array.prototype.forEach.call($('modes').children, function (b) {
      var n = +b.dataset.niveau || 0, choisi = b.dataset.mode === C.mode && (C.mode !== 'ordi' || n === C.niveau);
      b.setAttribute('aria-pressed', String(choisi));
      if (n) { b.querySelector('b').textContent = adv(n).nom; b.querySelector('small').textContent = adv(n).mot; b.querySelector('.tete').innerHTML = tete(n); b.classList.toggle('vaincu', !!battu[n - 1]); b.setAttribute('aria-label', adv(n).nom + ', ' + adv(n).mot + (battu[n - 1] ? ' (déjà battu)' : '')); }
    });
    Array.prototype.forEach.call($('pouces').children, function (b) {
      b.setAttribute('aria-pressed', String(+b.dataset.pouce === C.pouce));
      if (b.dataset.pouce === '1') b.querySelector('b').textContent = C.mode === 'ordi' ? adv(C.niveau).nom : 'Lune';
      if (b.dataset.pouce === '0') b.querySelector('b').textContent = C.mode === 'ordi' ? 'Moi' : 'Soleil';
    });
    var toi = C.mode === 'ordi' && C.pouce === 0, qui = C.mode === 'ordi' ? adv(C.niveau).nom : N[C.pouce];
    $('pouceTexte').textContent = insecable(C.pouce < 0 ? 'Pour équilibrer la partie entre un petit et un grand.' : (toi ? 'Tu' : qui) + ' ' + D.pouce(C.id, age, toi) + '.');
  }
  $('modes').addEventListener('click', function (ev) {
    var b = ev.target.closest('button'); if (!b || tropTot()) return;
    audio(); son.touche(); C.mode = b.dataset.mode; if (b.dataset.niveau) C.niveau = +b.dataset.niveau; majPrepa();
    if (age === '4') dire(C.mode === 'deux' ? 'À deux, sur le même écran.' : 'Contre ' + adv(C.niveau).nom + ', ' + adv(C.niveau).mot + '.');
  });
  $('pouces').addEventListener('click', function (ev) { var b = ev.target.closest('button'); if (!b || tropTot()) return; audio(); son.touche(); C.pouce = +b.dataset.pouce; majPrepa(); if (age === '4') dire($('pouceTexte').textContent); });

  // ---------- le texte du guide ----------
  function insecable(t) { return (t || '').replace(/ ([!?:;»…])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function parler(titre, texte, classe) {
    $('titre').textContent = insecable(titre); $('texte').textContent = insecable(texte);
    var b = $('bulle'); b.className = ''; if (classe) { void b.offsetWidth; b.className = classe; }
  }
  function nomDe(j) { return J.mode === 'ordi' ? (j === 0 ? 'Toi' : adv(J.niveau).nom) : N[j]; }
  // contre l'ordinateur, l'autre joueur ne s'appelle pas Lune : on lui rend son nom
  function nommer(t) { return J.mode === 'ordi' ? t.replace(/\bLune\b/g, adv(J.niveau).nom) : t; }
  function ordiAuTrait() { return J.mode === 'ordi' && J.s.tour === 1; }
  function fin() { return R[J.id].fin(J.s); }

  // ---------- le plateau ----------
  function coupsPermis() {
    if (J.demo || J.fini || fin() || ordiAuTrait() || (J.id === 'chevaux' && !J.lance)) return [];
    return R[J.id].coups(J.s);
  }
  function commencePar(t, pre) { if (t.length < pre.length) return false; for (var i = 0; i < pre.length; i++) if (t[i] !== pre[i]) return false; return true; }
  function contexte() {
    var G = R[J.id], cs = coupsPermis(), pre = J.pre;
    return { fin: fin(), pre: pre, age: age, lance: J.lance, montreRate: !!J.montreRate, coups: cs,
      restants: cs.filter(function (c) { return commencePar(G.touches(J.s, c), pre); }),
      voit: function (j) { return !!J.demo || !!fin() || (J.mode === 'ordi' ? j === 0 : j === J.s.tour); } };
  }
  function rendre() {
    var G = R[J.id], Vu = V[J.id], x = contexte(), actifs = {}, garde = document.activeElement && plateau.contains(document.activeElement) ? document.activeElement.dataset.c : null;
    var ra = typeof Vu.ra === 'function' ? Vu.ra(J.s) : Vu.ra;
    plateau.classList.toggle('plein', !ra);
    if (ra) { plateau.style.setProperty('--ra-p', ra[0]); plateau.style.setProperty('--ra-q', ra[1]); }
    plateau.innerHTML = Vu.dessiner(J.s, x);
    x.restants.forEach(function (c) { var t = G.touches(J.s, c); if (t.length > x.pre.length) actifs[t[x.pre.length]] = 1; });
    if (J.id === 'chevaux' && !J.lance && !J.demo && !J.fini && !fin() && !ordiAuTrait() && !J.bloque) actifs.de = 1;
    Array.prototype.forEach.call(plateau.querySelectorAll('[data-c]'), function (el) {
      var k = el.dataset.c, ok = !!actifs[k] && !J.bloque, sel = x.pre.indexOf(k) >= 0, ind = J.indice ? J.indice.indexOf(k) : -1;
      if (ok) el.classList.add('possible');
      if (sel) el.classList.add('sel');
      if (ind >= 0) { el.classList.add('indice'); if (ind > x.pre.length || (J.demo && ind > 0)) el.classList.add('suite'); }
      if (!ok && !sel) { el.setAttribute('aria-disabled', 'true'); el.tabIndex = -1; }
    });
    plateau.classList.toggle('attend', !Object.keys(actifs).length);
    if (Vu.apres) Vu.apres(plateau, J.s);
    if (garde) { var el = plateau.querySelector('[data-c="' + garde + '"]'); if (el) try { el.focus({ preventScroll: true }); } catch (e) { /* rien */ } }
    document.body.dataset.tour = fin() ? '' : J.s.tour;
    return x;
  }
  function majJoueurs() {
    var f = fin(), h = '';
    for (var j = 0; j < 2; j++) {
      var sc = V[J.id].score(J.s, j), ordi = J.mode === 'ordi' && j === 1;
      h += '<div class="joueur j' + j + (!f && J.s.tour === j ? ' actif' : '') + (f && f.gagnant === j ? ' gagnant' : '') + '">' + (ordi ? tete(J.niveau) : P.embleme(j)) +
        '<b>' + nomDe(j) + (J.pouce === j ? '<i title="coup de pouce" aria-label=" (coup de pouce)">+</i>' : '') + '</b>' + (sc ? '<small>' + sc + '</small>' : '') + '</div>';
    }
    $('joueurs').innerHTML = h;
  }
  // la consigne : à qui de jouer, et quoi faire. À 4 ans la voix la lit, sans répéter deux fois de suite la même phrase.
  function majConsigne(parle) {
    var x = contexte(), titre, texte = '';
    if (ordiAuTrait()) {
      titre = adv(J.niveau).nom + ' réfléchit…';
      if (J.id === 'chevaux' && J.lance) texte = adv(J.niveau).nom + ' a fait ' + J.s.de + '.';
      $('mascotte').innerHTML = tete(J.niveau); J.ditTour = 1;
    } else {
      titre = J.pb >= 0 ? 'Problème ' + (J.pb + 1) : J.mode === 'ordi' ? 'À toi !' : 'À toi, ' + N[J.s.tour] + ' !';
      texte = J.pb >= 0 && !J.pre.length ? consignePb() : nommer(V[J.id].dit(J.s, x));
      $('mascotte').innerHTML = P.embleme(J.s.tour);
    }
    parler(titre, texte);
    if (parle && age === '4' && !ordiAuTrait()) {
      var cle = J.s.tour + texte;
      if (J.dit !== cle) { J.dit = cle; dire((J.mode === 'deux' ? titre + ' ' : '') + texte); } else if (J.ditTour !== J.s.tour) dire(titre);
      J.ditTour = J.s.tour;
    }
  }
  function majNum() {
    $('num').textContent = J.demo ? 'La règle · ' + Math.min(J.demo.i + 1, J.demo.d.pas.length) + '/' + J.demo.d.pas.length : D.NOMS[J.id];
  }
  function boutons() {
    var demo = !!J.demo;
    $('indice').hidden = demo; $('regle').hidden = demo; $('recommencer').hidden = demo;
    $('revoir').hidden = !demo; $('compris').hidden = !demo;
    if (demo) $('compris').querySelector('.mot').textContent = J.demo.retour ? 'Reprendre' : 'Jouer';
  }

  // ---------- une partie ----------
  function commencer(premier) {
    oublier(); taire(); $('fete').innerHTML = '';
    if (C.mode === 'pb') { commencerPb(); return; }
    var G = R[C.id];
    C.pb = undefined;
    J = { id: C.id, mode: C.mode, niveau: C.niveau, pouce: C.pouce, pre: [], indice: null, bloque: false, fini: false, demo: null, lance: C.id !== 'chevaux', premier: premier || 0, coups: 0, aides: 0 };
    J.s = G.nouveau({ age: age, premier: J.premier, avantage: J.pouce });
    memo.mode[age] = J.mode; if (J.mode === 'ordi') memo.niveau[age] = J.niveau; garder();
    montrer('jeu'); document.body.dataset.jeu = J.id; plateau.dataset.jeu = J.id;
    boutons(); majNum(); rendre(); majJoueurs();
    tour(true);
  }
  // un problème : une position toute prête, Soleil joue contre Reine. J.reste : les coups qu'il a encore pour gagner
  function poserPb() { J.s = PB.etat(J.id, J.pb); J.reste = PB.LISTE[J.id][J.pb].n; J.perdu = false; }
  function premierPb(id) { var l = memo.pb[id] || [], k; for (k = 0; k < PB.LISTE[id].length; k++) if (!l[k]) return k; return 0; }
  function commencerPb() {
    if (C.pb === undefined) C.pb = premierPb(C.id);
    J = { id: C.id, mode: 'ordi', niveau: 3, pouce: -1, pre: [], indice: null, bloque: false, fini: false, demo: null, lance: true, premier: 0, coups: 0, aides: 0, essais: 0, pb: C.pb };
    poserPb(); montrer('jeu'); document.body.dataset.jeu = J.id; plateau.dataset.jeu = J.id;
    boutons(); majNum(); tour(true);
  }
  function consignePb() {
    if (J.id === 'nim') return 'Combien en prendre pour être sûr de gagner ? De 1 à ' + J.s.max + ' cailloux, et le dernier gagne.';
    return (J.reste === PB.LISTE[J.id][J.pb].n ? 'Gagne en ' : 'Encore ') + J.reste + ' coup' + (J.reste > 1 ? 's, quoi que réponde Reine.' : ' !') + (J.id === 'awale' ? ' Il te faut 25 graines.' : '');
  }
  // le plan ne marche plus : Reine a montré pourquoi, on repose la position
  function raterPb() {
    J.bloque = true; J.essais++; rendre(); majJoueurs(); son.doute();
    var f = fin(), n = PB.LISTE[J.id][J.pb].n, texte = f && f.gagnant === 1 ? 'Reine a gagné la première.' : J.id === 'nim' ? 'Reine te laisse ' + J.s.n + ' cailloux : c’est elle qui est sûre de gagner.' : J.reste > 0 ? 'Avec cette réponse, tu ne peux plus gagner en ' + n + ' coup' + (n > 1 ? 's' : '') + '.' : 'Ce n’est pas encore gagné.';
    parler('Regarde bien', texte + ' Cherche un autre plan : on remet les pions.'.replace('pions', J.id === 'nim' ? 'cailloux' : J.id === 'awale' ? 'graines' : 'pions'), 'alerte');
    plusTard(function () { J.bloque = false; poserPb(); tour(); }, 4200);
  }
  // au joueur suivant : l'ordinateur joue après un petit temps, un joueur qui ne peut que passer passe tout seul
  function tour(debut) {
    J.lance = J.id !== 'chevaux'; J.pre = []; J.indice = null;
    rendre(); majJoueurs(); majConsigne(true);
    var cs = R[J.id].coups(J.s);
    if (ordiAuTrait()) {
      if (J.id === 'chevaux') plusTard(function () { J.lance = true; son.de(); rendre(); majConsigne(); plusTard(coupOrdi, 1100); }, debut ? 1300 : 800);
      else plusTard(coupOrdi, debut ? 1500 : J.id === 'memoire' ? 1000 : 750);
    } else if (J.id !== 'chevaux' && cs.length === 1 && cs[0].passe) passer(cs[0]);
  }
  function passer(c) { J.bloque = true; rendre(); son.doute(); plusTard(function () { J.bloque = false; jouerCoup(c); }, age === '4' && voixPrete() ? 4600 : 2600); }
  function coupOrdi() {
    if (!J || J.fini || !ordiAuTrait()) return;
    var c = J.pb >= 0 ? PB.reponse(J.id, J.s, J.reste) : IA.choisir(J.id, J.s, force(J.niveau));
    if (c) jouerCoup(c);
  }
  function lancerDe() {
    J.lance = true; son.de(); rendre();
    var de = plateau.querySelector('.lede'); if (de) de.classList.add('roule');
    majConsigne(true);
    var cs = R.chevaux.coups(J.s);
    if (cs.length === 1 && cs[0].passe) passer(cs[0]);
  }
  function bruit(avant, apres) {
    var d = apres.der, id = J.id;
    if (id === 'memoire') { if (apres.rate) son.doute(); else if (apres.sc[0] + apres.sc[1] > avant.sc[0] + avant.sc[1]) son.bon(); else son.retourne(); return; }
    if ((id === 'dames' && d.pris.length) || (id === 'moulin' && d.x >= 0) || (id === 'chevaux' && d.pris !== undefined) || (id === 'awale' && d.pris.length)) { son.prise(); return; }
    if (id === 'moulin' && d.moulin) { son.bon(); return; }
    if (d && d.passe) return;
    son.pose();
  }
  function jouerCoup(c) {
    var avant = J.s;
    taire();
    J.pre = []; J.indice = null; J.s = R[J.id].jouer(J.s, c); J.coups++;
    bruit(avant, J.s);
    var f = fin();
    if (J.pb >= 0) {
      if (avant.tour === 0) { J.reste--; J.perdu = !PB.gagne(J.id, J.s, J.reste); }
      if (f && f.gagnant === 0) { J.fini = true; rendre(); majJoueurs(); parler('Résolu !', detail(f)); plusTard(finirPb, 1400); return; }
      if (f || J.perdu && J.s.tour === 0) { raterPb(); return; }
    }
    if (J.id === 'memoire' && J.s.rate) {   // deux cartes différentes : on les laisse voir un moment, puis on les repose
      J.montreRate = true; J.bloque = true; rendre(); majJoueurs();
      parler($('titre').textContent, 'Pas pareilles… Regarde bien où elles sont !');
      if (age === '4') dire('Pas pareilles… Regarde bien où elles sont !');
      plusTard(function () { J.montreRate = false; J.bloque = false; tour(); }, age === '4' ? (voixPrete() ? 3300 : 2200) : 1600);
      return;
    }
    if (f) { J.fini = true; rendre(); majJoueurs(); parler('Partie finie', detail(f)); plusTard(finir, J.id === 'memoire' ? 900 : 1400); return; }
    tour();
  }
  function refuser(k, el) {
    var texte = nommer(V[J.id].pourquoi(J.s, k, contexte()));
    if (el) { el.classList.remove('non'); void el.offsetWidth; el.classList.add('non'); }
    if (!texte) return;
    son.doute(); parler($('titre').textContent, texte, 'alerte'); if (age === '4') dire(texte);
  }
  function toucher(k, el) {
    if (!J || J.demo || J.fini || tropTot()) return;
    audio();
    if (J.bloque || ordiAuTrait()) return;
    if (J.id === 'chevaux' && k === 'de') { if (!J.lance) lancerDe(); return; }
    // deux chevaux à l'écurie : toucher l'un ou l'autre, c'est le même coup
    if (J.id === 'chevaux' && k === 'h' + J.s.tour + '1' && J.s.ch[J.s.tour][0] < 0 && J.s.ch[J.s.tour][1] < 0) k = 'h' + J.s.tour + '0';
    var G = R[J.id], cs = coupsPermis(), T = cs.map(function (c) { return G.touches(J.s, c); });
    function suivent(pre) { var l = []; T.forEach(function (t, i) { if (commencePar(t, pre)) l.push(i); }); return l; }
    var essai = J.pre.concat(k), ok = suivent(essai);
    if (!ok.length && J.pre.length) { essai = [k]; ok = suivent(essai); }   // on change d'avis : un autre pion, un autre domino
    if (!ok.length) { refuser(k, el); return; }
    var complets = ok.filter(function (i) { return T[i].length === essai.length; });
    if (complets.length) { jouerCoup(cs[complets[0]]); return; }
    J.pre = essai; son.touche(); rendre(); majConsigne(true);
  }
  plateau.addEventListener('click', function (ev) { var el = ev.target.closest('[data-c]'); if (el) toucher(el.dataset.c, el); });
  // au clavier : les flèches vont au bouton le plus proche dans la direction voulue (Entrée ou Espace pour jouer)
  plateau.addEventListener('keydown', function (ev) {
    var d = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] }[ev.key], ici = document.activeElement;
    if (!d || !ici || !plateau.contains(ici)) return;
    var r = ici.getBoundingClientRect(), cx = r.left + r.width / 2, cy = r.top + r.height / 2, mieux = null, score = Infinity;
    Array.prototype.forEach.call(plateau.querySelectorAll('button[data-c]'), function (el) {
      if (el === ici) return;
      var q = el.getBoundingClientRect(), dx = q.left + q.width / 2 - cx, dy = q.top + q.height / 2 - cy, avant = dx * d[0] + dy * d[1], cote = Math.abs(dx * d[1]) + Math.abs(dy * d[0]);
      if (avant < 4 || cote > avant * 1.5) return;
      var v = avant + cote * 2; if (v < score) { score = v; mieux = el; }
    });
    if (mieux) { ev.preventDefault(); try { mieux.focus({ preventScroll: true }); } catch (e) { /* rien */ } }
  });
  window.addEventListener('resize', function () { if (J && V[J.id].apres) V[J.id].apres(plateau, J.s); });

  // ---------- « montre-moi un bon coup » ----------
  function montrerIndice() {
    if (!J || J.demo || J.fini || J.bloque || tropTot()) return;
    audio();
    if (ordiAuTrait()) return;
    if (J.id === 'chevaux' && !J.lance) { parler($('titre').textContent, 'Lance d’abord le dé : touche-le !', 'alerte'); if (age === '4') dire('Lance d’abord le dé.'); return; }
    var c = J.pb >= 0 ? PB.bons(J.id, J.s, J.reste)[0] : IA.conseil(J.id, J.s, 0, age === '9' ? 4 : 3); if (!c) return;
    var m = (J.s.max || 3) + 1;
    if (J.id === 'nim' && J.s.n % m === 0) c = { k: 1 };   // position perdante : n'en prendre qu'un, comme le dit la phrase
    J.pre = []; J.indice = R[J.id].touches(J.s, c); J.aides++;
    rendre(); son.touche();
    var texte = 'Regarde ce qui brille : c’est un bon coup.';
    if (J.id === 'nim') texte = (J.s.n - c.k) % m === 0 ? 'Prends-en ' + c.k + ' : il en restera ' + (J.s.n - c.k) + ', et ' + (J.s.n - c.k ? 'c’est un multiple de ' + m + ' !' : 'tu auras gagné !') : 'Ici, pas de coup magique : prends-en un seul, et guette une erreur.';
    else if (J.id === 'memoire') texte = J.s.o >= 0 && J.s.c[c.a] === J.s.c[J.s.o] ? 'On a déjà vu la même image : elle est ici !' : J.s.vu[c.a] ? (J.s.o < 0 ? 'On a déjà vu ces deux images pareilles : commence par celle-ci.' : 'Essaie celle-ci.') : 'Essaie celle-ci : on ne l’a pas encore vue.';
    else if (c.pioche) texte = 'Rien à poser : il faut piocher.';
    else if (J.indice.length > 1) texte = 'Regarde ce qui brille : touche d’abord ce qui brille le plus fort.';
    parler($('titre').textContent, texte, 'bien'); if (age === '4') dire(texte);
  }
  $('indice').addEventListener('click', montrerIndice);

  // ---------- la démonstration de la règle ----------
  function lecture(t) { return 1500 + t.length * 62; }
  function lancerDemo(retour) {
    oublier(); taire(); $('fete').innerHTML = '';
    var id = retour ? retour.id : C.id;
    J = { id: id, mode: 'demo', niveau: 1, pouce: -1, pre: [], indice: null, bloque: true, fini: false, lance: true, montreRate: true, demo: { d: D.demo(id, age), i: -1, retour: retour || null } };
    J.s = J.demo.d.s;
    montrer('jeu'); document.body.dataset.jeu = id; plateau.dataset.jeu = id;
    boutons(); $('joueurs').innerHTML = ''; $('mascotte').innerHTML = P.boite(id);
    memo.vu[id] = 1; garder();
    pasDemo();
  }
  function pasDemo() {
    var dm = J.demo, G = R[J.id]; dm.i++; majNum();
    if (dm.i >= dm.d.pas.length) {
      J.indice = null; rendre();
      parler(dm.retour ? 'On reprend ?' : 'À toi de jouer !', dm.retour ? 'La partie t’attend.' : 'Tu peux revoir la règle quand tu veux.', 'bien');
      if (age === '4') dire(dm.retour ? 'On reprend ? Touche le bouton jaune.' : 'À toi de jouer ! Touche le bouton jaune.');
      try { $('compris').focus({ preventScroll: true }); } catch (e) { /* rien */ }
      return;
    }
    var p = dm.d.pas[dm.i];
    if (p.s) J.s = p.s;
    parler(D.NOMS[J.id], p.t); dire(p.t);
    if (!p.c) { J.indice = null; rendre(); plusTard(pasDemo, lecture(p.t)); return; }
    J.indice = G.touches(J.s, p.c); rendre();
    plusTard(function () {
      var avant = J.s; J.indice = null; J.s = G.jouer(J.s, p.c, function () { return (p.de || 1) / 6 - 0.01; });
      if (!(voixPrete() && speechSynthesis.speaking)) bruit(avant, J.s);   // la règle est en train d'être dite : pas de bruit par-dessus
      rendre();
      plusTard(pasDemo, lecture(p.t) - 900);
    }, 1700);
  }
  $('revoir').addEventListener('click', function () { if (J && J.demo && !tropTot()) { audio(); lancerDemo(J.demo.retour); } });
  $('compris').addEventListener('click', function () {
    if (!J || !J.demo || tropTot()) return;
    audio(); oublier(); taire();
    var retour = J.demo.retour;
    if (!retour) { noterJeu(); commencer(0); return; }
    J = retour; boutons(); majNum(); document.body.dataset.jeu = J.id; plateau.dataset.jeu = J.id;
    if (J.pb >= 0 && J.perdu) poserPb();
    if (J.fini) { rendre(); majJoueurs(); if (J.pb >= 0) finirPb(); else finir(); } else tour();
  });
  $('regle').addEventListener('click', function () { if (!J || J.demo || tropTot()) return; audio(); var partie = J; partie.bloque = false; partie.montreRate = false; lancerDemo(partie); });
  $('voirRegle').addEventListener('click', function () { if (tropTot()) return; audio(); noterJeu(); lancerDemo(null); });
  // la première fois qu'on ouvre une boîte, la règle est montrée avant de jouer
  $('jouer').addEventListener('click', function () { if (tropTot()) return; audio(); son.touche(); noterJeu(); if (memo.vu[C.id]) commencer(0); else lancerDemo(null); });
  function noterJeu() { var e = etatHisto(); if (!e || e.ecran !== 'jeu') noter({ ecran: 'jeu', age: age, jeu: C.id }); }
  $('recommencer').addEventListener('click', function () { if (!J || J.demo || tropTot()) return; audio(); son.pose(); commencer(1 - J.premier); });

  // ---------- la fin de la partie ----------
  function confettis() {
    if (calme) return;
    var f = $('fete'), couleurs = ['#ff7a59', '#ffd23f', '#5fbf7a', '#b0478f', '#4f8fe0'], h = '';
    for (var k = 0; k < 30; k++) h += '<i style="left:' + (Math.random() * 100) + '%;background:' + couleurs[k % 5] + ';animation-duration:' + (1.6 + Math.random() * 1.6) + 's;animation-delay:' + (Math.random() * 0.5) + 's"></i>';
    f.innerHTML = h; plusTard(function () { f.innerHTML = ''; }, 3800);
  }
  function detail(f) {   // comment la partie s'est finie, en quelques mots
    var s = J.s, id = J.id;
    if (id === 'memoire') return f.points[0] + ' paire' + (f.points[0] > 1 ? 's' : '') + ' pour ' + nomDe(0).toLowerCase().replace('soleil', 'Soleil') + ', ' + f.points[1] + ' pour ' + nomDe(1) + '.';
    if (id === 'awale') { var g = f.greniers || s.gr; return g[0] + ' graines contre ' + g[1] + '.'; }
    if (id === 'dominos') return f.bloque ? 'Plus personne ne pouvait poser : on compte les points qui restent, ' + f.points[0] + ' contre ' + f.points[1] + '.' : 'Tous les dominos sont posés.';
    if (id === 'dames') return f.raison === 'calme' ? 'Plus personne n’arrivait à prendre.' : !s.b.some(function (v) { return R.dames.proprio(v) === 1 - f.gagnant; }) ? 'Il ne reste plus de pions en face.' : 'Plus aucun pion ne peut bouger en face.';
    if (id === 'moulin') return f.raison === 'calme' ? 'Plus personne n’arrivait à faire un moulin.' : f.raison === 'pions' ? 'Il ne reste que deux pions en face.' : 'Plus aucun pion ne peut bouger en face.';
    if (id === 'chevaux') return 'Les deux chevaux ont fini leur tour de piste.';
    if (id === 'nim') return 'Le dernier caillou est pris.';
    if (id === 'quatre') return f.gagnant < 0 ? 'La grille est pleine.' : (s.besoin[f.gagnant] === 3 ? 'Trois' : 'Quatre') + ' pions alignés.';
    return f.gagnant < 0 ? 'La grille est pleine, sans trois pions alignés.' : 'Trois pions alignés.';
  }
  var SOURIRE = ['Perdre, ça arrive à tout le monde : on réessaie ?', 'Bien joué quand même ! La prochaine sera peut-être la bonne.', 'On apprend à chaque partie. Une revanche ?'];
  function finirPb() {
    var id = J.id, l = memo.pb[id] = memo.pb[id] || PB.LISTE[id].map(function () { return 0; }), nouveau = !l[J.pb], adresse = '', n = l.length;
    if (nouveau) avis(J.essais <= 1 && !J.aides);
    l[J.pb] = 1; memo.parties++;
    var r = resolus(id);
    if (nouveau && r === n) { try { if (window.Paquet && typeof window.Paquet.donner === 'function') adresse = window.Paquet.donner('7', 'ludotheque-9-problemes-' + id) || ''; } catch (err) { adresse = ''; } }
    garder();
    var texte = detail(fin()) + ' ' + (r === n ? 'Les ' + n + ' problèmes de cette boîte sont résolus : quel esprit !' : J.essais || J.aides ? 'Tu as trouvé le bon plan. Encore ' + (n - r) + ' dans cette boîte.' : 'Du premier coup ! Encore ' + (n - r) + ' dans cette boîte.');
    C.pb = r === n ? (J.pb + 1) % n : (function () { for (var k = 1; k <= n; k++) if (!l[(J.pb + k) % n]) return (J.pb + k) % n; return 0; })();
    carton('Résolu !', texte, P.embleme(0), adresse, true, false, r === n ? 'Encore un' : 'Problème suivant');
  }
  function finir() {
    var f = fin(); if (!f) return;
    var titre, texte, image, adresse = '', gagne = false, d = detail(f), lui = adv(J.niveau);
    memo.parties++;
    if (J.mode === 'ordi') {
      if (f.gagnant === 0) {
        gagne = true; titre = 'Tu as gagné !'; image = P.embleme(0);
        var b = memo.battu[age][J.id] = memo.battu[age][J.id] || [0, 0, 0], nouveau = !b[J.niveau - 1];
        if (nouveau) avis(J.aides <= 3);
        // la première victoire à ce jeu : un paquet de cartes, une seule fois
        if (!(b[0] + b[1] + b[2])) { try { if (window.Paquet && typeof window.Paquet.donner === 'function') adresse = window.Paquet.donner(age === '4' ? '4' : '7', 'ludotheque-' + age + '-' + J.id) || ''; } catch (err) { adresse = ''; } }
        b[J.niveau - 1] = 1;
        texte = d + ' ' + (nouveau ? 'Tu as battu ' + lui.nom + ' : une étoile de plus sur la boîte !' : 'Encore une victoire contre ' + lui.nom + ' !') + (J.niveau < 3 && nouveau ? ' Oseras-tu défier ' + adv(J.niveau + 1).nom + ' ?' : '');
      } else if (f.gagnant === 1) { if (J.niveau === 1) avis(false); titre = lui.nom + ' a gagné'; image = tete(J.niveau); texte = d + ' ' + SOURIRE[memo.parties % 3]; }
      else { titre = 'Égalité !'; image = P.embleme(0) + tete(J.niveau); texte = d + ' Personne ne perd : belle partie !'; }
    } else if (f.gagnant < 0) { titre = 'Égalité !'; image = P.embleme(0) + P.embleme(1); texte = d + ' Personne ne perd : belle partie à tous les deux !'; gagne = true; }
    else { gagne = true; titre = N[f.gagnant] + ' a gagné !'; image = P.embleme(f.gagnant); texte = d + ' Bravo ' + N[f.gagnant] + ' ! ' + N[1 - f.gagnant] + ', bien joué aussi : on se serre la main, et on fait la revanche ?'; }
    garder();
    carton(titre, texte, image, adresse, gagne, J.mode === 'ordi' && f.gagnant === 0 && J.niveau < 3, gagne ? 'Rejouer' : 'Revanche');
  }
  function carton(titre, texte, image, adresse, gagne, plusFort, encore) {
    $('bravo').classList.toggle('revanche', !gagne);
    $('bravoImage').innerHTML = image; $('bravoTitre').textContent = insecable(titre); $('bravoTexte').textContent = insecable(texte);
    $('retiensTexte').textContent = insecable(apprend(J.id));
    var p = $('paquet'); p.hidden = !adresse; p.children[1].firstChild.data = insecable(J.pb >= 0 ? 'Tous les problèmes de la boîte : tu as gagné un paquet de cartes !' : 'Première victoire à ce jeu : tu as gagné un paquet de cartes !'); if (adresse) p.href = adresse; else p.removeAttribute('href');
    $('plusFort').hidden = !plusFort;
    if (!$('plusFort').hidden) $('plusFort').setAttribute('aria-label', 'Jouer contre ' + adv(J.niveau + 1).nom + ', plus fort');
    $('refaire').querySelector('.mot').textContent = encore;
    $('voile').hidden = false; tEcran = Date.now();
    if (gagne) { son.fete(); confettis(); } else son.doute();
    ditEcran = titre + ' ' + texte + (adresse ? ' Tu gagnes aussi un paquet de cartes : touche l’image des cartes pour l’ouvrir.' : '') + ' Pour rejouer, touche le grand bouton jaune.';
    if (age === '4') dire(ditEcran);
    try { $('refaire').focus({ preventScroll: true }); } catch (e) { /* rien */ }
  }
  $('refaire').addEventListener('click', function () { if (!J || tropTot()) return; audio(); commencer(1 - J.premier); });
  $('plusFort').addEventListener('click', function () { if (!J || tropTot()) return; audio(); C.niveau = Math.min(3, J.niveau + 1); commencer(0); });
  $('versEtagere').addEventListener('click', function () { if (!tropTot()) allerEtagere(); });

  // ---------- boutons de la barre, accueil, étagère ----------
  function majSon() { var b = $('son'); b.setAttribute('aria-pressed', String(!memo.son)); b.setAttribute('aria-label', memo.son ? 'Couper le son' : 'Remettre le son'); majRedire(); }
  $('son').addEventListener('click', function () { memo.son = !memo.son; garder(); majSon(); if (memo.son) { audio(); son.bon(); } else taire(); });
  $('reecouter').addEventListener('click', function () { audio(); dire(ditEcran); });
  $('redire').addEventListener('click', function () { if (!J) { audio(); dire(ditEcran); } else { audio(); dire($('titre').textContent + ' ' + $('texte').textContent); } });
  $('maison').addEventListener('click', function () { if (!tropTot()) allerEtagere(); });
  $('changer').addEventListener('click', function () { if (!tropTot()) reculer('etagere', 1, function () { montrer('accueil'); }); });
  $('boites').addEventListener('click', function (ev) {
    var b = ev.target.closest('.boite'); if (!b || tropTot()) return;
    audio(); son.touche(); preparer(b.dataset.jeu); noter({ ecran: 'prepa', age: age, jeu: b.dataset.jeu });
  });
  Array.prototype.forEach.call(document.querySelectorAll('.age'), function (b) { b.addEventListener('click', function () { if (tropTot()) return; audio(); son.touche(); choisirAge(serieDe(b.dataset.age)); }); });
  function changerSerie(a) { if (tropTot()) return; audio(); son.touche(); age = a; document.body.dataset.serie = age; ouvrirEtagere(); try { if (histo) history.replaceState({ ecran: 'etagere', age: age }, ''); } catch (e) { /* rien */ } }
  $('plusFacile').addEventListener('click', function () { changerSerie(age === '9' ? '7' : '4'); });
  $('plusDifficile').addEventListener('click', function () { changerSerie(age === '4' ? '7' : '9'); });
  function vignettes(ids) { return ids.map(function (id) { return '<span style="--fond:' + P.BOITES[id].fond + '">' + P.boite(id) + '</span>'; }).join(''); }
  document.querySelector('[data-portrait="4"]').innerHTML = vignettes(['memoire', 'chevaux', 'dominos']);
  document.querySelector('[data-portrait="7"]').innerHTML = vignettes(['dames', 'awale', 'moulin']);
  document.querySelector('#modes .duo').innerHTML = P.embleme(0) + P.embleme(1);
  Array.prototype.forEach.call(document.querySelectorAll('#pouces .jeton'), function (e, i) { e.innerHTML = P.embleme(i); });
  Array.prototype.forEach.call(document.querySelectorAll('#modes .battu'), function (e) { e.innerHTML = P.ETOILE; });
  $('reecouter').innerHTML = $('redire').innerHTML;
  majSon();

  // au chargement : si l'historique sait où on était (page rechargée, retour depuis l'album de cartes), on y revient
  var depart = etatHisto();
  if (depart && depart.ecran) afficher(depart); else montrer('accueil');
  // pour les essais automatiques (outils/jouer.js) : lire la partie en cours sans toucher à rien
  window.__ludo = { etat: function () { return J ? { id: J.id, s: J.s, mode: J.mode, demo: !!J.demo, fini: J.fini, lance: J.lance, bloque: J.bloque, pre: J.pre, pb: J.pb, reste: J.reste, essais: J.essais, niveau: J.niveau } : null; } };
})();
