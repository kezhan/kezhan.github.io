// Le royaume des échecs : l'accueil, le chemin des défis, le plateau (toucher la pièce puis la case, ou glisser),
// les aides quand un coup n'est pas permis, la voix, les sons, et la partie contre l'adversaire.
// Les règles viennent de moteur.js, les défis de defis.js, les dessins de pieces.js. La progression est gardée dans localStorage.
(function () {
  'use strict';
  var E = window.Echecs, D = window.Defis, P = window.Pieces, T = window.Tactique;
  function $(id) { return document.getElementById(id); }
  var CLE = 'echecs-royaume', SERIES = [4, 7, 9];
  // la sauvegarde est relue champ par champ : un fichier abîmé ou d'une autre version ne casse rien, on garde ce qui est lisible
  function relire(lu) {
    var m = { son: true, fait: { 4: {}, 7: {}, 9: {} }, etapes: {}, niveau: 1 };
    if (!lu || typeof lu !== 'object' || Array.isArray(lu)) return m;
    m.son = lu.son !== false && lu.son !== 0;
    SERIES.forEach(function (a) {
      var f = lu.fait && lu.fait[a];
      if (f && typeof f === 'object') for (var i = 0; i < D[a].length; i++) if (f[i]) m.fait[a][i] = 1;
      D.etapes[a].forEach(function (_, k) { if (lu.etapes && typeof lu.etapes === 'object' && lu.etapes[a + '-' + k]) m.etapes[a + '-' + k] = 1; });
    });
    if (lu.niveau === 2 || lu.niveau === 3 || lu.niveau === 4) m.niveau = lu.niveau;
    return m;
  }
  var memo = relire(null);
  try { memo = relire(JSON.parse(localStorage.getItem(CLE) || 'null')); } catch (e) { /* pas de mémoire, ou illisible : on joue quand même */ }
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* rien */ } }
  var calme = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  var age = null, J = null, minuteries = [];
  // (moins de mouvement ne veut pas dire moins de temps pour lire : les délais restent les mêmes)
  function plusTard(f, ms) { var t = setTimeout(f, ms); minuteries.push(t); return t; }
  function oublier() { minuteries.forEach(clearTimeout); minuteries = []; }

  // ---------- sons ----------
  var ctx = null;
  function audio() {
    if (!memo.son) return null;
    if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (!A) return null; try { ctx = new A(); } catch (e) { return null; } }
    if (ctx.state === 'suspended') { try { var p = ctx.resume(); if (p && p.catch) p.catch(function () { /* pas encore de geste */ }); } catch (e) { /* rien */ } }
    return ctx;
  }
  function note(f, quand, duree, type, vol, f2) {
    var c = audio(); if (!c) return;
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
    etoile: function () { note(880, 0, 0.12, 'sine', 0.18); note(1320, 0.09, 0.2, 'sine', 0.16); },
    bon: function () { [523, 659, 784].forEach(function (f, i) { note(f, i * 0.09, 0.2, 'triangle', 0.17); }); },
    doute: function () { note(330, 0, 0.16, 'sine', 0.13, 270); note(262, 0.14, 0.22, 'sine', 0.12); },
    echec: function () { note(587, 0, 0.12, 'square', 0.08); note(784, 0.12, 0.2, 'square', 0.08); },
    fete: function () { [523, 659, 784, 1047, 784, 1047, 1319].forEach(function (f, i) { note(f, i * 0.11, 0.26, 'triangle', 0.16); }); },
    touche: function () { note(520, 0, 0.05, 'sine', 0.08); }
  };

  // ---------- voix ----------
  // La voix lit les consignes aux 4 ans. S'il n'y a aucune voix française sur l'appareil, on se tait : une voix
  // étrangère qui lit du français ne s'y comprend pas. (Liste vide = pas encore connue, ou voix du système : on essaie.)
  var parole = !!(window.speechSynthesis && window.SpeechSynthesisUtterance), voix = null, voixFr = true;
  function choisirVoix() {
    try {
      var l = window.Langues && Langues.active ? Langues.langue : 'fr', toutes = speechSynthesis.getVoices() || [], v = toutes.filter(function (x) { return x.lang.slice(0, 2).toLowerCase() === l; });      // la voix de la langue choisie : langues.js traduit ce qui se dit
      voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
      voixFr = !toutes.length || !!voix;
    } catch (e) { voix = null; }
    majRedire();
  }
  function taire() { try { if (parole) speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  // suite : la phrase attend la fin de la précédente au lieu de la couper
  function dire(t, suite) {
    if (!memo.son || !parole || !voixFr || !t) return;
    try { if (!suite) speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(t.replace(/[«»]/g, '').replace(/\u00a0/g, ' ')); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.95; speechSynthesis.speak(u); } catch (e) { /* pas de voix */ }
  }
  function majRedire() { $('redire').hidden = !parole || !voixFr || !memo.son; }
  if (parole) { choisirVoix(); try { if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); } catch (e) { /* rien */ } }

  // ---------- écrans ----------
  var plateau = $('plateau'), tEcran = 0;
  // juste après un changement d'écran, un second toucher (double toucher) ne doit rien déclencher sur le nouvel écran
  function tropTot() { return Date.now() - tEcran < 320; }
  function montrer(ecran) {
    document.body.dataset.ecran = ecran; tEcran = Date.now();
    ['accueil', 'carte', 'jeu'].forEach(function (id) { $(id).hidden = id !== ecran; });
    $('maison').hidden = ecran !== 'jeu';
    $('num').hidden = ecran !== 'jeu';
    majRedire();
    $('voile').hidden = true; $('promo').hidden = true;
    if (ecran !== 'jeu') { oublier(); taire(); lacherTout(); J = null; $('fete').innerHTML = ''; if (pret && (ecran === 'accueil' || age === '4')) dire(texteEcran()); }
  }
  // à 4 ans on ne lit pas : le chemin et l'accueil disent aussi quoi toucher (pas avant le premier toucher : le navigateur le refuse)
  var pret = false, texteCarton = '';
  function texteEcran() {
    if (document.body.dataset.ecran === 'accueil') return 'Le royaume des échecs ! Touche une image pour entrer : la tour et le roi pour commencer, le cheval pour les plus grands.';
    var i = propose();
    return i >= 0 ? 'Voici le chemin du royaume. Touche le rond qui bouge : c’est le défi ' + (i + 1) + ' !' : 'Tous les défis sont réussis ! Touche celui que tu veux refaire.';
  }
  // le niveau du joueur (voir « le niveau » dans joueurs/joueurs.js) : trois royaumes, 4, 7 et 9. Le dernier s'ouvre derrière la porte des plus grands,
  // dès qu'il est à la portée du joueur ou que le royaume 7 est fini ; les défis faciles pour lui sont ouverts d'avance.
  var JR = window.Joueurs, ouverts = {};
  var NIVEAUX_DEFIS = { 4: [3, 3.2, 3.4, 3.6, 3.9, 4.1, 4.3, 4.5, 4.8, 5.1, 5.3, 5.6], 7: [6, 6.1, 6.3, 6.5, 6.6, 6.8, 7, 7.2, 7.4, 7.5, 7.7, 7.9, 8, 8.1, 8.3, 8.4, 8.6], 9: [8.8, 9.1, 9.4, 9.8, 10.1, 10.5, 10.8, 11.1, 11.4, 11.8, 12.2, 12.5, 12.8, 13.1, 13.5] };
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function finie(a) { return D[a].every(function (_, i) { return memo.fait[a][i]; }); }
  function commencee(a) { return Object.keys(memo.fait[a]).length > 0; }
  function choisirPorte(p) { return p === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && commencee(9)) ? 9 : p; }
  function dAvance() {
    if (!joueur()) return 0;
    var a = +age, porte = a === 4 ? 4 : 7;
    if (document.documentElement.getAttribute('data-palier') === String(porte)) ouverts[porte] = JR.avance(porte === 4 ? NIVEAUX_DEFIS[4] : NIVEAUX_DEFIS[7].concat(NIVEAUX_DEFIS[9]));
    return Math.max(0, Math.min(NIVEAUX_DEFIS[a].length - 1, (ouverts[porte] || 0) - (a === 9 ? NIVEAUX_DEFIS[7].length : 0)));
  }
  function propose() { var a = dAvance(), n = D[age].length, k, i; for (k = 0; k < n; k++) { i = (a + k) % n; if (!memo.fait[age][i]) return i; } return -1; }
  // un avis par manche, à la fin : juste si elle est réussie sans erreur ni indice (dans un défi où la pièce joue seule, une maladresse est permise)
  function juger() { if (J && !J.jugee && !memo.fait[age][J.i] && joueur()) { J.jugee = true; JR.resultat(!J.indices && J.erreurs < (J.defi.type === 'solo' ? 2 : 1)); } }
  function majSeries() {
    var i = SERIES.indexOf(+age); $('plusFacile').hidden = i < 1;
    $('plusDifficile').hidden = i > 1 || i === 1 && !(finie(7) || commencee(9) || cran() >= 8.8);
  }
  function ouvert() { return true; }      // tout est ouvert d’emblée ; la mission conseillée brille, rien n’est à débloquer
  function dessinerCarte() {
    var prochain = propose(); majSeries();
    $('etapes').innerHTML = D.etapes[age].map(function (e, k) {
      var pas = '', finie = true;
      for (var i = e.de; i <= e.a; i++) {
        var f = memo.fait[age][i]; if (!f) finie = false;
        pas += '<li><button type="button" class="pas' + (f ? ' fait' : '') + (i === prochain ? ' prochain' : '') + '" data-defi="' + i + '"' + (ouvert(i) ? '' : ' disabled') +
          ' aria-label="Défi ' + (i + 1) + '\u00a0: ' + D[age][i].titre + (f ? ' (réussi)' : ouvert(i) ? '' : ' (pas encore ouvert)') + '">' + (i + 1) + '</button></li>';
      }
      return '<li class="etape' + (finie ? ' finie' : '') + '"><span class="blason">' + P.svg(e.piece, 'w') + '</span><h3><small>Étape ' + (k + 1) + '</small>' + e.nom + '</h3><ol>' + pas + '</ol></li>';
    }).join('');
  }

  // Le bouton « retour » du navigateur (ou le geste de la tablette) remonte d'un écran dans le jeu : défi → chemin →
  // choix de l'âge → page d'avant. Chaque écran est une entrée de l'historique ; recharger la page rouvre le même.
  var histo = !!(window.history && history.pushState && history.replaceState);
  function etatHisto() { try { return histo ? history.state : null; } catch (e) { return null; } }
  function noter(e, remplace) { if (!histo) return; try { history[remplace ? 'replaceState' : 'pushState'](e, ''); } catch (x) { histo = false; } }
  // revenir à l'écran d'avant : par l'historique s'il s'y trouve (pour ne pas l'allonger), sinon directement
  function reculer(depuis, sinon) {
    var e = etatHisto();
    if (e && e.ecran === depuis) { try { history.back(); return; } catch (x) { /* on continue sans */ } }
    sinon();
  }
  function afficher(e) {   // montre l'écran d'une entrée de l'historique, sans y toucher
    if (e && (e.age === '4' || e.age === '7' || e.age === '9') && (e.ecran === 'carte' || e.ecran === 'jeu')) {
      age = e.age; document.body.dataset.age = age;
      if (e.ecran === 'jeu' && D[age][e.i] && ouvert(e.i)) { lancer(e.i); return; }
      dessinerCarte(); montrer('carte'); return;
    }
    montrer('accueil');
  }
  window.addEventListener('popstate', function (ev) { afficher(ev.state); });
  function allerCarte() { reculer('jeu', function () { dessinerCarte(); montrer('carte'); }); }
  function choisirAge(a) { age = String(a); document.body.dataset.age = age; dessinerCarte(); montrer('carte'); noter({ ecran: 'carte', age: age }); }

  // ---------- le texte du guide ----------
  function insecable(t) { return (t || '').replace(/ ([!?:;»…])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function parler(titre, texte, classe) {
    $('titre').textContent = insecable(titre); $('texte').textContent = insecable(texte);
    var b = $('bulle'); b.className = ''; if (classe) { void b.offsetWidth; b.className = classe; }
  }
  function libre() { return J.defi.type === 'partie' || J.defi.type === 'finale'; }   // on joue vraiment contre les noirs
  function typeCoup() { return J.defi.type === 'mat2' && J.m.temps ? 'mat' : J.defi.type; }
  function consigne() {   // { titre, texte (affiché), voix (lu) }
    var d = J.defi;
    if (d.type === 'trouve') { var n = D.NOMS[J.m.cible]; return { titre: d.titre, texte: 'Où est ' + n + ' ?', voix: 'Touche ' + n + '.' }; }
    if (age === '4') { var ph = d.dit.split('. '); return { titre: d.titre, texte: ph[ph.length - 1], voix: d.dit }; }
    var t = (J.m && J.m.texte) || D.texte(d, J.depart); return { titre: d.titre, texte: t, voix: t };
  }
  function redire(avecVoix, suite) {
    var c = consigne();
    if (libre()) c.texte = J.defi.type === 'finale' && !J.histo.length ? c.texte : etatPartie();
    parler(c.titre, c.texte);
    if (avecVoix) dire(c.voix, suite);
  }

  // ---------- le plateau ----------
  function xy(i) { return { x: i % J.s.w, y: Math.floor(i / J.s.w) }; }
  function caseEl(i) { return plateau.children[i]; }
  function dessinerPlateau() {
    var s = J.s, n = s.w, h = '';
    plateau.style.setProperty('--n', n);
    for (var i = 0; i < n * n; i++) {
      var x = i % n, y = Math.floor(i / n), rep = '';
      if (n === 8 && y === 7) rep += '<span class="repere lettre">' + 'abcdefgh'.charAt(x) + '</span>';
      if (n === 8 && x === 0) rep += '<span class="repere chiffre">' + (8 - y) + '</span>';
      h += '<div class="case ' + ((x + y) % 2 ? 'sombre' : 'clair') + '">' + rep + '</div>';
    }
    plateau.innerHTML = h + '<svg id="calque" viewBox="0 0 ' + n + ' ' + n + '"></svg>';
    J.el = {}; J.elEtoiles = {};
    s.etoiles.forEach(function (i) {
      var e = document.createElement('div'); e.className = 'etoile'; e.innerHTML = P.ETOILE;
      e.style.setProperty('--x', i % n); e.style.setProperty('--y', Math.floor(i / n));
      plateau.appendChild(e); J.elEtoiles[i] = e;
    });
    majPieces();
  }
  function majPieces() {
    var s = J.s, vus = {};
    s.sq.forEach(function (p, i) {
      if (!p) return;
      var e = J.el[p.id];
      if (!e) {
        e = document.createElement('div');
        e.className = 'piece ' + (p.c === 'x' ? 'roche' : p.c === 'w' ? 'blanc' : 'noir');
        plateau.appendChild(e); J.el[p.id] = e;
      }
      if (e.dataset.t !== p.t) { e.dataset.t = p.t; e.innerHTML = P.svg(p.t, p.c); }
      e.style.setProperty('--x', i % s.w); e.style.setProperty('--y', Math.floor(i / s.w));
      e.classList.remove('pris');
      vus[p.id] = 1;
    });
    Object.keys(J.el).forEach(function (id) {
      if (vus[id]) return;
      var e = J.el[id]; delete J.el[id]; e.classList.add('pris');
      setTimeout(function () { if (e.parentNode) e.parentNode.removeChild(e); }, 320);
    });
  }
  function majCases() {
    var s = J.s, i;
    for (i = 0; i < s.sq.length; i++) caseEl(i).className = caseEl(i).className.replace(/ (sel|possible|prise|dernier|echec|rayon|survol|fuite|trouve|astre)\b/g, '');
    for (i in J.elEtoiles) J.elEtoiles[i].classList.remove('visee');
    if (J.dernier) { caseEl(J.dernier.de).classList.add('dernier'); caseEl(J.dernier.a).classList.add('dernier'); }
    if (!s.solo) ['w', 'b'].forEach(function (c) { if (E.enEchec(s, c)) caseEl(E.roi(s, c)).classList.add('echec'); });
    (J.trouves || []).forEach(function (k) { caseEl(k).classList.add('trouve'); });
    if (J.sel >= 0) {
      caseEl(J.sel).classList.add('sel');
      E.coups(s, J.sel).forEach(function (m) {
        caseEl(m.a).classList.add('possible'); if (m.prise) caseEl(m.a).classList.add('prise');
        if (J.elEtoiles[m.a] && J.reste.indexOf(m.a) >= 0) { caseEl(m.a).classList.add('astre'); J.elEtoiles[m.a].classList.add('visee'); }
      });
    }
  }
  function effacerCalque() { var c = $('calque'); if (c) c.innerHTML = ''; }
  function fleche(de, a, verte) {
    var p = xy(de), q = xy(a), x1 = p.x + 0.5, y1 = p.y + 0.5, x2 = q.x + 0.5, y2 = q.y + 0.5, l = Math.hypot(x2 - x1, y2 - y1) || 1;
    var ux = (x2 - x1) / l, uy = (y2 - y1) / l, bx = x2 - ux * 0.42, by = y2 - uy * 0.42, cl = verte ? ' verte' : '';
    $('calque').insertAdjacentHTML('beforeend', '<path class="fleche' + cl + '" d="M' + (x1 + ux * 0.25) + ' ' + (y1 + uy * 0.25) + ' L' + bx + ' ' + by + '"/>' +
      '<path class="pointe' + cl + '" d="M' + (x2 - ux * 0.12) + ' ' + (y2 - uy * 0.12) + ' L' + (bx - uy * 0.2) + ' ' + (by + ux * 0.2) + ' L' + (bx + uy * 0.2) + ' ' + (by - ux * 0.2) + 'Z"/>');
  }
  function anneau(i, vert) { var p = xy(i); $('calque').insertAdjacentHTML('beforeend', '<circle class="anneau' + (vert ? ' vert' : '') + '" cx="' + (p.x + 0.5) + '" cy="' + (p.y + 0.5) + '" r=".44"/>'); }
  function animer(i, classe) {
    var p = J.s.sq[i], e = p && J.el[p.id]; if (!e) return;
    e.classList.remove(classe); void e.offsetWidth; e.classList.add(classe);
    setTimeout(function () { e.classList.remove(classe); }, 800);
  }

  // ---------- les compteurs ----------
  function majCompteurs() {
    var d = J.defi, h = '';
    if (d.type === 'solo' && d.but === 'etoiles') {
      var total = J.depart.etoiles.length, prises = total - J.reste.length;
      h += '<span class="rang" aria-label="' + prises + ' étoiles sur ' + total + '">';
      for (var k = 0; k < total; k++) h += '<span class="' + (k < prises ? '' : 'vide') + '">' + P.ETOILE + '</span>';
      h += '</span>';
    }
    if (d.type === 'solo' && d.but === 'captures') h += '<span>Pions à capturer\u00a0: ' + J.s.sq.filter(function (p) { return p && p.c === 'b'; }).length + '</span>';
    if (d.max) h += '<span class="jauge' + (J.coups >= d.max - 1 ? ' limite' : '') + '">Coups\u00a0: ' + J.coups + '\u00a0/\u00a0' + d.max + '</span>';
    if (d.type === 'danger') h += '<span class="jauge">Trouvées\u00a0: ' + J.trouves.length + '\u00a0/\u00a0' + J.cibles.length + '</span>';
    if (d.type === 'mat2') h += '<span class="jauge">Coup\u00a0: ' + (J.m.temps ? 2 : 1) + '\u00a0/\u00a02</span>';
    if (d.type === 'partie') {
      var pris = { w: [], b: [] }, restants = {}; J.s.sq.forEach(function (p) { if (p) restants[p.id] = 1; });
      J.debut.sq.forEach(function (p) { if (p && !restants[p.id]) pris[p.c].push(p); });
      ['b', 'w'].forEach(function (c) {
        pris[c].sort(function (a, b) { return E.VALEUR[b.t] - E.VALEUR[a.t]; });
        if (pris[c].length) h += '<span class="pris" aria-label="Pièces ' + (c === 'b' ? 'noires' : 'blanches') + ' capturées\u00a0: ' + pris[c].length + '">' + pris[c].map(function (p) { return P.svg(p.t, p.c); }).join('') + '</span>';
      });
    }
    $('compteurs').innerHTML = h;
  }
  function majNum() {
    var d = J.defi, t = 'Défi ' + (J.i + 1);
    if (J.manches.length > 1) t += ' · ' + (J.manche + 1) + '/' + J.manches.length;
    $('num').textContent = t;
  }

  // ---------- lancer un défi, une manche ----------
  // comment : 'entre' (depuis le chemin : une entrée de plus dans l'historique), 'suite' (défi suivant ou refait : la même entrée)
  function lancer(i, comment) {
    oublier(); taire(); $('fete').innerHTML = '';
    J = { i: i, defi: D[age][i], manche: 0, rappels: 0, rejouees: {} };
    J.manches = D.tirer(J.defi);   // les manches de cette visite : plateaux et cartes tirés au hasard
    montrer('jeu');
    if (comment) noter({ ecran: 'jeu', age: age, i: i }, comment === 'suite');
    $('mascotte').innerHTML = J.defi.piece ? P.svg(J.defi.piece, 'w') : P.ETOILE;
    var partie = J.defi.type === 'partie';
    if (partie && memo.niveau < (J.defi.mini || 1)) memo.niveau = J.defi.mini; if (partie && !J.defi.mini && memo.niveau > 3) memo.niveau = 3;
    $('niveaux').hidden = !partie; $('annuler').hidden = !libre();
    $('recommencer').querySelector('.mot').textContent = libre() ? 'Rejouer' : 'Recommencer';
    majNiveaux();
    chargerManche(true);
  }
  function chargerManche(avecVoix, suite) {
    oublier(); lacherTout();
    var d = J.defi;
    J.m = J.manches[J.manche];
    J.sel = -1; J.coups = 0; J.erreurs = 0; J.indices = 0; J.bloque = false; J.dernier = null; J.fini = false; J.histo = []; J.rep = {};
    J.m.temps = 0; J.jugee = false; J.sourd = 0; J.agite = 0; J.pense = null; J.conseil = false; J.montre = null;
    $('cartes').hidden = d.type !== 'trouve'; $('cadre').hidden = d.type === 'trouve';
    $('indice').hidden = false;
    majNum();
    if (d.type === 'trouve') { J.s = null; dessinerCartes(); $('compteurs').innerHTML = ''; redire(avecVoix || age === '4', suite); return; }
    J.s = D.depuis(d, J.m); J.depart = J.debut = J.s; J.reste = J.s.etoiles.slice();
    if (d.type === 'danger') { J.cibles = D.enDanger(J.s); J.trouves = []; } else J.trouves = null;
    if (libre()) noterPosition();   // la position de départ compte dans les répétitions
    dessinerPlateau(); majCases(); majCompteurs();
    redire(age === '4' && avecVoix !== false, suite);
    // s'il n'y a qu'une pièce à jouer, elle est déjà choisie : les cases possibles se voient tout de suite
    var miennes = []; J.s.sq.forEach(function (p, k) { if (p && p.c === 'w') miennes.push(k); });
    if (d.type === 'solo' && miennes.length === 1) { J.sel = miennes[0]; majCases(); }
  }

  // ---------- un enfant qui tape partout ne doit pas gagner ----------
  // Après une erreur expliquée, le plateau reste sourd un instant (le temps de lire ou d'écouter). Trois touchers pendant
  // ce temps-là, c'est du tapotage : « Doucement ! », et la manche repart de zéro. (Pas dans la vraie partie.)
  function assourdir(ms) { if (!libre()) J.sourd = Date.now() + (ms || (age === '4' ? 1200 : 900)); }
  function sourd() {
    if (!J.sourd || Date.now() >= J.sourd) return false;
    if (++J.agite >= 3) doucement();
    return true;
  }
  function doucement() {
    J.agite = 0; J.sourd = 0; J.bloque = true; lacherTout(); effacerCalque();
    var texte = 'Doucement ! Regarde bien avant de toucher. On recommence.';
    parler(J.defi.titre, texte, 'alerte'); son.doute(); if (age === '4') dire(texte);
    plusTard(function () {
      var e = J.erreurs;
      if (J.defi.type === 'trouve') J.manches[J.manche] = D.cartes(J.defi, J.m.cible);
      chargerManche(false); J.erreurs = e;
    }, 2600);
  }

  // ---------- « qui est qui ? » ----------
  function dessinerCartes() {
    var c = $('cartes');
    c.dataset.n = J.m.choix.length;
    c.innerHTML = J.m.choix.map(function (t) { return '<button type="button" data-t="' + t + '" aria-label="' + D.NOMS[t] + '">' + P.svg(t, 'w') + '</button>'; }).join('');
  }
  $('cartes').addEventListener('click', function (ev) {
    var b = ev.target.closest('button'); if (!b || !J || J.bloque || tropTot() || sourd()) return;
    var m = J.m, t = b.dataset.t;
    Array.prototype.forEach.call($('cartes').children, function (x) { x.classList.remove('appel', 'non'); });
    if (t === m.cible) {
      b.classList.add('oui'); son.bon(); J.bloque = true; juger();
      var nom = D.NOMS[t]; parler(J.defi.titre, 'Oui, c’est ' + nom + ' !', 'bien'); dire('Oui ! C’est ' + nom + '.');
      plusTard(mancheSuivante, 1500);
    } else {
      void b.offsetWidth; b.classList.add('non'); son.doute(); J.erreurs++;
      // une pièce confondue revient une fois de plus à la fin (trois rappels au plus) : c'est elle qu'il faut revoir
      if (!m.rate && J.rappels < 3) { m.rate = true; J.rappels++; J.manches.push(D.cartes(J.defi, m.cible)); majNum(); }
      var texte = 'Ça, c’est ' + D.NOMS[t] + '. ' + D.ALLURE[m.cible];   // on dit à quoi reconnaître la pièce cherchée
      parler(J.defi.titre, texte, 'alerte'); dire(texte); assourdir(1500);
      if (J.erreurs >= 2) montrerIndice();
    }
  });

  // ---------- toucher, glisser ----------
  var glisse = null;
  function caseSous(cx, cy) {
    var r = plateau.getBoundingClientRect(), n = J.s.w, x = Math.floor((cx - r.left) / r.width * n), y = Math.floor((cy - r.top) / r.height * n);
    return x < 0 || y < 0 || x >= n || y >= n ? -1 : y * n + x;
  }
  // plus aucune pièce en l'air : geste interrompu, manche rechargée, écran quitté
  function lacherTout() {
    var g = glisse; glisse = null; if (!g) return;
    g.el.classList.remove('porte'); g.el.style.transform = '';
    try { plateau.releasePointerCapture(g.id); } catch (e) { /* rien */ }
    if (g.survol >= 0 && J && J.s && caseEl(g.survol)) caseEl(g.survol).classList.remove('survol');
  }
  plateau.addEventListener('pointerdown', function (ev) {
    if (!J || !J.s || J.bloque || J.fini || glisse || tropTot()) return;
    if (ev.isPrimary === false) return;   // un deuxième doigt posé ailleurs ne joue pas
    var i = caseSous(ev.clientX, ev.clientY); if (i < 0) return;
    ev.preventDefault(); audio();
    if (sourd()) return;
    var p = J.s.sq[i];
    if (J.defi.type === 'danger') { toucherDanger(i); return; }
    if (p && p.c === 'w' && J.s.tour === 'w') {
      var deja = J.sel === i;
      choisir(i);
      glisse = { i: i, x: ev.clientX, y: ev.clientY, actif: false, el: J.el[p.id], id: ev.pointerId, deja: deja, survol: -1 };
      try { plateau.setPointerCapture(ev.pointerId); } catch (e) { /* rien */ }
    } else if (J.sel >= 0) tenter(J.sel, i);
    else if (p && p.c === 'b') { animer(i, 'non'); aideTexte('Ce sont les pièces foncées, les noires. Toi, tu joues les blanches.'); assourdir(); }
    else if (p && p.c === 'x') { animer(i, 'non'); aideTexte('C’est un rocher : personne ne peut aller dessus.'); assourdir(); }
    else { aideTexte(age === '4' ? 'Touche d’abord ta pièce, puis la case où elle va.' : 'Choisis d’abord une de tes pièces.', true); assourdir(600); }
  });
  plateau.addEventListener('pointermove', function (ev) {
    if (!glisse || ev.pointerId !== glisse.id) return;
    if (!glisse.actif && Math.hypot(ev.clientX - glisse.x, ev.clientY - glisse.y) < 10) return;
    var r = glisse.r || (glisse.r = plateau.getBoundingClientRect()), c = r.width / J.s.w;
    glisse.actif = true; glisse.el.classList.add('porte');
    glisse.el.style.transform = 'translate(' + (ev.clientX - r.left - c / 2) + 'px,' + (ev.clientY - r.top - c / 2) + 'px)';
    var j = caseSous(ev.clientX, ev.clientY);
    if (j !== glisse.survol) { if (glisse.survol >= 0) caseEl(glisse.survol).classList.remove('survol'); if (j >= 0) caseEl(j).classList.add('survol'); glisse.survol = j; }
  });
  function lacher(ev, annule) {
    if (!glisse || ev.pointerId !== glisse.id) return;
    var g = glisse; glisse = null;
    g.el.classList.remove('porte'); g.el.style.transform = '';
    if (g.survol >= 0 && J && J.s && caseEl(g.survol)) caseEl(g.survol).classList.remove('survol');
    if (!J || !J.s || annule || J.bloque) return;
    if (g.actif) { var j = caseSous(ev.clientX, ev.clientY); if (j >= 0 && j !== g.i) tenter(g.i, j); }
    else if (g.deja && nbBlanches() > 1) { J.sel = -1; majCases(); }
  }
  plateau.addEventListener('pointerup', function (ev) { lacher(ev, false); });
  plateau.addEventListener('pointercancel', function (ev) { lacher(ev, true); });
  plateau.addEventListener('lostpointercapture', function (ev) { lacher(ev, true); });
  function nbBlanches() { return J.s.sq.filter(function (p) { return p && p.c === 'w'; }).length; }

  function choisir(i) {
    effacerCalque();
    J.sel = i; majCases(); son.touche();
    if (!E.coups(J.s, i).length) {
      animer(i, 'non');
      var roiEnEchec = !J.s.solo && E.enEchec(J.s, 'w');
      aideTexte(roiEnEchec ? 'Ton roi est en échec : cette pièce ne peut pas le sauver.' : 'Cette pièce est coincée pour l’instant. Essaie avec une autre.');
    }
  }
  function tenter(de, a) {
    var m = E.coups(J.s, de).filter(function (c) { return c.a === a; });
    if (!m.length) { expliquer(de, a); return; }
    if (m.length > 1) { demanderPromo(m); return; }
    jouerCoup(m[0]);
  }
  function demanderPromo(coups) {
    J.bloque = true;
    $('promoChoix').innerHTML = coups.map(function (m, k) { return '<button type="button" data-k="' + k + '" aria-label="' + D.NOMS[m.promo] + '">' + P.svg(m.promo, 'w') + '</button>'; }).join('');
    $('promo').hidden = false; J.promo = coups; J.tPromo = Date.now();
    if (age === '4') dire('Choisis ce que devient ton pion.');
  }
  $('promoChoix').addEventListener('click', function (ev) {
    var b = ev.target.closest('button'); if (!b || !J || !J.promo || Date.now() - J.tPromo < 320) return;
    var m = J.promo[+b.dataset.k]; J.promo = null; $('promo').hidden = true; J.bloque = false;
    jouerCoup(m);
  });

  // ---------- les aides : pourquoi ce coup n'est pas permis ----------
  function aideTexte(texte, sansSon) {
    parler(J.defi.titre, texte, 'alerte'); if (!sansSon) son.doute();
    if (age === '4') dire(texte);
  }
  function forme(s, de, a) {   // le déplacement a-t-il la forme de la pièce ? et qui bloque le chemin ?
    var p = s.sq[de], w = s.w, dx = a % w - de % w, dy = Math.floor(a / w) - Math.floor(de / w), ax = Math.abs(dx), ay = Math.abs(dy), r = { dx: dx, dy: dy, bloqueur: -1 };
    r.ok = p.t === 'N' ? ax * ay === 2 : p.t === 'K' ? Math.max(ax, ay) === 1 : p.t === 'R' ? dx === 0 || dy === 0 : p.t === 'B' ? ax === ay : p.t === 'Q' ? dx === 0 || dy === 0 || ax === ay : false;
    if (r.ok && 'RBQ'.indexOf(p.t) >= 0) {
      var px = Math.sign(dx), py = Math.sign(dy), i = de + py * w + px;
      while (i !== a) { if (s.sq[i]) { r.bloqueur = i; break; } i += py * w + px; }
    }
    return r;
  }
  function expliquer(de, a) {
    var s = J.s, p = s.sq[de], cible = s.sq[a], f = forme(s, de, a), texte, nom = D.NOMS[p.t], Nom = nom.charAt(0).toUpperCase() + nom.slice(1);
    J.erreurs++; effacerCalque(); animer(de, 'non');
    var pseudo = E.pseudo(s, de).filter(function (m) { return m.a === a; })[0];
    if (pseudo) {   // la pièce sait faire ce coup, mais il laisserait le roi en échec
      var s2 = E.jouer(s, pseudo), k = E.roi(s2, 'w'), att = E.attaquants(s2, k, 'b');
      if (att.length) { fleche(att[0], k); anneau(k); }
      texte = p.t === 'K' ? 'Le roi ne peut pas aller là : cette case est attaquée, il serait en échec.' :
        E.enEchec(s, 'w') ? 'Ton roi est en échec : ce coup ne le sauve pas. Regarde qui l’attaque.' : 'Si ' + nom + ' part, ton roi sera en échec. ' + Nom + ' doit rester pour le protéger.';
    } else if (cible && cible.c === 'w') texte = 'Cette case est déjà occupée par une de tes pièces.';
    else if (cible && cible.c === 'x') { texte = 'C’est un rocher : on ne peut pas aller dessus.'; anneau(a); }
    else if (p.t === 'P') {
      if (f.dy === -1 && f.dx === 0 && cible) { texte = 'Le pion est bloqué : il ne capture pas devant lui, seulement en diagonale.'; anneau(a); }
      else if (f.dy === -1 && Math.abs(f.dx) === 1) texte = 'Le pion va en diagonale seulement pour capturer.';
      else if (f.dy > 0) texte = 'Un pion ne recule jamais.';
      else if (f.dy === -2 && f.dx === 0) texte = s.h === 8 ? 'Le pion avance de deux cases seulement à son premier coup, et si le chemin est libre.' : 'Sur ce petit plateau, le pion avance d’une seule case à la fois.';
      else texte = D.REGLES.P;
    } else if (!f.ok) {
      texte = p.t === 'K' && Math.abs(f.dx) === 2 && f.dy === 0 && s.w === 8 ?
        (E.enEchec(s, 'w') ? 'On ne peut pas roquer quand le roi est en échec.' :
          'Le roque n’est pas possible ici : ni le roi ni la tour ne doivent avoir bougé, le chemin doit être libre et sans danger.') : D.REGLES[p.t];
    } else if (f.bloqueur >= 0) { texte = Nom + ' ne saute pas par-dessus les autres. Le chemin est bloqué ici.'; anneau(f.bloqueur); }
    else texte = D.REGLES[p.t];
    J.sel = de; majCases();
    // on rallume les cases où la pièce peut vraiment aller
    void plateau.offsetWidth;   // (majCases vient d'éteindre les cases : une seule mise en page, puis on rallume)
    E.coups(s, de).forEach(function (m) { caseEl(m.a).classList.add('rayon'); });
    aideTexte(texte); assourdir();
    // trois erreurs dans un défi où l'on joue seul : l'indice vient tout seul montrer un bon coup
    if (J.defi.type === 'solo' && J.erreurs % 3 === 0) plusTard(montrerIndice, 1500);
  }

  // ---------- jouer un coup ----------
  function poser(m) {
    var avant = J.s;
    J.s = E.jouer(J.s, m); J.dernier = m; J.sel = -1;
    majPieces(); majCases();
    if (m.prise) son.prise(); else son.pose();
    return avant;
  }
  function jouerCoup(m) {
    var d = J.defi;
    effacerCalque();
    if (d.type === 'solo') return coupSolo(m);
    if (libre()) return coupPartie(m);
    var genre = typeCoup(), verdict = D.juger(genre, J.s, m, J.m), figure = genre === 'tactique' ? T.figure(J.s, m) : null, avant = poser(m);
    if (verdict.ok && genre === 'mat2') { repondreMat(m); return; }
    if (verdict.ok) {
      if (figure && figure.nom !== 'prise') figure.cibles.forEach(function (c, i) { if (i < 3) fleche(figure.par, c, true); });
      var texte = genre === 'tactique' ? bravoFigure(figure, m, avant) : genre === 'special' ? special(m, true) || 'Bien joué !' : d.type === 'gratuit' ? 'Bien vu : personne ne protégeait cette pièce.' :
        d.type === 'echec' ? 'Échec au roi !' :
        genre === 'mat' ? 'Échec et mat ! Le roi noir ne peut plus se sauver.' :
        verdict.comment === 'fuite' ? 'Bien joué : ton roi s’est enfui.' : verdict.comment === 'capture' ? 'Bien joué : tu as capturé l’attaquant.' : 'Bien joué : ta pièce fait barrage.';
      if (genre === 'mat' || d.type === 'echec') son.echec();
      animer(m.a, 'joie');
      mancheReussie(texte, genre === 'tactique' ? 3400 : genre === 'special' ? 2600 : 0);
      return;
    }
    // pas le bon coup : on montre pourquoi, puis la pièce revient
    J.bloque = true; J.erreurs++;
    var explication;
    if (verdict.raison === 'pasprise') explication = 'Ce coup ne capture rien. Ici, il faut capturer une pièce noire : celle que personne ne protège.';
    else if (verdict.raison === 'protegee') {
      fleche(verdict.par[0], m.a); anneau(verdict.par[0]);
      explication = 'Attention : cette pièce est protégée. ' + maj(D.NOMS[J.s.sq[verdict.par[0]].t]) + ' te capturerait juste après.';
    } else if (verdict.raison === 'special') explication = J.i ? 'Ce coup est permis, mais ce n’est pas la prise en passant. Ton pion avance d’une case en diagonale, derrière le pion noir qui vient de passer.' : 'Ce coup est permis, mais ce n’est pas le bon roque. Choisis ton roi, puis touche la case deux cases plus loin, du côté demandé.';
    else if (verdict.raison === 'tactique') explication = pourquoiPas(avant, m);
    else if (verdict.raison === 'mat2') explication = pasMatEnDeux();
    else if (verdict.raison === 'pasechec') explication = (genre === 'mat' ? 'Pour un mat, il faut d’abord un échec. ' : 'Ce n’est pas un échec. ') + 'De là, ' + D.NOMS[m.promo || m.t] + ' n’attaque pas le roi noir. ' + D.REGLES[m.promo || m.t];
    else {
      var r = verdict.reponses, fuite = r.filter(function (c) { return c.t === 'K'; }), autre = r.filter(function (c) { return c.t !== 'K'; })[0];
      fuite.forEach(function (c) { caseEl(c.a).classList.add('fuite'); });
      if (fuite.length) { fleche(fuite[0].de, fuite[0].a); explication = 'C’est un échec, mais pas un mat : le roi noir peut encore s’échapper.'; }
      else { fleche(autre.de, autre.a); explication = autre.prise ? 'C’est un échec, mais pas un mat : une pièce noire peut capturer ton attaquant.' : 'C’est un échec, mais pas un mat : une pièce noire peut faire barrage.'; }
    }
    aideTexte(explication);
    plusTard(function () {
      J.s = avant; J.dernier = null; J.bloque = false; majPieces(); majCases(); effacerCalque();
      if (J.erreurs >= 3 && !J.indices) montrerIndice();
    }, verdict.raison === 'pasechec' || verdict.raison === 'tactique' || verdict.raison === 'mat2' ? 4200 : 3000);
  }

  // ---------- les figures du troisième royaume ----------
  function avecNoir(t) { return { K: 'le roi noir', Q: 'la dame noire', R: 'la tour noire', B: 'le fou noir', N: 'le cavalier noir', P: 'le pion noir' }[t]; }
  function points(n) { return n + (n > 1 ? ' points' : ' point'); }
  function bravoFigure(f, m, avant) {
    var t = J.defi.theme, c = f && f.cibles.map(function (i) { return avecNoir(J.s.sq[i].t); });
    if (t === 'prise' || !f) return 'Bien compté ! ' + maj(avecNoir((avant.sq[m.a] || { t: 'P' }).t)) + ' valait ' + points(T.V[(avant.sq[m.a] || { t: 'P' }).t]) + ', et les noirs ne peuvent pas te reprendre autant.';
    if (t === 'fourchette') return 'Fourchette ! ' + maj(D.TON[m.t]) + ' attaque ' + c.slice(0, 2).join(' et ') + ' en même temps.';
    if (t === 'clouage') return 'Clouage ! ' + maj(c[0]) + ' ne peut plus bouger sans laisser prendre ' + c[1] + '.';
    if (t === 'enfilade') return 'Enfilade ! ' + maj(c[0]) + ' doit s’écarter, et tu prendras ' + c[1] + '.';
    return 'À la découverte ! ' + maj(D.TON[m.t]) + ' s’en va, et ' + D.TON[J.s.sq[f.par].t] + ' attaque ' + c[0] + '.';
  }
  function pourquoiPas(avant, m) {      // J.s : la position après le coup essayé ; on montre la meilleure réponse des noirs
    var r = T.reponse(J.s, 0), c = r.coup, gain = r.reste - T.bilan(avant); if (!c) return 'Ce n’est pas le coup cherché ici.';
    fleche(c.de, c.a);
    if (c.a === m.a) return maj(avecNoir(c.t)) + ' capture ' + D.TON[m.t] + ' juste après.' + (gain < 0 ? ' Tu perds au change.' : ' Il y a mieux.');
    if (c.prise) return 'Les noirs répondent en capturant ' + D.TON[(J.s.sq[c.a] || { t: 'P' }).t] + '. Cherche un coup plus fort.';
    return gain >= 1 ? 'Ce coup rapporte un peu, mais un autre rapporte plus. Cherche encore !' : 'Ce coup ne gagne rien : les noirs ont le temps de se sauver. Cherche une menace plus forte.';
  }
  function pasMatEnDeux() {      // la réponse des noirs après laquelle il n'y a plus de mat
    var l = E.coups(J.s).filter(function (c) { return !T.peutMater(E.jouer(J.s, c)).length; }), c = l.filter(function (x) { return x.t === 'K'; })[0] || l[0];
    if (!c) return 'Les noirs n’ont plus aucun coup, et leur roi n’est pas en échec : ce serait un pat, partie nulle !';
    fleche(c.de, c.a); return 'Les noirs répondraient ainsi, et tu ne pourrais plus faire mat au coup suivant. Cherche un coup qui ne laisse aucune sortie.';
  }
  function repondreMat(m) {
    J.bloque = true; son.bon(); animer(m.a, 'joie'); parler(J.defi.titre, 'Bien vu ! Les noirs répondent…', 'bien');
    plusTard(function () {
      var r = E.coups(J.s); poser(r[Math.floor(Math.random() * r.length)]); J.m.temps = 1; J.bloque = false; J.conseil = false; majCompteurs();
      parler(J.defi.titre, 'Et maintenant, échec et mat !');
    }, 1500);
  }
  function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }

  function coupSolo(m) {
    var d = J.defi;
    poser(m); J.coups++;
    var k = J.reste.indexOf(m.a);
    if (k >= 0) {
      J.reste.splice(k, 1); son.etoile(); animer(m.a, 'joie');
      var e = J.elEtoiles[m.a]; if (e) { delete J.elEtoiles[m.a]; e.classList.remove('visee'); e.classList.add('prise'); e.style.setProperty('--y', xy(m.a).y - 0.9); setTimeout(function () { if (e.parentNode) e.parentNode.removeChild(e); }, 650); }
    }
    majCompteurs();
    if (m.promo) parler(d.titre, 'Promotion ! Ton pion est devenu ' + D.NOMS[m.promo] + '.', 'bien');
    if (D.butAtteint(d, J.s, J.reste, m)) { J.bloque = true; animer(m.a, 'joie'); plusTard(reussi, 900); return; }
    var bloque = !E.coups(J.s).length, epuise = d.max && J.coups >= d.max;
    if (bloque || epuise) {
      J.bloque = true;
      aideTexte(bloque ? 'Le pion est coincé : il ne peut ni avancer ni capturer. On recommence !' : 'Plus de coups… Il existe un chemin plus court. On recommence !');
      // au deuxième essai manqué, l'indice vient tout seul montrer le premier coup
      plusTard(function () { var e2 = J.erreurs + 1; chargerManche(false); J.erreurs = e2; if (e2 >= 2) montrerIndice(); }, 2800);
      return;
    }
    J.sel = m.a; majCases();   // la pièce reste choisie : on voit tout de suite où elle peut aller
  }

  // ---------- en danger ! ----------
  function noire(t) { return D.NOMS[t] + ' noir' + ('QR'.indexOf(t) >= 0 ? 'e' : ''); }
  function toucherDanger(i) {
    var p = J.s.sq[i]; effacerCalque();
    if (!p) return;
    if (p.c === 'b') { animer(i, 'non'); aideTexte('Celle-ci est une pièce noire. Cherche les pièces blanches en danger.'); assourdir(); return; }
    if (J.trouves.indexOf(i) >= 0) return;
    if (J.cibles.indexOf(i) < 0) {
      J.erreurs++; animer(i, 'non'); assourdir();
      aideTexte(maj(D.NOMS[p.t]) + ' est tranquille : aucune pièce noire ne peut venir sur sa case. Suis le chemin de chaque pièce noire.');
      if (J.erreurs >= 3) plusTard(montrerIndice, 2200);
      return;
    }
    var att = E.attaquants(J.s, i, 'b')[0];
    J.trouves.push(i); majCases(); fleche(att, i); son.bon(); majCompteurs();
    var texte = 'Oui ! ' + maj(noire(J.s.sq[att].t)) + ' peut capturer ' + D.NOMS[p.t] + '.';
    if (J.trouves.length < J.cibles.length) { parler(J.defi.titre, texte + ' Il en reste une autre.', 'bien'); return; }
    // trouvé en touchant un peu tout : une autre position pour être sûr (une seule fois par manche)
    if (J.erreurs >= 2 && !J.rejouees[J.manche]) {
      J.rejouees[J.manche] = 1; J.bloque = true; son.bon();
      parler(J.defi.titre, texte + ' Encore une position pour en être sûr : regarde bien avant de toucher.', 'bien');
      plusTard(function () { J.manches[J.manche] = D.tirer(J.defi)[J.manche]; chargerManche(true); }, 3200);
      return;
    }
    mancheReussie(texte, 2000);
  }

  // ---------- la partie contre l'adversaire ----------
  var NIVEAUX = { 1: 'Le page', 2: 'L’écuyer', 3: 'Le chevalier', 4: 'La grande maîtresse' };
  function penser(niveau, hasard) { return niveau > 3 ? T.penser(J.s, hasard) : E.penser(J.s, niveau, hasard); }
  function majNiveaux() { if (J) Array.prototype.forEach.call($('niveaux').children, function (b) { var n = +b.dataset.niveau, mini = J.defi.mini || 1; b.hidden = n < mini || n > 3 && mini < 2; }); Array.prototype.forEach.call($('niveaux').children, function (b) { b.setAttribute('aria-pressed', String(+b.dataset.niveau === memo.niveau)); }); }
  $('niveaux').addEventListener('click', function (ev) {
    var b = ev.target.closest('button'); if (!b) return;
    memo.niveau = +b.dataset.niveau; garder(); majNiveaux(); son.touche();
    if (J && J.defi.type === 'partie' && !J.fini && J.s.tour === 'w') parler(J.defi.titre, NIVEAUX[memo.niveau] + ' joue les noirs. À toi !');
  });
  function etatPartie() {
    if (J.defi.type === 'partie' && !J.histo.length && J.s.tour === 'w') return 'Tu joues les blancs contre ' + NIVEAUX[memo.niveau].toLowerCase() + '. Choisis sa force, puis joue ton premier coup !';
    if (J.s.tour === 'b') return J.defi.type === 'finale' ? 'Le roi noir cherche une sortie…' : 'L’adversaire réfléchit…';
    return E.enEchec(J.s, 'w') ? 'Échec ! Ton roi est attaqué : sauve-le.' : 'À toi de jouer !';
  }
  function finPartie() {
    var st = E.statut(J.s);
    if (!st && J.rep[E.cle(J.s)] >= 3) st = 'repetition';
    if (!st) return false;
    J.fini = true; J.bloque = true;
    var gagne = st === 'mat' && J.s.tour === 'b', perdu = st === 'mat' && J.s.tour === 'w';
    if (gagne || perdu) son.echec();
    plusTard(function () {
      if (J.defi.type === 'finale') {
        if (gagne) { juger(); reussi('Échec et mat !', 'Tu as enfermé le roi noir en ' + (J.histo.length) + ' coups.'); }
        else { J.erreurs++; carton(st === 'pat' ? 'Pat !' : 'Partie nulle…', st === 'pat' ? 'Le roi noir n’est pas en échec, mais il ne peut plus bouger : personne ne gagne. Laisse-lui toujours une case.' : st === 'nulle' ? 'Le roi noir a pris ta dernière pièce : il n’y a plus de quoi faire mat.' : 'La partie tourne en rond : personne ne gagne. Demande un indice quand tu ne sais plus avancer.', true, null, J.defi.retiens); }
      } else if (gagne) reussi('Échec et mat !', 'Tu as gagné la partie contre ' + NIVEAUX[memo.niveau].toLowerCase() + '. Le royaume est fier de toi !');
      else if (perdu) carton('Échec et mat…', 'Cette fois, ton roi est pris au piège. Chaque partie rend plus fort : tu prends ta revanche ?', true, null,
        'Avant chaque coup, regarde ce que l’adversaire vient de jouer : quelle pièce attaque-t-il ? Ton roi est-il à l’abri ?');
      else reussi('Match nul !', st === 'pat' ? 'C’est un pat : le joueur qui doit jouer n’a plus aucun coup permis, mais son roi n’est pas en échec. Personne ne gagne.' :
        st === 'repetition' ? 'La même position est revenue trois fois : personne ne gagne.' :
        st === 'cinquante' ? 'Cinquante coups de suite sans capture ni coup de pion : la partie est nulle, personne ne gagne.' : 'Il ne reste plus assez de pièces pour faire mat : personne ne gagne.');
    }, 1300);
    return true;
  }
  function noterPosition() { var k = E.cle(J.s); J.rep[k] = (J.rep[k] || 0) + 1; }
  // les coups spéciaux sont nommés quand ils arrivent : c'est là qu'on les apprend
  function special(m, moi) {
    if (m.roque) return moi ? 'Tu as roqué : ton roi est à l’abri et ta tour entre en jeu.' : 'L’adversaire a roqué : son roi se met à l’abri derrière sa tour.';
    if (m.ep) return moi ? 'Prise en passant ! Tu as pris le pion qui venait d’avancer de deux cases.' : 'Prise en passant : ton pion venait d’avancer de deux cases, le pion noir l’a pris comme s’il n’avait avancé que d’une.';
    if (m.promo && !moi) return 'Le pion noir est arrivé au bout : il est promu, il devient ' + D.NOMS[m.promo] + '.';
    return '';
  }
  // faire avancer une réflexion (E.penser, D.chercheur) par petites tranches, sans jamais geler l'écran
  function reflechir(r, ensuite) {
    var partie = J;
    J.pense = r;
    (function tranche() {
      if (J !== partie || J.pense !== r) return;
      if (!r.avancer(6)) { plusTard(tranche, 0); return; }
      J.pense = null; ensuite(r);
    })();
  }
  function coupPartie(m) {
    J.histo.push({ s: J.s, dernier: J.dernier, rep: JSON.parse(JSON.stringify(J.rep)) });
    poser(m); noterPosition(); majCompteurs();
    if (E.enEchec(J.s, 'b')) son.echec();
    if (finPartie()) return;
    J.bloque = true; parler(J.defi.titre, (special(m, true) ? special(m, true) + ' ' : '') + etatPartie());
    plusTard(function () {
      reflechir(J.defi.type === 'finale' ? { avancer: function () { this.coup = T.fuir(J.s); return true; } } : penser(memo.niveau), function (pensee) {
        var r = pensee.coup;
        poser(r); noterPosition(); majCompteurs();
        if (finPartie()) return;
        J.bloque = false;
        var dit = (special(r, false) ? special(r, false) + ' ' : '') + etatPartie();
        if (E.enEchec(J.s, 'w')) { son.echec(); parler(J.defi.titre, dit, 'alerte'); } else parler(J.defi.titre, dit, special(r, false) ? 'bien' : '');
      });
    }, 650);
  }
  $('annuler').addEventListener('click', function () {
    if (!J || !libre() || J.bloque || !J.histo.length) return;
    var h = J.histo.pop(); J.s = h.s; J.dernier = h.dernier; J.rep = h.rep; J.sel = -1; J.pense = null;
    effacerCalque(); majPieces(); majCases(); majCompteurs(); son.pose(); parler(J.defi.titre, 'D’accord, on reprend ce coup. À toi !');
  });

  // ---------- indices ----------
  // doucement : l'enfant a touché « indice ». La première fois, on dit comment chercher ; ensuite, on montre.
  function montrerIndice(doux) {
    if (!J || J.fini) return;
    var d = J.defi, texte = '';
    if (doux === true && !J.bloque && !J.pense && !J.conseil) {
      J.conseil = true;
      if (d.type === 'trouve') texte = D.ALLURE[J.m.cible];
      if (d.type === 'solo') {
        var p = J.s.sq[J.sel >= 0 ? J.sel : J.s.sq.findIndex(function (q) { return q && q.c === 'w'; })];
        texte = D.REGLES[p.t] + (d.max ? ' Compte tes coups dans ta tête avant de jouer.' : d.but === 'promotion' ? ' Suis chaque chemin avec ton doigt.' : ' Regarde les cases marquées : laquelle t’approche d’une étoile ?');
      }
      if (texte) { parler(d.titre, texte, 'bien'); son.touche(); if (age === '4') dire(texte); return; }
    }
    if (d.type === 'trouve') { J.indices++; var b = $('cartes').querySelector('[data-t="' + J.m.cible + '"]'); if (b) b.classList.add('appel'); return; }
    if (J.bloque || J.pense) return;
    J.indices++;
    effacerCalque();
    if (d.type === 'danger') {
      var reste = J.cibles.filter(function (i) { return J.trouves.indexOf(i) < 0; })[0], att = E.attaquants(J.s, reste, 'b')[0];
      anneau(att, true); parler(d.titre, 'Un indice : regarde bien où ' + noire(J.s.sq[att].t) + ' peut aller.', 'bien'); son.touche(); return;
    }
    var pos = J.s;
    function montre(m) {
      if (!m || J.s !== pos || J.bloque || J.fini) return;
      if (J.montre !== pos && d.type !== 'solo') { J.montre = pos;  anneau(m.de, true); animer(m.de, 'joie'); parler(d.titre, 'Un indice : c’est ' + D.NOMS[m.t] + ' qui doit jouer.', 'bien'); }
      else { fleche(m.de, m.a, true); J.sel = m.de; majCases(); parler(d.titre, age === '4' ? 'Regarde la flèche : touche la case au bout !' : 'Un indice : essaie ce coup.', 'bien'); if (age === '4') dire($('texte').textContent); }
      son.touche();
    }
    // les recherches longues (le plus court chemin, le meilleur coup de la partie) avancent par tranches
    if (d.type === 'solo') reflechir(D.chercheur(d, J.s, J.reste, 60000), function (r) {
      if (r.chemin) montre(r.chemin[0]); else if (J.s === pos && !J.bloque) aideTexte('D’ici, le chemin est trop long. Appuie sur Recommencer.', true);
    });
    else if (d.type === 'finale') montre(T.chasser(J.s, J.rep));
    else if (d.type === 'partie') { if (J.s.tour === 'w') reflechir(penser(d.mini ? 4 : 3, function () { return 0; }), function (r) { montre(r.coup); }); }
    else montre(E.coups(J.s).filter(function (c) { return D.juger(typeCoup(), J.s, c, J.m).ok; })[0]);
  }
  $('indice').addEventListener('click', function () { audio(); montrerIndice(true); });
  $('recommencer').addEventListener('click', function () { if (!J || tropTot()) return; audio(); $('voile').hidden = true; chargerManche(false); son.pose(); });

  // ---------- réussir ----------
  function mancheReussie(texte, delai) {
    J.bloque = true; son.bon(); juger();
    parler(J.defi.titre, texte, 'bien');
    plusTard(mancheSuivante, delai || 1700);
  }
  function mancheSuivante() {
    if (J.manche < J.manches.length - 1) { J.manche++; chargerManche(true, true); }
    else reussi();
  }
  function confettis() {
    if (calme) return;
    var f = $('fete'), couleurs = ['#ff6b5a', '#ffc93c', '#7cc4a4', '#6a55b0', '#5aa7e0'], h = '';
    for (var k = 0; k < 30; k++) h += '<i style="left:' + (Math.random() * 100) + '%;background:' + couleurs[k % 5] + ';animation-duration:' + (1.6 + Math.random() * 1.6) + 's;animation-delay:' + (Math.random() * 0.5) + 's"></i>';
    f.innerHTML = h; plusTard(function () { f.innerHTML = ''; }, 3800);
  }
  var FELICITE = ['Bravo !', 'Super !', 'Magnifique !', 'Bien joué !', 'Formidable !'];
  function reussi(titre, texte) {
    var i = J.i, d = J.defi, dernier = i === D[age].length - 1, adresse = '';
    J.fini = true; if (d.type === 'solo') juger();
    memo.fait[age][i] = 1;
    // une étape entière réussie : un paquet de cartes, une seule fois
    D.etapes[age].forEach(function (e, k) {
      if (i < e.de || i > e.a || memo.etapes[age + '-' + k]) return;
      for (var j = e.de; j <= e.a; j++) if (!memo.fait[age][j]) return;
      memo.etapes[age + '-' + k] = 1;
      try { if (window.Paquet && typeof window.Paquet.donner === 'function') adresse = window.Paquet.donner(age === '4' ? '4' : '7', 'echecs-' + age + '-etape-' + (k + 1)) || ''; } catch (err) { adresse = ''; }
    });
    garder();
    if (!titre) {
      titre = dernier ? 'Le royaume est à toi !' : FELICITE[i % FELICITE.length];
      texte = d.type === 'trouve' ? 'Tu reconnais les pièces du royaume.' :
        d.type === 'solo' && d.but === 'etoiles' ? 'Toutes les étoiles sont ramassées' + (d.max ? ' en ' + J.coups + ' coups.' : ' !') :
        d.type === 'solo' && d.but === 'promotion' ? 'Ton pion a traversé tout le plateau : il est promu !' :
        d.type === 'solo' ? 'Tout est capturé en ' + J.coups + ' coups.' :
        d.type === 'mat' ? 'Échec et mat en un seul coup !' :
        d.type === 'mat2' ? 'Échec et mat en deux coups, sans laisser une seule sortie !' :
        d.type === 'special' ? 'Tu connais un coup spécial de plus.' :
        d.type === 'tactique' ? 'Trois positions, trois fois le coup le plus fort !' :
        d.type === 'danger' ? 'Tu sais voir quand une pièce est en danger.' :
        d.type === 'gratuit' ? 'Tu sais reconnaître une pièce protégée.' :
        d.type === 'echec' ? 'Tu sais mettre le roi en échec.' : 'Tu sais sauver ton roi de trois façons.';
    }
    if (dernier && d.type !== 'partie') texte += ' Tu as fini tous les défis !';
    carton(titre, texte, false, adresse, d.retiens);
  }
  function carton(titre, texte, revanche, adresse, retiens) {
    var dernier = J.i === D[age].length - 1;
    $('bravo').classList.toggle('revanche', !!revanche);
    $('bravoTitre').textContent = insecable(titre); $('bravoTexte').textContent = insecable(texte);
    // ce que le défi laisse : une phrase à retenir
    $('retiens').hidden = !retiens; $('retiensTexte').textContent = insecable(retiens || '');
    var p = $('paquet'); p.hidden = !adresse; if (adresse) p.href = adresse; else p.removeAttribute('href');
    $('suivant').hidden = dernier || !!revanche;
    $('refaire').classList.toggle('grand', !!revanche);
    $('refaire').querySelector('.mot').textContent = revanche ? 'Revanche' : d2(J.defi.type);
    $('voile').hidden = false; tEcran = Date.now();
    if (revanche) son.doute(); else { son.fete(); confettis(); }
    texteCarton = titre + ' ' + texte + (retiens ? ' ' + retiens : '') + (age !== '4' ? '' : adresse ? ' Touche les cartes pour ouvrir ton paquet !' : dernier ? '' : ' Touche la flèche pour continuer.');
    if (age === '4') dire(texteCarton, J.defi.type === 'trouve');
    var cible = revanche || dernier ? $('refaire') : $('suivant'); try { cible.focus({ preventScroll: true }); } catch (e) { /* rien */ }
  }
  function d2(type) { return type === 'partie' ? 'Rejouer' : 'Refaire'; }
  $('suivant').addEventListener('click', function () { if (!J || tropTot()) return; audio(); lancer(J.i + 1, 'suite'); });
  $('refaire').addEventListener('click', function () { if (!J || tropTot()) return; audio(); lancer(J.i, 'suite'); });
  $('versCarte').addEventListener('click', function () { if (!tropTot()) allerCarte(); });

  // ---------- boutons de la barre, accueil ----------
  function majSon() { var b = $('son'); b.setAttribute('aria-pressed', String(!memo.son)); b.setAttribute('aria-label', memo.son ? 'Couper le son' : 'Remettre le son'); majRedire(); }
  $('son').addEventListener('click', function () { memo.son = !memo.son; garder(); majSon(); if (memo.son) { audio(); son.bon(); } else taire(); });
  $('redire').addEventListener('click', function () { 
    audio();
    var bulle = $('texte').textContent;
    dire(!J ? texteEcran() : !$('voile').hidden ? texteCarton : !$('promo').hidden ? 'Choisis ce que devient ton pion.' : libre() || J.bloque ? bulle : consigne().voix + ($('bulle').className ? ' ' + bulle : ''));
  });
  $('maison').addEventListener('click', function () { allerCarte(); });
  $('changer').addEventListener('click', function () { if (!tropTot()) reculer('carte', function () { montrer('accueil'); }); });
  $('etapes').addEventListener('click', function (ev) { var b = ev.target.closest('.pas'); if (b && !b.disabled && !tropTot()) { audio(); lancer(+b.dataset.defi, 'entre'); } });
  Array.prototype.forEach.call(document.querySelectorAll('.age'), function (b) { b.addEventListener('click', function () { if (tropTot()) return; audio(); son.touche(); choisirAge(choisirPorte(+b.dataset.age)); }); });
  [['plusFacile', -1], ['plusDifficile', 1]].forEach(function (x) { $(x[0]).addEventListener('click', function () { var s = SERIES[SERIES.indexOf(+age) + x[1]]; if (!s || tropTot()) return; audio(); son.touche(); age = String(s); document.body.dataset.age = age; dessinerCarte(); montrer('carte'); noter({ ecran: 'carte', age: age }, true); }); });
  document.querySelector('[data-portrait="4"]').innerHTML = P.svg('R', 'w') + P.svg('K', 'w') + P.svg('B', 'w');
  document.querySelector('[data-portrait="7"]').innerHTML = P.svg('N', 'w') + P.svg('Q', 'b') + P.svg('P', 'w');
  window.addEventListener('pagehide', taire);
  // onglet caché, tablette en veille : la voix se tait
  document.addEventListener('visibilitychange', function () { if (document.hidden) taire(); });
  document.addEventListener('visibilitychange', function () { if (document.hidden) { if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume(); });   // onglet caché : le son se ferme ; au retour, il se rouvre
  majSon();
  // au chargement : l'écran de l'entrée d'historique en cours (page rechargée en plein jeu), sinon l'accueil
  var depart = etatHisto();
  if (depart && depart.ecran && depart.ecran !== 'accueil') afficher(depart); else { noter({ ecran: 'accueil' }, true); montrer('accueil'); }
  tEcran = 0; pret = true;

  // pour les essais automatiques : lire l'état du jeu sans rien changer
  window.RoyaumeEchecs = { etat: function () { return J; }, age: function () { return age; }, memo: function () { return memo; },
    // poser une position (notation FEN) pendant la grande partie, pour essayer une fin de partie précise
    position: function (fen) { if (!J || !libre()) return; chargerManche(false); J.s = J.depart = J.debut = E.depuisFEN(fen); dessinerPlateau(); majCases(); majCompteurs(); redire(false); } };
})();
