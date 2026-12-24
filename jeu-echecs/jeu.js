// Le royaume des échecs : l'accueil, le chemin des défis, le plateau (toucher la pièce puis la case, ou glisser),
// les aides quand un coup n'est pas permis, la voix, les sons, et la partie contre l'adversaire.
// Les règles viennent de moteur.js, les défis de defis.js et grands.js, les calculs de calcul.js, les dessins de pieces.js. La progression est gardée dans localStorage.
// Avec un joueur, le royaume suit son âge exact : tout petits défis à 3 ans, grands défis de 9 à 12 ans (grands.js).
(function () {
  'use strict';
  var E = window.Echecs, D = window.Defis, P = window.Pieces, C = window.Calcul;
  function $(id) { return document.getElementById(id); }
  var CLE = 'echecs-royaume';
  // la sauvegarde est relue champ par champ : un fichier abîmé ou d'une autre version ne casse rien, on garde ce qui est lisible
  function relire(lu) {
    var m = { son: true, fait: { 3: {}, 4: {}, 7: {}, 9: {} }, etapes: {}, niveau: 1 };
    if (!lu || typeof lu !== 'object' || Array.isArray(lu)) return m;
    m.son = lu.son !== false && lu.son !== 0;
    [3, 4, 7, 9].forEach(function (a) {
      var f = lu.fait && lu.fait[a];
      if (f && typeof f === 'object') for (var i = 0; i < D[a].length; i++) if (f[i]) m.fait[a][i] = 1;
      D.etapes[a].forEach(function (_, k) { if (lu.etapes && typeof lu.etapes === 'object' && lu.etapes[a + '-' + k]) m.etapes[a + '-' + k] = 1; });
    });
    if (lu.niveau === 2 || lu.niveau === 3) m.niveau = lu.niveau;
    return m;
  }
  var memo = relire(null);
  try { memo = relire(JSON.parse(localStorage.getItem(CLE) || 'null')); } catch (e) { /* pas de mémoire, ou illisible : on joue quand même */ }
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* rien */ } }
  var calme = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  var age = null, J = null, minuteries = [];
  // ---------- l'âge exact du joueur, quand il y en a un ----------
  // age : la page de défis ouverte ('3', '4', '7' ou '9') ; porte : celle des deux portes de l'accueil où elle se trouve
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function petit() { return age === '3' || age === '4'; }   // on ne lit pas encore : tout est dit
  function porte() { return petit() ? '4' : '7'; }
  function grands() { return !!joueur() && (cran() >= 8.8 || Object.keys(memo.fait[9]).length > 0 || D[7].every(function (_, i) { return memo.fait[7][i]; })); }
  function page(a) { return a === '4' && joueur() && cran() < 4 ? '3' : a === '7' && grands() ? '9' : a; }
  function avance() { return joueur() ? JR.avance(D.ages[age]) : 0; }
  function prochain() {   // le premier défi pas encore réussi, à partir de ceux qui conviennent au joueur
    var n = D[age].length, d = avance(), k;
    for (k = 0; k < n; k++) if (!memo.fait[age][(d + k) % n]) return (d + k) % n;
    return -1;
  }
  function poserAge(a) { age = String(a); document.body.dataset.age = porte(); document.body.dataset.palier = age; }
  // chaque manche d'un défi pas encore réussi dit au suivi si elle était facile ou non
  function noterManche(juste) { if (joueur() && J && !memo.fait[age][J.i]) JR.resultat(juste); }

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
      var toutes = speechSynthesis.getVoices() || [], v = toutes.filter(function (x) { return /^fr/i.test(x.lang); });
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
    if (ecran !== 'jeu') { oublier(); taire(); lacherTout(); J = null; $('fete').innerHTML = ''; if (pret && (ecran === 'accueil' || petit())) dire(texteEcran()); }
  }
  // à 4 ans on ne lit pas : le chemin et l'accueil disent aussi quoi toucher (pas avant le premier toucher : le navigateur le refuse)
  var pret = false, texteCarton = '';
  function texteEcran() {
    if (document.body.dataset.ecran === 'accueil') return joueur() ? 'Le royaume des échecs ! Touche l’image avec la tour et le roi, ou l’image avec le cheval.' : 'Le royaume des échecs ! Tu as quatre ans ? Touche l’image avec la tour et le roi. Tu as sept ans ? Touche l’image avec le cheval.';
    var i = prochain();
    return i >= 0 ? 'Voici le chemin du royaume. Touche le rond qui bouge : c’est le défi ' + (i + 1) + ' !' : 'Tous les défis sont réussis ! Touche celui que tu veux refaire.';
  }
  function ouvert(i) { return i <= avance() || memo.fait[age][i] || memo.fait[age][i - 1]; }
  function dessinerCarte() {
    var suite = prochain(), a = $('autres');
    a.hidden = !(age === '9' || age === '7' && grands()); a.textContent = age === '9' ? 'Premiers défis' : 'Grands défis';
    $('changer').textContent = joueur() ? 'Accueil' : 'Changer d’âge';
    $('etapes').innerHTML = D.etapes[age].map(function (e, k) {
      var pas = '', finie = true;
      for (var i = e.de; i <= e.a; i++) {
        var f = memo.fait[age][i]; if (!f) finie = false;
        pas += '<li><button type="button" class="pas' + (f ? ' fait' : '') + (i === suite ? ' prochain' : '') + '" data-defi="' + i + '"' + (ouvert(i) ? '' : ' disabled') +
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
    if (e && ({ 3: joueur(), 4: 1, 7: 1, 9: grands() })[e.age] && (e.ecran === 'carte' || e.ecran === 'jeu')) {
      poserAge(e.age);
      if (e.ecran === 'jeu' && D[age][e.i] && ouvert(e.i)) { lancer(e.i); return; }
      dessinerCarte(); montrer('carte'); return;
    }
    montrer('accueil');
  }
  window.addEventListener('popstate', function (ev) { afficher(ev.state); });
  function allerCarte() { reculer('jeu', function () { dessinerCarte(); montrer('carte'); }); }
  function choisirAge(a) { poserAge(page(String(a))); dessinerCarte(); montrer('carte'); noter({ ecran: 'carte', age: age }); }

  // ---------- le texte du guide ----------
  function insecable(t) { return (t || '').replace(/ ([!?:;»…])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function parler(titre, texte, classe) {
    $('titre').textContent = insecable(titre); $('texte').textContent = insecable(texte);
    var b = $('bulle'); b.className = ''; if (classe) { void b.offsetWidth; b.className = classe; }
  }
  function consigne() {   // { titre, texte (affiché), voix (lu) }
    var d = J.defi;
    if (d.type === 'trouve') { var n = D.nomCarte(d, J.m.cible); return { titre: d.titre, texte: 'Où est ' + n + ' ?', voix: 'Touche ' + n + '.' }; }
    if (petit()) { var ph = age === '3' ? [d.dit] : d.dit.split('. '); return { titre: d.titre, texte: ph[ph.length - 1], voix: d.dit }; }
    var t = D.texte(d, J.depart, J.m); if (J.etape) t = d.type === 'mat2' ? 'Et maintenant, fais mat !' : 'La récolte ! Capture la pièce qui n’a pas pu s’échapper.'; return { titre: d.titre, texte: t, voix: t };
  }
  function redire(avecVoix, suite) {
    var c = consigne();
    if (J.defi.type === 'partie') c.texte = etatPartie();
    parler(c.titre, c.texte);
    if (avecVoix) dire(c.voix, suite);
  }

  // ---------- le plateau ----------
  function xy(i) { return { x: i % J.s.w, y: Math.floor(i / J.s.w) }; }
  function caseEl(i) { return plateau.children[i]; }
  function dessinerPlateau() {
    var s = J.s, n = s.w, h = '';
    plateau.style.setProperty('--n', n); plateau.classList.toggle('noms', J.defi.type === 'case' || J.defi.type === 'coup');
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
    var max = J.max || d.max;
    if (d.type === 'echange') h += '<span class="valeurs">' + ['P', 'N', 'B', 'R', 'Q'].map(function (t) { return '<i aria-label="' + D.NOMS[t] + '\u00a0: ' + C.POINTS[t] + '">' + P.svg(t, 'b') + '<b>' + C.POINTS[t] + '</b></i>'; }).join('') + '</span>';
    if (d.type === 'case') h += '<span class="jauge">' + D.nomCase(J.s, J.m.cible) + '</span>';
    if (d.type === 'coup') h += '<span class="jauge">' + J.m.ecrit + '</span>';
    if (max) h += '<span class="jauge' + (J.coups >= max - 1 ? ' limite' : '') + '">Coups\u00a0: ' + J.coups + '\u00a0/\u00a0' + max + '</span>';
    if (d.type === 'danger') h += '<span class="jauge">Trouvées\u00a0: ' + J.trouves.length + '\u00a0/\u00a0' + J.cibles.length + '</span>';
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
    $('niveaux').hidden = !partie; $('annuler').hidden = !partie;
    $('recommencer').querySelector('.mot').textContent = partie ? 'Rejouer' : 'Recommencer';
    majNiveaux();
    chargerManche(true);
  }
  function chargerManche(avecVoix, suite) {
    oublier(); lacherTout();
    var d = J.defi;
    J.m = J.manches[J.manche];
    J.sel = -1; J.coups = 0; J.erreurs = 0; J.indices = 0; J.bloque = false; J.dernier = null; J.fini = false; J.histo = []; J.rep = {};
    J.sourd = 0; J.agite = 0; J.pense = null; J.conseil = false; J.montre = null; J.etape = 0; J.max = 0;
    $('cartes').hidden = d.type !== 'trouve'; $('cadre').hidden = d.type === 'trouve';
    $('indice').hidden = false; $('reponses').hidden = !D.reponses[d.type];
    majNum();
    if (d.type === 'trouve') { J.s = null; dessinerCartes(); $('compteurs').innerHTML = ''; redire(avecVoix || petit(), suite); return; }
    J.s = D.depuis(d, J.m); J.depart = J.debut = J.s; J.reste = J.s.etoiles.slice();
    if (d.type === 'danger') { J.cibles = D.enDanger(J.s); J.trouves = []; } else J.trouves = null;
    if (d.type === 'finale') J.max = D.limite(J.s);
    if (D.reponses[d.type]) $('reponses').innerHTML = D.reponses[d.type].map(function (r, k) { return '<button type="button" data-r="' + k + '">' + r[1] + '</button>'; }).join('');
    if (d.type === 'partie') noterPosition();   // la position de départ compte dans les répétitions
    dessinerPlateau(); majCases(); majCompteurs();
    redire(petit() && avecVoix !== false, suite);
    // s'il n'y a qu'une pièce à jouer, elle est déjà choisie : les cases possibles se voient tout de suite
    var miennes = []; J.s.sq.forEach(function (p, k) { if (p && p.c === 'w') miennes.push(k); });
    if (d.type === 'solo' && miennes.length === 1) { J.sel = miennes[0]; majCases(); }
  }

  // ---------- un enfant qui tape partout ne doit pas gagner ----------
  // Après une erreur expliquée, le plateau reste sourd un instant (le temps de lire ou d'écouter). Trois touchers pendant
  // ce temps-là, c'est du tapotage : « Doucement ! », et la manche repart de zéro. (Pas dans la vraie partie.)
  function assourdir(ms) { if (J.defi.type !== 'partie') J.sourd = Date.now() + (ms || (petit() ? 1200 : 900)); }
  function sourd() {
    if (!J.sourd || Date.now() >= J.sourd) return false;
    if (++J.agite >= 3) doucement();
    return true;
  }
  function doucement() {
    J.agite = 0; J.sourd = 0; J.bloque = true; lacherTout(); effacerCalque();
    var texte = 'Doucement ! Regarde bien avant de toucher. On recommence.';
    parler(J.defi.titre, texte, 'alerte'); son.doute(); if (petit()) dire(texte);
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
    c.innerHTML = J.m.choix.map(function (t) { return '<button type="button" data-t="' + t + '" aria-label="' + D.nomCarte(J.defi, t) + '">' + P.svg(t.toUpperCase(), t === t.toUpperCase() ? 'w' : 'b') + '</button>'; }).join('');
  }
  $('cartes').addEventListener('click', function (ev) {
    var b = ev.target.closest('button'); if (!b || !J || J.bloque || tropTot() || sourd()) return;
    var m = J.m, t = b.dataset.t;
    Array.prototype.forEach.call($('cartes').children, function (x) { x.classList.remove('appel', 'non'); });
    if (t === m.cible) {
      b.classList.add('oui'); son.bon(); J.bloque = true;
      var nom = D.nomCarte(J.defi, t); parler(J.defi.titre, 'Oui, c’est ' + nom + ' !', 'bien'); dire('Oui ! C’est ' + nom + '.');
      plusTard(mancheSuivante, 1500);
    } else {
      void b.offsetWidth; b.classList.add('non'); son.doute(); J.erreurs++;
      // une pièce confondue revient une fois de plus à la fin (trois rappels au plus) : c'est elle qu'il faut revoir
      if (!m.rate && J.rappels < (age === '3' ? 1 : 3)) { m.rate = true; J.rappels++; J.manches.push(D.cartes(J.defi, m.cible)); majNum(); }
      var texte = 'Ça, c’est ' + D.nomCarte(J.defi, t) + '. ' + D.allureCarte(J.defi, m.cible);   // on dit à quoi reconnaître la pièce cherchée
      parler(J.defi.titre, texte, 'alerte'); dire(texte); assourdir(1500);
      if (J.erreurs >= (age === '3' ? 1 : 2)) montrerIndice();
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
    if (J.defi.type === 'case') { toucherCase(i); return; }
    if (J.defi.type === 'cloue') { toucherCloue(i); return; }
    if (D.reponses[J.defi.type]) { aideTexte('Ici, on ne joue pas de coup : observe, puis touche ta réponse.', true); return; }
    if (p && p.c === 'w' && J.s.tour === 'w') {
      var deja = J.sel === i;
      choisir(i);
      glisse = { i: i, x: ev.clientX, y: ev.clientY, actif: false, el: J.el[p.id], id: ev.pointerId, deja: deja, survol: -1 };
      try { plateau.setPointerCapture(ev.pointerId); } catch (e) { /* rien */ }
    } else if (J.sel >= 0) tenter(J.sel, i);
    else if (p && p.c === 'b') { animer(i, 'non'); aideTexte('Ce sont les pièces foncées, les noires. Toi, tu joues les blanches.'); assourdir(); }
    else if (p && p.c === 'x') { animer(i, 'non'); aideTexte('C’est un rocher : personne ne peut aller dessus.'); assourdir(); }
    else { aideTexte(petit() ? 'Touche d’abord ta pièce, puis la case où elle va.' : 'Choisis d’abord une de tes pièces.', true); assourdir(600); }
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
    if (J.defi.type === 'finale') m = m.filter(function (c) { return !c.promo || c.promo === 'Q'; });   // en finale, on prend la dame
    if (m.length > 1) { demanderPromo(m); return; }
    jouerCoup(m[0]);
  }
  function demanderPromo(coups) {
    J.bloque = true;
    $('promoChoix').innerHTML = coups.map(function (m, k) { return '<button type="button" data-k="' + k + '" aria-label="' + D.NOMS[m.promo] + '">' + P.svg(m.promo, 'w') + '</button>'; }).join('');
    $('promo').hidden = false; J.promo = coups; J.tPromo = Date.now();
    if (petit()) dire('Choisis ce que devient ton pion.');
  }
  $('promoChoix').addEventListener('click', function (ev) {
    var b = ev.target.closest('button'); if (!b || !J || !J.promo || Date.now() - J.tPromo < 320) return;
    var m = J.promo[+b.dataset.k]; J.promo = null; $('promo').hidden = true; J.bloque = false;
    jouerCoup(m);
  });

  // ---------- les aides : pourquoi ce coup n'est pas permis ----------
  function aideTexte(texte, sansSon) {
    parler(J.defi.titre, texte, 'alerte'); if (!sansSon) son.doute();
    if (petit()) dire(texte);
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
    if (J.defi.type === 'solo' && J.erreurs % (age === '3' ? 1 : 3) === 0) plusTard(montrerIndice, 1500);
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
    if (d.type === 'partie') return coupPartie(m);
    if (GRANDS[d.type]) return coupGrand(m);
    var verdict = D.juger(d.type, J.s, m), avant = poser(m);
    if (verdict.ok) {
      var texte = d.type === 'gratuit' ? 'Bien vu : personne ne protégeait cette pièce.' :
        d.type === 'echec' ? 'Échec au roi !' :
        d.type === 'mat' ? 'Échec et mat ! Le roi noir ne peut plus se sauver.' :
        verdict.comment === 'fuite' ? 'Bien joué : ton roi s’est enfui.' : verdict.comment === 'capture' ? 'Bien joué : tu as capturé l’attaquant.' : 'Bien joué : ta pièce fait barrage.';
      if (d.type === 'mat' || d.type === 'echec') son.echec();
      animer(m.a, 'joie');
      mancheReussie(texte);
      return;
    }
    // pas le bon coup : on montre pourquoi, puis la pièce revient
    J.bloque = true; J.erreurs++;
    var explication;
    if (verdict.raison === 'pasprise') explication = 'Ce coup ne capture rien. Ici, il faut capturer une pièce noire : celle que personne ne protège.';
    else if (verdict.raison === 'protegee') {
      fleche(verdict.par[0], m.a); anneau(verdict.par[0]);
      explication = 'Attention : cette pièce est protégée. ' + maj(D.NOMS[J.s.sq[verdict.par[0]].t]) + ' te capturerait juste après.';
    } else if (verdict.raison === 'pasechec') explication = (d.type === 'mat' ? 'Pour un mat, il faut d’abord un échec. ' : 'Ce n’est pas un échec. ') + 'De là, ' + D.NOMS[m.promo || m.t] + ' n’attaque pas le roi noir. ' + D.REGLES[m.promo || m.t];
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
    }, verdict.raison === 'pasechec' ? 4200 : 3000);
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
    if (D.butAtteint(d, J.s, J.reste, m)) { J.bloque = true; animer(m.a, 'joie'); noterManche(!J.erreurs); plusTard(reussi, 900); return; }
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

  // ---------- les grands défis (grands.js) ----------
  var GRANDS = { 'case': 1, coup: 1, verdict: 1, echange: 1, piege: 1, cloue: 1, course: 1, finale: 1, mat2: 1 };
  var FIERTE = { 'case': 'Tu sais trouver n’importe quelle case d’après son nom.', coup: 'Tu sais lire les coups comme dans un livre d’échecs.', verdict: 'Tu ne confonds plus l’échec, le mat et le pat.',
    echange: 'Tu sais compter un échange avant de le jouer.', piege: { fourchette: 'Tes fourchettes sont redoutables.', clouage: 'Tu sais clouer une pièce devant son roi.', decouverte: 'Tu sais donner un échec à la découverte.' },
    cloue: 'Tu repères une pièce clouée d’un coup d’œil.', course: 'Tu connais la règle du carré.', finale: { promo: 'Ton roi sait accompagner un pion jusqu’au bout.', mat: 'Tu sais gagner avec une dame et un roi.' }, mat2: 'Tu sais prévoir la réponse des noirs.' };
  function dessiner(x) { (x.fleches || []).forEach(function (f) { fleche(f[0], f[1]); }); (x.anneaux || []).forEach(function (i) { anneau(i); }); }
  function lecture(t) { return 1900 + t.length * 32; }   // le temps de lire une explication
  function montrerCarre(entre) {
    var c = D.carre(J.s);
    $('calque').insertAdjacentHTML('afterbegin', '<rect class="carre' + (entre ? ' entre' : '') + '" x="' + (c.x + 0.04) + '" y="0.04" width="' + (c.l - 0.08) + '" height="' + (c.h - 0.08) + '" rx=".12"/>');
  }
  function toucherCase(i) {
    effacerCalque();
    if (i === J.m.cible) { J.trouves = [i]; majCases(); mancheReussie('Oui, c’est la case ' + D.nomCase(J.s, i) + '.', 1500); return; }
    J.erreurs++; anneau(i); aideTexte(D.pourquoiCase(J.s, i, J.m.cible)); assourdir();
    if (J.erreurs >= 3) plusTard(montrerIndice, 2600);
  }
  function toucherCloue(i) {
    var c = C.clouees(J.s, 'b')[0], p = J.s.sq[i], x;
    effacerCalque();
    if (!p) return;
    if (i === c.i) {
      J.trouves = [i]; majCases(); fleche(c.par, i); anneau(E.roi(J.s, 'b'));
      mancheReussie('Oui ! Si ' + noire(p.t) + ' partait, ' + D.NOMS[J.s.sq[c.par].t] + ' blanc' + ('QR'.indexOf(J.s.sq[c.par].t) >= 0 ? 'he' : '') + ' attaquerait le roi.', 3000); return;
    }
    J.erreurs++; animer(i, 'non'); x = D.pourquoiCloue(J.s, i); dessiner(x); aideTexte(x.texte); assourdir(1500);
    if (J.erreurs >= 3) plusTard(montrerIndice, 3600);
  }
  $('reponses').addEventListener('click', function (ev) {
    var b = ev.target.closest('button'); if (!b || b.disabled || !J || J.bloque || J.fini || tropTot() || sourd()) return;
    var d = J.defi, r = D.reponses[d.type][+b.dataset.r][0], bon = D.bonneReponse(d, J.s), coup;
    effacerCalque(); audio();
    if (r === bon) {
      b.classList.add('oui'); Array.prototype.forEach.call($('reponses').children, function (x) { x.disabled = true; });
      if (d.type === 'course') montrerCarre(!bon);
      var t = D.finReponse(d, J.s); mancheReussie(t, lecture(t)); return;
    }
    J.erreurs++; b.disabled = true;
    if (d.type === 'course') montrerCarre(bon === false);
    else if (r === 'mat' && bon === 'echec') { coup = E.coups(J.s)[0]; fleche(coup.de, coup.a); }
    else if (r === 'pat' || r === 'echec' && bon === 'mat') fleche(E.attaquants(J.s, E.roi(J.s, 'b'), 'w')[0], E.roi(J.s, 'b'));
    aideTexte(D.pourquoiReponse(d, J.s, r)); assourdir(1200);
  });
  function coupGrand(m) {
    var d = J.defi, avant = J.s, etape = J.etape, x, t, gain;
    if (!D.estBon(d, avant, m, J.m, etape)) {
      x = D.pourquoi(d, avant, m, J.m, etape); J.bloque = true; J.erreurs++; poser(m); dessiner(x); aideTexte(x.texte);
      plusTard(function () {
        J.s = avant; J.dernier = null; J.bloque = false; majPieces(); majCases(); effacerCalque();
        if (J.erreurs >= 3 && !J.indices) montrerIndice();
      }, lecture(x.texte));
      return;
    }
    if (d.type === 'coup') { poser(m); animer(m.a, 'joie'); mancheReussie('Oui, c’est ' + J.m.ecrit + ' !', 1500); return; }
    if (d.type === 'echange') {
      gain = C.meilleurs(avant, 0)[0].g; poser(m); animer(m.a, 'joie');
      t = 'Oui ! Tout compté, tu gagnes ' + gain + ' point' + (gain > 1 ? 's' : '') + '.'; mancheReussie(t, 2400); return;
    }
    if (d.type === 'finale') { coupFinale(m); return; }
    if (etape) {   // la récolte, ou le mat
      poser(m); animer(m.a, 'joie');
      if (d.type === 'mat2') { son.echec(); mancheReussie('Échec et mat en deux coups !', 2200); }
      else { t = 'Bien joué : ' + D.NOMS[avant.sq[m.a].t] + ' est à toi.'; mancheReussie(t, 2000); }
      return;
    }
    // le premier coup est trouvé : les noirs répondent, puis on termine
    x = d.type === 'piege' ? D.bravoPiege(d, avant, m) : { texte: 'Oui ! Les noirs ont encore ' + (E.coups(E.jouer(avant, m)).length > 1 ? 'des réponses, mais aucune ne les sauve.' : 'une réponse, mais elle ne les sauve pas.') };
    J.bloque = true; poser(m); animer(m.a, 'joie'); dessiner(x); son.bon(); parler(d.titre, x.texte, 'bien');
    plusTard(function () {
      effacerCalque(); poser(d.type === 'piege' ? C.reponse(J.s, 1) : E.coups(J.s)[0]);
      J.etape = 1; J.bloque = false; J.conseil = false; J.montre = null; redire(false);
    }, lecture(x.texte));
  }
  function coupFinale(m) {
    var d = J.defi;
    poser(m); J.coups++; majCompteurs();
    if (m.promo) { animer(m.a, 'joie'); mancheReussie('Promotion ! Ton pion est devenu une dame : la partie est gagnée.', 2600); return; }
    if (E.statut(J.s) === 'mat') { son.echec(); animer(m.a, 'joie'); mancheReussie('Échec et mat en ' + J.coups + ' coups !', 2200); return; }
    J.bloque = true;
    if (J.coups >= J.max) {
      aideTexte('Plus de coups… Il existe un chemin plus court. On recommence !');
      plusTard(function () { var e = J.erreurs + 1; chargerManche(false); J.erreurs = e; if (e >= 2) montrerIndice(); }, 2800);
      return;
    }
    plusTard(function () { poser(C.defend(J.s)); J.bloque = false; J.montre = null; parler(d.titre, d.but === 'mat' ? 'Le roi noir se sauve. À toi !' : 'Le roi noir résiste. À toi !'); }, 700);
  }

  // ---------- la partie contre l'adversaire ----------
  var NIVEAUX = { 1: 'Le page', 2: 'L’écuyer', 3: 'Le chevalier' };
  function majNiveaux() { Array.prototype.forEach.call($('niveaux').children, function (b) { b.setAttribute('aria-pressed', String(+b.dataset.niveau === memo.niveau)); }); }
  $('niveaux').addEventListener('click', function (ev) {
    var b = ev.target.closest('button'); if (!b) return;
    memo.niveau = +b.dataset.niveau; garder(); majNiveaux(); son.touche();
    if (J && J.defi.type === 'partie' && !J.fini && J.s.tour === 'w') parler(J.defi.titre, NIVEAUX[memo.niveau] + ' joue les noirs. À toi !');
  });
  function etatPartie() {
    if (!J.histo.length && J.s.tour === 'w') return 'Tu joues les blancs contre ' + NIVEAUX[memo.niveau].toLowerCase() + '. Choisis sa force, puis joue ton premier coup !';
    if (J.s.tour === 'b') return 'L’adversaire réfléchit…';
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
      if (gagne) noterManche(true);
      if (gagne) reussi('Échec et mat !', 'Tu as gagné la partie contre ' + NIVEAUX[memo.niveau].toLowerCase() + '. Le royaume est fier de toi !');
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
      reflechir(E.penser(J.s, memo.niveau), function (pensee) {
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
    if (!J || J.defi.type !== 'partie' || J.bloque || !J.histo.length) return;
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
      if (d.type === 'trouve') texte = D.allureCarte(d, J.m.cible);
      if (d.type === 'solo') {
        var p = J.s.sq[J.sel >= 0 ? J.sel : J.s.sq.findIndex(function (q) { return q && q.c === 'w'; })];
        texte = D.REGLES[p.t] + (d.max ? ' Compte tes coups dans ta tête avant de jouer.' : d.but === 'promotion' ? ' Suis chaque chemin avec ton doigt.' : age === '3' ? ' Touche un rond ou une étoile !' : ' Regarde les cases marquées : laquelle t’approche d’une étoile ?');
      }
      if (GRANDS[d.type] && !J.etape) texte = D.motConseil(d);
      if (texte) { parler(d.titre, texte, 'bien'); son.touche(); if (petit()) dire(texte); return; }
    }
    if (d.type === 'trouve') { J.indices++; var b = $('cartes').querySelector('[data-t="' + J.m.cible + '"]'); if (b) b.classList.add('appel'); return; }
    if (J.bloque || J.pense) return;
    J.indices++;
    effacerCalque();
    if (d.type === 'danger') {
      var reste = J.cibles.filter(function (i) { return J.trouves.indexOf(i) < 0; })[0], att = E.attaquants(J.s, reste, 'b')[0];
      anneau(att, true); parler(d.titre, 'Un indice : regarde bien où ' + noire(J.s.sq[att].t) + ' peut aller.', 'bien'); son.touche(); return;
    }
    if (d.type === 'case') { var col = J.m.cible % 8; for (var y = 0; y < 8; y++) caseEl(y * 8 + col).classList.add('rayon'); parler(d.titre, 'Un indice : la case est dans cette colonne, la colonne ' + 'abcdefgh'.charAt(col) + '.', 'bien'); son.touche(); return; }
    if (d.type === 'cloue') { anneau(C.clouees(J.s, 'b')[0].par, true); parler(d.titre, 'Un indice : suis la ligne de cette pièce blanche jusqu’au roi noir.', 'bien'); son.touche(); return; }
    if (d.type === 'verdict') { var roiN = E.roi(J.s, 'b'), atk = E.attaquants(J.s, roiN, 'w')[0]; anneau(roiN, true); if (atk != null) fleche(atk, roiN); parler(d.titre, atk != null ? 'Un indice : une pièce blanche attaque le roi noir. Peut-il encore se sauver ?' : 'Un indice : aucune pièce blanche n’attaque le roi noir. Les noirs ont-ils un coup permis ?', 'bien'); son.touche(); return; }
    if (d.type === 'course') { montrerCarre(); parler(d.titre, 'Un indice : voici le carré du pion' + (J.s.tour === 'w' ? ', après son premier pas.' : '.') + ' Le roi noir y est-il, ou peut-il y entrer en un seul pas ?', 'bien'); son.touche(); return; }
    var pos = J.s;
    function montre(m) {
      if (!m || J.s !== pos || J.bloque || J.fini) return;
      if (J.montre !== pos && d.type !== 'solo') { J.montre = pos;  anneau(m.de, true); animer(m.de, 'joie'); parler(d.titre, 'Un indice : c’est ' + D.NOMS[m.t] + ' qui doit jouer.', 'bien'); }
      else { fleche(m.de, m.a, true); J.sel = m.de; majCases(); parler(d.titre, petit() ? 'Regarde la flèche : touche la case au bout !' : 'Un indice : essaie ce coup.', 'bien'); if (petit()) dire($('texte').textContent); }
      son.touche();
    }
    // les recherches longues (le plus court chemin, le meilleur coup de la partie) avancent par tranches
    if (d.type === 'solo') reflechir(D.chercheur(d, J.s, J.reste, 60000), function (r) {
      if (r.chemin) montre(r.chemin[0]); else if (J.s === pos && !J.bloque) aideTexte('D’ici, le chemin est trop long. Appuie sur Recommencer.', true);
    });
    else if (d.type === 'partie') { if (J.s.tour === 'w') reflechir(E.penser(J.s, 3, function () { return 0; }), function (r) { montre(r.coup); }); }
    else if (GRANDS[d.type]) montre(D.bonCoup(d, J.s, J.m, J.etape));
    else montre(E.coups(J.s).filter(function (c) { return D.juger(d.type, J.s, c).ok; })[0]);
  }
  $('indice').addEventListener('click', function () { audio(); montrerIndice(true); });
  $('recommencer').addEventListener('click', function () { if (!J || tropTot()) return; audio(); $('voile').hidden = true; chargerManche(false); son.pose(); });

  // ---------- réussir ----------
  function mancheReussie(texte, delai) {
    J.bloque = true; son.bon();
    parler(J.defi.titre, texte, 'bien');
    plusTard(mancheSuivante, delai || 1700);
  }
  function mancheSuivante() {
    noterManche(!J.erreurs && !J.indices);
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
    J.fini = true;
    memo.fait[age][i] = 1;
    // une étape entière réussie : un paquet de cartes, une seule fois
    D.etapes[age].forEach(function (e, k) {
      if (i < e.de || i > e.a || memo.etapes[age + '-' + k]) return;
      for (var j = e.de; j <= e.a; j++) if (!memo.fait[age][j]) return;
      memo.etapes[age + '-' + k] = 1;
      try { if (window.Paquet && typeof window.Paquet.donner === 'function') adresse = window.Paquet.donner(porte(), 'echecs-' + age + '-etape-' + (k + 1)) || ''; } catch (err) { adresse = ''; }
    });
    garder();
    if (!titre) {
      titre = dernier ? 'Le royaume est à toi !' : FELICITE[i % FELICITE.length];
      texte = d.type === 'trouve' ? d.couleurs ? 'Tu reconnais les blanches et les noires.' : 'Tu reconnais les pièces du royaume.' :
        d.type === 'solo' && d.but === 'etoiles' ? 'Toutes les étoiles sont ramassées' + (d.max ? ' en ' + J.coups + ' coups.' : ' !') :
        d.type === 'solo' && d.but === 'promotion' ? 'Ton pion a traversé tout le plateau : il est promu !' :
        d.type === 'solo' ? 'Tout est capturé en ' + J.coups + ' coups.' :
        d.type === 'mat' ? 'Échec et mat en un seul coup !' :
        d.type === 'danger' ? 'Tu sais voir quand une pièce est en danger.' :
        d.type === 'gratuit' ? 'Tu sais reconnaître une pièce protégée.' :
        FIERTE[d.type] ? typeof FIERTE[d.type] === 'object' ? FIERTE[d.type][d.motif || d.but] : FIERTE[d.type] :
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
    texteCarton = titre + ' ' + texte + (retiens ? ' ' + retiens : '') + (!petit() ? '' : adresse ? ' Touche les cartes pour ouvrir ton paquet !' : dernier ? '' : ' Touche la flèche pour continuer.');
    if (petit()) dire(texteCarton, J.defi.type === 'trouve');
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
    dire(!J ? texteEcran() : !$('voile').hidden ? texteCarton : !$('promo').hidden ? 'Choisis ce que devient ton pion.' : J.defi.type === 'partie' || J.bloque ? bulle : consigne().voix + ($('bulle').className ? ' ' + bulle : ''));
  });
  $('maison').addEventListener('click', function () { allerCarte(); });
  $('autres').addEventListener('click', function () { if (tropTot()) return; audio(); son.touche(); poserAge(age === '9' ? '7' : '9'); dessinerCarte(); noter({ ecran: 'carte', age: age }, true); $('carte').scrollTop = 0; });
  $('changer').addEventListener('click', function () { if (!tropTot()) reculer('carte', function () { montrer('accueil'); }); });
  $('etapes').addEventListener('click', function (ev) { var b = ev.target.closest('.pas'); if (b && !b.disabled && !tropTot()) { audio(); lancer(+b.dataset.defi, 'entre'); } });
  Array.prototype.forEach.call(document.querySelectorAll('.age'), function (b) { b.addEventListener('click', function () { if (tropTot()) return; audio(); son.touche(); choisirAge(b.dataset.age); }); });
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
    position: function (fen) { if (!J || J.defi.type !== 'partie') return; chargerManche(false); J.s = J.depart = J.debut = E.depuisFEN(fen); dessinerPlateau(); majCases(); majCompteurs(); redire(false); } };
})();
