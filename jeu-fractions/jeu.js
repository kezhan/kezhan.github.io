// La pizzeria des fractions : le jeu. Les défis et les règles sont dans donnees.js, les dessins dans dessins.js.
// Ici : les écrans, le doigt, la souris et le clavier, les sons, la voix, et un petit contrôleur par sorte de défi
// (T.partage, T.coupe, T.servir…). Chaque contrôleur redessine sa scène en SVG à la taille exacte de l'écran :
// une unité du dessin vaut un pixel. Tout ce qui se glisse peut aussi se toucher, ou se jouer au clavier.
(function () {
  'use strict';
  var F = window.Fractions, D = window.Dessins, C = D.C, n = D.n;
  var $ = function (s, d) { return (d || document).querySelector(s); };
  var $$ = function (s, d) { return Array.prototype.slice.call((d || document).querySelectorAll(s)); };
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var GRAINE = (/[?&]graine=(\d+)/.exec(location.search) || [])[1];   // ?graine=3 : toujours les mêmes défis (pour les essais)
  var PRESSE = /[?&]presse\b/.test(location.search);                  // ?presse : pas d'attente entre deux défis (pour les essais)
  var CLE = 'fractions-v1', NB = '\u00a0', TAU = Math.PI * 2;

  // l’âge exact du joueur, quand il y en a un : son cran choisit le départ, la taille des défis et l’ouverture des grandes recettes
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }

  /* ───────── ce qu'on retient (dans ce navigateur seulement) ───────── */
  var memo = { fait: { 4: [], 7: [] }, paquets: {}, muet: false };
  function connus(t, age) {                // seulement de vraies activités, une fois chacune : une mémoire abîmée ne casse rien
    var vus = {};
    return (Array.isArray(t) ? t : []).filter(function (id) { var bon = !vus[id] && F.liste(age).some(function (a) { return a.id === id; }); vus[id] = 1; return bon; });
  }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || '{}');
    if (lu && typeof lu === 'object') {
      if (lu.fait && typeof lu.fait === 'object') { memo.fait[4] = connus(lu.fait[4], 4); memo.fait[7] = connus(lu.fait[7], 7); }
      if (lu.paquets && typeof lu.paquets === 'object' && !Array.isArray(lu.paquets)) memo.paquets = lu.paquets;
      memo.muet = !!lu.muet;
    }
  } catch (e) { /* mode privé : le jeu marche sans mémoire */ }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* tant pis */ } }

  /* ───────── sons (Web Audio, rien à télécharger) et voix ───────── */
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
  function souffle(quand, dur, freq, vol) {
    if (memo.muet || !ctx) return;
    var k = Math.floor(ctx.sampleRate * dur), b = ctx.createBuffer(1, k, ctx.sampleRate), d = b.getChannelData(0), i;
    for (i = 0; i < k; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / k);
    var s = ctx.createBufferSource(), f = ctx.createBiquadFilter(), g = ctx.createGain(), t = ctx.currentTime + (quand || 0);
    s.buffer = b; f.type = 'bandpass'; f.frequency.value = freq; f.Q.value = 1.2; g.gain.value = vol || 0.12;
    s.connect(f); f.connect(g); g.connect(ctx.destination); s.start(t);
  }
  function cloche(f, quand, dur, vol) { note(f, quand, dur, 'sine', vol); note(f * 2.01, quand, dur * 0.7, 'sine', vol * 0.4); note(f * 3.02, quand, dur * 0.4, 'sine', vol * 0.2); }
  var sons = {
    tic: function () { note(1400, 0, 0.03, 'triangle', 0.05); },
    pose: function () { note(240, 0, 0.09, 'triangle', 0.16, 150); souffle(0, 0.05, 1800, 0.08); },
    reprend: function () { note(520, 0, 0.09, 'sine', 0.08, 360); },
    plop: function () { note(300, 0, 0.14, 'sine', 0.16, 620); },
    coupe: function () { souffle(0, 0.16, 2600, 0.16); note(900, 0.02, 0.1, 'triangle', 0.06, 300); },
    oups: function () { note(392, 0, 0.16, 'sine', 0.09); note(330, 0.14, 0.24, 'sine', 0.09); },
    oui: function () { cloche(784, 0, 0.5, 0.1); cloche(1046.5, 0.1, 0.5, 0.1); cloche(1318.5, 0.2, 0.9, 0.1); },
    ding: function () { cloche(1568, 0, 1.2, 0.13); cloche(2093, 0.02, 0.9, 0.06); },
    bravo: function () {
      var air = [[523.3, 1], [659.3, 1], [784, 1], [1046.5, 2], [880, 1], [1046.5, 1], [1174.7, 1], [1318.5, 3]], x = 0.05;
      air.forEach(function (k) { cloche(k[0], x, k[1] * 0.3, 0.1); note(k[0] / 2, x, k[1] * 0.2, 'triangle', 0.05); x += k[1] * 0.15; });
    }
  };
  var voix = null;
  function choisirVoix() {
    if (!window.speechSynthesis) return;
    var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
    voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
  }
  function dire(txt) {
    if (memo.muet || !window.speechSynthesis || !txt) return;
    try {
      speechSynthesis.cancel();
      var u = new SpeechSynthesisUtterance(F.voix(txt));
      u.lang = 'fr-FR'; u.rate = 0.92; u.pitch = 1.08; if (voix) u.voice = voix;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : les images suffisent */ }
  }

  /* ───────── petits outils ───────── */
  var minuteries = [], tour = 0;                       // tour : change dès qu'on quitte l'écran en cours
  function plusTard(f, ms) { var t = tour, id = setTimeout(function () { if (t === tour) f(); }, PRESSE ? Math.min(ms, 250) : CALME.matches ? Math.min(ms, 900) : ms); minuteries.push(id); return id; }
  function toutArreter() { tour++; minuteries.forEach(clearTimeout); minuteries = []; if (window.speechSynthesis) speechSynthesis.cancel(); prise = null; }
  function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }
  // les classes des animations sont retirées à la fin, sinon elles rejoueraient chaque fois que cet écran réapparaît
  document.addEventListener('animationend', function (ev) { if (ev.target.classList && (ev.animationName === 'non' || ev.animationName === 'pop')) ev.target.classList.remove('non', 'pop'); });
  function secoue(elt) { if (!elt) return; elt.classList.remove('non'); void elt.getBoundingClientRect(); elt.classList.add('non'); }
  function pop(elt) { if (!elt) return; elt.classList.remove('pop'); void elt.getBoundingClientRect(); elt.classList.add('pop'); }
  function pris(t) { return t[Math.floor(Math.random() * t.length)]; }
  function compte(t, v) { return t.filter(function (x) { return x === v; }).length; }
  function eclats(x, y, k) {
    if (CALME.matches) return;
    for (var i = 0; i < k; i++) {
      var e = document.createElement('i'), a = Math.random() * 6.283, r = 50 + Math.random() * 110;
      e.className = 'eclat'; e.style.left = x + 'px'; e.style.top = y + 'px'; e.style.background = D.COULEURS[i % D.COULEURS.length];
      e.style.setProperty('--dx', Math.round(Math.cos(a) * r) + 'px'); e.style.setProperty('--dy', Math.round(Math.sin(a) * r - 40) + 'px');
      document.body.appendChild(e); setTimeout(function (z) { z.remove(); }, 800, e);
    }
  }
  // une zone que l'on peut toucher, saisir, ou atteindre au clavier : jamais moins de 44 pixels
  function Z(id, nom, x, y, w, h, dedans, cls, glisse) {
    var ax = Math.max(0, (44 - w) / 2), ay = Math.max(0, (44 - h) / 2);
    return '<g data-id="' + id + '" tabindex="0" role="button" aria-label="' + nom + '" class="prise ' + (cls || '') + '"' + (glisse ? ' data-g="1"' : '') + '><rect class="zone" x="' + n(x - ax) + '" y="' + n(y - ay) + '" width="' + n(w + 2 * ax) + '" height="' + n(h + 2 * ay) + '" rx="12"/>' + (dedans || '') + '</g>';
  }
  function R(x, y, w, h) { return { x: x, y: y, w: w, h: h, cx: x + w / 2, cy: y + h / 2 }; }
  function dedans(r, m) { m = m || 0; return R(r.x + m, r.y + m, Math.max(1, r.w - 2 * m), Math.max(1, r.h - 2 * m)); }
  function contient(r, x, y) { return x >= r.x && x <= r.x + r.w && y >= r.y && y <= r.y + r.h; }
  function loin(x, y, cx, cy) { return Math.sqrt((x - cx) * (x - cx) + (y - cy) * (y - cy)); }
  function large(w, h) { return w > h * 1.15; }
  // k cases égales dans un rectangle : on choisit le nombre de colonnes qui donne les cases les plus confortables
  function grille(r, k, cols) {
    var best = cols || 1, bv = -1, c, t = [];
    if (!cols) for (c = 1; c <= k; c++) { var v = Math.min(r.w / c, r.h / Math.ceil(k / c)); if (v > bv + 0.5) { bv = v; best = c; } }
    var rows = Math.ceil(k / best), cw = r.w / best, ch = r.h / rows;
    for (c = 0; c < k; c++) { var ligne = Math.floor(c / best), dansLigne = ligne === rows - 1 ? k - ligne * best : best; t.push(R(r.x + (r.w - dansLigne * cw) / 2 + (c % best) * cw, r.y + ligne * ch, cw, ch)); }
    return t;
  }
  // k places rangées et centrées dans un rectangle, espacées de « pas » si la place le permet
  function places(k, r, pas) {
    var best = 1, bp = 0, c, t = [];
    var be = 1e9;                              // à pas égal, la rangée qui ressemble le plus au rectangle
    for (c = 1; c <= Math.max(1, k); c++) {
      var p = Math.min(pas, r.w / c, r.h / Math.ceil(k / c)), e = Math.abs(Math.log((c / Math.ceil(k / c)) / (r.w / r.h)));
      if (p > bp + 0.01 || (p > bp - 0.01 && e < be)) { bp = p; best = c; be = e; }
    }
    var rows = Math.ceil(k / best);
    for (c = 0; c < k; c++) { var l = Math.floor(c / best), dl = l === rows - 1 ? k - l * best : best; t.push({ x: r.cx - dl * bp / 2 + (c % best + 0.5) * bp, y: r.cy - rows * bp / 2 + (l + 0.5) * bp }); }
    t.pas = bp;
    return t;
  }
  function partager(w, h, f, m) {          // la scène en deux : côte à côte si elle est large, l'une sous l'autre sinon
    m = m || 0;
    return large(w, h) ? [R(m, m, w * f - 1.5 * m, h - 2 * m), R(w * f + 0.5 * m, m, w * (1 - f) - 1.5 * m, h - 2 * m)] : [R(m, m, w - 2 * m, h * f - 1.5 * m), R(m, h * f + 0.5 * m, w - 2 * m, h * (1 - f) - 1.5 * m)];
  }
  function marge(w, h) { return Math.max(8, Math.min(w, h) * 0.03); }
  function pasDe(w, h) { return borne(Math.min(w, h) * 0.13, 44, 62); }
  function halo(x, y, r) { return '<circle class="halo" cx="' + n(x) + '" cy="' + n(y) + '" r="' + n(r) + '"/>'; }
  function texteSvg(x, y, t, taille, coul, extra) { return '<text x="' + n(x) + '" y="' + n(y) + '" font-size="' + n(taille) + '" text-anchor="middle" fill="' + (coul || C.encre) + '"' + (extra || '') + '>' + t + '</text>'; }
  function pipoSvg(x, y, s, h) { return '<svg x="' + n(x) + '" y="' + n(y) + '" width="' + n(s) + '" height="' + n(s) + '" viewBox="0 0 100 100">' + D.pipo(h || '') + '</svg>'; }
  var COCHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4.500 12.500l5 5L20 7" fill="none" stroke="currentColor" stroke-width="3.400" stroke-linecap="round" stroke-linejoin="round"/></svg>';
  var CROIX = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M6 6l12 12M18 6L6 18" fill="none" stroke="currentColor" stroke-width="3.400" stroke-linecap="round"/></svg>';
  var EFFACE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M9 6h11v12H9l-5-6zM12.500 9.500l5 5M17.500 9.500l-5 5" fill="none" stroke="currentColor" stroke-width="2.200" stroke-linecap="round" stroke-linejoin="round"/></svg>';
  function cloche_(txt) { return '<button type="button" class="btn or" data-b="ok">' + D.CLOCHE + '<span>' + txt + '</span></button>'; }

  /* ───────── écrans ───────── */
  // les six marches (F.MARCHES) : ★ sans lecture, puis une par année d'école. Tout est ouvert : on commence où le joueur en est, et il va plus haut ou plus bas quand il veut.
  var age = 4, m0 = 0, voulue = -1, acts = F.etape(0), avance = 0;       // m0 : la marche en cours ; voulue : celle que l'enfant a choisie ; avance : où commencer dans la première marche
  function faite(m, id) { return memo.fait[F.ageDe(m)].indexOf(id) >= 0; }
  function finie(m) { return F.MARCHES[m].every(function (id) { return faite(m, id); }); }
  function nomMarche(m) { return m ? 'Étape ' + m : 'Première marche'; }
  function reprendre(m) {
    m0 = m; age = F.ageDe(m); acts = F.etape(m); document.body.dataset.age = age;
    avance = !m && joueur() ? JR.avance(F.DES[4]) : 0;
  }
  function prochaine() { var i, p = -1; for (i = 0; i < acts.length; i++) if (!estFait(acts[i]) && (p < 0 || p < avance && i >= avance)) p = i; return p; }
  var sv = $('#sv'), toile = $('#toile'), bas = $('#bas'), texte = $('#texte');
  function montrer(nom) {
    document.body.dataset.ecran = nom;
    ['accueil', 'carte', 'jeu', 'fete'].forEach(function (k) { $('#' + k).hidden = k !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#redire').hidden = nom !== 'jeu' && (m0 > 2 || nom === 'accueil');   // jusqu'à la marche 2, la carte et la fête se réécoutent aussi
    $('#ou').hidden = nom !== 'jeu';
  }
  function estFait(a) { return memo.fait[age].indexOf(a.id) >= 0; }

  function accueil() {
    toutArreter(); jeu.d = null;
    [4, 7].forEach(function (a) { $('#age' + a + ' .ou').textContent = memo.fait[a].length + ' / ' + F.liste(a).length; });
    montrer('accueil');
  }
  var hors = '';                                       // ce qui se dit en dehors d'une manche : la carte, la fête
  function direHors(t) { hors = t; dire(t); }
  function choisirAge(a) {      // en entrant par une porte : la marche choisie tout à l'heure, sinon celle du joueur
    reprendre(voulue >= 0 && F.ageDe(voulue) === a && !finie(voulue) ? voulue : F.marche0(a, cran(), finie));
    carte(null, true);
    direHors(memo.fait[age].length ? (m0 < 3 ? hors : 'Choisis une activité.') : 'Bienvenue dans ma pizzeria\u00a0! ' + (avance ? 'Touche l’image qui bouge.' : 'Touche la première image.'));
  }
  function choisirMarche(m) { voulue = m; reprendre(m); carte(); }
  function carte(nouveau, muet) {
    toutArreter(); jeu.d = null; reprendre(m0);
    var prochain = prochaine(), nb = acts.filter(estFait).length;
    $('#marches').innerHTML = F.MARCHES.map(function (_, m) {
      var f = finie(m); return '<button type="button" class="marche' + (f ? ' faite' : '') + (m === m0 ? ' ici' : '') + '" data-m="' + m + '" aria-pressed="' + (m === m0) + '" aria-label="' + nomMarche(m) + (f ? ', réussie' : '') + '">' + (m || '★') + '</button>';
    }).join('');
    $('#plats').innerHTML = acts.map(function (a, i) {
      var fait = estFait(a), etat = fait ? 'fait' : i === prochain ? 'prochain' : 'libre';
      return '<button type="button" class="plat ' + etat + (nouveau === a.id ? ' nouveau' : '') + '" data-i="' + i + '" aria-label="' + (i + 1) + '. ' + a.nom + (fait ? ' (réussi)' : '') + '">' +
        '<span class="num">' + (i + 1) + '</span>' + D.svg(D.icone[a.id], '0 0 100 100', 'image') + '<span class="nom">' + a.nom + '</span>' + (fait ? '<span class="etoile" aria-hidden="true">★</span>' : '') + '</button>';
    }).join('');
    $('#plats').dataset.n = acts.length;
    $('#compte').textContent = nb + ' / ' + acts.length;
    $('#carte .chef').innerHTML = D.svg(D.pipo(nb === acts.length ? 'joie' : ''));
    montrer('carte');
    hors = prochain < 0 ? 'Tout est réussi\u00a0! Choisis une image pour rejouer.' : 'Touche l’image qui bouge.'; if (m0 < 3 && !muet) dire(hors);
  }

  /* ───────── une activité : cinq défis ───────── */
  var jeu = { i: 0, act: null, defis: [], k: 0, d: null, S: null, T: null, essais: 0, bloque: false, voix: '' };
  var sale = false, prise = null, tourne = false, geo = {}, point = { x: 0, y: 0 };
  function lancer(i) {
    toutArreter();
    jeu.i = i; jeu.act = acts[i]; jeu.k = 0;
    jeu.defis = F.defis(age, jeu.act.id, GRAINE != null ? +GRAINE : Math.floor(Math.random() * 1e6), cran());
    $('#titre').textContent = jeu.act.nom;
    montrer('jeu');
    monter();
    if (!tourne) { tourne = true; requestAnimationFrame(boucle); }
  }
  function points() { $('#pts').innerHTML = jeu.defis.map(function (x, k) { return '<i class="' + (k < jeu.k ? 'ok' : k === jeu.k ? 'ici' : '') + '"></i>'; }).join(''); }
  function ecrire(t, cls) { texte.className = cls || ''; texte.innerHTML = F.html(t); jeu.voix = (cls === 'aide' && jeu.d && jeu.bloque !== 'fin' ? jeu.d.dit + ' ' : '') + t; }   // après une aide, « réécouter » redit aussi la consigne
  function monter() {
    var d = jeu.d = jeu.defis[jeu.k];
    jeu.T = T[d.type]; jeu.essais = 0; jeu.bloque = false; prise = null; geo = {};
    jeu.S = F.init(d); if (jeu.T.init) jeu.T.init(jeu.S, d);
    F.encours = { d: d, S: jeu.S, age: age };
    points();
    $('#tete').innerHTML = D.svg(D.pipo(''));
    toile.dataset.type = d.type; toile.classList.remove('non');
    ecrire(d.dit); majBas(); sale = true; dessiner();
    jeu.voix = d.dit + (d.plus ? ' ' + d.plus : '');            // d.plus : ce que montrent les boutons, dit et jamais écrit
    dire(jeu.voix);
  }
  function majBas() {
    var a = document.activeElement, cle = a && bas.contains(a) ? a.getAttribute('data-b') : null;
    var h = jeu.T.bas ? jeu.T.bas(jeu.S, jeu.d) : '';
    if (h !== bas.innerHTML_) { bas.innerHTML = h; bas.innerHTML_ = h; if (cle) { var b = $('[data-b="' + cle + '"]', bas); if (b) b.focus({ preventScroll: true }); } }
    bas.dataset.vide = h ? '' : '1'; sale = true;
  }
  function suite(ms) { plusTard(function () { jeu.k++; if (jeu.k < jeu.defis.length) monter(); else feter(); }, ms); }
  function juger() {
    var r = F.juge(jeu.d, jeu.S);
    if (r.ok) gagne(r.mot); else oups(r.aide);
    return r;
  }
  // réussi : un mot de Pipo, des étoiles, puis le défi suivant (ou la fête)
  function gagne(mot) {
    if (jeu.bloque === 'fin') return;
    jeu.bloque = 'fin'; prise = null; if (joueur()) JR.resultat(!jeu.essais);
    sons.oui();
    $('#tete').innerHTML = D.svg(D.pipo('joie')); pop($('#tete'));
    var r = toile.getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + r.height / 2, 14);
    var p = $('#pts i.ici'); if (p) { p.className = 'ok'; pop(p); }
    mot = mot || '';
    var bravo = pris(['Bravo\u00a0!', 'Très bien\u00a0!', 'Oui, c’est ça\u00a0!', 'Parfait\u00a0!']);
    ecrire(bravo + ' ' + mot, 'oui'); dire(bravo + ' ' + mot);
    sale = true;
    suite(mot ? 1700 + F.voix(mot).length * 55 : 1500);
  }
  function oups(aide, doux) {
    if (!doux) { jeu.essais++; sons.oups(); secoue(toile); $('#tete').innerHTML = D.svg(D.pipo('triste')); plusTard(function () { if (jeu.bloque !== 'fin') $('#tete').innerHTML = D.svg(D.pipo('')); }, 1400); }
    if (jeu.bloque !== 'fin') jeu.bloque = false;
    if (aide) { ecrire(aide, 'aide'); dire(aide); }
    sale = true;
  }
  // après quatre essais au pavé de chiffres, Pipo donne la réponse : on apprend, et on avance
  function donner(a, b) {      // b absent : un nombre tout seul
    var t = 'Ce n’est pas facile\u00a0! La réponse était ' + (b ? '{' + a + '/' + b + '}' : a) + '.';
    if (joueur()) JR.resultat(false);
    jeu.bloque = 'fin'; ecrire(t, 'aide'); dire(t); jeu.S.haut = String(a); jeu.S.bas = b ? String(b) : ''; sale = true;
    suite(4200);
  }

  function dessiner() {
    if (!jeu.d || document.body.dataset.ecran !== 'jeu') return;
    var w = toile.clientWidth, h = toile.clientHeight;
    if (w < 20 || h < 20) return;
    sale = false;
    var a = document.activeElement, cle = a && sv.contains(a) ? a.getAttribute('data-id') : null;
    sv.setAttribute('viewBox', '0 0 ' + w + ' ' + h);
    sv.innerHTML = jeu.T.dessin(jeu.S, jeu.d, w, h);
    if (cle) { var g = $('[data-id="' + cle + '"]', sv); if (g) g.focus({ preventScroll: true }); }
  }
  function boucle() {
    if (document.body.dataset.ecran !== 'jeu') { tourne = false; return; }
    if (sale) dessiner();
    requestAnimationFrame(boucle);
  }
  window.addEventListener('resize', function () { sale = true; });

  /* ───────── le doigt, la souris, le clavier ───────── */
  function pt(ev) { var r = toile.getBoundingClientRect(); return { x: ev.clientX - r.left, y: ev.clientY - r.top }; }
  // Le doigt se pose sur une vitre transparente, au-dessus du dessin : le dessin peut ainsi être refait pendant un geste
  // sans que l'élément touché disparaisse sous le doigt (sinon le navigateur perd la fin du geste et le toucher suivant).
  var vitre = $('#vitre');
  function sous(ev) {
    var t = document.elementsFromPoint(ev.clientX, ev.clientY), i;
    for (i = 0; i < t.length; i++) if (sv.contains(t[i]) && t[i] !== sv) return t[i].closest('[data-id]');
    return null;
  }
  vitre.addEventListener('pointerdown', function (ev) {
    if (jeu.bloque || !jeu.d || prise || (ev.button != null && ev.button > 0)) return;
    var g = sous(ev); if (!g) return;
    audio();
    var p = pt(ev); point = p;
    prise = { id: g.getAttribute('data-id'), g: g.hasAttribute('data-g'), x0: p.x, y0: p.y, x: p.x, y: p.y, bouge: false, ptr: ev.pointerId };
    try { vitre.setPointerCapture(ev.pointerId); } catch (e) { /* tant pis */ }
    ev.preventDefault();
  });
  vitre.addEventListener('pointermove', function (ev) {
    if (!prise && ev.pointerType === 'mouse') { var g = jeu.bloque ? null : sous(ev); vitre.style.cursor = g ? (g.hasAttribute('data-g') ? 'grab' : 'pointer') : ''; return; }
    if (!prise || ev.pointerId !== prise.ptr) return;
    var p = pt(ev); prise.x = p.x; prise.y = p.y; point = p;
    if (!prise.bouge && prise.g && loin(p.x, p.y, prise.x0, prise.y0) > 8) { prise.bouge = true; sons.reprend(); }
    if (prise.bouge) { if (jeu.T.glisse) jeu.T.glisse(prise.id, p.x, p.y, jeu.S, jeu.d); sale = true; }
  });
  function lacher(ev, annule) {
    if (!prise || ev.pointerId !== prise.ptr) return;
    var p = prise; prise = null; sale = true;
    try { vitre.releasePointerCapture(ev.pointerId); } catch (e) { /* tant pis */ }
    if (annule || jeu.bloque || !jeu.d) return;
    if (p.bouge) { if (jeu.T.lache) jeu.T.lache(p.id, p.x, p.y, jeu.S, jeu.d); }
    else if (jeu.T.touche) jeu.T.touche(p.id, jeu.S, jeu.d);
    majBas();
  }
  vitre.addEventListener('pointerup', function (ev) { lacher(ev, false); });
  vitre.addEventListener('pointercancel', function (ev) { lacher(ev, true); });
  vitre.addEventListener('contextmenu', function (ev) { ev.preventDefault(); });
  toile.addEventListener('keydown', function (ev) {
    if (jeu.bloque || !jeu.d) return;
    var g = ev.target.closest && ev.target.closest('[data-id]'); if (!g) return;
    var fl = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] }[ev.key];
    if (fl && jeu.T.fleche) { ev.preventDefault(); audio(); jeu.T.fleche(fl[0], fl[1], jeu.S, jeu.d); sale = true; return; }
    if (ev.key === 'Enter' || ev.key === ' ') {
      ev.preventDefault(); audio();
      var b = g.getBoundingClientRect(), r = toile.getBoundingClientRect(); point = { x: b.left + b.width / 2 - r.left, y: b.top + b.height / 2 - r.top };
      if (jeu.T.touche) jeu.T.touche(g.getAttribute('data-id'), jeu.S, jeu.d);
      majBas(); sale = true;
    }
  });
  // Les boutons du bas. Au doigt, on agit dès que le doigt se lève : juste après un glisser, certains navigateurs
  // avalent le « clic » du toucher suivant, et l'enfant croirait le bouton cassé.
  var leve = 0;
  function appuyer(b) {
    if (!b || b.disabled || jeu.bloque || !jeu.d) return;
    audio();
    if (jeu.T.bouton) jeu.T.bouton(b.getAttribute('data-b'), jeu.S, jeu.d);
    majBas(); sale = true;
  }
  bas.addEventListener('pointerup', function (ev) {
    if (ev.pointerType !== 'touch') return;
    var b = ev.target.closest && ev.target.closest('[data-b]'), ici = document.elementFromPoint(ev.clientX, ev.clientY);
    if (!b || !ici || !b.contains(ici)) return;
    leve = Date.now(); appuyer(b);
  });
  bas.addEventListener('click', function (ev) { if (Date.now() - leve > 700) appuyer(ev.target.closest && ev.target.closest('[data-b]')); });
  document.addEventListener('keydown', function (ev) {      // le pavé de chiffres obéit aussi au vrai clavier
    if (document.body.dataset.ecran !== 'jeu' || !jeu.d || jeu.bloque || !jeu.T.pave || !jeu.T.pave(jeu.S, jeu.d) || ev.ctrlKey || ev.metaKey || ev.altKey) return;
    var b = /^[0-9]$/.test(ev.key) ? 'n' + ev.key : ev.key === 'Backspace' ? 'eff' : ev.key === 'Enter' && !(ev.target.closest && ev.target.closest('[data-id],button,a')) ? 'ok' : '';
    if (!b) return;
    ev.preventDefault(); audio(); jeu.T.bouton(b, jeu.S, jeu.d); majBas(); sale = true;
  });

  /* ───────── les contrôleurs : un par sorte de défi ───────── */
  var T = {};
  function fantome(dessin) { return '<g class="tenu">' + dessin + '</g>'; }
  function tenu(prefixe) { return prise && prise.bouge && prise.id.indexOf(prefixe) === 0 ? prise.id.slice(prefixe.length) : null; }

  // ── 4 ans : un pour toi, un pour moi ──
  T.partage = {
    dessin: function (S, d, w, h) {
      var m = marge(w, h), z = partager(w, h, large(w, h) ? 0.34 : 0.36, m), pas = pasDe(w, h), s = '', k = d.amis.length, g = F.GARN[d.sorte];
      var cells = grille(z[1], k, k), bolR = z[0], pb = places(d.total, dedans(bolR, 6), pas), ti = tenu('o'), suspendu = '';
      geo = { bol: bolR, a: cells, pas: pas };
      s += Z('bol', 'Le bol', bolR.x, bolR.y, bolR.w, bolR.h, D.bol(bolR.x, bolR.y, bolR.w, bolR.h), 'fond' + (S.choisi >= 0 && S.lieu[S.choisi] !== -1 ? ' appel' : ''));
      cells.forEach(function (c, j) {
        var hs = Math.min(c.w * 0.5, c.h * 0.3, 96), ph = Math.min(c.h - hs * 0.86 - 4, Math.max((c.w - 10) * 1.45, 150, (c.h - hs * 0.86 - 4) * 0.62)), y0 = c.y + (c.h - 4 - hs * 0.86 - ph) / 2, pr = R(c.x + 5, y0 + hs * 0.86, c.w - 10, ph), nb = compte(S.lieu, j);
        var hum = jeu.bloque === 'fin' ? 'joie' : S.triste === j ? 'triste' : '';
        c.plat = pr;
        s += Z('a' + j, 'L’assiette ' + F.AMIS[d.amis[j]].du + ' : ' + nb, pr.x, pr.y, pr.w, pr.h,
          '<rect x="' + n(pr.x) + '" y="' + n(pr.y + 3) + '" width="' + n(pr.w) + '" height="' + n(pr.h) + '" rx="' + n(Math.min(30, Math.min(pr.w, pr.h) * 0.3)) + '" fill="rgba(74,44,26,.14)"/><rect class="plateau" x="' + n(pr.x) + '" y="' + n(pr.y) + '" width="' + n(pr.w) + '" height="' + n(pr.h) + '" rx="' + n(Math.min(30, Math.min(pr.w, pr.h) * 0.3)) + '" fill="#fff" stroke="' + C.assiette2 + '" stroke-width="3"/>',
          'fond' + (S.choisi >= 0 && S.lieu[S.choisi] !== j ? ' appel' : ''));
        s += D.tete(d.amis[j], c.cx, y0 + hs * 0.52, hs, hum);
      });
      var rang = {};
      S.lieu.forEach(function (l, i) {
        var p;
        if (l < 0) p = pb[i]; else { var c = cells[l], pp = places(compte(S.lieu, l), dedans(c.plat, 5), pas); rang[l] = rang[l] || 0; p = pp[rang[l]++]; }
        var dessin = D.garn(d.sorte, 0, 0, pas * 0.72);
        if (ti !== null && +ti === i) { suspendu = '<g transform="translate(' + n(prise.x) + ' ' + n(prise.y) + ') scale(1.25)">' + dessin + '</g>'; return; }
        s += Z('o' + i, cap1(g.un), p.x - pas / 2, p.y - pas / 2, pas, pas, (S.choisi === i ? halo(p.x, p.y, pas * 0.5) : '') + '<g transform="translate(' + n(p.x) + ' ' + n(p.y) + ')">' + dessin + '</g>', 'objet', true);
      });
      return s + fantome(suspendu);
    },
    deplacer: function (S, d, i, j) {
      if (S.lieu[i] === j) { S.choisi = -1; return; }
      S.lieu[i] = j; S.choisi = -1; S.triste = -1; sons.pose();
      if (compte(S.lieu, -1) === 0) {
        var r = F.juge(d, S);
        if (r.ok) gagne(r.mot); else { S.triste = r.triste; oups(r.aide, S.rate); S.rate = true; }
      }
    },
    touche: function (id, S, d) {
      if (id.charAt(0) === 'o') { var i = +id.slice(1); S.choisi = S.choisi === i ? -1 : i; sons.tic(); return; }
      if (S.choisi < 0) { if (id !== 'bol') { ecrire('Touche d’abord ' + F.GARN[d.sorte].un + ', puis une assiette. Ou fais-' + (F.GARN[d.sorte].f ? 'la' : 'le') + ' glisser\u00a0!', 'aide'); dire('Touche d’abord ' + F.GARN[d.sorte].un + ', puis une assiette.'); } return; }
      T.partage.deplacer(S, d, S.choisi, id === 'bol' ? -1 : +id.slice(1));
    },
    lache: function (id, x, y, S, d) {
      var i = +id.slice(1), j = null;
      geo.a.forEach(function (c, k) { if (contient(c, x, y)) j = k; });
      if (j === null && contient(geo.bol, x, y)) j = -1;
      if (j !== null) T.partage.deplacer(S, d, i, j);
    }
  };
  function cap1(s) { return s.charAt(0).toUpperCase() + s.slice(1); }

  // ── 4 ans : couper en deux ──
  T.coupe = {
    boite: function (d, w, h) {
      var f = F.OBJETS[d.objet].forme, L = Math.min(w * 0.66, h * 0.66), W = L, H = L;
      if (f === 'rect') { W = Math.min(w * 0.74, h * 0.66 * 1.45); H = W / 1.45; }
      if (f === 'long') { W = Math.min(w * 0.84, h * 2.6); H = W * 0.22; }
      return R((w - W) / 2, (h - H) / 2, W, H);
    },
    t: function (pos) { return 0.5 + (pos - 3) * 0.12; },
    dessin: function (S, d, w, h) {
      var b = T.coupe.boite(d, w, h), t = T.coupe.t(S.pos), v = d.sens === 'v', s = '', dep = Math.max(26, Math.min(w, h) * 0.07);
      geo = { b: b };
      var ecart = S.fini || S.rate ? Math.max(14, Math.min(b.w, b.h) * 0.12) : 0;
      s += '<ellipse cx="' + n(b.cx) + '" cy="' + n(b.y + b.h + 6) + '" rx="' + n(b.w * 0.56) + '" ry="' + n(Math.max(8, b.h * 0.08)) + '" fill="rgba(74,44,26,.12)"/>';
      s += Z('piste', 'Poser le couteau ici', b.x, b.y, b.w, b.h, D.coupe(d.objet, b.x, b.y, b.w, b.h, d.sens, t, ecart), 'fond');
      if (jeu.essais >= 2 && !ecart) s += v ? '<path d="M' + n(b.cx) + ' ' + n(b.y + b.h + 8) + 'l-9 14h18z" fill="' + C.vert + '"/>' : '<path d="M' + n(b.x - 8) + ' ' + n(b.cy) + 'l-14-9v18z" fill="' + C.vert + '"/>';
      if (!ecart) {
        var x = b.x + b.w * t, y = b.y + b.h * t, zw = Math.max(56, b.w * 0.12), zh = Math.max(56, b.h * 0.12), dess;
        if (v) dess = '<path d="M' + n(x) + ' ' + n(b.y - 4) + 'V' + n(b.y + b.h + 4) + '" stroke="#fff" stroke-width="4" stroke-dasharray="9 7" stroke-linecap="round"/><path d="M' + n(x) + ' ' + n(b.y - 4) + 'V' + n(b.y + b.h + 4) + '" stroke="' + C.encre + '" stroke-width="1.500" stroke-dasharray="9 7" stroke-linecap="round" opacity=".5"/>' + D.couteau(x, b.y + b.h * 0.3, x, b.y - dep * 1.5, dep * 0.42);
        else dess = '<path d="M' + n(b.x - 4) + ' ' + n(y) + 'H' + n(b.x + b.w + 4) + '" stroke="#fff" stroke-width="4" stroke-dasharray="9 7" stroke-linecap="round"/><path d="M' + n(b.x - 4) + ' ' + n(y) + 'H' + n(b.x + b.w + 4) + '" stroke="' + C.encre + '" stroke-width="1.500" stroke-dasharray="9 7" stroke-linecap="round" opacity=".5"/>' + D.couteau(b.x + b.w * 0.7, y, b.x + b.w + dep * 1.5, y, dep * 0.42);
        s += v ? Z('couteau', 'Le couteau (flèches pour le déplacer)', x - zw / 2, b.y - dep * 1.5, zw, b.h + dep * 1.5 + 6, dess, 'outil', true) : Z('couteau', 'Le couteau (flèches pour le déplacer)', b.x - 6, y - zh / 2, b.w + dep * 1.5 + 6, zh, dess, 'outil', true);
      }
      return s;
    },
    vers: function (S, d, x, y) {
      var b = geo.b, f = d.sens === 'v' ? (x - b.x) / b.w : (y - b.y) / b.h, p = borne(Math.round((f - 0.5) / 0.12 + 3), 0, d.pas - 1);
      if (p !== S.pos) { S.pos = p; sons.tic(); }
    },
    glisse: function (id, x, y, S, d) { if (!S.rate && !S.fini) T.coupe.vers(S, d, x, y); },
    touche: function (id, S, d) { if (id === 'piste' && !S.rate) T.coupe.vers(S, d, point.x, point.y); },
    fleche: function (dx, dy, S, d) { var p = borne(S.pos + (d.sens === 'v' ? dx : dy), 0, d.pas - 1); if (p !== S.pos) { S.pos = p; sons.tic(); } },
    bas: function () { return '<button type="button" class="btn or" data-b="ok">' + D.COUPER + '<span>Couper</span></button>'; },
    bouton: function (b, S, d) {
      if (S.rate) return;
      sons.coupe();
      var r = F.juge(d, S);
      if (r.ok) { S.fini = true; gagne(r.mot); return; }
      S.rate = true; oups(r.aide);
      plusTard(function () { S.rate = false; sale = true; }, 1700);
    }
  };

  // ── les cartes à choisir, et le dessin d'un partage ──
  function dessinPartage(c, r) {
    var k = c.amis.length, cw = r.w / k, s = '', haut = r.h > r.w * 1.15, rh = r.h / k;
    c.amis.forEach(function (a, j) {
      var x = r.x + j * cw, hs = Math.min(cw * 0.5, r.h * 0.32), Rp = Math.min(cw * 0.44, (r.h - hs * 0.9) * 0.47), cx = x + cw / 2, cy = r.y + hs * 0.9 + (r.h - hs * 0.9) / 2, ty = r.y + hs * 0.5, tx = cx;
      if (haut) { hs = Math.min(r.w * 0.34, rh * 0.6); Rp = Math.min(r.w * 0.3, rh * 0.45); cx = r.x + r.w * 0.66; cy = r.y + (j + 0.5) * rh; tx = r.x + r.w * 0.19; ty = cy; }
      s += D.assiette(cx, cy, Rp);
      if (c.mode === 'objets') {
        var pp = places(c.parts[j], R(cx - Rp * 0.68, cy - Rp * 0.68, Rp * 1.36, Rp * 1.36), Rp * 0.5);
        pp.forEach(function (p) { s += D.garn(c.sorte, p.x, p.y, pp.pas * 0.82); });
      } else {
        var demi = c.parts[j] / 8 * Math.PI;
        s += D.morceau(c.sorte, cx, cy + Rp * 0.22, Rp * 0.82, -Math.PI / 2 - demi, -Math.PI / 2 + demi);
      }
      s += D.tete(a, tx, ty, hs, '');
    });
    return s;
  }
  function dessinCarte(c, r) {
    if (c.f === 'partage') return dessinPartage(c, dedans(r, 6));
    var Rr = Math.min(r.w, r.h) * 0.42;
    if (c.f === 'coupe') return D.assiette(r.cx, r.cy, Rr) + D.coupe(c.sorte, r.cx - Rr * 0.8, r.cy - Rr * 0.8, Rr * 1.6, Rr * 1.6, 'v', 0.5 + (c.pos - 3) * 0.13, Rr * 0.16);
    return D.assiette(r.cx, r.cy, Rr) + D.rond(c.sorte, r.cx, r.cy, Rr * 0.84, c.den, function (i) { return i < c.num; }, 0);
  }
  T.choisir = {
    dessin: function (S, d, w, h) {
      var m = marge(w, h), k = d.cartes.length, cells = grille(R(m / 2, m / 2, w - m, h - m), k), s = '';
      if (d.but === 'juste' && !large(w, h)) cells = grille(R(m / 2, m / 2, w - m, h - m), k, 1);
      cells.forEach(function (c, i) {
        var r = dedans(c, m / 2), faux = S.faux[i], montre = jeu.essais >= 2 && i === d.bon && jeu.bloque !== 'fin';
        s += Z('c' + i, 'Image ' + (i + 1), r.x, r.y, r.w, r.h, '<rect class="carte" x="' + n(r.x) + '" y="' + n(r.y) + '" width="' + n(r.w) + '" height="' + n(r.h) + '" rx="18"/>' +
          '<g' + (faux ? ' opacity=".4"' : '') + '>' + dessinCarte(d.cartes[i], dedans(r, 8)) + '</g>' +
          (faux ? '<path d="M' + n(r.x + 14) + ' ' + n(r.y + 14) + 'l18 18m0-18l-18 18" stroke="' + C.rouge + '" stroke-width="5" stroke-linecap="round"/>' : ''),
        'choix' + (montre ? ' appel' : '') + (jeu.bloque === 'fin' && i === d.bon ? ' bon' : ''));
      });
      return s;
    },
    touche: function (id, S, d) {
      var i = +id.slice(1); if (S.faux[i]) return;
      S.rep = i; sons.tic();
      var r = F.juge(d, S);
      if (r.ok) gagne(r.mot); else { S.faux[i] = true; oups(r.aide); }
    }
  };
  T.juste = {
    dessin: function (S, d, w, h) {
      var m = marge(w, h), W = Math.min(w - 2 * m, (h - 2 * m) * 1.5), H = Math.min(h - 2 * m, W / 1.1), r = R((w - W) / 2, (h - H) / 2, W, H);
      return '<rect class="carte" x="' + n(r.x) + '" y="' + n(r.y) + '" width="' + n(r.w) + '" height="' + n(r.h) + '" rx="18"/>' + dessinPartage(d.carte, dedans(r, 10));
    },
    bas: function (S) {
      return '<button type="button" class="btn vert" data-b="oui"' + (S.faux === true ? ' disabled' : '') + '>' + COCHE + '<span>Juste</span></button><button type="button" class="btn" data-b="non"' + (S.faux === false ? ' disabled' : '') + '>' + CROIX + '<span>Pas juste</span></button>';
    },
    bouton: function (b, S, d) {
      S.rep = b === 'oui'; sons.tic();
      var r = F.juge(d, S);
      if (r.ok) gagne(r.mot); else { S.faux = S.rep; oups(r.aide); }
    }
  };

  // ── 4 ans : la pizza en morceaux ──
  T.recompose = {
    dessin: function (S, d, w, h) {
      var m = marge(w, h), z = partager(w, h, d.plats.length > 1 && !large(w, h) ? 0.46 : 0.5, m), cells = grille(z[0], d.plats.length), s = '', ti = tenu('m'), susp = '';
      var Rp = Math.min(cells[0].w, cells[0].h) * 0.45, Rr = Rp * 0.84, pp = places(d.pieces.length, dedans(z[1], 4), Rr * 2.1);
      geo = { plats: cells.map(function (c) { return { x: c.cx, y: c.cy, r: Rp }; }) };
      s += '<rect class="table" x="' + n(z[1].x) + '" y="' + n(z[1].y) + '" width="' + n(z[1].w) + '" height="' + n(z[1].h) + '" rx="20"/>';
      cells.forEach(function (c, j) {
        var p = d.plats[j], nb = 0; d.pieces.forEach(function (q, i) { if (q.plat === j && S.lieu[i] === j) nb++; });
        s += Z('p' + j, 'Le plat ' + F.RONDS[p.sorte].dela + ' : ' + nb + ' sur ' + p.n, c.cx - Rp, c.cy - Rp, 2 * Rp, 2 * Rp, D.assiette(c.cx, c.cy, Rp) + D.traits(c.cx, c.cy, Rr, p.n) + D.rond(p.sorte, c.cx, c.cy, Rr, p.n, function (i) { return i < nb; }, nb === p.n && jeu.bloque === 'fin' ? 0 : 1.5), 'fond');
      });
      d.pieces.forEach(function (q, i) {
        if (S.lieu[i] >= 0) return;
        var p = d.plats[q.plat], a = D.angles(q.k, p.n), mi = (a[0] + a[1]) / 2, dec = p.n === 2 ? 0.42 : p.n === 3 ? 0.5 : 0.55, pos = pp[i], sc = Math.min(1, pp.pas / (Rr * (p.n === 2 ? 2.1 : p.n === 3 ? 1.8 : 1.2)));
        if (ti !== null && +ti === i) { susp = D.part(p.sorte, prise.x - dec * Rr * Math.cos(mi), prise.y - dec * Rr * Math.sin(mi), Rr, q.k, p.n, 0); return; }
        var rr = Rr * sc, bo = Math.max(44, pp.pas * 0.92);
        s += Z('m' + i, 'Une part ' + F.RONDS[p.sorte].de, pos.x - bo / 2, pos.y - bo / 2, bo, bo, D.part(p.sorte, pos.x - dec * rr * Math.cos(mi), pos.y - dec * rr * Math.sin(mi), rr, q.k, p.n, 0), 'objet', true);
      });
      return s + fantome(susp);
    },
    poser: function (S, d, i, j) {
      if (d.pieces[i].plat !== j) { oups('Ce n’est pas le bon plat. Regarde bien la part\u00a0!'); return; }
      S.lieu[i] = j; sons.pose();
      var r = F.juge(d, S); if (r.ok) gagne(r.mot);
    },
    touche: function (id, S, d) { if (id.charAt(0) === 'm') T.recompose.poser(S, d, +id.slice(1), d.pieces[+id.slice(1)].plat); },
    lache: function (id, x, y, S, d) {
      var j = -1; geo.plats.forEach(function (p, k) { if (loin(x, y, p.x, p.y) < p.r * 1.2) j = k; });
      if (j >= 0) T.recompose.poser(S, d, +id.slice(1), j);
    }
  };

  // ── 4 ans : autant que Pipo ──
  var ORDRE = [0, 4, 2, 6, 8, 1, 5, 3, 7];
  function creneau(cx, cy, Rr, k) { if (k === 8) return { x: cx, y: cy }; var p = D.pol(cx, cy, Rr * 0.6, -Math.PI / 2 + k * TAU / 8); return { x: p[0], y: p[1] }; }
  T.garnir = {
    dessin: function (S, d, w, h) {
      var m = marge(w, h), L = large(w, h), s = '', zm, zt, zb, tb = tenu('b'), tt = tenu('t'), susp = '';
      if (L) { zm = R(m, m, w * 0.3 - m, h - 2 * m); zt = R(w * 0.3, m, w * 0.46, h - 2 * m); zb = R(w * 0.76 + m / 2, m, w * 0.24 - 1.5 * m, h - 2 * m); }
      else { zm = R(m, m, w - 2 * m, h * 0.3 - m); zt = R(m, h * 0.3, w - 2 * m, h * 0.48); zb = R(m, h * 0.78 + m / 2, w - 2 * m, h * 0.22 - 1.5 * m); }
      var Rm = Math.min(zm.w, zm.h) * 0.44, Rt = Math.min(zt.w, zt.h) * 0.46, tg = Math.max(26, Rt * 0.3), liste = [];
      geo = { x: zt.cx, y: zt.cy, r: Rt };
      // la pizza de Pipo
      s += D.planche(zm.cx, zm.cy, Rm) + D.rond('nature', zm.cx, zm.cy, Rm * 0.86, 1);
      d.bols.forEach(function (k) { for (var i = 0; i < ((d.vu || d.modele)[k] || 0); i++) liste.push(k); });
      liste.forEach(function (k, i) { var p = creneau(zm.cx, zm.cy, Rm * 0.86, ORDRE[i]); s += D.garn(k, p.x, p.y, Math.max(18, Rm * 0.3)); });
      s += pipoSvg(zm.cx - Rm * 1.05, zm.cy - Rm * 1.05, Math.max(34, Rm * 0.62));
      // la mienne
      s += Z('pizza', 'Ma pizza : ' + S.mis.length + ' garnitures', zt.cx - Rt, zt.cy - Rt, 2 * Rt, 2 * Rt, D.planche(zt.cx, zt.cy, Rt) + D.rond('nature', zt.cx, zt.cy, Rt * 0.86, 1), 'fond');
      S.mis.forEach(function (k, i) {
        if (tt !== null && +tt === i) { susp = D.garn(k, prise.x, prise.y, tg * 1.2); return; }
        var p = creneau(zt.cx, zt.cy, Rt * 0.86, ORDRE[i]);
        s += Z('t' + i, cap1(F.GARN[k].un) + ' sur ma pizza', p.x - tg / 2, p.y - tg / 2, tg, tg, D.garn(k, p.x, p.y, tg), 'objet', true);
      });
      // les bols
      grille(zb, d.bols.length, L ? 1 : d.bols.length).forEach(function (c, i) {
        var k = d.bols[i], r = dedans(c, 4), t2 = Math.min(r.w, r.h) * 0.36;
        s += Z('b' + k, 'Le bol ' + F.GARN[k].de, r.x, r.y, r.w, r.h, D.bol(r.x, r.y, r.w, r.h) + D.garn(k, r.cx - t2 * 0.6, r.cy + t2 * 0.2, t2) + D.garn(k, r.cx + t2 * 0.6, r.cy + t2 * 0.2, t2) + D.garn(k, r.cx, r.cy - t2 * 0.35, t2), 'objet', true);
        if (tb === k) susp = D.garn(k, prise.x, prise.y, tg * 1.2);
      });
      return s + fantome(susp);
    },
    ajouter: function (S, k) {
      if (S.mis.length >= 9) { oups('La pizza est pleine\u00a0! Touche une garniture pour l’enlever.', true); return; }
      S.mis.push(k); sons.plop();
    },
    touche: function (id, S) {
      if (id.charAt(0) === 'b') T.garnir.ajouter(S, id.slice(1));
      else if (id.charAt(0) === 't') { S.mis.splice(+id.slice(1), 1); sons.reprend(); }
    },
    lache: function (id, x, y, S) {
      var sur = loin(x, y, geo.x, geo.y) < geo.r * 1.12;
      if (id.charAt(0) === 'b' && sur) T.garnir.ajouter(S, id.slice(1));
      else if (id.charAt(0) === 't' && !sur) { S.mis.splice(+id.slice(1), 1); sons.reprend(); }
    },
    bas: function () { return cloche_('C’est prêt\u00a0!'); },
    bouton: function () { sons.ding(); juger(); }
  };

  // ── 7 ans : couper, servir (parts, commandes, fractions équivalentes) ──
  function miniCoupe(k) {
    var s = '<circle cx="12" cy="12" r="10" fill="#ffd978" stroke="#c08a45" stroke-width="2"/>', i;
    for (i = 0; i < k; i++) { var p = D.pol(12, 12, 10, -Math.PI / 2 + i * TAU / k); s += '<path d="M12 12L' + n(p[0]) + ' ' + n(p[1]) + '" stroke="#b63c33" stroke-width="1.600" stroke-linecap="round"/>'; }
    return '<svg viewBox="0 0 24 24" aria-hidden="true">' + s + '</svg>';
  }
  T.servir = {
    init: function (S) { S.dehors = []; },
    dessin: function (S, d, w, h) {
      var m = marge(w, h), L = large(w, h), zs, za, zm = null, s = '', aire = R(m, m, w - 2 * m, h - 2 * m), c, tp = tenu('p'), ts = tenu('s'), susp = '';
      if (d.modele) {
        if (L) { c = grille(aire, 3, 3); zm = c[0]; zs = c[1]; za = c[2]; }
        else { c = grille(R(aire.x, aire.y, aire.w, aire.h * 0.44), 2, 2); zm = c[0]; za = c[1]; zs = R(aire.x, aire.y + aire.h * 0.44, aire.w, aire.h * 0.56); }
      } else { c = L ? grille(aire, 2, 2) : grille(aire, 2, 1); zs = c[0]; za = c[1]; }
      var Rs = Math.min(zs.w, zs.h) * 0.46, Ra = Math.min(za.w * 0.44, za.h * 0.42), Rp = Math.min(Rs * 0.84, Ra * 0.84), k = S.n || 1;
      if (d.modele) Ra = Math.min(Ra, Math.min(zm.w * 0.44, zm.h * 0.42));
      Rp = Math.min(Rs * 0.84, Ra * 0.84); Rs = Math.min(Rs, Rp / 0.8);
      var ya = za.cy + Ra * 0.1;
      geo = { s: { x: zs.cx, y: zs.cy, r: Rs }, a: { x: za.cx, y: ya, r: Ra } };
      if (zm) {
        var ym = zm.cy + Ra * 0.1, tf = Math.max(17, Ra * 0.3);
        s += D.assiette(zm.cx, ym, Ra) + D.traits(zm.cx, ym, Rp, d.den) + D.rond(d.sorte, zm.cx, ym, Rp, d.den, function (i) { return i < d.num; }, 1) + D.tete(d.ami2, zm.cx - Ra * 0.8, ym - Ra * 0.8, Math.max(36, Ra * 0.62), '') +
          '<rect x="' + n(zm.cx + Ra * 0.5) + '" y="' + n(ym - Ra * 1.16) + '" width="' + n(tf * 1.7) + '" height="' + n(tf * 2.5) + '" rx="8" fill="#fff" stroke="' + C.bois2 + '" stroke-width="2"/>' + D.frac(zm.cx + Ra * 0.5 + tf * 0.85, ym - Ra * 1.16 + tf * 1.2, d.num, d.den, tf, C.rouge2);
      }
      // la planche et ce qui reste à servir
      s += Z('planche', 'La planche : il reste ' + (k - S.k) + ' part' + (k - S.k > 1 ? 's' : ''), zs.cx - Rs, zs.cy - Rs, 2 * Rs, 2 * Rs, D.planche(zs.cx, zs.cy, Rs) + (S.n ? D.traits(zs.cx, zs.cy, Rp, S.n, C.bois2) : ''), 'fond');
      if (!S.n) s += D.rond(d.sorte, zs.cx, zs.cy, Rp, 1);
      else {
        for (var i = 0; i < S.n; i++) {
          if (S.dehors.indexOf(i) >= 0) continue;
          var a = D.angles(i, S.n), mi = (a[0] + a[1]) / 2, px = zs.cx + Rp * 0.58 * Math.cos(mi), py = zs.cy + Rp * 0.58 * Math.sin(mi);
          if (tp !== null && +tp === i) { susp = D.part(d.sorte, prise.x - Rp * 0.55 * Math.cos(mi), prise.y - Rp * 0.55 * Math.sin(mi), Rp, i, S.n, 0); continue; }
          s += Z('p' + i, 'Une part sur la planche', px - 22, py - 22, 44, 44, D.part(d.sorte, zs.cx, zs.cy, Rp, i, S.n, Math.max(1.5, Rp * 0.03)), 'objet', true);
        }
      }
      // l'assiette de l'ami
      s += Z('assiette', 'L’assiette ' + F.AMIS[d.ami].du + ' : ' + S.k + ' part' + (S.k > 1 ? 's' : ''), za.cx - Ra, ya - Ra, 2 * Ra, 2 * Ra, D.assiette(za.cx, ya, Ra), 'fond');
      for (var j = 0; j < S.k; j++) {
        var b = D.angles(j, k), mj = (b[0] + b[1]) / 2, qx = za.cx + Rp * 0.58 * Math.cos(mj), qy = ya + Rp * 0.58 * Math.sin(mj);
        if (ts !== null && +ts === j) { susp = D.part(d.sorte, prise.x - Rp * 0.55 * Math.cos(mj), prise.y - Rp * 0.55 * Math.sin(mj), Rp, j, k, 0); continue; }
        s += Z('s' + j, 'Une part dans l’assiette', qx - 22, qy - 22, 44, 44, D.part(d.sorte, za.cx, ya, Rp, j, k, 1), 'objet', true);
      }
      s += D.tete(d.ami, za.cx - Ra * 0.8, ya - Ra * 0.8, Math.max(36, Ra * 0.62), jeu.bloque === 'fin' ? 'joie' : '');
      return s + fantome(susp);
    },
    sert: function (S, i) { if (S.dehors.indexOf(i) < 0) { S.dehors.push(i); S.k = S.dehors.length; sons.pose(); } },
    rend: function (S) { if (S.dehors.length) { S.dehors.pop(); S.k = S.dehors.length; sons.reprend(); } },
    touche: function (id, S, d) {
      if (id.charAt(0) === 'p' && id !== 'planche') T.servir.sert(S, +id.slice(1));
      else if (id.charAt(0) === 's') T.servir.rend(S);
      else if (id === 'planche' && !S.n) oups('Choisis d’abord un couteau, en bas, pour couper en parts égales.', true);
    },
    lache: function (id, x, y, S) {
      if (id.charAt(0) === 'p' && id !== 'planche' && loin(x, y, geo.a.x, geo.a.y) < geo.a.r * 1.25) T.servir.sert(S, +id.slice(1));
      else if (id.charAt(0) === 's' && loin(x, y, geo.a.x, geo.a.y) > geo.a.r * 1.05) T.servir.rend(S);
    },
    bas: function (S, d) {
      var s = '';
      if (!d.fixe) s += '<div class="couteaux" role="group" aria-label="En combien de parts couper ?">' + d.coupes.map(function (c) { return '<button type="button" class="touche coupe" data-b="c' + c + '" aria-pressed="' + (S.n === c) + '" aria-label="Couper en ' + c + '">' + miniCoupe(c) + '<b>' + c + '</b></button>'; }).join('') + '</div>';
      return s + cloche_('Servir');
    },
    bouton: function (b, S) {
      if (b.charAt(0) === 'c') { var c = +b.slice(1); if (S.n !== c) { S.n = c; S.k = 0; S.dehors = []; sons.coupe(); } return; }
      sons.ding(); juger();
    }
  };

  // ── 7 ans : lire et écrire une fraction ──
  function dessinVue(v, r) {
    if (EXTRA[v.f]) return EXTRA[v.f](v, r);
    if (v.f === 'rond') { var Rr = Math.min(r.w, r.h) * 0.46; return D.assiette(r.cx, r.cy, Rr) + D.traits(r.cx, r.cy, Rr * 0.84, v.den) + D.rond(v.sorte, r.cx, r.cy, Rr * 0.84, v.den, function (i) { return i < v.num; }, 1.5); }
    var W = Math.min(r.w * 0.94, 560), H = Math.min(r.h * 0.6, W / v.den * 1.15, 150);
    return D.barre(r.cx - W / 2, r.cy - H / 2, W, H, v.den, function (i) { return i < v.num; }, 'choco');
  }
  // les dessins des grandes recettes
  function barreEn(r, k, num, haut, unites) {      // au-delà de 1, une barre par unité ; unites : la même échelle pour deux barres à comparer
    var V = Math.max(1, Math.ceil(num / k)), U = Math.max(V, unites || 1), W = Math.min(r.w * 0.94, 560), H = Math.min(r.h * (haut || 0.4), 90), e = U > 1 ? Math.min(20, W * 0.05) : 0, w = (W - e * (U - 1)) / U, s = '', u;
    function un(u) { return D.barre(r.cx - W / 2 + u * (w + e), r.cy - H / 2, w, H, k, function (i) { return u * k + i < num; }, 'pizza'); }
    for (u = 0; u < V; u++) s += un(u);
    return s;
  }
  function aider() { return jeu.essais > 0 || jeu.bloque === 'fin'; }      // après une erreur, le dessin en montre plus
  var EXTRA = {
    tas: function (v, r) {      // tout le tas, coupé en paquets
      var t = Math.max(20, Math.min(34, r.h * 0.13)), W = Math.min(r.w * 0.94, 560), y = r.cy - r.h * 0.18, x = r.cx - W / 2;
      return barreEn(R(r.x, r.cy - r.h * 0.06, r.w, r.h * 0.5), v.den, v.num, 0.7) + '<path d="M' + n(x + 3) + ' ' + n(y) + 'v-9H' + n(x + W - 3) + 'v9" fill="none" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"/>' + texteSvg(r.cx, y - 18, v.total, t);
    },
    ronds: function (v, r) {
      var k = Math.ceil(v.num / v.den), c, i, s = '', tf;
      if (v.cache && !jeu.essais && jeu.bloque !== 'fin') {
        tf = Math.min(64, r.w * 0.16, r.h * 0.26);
        return v.e ? texteSvg(r.cx - tf * 1.3, r.cy + tf * 0.35, v.e, tf * 1.2) + texteSvg(r.cx - tf * 0.1, r.cy + tf * 0.32, '+', tf, C.vert2) + D.frac(r.cx + tf * 1.1, r.cy, v.t[0], v.t[1], tf, C.rouge2) : D.frac(r.cx, r.cy, v.t[0], v.t[1], tf * 1.1, C.rouge2);
      }
      c = grille(r, k);
      for (i = 0; i < k; i++) (function (i) { var q = c[i], Rr = Math.min(q.w, q.h) * 0.45; s += D.assiette(q.cx, q.cy, Rr) + D.traits(q.cx, q.cy, Rr * 0.84, v.den) + D.rond(v.sorte, q.cx, q.cy, Rr * 0.84, v.den, function (j) { return i * v.den + j < v.num; }, 1.5); })(i);
      return s;
    },
    egale: function (v, r) {
      var tf = Math.min(44, r.h * 0.16), z = R(r.x, r.y + r.h * 0.45, r.w, r.h * 0.5);
      if (v.m && aider()) return D.frac(r.cx, r.y + r.h * 0.2, v.num, v.den, tf, C.rouge2) + barreEn(R(z.x, r.y + r.h * 0.4, z.w, r.h * 0.28), v.den, v.num, 0.8) + barreEn(R(z.x, r.y + r.h * 0.7, z.w, r.h * 0.28), v.m, v.num * v.m / v.den, 0.8);
      return D.frac(r.cx, r.y + r.h * 0.26, v.num, v.den, tf, C.rouge2) + barreEn(z, v.den, v.num, 0.6);
    },
    deux: function (v, r) {
      var lf = Math.min(90, r.w * 0.2), tf = Math.min(36, r.h * 0.13), s = '', U = Math.ceil(Math.max(v.a[0] / v.a[1], v.b[0] / v.b[1]));
      [[v.a, 0, C.bleu2], [v.b, 1, C.rouge2]].forEach(function (q) {
        var z = R(r.x + lf, r.y + q[1] * r.h / 2, r.w - lf, r.h / 2), f = q[0];
        s += (q[1] ? texteSvg(r.x + lf * 0.12, z.cy + tf * 0.35, v.op ? '\u2212' : '+', tf * 1.2, C.vert2) : '') + D.frac(r.x + lf * 0.62, z.cy, f[0], f[1], tf, q[2]) + (v.m && aider() ? barreEn(z, v.m, f[0] * v.m / f[1], 0.55, U) : barreEn(z, f[1], f[0], 0.55, U));
      });
      return s;
    },
    mot: function (v, r) { var t = Math.min(80, r.h * 0.3, r.w * 0.24); return texteSvg(r.cx, r.cy + t * 0.35, v.t, t, C.rouge2, ' class="chiffre"'); },
    // des olives dans des assiettes : d'abord le tas, puis, après une erreur, le partage tout fait
    plats: function (v, r) {
      var s = '', par = v.t / v.n, pas = Math.min(72, Math.max(30, Math.min(r.w, r.h) * 0.2));
      function tas(z, k) { var p = places(k, dedans(z, 8), pas); return p.map(function (q) { return D.garn(v.sorte, q.x, q.y, p.pas * 0.82); }).join(''); }
      if (v.servi || aider()) {
        grille(r, v.n).forEach(function (c) { var q = Math.min(c.w, c.h) * 0.47, k = q * 0.72; s += (v.secret ? D.rond('nature', c.cx, c.cy, q, 1) : D.assiette(c.cx, c.cy, q)) + tas(R(c.cx - k, c.cy - k, 2 * k, 2 * k), par); });
        return s;
      }
      var z = v.secret ? dedans(r, 6) : R(r.x + 6, r.y + 6, r.w - 12, r.h * 0.6 - 10);
      s = D.bol(z.x, z.y, z.w, z.h) + tas(z, v.t);
      if (!v.secret) grille(R(r.x, r.y + r.h * 0.62, r.w, r.h * 0.38), v.n, v.n).forEach(function (c) { s += D.assiette(c.cx, c.cy, Math.min(c.w, c.h) * 0.46); });
      return s;
    },
    texte: function (v, r) { return texteSvg(r.cx, r.cy + 14, v.t, Math.min(64, r.h * 0.3, r.w / v.t.length * 1.7), C.rouge2); },
    noms: function (v, r) {      // deux cases vides, et leurs noms
      var b = Math.min(r.h * 0.34, r.w * 0.2, 110), dit = !v.cache || aider(), x = dit ? r.x + Math.max(r.w * 0.06, r.cx - r.x - b * 2.4) : r.cx - b / 2, t = Math.min(34, (r.x + r.w - x - b * 1.5) / 7), s = '';
      [[r.cy - b * 1.1, 'numérateur', C.bleu2], [r.cy + b * 0.1, 'dénominateur', C.rouge2]].forEach(function (q) {
        s += '<rect x="' + n(x) + '" y="' + n(q[0]) + '" width="' + n(b) + '" height="' + n(b) + '" rx="' + n(b * 0.2) + '" fill="#fff" stroke="' + q[2] + '" stroke-width="4"/>';
        if (dit) s += '<path d="M' + n(x + b * 1.36) + ' ' + n(q[0] + b / 2) + 'H' + n(x + b * 1.12) + 'm8-7l-8 7 8 7" fill="none" stroke="' + q[2] + '" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/>' + texteSvg(x + b * 1.48, q[0] + b / 2 + t * 0.34, q[1], t, q[2], ' style="text-anchor:start"');
      });
      return s + '<rect x="' + n(x - b * 0.12) + '" y="' + n(r.cy - b * 0.04) + '" width="' + n(b * 1.24) + '" height="' + n(b * 0.08) + '" rx="3" fill="' + C.encre + '"/>';
    },
    mesure: function (v, r) {      // la bande-unité, la baguette, et la règle coupée comme l'unité
      var U = Math.ceil(v.num / v.den), W = Math.min(r.w - 30, 760), u = W / U, x = r.cx - W / 2, h = Math.min(r.h * 0.17, 64), y = r.cy - h * 2, s = '', i, yr = y + h * 2.95, t = Math.max(18, Math.min(30, h * 0.6));
      for (i = 0; i < v.den; i++) s += '<rect x="' + n(x + i * u / v.den) + '" y="' + n(y) + '" width="' + n(u / v.den) + '" height="' + n(h) + '" fill="#bfe5a8" stroke="' + C.vert2 + '" stroke-width="2.500"/>';
      s += D.objet('baguette', x, y + h * 1.5, u * v.num / v.den, h * 1.15) + '<path d="M' + n(x) + ' ' + n(yr) + 'H' + n(x + W) + '" stroke="' + C.encre + '" stroke-width="3.500" stroke-linecap="round"/>';
      for (i = 0; i <= U * v.den; i++) { var g = i % v.den === 0, q = x + i * u / v.den; s += '<path d="M' + n(q) + ' ' + n(yr - (g ? 11 : 6)) + 'V' + n(yr + (g ? 11 : 6)) + '" stroke="' + C.encre + '" stroke-width="' + (g ? 3.5 : 2.4) + '" stroke-linecap="round"/>' + (g ? texteSvg(q, yr + 14 + t * 0.85, i / v.den, t, C.encre, ' class="chiffre"') : ''); }
      return s;
    },
    cent: function (v, r) {      // un gâteau carré en dix bandes, ou en cent petits carrés
      var c = Math.min(r.w * 0.92, r.h * 0.92, 460), x = r.cx - c / 2, y = r.cy - c / 2, u = c / 10, fin = v.den === 100 || v.m && aider(), k = v.den === 100 ? v.num : 10 * v.num, s = '', i, j;
      if (!fin) { for (i = 0; i < 10; i++) s += '<rect x="' + n(x + i * u) + '" y="' + n(y) + '" width="' + n(u) + '" height="' + n(c) + '" fill="' + (i < v.num ? C.rouge : '#fff4dc') + '" stroke="' + C.bois2 + '" stroke-width="2"/>'; return s; }
      for (i = 0; i < 10; i++) for (j = 0; j < 10; j++) s += '<rect x="' + n(x + i * u) + '" y="' + n(y + j * u) + '" width="' + n(u) + '" height="' + n(u) + '" fill="' + (i * 10 + j < k ? C.rouge : '#fff4dc') + '" stroke="' + C.bois2 + '" stroke-width="1"/>';
      for (i = 0; i <= 10; i++) s += '<path d="M' + n(x + i * u) + ' ' + n(y) + 'v' + n(c) + '" stroke="' + C.bois2 + '" stroke-width="2.500"/>';
      return s;
    },
    fois: function (v, r) { return grille(r, v.n).map(function (c) { return barreEn(dedans(c, 4), v.den, v.num, 0.6); }).join(''); },
    frac: function (v, r) { return D.frac(r.cx, r.cy, v.num, v.den, Math.min(80, r.h * 0.26, r.w * 0.2), C.rouge2); },
    litre: function (v, r) {      // le verre doseur : 1 litre, une marque tous les 100 millilitres
      var H = Math.min(r.h * 0.84, 380), W = Math.min(H * 0.7, r.w * 0.5), x = r.cx - W * 0.7, y = r.cy - H / 2, f = v.num / v.den, s, i, t = Math.max(15, Math.min(26, H * 0.08));
      s = '<rect x="' + n(x) + '" y="' + n(y + H * (1 - f)) + '" width="' + n(W) + '" height="' + n(H * f) + '" rx="4" fill="#f3e2c0" stroke="#d9b877" stroke-width="3"/><path d="M' + n(x) + ' ' + n(y - 6) + 'V' + n(y + H) + 'h' + n(W) + 'V' + n(y - 6) + '" fill="rgba(120,190,230,.16)" stroke="' + C.bleu2 + '" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/>';
      for (i = 1; i <= 10; i++) s += '<path d="M' + n(x + W) + ' ' + n(y + H * (1 - i / 10)) + 'h' + (i % 5 ? -16 : -30) + '" stroke="' + C.bleu2 + '" stroke-width="3" stroke-linecap="round"/>' + (i % 5 ? '' : texteSvg(x + W + t * 0.6, y + H * (1 - i / 10) + t * 0.34, i === 5 ? '500\u00a0mL' : '1\u00a0L', t, C.bleu2, ' style="text-anchor:start"'));
      return s;
    },
    aire: function (v, r) { var W = Math.min(r.w * 0.9, r.h * 1.15, 420), H = Math.min(r.h * 0.84, W * 0.8); return D.aire(r.cx - W / 2, r.cy - H / 2, W, H, v.a, v.b); }
  };
  function fracHtml(a, b) { return '<span class="fr"><b>' + a + '</b><b>' + b + '</b></span>'; }
  T.qcm = {
    dessin: function (S, d, w, h) { var m = marge(w, h); return dessinVue(d.vue, R(m, m, w - 2 * m, h - 2 * m)); },
    bas: function (S, d) {
      return '<div class="reponses">' + d.choix.map(function (c, i) { return '<button type="button" class="touche rep' + (jeu.essais >= 3 && i === d.bon ? ' appel' : '') + '" data-b="q' + i + '"' + (S.faux[i] ? ' disabled' : '') + ' aria-label="' + F.mots(c[0], c[1]) + '">' + fracHtml(c[0], c[1]) + '</button>'; }).join('') + '</div>';
    },
    bouton: function (b, S, d) {
      S.rep = +b.slice(1); sons.tic();
      var r = F.juge(d, S);
      if (r.ok) gagne(r.mot); else { S.faux[S.rep] = true; oups(r.aide); }
    }
  };
  // les deux cases de la fraction à écrire, et le pavé de chiffres
  function casesFraction(S, r, actif) {
    var b = Math.max(46, Math.min(r.w * 0.8, r.h * 0.4, 104)), x = r.cx - b / 2, y1 = r.cy - b - b * 0.09, y2 = r.cy + b * 0.09, s = '';
    [['haut', y1, 'En haut'], ['bas', y2, 'En bas']].forEach(function (c) {
      var ici = actif && S.actif === c[0];
      s += Z(c[0], c[2] + ' : ' + (S[c[0]] || 'vide'), x, c[1], b, b, '<rect class="case' + (ici ? ' ici' : '') + (actif ? '' : ' attend') + '" x="' + n(x) + '" y="' + n(c[1]) + '" width="' + n(b) + '" height="' + n(b) + '" rx="' + n(b * 0.2) + '"/>' +
        texteSvg(r.cx, c[1] + b * (S[c[0]].length > 2 ? 0.64 : 0.74), S[c[0]], b * (S[c[0]].length > 3 ? 0.38 : S[c[0]].length > 2 ? 0.48 : 0.68), C.encre, ' class="chiffre"'), 'champ');
    });
    return s + '<rect x="' + n(r.cx - b * 0.62) + '" y="' + n(r.cy - b * 0.04) + '" width="' + n(b * 1.24) + '" height="' + n(b * 0.08) + '" rx="' + n(b * 0.04) + '" fill="' + C.encre + '"/>';
  }
  function pave() {
    var s = '<div class="pave">';
    [1, 2, 3, 4, 5, 6, 7, 8, 9, 0].forEach(function (c) { s += '<button type="button" class="touche" data-b="n' + c + '">' + c + '</button>'; });
    return s + '<button type="button" class="touche gris" data-b="eff" aria-label="Effacer">' + EFFACE + '</button><button type="button" class="touche ok" data-b="ok" aria-label="Valider">' + COCHE + '</button></div>';
  }
  function tape(b, S) {
    var f = S.actif;
    if (b === 'eff') { if (S[f] === '' && f === 'bas') S.actif = 'haut'; else S[f] = S[f].slice(0, -1); sons.reprend(); return true; }
    if (b.charAt(0) === 'n') {
      var c = b.slice(1);
      S[f] = S[f].length >= (S.seul ? 3 : jeu.d.den > 99 ? String(jeu.d.den).length : 2) || S[f] === '0' ? c : S[f] + c; sons.tic();
      if (f === 'haut' && !S.seul && S.haut.length === (jeu.d.type === 'calcul' ? jeu.d.den > 99 ? 3 : jeu.d.num > 9 ? 2 : 1 : 1) && S.bas === '') S.actif = 'bas';
      return true;
    }
    return false;
  }
  T.ecrire = {
    dessin: function (S, d, w, h) {
      var m = marge(w, h), z = partager(w, h, large(w, h) ? 0.66 : 0.52, m);
      return dessinVue(d.vue, z[0]) + casesFraction(S, z[1], true);
    },
    pave: function () { return true; },
    touche: function (id, S) { if (id === 'haut' || id === 'bas') { S.actif = id; sons.tic(); } },
    bas: function () { return pave(); },
    bouton: function (b, S, d) {
      if (tape(b, S)) return;
      var r = F.juge(d, S);
      if (r.ok) gagne(r.mot);
      else if (S.haut !== '' && S.bas !== '' && jeu.essais >= 3) { jeu.essais++; sons.oups(); donner(d.num, d.den); }
      else oups(r.aide, S.haut === '' || S.bas === '');
    }
  };

  // ── 9 ans et plus : une fraction à calculer, ou un nombre tout seul ──
  T.calcul = {
    dessin: function (S, d, w, h) { return T.ecrire.dessin(S, d, w, h); }, pave: function () { return true; }, touche: function (id, S) { T.ecrire.touche(id, S); }, bas: function () { return pave(); },
    bouton: function (b, S, d) {
      if (tape(b, S)) return;
      var r = F.juge(d, S), vide = S.haut === '' || !S.seul && S.bas === '';
      if (r.ok) gagne(r.mot);
      else if (!vide && !r.proche && jeu.essais >= 3) { jeu.essais++; sons.oups(); if (S.seul) donner(d.rep); else donner(d.num, d.den); }
      else { oups(r.aide, vide || r.proche); if (!vide && !r.proche) { S.haut = S.bas = ''; S.actif = 'haut'; } }
    }
  };
  T.nombre = {
    dessin: function (S, d, w, h) {
      var m = marge(w, h), z = partager(w, h, large(w, h) ? 0.66 : 0.62, m), b = Math.max(56, Math.min(z[1].h * 0.7, 104)), l = Math.min(z[1].w * 0.9, b * 2);
      return dessinVue(d.vue, z[0]) + Z('haut', 'Ta réponse : ' + (S.haut || 'vide'), z[1].cx - l / 2, z[1].cy - b / 2, l, b, '<rect class="case ici" x="' + n(z[1].cx - l / 2) + '" y="' + n(z[1].cy - b / 2) + '" width="' + n(l) + '" height="' + n(b) + '" rx="' + n(b * 0.2) + '"/>' +
        texteSvg(z[1].cx, z[1].cy + b * 0.24, S.haut, b * 0.68, C.encre, ' class="chiffre"'), 'champ');
    },
    pave: T.calcul.pave, touche: function () {}, bas: T.calcul.bas, bouton: T.calcul.bouton
  };

  // ── 7 ans : comparer ──
  T.comparer = {
    dessin: function (S, d, w, h) {
      var m = marge(w, h), L = large(w, h), eg = Math.max(52, Math.min(w, h) * 0.13), s = '', cg, cd, ce;
      if (L) { var cw = (w - 2 * m - eg - 2 * m) / 2; cg = R(m, m, cw, h - 2 * m); cd = R(w - m - cw, m, cw, h - 2 * m); ce = { x: w / 2, y: h / 2 }; }
      else { var ch = (h - 4 * m - eg) / 2; cg = R(m, m, w - 2 * m, ch); cd = R(m, h - m - ch, w - 2 * m, ch); ce = { x: w / 2, y: h / 2 }; }
      var vue = d.vue || (S.montre ? 'barre' : '');
      [['g', cg, d.g, d.amis[0]], ['d', cd, d.dr, d.amis[1]]].forEach(function (q) {
        var r = q[1], f = q[2], cote = r.w > r.h * 1.25, hs, tf, g = '', zone, coul = q[0] === 'g' ? C.bleu2 : C.rouge2;
        g += '<rect class="carte" x="' + n(r.x) + '" y="' + n(r.y) + '" width="' + n(r.w) + '" height="' + n(r.h) + '" rx="18"/>';
        if (cote) {
          var lw = Math.min(r.w * 0.3, 150); hs = Math.min(lw * 0.7, r.h * 0.42, 84); tf = Math.min(hs * 0.5, r.h * 0.19, 54);
          g += D.tete(q[3], r.x + lw / 2 + 4, r.y + r.h * 0.27, hs, jeu.bloque === 'fin' && S.rep === q[0] ? 'joie' : '') + D.frac(r.x + lw / 2 + 4, r.y + r.h * 0.7, f[0], f[1], tf, coul);
          zone = R(r.x + lw + 8, r.y + 8, r.w - lw - 18, r.h - 16);
        } else {
          hs = Math.min(r.w * 0.36, r.h * 0.26, 84); tf = Math.min(r.w * 0.2, hs * 0.5, 54);
          g += D.tete(q[3], r.x + r.w * 0.3, r.y + hs * 0.62 + 6, hs, jeu.bloque === 'fin' && S.rep === q[0] ? 'joie' : '') + D.frac(r.x + r.w * 0.7, r.y + hs * 0.62 + 6, f[0], f[1], tf, coul);
          zone = R(r.x + 8, r.y + hs * 1.2 + 10, r.w - 16, r.h - hs * 1.2 - 18);
        }
        if (vue === 'rond') { var Rr = Math.min(zone.w, zone.h) * 0.46; g += D.assiette(zone.cx, zone.cy, Rr) + D.traits(zone.cx, zone.cy, Rr * 0.84, f[1]) + D.rond(d.sorte, zone.cx, zone.cy, Rr * 0.84, f[1], function (i) { return i < f[0]; }, 1); }
        else if (vue === 'barre') { var bh = Math.min(zone.h * 0.5, zone.w / 8 * 1.1, 70); g += D.barre(zone.x, zone.cy - bh / 2, zone.w, bh, f[1], function (i) { return i < f[0]; }, 'pizza'); }
        else g += texteSvg(zone.cx, zone.cy + zone.h * 0.12, '?', Math.min(zone.h * 0.5, 70), '#e3cfa9');
        s += Z(q[0], 'La part ' + F.AMIS[q[3]].du + ' : ' + F.mots(f[0], f[1]), r.x, r.y, r.w, r.h, g, 'choix' + (jeu.bloque === 'fin' && S.rep === q[0] ? ' bon' : ''));
      });
      s += Z('=', 'Les deux parts sont égales', ce.x - eg / 2, ce.y - eg / 2, eg, eg, '<circle class="egal" cx="' + n(ce.x) + '" cy="' + n(ce.y) + '" r="' + n(eg / 2) + '"/><path d="M' + n(ce.x - eg * 0.22) + ' ' + n(ce.y - eg * 0.11) + 'h' + n(eg * 0.44) + 'M' + n(ce.x - eg * 0.22) + ' ' + n(ce.y + eg * 0.11) + 'h' + n(eg * 0.44) + '" stroke="' + C.encre + '" stroke-width="' + n(eg * 0.1) + '" stroke-linecap="round"/>', 'choix' + (jeu.bloque === 'fin' && S.rep === '=' ? ' bon' : ''));
      return s;
    },
    touche: function (id, S, d) {
      S.rep = id; sons.tic();
      var r = F.juge(d, S);
      if (r.ok) { S.montre = true; gagne(r.mot); } else { S.montre = true; oups(r.aide); }
    }
  };

  // ── 7 ans : la fraction d'une quantité ──
  T.quantite = {
    dessin: function (S, d, w, h) {
      var m = marge(w, h), z = partager(w, h, 0.52, m), pas = pasDe(w, h), Rr = Math.min(z[0].w, z[0].h) * 0.45, s = '', to = tenu('o'), susp = '', pos = [], i, nb = 0;
      var g = F.GARN[d.sorte], par = d.total / d.den, tg = Math.max(24, Math.min(pas * 0.7, Rr * 0.3));
      geo = { x: z[0].cx, y: z[0].cy, r: Rr, bol: z[1] };
      s += Z('pizza', 'La pizza : ' + compte(S.sur, true) + ' ' + g.des, z[0].cx - Rr, z[0].cy - Rr, 2 * Rr, 2 * Rr, D.planche(z[0].cx, z[0].cy, Rr) + D.rond('nature', z[0].cx, z[0].cy, Rr * 0.88, 1), 'fond');
      s += Z('bol', 'Le bol', z[1].x, z[1].y, z[1].w, z[1].h, D.bol(z[1].x, z[1].y, z[1].w, z[1].h), 'fond');
      if (S.groupes) {
        grille(dedans(z[1], 6), d.den).forEach(function (c, j) {
          var r = dedans(c, 3), pp = places(par, dedans(r, 3), pas);
          s += '<rect class="paquet" x="' + n(r.x) + '" y="' + n(r.y) + '" width="' + n(r.w) + '" height="' + n(r.h) + '" rx="12"/>';
          for (var q = 0; q < par; q++) pos[j * par + q] = pp[q];
        });
      } else pos = places(d.total, dedans(z[1], 8), pas);
      for (i = 0; i < d.total; i++) {
        var p = pos[i];
        if (S.sur[i]) { p = nb < 9 ? D.pol(z[0].cx, z[0].cy, Rr * 0.6, -Math.PI / 2 + nb * TAU / 9) : D.pol(z[0].cx, z[0].cy, Rr * 0.22, -Math.PI / 2 + (nb - 9) * TAU / 3); p = { x: p[0], y: p[1] }; nb++; }
        if (to !== null && +to === i) { susp = D.garn(d.sorte, prise.x, prise.y, tg * 1.25); continue; }
        s += Z('o' + i, cap1(g.un) + (S.sur[i] ? ' sur la pizza' : ' dans le bol'), p.x - tg / 2, p.y - tg / 2, tg, tg, D.garn(d.sorte, p.x, p.y, tg), 'objet', true);
      }
      return s + fantome(susp);
    },
    touche: function (id, S) { if (id.charAt(0) === 'o') { var i = +id.slice(1); S.sur[i] = !S.sur[i]; if (S.sur[i]) sons.plop(); else sons.reprend(); } },
    lache: function (id, x, y, S) {
      var i = +id.slice(1), avant = S.sur[i];
      if (loin(x, y, geo.x, geo.y) < geo.r * 1.1) S.sur[i] = true; else if (contient(geo.bol, x, y)) S.sur[i] = false;
      if (S.sur[i] !== avant) { if (S.sur[i]) sons.plop(); else sons.reprend(); }
    },
    bas: function () { return cloche_('C’est prêt\u00a0!'); },
    bouton: function (b, S, d) { sons.ding(); var r = juger(); if (!r.ok && r.groupes) S.groupes = true; }
  };

  // ── 7 ans : additionner ──
  T.addition = {
    dessin: function (S, d, w, h) {
      var m = marge(w, h), L = large(w, h), za, zb, zt, zc, s = '', pret = S.a >= d.a && S.b >= d.b, tA = tenu('A'), tB = tenu('B'), susp = '';
      if (L) { var u = (w - 2 * m) / 3.75; za = R(m, m, u, h - 2 * m); zb = R(m + u, m, u, h - 2 * m); zt = R(m + 2 * u, m, u * 1.1, h - 2 * m); zc = R(m + 3.1 * u, m, u * 0.65, h - 2 * m); }
      else { var h1 = (h - 2 * m) * 0.46; za = R(m, m, (w - 2 * m) / 2, h1); zb = R(w / 2, m, (w - 2 * m) / 2, h1); zt = R(m, m + h1, (w - 2 * m) * 0.64, h - 2 * m - h1); zc = R(m + (w - 2 * m) * 0.64, m + h1, (w - 2 * m) * 0.36, h - 2 * m - h1); }
      var Ra = Math.min(za.w * 0.42, za.h * 0.34), Rt = Math.min(zt.w * 0.44, zt.h * 0.46), Rp = Math.min(Ra, Rt) * 0.84, tf = Math.max(16, Ra * 0.3), ya = za.cy - tf * 0.9;
      geo = { x: zt.cx, y: zt.cy, r: Rt };
      [['A', za, d.a, S.a], ['B', zb, d.b, S.b]].forEach(function (q) {
        var z = q[1], reste = q[2] - q[3], g = D.assiette(z.cx, ya, Ra) + D.traits(z.cx, ya, Rp, d.den), tient = (q[0] === 'A' ? tA : tB) !== null;
        g += D.rond(d.sorte, z.cx, ya, Rp, d.den, function (i) { return i < reste - (tient ? 1 : 0); }, 1);
        if (tient && reste > 0) { var a = D.angles(reste - 1, d.den), mi = (a[0] + a[1]) / 2; susp = D.part(d.sorte, prise.x - Rp * 0.55 * Math.cos(mi), prise.y - Rp * 0.55 * Math.sin(mi), Rp, reste - 1, d.den, 0); }
        s += Z(q[0], 'Assiette : ' + reste + ' part' + (reste > 1 ? 's' : ''), z.cx - Ra, ya - Ra, 2 * Ra, 2 * Ra, g, reste > 0 ? 'objet' : 'fond', reste > 0);
        s += D.frac(z.cx, ya + Ra + tf * 1.25, q[2], d.den, tf, q[0] === 'A' ? C.bleu2 : C.rouge2);
      });
      s += texteSvg(L ? za.x + za.w : w / 2, ya + Ra * 0.2, '+', Ra * 0.7, C.vert2);
      var nb = S.a + S.b;
      s += Z('plat', 'Le grand plat : ' + nb + ' part' + (nb > 1 ? 's' : ''), zt.cx - Rt, zt.cy - Rt, 2 * Rt, 2 * Rt, D.planche(zt.cx, zt.cy, Rt) + D.traits(zt.cx, zt.cy, Rp, d.den, C.bois2) + D.rond(d.sorte, zt.cx, zt.cy, Rp, d.den, function (i) { return i < nb; }, 1), 'fond');
      s += texteSvg(zc.x + zc.w * 0.14, zc.cy + Ra * 0.2, '=', Ra * 0.6, C.encre);
      s += casesFraction(S, R(zc.x + zc.w * 0.3, zc.y, zc.w * 0.7, zc.h), pret);
      return s + fantome(susp);
    },
    pave: function (S, d) { return S.a >= d.a && S.b >= d.b; },
    porte: function (S, d, id) {
      var k = id === 'A' ? 'a' : 'b';
      if (S[k] < d[k]) { S[k]++; sons.pose(); if (S.a >= d.a && S.b >= d.b) { var t = 'Toutes les parts sont là. Écris maintenant la somme' + (d.k ? '.' : '\u00a0: en haut, les parts\u00a0; en bas, ' + d.den + ', car ce sont des ' + F.PARTS[d.den] + (d.den === 3 ? '' : 's') + '.'); ecrire(t, ''); dire(t); } }
    },
    touche: function (id, S, d) {
      if (id === 'A' || id === 'B') T.addition.porte(S, d, id);
      else if ((id === 'haut' || id === 'bas') && T.addition.pave(S, d)) { S.actif = id; sons.tic(); }
      else if (id === 'haut' || id === 'bas') oups('Glisse d’abord toutes les parts dans le grand plat.', true);
    },
    lache: function (id, x, y, S, d) { if ((id === 'A' || id === 'B') && loin(x, y, geo.x, geo.y) < geo.r * 1.25) T.addition.porte(S, d, id); },
    bas: function (S, d) { return T.addition.pave(S, d) ? pave() : ''; },
    bouton: function (b, S, d) {
      if (tape(b, S)) return;
      var r = F.juge(d, S);
      if (r.ok) gagne(r.mot);
      else if (S.haut !== '' && S.bas !== '' && jeu.essais >= 3) { jeu.essais++; sons.oups(); donner(d.a + d.b, d.den); }
      else oups(r.aide, S.haut === '' || S.bas === '');
    }
  };

  // ── enlever des parts : l'ami mange les siennes, on écrit ce qui reste ──
  T.reste = {
    dessin: function (S, d, w, h) {
      var m = marge(w, h), L = large(w, h), za, zb, zc, s = '', pret = S.k >= d.b, tA = tenu('A') !== null, susp = '', reste = d.a - S.k;
      if (L) { var u = (w - 2 * m) / 3; za = R(m, m, u * 1.1, h - 2 * m); zb = R(m + 1.1 * u, m, u, h - 2 * m); zc = R(m + 2.1 * u, m, u * 0.9, h - 2 * m); }
      else { var h1 = (h - 2 * m) * 0.54; za = R(m, m, (w - 2 * m) / 2, h1); zb = R(w / 2, m, (w - 2 * m) / 2, h1); zc = R(m + (w - 2 * m) * 0.2, m + h1, (w - 2 * m) * 0.6, h - 2 * m - h1); }
      var Ra = Math.min(za.w * 0.46, za.h * 0.42, zb.w * 0.46), Rp = Ra * 0.84, hs = Math.max(36, Ra * 0.6), yb = zb.cy + hs * 0.2;
      geo = { x: zb.cx, y: yb, r: Ra };
      s += Z('A', 'Le plat : ' + reste + ' part' + (reste > 1 ? 's' : ''), za.cx - Ra, yb - Ra, 2 * Ra, 2 * Ra, D.planche(za.cx, yb, Ra) + D.traits(za.cx, yb, Rp, d.den, C.bois2) + D.rond(d.sorte, za.cx, yb, Rp, d.den, function (i) { return i < reste - (tA ? 1 : 0); }, 1), pret ? 'fond' : 'objet', !pret);
      if (tA && reste > 0) { var a = D.angles(reste - 1, d.den), mi = (a[0] + a[1]) / 2; susp = D.part(d.sorte, prise.x - Rp * 0.55 * Math.cos(mi), prise.y - Rp * 0.55 * Math.sin(mi), Rp, reste - 1, d.den, 0); }
      s += Z('B', 'L’assiette ' + F.AMIS[d.ami].du + ' : ' + S.k + ' part' + (S.k > 1 ? 's' : ''), zb.cx - Ra, yb - Ra, 2 * Ra, 2 * Ra, D.assiette(zb.cx, yb, Ra) + D.rond(d.sorte, zb.cx, yb, Rp, d.den, function (i) { return i < S.k; }, 1), 'fond');
      s += D.tete(d.ami, zb.cx - Ra * 0.72, yb - Ra * 0.86, hs, jeu.bloque === 'fin' ? 'joie' : '');
      s += casesFraction(S, zc, pret);
      return s + fantome(susp);
    },
    pave: function (S, d) { return S.k >= d.b; },
    donne: function (S, d) {
      if (S.k >= d.b) return;
      S.k++; sons.pose();
      if (S.k >= d.b) { var t = F.AMIS[d.ami].le + ' a toutes ses parts. Écris la fraction qui reste dans le plat.'; t = cap1(t); ecrire(t, ''); dire(t); }
    },
    touche: function (id, S, d) {
      if (id === 'A') T.reste.donne(S, d);
      else if (id === 'haut' || id === 'bas') { if (S.k >= d.b) { S.actif = id; sons.tic(); } else oups(F.juge(d, S).aide, true); }
    },
    lache: function (id, x, y, S, d) { if (id === 'A' && loin(x, y, geo.x, geo.y) < geo.r * 1.25) T.reste.donne(S, d); },
    bas: function (S, d) { return S.k >= d.b ? pave() : ''; },
    bouton: function (b, S, d) {
      if (tape(b, S)) return;
      var r = F.juge(d, S);
      if (r.ok) gagne(r.mot);
      else if (S.haut !== '' && S.bas !== '' && jeu.essais >= 3) { jeu.essais++; sons.oups(); donner(d.a - d.b, d.den); }
      else oups(r.aide, S.haut === '' || S.bas === '');
    }
  };

  // ── ranger des fractions : on touche la plus petite, puis celle d'après ──
  T.ranger = {
    dessin: function (S, d, w, h) {
      var m = marge(w, h), k = d.cartes.length, L = large(w, h), cells = grille(R(m / 2, m / 2, w - m, h - m), k, L ? k > 3 && h > w * 0.5 ? 2 : k : k > 3 ? 2 : 1), U = Math.max.apply(null, d.cartes.map(function (c) { return Math.ceil(c[0] / c[1]); })), bandes = d.vue || aider(), ordre = F.resoudre(d).ordre;
      return cells.map(function (c, i) {
        var r = dedans(c, m / 2), f = d.cartes[i], rang = S.ordre.indexOf(i), cote = r.w > r.h * 1.5, tf = Math.min(50, r.h * (cote ? 0.3 : 0.17), r.w * 0.2), g, z, e = U > 1 ? 14 : 0, bw, bh, u;
        g = '<rect class="carte" x="' + n(r.x) + '" y="' + n(r.y) + '" width="' + n(r.w) + '" height="' + n(r.h) + '" rx="18"/>';
        z = cote ? R(r.x + r.w * 0.3, r.y, r.w * 0.66, r.h) : R(r.x + 10, r.y + r.h * 0.5, r.w - 20, r.h * 0.42);
        g += cote && bandes ? D.frac(r.x + r.w * 0.17, r.cy, f[0], f[1], tf, C.rouge2) : D.frac(r.cx, bandes ? r.y + r.h * 0.3 : r.cy, f[0], f[1], bandes ? tf : tf * 1.3, C.rouge2);
        if (bandes) { bw = (z.w - e * (U - 1)) / U; bh = Math.min(z.h * 0.5, 54); for (u = 0; u < Math.ceil(f[0] / f[1]); u++) (function (u) { g += D.barre(z.x + u * (bw + e), z.cy - bh / 2, bw, bh, f[1], function (j) { return u * f[1] + j < f[0]; }, 'pizza'); })(u); }
        if (rang >= 0) g += '<circle cx="' + n(r.x + 26) + '" cy="' + n(r.y + 26) + '" r="19" fill="' + C.vert + '"/>' + texteSvg(r.x + 26, r.y + 34, rang + 1, 24, '#fff', ' class="chiffre"');
        return Z('c' + i, F.mots(f[0], f[1]), r.x, r.y, r.w, r.h, g, 'choix' + (rang >= 0 ? ' bon' : jeu.essais >= 3 && ordre[S.ordre.length] === i ? ' appel' : ''));
      }).join('');
    },
    touche: function (id, S, d) {
      var i = +id.slice(1); if (S.ordre.indexOf(i) >= 0) return;
      if (F.resoudre(d).ordre[S.ordre.length] !== i) { oups(d.aide); return; }
      S.ordre.push(i); sons.pose();
      var r = F.juge(d, S); if (r.ok) gagne(r.mot);
    }
  };

  // ── 7 ans : la bande graduée ──
  T.bande = {
    dessin: function (S, d, w, h) {
      var mx = Math.max(26, w * 0.06), x0 = mx, x1 = w - mx, U = (x1 - x0) / d.max, pas = U / d.grad, hb = borne(h * 0.2, 34, 76), yl = h * 0.5 + hb * 0.9, yb = yl - hb - 10, s = '', j, u;
      var tc = Math.max(20, Math.min(34, h * 0.09)), rs = borne(h * 0.28, 60, 120);
      geo = { x0: x0, pas: pas, max: d.max * d.grad };
      var piste = '';
      piste += '<g opacity=".32">'; for (u = 0; u < d.max; u++) piste += D.barre(x0 + u * U, yb, U, hb, d.grad, function () { return true; }, 'pizza'); piste += '</g>';
      for (u = 0; u < d.max; u++) piste += D.barre(x0 + u * U, yb, U, hb, d.grad, function (i) { return u * d.grad + i < S.pos; }, 'pizza', true);
      piste += '<path d="M' + n(x0) + ' ' + n(yl) + 'H' + n(x1) + '" stroke="' + C.encre + '" stroke-width="3.500" stroke-linecap="round"/>';
      for (j = 0; j <= d.max * d.grad; j++) {
        var x = x0 + j * pas, gros = j % d.grad === 0;
        piste += '<path d="M' + n(x) + ' ' + n(yl - (gros ? 11 : 6)) + 'V' + n(yl + (gros ? 11 : 6)) + '" stroke="' + C.encre + '" stroke-width="' + (gros ? 3.5 : 2.4) + '" stroke-linecap="round"/>';
        if (gros) piste += texteSvg(x, yl + 14 + tc * 0.9, j / d.grad, tc, C.encre, ' class="chiffre"');
      }
      s += Z('piste', 'La bande graduée', x0 - 10, yb - 4, x1 - x0 + 20, yl + 14 + tc - yb + 8, piste, 'fond');
      var xp = x0 + S.pos * pas;
      s += Z('roul', 'La roulette (flèches pour la déplacer)', xp - 28, yb - rs, 56, rs + hb + 16,
        '<path d="M' + n(xp) + ' ' + n(yb) + 'V' + n(yl) + '" stroke="' + C.rouge2 + '" stroke-width="3" stroke-linecap="round"/><circle cx="' + n(xp) + '" cy="' + n(yl) + '" r="7" fill="' + C.rouge + '" stroke="#fff" stroke-width="2.500"/>' + D.roulette(xp, yb + 2, rs * 0.92), 'outil', true);
      return s;
    },
    vers: function (S, x) { var p = borne(Math.round((x - geo.x0) / geo.pas), 0, geo.max); if (p !== S.pos) { S.pos = p; sons.tic(); } },
    glisse: function (id, x, y, S) { T.bande.vers(S, x); },
    touche: function (id, S) { if (id === 'piste') T.bande.vers(S, point.x); },
    fleche: function (dx, dy, S, d) { var p = borne(S.pos + dx, 0, d.max * d.grad); if (p !== S.pos) { S.pos = p; sons.tic(); } },
    bas: function () { return cloche_('C’est là\u00a0!'); },
    bouton: function () { sons.ding(); juger(); }
  };

  /* ───────── la fête à la fin d'une activité ───────── */
  function feter() {
    toutArreter();
    var a = jeu.act, deja = estFait(a), paquet = '', offert = false, nb, raison, suivant = -1;
    if (!deja) { memo.fait[age].push(a.id); }
    nb = memo.fait[age].length;
    // toutes les trois activités terminées : un paquet de cartes, une seule fois par palier et par âge
    raison = 'fractions-' + age + '-' + Math.floor(nb / 3);
    if (!deja && nb % 3 === 0 && !memo.paquets[raison]) {
      var demande = false;
      try { if (window.Paquet && window.Paquet.donner) { paquet = window.Paquet.donner(String(age), raison) || ''; demande = true; } } catch (e) { paquet = ''; }
      memo.paquets[raison] = demande ? 1 : 0; offert = true;
    }
    noter();
    reprendre(m0); suivant = prochaine();
    var tout = finie(m0), monter1 = tout && m0 < 5;
    $('#fete').innerHTML = '<div class="carton"><div class="chef">' + D.svg(D.pipoGrand('joie'), '0 0 120 130') + '</div><div class="etoiles" aria-hidden="true"><i>★</i><i>★</i><i>★</i></div>' +
      '<h2>' + (tout && !deja ? 'Toute la carte est réussie\u00a0!' : 'Bravo\u00a0!') + '</h2><p>' + (tout && !deja ? 'Tu partages et tu coupes comme un vrai pizzaïolo.' : 'Activité réussie\u00a0: ' + a.nom.replace(/\u00a0\?$/, '') + '.') + '</p>' +
      (offert ? '<div class="cadeau"><span class="cartes" aria-hidden="true"><i></i><i></i><i></i></span><p><b>' + nb + ' activités réussies\u00a0!</b>' +
        (paquet ? ' Tu gagnes un paquet de cartes.</p><a class="btn or" href="' + paquet + '">Ouvrir mon paquet</a>' : ' Quel beau travail\u00a0!</p>') + '</div>' : '') +
      '<div class="suite">' + (suivant >= 0 ? '<button type="button" class="btn" id="suivant">Activité suivante</button>' : monter1 ? '<button type="button" class="btn" id="plusHaut">Étape suivante</button>' : '') + '<button type="button" class="btn clair" id="encore">Rejouer</button><button type="button" class="btn clair" id="versCarte">La pizzeria</button></div></div>';
    montrer('fete');
    sons.bravo();
    var r = $('#fete .carton').getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + 40, 26);
    direHors('Bravo\u00a0! ' + (tout && !deja ? 'Toute la carte est réussie\u00a0!' : 'Activité réussie\u00a0!') + (offert && paquet ? ' Et tu gagnes un paquet de cartes\u00a0!' : '') + (!m0 && (suivant >= 0 || monter1) ? ' Touche le bouton rouge pour continuer.' : ''));
    if ($('#suivant')) $('#suivant').addEventListener('click', function () { audio(); lancer(suivant); });
    if ($('#plusHaut')) $('#plusHaut').addEventListener('click', function () { audio(); choisirMarche(m0 + 1); });
    $('#encore').addEventListener('click', function () { audio(); lancer(jeu.i); });
    $('#versCarte').addEventListener('click', function () { audio(); carte(a.id); });
    var b = $('#suivant') || $('#plusHaut') || $('#versCarte'); if (b) b.focus({ preventScroll: true });
  }

  /* ───────── les boutons de toujours ───────── */
  $('#age4').addEventListener('click', function () { audio(); choisirAge(4); });
  $('#age7').addEventListener('click', function () { audio(); choisirAge(7); });
  $('#plats').addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('.plat'); if (!b || b.disabled) return;
    audio(); lancer(+b.getAttribute('data-i'));
  });
  $('#marches').addEventListener('click', function (ev) { var b = ev.target.closest && ev.target.closest('.marche'); if (b) { audio(); choisirMarche(+b.getAttribute('data-m')); $('.marche.ici').focus({ preventScroll: true }); } });
  $('#maison').addEventListener('click', function () { audio(); if (document.body.dataset.ecran === 'carte') accueil(); else carte(); });
  function redire() {
    if (document.body.dataset.ecran !== 'jeu') { audio(); dire(hors); return; }
    audio(); if (jeu.d) dire(jeu.voix);
  }
  $('#redire').addEventListener('click', redire); $('#tete').addEventListener('click', redire);
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('#son').addEventListener('click', function () { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else { audio(); sons.plop(); } });
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && document.body.dataset.ecran !== 'accueil') { if (document.body.dataset.ecran === 'carte') accueil(); else carte(); } });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { if (window.speechSynthesis) speechSynthesis.cancel(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });

  // l'accueil : un dessin par âge, et Pipo entre les deux portes
  $('#age4 .dessin').innerHTML = D.svg(D.porte[4]);
  $('#age7 .dessin').innerHTML = D.svg(D.porte[7]);
  $('#accueil .chef').innerHTML = D.svg(D.pipoGrand('joie'), '0 0 120 130');
  if (cran() >= 8.8) $('#age7 .quoi').textContent = 'Comparer, calculer, simplifier, pour cent';
  majSon();
  accueil();
  window.__fractions = { jeu: jeu, lancer: lancer, acts: function () { return acts; }, marche: choisirMarche };      // pour les essais automatiques
})();
