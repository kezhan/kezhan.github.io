// L'atelier des mesures : le jeu. Les défis et les règles sont dans donnees.js, les dessins dans dessins.js.
// Ici : les écrans, le doigt, la souris et le clavier, les sons, la voix, et un petit contrôleur par sorte de défi
// (T.touche, T.ranger, T.regle, T.peser…). Chaque contrôleur redessine sa scène en SVG à la taille exacte de l'écran :
// une unité du dessin vaut un pixel, ce qui rend les instruments précis au doigt. Rien ne sort du navigateur.
(function () {
  'use strict';
  var M = window.Mesures, D = window.Dessins, C = D.C, COUL = D.COULEURS;
  var $ = function (s, d) { return (d || document).querySelector(s); };
  var $$ = function (s, d) { return Array.prototype.slice.call((d || document).querySelectorAll(s)); };
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var TOUT = /[?&]tout\b/.test(location.search);            // ?tout : tous les établis ouverts (pour les parents pressés)
  var GRAINE = (/[?&]graine=(\d+)/.exec(location.search) || [])[1];   // ?graine=3 : toujours les mêmes défis (pour les essais)
  var PRESSE = /[?&]presse\b/.test(location.search);       // ?presse : pas d'attente entre deux défis (pour les essais automatiques)
  var CLE = 'mesures-v1', NB = '\u00a0';

  /* ───────── ce qu'on retient (dans ce navigateur seulement) ───────── */
  var memo = { fait: { 4: [], 7: [] }, paquets: {}, muet: false };
  function connus(t, age) {                // seulement de vrais établis, une fois chacun : une mémoire abîmée ne casse rien
    var vus = {};
    return (Array.isArray(t) ? t : []).filter(function (id) { var bon = !vus[id] && M.TOUS[id] && M.TOUS[id].g === age; vus[id] = 1; return bon; });
  }
  try {
    var lu = JSON.parse(localStorage.getItem(CLE) || '{}');
    if (lu && typeof lu === 'object') {
      if (lu.fait && typeof lu.fait === 'object') { memo.fait[4] = connus(lu.fait[4], 4); memo.fait[7] = connus(lu.fait[7], 7); }
      if (lu.paquets && typeof lu.paquets === 'object' && !Array.isArray(lu.paquets)) memo.paquets = lu.paquets;
      memo.muet = !!lu.muet;
    }
  } catch (e) { /* mode privé : le jeu marche sans mémoire */ }
  // l'âge exact du joueur, quand il y en a un : son cran choisit le départ, l'aide des tout-petits et l'ouverture des grands établis
  var JR = window.Joueurs;
  window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || 8, 'F', 'maths');      // the common style: letters, sizes and inks follow the age
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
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
  function souffle(quand, dur, freq, vol) {            // un bruit filtré : l'eau qui coule, le sable, la scie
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
    verse: function () { souffle(0, 0.22, 900, 0.1); note(420 + Math.random() * 160, 0, 0.1, 'sine', 0.04, 700); },
    sable: function () { souffle(0, 0.5, 3200, 0.05); },
    scie: function () { for (var i = 0; i < 4; i++) souffle(i * 0.16, 0.14, i % 2 ? 1500 : 2100, 0.16); },
    toc: function () { for (var i = 0; i < 3; i++) { note(170, i * 0.22, 0.1, 'triangle', 0.2, 100); souffle(i * 0.22, 0.05, 1800, 0.12); } },
    roule: function () { for (var i = 0; i < 7; i++) note(500 + i * 40, i * 0.17, 0.05, 'triangle', 0.04); },
    oups: function () { note(392, 0, 0.16, 'sine', 0.09); note(330, 0.14, 0.24, 'sine', 0.09); },
    oui: function () { cloche(784, 0, 0.5, 0.1); cloche(1046.5, 0.1, 0.5, 0.1); cloche(1318.5, 0.2, 0.9, 0.1); },
    ding: function () { cloche(1568, 0, 1.4, 0.14); cloche(2093, 0.02, 1, 0.07); },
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
  // ce que la voix doit lire : les unités en toutes lettres, pas de symboles
  function pourVoix(t) {
    return String(t).replace(/<[^>]+>/g, '').replace(/(\d)\u202f(\d)/g, '$1$2').replace(/= …\s*/g, 'égale combien de ').replace(/ = /g, ' égale ').replace(/ × /g, ' fois ').replace(/ ÷ /g, ' divisé par ').replace(/«[\u00a0 ]\?[\u00a0 ]»/g, 'du point d’interrogation').replace(/1\/(\d+)/g, 'un sur $1').replace(/ − /g, ' moins ')
      .replace(/(\d|combien de )[\u00a0 ]?(m²|cm²|°|mm|cm|km|kg|dL|cL|ml|min|m|g|L|h|s|t)(?![A-Za-zÀ-ÿ²])/g, function (x, a, u) { return a + (/\d/.test(a) ? ' ' : '') + M.unites(u); });
  }
  function dire(txt) {
    if (memo.muet || !window.speechSynthesis || !txt) return;
    try {
      speechSynthesis.cancel();
      var lu = pourVoix(txt), u = new SpeechSynthesisUtterance(window.Langues ? window.Langues.dit(txt, lu) : lu);
      u.lang = 'fr-FR'; u.rate = 0.92; u.pitch = 1.08; if (voix) u.voice = voix;
      speechSynthesis.speak(u);
    } catch (e) { /* pas de voix : les images suffisent */ }
  }

  /* ───────── petits outils ───────── */
  var minuteries = [], tour = 0;                       // tour : change dès qu'on quitte l'écran en cours
  function plusTard(f, ms) { var t = tour, id = setTimeout(function () { if (t === tour) f(); }, PRESSE ? Math.min(ms, 250) : CALME.matches ? Math.min(ms, 500) : ms); minuteries.push(id); return id; }
  function toutArreter() { tour++; minuteries.forEach(clearTimeout); minuteries = []; if (window.speechSynthesis) speechSynthesis.cancel(); prise = null; }
  function n(x) { return Math.round(x * 10) / 10; }
  function borne(v, a, b) { return Math.max(a, Math.min(b, v)); }
  function secoue(elt) { if (!elt) return; elt.classList.remove('non'); void elt.getBoundingClientRect(); elt.classList.add('non'); }
  function pop(elt) { if (!elt) return; elt.classList.remove('pop'); void elt.getBoundingClientRect(); elt.classList.add('pop'); }
  function eclats(x, y, k) {
    if (CALME.matches) return;
    for (var i = 0; i < k; i++) {
      var e = document.createElement('i'), a = Math.random() * 6.283, r = 50 + Math.random() * 110;
      e.className = 'eclat'; e.style.left = x + 'px'; e.style.top = y + 'px'; e.style.background = COUL[i % COUL.length];
      e.style.setProperty('--dx', Math.round(Math.cos(a) * r) + 'px'); e.style.setProperty('--dy', Math.round(Math.sin(a) * r - 40) + 'px');
      document.body.appendChild(e); setTimeout(function (z) { z.remove(); }, 800, e);
    }
  }
  function marge(w, h) { return Math.max(10, Math.min(w, h) * 0.04); }
  // une zone que l'on peut toucher, saisir, ou atteindre au clavier : jamais moins de 44 pixels
  function Z(id, nom, x, y, w, h, dedans, cls) {
    var ax = Math.max(0, (44 - w) / 2), ay = Math.max(0, (44 - h) / 2);
    return '<g data-id="' + id + '" tabindex="0" role="button" aria-label="' + nom + '" class="prise ' + (cls || '') + '"><rect class="zone" x="' + n(x - ax) + '" y="' + n(y - ay) + '" width="' + n(w + 2 * ax) + '" height="' + n(h + 2 * ay) + '" rx="12"/>' + dedans + '</g>';
  }
  function rond(id, nom, x, y, r, dedans, coul) {
    return Z(id, nom, x - r, y - r, 2 * r, 2 * r, '<circle cx="' + n(x) + '" cy="' + n(y + 3) + '" r="' + n(r) + '" fill="rgba(0,0,0,.18)"/><circle cx="' + n(x) + '" cy="' + n(y) + '" r="' + n(r) + '" fill="' + (coul || '#fff') + '" stroke="' + C.bois3 + '" stroke-width="2"/>' +
      '<g transform="translate(' + n(x - r * 0.62) + ' ' + n(y - r * 0.62) + ') scale(' + n(r * 1.24 / 100) + ')" style="color:' + C.acier2 + '">' + dedans + '</g>', 'rondin');
  }
  var FLECHE_G = '<path d="M64 14L24 50l40 36" fill="none" stroke="' + C.encre + '" stroke-width="16" stroke-linecap="round" stroke-linejoin="round"/>';
  var FLECHE_D = '<path d="M36 14l40 36l-40 36" fill="none" stroke="' + C.encre + '" stroke-width="16" stroke-linecap="round" stroke-linejoin="round"/>';
  var PLUS = '<path d="M50 16v68M16 50h68" stroke="' + C.vert + '" stroke-width="18" stroke-linecap="round"/>', MOINS = '<path d="M16 50h68" stroke="' + C.rouge + '" stroke-width="18" stroke-linecap="round"/>';
  var COCHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4.500 12.500l5 5L20 7" fill="none" stroke="currentColor" stroke-width="3.400" stroke-linecap="round" stroke-linejoin="round"/></svg>';
  function tapis(w, h, y) { return '<rect x="0" y="' + n(y) + '" width="' + n(w) + '" height="' + n(h - y) + '" fill="' + C.bois2 + '" opacity=".28"/><path d="M0 ' + n(y) + 'H' + n(w) + '" stroke="' + C.bois3 + '" stroke-width="3" opacity=".6"/>'; }

  /* ───────── écrans ───────── */
  // six steps (annees.js): ★ before reading, then one per school year. All are open; the door and the age of the player choose the first one shown.
  var ETAPES = M.ETAPES(), marche = 0, porte = 4, age = 4, etablis = ETAPES[0];      // age : the drawer where the stars of this step are kept (4 or 7)
  function finie(m) { return ETAPES[m].every(estFait); }
  function versEtape(m) { marche = m; etablis = ETAPES[m]; age = etablis[0].g; document.body.dataset.age = age; document.body.dataset.marche = m; }
  function faits(m) { return ETAPES[m].filter(estFait).length; }
  function prochain() { var i; for (i = 0; i < etablis.length; i++) if (!estFait(etablis[i])) return i; return -1; }
  var sv = $('#sv'), toile = $('#toile'), page = $('#page'), bas = $('#bas'), texte = $('#texte');
  function montrer(nom) {
    document.body.dataset.ecran = nom;
    ['accueil', 'atelier', 'jeu', 'fete'].forEach(function (k) { $('#' + k).hidden = k !== nom; });
    $('#maison').hidden = nom === 'accueil';
    $('#redire').hidden = nom !== 'jeu' && (marche > 1 || nom === 'accueil');   // tant que l'on apprend à lire, la carte et la fête se réécoutent aussi
    $('#ou').hidden = nom !== 'jeu';
  }
  function estFait(a) { return memo.fait[a.g].indexOf(a.id) >= 0; }

  function accueil() {
    toutArreter(); jeu.d = null;
    $('#age4 .ou').textContent = faits(0) + ' / ' + ETAPES[0].length;
    $('#age7 .ou').textContent = [1, 2, 3, 4, 5].reduce(function (s, m) { return s + faits(m); }, 0) + ' / ' + [1, 2, 3, 4, 5].reduce(function (s, m) { return s + ETAPES[m].length; }, 0);
    montrer('accueil');
  }
  var hors = '';                                       // ce qui se dit en dehors d'une manche : la carte, la fête
  function direHors(t) { hors = t; dire(t); }
  function choisirAge(a) {
    porte = a; versEtape(M.etape0(a, cran(), finie));
    atelier(null, true);
    direHors(faits(marche) ? (a === 4 ? hors : 'Choisis un établi.') : 'Bienvenue dans mon atelier\u00a0! Touche l’établi qui bouge.');
  }
  function nomEtape(m) { return M.NOMS_ETAPES[m]; }
  function choisirEtape(m) { versEtape(m); atelier(null, true); direHors(nomEtape(m) + '. ' + (prochain() < 0 ? 'Tout est réussi\u00a0! Choisis un établi pour rejouer.' : 'Touche l’établi qui bouge.')); }
  function atelier(nouveau, muet) {
    toutArreter(); jeu.d = null;
    var suite = prochain();
    $('#marches').innerHTML = ETAPES.map(function (l, m) { var f = finie(m); return '<button type="button" class="marche' + (f ? ' faite' : '') + (m === marche ? ' ici' : '') + '" data-m="' + m + '" aria-pressed="' + (m === marche) + '" aria-label="' + nomEtape(m) + (f ? ' (terminée)' : '') + '">' + (m || '★') + '</button>'; }).join('');
    $('#etablis').innerHTML = etablis.map(function (a, i) {
      var fait = estFait(a), etat = fait ? 'fait' : i === suite ? 'prochain' : 'libre';
      return '<button type="button" class="etabli ' + etat + (nouveau === a.id ? ' nouveau' : '') + '" data-i="' + i + '" data-id="' + a.id + '" aria-label="' + (i + 1) + '. ' + a.nom + (fait ? ' (réussi)' : '') + '">' +
        '<span class="num">' + (i + 1) + '</span>' + D.svg(D.etabli[a.id], '0 0 100 100', 'image') + '<span class="nom">' + a.nom + '</span>' + (fait ? '<span class="etoile" aria-hidden="true">★</span>' : '') + '</button>';
    }).join('');
    $('#etablis').dataset.n = etablis.length;
    $('#compte').textContent = faits(marche) + ' / ' + etablis.length;
    $('#atelier .chef').innerHTML = D.castor(finie(marche) ? 'joie' : '');
    montrer('atelier');
    hors = suite < 0 ? 'Tout est réussi\u00a0! Choisis un établi pour rejouer.' : 'Touche l’établi qui bouge.'; if (marche < 2 && !muet) dire(hors);
  }

  /* ───────── un établi : cinq défis ───────── */
  var jeu = { i: 0, act: null, defis: [], k: 0, d: null, S: null, T: null, essais: 0, bloque: false };
  var sale = false, prise = null, dernier = 0, tourne = false;
  function lancer(i) {
    toutArreter();
    jeu.i = i; jeu.act = etablis[i]; jeu.k = 0;
    jeu.defis = M.defis(age, jeu.act.id, GRAINE != null ? +GRAINE : Math.floor(Math.random() * 1e6), cran());
    $('#titre').textContent = jeu.act.nom;
    montrer('jeu');
    monter();
    if (!tourne) { tourne = true; dernier = 0; requestAnimationFrame(boucle); }
  }
  function points() {
    $('#pts').innerHTML = jeu.defis.map(function (x, k) { return '<i class="' + (k < jeu.k ? 'ok' : k === jeu.k ? 'ici' : '') + '"></i>'; }).join('');
  }
  function ecrire(t, cls) { texte.className = cls || ''; texte.textContent = t; if (!cls) jeu.voix = t; }     // sans classe : c'est la consigne du moment, celle que l'on peut réécouter
  function monter() {
    var d = jeu.d = jeu.defis[jeu.k];
    jeu.T = T[d.type]; jeu.essais = 0; jeu.bloque = false; prise = null;
    jeu.S = jeu.T.init ? jeu.T.init(d) : {};
    M.encours = { d: d, S: jeu.S, age: age };
    points();
    $('#tete').innerHTML = D.castor('');
    $('#miniplan').hidden = !d.plan; $('#miniplan').innerHTML = d.plan ? D.plan(d.plan) : '';
    var html = !!jeu.T.html; sv.style.display = html ? 'none' : ''; page.hidden = !html; if (!html) page.innerHTML = ''; else sv.innerHTML = '';
    toile.dataset.type = d.type;
    ecrire(d.dit); majBas(); sale = true; dessiner();
    jeu.voix = d.voix || d.dit; dire(jeu.voix);
  }
  function majBas() { bas.innerHTML = jeu.T.bas ? jeu.T.bas(jeu.S, jeu.d) : ''; bas.dataset.vide = bas.innerHTML ? '' : '1'; sale = true; }
  function etat() { return jeu.S; }
  function juger() {
    var r = M.juge(jeu.d, etat());
    if (r.ok) gagne(); else oups(r.aide);
    return r.ok;
  }
  // réussi : un mot de Bricole, des étoiles, puis le défi suivant (ou la fête)
  function gagne(mot) {
    if (jeu.bloque === 'fin') return;
    jeu.bloque = 'fin'; prise = null; if (joueur()) JR.resultat(!jeu.essais);
    sons.oui();
    $('#tete').innerHTML = D.castor('joie'); pop($('#tete'));
    var r = toile.getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + r.height / 2, 14);
    var p = $('#pts i.ici'); if (p) { p.className = 'ok'; pop(p); }
    mot = mot || '';
    ecrire('Bravo\u00a0! ' + mot, 'oui');
    dire(mot ? 'Bravo\u00a0! ' + mot : pris(['Bravo\u00a0!', 'Très bien\u00a0!', 'Oui, c’est ça\u00a0!', 'Parfait\u00a0!']));
    sale = true;
    plusTard(function () { jeu.k++; if (jeu.k < jeu.defis.length) monter(); else feter(); }, mot ? 1500 + mot.length * 45 : 1500);
  }
  function pris(t) { return t[Math.floor(Math.random() * t.length)]; }
  function oups(aide, doux) {
    if (!doux) { jeu.essais++; sons.oups(); secoue(toile); }
    jeu.bloque = false;
    var d = jeu.d;
    // après quatre essais au clavier, Bricole donne la réponse : on apprend, et on avance
    if (!doux && jeu.essais >= 4 && d.champs) {
      var rep = d.champs.map(function (c) { return c.u === '°' ? c.v + '°' : M.q(c.v, c.u); }).join(NB); if (joueur()) JR.resultat(false);
      jeu.bloque = 'fin'; ecrire('Ce n’est pas facile\u00a0! La réponse était ' + rep + '.', 'aide'); dire('Ce n’est pas facile\u00a0! La réponse était ' + rep + '.');
      plusTard(function () { jeu.k++; if (jeu.k < jeu.defis.length) monter(); else feter(); }, 4200);
      return;
    }
    if (aide) { ecrire(aide, 'aide'); dire(aide); }
    sale = true;
  }

  function dessiner() {
    if (!jeu.d || !sale) return;
    sale = false;
    var S = jeu.S, d = jeu.d;
    if (jeu.T.html) { page.innerHTML = jeu.T.html(S, d); return; }
    var w = toile.clientWidth, h = toile.clientHeight;
    if (w < 20 || h < 20) { sale = true; return; }
    var f = document.activeElement, fid = f && sv.contains(f) ? f.getAttribute('data-id') : null;
    sv.setAttribute('viewBox', '0 0 ' + w + ' ' + h);
    sv.innerHTML = jeu.T.vue(S, w, h, d);
    if (fid) { var e = sv.querySelector('[data-id="' + fid + '"]'); if (e) e.focus({ preventScroll: true }); }
    // au troisième essai manqué, la bonne réponse brille doucement
    if (jeu.essais >= 3 && typeof d.rep === 'number') { var b = sv.querySelector('[data-id="o' + d.rep + '"]'); if (b) b.classList.add('indice'); }
  }
  function boucle(t) {
    if (document.body.dataset.ecran !== 'jeu') { tourne = false; return; }
    var dt = dernier ? Math.min(0.04, (t - dernier) / 1000) : 0.016; dernier = t;
    if (jeu.d && jeu.T.tic && jeu.T.tic(jeu.S, dt, jeu.d)) sale = true;
    dessiner();
    requestAnimationFrame(boucle);
  }

  /* ───────── le doigt, la souris, le clavier sur la scène ───────── */
  function pt(ev) { var r = sv.getBoundingClientRect(); return { x: ev.clientX - r.left, y: ev.clientY - r.top }; }
  toile.addEventListener('pointerdown', function (ev) {
    if (jeu.bloque || !jeu.d || jeu.T.html || prise) return;
    var c = ev.target.closest && ev.target.closest('[data-id]'); if (!c || !sv.contains(c)) return;
    audio();
    var id = c.getAttribute('data-id'), p = pt(ev);
    prise = { id: id, p0: p, bouge: false, pid: ev.pointerId, glisse: !!(jeu.T.prise && jeu.T.prise(jeu.S, id, p, jeu.d)) };
    try { toile.setPointerCapture(ev.pointerId); } catch (e) { /* tant pis */ }
    ev.preventDefault(); sale = true;
  });
  toile.addEventListener('pointermove', function (ev) {
    if (!prise || ev.pointerId !== prise.pid) return;
    var p = pt(ev);
    if (!prise.bouge && Math.hypot(p.x - prise.p0.x, p.y - prise.p0.y) > 7) prise.bouge = true;
    if (prise.glisse && prise.bouge) { jeu.T.glisse(jeu.S, p, prise.id, jeu.d); sale = true; }
  });
  function lacher(ev, annule) {
    if (!prise || ev.pointerId !== prise.pid) return;
    var x = prise, p = pt(ev); prise = null;
    if (jeu.bloque || !jeu.d) return;
    if (x.glisse && x.bouge && !annule) jeu.T.lache(jeu.S, p, x.id, jeu.d);
    else { if (x.glisse && jeu.T.annule) jeu.T.annule(jeu.S, x.id, jeu.d); if (!annule && !x.bouge && jeu.T.tape) jeu.T.tape(jeu.S, x.id, jeu.d); }
    sale = true;
  }
  toile.addEventListener('pointerup', function (ev) { lacher(ev, false); });
  toile.addEventListener('pointercancel', function (ev) { lacher(ev, true); });
  toile.addEventListener('keydown', function (ev) {
    if (jeu.bloque || !jeu.d || jeu.T.html) return;
    var c = ev.target.closest && ev.target.closest('[data-id]'); if (!c) return;
    var id = c.getAttribute('data-id'), f = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] }[ev.key];
    audio();
    if ((ev.key === 'Enter' || ev.key === ' ') && jeu.T.tape) { ev.preventDefault(); jeu.T.tape(jeu.S, id, jeu.d); sale = true; }
    else if (f && jeu.T.fleche) { ev.preventDefault(); jeu.T.fleche(jeu.S, id, f[0], f[1], jeu.d); sale = true; }
  });
  // les boutons de la page et du bas : data-a (une action), data-tenir (on garde le doigt appuyé)
  // Le doigt agit dès qu'il se lève du bouton : certains navigateurs n'envoient pas de « click » quand le toucher
  // suit de très près un autre geste. Le « click » du navigateur qui suit est alors ignoré ; celui du clavier passe.
  var appuye = null, faitA = 0;
  document.addEventListener('pointerdown', function (ev) { var b = ev.target.closest && ev.target.closest('button,[data-a]'); appuye = b && !b.hasAttribute('data-tenir') ? b : null; }, true);
  document.addEventListener('pointerup', function (ev) {
    var b = appuye, e = document.elementFromPoint(ev.clientX, ev.clientY); appuye = null;
    if (!b || !e || !b.contains(e) || !b.isConnected || b.disabled) return;
    faitA = performance.now(); b.click();
  }, true);
  document.addEventListener('pointercancel', function () { appuye = null; }, true);
  document.addEventListener('click', function (ev) {
    if (ev.isTrusted && ev.detail !== 0 && performance.now() - faitA < 600 && ev.target.closest && ev.target.closest('button,[data-a]')) { ev.stopImmediatePropagation(); ev.preventDefault(); }
  }, true);
  $('#jeu').addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('[data-a]'); if (!b || jeu.bloque || !jeu.d) return;
    audio();
    if (jeu.T.action) jeu.T.action(jeu.S, b.getAttribute('data-a'), b.getAttribute('data-v'), jeu.d, b);
    sale = true;
  });
  bas.addEventListener('pointerdown', function (ev) {
    var b = ev.target.closest && ev.target.closest('[data-tenir]'); if (!b || jeu.bloque || !jeu.d) return;
    audio(); ev.preventDefault();
    jeu.S.tenu = b.getAttribute('data-tenir'); jeu.S.depuis = 0; b.classList.add('tenu');
    if (jeu.T.appuie) jeu.T.appuie(jeu.S, jeu.S.tenu, jeu.d);
    sale = true;
    try { b.setPointerCapture(ev.pointerId); } catch (e) { /* tant pis */ }
  });
  function relacher(ev) {
    var b = ev.target.closest && ev.target.closest('[data-tenir]'); if (!b || !jeu.d || !jeu.S.tenu) return;
    b.classList.remove('tenu'); jeu.S.tenu = null;
    if (jeu.T.relache && !jeu.bloque) jeu.T.relache(jeu.S, jeu.d);
    sale = true;
  }
  bas.addEventListener('pointerup', relacher); bas.addEventListener('pointercancel', relacher); bas.addEventListener('lostpointercapture', relacher);
  bas.addEventListener('keydown', function (ev) {
    var b = ev.target.closest && ev.target.closest('[data-tenir]'); if (!b || jeu.bloque || !jeu.d || (ev.key !== 'Enter' && ev.key !== ' ')) return;
    ev.preventDefault(); audio();
    if (jeu.T.pas) jeu.T.pas(jeu.S, b.getAttribute('data-tenir'), jeu.d);
    sale = true;
  });
  bas.addEventListener('contextmenu', function (ev) { ev.preventDefault(); });
  document.addEventListener('keydown', function (ev) {      // le pavé de chiffres obéit aussi au vrai clavier
    if (document.body.dataset.ecran !== 'jeu' || !jeu.d || jeu.bloque || !jeu.S.clav || ev.ctrlKey || ev.metaKey || ev.altKey) return;
    var a = /^\d$/.test(ev.key) ? 'chiffre' : ev.key === 'Backspace' ? 'efface' : ev.key === 'Enter' && !(ev.target.closest && ev.target.closest('button,[data-id],a')) ? 'ok' : '';
    if (!a) return;
    ev.preventDefault(); audio();
    jeu.T.action(jeu.S, a, ev.key, jeu.d);
    sale = true;
  });
  if (window.ResizeObserver) new ResizeObserver(function () { sale = true; }).observe(toile);
  window.addEventListener('resize', function () { sale = true; });

  /* ───────── le pavé de chiffres ───────── */
  function clavInit(d) { return { v: d.champs.map(function () { return ''; }), actif: 0 }; }
  function clavHtml(S, d) {
    return '<div class="clavier"><div class="ecrans">' + d.champs.map(function (c, i) {
      return '<button type="button" class="champ' + (i === S.clav.actif ? ' actif' : '') + '" data-a="champ" data-v="' + i + '" aria-label="Réponse en ' + M.unites(c.u) + '"><b>' + S.clav.v[i] + '</b><i>' + c.u + '</i></button>';
    }).join('') + '</div><div class="pave">' + [1, 2, 3, 4, 5, 6, 7, 8, 9, 0].map(function (k) { return '<button type="button" class="touche" data-a="chiffre" data-v="' + k + '">' + k + '</button>'; }).join('') +
      '<button type="button" class="touche gris" data-a="efface" aria-label="Effacer">⌫</button><button type="button" class="touche ok" data-a="ok" aria-label="Valider">' + COCHE + '</button></div></div>';
  }
  function clavMaj(S) {
    $$('.champ', bas).forEach(function (b, i) { b.classList.toggle('actif', i === S.clav.actif); $('b', b).textContent = S.clav.v[i]; });
    if (page.querySelector('.trou')) $$('.trou', page).forEach(function (t, i) { t.textContent = S.clav.v[i] || '…'; });
  }
  // rend vrai quand l'enfant valide une réponse complète (S.rep est alors rempli)
  function clavAction(S, a, v) {
    var c = S.clav, vide;
    if (a === 'champ') c.actif = +v;
    else if (a === 'chiffre') { if (c.v[c.actif].length < 4) c.v[c.actif] = (c.v[c.actif] === '0' ? '' : c.v[c.actif]) + v; sons.tic(); }
    else if (a === 'efface') { if (c.v[c.actif]) c.v[c.actif] = c.v[c.actif].slice(0, -1); else if (c.actif > 0) c.actif--; sons.tic(); }
    else if (a === 'ok') {
      vide = c.v.indexOf('');
      if (vide >= 0) { c.actif = vide; clavMaj(S); secoue($$('.champ', bas)[vide]); return false; }
      S.rep = c.v.map(Number); return true;
    } else return false;
    clavMaj(S); return false;
  }
  function boutonValider(nom, dedans) { return '<button type="button" class="rond ok" data-a="valider" aria-label="' + nom + '">' + (dedans || COCHE) + '</button>'; }
  function boutonTenir(quoi, nom, cls) { return '<button type="button" class="rond tenir ' + (cls || '') + '" data-tenir="' + quoi + '" aria-label="' + nom + '">' + D.p(quoi === 'bonde' || quoi === 'robinet' ? quoi : '', 'ic') + '</button>'; }

  /* ───────── la balance : un ressort amorti, comme un vrai fléau ───────── */
  var PENCHE = 0.2;
  function ressort(S, cible, dt) {
    if (CALME.matches) { var b = S.th !== cible; S.th = cible; S.om = 0; return b; }
    S.om += (38 * (cible - S.th) - 5.2 * S.om) * dt; S.th += S.om * dt;
    if (Math.abs(cible - S.th) < 0.0008 && Math.abs(S.om) < 0.004) { var z = S.th !== cible; S.th = cible; S.om = 0; return z; }
    return true;
  }
  function geoBalance(w, h, reserve) {
    var m = marge(w, h), L = Math.max(54, Math.min(w * 0.29, (h - 2 * m - reserve) / 1.42));
    return { m: m, L: L, cx: w / 2, cy: m + 0.44 * L, t: Math.max(40, L * 0.6) };
  }
  // les masses marquées : où elles sont rangées dans la boîte, et comment elles tiennent sur le plateau
  function geoMasses(w, h, nb) {
    var m = marge(w, h), rangs = nb > 5 && (w - 2 * m) / nb < 62 ? 2 : 1, par = Math.ceil(nb / rangs), cw = (w - 2 * m) / par, s0 = Math.min(cw * 0.92, borne(h * 0.19, 62, 100));
    var boite = rangs * (s0 + 8) + 8, g = geoBalance(w, h, boite);
    g.s = Math.min(s0, g.L * 0.66); g.rangs = rangs; g.par = par; g.cw = cw; g.haut = h - m - rangs * (g.s + 8) - 6;
    g.place = function (i) { return { x: m + cw * (i % par + 0.5), y: h - m - (rangs - 1 - Math.floor(i / par)) * (g.s + 8) - 4 }; };
    return g;
  }
  function masses(S, d, g, B) {
    var s = '<rect x="' + n(g.m - 4) + '" y="' + n(g.haut) + '" width="' + n(B.w - 2 * g.m + 8) + '" height="' + n(B.h - g.haut - g.m + 4) + '" rx="12" fill="' + C.bois2 + '" opacity=".35"/>', larg = 0, x, sp, i;
    S.droite.forEach(function (k) { larg += D.TAILLE_MASSE[d.masses[k]] * 1.06; });
    sp = Math.min(g.s, B.pw * 0.96 / Math.max(1, larg)); x = B.d.x - larg * sp / 2;
    d.masses.forEach(function (gr, k) {
      var p = g.place(k), wm = g.s * D.TAILLE_MASSE[gr];
      s += '<ellipse cx="' + n(p.x) + '" cy="' + n(p.y) + '" rx="' + n(wm * 0.5) + '" ry="4" fill="rgba(0,0,0,.14)"/>';
      if (S.droite.indexOf(k) < 0 && !(S.drag && S.drag.k === k)) s += Z('m' + k, 'Masse de ' + M.kgg(gr) + ', dans la boîte', p.x - wm / 2, p.y - wm, wm, wm, D.masse(p.x, p.y, gr, g.s));
    });
    S.droite.forEach(function (k) {
      var gr = d.masses[k], wm = sp * D.TAILLE_MASSE[gr];
      if (!(S.drag && S.drag.k === k)) s += Z('m' + k, 'Masse de ' + M.kgg(gr) + ', sur le plateau', x + wm * 0.03, B.d.y - wm, wm, wm, D.masse(x + wm * 0.53, B.d.y + g.L * 0.02, gr, sp));
      x += wm * 1.06;
    });
    if (S.drag) s += '<g class="vole">' + D.masse(S.drag.x, S.drag.y + g.s * 0.4, d.masses[S.drag.k], g.s) + '</g>';
    return s;
  }
  function massesPrise(S, id, p) { if (id.charAt(0) !== 'm') return false; S.drag = { k: +id.slice(1), x: p.x, y: p.y }; return true; }
  function massesBascule(S, k, versPlateau) {
    var i = S.droite.indexOf(k);
    if (versPlateau == null) versPlateau = i < 0;
    if (versPlateau && i < 0) S.droite.push(k); else if (!versPlateau && i >= 0) S.droite.splice(i, 1); else return;
    sons.pose(); S.vu = false;
  }
  function sommeDroite(S, d) { return S.droite.reduce(function (s, k) { return s + d.masses[k]; }, 0); }

  /* ───────── la règle que l'on déplace ───────── */
  function geoRegle(S, w, h, d, yo, ep) {
    var vue = d.regle.cm * 10 + 30, e = Math.min((w - 12) / vue, 9), xo = (w - vue * e) / 2 + 16 * e, b = D.regleBoite(e, d.regle.cm, d.regle.debut);
    var g = { e: e, xo: xo, yo: yo, b: b, accY: yo + ep / 2 + 3, accX: -(d.regle.debut || 0) * 10, w: w, h: h };
    g.min = (3 - xo - b.gauche) / e; g.max = (w - 3 - xo - b.gauche - b.largeur) / e;
    S.rx = borne(S.rx, g.min, g.max); S.ry = borne(S.ry, 4 / h, (h - b.haut - 4) / h);
    g.zx = xo + S.rx * e; g.ry = S.ry * h;
    return S.g = g;
  }
  function regleSvg(S, d) {
    var g = S.g;
    return Z('regle', 'La règle\u00a0: flèches pour la déplacer', g.zx + g.b.gauche, g.ry, g.b.largeur, g.b.haut, D.regle(g.zx, g.ry, g.e, d.regle.cm, d.regle.debut, d.regle.simple), 'regle' + (S.tenue ? ' tenue' : ''));
  }
  function reglePrise(S, p) { S.tenue = { dx: p.x - S.g.zx, dy: p.y - S.g.ry }; return true; }
  function regleGlisse(S, p) {
    var g = S.g, y = p.y - S.tenue.dy, rx = (p.x - S.tenue.dx - g.xo) / g.e;
    if (Math.abs(y - g.accY) < 14) { y = g.accY; if (Math.abs(rx - g.accX) * g.e < 9) rx = g.accX; }        // la règle s'aimante sous l'objet, le zéro au bout
    S.rx = borne(rx, g.min, g.max); S.ry = y / g.h;
  }
  function regleFleche(S, dx, dy) { S.rx = Math.round(S.rx + dx); S.ry += dy * 6 / S.g.h; if (Math.abs(S.ry * S.g.h - S.g.accY) < 6) S.ry = S.g.accY / S.g.h; }

  /* ───────── les contrôleurs ───────── */
  var T = {};
  function nomSorte(d) { return M.SORTES[d.sorte].un.replace(/^(le |la |l’)/, ''); }

  // 4 ans : toucher le plus long, le plus petit…
  T.touche = {
    init: function () { return { choix: null }; },
    vue: function (S, w, h, d) {
      var m = marge(w, h), k = d.objets.length, s = '', nom = nomSorte(d);
      if (d.sens === 'h') {
        var lh = (h - 2 * m) / k, e = Math.min(lh * 0.42, 46), U = (w - 2 * m - 24) / 100;
        d.objets.forEach(function (o, i) {
          var y = m + lh * (i + 0.5);
          s += Z('o' + i, nom + ' ' + (i + 1), m, y - lh / 2 + 4, w - 2 * m, lh - 8, D.long(d.sorte, m + 12 + o.dec * U, y, o.t * U, e, COUL[i]), 'carte');
        });
      } else {
        var cw = (w - 2 * m) / k, ee = Math.min(cw * 0.5, 62), H = (h - 2 * m - 26) / 100, sol = h - m - 10;
        s += tapis(w, h, sol);
        d.objets.forEach(function (o, i) {
          var x = m + cw * (i + 0.5);
          s += Z('o' + i, nom + ' ' + (i + 1), x - cw / 2 + 4, m, cw - 8, sol - m + 6, D.debout(d.sorte, x, sol, o.t * H, ee, COUL[i]), 'carte');
        });
      }
      return s;
    },
    tape: function (S, id) { S.choix = +id.slice(1); juger(); }
  };

  // 4 ans : ranger du plus petit au plus grand, sur l'étagère du bas
  T.ranger = {
    init: function (d) { return { places: d.objets.map(function () { return -1; }), drag: null }; },
    geo: function (S, w, h, d) {
      var m = marge(w, h), k = d.objets.length, cw = (w - 2 * m) / k, y1 = h * 0.46, y2 = h - m - 16;
      return S.g = { m: m, cw: cw, y1: y1, y2: y2, e: Math.min(cw * 0.5, 54), H: (y1 - m - 6) / 100, k: k };
    },
    vue: function (S, w, h, d) {
      var g = T.ranger.geo(S, w, h, d), s = '', nom = nomSorte(d), i, x, cr = d.ordre === 'croissant';
      s += '<rect x="' + n(g.m) + '" y="' + n(g.y1) + '" width="' + n(w - 2 * g.m) + '" height="8" rx="4" fill="' + C.bois2 + '"/><rect x="' + n(g.m) + '" y="' + n(g.y2) + '" width="' + n(w - 2 * g.m) + '" height="8" rx="4" fill="' + C.bois3 + '"/>';
      // sous l'étagère, un coin qui grandit (ou diminue) : le sens du rangement, sans un mot
      s += '<path d="M' + n(g.m + 6) + ' ' + n(g.y2 + 24) + 'L' + n(w - g.m - 6) + ' ' + n(g.y2 + 24) + 'L' + (cr ? n(w - g.m - 6) : n(g.m + 6)) + ' ' + n(g.y2 + 12) + 'Z" fill="' + C.jaune2 + '" opacity=".8"/>';
      for (i = 0; i < g.k; i++) {
        x = g.m + g.cw * (i + 0.5);
        s += Z('p' + i, 'Place ' + (i + 1), x - g.cw / 2 + 4, g.y1 + 14, g.cw - 8, g.y2 - g.y1 - 16, '', 'trou');
      }
      d.objets.forEach(function (o, k) {
        var j = S.places.indexOf(k), dr = S.drag && S.drag.i === k;
        if (dr) return;
        x = g.m + g.cw * ((j >= 0 ? j : k) + 0.5);
        var sol = j >= 0 ? g.y2 : g.y1;
        s += Z('o' + k, nom + ' ' + (k + 1) + (j >= 0 ? ', à la place ' + (j + 1) : ', à ranger'), x - g.e / 2, sol - o.t * g.H, g.e, o.t * g.H, D.debout(d.sorte, x, sol, o.t * g.H, g.e, COUL[k]));
      });
      if (S.drag) s += '<g class="vole">' + D.debout(d.sorte, S.drag.x, S.drag.y + d.objets[S.drag.i].t * g.H / 2, d.objets[S.drag.i].t * g.H, g.e, COUL[S.drag.i]) + '</g>';
      return s;
    },
    prise: function (S, id, p) { if (id.charAt(0) !== 'o') return false; S.drag = { i: +id.slice(1), x: p.x, y: p.y }; return true; },
    glisse: function (S, p) { S.drag.x = p.x; S.drag.y = p.y; },
    annule: function (S) { S.drag = null; },
    poser: function (S, i, j, d) {             // l'objet i à la place j (ou -1 : retour sur l'étagère du haut)
      var avant = S.places.indexOf(i), autre = j >= 0 ? S.places[j] : -1;
      if (avant >= 0) S.places[avant] = -1;
      if (j >= 0) { S.places[j] = i; if (autre >= 0 && autre !== i && avant >= 0) S.places[avant] = autre; }
      sons.pose();
      if (S.places.indexOf(-1) < 0) juger();
    },
    lache: function (S, p, id, d) {
      var i = S.drag.i, g = S.g; S.drag = null;
      T.ranger.poser(S, i, p.y > g.y1 + 6 ? borne(Math.floor((p.x - g.m) / g.cw), 0, g.k - 1) : -1, d);
    },
    tape: function (S, id, d) {
      S.drag = null;
      if (id.charAt(0) === 'p') { secoue(sv.querySelector('[data-id^="o"]')); return; }
      var i = +id.slice(1);
      T.ranger.poser(S, i, S.places.indexOf(i) >= 0 ? -1 : S.places.indexOf(-1), d);
    }
  };

  // 4 ans : mesurer avec des cubes posés bout à bout
  T.cubes = {
    init: function () { return { poses: 0, choix: null, drag: null }; },
    vue: function (S, w, h, d) {
      var m = marge(w, h), c = Math.min((w - 2 * m) / (d.max + 0.4), h * 0.24, 88), x0 = (w - d.max * c) / 2, e = Math.min(c * 0.72, 54), yo = Math.max(m + e / 2 + 6, h * 0.24), yc = yo + e / 2 + 8, i, s = '', yb = Math.min(h - m - 30, yc + c + (h - yc - c) * 0.55);
      S.g = { x0: x0, c: c, yc: yc, yb: yb };
      s += '<path d="M' + n(x0) + ' ' + n(yo - e) + 'V' + n(yc + c + 8) + 'M' + n(x0 + d.n * c) + ' ' + n(yo - e) + 'V' + n(yc + c + 8) + '" stroke="' + C.rouge + '" stroke-width="2" stroke-dasharray="5 5" opacity=".7"/>';
      s += '<rect x="' + n(x0 - 6) + '" y="' + n(yc + c) + '" width="' + n(d.max * c + 12) + '" height="7" rx="3.500" fill="' + C.bois3 + '"/>';
      s += D.long(d.objet, x0, yo, d.n * c, e, COUL[d.k % COUL.length]);
      var cubes = '';
      for (i = 0; i < S.poses; i++) cubes += D.cube(x0 + i * c, yc, c, i);
      s += Z('rail', S.poses + (S.poses > 1 ? ' cubes posés' : ' cube posé') + '\u00a0: touche pour en enlever un', x0, yc, d.max * c, c, cubes, 'rail');
      var r = Math.max(24, Math.min(40, c * 0.6));
      s += rond('moins', 'Enlever un cube', w / 2 - r * 3.2, yb, r, MOINS) + Z('tas', 'Poser un cube', w / 2 - r * 1.3, yb - r * 1.2, r * 4.6, r * 2.4,
        '<rect x="' + n(w / 2 - r * 1.3) + '" y="' + n(yb - r * 1.2) + '" width="' + n(r * 4.6) + '" height="' + n(r * 2.4) + '" rx="14" fill="#fff" stroke="' + C.bois3 + '" stroke-width="2"/>' +
        D.cube(w / 2 - r * 0.9, yb - r * 0.75, r * 1.5, S.poses) + D.cube(w / 2 + r * 0.5, yb - r * 0.75, r * 1.5, S.poses + 1) +
        '<g transform="translate(' + n(w / 2 + r * 2.1) + ' ' + n(yb - r * 0.5) + ') scale(' + n(r / 100) + ')">' + PLUS + '</g>', 'tas');
      if (S.drag) s += '<g class="vole">' + D.cube(S.drag.x - c / 2, S.drag.y - c / 2, c, S.poses) + '</g>';
      return s;
    },
    bas: function (S, d) {
      var s = '<div class="nombres">', i;
      for (i = 1; i <= d.max; i++) s += '<button type="button" class="touche" data-a="choix" data-v="' + i + '">' + i + '</button>';
      return s + '</div>';
    },
    ajoute: function (S, d, k) { var v = borne(S.poses + k, 0, d.max); if (v === S.poses) return; S.poses = v; if (k > 0) sons.pose(); else sons.reprend(); },
    prise: function (S, id, p) { if (id !== 'tas') return false; S.drag = { x: p.x, y: p.y }; return true; },
    glisse: function (S, p) { S.drag.x = p.x; S.drag.y = p.y; },
    annule: function (S) { S.drag = null; },
    lache: function (S, p, id, d) { S.drag = null; if (p.y < S.g.yb - 30) T.cubes.ajoute(S, d, 1); },
    tape: function (S, id, d) { S.drag = null; T.cubes.ajoute(S, d, id === 'tas' ? 1 : -1); },
    action: function (S, a, v, d) { if (a !== 'choix') return; S.choix = +v; if (M.juge(d, S).ok) gagne('Le compte est bon\u00a0: ' + d.n + ' cubes\u00a0!'); else oups(M.juge(d, S).aide); }
  };

  // 4 ans : la planche qui a juste la bonne longueur
  T.circuit = {
    init: function () { return { choix: null, drag: null, anim: null }; },
    vue: function (S, w, h, d) {
      var m = marge(w, h), W = w - 2 * m, U = W * 0.6 / 100, tr = d.trou * U, xg = (w - tr) / 2, haute = h > w * 1.35, tk = borne(h * 0.045, 12, haute ? 30 : 20), ty = Math.max(m + 40, h * 0.2), y1 = ty + Math.max(46, h * 0.16), k = d.planches.length, rh = (h - m - y1) / k, pe = borne(rh * 0.46, 14, haute ? 46 : 26), s = '', br = tk * 0.8, bx = m + 22, by = ty - tk / 2 - br, a = S.anim;
      S.g = { xg: xg, tr: tr, ty: ty, y1: y1 };
      s += '<rect x="' + n(xg - 12) + '" y="' + n(ty) + '" width="10" height="' + n(y1 - ty - 12) + '" fill="' + C.bois3 + '"/><rect x="' + n(xg + tr + 2) + '" y="' + n(ty) + '" width="10" height="' + n(y1 - ty - 12) + '" fill="' + C.bois3 + '"/>' +
        '<rect x="' + n(m) + '" y="' + n(ty) + '" width="10" height="' + n(y1 - ty - 12) + '" fill="' + C.bois3 + '"/><rect x="' + n(w - m - 10) + '" y="' + n(ty) + '" width="10" height="' + n(y1 - ty - 12) + '" fill="' + C.bois3 + '"/>';
      s += D.long('planche', m, ty, xg - m, tk) + D.long('planche', xg + tr, ty, w - m - xg - tr, tk);
      s += '<path d="M' + n(w - m - 26) + ' ' + n(ty - tk / 2 - 34) + 'q12-14 24 0v14h-24z" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="2"/><circle cx="' + n(w - m - 14) + '" cy="' + n(ty - tk / 2 - 16) + '" r="4" fill="' + C.jaune2 + '"/>';
      if (!a) s += '<path d="M' + n(xg + tr / 2) + ' ' + n(ty - tk - 30) + 'v18m-7-7l7 9l7-9" stroke="' + C.rouge + '" stroke-width="4" fill="none" stroke-linecap="round" stroke-linejoin="round" class="saute"/>';
      s += tapis(w, h, y1 - 8);
      d.planches.forEach(function (t, i) {
        var lx = m + 8 + ((i * 29 + 7) % 26) / 100 * W, ly = y1 + rh * (i + 0.5), L = t * U;
        if ((S.drag && S.drag.i === i) || (a && a.i === i)) return;
        s += Z('o' + i, 'Planche ' + (i + 1), lx, ly - pe / 2, L, pe, D.long('planche', lx, ly, L, pe));
      });
      if (S.drag) s += '<g class="vole">' + D.long('planche', S.drag.x - S.drag.dx, S.drag.y, d.planches[S.drag.i] * U, pe) + '</g>';
      if (a) {
        var L2 = d.planches[a.i] * U;
        if (a.sorte === 'ok') { s += D.long('planche', xg, ty, L2, tk); bx = m + 22 + (w - 2 * m - 50) * Math.min(1, a.t / 1.3); }
        else if (a.sorte === 'court') s += D.long('planche', xg, ty + a.t * a.t * h * 1.4, L2, tk);
        else s += '<g transform="rotate(' + n(-5 + Math.sin(a.t * 30) * 2) + ' ' + n(w / 2) + ' ' + n(ty) + ')">' + D.long('planche', w / 2 - L2 / 2, ty - tk - 1, L2, tk) + '</g>';
      }
      return s + D.bille(bx, by, br, 2);
    },
    essayer: function (S, i, d) {
      S.choix = i; S.drag = null; jeu.bloque = true;
      var r = M.juge(d, S);
      S.anim = { i: i, t: 0, sorte: r.ok ? 'ok' : d.planches[i] < d.trou ? 'court' : 'long', aide: r.aide };
      if (r.ok) { sons.pose(); sons.roule(); } else sons.pose();
    },
    tic: function (S, dt) {
      var a = S.anim; if (!a) return false;
      a.t += dt;
      if (a.sorte === 'ok') { if (a.t > 1.35 && !a.fini) { a.fini = true; sons.ding(); jeu.bloque = false; gagne(); } }
      else if (a.t > 0.75) { S.anim = null; S.choix = null; oups(a.aide); }
      return true;
    },
    prise: function (S, id, p, d) {
      if (id.charAt(0) !== 'o') return false;
      var i = +id.slice(1), m = marge(S.g ? p.x : 0, 0), zone = sv.querySelector('[data-id="' + id + '"] .zone'), x = zone ? +zone.getAttribute('x') : p.x;
      S.drag = { i: i, x: p.x, y: p.y, dx: Math.max(0, p.x - x) }; return true;
    },
    glisse: function (S, p) { S.drag.x = p.x; S.drag.y = p.y; },
    annule: function (S) { S.drag = null; },
    lache: function (S, p, id, d) { var i = S.drag.i; S.drag = null; if (p.y < S.g.y1 - 4) T.circuit.essayer(S, i, d); },
    tape: function (S, id, d) { S.drag = null; if (id.charAt(0) === 'o') T.circuit.essayer(S, +id.slice(1), d); }
  };

  // 4 ans : deux objets sur la balance, lequel est le plus lourd ?
  T.lourd = {
    init: function () { return { pl: [-1, -1], th: 0, om: 0, choix: null, drag: null }; },
    cible: function (S, d) {
      var a = S.pl[0] >= 0 ? M.CHOSES[d.objets[S.pl[0]]].m : 0, b = S.pl[1] >= 0 ? M.CHOSES[d.objets[S.pl[1]]].m : 0;
      return PENCHE * Math.tanh((b - a) / 2.2);
    },
    vue: function (S, w, h, d) {
      var g = geoBalance(w, h, 0), B, s, t = g.t;
      g.L = Math.max(54, Math.min(w * 0.29, (h - 2 * g.m - t - 14) / 1.42)); g.cy = g.m + 0.44 * g.L; t = g.t = Math.max(40, g.L * 0.6);
      B = D.balance(g.cx, g.cy, g.L, S.th); S.g = { haut: h - g.m - t - 8, cx: g.cx };
      s = tapis(w, h, h - g.m - 4) + B.svg;
      d.objets.forEach(function (nom, i) {
        var cote = S.pl.indexOf(i), x, y;
        if (S.drag && S.drag.i === i) return;
        if (cote >= 0) { x = (cote ? B.d : B.g).x; y = (cote ? B.d : B.g).y + g.L * 0.03; } else { x = w * (i ? 0.84 : 0.16); y = h - g.m - 4; }
        s += Z('o' + i, M.CHOSES[nom].un + (cote >= 0 ? ', sur la balance' : ', à poser'), x - t / 2, y - t, t, t, D.chose(nom, x, y, t));
      });
      if (S.drag) s += '<g class="vole">' + D.chose(d.objets[S.drag.i], S.drag.x, S.drag.y + t / 2, t) + '</g>';
      return s;
    },
    bas: function (S, d) {
      if (S.pl.indexOf(-1) >= 0) return '';
      return '<div class="choix2">' + d.objets.map(function (nom, i) { return '<button type="button" class="choix image" data-a="choix" data-v="' + i + '" aria-label="' + M.CHOSES[nom].un + '">' + D.svg(D.CHOSES[nom], '0 0 100 100') + '</button>'; }).join('') + '</div>';
    },
    mettre: function (S, i, cote, d) {
      var avant = S.pl.indexOf(i), plein = S.pl.indexOf(-1) < 0;
      if (cote === -2) cote = avant >= 0 ? -1 : S.pl.indexOf(-1);
      if (avant >= 0) S.pl[avant] = -1;
      if (cote >= 0) { if (S.pl[cote] >= 0 && S.pl[cote] !== i) { if (avant >= 0) S.pl[avant] = S.pl[cote]; } S.pl[cote] = i; }
      sons.pose();
      if ((S.pl.indexOf(-1) < 0) !== plein) { majBas(); if (!plein) dire('Regarde la balance. Lequel est le plus ' + (d.q === 'lourd' ? 'lourd' : 'léger') + '\u00a0? Touche le bon bouton.'); }
    },
    tic: function (S, dt, d) { return ressort(S, T.lourd.cible(S, d), dt); },
    prise: function (S, id, p) { if (id.charAt(0) !== 'o') return false; S.drag = { i: +id.slice(1), x: p.x, y: p.y }; return true; },
    glisse: function (S, p) { S.drag.x = p.x; S.drag.y = p.y; },
    annule: function (S) { S.drag = null; },
    lache: function (S, p, id, d) { var i = S.drag.i; S.drag = null; T.lourd.mettre(S, i, p.y < S.g.haut ? (p.x < S.g.cx ? 0 : 1) : -1, d); },
    tape: function (S, id, d) { S.drag = null; T.lourd.mettre(S, +id.slice(1), -2, d); },
    action: function (S, a, v, d) {
      if (a !== 'choix') return; S.choix = +v;
      if (M.juge(d, S).ok) gagne('Oui, ' + M.CHOSES[d.objets[d.rep]].un + '\u00a0!' + (d.objets.indexOf('ballon') >= 0 ? ' Le ballon est gros, mais tout léger.' : '')); else oups(M.juge(d, S).aide);
    }
  };

  // 4 ans : équilibrer avec des billes toutes pareilles
  T.billes = {
    init: function () { return { n: 0, th: -PENCHE, om: 0, calme: 0 }; },
    vue: function (S, w, h, d) {
      var g = geoBalance(w, h, 0), r, B, s, i, br;
      r = Math.max(24, Math.min(34, h * 0.08));
      g.L = Math.max(54, Math.min(w * 0.29, (h - 2 * g.m - 2 * r - 16) / 1.42)); g.cy = g.m + 0.44 * g.L; g.t = Math.max(40, g.L * 0.6);
      B = D.balance(g.cx, g.cy, g.L, S.th); br = Math.min(g.L * 0.095, B.pw / 8.4);
      s = B.svg + D.chose(d.objet, B.g.x, B.g.y + g.L * 0.03, g.t);
      var bil = '';
      for (i = 0; i < S.n; i++) bil += D.bille(B.d.x + (i % 4 - 1.5) * br * 2.05, B.d.y - br + g.L * 0.02 - Math.floor(i / 4) * br * 1.8, br, i);
      s += Z('pan', S.n + (S.n > 1 ? ' billes' : ' bille') + ' sur le plateau', B.d.x - B.pw / 2, B.d.y - br * 4, B.pw, br * 4.4, bil, 'rail');
      var yb = h - g.m - r - 2;
      s += rond('moins', 'Enlever une bille', w / 2 - r * 1.6, yb, r, MOINS) + rond('plus', 'Ajouter une bille', w / 2 + r * 1.6, yb, r, '<g transform="translate(50 50)">' + D.bille(0, 0, 40, S.n) + '</g>');
      s += '<text x="' + n(w / 2 + r * 2.9) + '" y="' + n(yb + r * 0.35) + '" font-size="' + n(r * 0.95) + '" fill="' + C.encre + '" class="compte">' + S.n + '</text>';
      return s;
    },
    tic: function (S, dt, d) {
      var b = ressort(S, PENCHE * Math.tanh((S.n - d.n) / 1.6), dt);
      if (S.n === d.n && !b) { S.calme += dt; if (S.calme > 0.5 && !jeu.bloque) gagne(M.CHOSES[d.objet].un.replace(/^l/, 'L') + ' pèse autant que ' + d.n + ' billes.'); } else S.calme = 0;
      return b;
    },
    tape: function (S, id, d) {
      var k = id === 'plus' ? 1 : -1, v = borne(S.n + k, 0, d.max);
      if (v === S.n) return; S.n = v; if (k > 0) sons.plop(); else sons.reprend();
    }
  };

  // 4 ans : remplir, vider, à moitié — avec un robinet et une bonde
  T.remplir = {
    init: function (d) { return { niv: d.depart, tenu: null, bruit: 0, deb: 0 }; },
    vue: function (S, w, h, d) {
      var m = marge(w, h), hh = Math.min(h - 2 * m - 84, w * 0.62), l = Math.min(w * 0.36, hh * 0.8), x = w * 0.6, y = h - m - 14, haut = y - 4 - (hh - 4) * S.niv, s = tapis(w, h, y - 6), lm = l * 0.5, hm = hh * 0.5, xm = Math.max(m + lm / 2 + 10, w * 0.2);
      s += '<rect x="' + n(xm - lm / 2 - 10) + '" y="' + n(y - hm - 30) + '" width="' + n(lm + 20) + '" height="' + n(hm + 34) + '" rx="12" fill="#fff" stroke="' + C.jaune2 + '" stroke-width="3" stroke-dasharray="7 6"/>' + D.bocal(xm, y - 4, lm, hm, d.cible) +
        '<circle cx="' + n(xm) + '" cy="' + n(y - hm - 30) + '" r="13" fill="' + C.jaune + '"/><path d="M' + n(xm - 5) + ' ' + n(y - hm - 30) + 'l4 4l7-8" fill="none" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round"/>';
      if (S.tenu === 'robinet') s += '<rect class="jet" x="' + n(x - 5) + '" y="' + n(y - hh - 34) + '" width="10" height="' + n(haut - (y - hh - 34)) + '" rx="5" fill="' + C.eau + '"/>';
      s += D.bocal(x, y, l, hh, S.niv) + D.robinet(x, y - hh - 6, Math.min(64, l * 0.6), S.tenu === 'robinet');
      s += '<rect x="' + n(x + l / 2 - 2) + '" y="' + n(y - 20) + '" width="22" height="12" rx="4" fill="' + C.acier2 + '"/>';
      if (S.tenu === 'bonde' && S.niv > 0) s += '<rect class="jet" x="' + n(x + l / 2 + 12) + '" y="' + n(y - 10) + '" width="7" height="22" rx="3.500" fill="' + C.eau + '"/>';
      if (S.deb > 0) s += '<path d="M' + n(x - l / 2 - 4) + ' ' + n(y - hh + 4) + 'q-8 14 0 30M' + n(x + l / 2 + 4) + ' ' + n(y - hh + 4) + 'q8 14 0 30" stroke="' + C.eau + '" stroke-width="5" fill="none" stroke-linecap="round"/>';
      return s;
    },
    bas: function () { return '<div class="commandes">' + boutonTenir('robinet', 'Ouvrir le robinet (garde le doigt appuyé)', 'eau') + boutonTenir('bonde', 'Ouvrir la bonde pour vider (garde le doigt appuyé)') + boutonValider('C’est prêt') + '</div>'; },
    tic: function (S, dt) {
      var a = S.deb > 0;
      if (S.deb > 0) S.deb -= dt;
      if (S.tenu) {
        S.bruit -= dt; if (S.bruit <= 0) { sons.verse(); S.bruit = 0.2; }
        if (S.tenu === 'robinet') { if (S.niv >= 1) S.deb = 0.4; S.niv = Math.min(1, S.niv + 0.27 * dt); } else S.niv = Math.max(0, S.niv - 0.36 * dt);
        a = true;
      }
      return a;
    },
    pas: function (S, quoi) { S.niv = borne(S.niv + (quoi === 'robinet' ? 0.05 : -0.05), 0, 1); sons.verse(); },
    action: function (S, a) { if (a === 'valider') juger(); }
  };

  // 4 ans : toucher le bocal plein, vide, à moitié
  T.bocaux = {
    init: function () { return { choix: null }; },
    vue: function (S, w, h, d) {
      var m = marge(w, h), k = d.niveaux.length, cw = (w - 2 * m) / k, l = Math.min(cw * 0.62, h * 0.5), hh = Math.min(h - 2 * m - 30, l * 1.5), y = h - m - 14, s = tapis(w, h, y - 6);
      d.niveaux.forEach(function (v, i) {
        var x = m + cw * (i + 0.5);
        s += Z('o' + i, 'Bocal ' + (i + 1), x - cw / 2 + 5, y - hh - 14, cw - 10, hh + 24, D.bocal(x, y, l, hh, v), 'carte');
      });
      return s;
    },
    tape: function (S, id) { S.choix = +id.slice(1); juger(); }
  };

  // 4 ans : la course des sabliers
  T.sabliers = {
    init: function () { return { t: -1, vus: false, choix: null, finis: 0 }; },
    vue: function (S, w, h, d) {
      var m = marge(w, h), k = d.durees.length, cw = (w - 2 * m) / k, hh = Math.min(h - 2 * m - 46, cw * 1.5), y = h - m - 12, s = tapis(w, h, y - 4);
      d.durees.forEach(function (du, i) {
        var x = m + cw * (i + 0.5), f = S.t < 0 ? 0 : Math.min(1, S.t / du);
        s += Z('o' + i, 'Sablier ' + (i + 1), x - cw / 2 + 5, m, cw - 10, y - m + 8, D.sablier(x, y, hh, f, COUL[i * 2 + 1], du / 6) +
          (f >= 1 ? '<g class="fini"><circle cx="' + n(x) + '" cy="' + n(y - hh - 20) + '" r="15" fill="' + C.creme + '" stroke="' + C.bois3 + '" stroke-width="2"/><text x="' + n(x) + '" y="' + n(y - hh - 13) + '" font-size="17" text-anchor="middle" fill="' + C.encre + '">fini</text></g>' : ''), 'carte');
      });
      return s;
    },
    bas: function (S) { return '<div class="commandes"><button type="button" class="btn" data-a="tourne"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12a7 7 0 1 1 2.500 5.400M5 19v-5h5"/></svg>Retourner les sabliers</button></div>'; },
    tic: function (S, dt, d) {
      if (S.t < 0 || S.vus && S.t > 6.5) return false;
      var av = S.t; S.t += dt; S.bruit = (S.bruit || 0) - dt;
      if (S.bruit <= 0 && S.t < Math.max.apply(null, d.durees)) { sons.sable(); S.bruit = 0.45; }
      d.durees.forEach(function (du) { if (av < du && S.t >= du) sons.ding(); });
      if (S.t >= Math.max.apply(null, d.durees) && !S.vus) { S.vus = true; dire('Lequel a coulé le ' + (d.q === 'long' ? 'plus' : 'moins') + ' longtemps\u00a0? Touche-le.'); }
      return true;
    },
    action: function (S, a) { if (a === 'tourne') { S.t = 0; S.vus = false; sons.reprend(); } },
    tape: function (S, id) {
      if (!S.vus) { oups(S.t < 0 ? 'Retourne d’abord les sabliers, avec le gros bouton.' : 'Attends que tout le sable soit tombé, et regarde bien.', true); return; }
      S.choix = +id.slice(1); juger();
    }
  };

  // 4 ans : ce qui dure longtemps, ce qui dure un instant (deux grandes images)
  T.vie = {
    init: function () { return { choix: null }; },
    html: function (S, d) {
      return '<div class="cartes2">' + d.choses.map(function (c, i) {
        return '<button type="button" class="carte2' + (jeu.essais >= 3 && i === d.rep ? ' indice' : '') + '" data-a="choix" data-v="' + i + '" aria-label="' + c.dit + '">' + D.p(c.nom) + '<span>' + c.dit.charAt(0).toUpperCase() + c.dit.slice(1) + '</span></button>';
      }).join('<i class="ou">ou</i>') + '</div>';
    },
    action: function (S, a, v, d) {
      if (a !== 'choix') return; S.choix = +v;
      var c = d.choses[d.rep], r = M.juge(d, S);
      if (r.ok) gagne(c.dit.charAt(0).toUpperCase() + c.dit.slice(1) + ', ' + (d.q === 'long' ? 'ça dure longtemps.' : 'c’est très vite fini.')); else oups('Ferme les yeux et imagine\u00a0: ' + d.choses[0].dit + ', puis ' + d.choses[1].dit + '. Qu’est-ce qui dure le ' + (d.q === 'long' ? 'plus' : 'moins') + ' longtemps\u00a0?');
    }
  };

  // 7 ans : mesurer avec la règle graduée
  T.regle = {
    init: function (d) { return { rx: -(d.regle.debut || 0) * 10 + 9, ry: 0.6, clav: clavInit(d) }; },
    vue: function (S, w, h, d) {
      var e0 = Math.min((w - 12) / (d.regle.cm * 10 + 30), 9), ep = borne(e0 * 8, 18, 60), g = geoRegle(S, w, h, d, Math.max(ep / 2 + 14, h * 0.26), ep), L = d.mm * g.e;
      return '<path d="M' + n(g.xo) + ' ' + n(g.yo - ep) + 'V' + n(h) + 'M' + n(g.xo + L) + ' ' + n(g.yo - ep) + 'V' + n(h) + '" stroke="' + C.bleu + '" stroke-width="1.500" stroke-dasharray="4 5" opacity=".55"/>' +
        D.long(d.objet, g.xo, g.yo, L, ep, COUL[(d.k + 1) % COUL.length]) + regleSvg(S, d);
    },
    bas: function (S, d) { return clavHtml(S, d); },
    prise: function (S, id, p) { return id === 'regle' && reglePrise(S, p); },
    glisse: function (S, p) { regleGlisse(S, p); },
    lache: function (S) { S.tenue = null; sons.pose(); },
    annule: function (S) { S.tenue = null; },
    fleche: function (S, id, dx, dy) { regleFleche(S, dx, dy); },
    action: function (S, a, v, d) { if (clavAction(S, a, v) && juger()) ecrire('Bravo\u00a0! ' + M.PETITS[d.objet].un.replace(/^l/, 'L') + ' mesure ' + M.cmmm(d.mm) + (d.champs[0].u === 'mm' ? ', c’est-à-dire ' + M.q(d.mm, 'mm') : '') + '.', 'oui'); }
  };

  // 7 ans : tracer un trait de longueur donnée ; et, pour le grand projet, scier une planche à la bonne longueur
  T.tracer = {
    init: function (d) { return { rx: 8, ry: 0.62, mm: d.type === 'couper' ? 14 : 0, tire: null }; },
    vue: function (S, w, h, d) {
      var coupe = d.type === 'couper', e0 = Math.min((w - 12) / (d.regle.cm * 10 + 30), 9), ep = coupe ? borne(e0 * 11, 30, 54) : 4, yo = coupe ? Math.max(ep / 2 + 58, h * 0.32) : Math.max(74, h * 0.3), g = geoRegle(S, w, h, d, yo, ep), x = g.xo + S.mm * g.e, s = '', lc = borne(h * 0.2, 70, 120);
      g.maxmm = d.regle.cm * 10 + 10;
      if (coupe) {
        var fin = S.coupe ? 14 : 0;
        s += D.long('planche', g.xo, yo, S.mm * g.e, ep) + D.long('planche', x + fin, yo + fin * 0.6, w + 20 - x, ep);
        if (!S.coupe) s += '<path d="M' + n(x) + ' ' + n(yo - ep / 2 - 6) + 'V' + n(yo + ep / 2 + 6) + '" stroke="' + C.rouge + '" stroke-width="2.500" stroke-dasharray="5 4"/>';
        s += Z('bout', 'La scie\u00a0: flèches pour la déplacer', x - 26, yo - ep / 2 - 62, 52, 62 + ep, '<g transform="translate(' + n(x) + ' ' + n(yo - ep / 2 - 2) + ')"><path d="M-2.500 2V-34h5V2z" fill="' + C.acier + '" stroke="' + C.acier2 + '"/><path d="M2.500-2l5-3l-5-3l5-3l-5-3l5-3l-5-3l5-3l-5-3l5-3l-5-3" fill="' + C.acier + '" stroke="' + C.acier2 + '" stroke-width="1.200"/><path d="M-15-52q0-8 8-8h14q8 0 8 8v12q0 8-8 8H-7q-8 0-8-8z" fill="' + C.rouge + '" stroke="#a93a31" stroke-width="2"/><rect x="-8" y="-52" width="16" height="11" rx="5" fill="' + C.creme + '" stroke="#a93a31" stroke-width="1.500"/></g>', 'bout');
      } else {
        s += '<path d="M' + n(g.xo - 30) + ' ' + n(yo) + 'H' + n(w) + '" stroke="' + C.bleu + '" stroke-width="1" opacity=".3"/><path d="M' + n(g.xo) + ' ' + n(yo) + 'H' + n(x) + '" stroke="' + C.encre + '" stroke-width="4" stroke-linecap="round"/><circle cx="' + n(g.xo) + '" cy="' + n(yo) + '" r="6" fill="' + C.rouge + '"/>';
        s += Z('bout', 'Le crayon\u00a0: flèches pour allonger ou raccourcir le trait', x - 14, yo - lc * 0.8, lc * 0.72 + 14, lc * 0.8 + 8, '<g transform="rotate(-50 ' + n(x) + ' ' + n(yo) + ')"><g transform="translate(' + n(x + lc) + ' ' + n(yo) + ') scale(-1 1)">' + D.long('crayon', 0, 0, lc, lc * 0.2, COUL[1]) + '</g></g>', 'bout');
      }
      return s + regleSvg(S, d);
    },
    bas: function (S, d) {
      return '<div class="commandes"><button type="button" class="rond petit" data-a="moins" aria-label="Un millimètre de moins"><svg viewBox="0 0 100 100" aria-hidden="true">' + FLECHE_G + '</svg></button><button type="button" class="rond petit" data-a="plus" aria-label="Un millimètre de plus"><svg viewBox="0 0 100 100" aria-hidden="true">' + FLECHE_D + '</svg></button>' +
        boutonValider(d.type === 'couper' ? 'Scier ici' : 'Le trait est tracé') + '</div>';
    },
    prise: function (S, id, p) { if (id === 'regle') return reglePrise(S, p); S.tire = { dx: p.x - (S.g.xo + S.mm * S.g.e) }; return true; },
    glisse: function (S, p, id, d) { if (id === 'regle') { regleGlisse(S, p); return; } var v = (p.x - S.tire.dx - S.g.xo) / S.g.e, q = d.pas ? 5 : 1; S.mm = borne(Math.round(v / q) * q, 0, S.g.maxmm); },      // d.pas : the first lines are in whole centimetres, the pencil moves by halves
    lache: function (S) { S.tenue = null; S.tire = null; },
    annule: function (S) { S.tenue = null; S.tire = null; },
    fleche: function (S, id, dx, dy) { if (id === 'regle') regleFleche(S, dx, dy); else if (dx) S.mm = borne(S.mm + dx, 0, S.g.maxmm); },
    action: function (S, a, v, d) {
      if (a === 'moins' || a === 'plus') { var q = d.pas ? 5 : 1; S.mm = borne(S.mm + (a === 'plus' ? q : -q), 0, S.g.maxmm); sons.tic(); return; }
      if (a !== 'valider') return;
      if (!M.juge(d, S).ok) { oups(M.juge(d, S).aide); return; }
      if (d.type === 'couper') { S.coupe = true; sons.scie(); gagne(d.piece.charAt(0).toUpperCase() + d.piece.slice(1) + ' mesure bien ' + M.cmmm(d.mm) + '.'); }
      else gagne('Ton trait mesure exactement ' + M.cmmm(d.mm) + '.');
    }
  };
  T.couper = T.tracer;

  // 7 ans : estimer, puis mesurer au mètre ruban (la loupe grossit le ruban à la sortie du boîtier)
  T.metre = {
    init: function (d) { return { phase: 0, est: null, pos: 14, clav: clavInit(d), tire: null }; },
    vue: function (S, w, h, d) {
      var m = marge(w, h), lh = borne(h * 0.2, 44, 62), e = Math.min((w - 2 * m - 56) / 250, (h - 2 * m - 34 - lh - 10) / 104), x0 = Math.max(m, (w - 250 * e - 56) / 2), sol = h - m - 26, mx = x0 + S.pos * e, s = tapis(w, h, sol);
      var ll = Math.min(w - 2 * m - 112, 290), lx = borne(mx, m + 56 + ll / 2, w - m - 56 - ll / 2), cx = Math.min(w - m - 72 * e, x0 + 250 * e + 50 - 72 * e);
      S.g = { x0: x0, e: e, sol: sol };
      s += '<path d="M' + n(cx - 8) + ' ' + n(sol) + 'v' + n(-100 * e) + 'm-5 0h10m-10 ' + n(100 * e) + 'h10" stroke="' + C.bleu + '" stroke-width="2" fill="none"/><text x="' + n(cx - 8) + '" y="' + n(sol - 100 * e - 7) + '" font-size="15" text-anchor="middle" fill="' + C.bleu + '">1' + NB + 'm</text>' + D.castorDebout(cx, sol, 100 * e);
      s += D.grand(d.objet, x0, sol, d.cm * e, e);
      if (S.phase) {
        s += '<rect x="' + n(x0 - 4) + '" y="' + n(sol - 6) + '" width="5" height="18" rx="2" fill="' + C.acier2 + '"/><rect x="' + n(x0) + '" y="' + n(sol + 3) + '" width="' + n(Math.max(0, mx - x0)) + '" height="9" fill="' + C.jaune + '" stroke="' + C.jaune2 + '"/>';
        if (e * 10 >= 5) { s += '<path d="'; for (var i = 10; i < S.pos; i += 10) s += 'M' + n(x0 + i * e) + ' ' + n(sol + 3) + 'v' + (i % 100 ? 5 : 9); s += '" stroke="' + C.encre + '" stroke-width="1"/>'; }
        s += '<path d="M' + n(lx) + ' ' + n(m + lh + 4) + 'L' + n(mx) + ' ' + n(sol + 2) + '" stroke="' + C.rouge + '" stroke-width="1.500" stroke-dasharray="3 4"/>';
        s += Z('boitier', 'Le mètre ruban\u00a0: flèches pour le dérouler', mx - 8, sol - 26, 62, 50, D.boitier(mx, sol + 14, 48), 'bout');
        s += D.loupe(lx, m, ll, lh, S.pos, ll / 26) + rond('moins', 'Un centimètre de moins', lx - ll / 2 - 28, m + lh / 2, 22, FLECHE_G) + rond('plus', 'Un centimètre de plus', lx + ll / 2 + 28, m + lh / 2, 22, FLECHE_D);
      }
      return s;
    },
    bas: function (S, d) {
      if (S.phase) return clavHtml(S, d);
      return '<div class="choix3">' + d.choix.map(function (t, i) { return '<button type="button" class="choix" data-a="estime" data-v="' + i + '">' + t + '</button>'; }).join('') + '</div>';
    },
    bouge: function (S, v, d) { v = borne(Math.round(v), 0, 250); if (Math.abs(v - d.cm) * S.g.e < 9 && S.tire) v = d.cm; if (v !== S.pos && v % 5 === 0) sons.tic(); S.pos = v; },
    prise: function (S, id, p) { if (id !== 'boitier') return false; S.tire = { dx: p.x - (S.g.x0 + S.pos * S.g.e) }; return true; },
    glisse: function (S, p, id, d) { T.metre.bouge(S, (p.x - S.tire.dx - S.g.x0) / S.g.e, d); },
    lache: function (S) { S.tire = null; }, annule: function (S) { S.tire = null; },
    tape: function (S, id, d) { if (id === 'moins' || id === 'plus') T.metre.bouge(S, S.pos + (id === 'plus' ? 1 : -1), d); },
    fleche: function (S, id, dx, dy, d) { if (id === 'boitier' && dx) T.metre.bouge(S, S.pos + dx, d); },
    action: function (S, a, v, d) {
      if (a === 'estime') {
        S.est = +v; S.phase = 1; sons.pose();
        var mot = (S.est === d.estime ? 'Bien estimé\u00a0! Vérifions. ' : 'Vérifions avec le mètre ruban. ') + d.dit2;
        ecrire(mot); dire(mot); majBas(); return;
      }
      if (clavAction(S, a, v)) { if (M.juge(d, S).ok) gagne(M.GRANDS[d.objet].un.replace(/^l/, 'L') + ' mesure ' + M.q(d.cm, 'cm') + (d.cm > 100 ? ', c’est-à-dire ' + M.mcm(d.cm) : '') + '.'); else oups(M.juge(d, S).aide); }
    }
  };

  // 7 ans : la balance et les masses marquées
  T.peser = {
    init: function (d) { return { droite: [], th: -PENCHE, om: 0, clav: clavInit(d), drag: null, calme: 0, vu: false }; },
    vue: function (S, w, h, d) {
      var g = geoMasses(w, h, d.masses.length), B = D.balance(g.cx, g.cy, g.L, S.th);
      B.w = w; B.h = h; S.geo = { haut: g.haut };
      return B.svg + D.chose(d.objet, B.g.x, B.g.y + g.L * 0.03, g.t) + masses(S, d, g, B);
    },
    bas: function (S, d) { return clavHtml(S, d); },
    tic: function (S, dt, d) {
      var b = ressort(S, PENCHE * Math.tanh((sommeDroite(S, d) - d.g) / 55), dt);
      if (sommeDroite(S, d) === d.g && !b) { S.calme += dt; if (S.calme > 0.4 && !S.vu) { S.vu = true; sons.ding(); ecrire('Équilibre\u00a0! Additionne les masses du plateau, et écris le total.'); dire('Équilibre\u00a0! Additionne les masses du plateau.'); } } else S.calme = 0;
      return b;
    },
    prise: function (S, id, p) { return massesPrise(S, id, p); },
    glisse: function (S, p) { S.drag.x = p.x; S.drag.y = p.y; },
    annule: function (S) { S.drag = null; },
    lache: function (S, p) { var k = S.drag.k; S.drag = null; massesBascule(S, k, p.y < S.geo.haut); },
    tape: function (S, id) { S.drag = null; if (id.charAt(0) === 'm') massesBascule(S, +id.slice(1)); },
    action: function (S, a, v, d) { if (clavAction(S, a, v)) { if (M.juge(d, S).ok) gagne(M.CHOSES[d.objet].un.replace(/^l/, 'L') + ' pèse ' + M.q(d.g, 'g') + (d.g > 1000 ? ', c’est-à-dire ' + M.kgg(d.g) : '') + '.'); else oups(M.juge(d, S).aide); } }
  };

  // 7 ans : peser une quantité de clous (les masses d'abord, puis les clous jusqu'à l'équilibre)
  T.doser = {
    init: function () { return { droite: [], g: 0, th: 0, om: 0, drag: null, calme: 0, vu: false, tenu: null, depuis: 0, prochain: 0 }; },
    vue: function (S, w, h, d) {
      var g = geoMasses(w, h, d.masses.length), B = D.balance(g.cx, g.cy, g.L, S.th);
      B.w = w; B.h = h; S.geo = { haut: g.haut };
      return B.svg + D.chose('caisse', B.g.x, B.g.y + g.L * 0.03, g.t) + D.clous(B.g.x, B.g.y + g.L * 0.03 - g.t * 0.47, g.t, S.g0 = Math.round(S.g / d.pas)) + masses(S, d, g, B);
    },
    bas: function () {
      return '<div class="commandes"><button type="button" class="rond tenir" data-tenir="moins" aria-label="Retirer des clous"><svg viewBox="0 0 100 100" aria-hidden="true">' + MOINS + '</svg></button>' +
        '<button type="button" class="rond tenir clous" data-tenir="plus" aria-label="Ajouter des clous (garde le doigt appuyé)">' + D.svg('<g transform="rotate(-40 50 50)">' + D.long('clou', 14, 50, 72, 22) + '</g>' + '<g transform="translate(60 4) scale(.36)">' + PLUS + '</g>', '0 0 100 100') + '</button></div>';
    },
    pas: function (S, quoi, d) { var v = borne(S.g + (quoi === 'plus' ? d.pas : -d.pas), 0, d.max); if (v !== S.g) { S.g = v; S.vu = false; sons.tic(); } },
    tic: function (S, dt, d) {
      if (S.tenu) {                       // un clou tout de suite, puis de plus en plus vite
        S.depuis += dt;
        if (S.depuis >= S.prochain) { T.doser.pas(S, S.tenu, d); S.prochain = S.depuis + (S.depuis > 1.6 ? 0.05 : S.depuis > 0.5 ? 0.1 : 0.32); }
      } else S.prochain = 0;
      var b = ressort(S, PENCHE * Math.tanh((sommeDroite(S, d) - S.g) / 55), dt), s = sommeDroite(S, d);
      if (s === S.g && s > 0 && !b && !S.tenu) {
        S.calme += dt;
        if (S.calme > 0.6 && !S.vu && !jeu.bloque) { S.vu = true; if (M.juge(d, S).ok) gagne('Il y a exactement ' + M.q(d.g, 'g') + ' de clous.'); else oups('La balance est en équilibre, mais ce n’est pas la bonne quantité. ' + M.juge(d, S).aide); }
      } else S.calme = 0;
      return b || !!S.tenu;
    },
    prise: function (S, id, p) { return massesPrise(S, id, p); },
    glisse: function (S, p) { S.drag.x = p.x; S.drag.y = p.y; },
    annule: function (S) { S.drag = null; },
    lache: function (S, p) { var k = S.drag.k; S.drag = null; massesBascule(S, k, p.y < S.geo.haut); },
    tape: function (S, id) { S.drag = null; if (id.charAt(0) === 'm') massesBascule(S, +id.slice(1)); }
  };

  // 7 ans : verser une quantité exacte dans un verre gradué
  T.verser = {
    init: function () { return { niv: 0, tenu: null, bruit: 0 }; },
    vue: function (S, w, h, d) {
      var m = marge(w, h), bas0 = h < 320, hh = Math.min(h - 2 * m - (bas0 ? 50 : 84), 460), l = Math.min(w * 0.5, Math.max(hh * 0.72, 170), 300), x = w / 2, y = h - m - 14, f = S.niv / d.cap * 0.9, haut = y - 4 - (hh - 4) * f, s = tapis(w, h, y - 6);
      var coul = d.peinture ? { coul: '#f08a7e', coul2: '#d9645a' } : {};
      coul.grad = { cap: d.cap, pas: d.pas, chiffres: d.chiffres, u: d.u }; coul.plein = 0.9;
      if (S.tenu === 'robinet') s += '<rect class="jet" x="' + n(x - 5) + '" y="' + n(y - hh - 34) + '" width="10" height="' + n(haut - (y - hh - 34)) + '" rx="5" fill="' + (coul.coul || C.eau) + '"/>';
      s += D.bocal(x, y, l, hh, f, coul) + D.robinet(x, y - hh - 6, Math.min(bas0 ? 40 : 64, l * 0.6), S.tenu === 'robinet');
      s += '<rect x="' + n(x + l / 2 - 2) + '" y="' + n(y - 20) + '" width="22" height="12" rx="4" fill="' + C.acier2 + '"/>';
      if (S.tenu === 'bonde' && S.niv > 0) s += '<rect class="jet" x="' + n(x + l / 2 + 12) + '" y="' + n(y - 10) + '" width="7" height="22" rx="3.500" fill="' + (coul.coul || C.eau) + '"/>';
      return s;
    },
    bas: function () { return '<div class="commandes">' + boutonTenir('robinet', 'Ouvrir le robinet (garde le doigt appuyé)', 'eau') + boutonTenir('bonde', 'Ouvrir la bonde pour vider (garde le doigt appuyé)') + boutonValider('C’est versé') + '</div>'; },
    // un appui bref : une petite dose (un quart de graduation) ; le doigt qui reste : l'eau coule, et le niveau se pose sur une dose entière
    appuie: function (S, quoi, d) { T.verser.pas(S, quoi, d); },
    tic: function (S, dt, d) {
      if (!S.tenu) return false;
      S.depuis += dt; if (S.depuis < 0.3) return true;
      S.bruit -= dt; if (S.bruit <= 0) { sons.verse(); S.bruit = 0.2; }
      var v = d.cap / 5.5 * dt;
      S.niv = borne(S.niv + (S.tenu === 'robinet' ? v : -v), 0, d.cap);
      return true;
    },
    relache: function (S, d) { var q = d.pas / 4; S.niv = Math.round(S.niv / q) * q; },
    pas: function (S, quoi, d) { var q = d.pas / 4; S.niv = borne(Math.round(S.niv / q) * q + (quoi === 'robinet' ? q : -q), 0, d.cap); sons.verse(); },
    action: function (S, a, v, d) { if (a === 'valider') { if (M.juge(d, S).ok) gagne('Il y a exactement ' + M.q(d.cible, d.u) + '.'); else oups(M.juge(d, S).aide); } }
  };

  // 7 ans : deux pots sans graduations — remplir, vider, transvaser
  T.transvaser = {
    init: function () { return { pots: [0, 0], vus: [0, 0], n: 0, jet: null }; },
    vue: function (S, w, h, d) {
      var m = marge(w, h), r = borne(h * 0.07, 23, 36), hm = h - 2 * m - 2 * r - 62, l = Math.min(w * 0.27, 200, hm * 0.7), y = h - m - 2 * r - 18, mx = Math.max(d.pots[0], d.pots[1]), s = tapis(w, h, y - 6), f = borne(l * 0.17, 13, 26);
      [0, 1].forEach(function (i) {
        var x = w * (i ? 0.74 : 0.26), hh = hm * (0.25 + 0.75 * d.pots[i] / mx);
        s += D.bocal(x, y, l, hh, S.vus[i] / d.pots[i] * 0.94);
        s += '<text x="' + n(x) + '" y="' + n(y - hh - 30) + '" font-size="' + n(f * 0.82) + '" text-anchor="middle" fill="' + C.bois3 + '">pot de ' + M.q(d.pots[i], d.u) + '</text>';
        s += '<rect x="' + n(x - f * 2.1) + '" y="' + n(y - hh / 2 - f * 0.9) + '" width="' + n(f * 4.2) + '" height="' + n(f * 1.8) + '" rx="' + n(f * 0.5) + '" fill="#fff" stroke="' + C.bleu + '" stroke-width="2"/><text class="contenu" x="' + n(x) + '" y="' + n(y - hh / 2 + f * 0.36) + '" font-size="' + n(f) + '" text-anchor="middle" fill="' + C.encre + '">' + M.q(S.pots[i], d.u) + '</text>';
        s += rond('r' + i, 'Remplir le pot de ' + M.q(d.pots[i], d.u) + ' au robinet', x - r * 1.2, h - m - r - 2, r, D.picto.robinet, '#e3f4fc') + rond('v' + i, 'Vider le pot de ' + M.q(d.pots[i], d.u), x + r * 1.2, h - m - r - 2, r, D.picto.bonde);
      });
      s += rond('t0', 'Verser le pot de gauche dans le pot de droite', w / 2, y - hm * 0.5 - r * 1.2, r, FLECHE_D, C.jaune) + rond('t1', 'Verser le pot de droite dans le pot de gauche', w / 2, y - hm * 0.5 + r * 1.2, r, FLECHE_G, C.jaune);
      return s;
    },
    tic: function (S, dt, d) {
      var a = false;
      [0, 1].forEach(function (i) { var e = S.pots[i] - S.vus[i]; if (Math.abs(e) > 0.01 && !CALME.matches) { S.vus[i] += e * Math.min(1, dt * 7); a = true; } else if (S.vus[i] !== S.pots[i]) { S.vus[i] = S.pots[i]; a = true; } });
      if (!a && !jeu.bloque && S.n && M.juge(d, S).ok) gagne('Exactement ' + M.q(d.cible, d.u) + ', en ' + S.n + ' gestes.');
      return a;
    },
    tape: function (S, id, d) {
      var c = [id.charAt(0), +id.charAt(1)], s = M.coup(d, S.pots, c);
      if (s[0] === S.pots[0] && s[1] === S.pots[1]) { sons.tic(); return; }
      S.pots = s; S.n++; sons.verse(); sons.plop();
    }
  };

  // 7 ans : le bon instrument, puis la bonne unité
  T.outil = {
    init: function () { return { instrument: null, unite: null, phase: 0 }; },
    html: function (S, d) {
      return '<div class="fiche">' + D.p(d.picto, 'picto grand') + '<p>Pour mesurer <b>' + d.quoi + '</b>…</p>' + (S.phase ? '<p class="pris">' + D.p(d.instrument, 'picto mini') + '<span>je prends <b>' + M.INSTRUMENTS[d.instrument] + '</b>.</span></p>' : '') + '</div>';
    },
    bas: function (S, d) {
      if (!S.phase) return '<div class="outils">' + Object.keys(M.INSTRUMENTS).map(function (k) { return '<button type="button" class="choix outil" data-a="instrument" data-v="' + k + '">' + D.p(k) + '<span>' + M.INSTRUMENTS[k].replace(/^(le |la )/, '') + '</span></button>'; }).join('') + '</div>';
      return '<div class="choix3">' + d.unites.map(function (u) { return '<button type="button" class="choix unite" data-a="unite" data-v="' + u + '"><b>' + u + '</b><span>' + M.UNITES[u] + '</span></button>'; }).join('') + '</div>';
    },
    action: function (S, a, v, d, b) {
      if (a === 'instrument') {
        S.instrument = v; S.unite = null;
        if (v !== d.instrument) { oups(M.juge(d, S).aide); secoue(b); return; }
        S.phase = 1; sons.oui(); ecrire(d.dit2); dire(d.dit2); majBas();
      } else if (a === 'unite') {
        S.unite = v;
        if (M.juge(d, S).ok) gagne(d.quoi.charAt(0).toUpperCase() + d.quoi.slice(1) + ' se mesure en ' + M.UNITES[d.unite] + 's.'); else { oups(M.juge(d, S).aide); secoue(b); }
      }
    }
  };

  // 7 ans : convertir (1 m = 100 cm…), sur l'ardoise
  T.conv = {
    init: function (d) { return { clav: clavInit(d) }; },
    html: function (S, d) {
      return '<div class="ardoise"><p class="egal">' + d.texte.replace('…', '<span class="trou">' + (S.clav.v[0] || '…') + '</span>') + '</p><p class="memo">' + d.memo + '</p></div>';
    },
    bas: function (S, d) { return clavHtml(S, d); },
    action: function (S, a, v, d) { if (clavAction(S, a, v)) { if (M.juge(d, S).ok) gagne(d.texte.replace('…', M.nombre(d.champs[0].v)) + '.'); else oups(M.juge(d, S).aide); } }
  };

  // 7 ans : comparer deux mesures
  var SIGNES = { '<': 'est plus petit que', '=': 'est égal à', '>': 'est plus grand que' };
  T.compare = {
    init: function () { return { choix: null }; },
    html: function (S, d) {
      return '<div class="ardoise"><p class="egal"><span class="etiq">' + d.a.t + '</span><span class="trou signe">' + (S.choix || '?') + '</span><span class="etiq">' + d.b.t + '</span></p>' +
        '<p class="memo">' + (S.montre ? M.q(d.a.v, d.pareil) + ' ' + d.rep + ' ' + M.q(d.b.v, d.pareil) : d.memo || { cm: '1' + NB + 'm = 100' + NB + 'cm', g: '1' + NB + 'kg = ' + M.q(1000, 'g'), dL: '1' + NB + 'L = 10' + NB + 'dL', ml: '1' + NB + 'L = ' + M.q(1000, 'ml') }[d.pareil]) + '</p></div>';
    },
    bas: function () { return '<div class="choix3">' + ['<', '=', '>'].map(function (s) { return '<button type="button" class="choix signe" data-a="choix" data-v="' + s + '" aria-label="' + SIGNES[s] + '"><b>' + s + '</b><span>' + SIGNES[s] + '</span></button>'; }).join('') + '</div>'; },
    action: function (S, a, v, d) {
      if (a !== 'choix') return; S.choix = v;
      if (M.juge(d, S).ok) { S.montre = true; gagne(d.a.t + ' ' + SIGNES[d.rep] + ' ' + d.b.t + '.'); } else { oups(M.juge(d, S).aide); S.choix = null; }
    }
  };

  // 7 ans : un petit problème
  T.probleme = {
    init: function (d) { return { clav: clavInit(d) }; },
    html: function (S, d) { return '<div class="fiche enonce' + (d.figure ? ' cotee' : '') + '">' + (d.figure ? D.figure(d.figure) : D.p(d.picto, 'picto grand')) + '<p>' + d.texte + '</p></div>'; },
    bas: function (S, d) { return clavHtml(S, d); },
    action: function (S, a, v, d) { if (clavAction(S, a, v)) { if (M.juge(d, S).ok) gagne(d.calcul.charAt(0).toUpperCase() + d.calcul.slice(1) + '.'); else oups(M.juge(d, S).aide); } }
  };

  // 7 ans : l'assemblage du grand projet
  T.montage = {
    init: function () { return { fait: false }; },
    html: function (S, d) {
      return '<div class="montage' + (S.fait ? ' fait' : '') + '">' + (S.fait ? D.fini(d.objet, COUL[(d.plan.cotes.a.length + d.plan.cotes.clous.length) % 4]) : '<div class="pieces">' + D.svg(D.long('planche', 6, 22, 88, 16) + D.long('planche', 20, 50, 60, 12) + D.CHOSES.caisse.replace(/^/, '<g transform="translate(4 58) scale(.4)">') + '</g><g transform="translate(54 58) scale(.4)">' + D.CHOSES.pot + '</g>', '0 0 100 100') + '</div>') + '</div>';
    },
    bas: function (S) { return S.fait ? '' : '<div class="commandes"><button type="button" class="btn or" data-a="assemble">' + D.svg(D.CHOSES.marteau, '0 0 100 100') + 'Assembler\u00a0!</button></div>'; },
    action: function (S, a, v, d) {
      if (a !== 'assemble' || S.fait) return;
      jeu.bloque = true; sons.toc(); pop(page);
      plusTard(function () { S.fait = true; jeu.bloque = false; sale = true; majBas(); $('#miniplan').hidden = true; sons.bravo(); gagne(M.PLANS[d.objet].fin); }, 800);
    }
  };

  var gestes = M.gestes({ n: n, Z: Z, borne: borne, marge: marge, tapis: tapis, sons: sons, gagne: gagne, oups: oups, ecrire: ecrire, dire: dire, majBas: majBas, secoue: secoue, geoBalance: geoBalance, ressort: ressort,
    clavInit: clavInit, clavHtml: clavHtml, clavAction: clavAction, boutonValider: boutonValider, PLUS: PLUS, MOINS: MOINS, calme: function () { return CALME.matches; } });
  Object.keys(gestes).forEach(function (k) { T[k] = gestes[k]; });

  /* ───────── la fête ───────── */
  function feter() {
    toutArreter();
    var a = jeu.act, deja = estFait(a), paquet = '', offert = false, nb, n1, total = etablis.length, raison, suivant;
    if (!deja) { memo.fait[age].push(a.id); }
    nb = memo.fait[age].length; n1 = faits(marche);
    // tous les trois établis terminés : un paquet de Cartes des sciences, une seule fois par palier et par âge
    raison = 'mesures-' + age + '-' + Math.floor(nb / 3);
    if (!deja && nb % 3 === 0 && !memo.paquets[raison]) {
      var demande = false;
      try { if (window.Paquet && window.Paquet.donner) { paquet = window.Paquet.donner(String(age), raison) || ''; demande = true; } } catch (e) { paquet = ''; }
      memo.paquets[raison] = demande ? 1 : 0; offert = true;
    }
    noter();
    suivant = prochain();
    var tout = n1 === total;
    $('#fete').innerHTML = '<div class="carton"><div class="chef">' + D.castor('joie') + '</div><div class="etoiles" aria-hidden="true"><i>★</i><i>★</i><i>★</i></div>' +
      '<h2>' + (tout && !deja ? 'Tout l’atelier est terminé\u00a0!' : 'Bravo\u00a0!') + '</h2><p>' + (tout && !deja ? 'Tu sais mesurer comme un vrai maître d’atelier.' : 'Établi réussi\u00a0: ' + a.nom.replace(/\u00a0\?$/, '') + '.') + '</p>' +
      (offert ? '<div class="cadeau"><span class="cartes" aria-hidden="true"><i></i><i></i><i></i></span><p><b>' + nb + ' établis réussis\u00a0!</b>' +
        (paquet ? ' Tu gagnes un paquet de Cartes des sciences.</p><a class="btn or" href="' + paquet + '">Ouvrir mon paquet</a>' : ' Quel beau travail\u00a0!</p>') + '</div>' : '') +
      '<div class="suite">' + (suivant >= 0 ? '<button type="button" class="btn" id="suivant">Établi suivant</button>' : '') + '<button type="button" class="btn clair" id="encore">Rejouer</button><button type="button" class="btn clair" id="versAtelier">L’atelier</button></div></div>';
    montrer('fete');
    sons.bravo();
    var r = $('#fete .carton').getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + 40, 26);
    direHors('Bravo\u00a0! ' + (tout && !deja ? 'Tout l’atelier est terminé\u00a0!' : 'Établi réussi\u00a0!') + (offert && paquet ? ' Et tu gagnes un paquet de cartes\u00a0!' : '') + (age === 4 && suivant >= 0 ? ' Touche le bouton rouge pour continuer.' : ''));
    if ($('#suivant')) $('#suivant').addEventListener('click', function () { audio(); lancer(suivant); });
    $('#encore').addEventListener('click', function () { audio(); lancer(jeu.i); });
    $('#versAtelier').addEventListener('click', function () { audio(); atelier(a.id); });
    var b = $('#suivant') || $('#versAtelier'); if (b) b.focus({ preventScroll: true });
  }

  /* ───────── les boutons de toujours ───────── */
  $('#age4').addEventListener('click', function () { audio(); choisirAge(4); });
  $('#age7').addEventListener('click', function () { audio(); choisirAge(7); });
  $('#etablis').addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('.etabli'); if (!b || b.disabled) return;
    audio(); lancer(+b.getAttribute('data-i'));
  });
  $('#marches').addEventListener('click', function (ev) { var b = ev.target.closest && ev.target.closest('.marche'); if (b) { audio(); choisirEtape(+b.dataset.m); } });
  $('#maison').addEventListener('click', function () { audio(); if (document.body.dataset.ecran === 'atelier') accueil(); else atelier(); });
  function redire() {
    if (document.body.dataset.ecran !== 'jeu') { audio(); dire(hors); return; }
    audio(); if (jeu.d) dire(texte.className === 'aide' ? jeu.voix + ' ' + texte.textContent : texte.className ? texte.textContent : jeu.voix);
  }
  $('#redire').addEventListener('click', redire); $('#tete').addEventListener('click', redire);
  function majSon() { var b = $('#son'); b.setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); b.setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('#son').addEventListener('click', function () { memo.muet = !memo.muet; noter(); majSon(); if (memo.muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else { audio(); sons.plop(); } });
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && document.body.dataset.ecran !== 'accueil') { if (document.body.dataset.ecran === 'atelier') accueil(); else atelier(); } });
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { if (window.speechSynthesis) speechSynthesis.cancel(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });

  // les portes de l'accueil : un dessin par âge, et Bricole entre les deux
  $('#age4 .dessin').innerHTML = D.svg(D.etabli.tailles, '0 0 100 100');
  $('#age7 .dessin').innerHTML = D.svg(D.etabli.regle + '<g transform="translate(52 50) scale(.5)">' + D.picto.balance + '</g>', '0 0 100 100');
  $('#accueil .chef').innerHTML = D.castor('');
  majSon();
  M.jeu = jeu; M.essai = { etape: choisirEtape, lancer: lancer, defi: function (k) { toutArreter(); jeu.k = k; monter(); }, liste: function () { return etablis; } };      // pour les essais automatiques
  accueil();
})();
